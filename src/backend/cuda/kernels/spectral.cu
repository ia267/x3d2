// Kernels of the FFT Poisson solvers (poisson_fft.f90).
//
// Data movement: copies between the x3d2 fields and the cuFFT(Mp) work
// arrays, with or without a transpose; the folds that let a periodic FFT
// stand in for a cosine transform along a non-periodic direction; and the
// packing of the MPI_Alltoall buffers that move a field between Z-slabs and
// Y-slabs on several ranks.
//
// Arrays are Fortran arrays of any leading extents, passed as a pointer and
// those extents (n1, n2[, n3]); the logical sizes (nx, ny, nz) are separate
// arguments, since the cuFFT(Mp) work arrays are padded.
#include "common.cuh"

using namespace x3d2;

namespace {

// A Fortran array of shape (n1, n2, n3, *), indexed a(i, j, k, s) from 0:
// the MPI_Alltoall buffers (nz_l, nx, ny_l, nproc).
template <typename T>
struct Array4In {
  const T *p;
  int n1, n2, n3;
  __device__ __forceinline__ T operator()(int i, int j, int k, int s) const {
    return load_ro(
        p + i + (ptrdiff_t)n1 * (j + (ptrdiff_t)n2 * (k + (ptrdiff_t)n3 * s)));
  }
};

template <typename T>
struct Array4 {
  T *p;
  int n1, n2, n3;
  __device__ __forceinline__ T &operator()(int i, int j, int k, int s) const {
    return p[i + (ptrdiff_t)n1 * (j + (ptrdiff_t)n2 * (k + (ptrdiff_t)n3 * s))];
  }
};

// Source of entry i of a non-periodic line of n points gathered into a
// periodic one: the even entries (0-based) ascending, then the odd ones
// descending, so that a plain FFT can stand in for the cosine transform.
// For an odd n the last entry lands at the centre, n/2. The enforce kernels
// gather through it and the undo kernels scatter through it, which keeps
// their reads contiguous.
__device__ __forceinline__ int fold_index(int i, int n) {
  if (i < n / 2) return 2 * i;
  if (n % 2 == 1 && i == n / 2) return n - 1;
  return 2 * n - 2 * i - 1;
}

// Where entry i lands when the line is gathered by fold_index: the inverse
// permutation. For the kernels that move a whole line in one pass, with
// the fold riding along, as the Z fold of the 111 case does.
__device__ __forceinline__ int fold_destination(int i, int n) {
  return (i % 2 == 0) ? i / 2 : n - (i + 1) / 2;
}

// dst(i, j, k) = src(i, j, k) for i < nx; thread j < ny, block k.
__global__ void memcpy3d(Array3<real_t> dst, Array3In<real_t> src, int nx,
                         int ny) {
  const int j = threadIdx.x + blockIdx.x * blockDim.x;
  const int k = blockIdx.y;
  if (j >= ny) return;

  for (int i = 0; i < nx; ++i) dst(i, j, k) = src(i, j, k);
}

// dst(j, i, k) = src(i, j, k) for j < ny; thread i < nx, block k. The 100
// case transposes x and y so that its non-periodic x takes the place of y.
__global__ void memcpy3d_transpose(Array3<real_t> dst, Array3In<real_t> src,
                                   int nx, int ny) {
  const int i = threadIdx.x + blockIdx.x * blockDim.x;
  const int k = blockIdx.y;
  if (i >= nx) return;

  for (int j = 0; j < ny; ++j) dst(j, i, k) = src(i, j, k);
}

// dst(i, j, k) = src(j, i, k): the inverse of memcpy3d_transpose.
__global__ void memcpy3d_transpose_back(Array3<real_t> dst,
                                        Array3In<real_t> src, int nx, int ny) {
  const int i = threadIdx.x + blockIdx.x * blockDim.x;
  const int k = blockIdx.y;
  if (i >= nx) return;

  for (int j = 0; j < ny; ++j) dst(i, j, k) = src(j, i, k);
}

// dst(k', i, j) = src(i, j, k), k' = k or, with fold_z (111), its folded
// position: puts z in the fast dimension for the R2C transform of the 110
// and 111 cases. Block k, thread j < ny.
__global__ void transpose_xyz_to_zxy(Array3<real_t> dst, Array3In<real_t> src,
                                     int nx, int ny, int nz, bool fold_z) {
  const int k = blockIdx.x;
  const int j = threadIdx.x + blockIdx.y * blockDim.x;
  if (j >= ny) return;

  const int kd = fold_z ? fold_destination(k, nz) : k;
  for (int i = 0; i < nx; ++i) dst(kd, i, j) = src(i, j, k);
}

// The inverse of transpose_xyz_to_zxy.
__global__ void transpose_zxy_to_xyz(Array3<real_t> dst, Array3In<real_t> src,
                                     int nx, int ny, int nz, bool fold_z) {
  const int k = blockIdx.x;
  const int j = threadIdx.x + blockIdx.y * blockDim.x;
  if (j >= ny) return;

  const int ks = fold_z ? fold_destination(k, nz) : k;
  for (int i = 0; i < nx; ++i) dst(i, j, k) = src(ks, i, j);
}

// Slab redistribution through an MPI_Alltoall buffer (nz_l, nx, ny_l,
// nproc), rank s (0-based) in the last dimension. Block k < nz_l, thread
// j < ny_l. The 110 case moves the physical Z-slab (nx, ny, nz_l) to the
// cuFFTMp Y-slab (2*(nz/2+1), nx, ny_l) and back; the stretched 010 case
// moves its spectral Y-slab (nx, ny_l, nz) to a Z-slab (nx, ny, nz_l) and
// back, sharing the Z-slab side.

// sendbuf(k, i, j, s) = src(i, s*ny_l + j, k): each rank s gets the y range
// it owns after the redistribution.
__global__ void pack_zslab_to_alltoall(Array4<real_t> sendbuf,
                                       Array3In<real_t> src, int nx, int ny_l,
                                       int nproc) {
  const int k = blockIdx.x;
  const int j = threadIdx.x + blockIdx.y * blockDim.x;
  if (j >= ny_l) return;

  for (int s = 0; s < nproc; ++s) {
    for (int i = 0; i < nx; ++i) sendbuf(k, i, j, s) = src(i, s * ny_l + j, k);
  }
}

// dst(i, s*ny_l + j, k) = recvbuf(k, i, j, s): the inverse of
// pack_zslab_to_alltoall. dst is zeroed by the caller.
__global__ void unpack_alltoall_to_zslab(Array3<real_t> dst,
                                         Array4In<real_t> recvbuf, int nx,
                                         int ny_l, int nproc) {
  const int k = blockIdx.x;
  const int j = threadIdx.x + blockIdx.y * blockDim.x;
  if (j >= ny_l) return;

  for (int s = 0; s < nproc; ++s) {
    for (int i = 0; i < nx; ++i) dst(i, s * ny_l + j, k) = recvbuf(k, i, j, s);
  }
}

// dst(k', i, j) = recvbuf(k, i, j, s), k' = s*nz_l + k or, with fold_z
// (111), its folded position: data from rank s fills its global z range.
__global__ void unpack_110_yslab(Array3<real_t> dst, Array4In<real_t> recvbuf,
                                 int nx, int ny_l, int nz_l, int nproc,
                                 bool fold_z) {
  const int k = blockIdx.x;
  const int j = threadIdx.x + blockIdx.y * blockDim.x;
  if (j >= ny_l) return;

  for (int s = 0; s < nproc; ++s) {
    int kd = s * nz_l + k;
    if (fold_z) kd = fold_destination(kd, nproc * nz_l);
    for (int i = 0; i < nx; ++i) dst(kd, i, j) = recvbuf(k, i, j, s);
  }
}

// The inverse of unpack_110_yslab.
__global__ void pack_110_yslab(Array4<real_t> sendbuf, Array3In<real_t> src,
                               int nx, int ny_l, int nz_l, int nproc,
                               bool fold_z) {
  const int k = blockIdx.x;
  const int j = threadIdx.x + blockIdx.y * blockDim.x;
  if (j >= ny_l) return;

  for (int s = 0; s < nproc; ++s) {
    int ks = s * nz_l + k;
    if (fold_z) ks = fold_destination(ks, nproc * nz_l);
    for (int i = 0; i < nx; ++i) sendbuf(k, i, j, s) = src(ks, i, j);
  }
}

// sendbuf(k, i, j, s) = src(i, j, s*nz_l + k): each rank s gets the z range
// it owns in the Z-slab layout.
__global__ void pack_010_yslab(Array4<real_t> sendbuf, Array3In<real_t> src,
                               int nx, int ny_l, int nz_l, int nproc) {
  const int k = blockIdx.x;
  const int j = threadIdx.x + blockIdx.y * blockDim.x;
  if (j >= ny_l) return;

  for (int s = 0; s < nproc; ++s) {
    for (int i = 0; i < nx; ++i) sendbuf(k, i, j, s) = src(i, j, s * nz_l + k);
  }
}

// The inverse of pack_010_yslab.
__global__ void unpack_010_yslab(Array3<real_t> dst, Array4In<real_t> recvbuf,
                                 int nx, int ny_l, int nz_l, int nproc) {
  const int k = blockIdx.x;
  const int j = threadIdx.x + blockIdx.y * blockDim.x;
  if (j >= ny_l) return;

  for (int s = 0; s < nproc; ++s) {
    for (int i = 0; i < nx; ++i) dst(i, j, s * nz_l + k) = recvbuf(k, i, j, s);
  }
}

// The periodicity folds of whole lines in x, y or both. Block k, thread j
// (x and xy) or i (y) striding the other in-plane direction.

__global__ void enforce_periodicity_x(Array3<real_t> f_out,
                                      Array3In<real_t> f_in, int nx, int ny) {
  const int j = threadIdx.x + blockIdx.y * blockDim.x;
  const int k = blockIdx.x;
  if (j >= ny) return;

  for (int i = 0; i < nx; ++i) f_out(i, j, k) = f_in(fold_index(i, nx), j, k);
}

__global__ void undo_periodicity_x(Array3<real_t> f_out, Array3In<real_t> f_in,
                                   int nx, int ny) {
  const int j = threadIdx.x + blockIdx.y * blockDim.x;
  const int k = blockIdx.x;
  if (j >= ny) return;

  for (int i = 0; i < nx; ++i) f_out(fold_index(i, nx), j, k) = f_in(i, j, k);
}

__global__ void enforce_periodicity_y(Array3<real_t> f_out,
                                      Array3In<real_t> f_in, int nx, int ny) {
  const int i = threadIdx.x + blockIdx.y * blockDim.x;
  const int k = blockIdx.x;
  if (i >= nx) return;

  for (int j = 0; j < ny; ++j) f_out(i, j, k) = f_in(i, fold_index(j, ny), k);
}

__global__ void undo_periodicity_y(Array3<real_t> f_out, Array3In<real_t> f_in,
                                   int nx, int ny) {
  const int i = threadIdx.x + blockIdx.y * blockDim.x;
  const int k = blockIdx.x;
  if (i >= nx) return;

  for (int j = 0; j < ny; ++j) f_out(i, fold_index(j, ny), k) = f_in(i, j, k);
}

__global__ void enforce_periodicity_xy(Array3<real_t> f_out,
                                       Array3In<real_t> f_in, int nx, int ny) {
  const int k = blockIdx.x;
  const int j = threadIdx.x + blockIdx.y * blockDim.x;
  if (j >= ny) return;

  const int src_j = fold_index(j, ny);
  for (int i = 0; i < nx; ++i) {
    f_out(i, j, k) = f_in(fold_index(i, nx), src_j, k);
  }
}

__global__ void undo_periodicity_xy(Array3<real_t> f_out, Array3In<real_t> f_in,
                                    int nx, int ny) {
  const int k = blockIdx.x;
  const int j = threadIdx.x + blockIdx.y * blockDim.x;
  if (j >= ny) return;

  const int dst_j = fold_index(j, ny);
  for (int i = 0; i < nx; ++i) {
    f_out(fold_index(i, nx), dst_j, k) = f_in(i, j, k);
  }
}

// plane(i, k) = div_u(i, 0, k): the first dim2 plane of the spectral slab
// as a contiguous buffer for MPI.
__global__ void pack_spectral_plane(Array3<cplx> plane, Array3In<cplx> div_u,
                                    int nx_spec, int nz_spec) {
  const int i = threadIdx.x + blockIdx.x * blockDim.x;
  const int k = blockIdx.y;
  if (i < nx_spec && k < nz_spec) plane(i, k, 0) = div_u(i, 0, k);
}

// The (n, ceil(m/tpb)) grid of tpb = min(m, 256) threads of the kernels
// with a block per plane and a thread per line.
struct PlaneLines {
  dim3 grid, block;
  PlaneLines(int n, int m) {
    const int tpb = m < 256 ? m : 256;
    grid = dim3(n, ceil_div(m, tpb));
    block = dim3(tpb);
  }
};

// The (ceil(m/16), n) grid of 16 threads of the copy kernels.
dim3 copy_grid(int m, int n) { return dim3(ceil_div(m, 16), n); }

}  // namespace

// Launchers, called from Fortran (spectral.f90). Each array comes with its
// leading extents; nx, ny, nz (or the slab sizes) are the logical sizes.

extern "C" int x3d2_cuda_memcpy3d(real_t *dst, int dst_n1, int dst_n2,
                                  const real_t *src, int src_n1, int src_n2,
                                  int nx, int ny, int nz) {
  memcpy3d<<<copy_grid(ny, nz), 16>>>({dst, dst_n1, dst_n2},
                                      {src, src_n1, src_n2}, nx, ny);
  X3D2_LAUNCH_RETURN();
}

extern "C" int x3d2_cuda_memcpy3d_transpose(real_t *dst, int dst_n1, int dst_n2,
                                            const real_t *src, int src_n1,
                                            int src_n2, int nx, int ny,
                                            int nz) {
  memcpy3d_transpose<<<copy_grid(nx, nz), 16>>>({dst, dst_n1, dst_n2},
                                                {src, src_n1, src_n2}, nx, ny);
  X3D2_LAUNCH_RETURN();
}

extern "C" int x3d2_cuda_memcpy3d_transpose_back(real_t *dst, int dst_n1,
                                                 int dst_n2, const real_t *src,
                                                 int src_n1, int src_n2, int nx,
                                                 int ny, int nz) {
  memcpy3d_transpose_back<<<copy_grid(nx, nz), 16>>>(
      {dst, dst_n1, dst_n2}, {src, src_n1, src_n2}, nx, ny);
  X3D2_LAUNCH_RETURN();
}

extern "C" int x3d2_cuda_transpose_xyz_to_zxy(real_t *dst, int dst_n1,
                                              int dst_n2, const real_t *src,
                                              int src_n1, int src_n2, int nx,
                                              int ny, int nz, int fold_z) {
  const PlaneLines l(nz, ny);
  transpose_xyz_to_zxy<<<l.grid, l.block>>>(
      {dst, dst_n1, dst_n2}, {src, src_n1, src_n2}, nx, ny, nz, fold_z != 0);
  X3D2_LAUNCH_RETURN();
}

extern "C" int x3d2_cuda_transpose_zxy_to_xyz(real_t *dst, int dst_n1,
                                              int dst_n2, const real_t *src,
                                              int src_n1, int src_n2, int nx,
                                              int ny, int nz, int fold_z) {
  const PlaneLines l(nz, ny);
  transpose_zxy_to_xyz<<<l.grid, l.block>>>(
      {dst, dst_n1, dst_n2}, {src, src_n1, src_n2}, nx, ny, nz, fold_z != 0);
  X3D2_LAUNCH_RETURN();
}

// buf_n1..3 are the leading extents of the (*, *, *, nproc) buffer.
extern "C" int x3d2_cuda_pack_zslab_to_alltoall(real_t *sendbuf, int buf_n1,
                                                int buf_n2, int buf_n3,
                                                const real_t *src, int src_n1,
                                                int src_n2, int nx, int ny_l,
                                                int nz_l, int nproc) {
  const PlaneLines l(nz_l, ny_l);
  pack_zslab_to_alltoall<<<l.grid, l.block>>>({sendbuf, buf_n1, buf_n2, buf_n3},
                                              {src, src_n1, src_n2}, nx, ny_l,
                                              nproc);
  X3D2_LAUNCH_RETURN();
}

extern "C" int x3d2_cuda_unpack_alltoall_to_zslab(
    real_t *dst, int dst_n1, int dst_n2, const real_t *recvbuf, int buf_n1,
    int buf_n2, int buf_n3, int nx, int ny_l, int nz_l, int nproc) {
  const PlaneLines l(nz_l, ny_l);
  unpack_alltoall_to_zslab<<<l.grid, l.block>>>(
      {dst, dst_n1, dst_n2}, {recvbuf, buf_n1, buf_n2, buf_n3}, nx, ny_l,
      nproc);
  X3D2_LAUNCH_RETURN();
}

extern "C" int x3d2_cuda_unpack_110_yslab(real_t *dst, int dst_n1, int dst_n2,
                                          const real_t *recvbuf, int buf_n1,
                                          int buf_n2, int buf_n3, int nx,
                                          int ny_l, int nz_l, int nproc,
                                          int fold_z) {
  const PlaneLines l(nz_l, ny_l);
  unpack_110_yslab<<<l.grid, l.block>>>({dst, dst_n1, dst_n2},
                                        {recvbuf, buf_n1, buf_n2, buf_n3}, nx,
                                        ny_l, nz_l, nproc, fold_z != 0);
  X3D2_LAUNCH_RETURN();
}

extern "C" int x3d2_cuda_pack_110_yslab(real_t *sendbuf, int buf_n1, int buf_n2,
                                        int buf_n3, const real_t *src,
                                        int src_n1, int src_n2, int nx,
                                        int ny_l, int nz_l, int nproc,
                                        int fold_z) {
  const PlaneLines l(nz_l, ny_l);
  pack_110_yslab<<<l.grid, l.block>>>({sendbuf, buf_n1, buf_n2, buf_n3},
                                      {src, src_n1, src_n2}, nx, ny_l, nz_l,
                                      nproc, fold_z != 0);
  X3D2_LAUNCH_RETURN();
}

extern "C" int x3d2_cuda_pack_010_yslab(real_t *sendbuf, int buf_n1, int buf_n2,
                                        int buf_n3, const real_t *src,
                                        int src_n1, int src_n2, int nx,
                                        int ny_l, int nz_l, int nproc) {
  const PlaneLines l(nz_l, ny_l);
  pack_010_yslab<<<l.grid, l.block>>>({sendbuf, buf_n1, buf_n2, buf_n3},
                                      {src, src_n1, src_n2}, nx, ny_l, nz_l,
                                      nproc);
  X3D2_LAUNCH_RETURN();
}

extern "C" int x3d2_cuda_unpack_010_yslab(real_t *dst, int dst_n1, int dst_n2,
                                          const real_t *recvbuf, int buf_n1,
                                          int buf_n2, int buf_n3, int nx,
                                          int ny_l, int nz_l, int nproc) {
  const PlaneLines l(nz_l, ny_l);
  unpack_010_yslab<<<l.grid, l.block>>>({dst, dst_n1, dst_n2},
                                        {recvbuf, buf_n1, buf_n2, buf_n3}, nx,
                                        ny_l, nz_l, nproc);
  X3D2_LAUNCH_RETURN();
}

// The periodicity folds: f_out and f_in share their leading extents
// (n1, n2); nx, ny, nz are the logical sizes.

extern "C" int x3d2_cuda_enforce_periodicity_x(real_t *f_out,
                                               const real_t *f_in, int n1,
                                               int n2, int nx, int ny, int nz) {
  const PlaneLines l(nz, ny);
  enforce_periodicity_x<<<l.grid, l.block>>>({f_out, n1, n2}, {f_in, n1, n2},
                                             nx, ny);
  X3D2_LAUNCH_RETURN();
}

extern "C" int x3d2_cuda_undo_periodicity_x(real_t *f_out, const real_t *f_in,
                                            int n1, int n2, int nx, int ny,
                                            int nz) {
  const PlaneLines l(nz, ny);
  undo_periodicity_x<<<l.grid, l.block>>>({f_out, n1, n2}, {f_in, n1, n2}, nx,
                                          ny);
  X3D2_LAUNCH_RETURN();
}

extern "C" int x3d2_cuda_enforce_periodicity_y(real_t *f_out,
                                               const real_t *f_in, int n1,
                                               int n2, int nx, int ny, int nz) {
  const PlaneLines l(nz, nx);
  enforce_periodicity_y<<<l.grid, l.block>>>({f_out, n1, n2}, {f_in, n1, n2},
                                             nx, ny);
  X3D2_LAUNCH_RETURN();
}

extern "C" int x3d2_cuda_undo_periodicity_y(real_t *f_out, const real_t *f_in,
                                            int n1, int n2, int nx, int ny,
                                            int nz) {
  const PlaneLines l(nz, nx);
  undo_periodicity_y<<<l.grid, l.block>>>({f_out, n1, n2}, {f_in, n1, n2}, nx,
                                          ny);
  X3D2_LAUNCH_RETURN();
}

extern "C" int x3d2_cuda_enforce_periodicity_xy(real_t *f_out,
                                                const real_t *f_in, int n1,
                                                int n2, int nx, int ny,
                                                int nz) {
  const PlaneLines l(nz, ny);
  enforce_periodicity_xy<<<l.grid, l.block>>>({f_out, n1, n2}, {f_in, n1, n2},
                                              nx, ny);
  X3D2_LAUNCH_RETURN();
}

extern "C" int x3d2_cuda_undo_periodicity_xy(real_t *f_out, const real_t *f_in,
                                             int n1, int n2, int nx, int ny,
                                             int nz) {
  const PlaneLines l(nz, ny);
  undo_periodicity_xy<<<l.grid, l.block>>>({f_out, n1, n2}, {f_in, n1, n2}, nx,
                                           ny);
  X3D2_LAUNCH_RETURN();
}

// plane is (plane_n1, *) and div_u (div_n1, div_n2, *), complex.
extern "C" int x3d2_cuda_pack_spectral_plane(cplx *plane, int plane_n1,
                                             const cplx *div_u, int div_n1,
                                             int div_n2, int nx_spec,
                                             int nz_spec) {
  pack_spectral_plane<<<copy_grid(nx_spec, nz_spec), 16>>>(
      {plane, plane_n1, 1}, {div_u, div_n1, div_n2}, nx_spec, nz_spec);
  X3D2_LAUNCH_RETURN();
}
