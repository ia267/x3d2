// Kernels of the FFT Poisson solvers (poisson_fft.f90).
//
// Data movement: copies between the x3d2 fields and the cuFFT(Mp) work
// arrays, with or without a transpose; the folds that let a periodic FFT
// stand in for a cosine transform along a non-periodic direction; and the
// packing of the MPI_Alltoall buffers that move a field between Z-slabs and
// Y-slabs on several ranks.
//
// Spectral post-processing: the paired splits, Poisson solves and their
// inverses of the 000, 010, 100 and 110 cases (see below).
//
// Arrays are Fortran arrays of any leading extents, passed as a pointer and
// those extents (n1, n2[, n3]); the logical sizes (nx, ny, nz) are separate
// arguments, since the cuFFT(Mp) work arrays are padded.
#include <limits>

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

// ---------------------------------------------------------------------------
// Spectral post-processing of the 000, 010 and 100 cases (JCP 228 (2009),
// 5989-6015, Sec 4). The 010 and 100 cases run the same algebra on
// transposed data, named by dimension: dim1 is the R2C direction, dim2 the
// paired non-periodic one, dim3 the remaining periodic one. div_u is the
// complex (n1, n2, *) spectral slab; one thread per dim1 mode (or dim2 for
// 000), one block per dim3 mode, a serial loop over the other.
//
// Bitwise parity: the products nvfortran contracts are written with fmadd,
// fusing the right-hand product of a sum as nvfortran does.

// Below this a spectral coefficient is treated as zero: roundoff leaves
// noise of this order in wave numbers that should vanish.
constexpr real_t eps_wave = std::numeric_limits<real_t>::epsilon();

// The complex views keep re and im apart, as the Fortran kernels do.
__device__ __forceinline__ cplx make_cplx(real_t re, real_t im) {
  return {re, im};
}

// Forward and backward rotation of one entry by the coefficients (a, b)
// of its mode; the products fuse as nvfortran fuses them.
__device__ __forceinline__ void rotate_fw(real_t &r, real_t &c, real_t a,
                                          real_t b) {
  const real_t tr = r, tc = c;
  r = fmadd(tc, a, tr * b);
  c = fmadd(tc, b, -(tr * a));
}

__device__ __forceinline__ void rotate_bw(real_t &r, real_t &c, real_t a,
                                          real_t b) {
  const real_t tr = r, tc = c;
  r = fmadd(tr, b, -(tc * a));
  c = fmadd(tr, a, tc * b);
}

// Forward postprocess of one entry in dim3, then dim1. i1, i3 are 0-based
// global modes; the sign flips above the half-way mode.
__device__ __forceinline__ void postprocess_dim13_fw(
    real_t &r, real_t &c, int i1, int i3, int n1, int n3, const real_t *a1,
    const real_t *b1, const real_t *a3, const real_t *b3) {
  rotate_fw(r, c, load_ro(a3 + i3), load_ro(b3 + i3));
  if (i3 > n3 / 2) {
    r = -r;
    c = -c;
  }
  rotate_fw(r, c, load_ro(a1 + i1), load_ro(b1 + i1));
  if (i1 > n1 / 2) {
    r = -r;
    c = -c;
  }
}

// Backward counterpart of postprocess_dim13_fw.
__device__ __forceinline__ void postprocess_dim13_bw(
    real_t &r, real_t &c, int i1, int i3, int n1, int n3, const real_t *a1,
    const real_t *b1, const real_t *a3, const real_t *b3) {
  rotate_bw(r, c, load_ro(a3 + i3), load_ro(b3 + i3));
  if (i3 > n3 / 2) {
    r = -r;
    c = -c;
  }
  rotate_bw(r, c, load_ro(a1 + i1), load_ro(b1 + i1));
  if (i1 > n1 / 2) {
    r = -r;
    c = -c;
  }
}

// Forward paired split of one dim2 mode (0-based global i2) against its
// mirror. Symmetric: the partner entry is pair_fw(partner, own, i2_rev).
__device__ __forceinline__ cplx pair_fw(cplx own, cplx partner, int i2,
                                        const real_t *a2, const real_t *b2) {
  const real_t a = load_ro(a2 + i2), b = load_ro(b2 + i2);
  const real_t re =
      fmadd(-partner.im, a, fmadd(partner.re, b, fmadd(own.im, a, own.re * b)));
#ifdef X3D2_NO_FMAD
  // Without FMAs nvfortran groups this sum in pairs (read from the SASS of
  // both the -O0 and the nofma -O3 builds); the real part stays in order.
  const real_t im =
      (own.im * b - own.re * a) + (partner.re * a + partner.im * b);
#else
  const real_t im = fmadd(
      partner.im, b, fmadd(partner.re, a, fmadd(own.im, b, -(own.re * a))));
#endif
  return make_cplx(real_t(0.5) * re, real_t(0.5) * im);
}

// Backward counterpart of pair_fw, symmetric in the same way.
__device__ __forceinline__ cplx pair_bw(cplx own, cplx partner, int i2,
                                        const real_t *a2, const real_t *b2) {
  const real_t a = load_ro(a2 + i2), b = load_ro(b2 + i2);
  const real_t re = fmadd(
      partner.im, b, fmadd(partner.re, a, fmadd(own.re, b, -(own.im * a))));
  const real_t im =
      fmadd(partner.im, a, fmadd(-partner.re, b, fmadd(own.im, b, own.re * a)));
  return make_cplx(re, im);
}

// Divide one entry by its spectral equivalence constant; a constant below
// eps_wave gives 0.
__device__ __forceinline__ void poisson_divide(real_t &r, real_t &c,
                                               cplx wave) {
  r = (fabs(wave.re) < eps_wave) ? real_t(0) : -r / wave.re;
  c = (fabs(wave.im) < eps_wave) ? real_t(0) : -c / wave.im;
}

// The normalisation by the global grid size. The Fortran writes
// v/nx/ny/nz, which nvfortran folds into one division by the product
// (nx*ny)*nz when optimising, and keeps as three divisions at -O0 (the
// Debug builds, which define X3D2_FORTRAN_O0).
__device__ __forceinline__ real_t normalise(real_t v, int nx, int ny, int nz) {
#ifdef X3D2_FORTRAN_O0
  return v / to_real(nx) / to_real(ny) / to_real(nz);
#else
  return v / (to_real(nx) * to_real(ny) * to_real(nz));
#endif
}

// Fully periodic: thread j (y mode), block k (z mode), loop i (x).
__global__ void process_spectral_000(Array3<cplx> div_u, Array3In<cplx> waves,
                                     int nx_spec, int ny_spec, int y_sp_st,
                                     int nx, int ny, int nz, const real_t *ax,
                                     const real_t *bx, const real_t *ay,
                                     const real_t *by, const real_t *az,
                                     const real_t *bz) {
  const int j = threadIdx.x + blockIdx.x * blockDim.x;
  const int k = blockIdx.y;
  if (j >= ny_spec) return;

  const int iy = j + y_sp_st, iz = k;
  const real_t azk = load_ro(az + iz), bzk = load_ro(bz + iz);
  const real_t ayk = load_ro(ay + iy), byk = load_ro(by + iy);
  for (int i = 0; i < nx_spec; ++i) {
    const int ix = i;
    const cplx d = div_u(i, j, k);
    real_t r = normalise(d.re, nx, ny, nz), c = normalise(d.im, nx, ny, nz);
    real_t tr, tc;

    // forward, z
    tr = r;
    tc = c;
    r = fmadd(tc, azk, tr * bzk);
    c = fmadd(tc, bzk, -(tr * azk));
    if (iz > nz / 2) {
      r = -r;
      c = -c;
    }
    // forward, y
    tr = r;
    tc = c;
    r = fmadd(tc, ayk, tr * byk);
    c = fmadd(tc, byk, -(tr * ayk));
    if (iy > ny / 2) {
      r = -r;
      c = -c;
    }
    // forward, x
    const real_t axi = load_ro(ax + ix), bxi = load_ro(bx + ix);
    tr = r;
    tc = c;
    r = fmadd(tc, axi, tr * bxi);
    c = fmadd(tc, bxi, -(tr * axi));

    // Poisson
    const cplx w = waves(i, j, k);
    if (w.re < eps_wave || w.im < eps_wave) {
      r = 0;
      c = 0;
    } else {
      r = -r / w.re;
      c = -c / w.im;
    }

    // backward, z
    tr = r;
    tc = c;
    r = fmadd(tr, bzk, -(tc * azk));
    c = fmadd(-tr, azk, -(tc * bzk));
    if (iz > nz / 2) {
      r = -r;
      c = -c;
    }
    // backward, y
    tr = r;
    tc = c;
    r = fmadd(tc, ayk, tr * byk);
    c = fmadd(tc, byk, -(tr * ayk));
    if (iy > ny / 2) {
      r = -r;
      c = -c;
    }
    // backward, x
    tr = r;
    tc = c;
    r = fmadd(tc, axi, tr * bxi);
    c = fmadd(tr, axi, -(tc * bxi));

    div_u(i, j, k) = make_cplx(r, c);
  }
}

// Forward stage of the 010 case on one dim1 line i at dim3 mode k: the
// normalisation and dim3/dim1 postprocess of every dim2 mode, then the
// paired split. z_off is the dim3 offset of the block div_u holds.
__device__ __forceinline__ void spectral_010_fw(
    const Array3<cplx> &div_u, int i, int k, int ny_spec, int y_sp_st,
    int z_off, int nx, int ny, int nz, const real_t *ax, const real_t *bx,
    const real_t *ay, const real_t *by, const real_t *az, const real_t *bz) {
  for (int j = 0; j < ny_spec; ++j) {
    const cplx d = div_u(i, j, k);
    real_t r = normalise(d.re, nx, ny, nz), c = normalise(d.im, nx, ny, nz);
    postprocess_dim13_fw(r, c, i, k + z_off, nx, nz, ax, bx, az, bz);
    div_u(i, j, k) = make_cplx(r, c);
  }
  for (int j = 1; j <= ny_spec / 2; ++j) {
    const int jr = ny_spec - j;
    // both entries are read before either is written
    const cplx own = div_u(i, j, k), partner = div_u(i, jr, k);
    div_u(i, j, k) = pair_fw(own, partner, j + y_sp_st, ay, by);
    div_u(i, jr, k) = pair_fw(partner, own, jr + y_sp_st, ay, by);
  }
}

// Backward stage of the 010 case, the inverse of spectral_010_fw.
__device__ __forceinline__ void spectral_010_bw(
    const Array3<cplx> &div_u, int i, int k, int ny_spec, int y_sp_st,
    int z_off, int nx, int nz, const real_t *ax, const real_t *bx,
    const real_t *ay, const real_t *by, const real_t *az, const real_t *bz) {
  for (int j = 1; j <= ny_spec / 2; ++j) {
    const int jr = ny_spec - j;
    const cplx own = div_u(i, j, k), partner = div_u(i, jr, k);
    div_u(i, j, k) = pair_bw(own, partner, j + y_sp_st, ay, by);
    div_u(i, jr, k) = pair_bw(partner, own, jr + y_sp_st, ay, by);
  }
  for (int j = 0; j < ny_spec; ++j) {
    const cplx d = div_u(i, j, k);
    real_t r = d.re, c = d.im;
    postprocess_dim13_bw(r, c, i, k + z_off, nx, nz, ax, bx, az, bz);
    div_u(i, j, k) = make_cplx(r, c);
  }
}

// The whole 010 (and single-rank 100) post-processing: thread i (dim1),
// block k (dim3), with the uniform-grid Poisson solve in the middle. The
// dim1 Nyquist mode at the dim3 Nyquist mode is zeroed.
__global__ void process_spectral_010(Array3<cplx> div_u, Array3In<cplx> waves,
                                     int nx_spec, int ny_spec, int y_sp_st,
                                     int nx, int ny, int nz, const real_t *ax,
                                     const real_t *bx, const real_t *ay,
                                     const real_t *by, const real_t *az,
                                     const real_t *bz) {
  const int i = threadIdx.x + blockIdx.x * blockDim.x;
  const int k = blockIdx.y;
  if (i >= nx_spec) return;

  spectral_010_fw(div_u, i, k, ny_spec, y_sp_st, 0, nx, ny, nz, ax, bx, ay, by,
                  az, bz);
  for (int j = 0; j < ny_spec; ++j) {
    const cplx d = div_u(i, j, k);
    real_t r = d.re, c = d.im;
    poisson_divide(r, c, waves(i, j, k));
    div_u(i, j, k) = make_cplx(r, c);
    if (i == nx / 2 && k == nz / 2) div_u(i, j, k) = make_cplx(0, 0);
  }
  spectral_010_bw(div_u, i, k, ny_spec, y_sp_st, 0, nx, nz, ax, bx, ay, by, az,
                  bz);
}

// The forward stage alone, ahead of the stretched-grid solve.
__global__ void process_spectral_010_fw(Array3<cplx> div_u, int nx_spec,
                                        int ny_spec, int y_sp_st, int z_off,
                                        int nx, int ny, int nz,
                                        const real_t *ax, const real_t *bx,
                                        const real_t *ay, const real_t *by,
                                        const real_t *az, const real_t *bz) {
  const int i = threadIdx.x + blockIdx.x * blockDim.x;
  const int k = blockIdx.y;
  if (i >= nx_spec) return;

  spectral_010_fw(div_u, i, k, ny_spec, y_sp_st, z_off, nx, ny, nz, ax, bx, ay,
                  by, az, bz);
}

// The backward stage alone, after the stretched-grid solve.
__global__ void process_spectral_010_bw(Array3<cplx> div_u, int nx_spec,
                                        int ny_spec, int y_sp_st, int z_off,
                                        int nx, int nz, const real_t *ax,
                                        const real_t *bx, const real_t *ay,
                                        const real_t *by, const real_t *az,
                                        const real_t *bz) {
  const int i = threadIdx.x + blockIdx.x * blockDim.x;
  const int k = blockIdx.y;
  if (i >= nx_spec) return;

  spectral_010_bw(div_u, i, k, ny_spec, y_sp_st, z_off, nx, nz, ax, bx, ay, by,
                  az, bz);
}

// The pentadiagonal coefficient arrays (n1, n2, n3, 5), real or imaginary
// part, rewritten in place by the elimination.
struct Penta {
  real_t *p;
  int n1, n2, n3;
  __device__ __forceinline__ real_t &operator()(int i, int j, int k,
                                                int d) const {
    return p[i + (ptrdiff_t)n1 * (j + (ptrdiff_t)n2 * (k + (ptrdiff_t)n3 * d))];
  }
};

// x/y when |y| > eps_wave, else 0.
__device__ __forceinline__ real_t safe_ratio(real_t x, real_t y) {
  return (fabs(y) > eps_wave) ? x / y : real_t(0);
}

// The stretched-y Poisson solve of one x mode i at z mode k: a
// pentadiagonal system in y over n points, the y index of point j being
// inc*j + off (inc = 2 solves the odd or even points of a symmetric
// stretching apart). The real and imaginary parts are separate systems.
// Gaussian elimination without pivoting, then back substitution; the mode
// at the x and z Nyquist modes is zeroed.
__global__ void process_spectral_010_poisson(Array3<cplx> div_u, Penta a_re,
                                             Penta a_im, int off, int inc,
                                             int nx_spec, int n, int z_off,
                                             int nx, int nz) {
  const int i = threadIdx.x + blockIdx.x * blockDim.x;
  const int k = blockIdx.y;
  if (i >= nx_spec) return;

  const bool nyquist = (i == nx / 2 && k + z_off == nz / 2);
  real_t tr, tc, r, c;

  // forward elimination
  for (int j = 0; j < n - 2; ++j) {
    const int jm = inc * j + off;
    // diagonal - 1
    tr = safe_ratio(a_re(i, j + 1, k, 1), a_re(i, j, k, 2));
    tc = safe_ratio(a_im(i, j + 1, k, 1), a_im(i, j, k, 2));
    cplx d0 = div_u(i, jm, k), d1 = div_u(i, jm + inc, k);
    div_u(i, jm + inc, k) =
        make_cplx(fmadd(-tr, d0.re, d1.re), fmadd(-tc, d0.im, d1.im));
    a_re(i, j + 1, k, 2) = fmadd(-tr, a_re(i, j, k, 3), a_re(i, j + 1, k, 2));
    a_im(i, j + 1, k, 2) = fmadd(-tc, a_im(i, j, k, 3), a_im(i, j + 1, k, 2));
    a_re(i, j + 1, k, 3) = fmadd(-tr, a_re(i, j, k, 4), a_re(i, j + 1, k, 3));
    a_im(i, j + 1, k, 3) = fmadd(-tc, a_im(i, j, k, 4), a_im(i, j + 1, k, 3));

    // diagonal - 2
    tr = safe_ratio(a_re(i, j + 2, k, 0), a_re(i, j, k, 2));
    tc = safe_ratio(a_im(i, j + 2, k, 0), a_im(i, j, k, 2));
    d0 = div_u(i, jm, k);
    const cplx d2 = div_u(i, jm + 2 * inc, k);
    div_u(i, jm + 2 * inc, k) =
        make_cplx(fmadd(-tr, d0.re, d2.re), fmadd(-tc, d0.im, d2.im));
    a_re(i, j + 2, k, 1) = fmadd(-tr, a_re(i, j, k, 3), a_re(i, j + 2, k, 1));
    a_im(i, j + 2, k, 1) = fmadd(-tc, a_im(i, j, k, 3), a_im(i, j + 2, k, 1));
    a_re(i, j + 2, k, 2) = fmadd(-tr, a_re(i, j, k, 4), a_re(i, j + 2, k, 2));
    a_im(i, j + 2, k, 2) = fmadd(-tc, a_im(i, j, k, 4), a_im(i, j + 2, k, 2));
  }

  // the last two rows
  tr = safe_ratio(a_re(i, n - 1, k, 1), a_re(i, n - 2, k, 2));
  tc = safe_ratio(a_im(i, n - 1, k, 1), a_im(i, n - 2, k, 2));
  r = fmadd(-tr, a_re(i, n - 2, k, 3), a_re(i, n - 1, k, 2));
  c = fmadd(-tc, a_im(i, n - 2, k, 3), a_im(i, n - 1, k, 2));

  const int nm = inc * (n - 1) + off;
  cplx dn = div_u(i, nm, k), dp = div_u(i, nm - inc, k);
  if (fabs(r) > eps_wave) {
    tr = tr / r;
    r = fmadd(-tr, dp.re, dn.re / r);
  } else {
    tr = 0;
    r = 0;
  }
  if (fabs(c) > eps_wave) {
    tc = tc / c;
    c = fmadd(-tc, dp.im, dn.im / c);
  } else {
    tc = 0;
    c = 0;
  }
  div_u(i, nm, k) = make_cplx(r, c);

  tr = safe_ratio(real_t(1), a_re(i, n - 2, k, 2));
  tc = safe_ratio(real_t(1), a_im(i, n - 2, k, 2));
  r = a_re(i, n - 2, k, 3) * tr;
  c = a_im(i, n - 2, k, 3) * tc;
  dn = div_u(i, nm, k);
  dp = div_u(i, nm - inc, k);
  div_u(i, nm - inc, k) =
      make_cplx(fmadd(dp.re, tr, -(dn.re * r)), fmadd(dp.im, tc, -(dn.im * c)));

  if (nyquist) {
    div_u(i, nm, k) = make_cplx(0, 0);
    div_u(i, nm - inc, k) = make_cplx(0, 0);
  }

  // back substitution
  for (int j = n - 3; j >= 0; --j) {
    const int jm = inc * j + off;
    tr = safe_ratio(real_t(1), a_re(i, j, k, 2));
    tc = safe_ratio(real_t(1), a_im(i, j, k, 2));
    const cplx d0 = div_u(i, jm, k), d1 = div_u(i, jm + inc, k),
               d2 = div_u(i, jm + 2 * inc, k);
    div_u(i, jm, k) =
        make_cplx(tr * fmadd(-a_re(i, j, k, 4), d2.re,
                             fmadd(-a_re(i, j, k, 3), d1.re, d0.re)),
                  tc * fmadd(-a_im(i, j, k, 4), d2.im,
                             fmadd(-a_im(i, j, k, 3), d1.im, d0.im)));
    if (nyquist) div_u(i, jm, k) = make_cplx(0, 0);
  }
}

// Staged form of the dim2 paired split for several ranks (010 and 100):
// the partner of local mode j is mirror(i, n2 - j, k), read from the
// partner rank's slab, or mirror_plane(i, k) for j = 0. Global mode 0 is
// self paired and left alone. Each rank updates only its own modes.

// Stage 1: the normalisation and dim3/dim1 postprocess.
__global__ void process_spectral_fw(Array3<cplx> div_u, int nx_spec,
                                    int ny_spec, int nx, int ny, int nz,
                                    const real_t *ax, const real_t *bx,
                                    const real_t *az, const real_t *bz) {
  const int i = threadIdx.x + blockIdx.x * blockDim.x;
  const int k = blockIdx.y;
  if (i >= nx_spec) return;

  for (int j = 0; j < ny_spec; ++j) {
    const cplx d = div_u(i, j, k);
    real_t r = normalise(d.re, nx, ny, nz), c = normalise(d.im, nx, ny, nz);
    postprocess_dim13_fw(r, c, i, k, nx, nz, ax, bx, az, bz);
    div_u(i, j, k) = make_cplx(r, c);
  }
}

__device__ __forceinline__ cplx mirror_partner(const Array3In<cplx> &mirror,
                                               const Array3In<cplx> &plane,
                                               int i, int j, int k,
                                               int ny_spec) {
  return (j == 0) ? plane(i, k, 0) : mirror(i, ny_spec - j, k);
}

// Stage 2: the paired split, then the Poisson solve.
__global__ void process_spectral_pair_fw(
    Array3<cplx> div_u, Array3In<cplx> mirror, Array3In<cplx> mirror_plane,
    Array3In<cplx> waves, int nx_spec, int ny_spec, int y_sp_st, int nx, int nz,
    const real_t *ay, const real_t *by) {
  const int i = threadIdx.x + blockIdx.x * blockDim.x;
  const int k = blockIdx.y;
  if (i >= nx_spec) return;

  for (int j = 0; j < ny_spec; ++j) {
    const int iy = j + y_sp_st;
    if (iy == 0) continue;
    const cplx partner = mirror_partner(mirror, mirror_plane, i, j, k, ny_spec);
    div_u(i, j, k) = pair_fw(div_u(i, j, k), partner, iy, ay, by);
  }
  for (int j = 0; j < ny_spec; ++j) {
    const cplx d = div_u(i, j, k);
    real_t r = d.re, c = d.im;
    poisson_divide(r, c, waves(i, j, k));
    div_u(i, j, k) = make_cplx(r, c);
    if (i == nx / 2 && k == nz / 2) div_u(i, j, k) = make_cplx(0, 0);
  }
}

// Stage 3: the paired recombination, then the dim3/dim1 postprocess.
__global__ void process_spectral_pair_bw(
    Array3<cplx> div_u, Array3In<cplx> mirror, Array3In<cplx> mirror_plane,
    int nx_spec, int ny_spec, int y_sp_st, int nx, int nz, const real_t *ax,
    const real_t *bx, const real_t *ay, const real_t *by, const real_t *az,
    const real_t *bz) {
  const int i = threadIdx.x + blockIdx.x * blockDim.x;
  const int k = blockIdx.y;
  if (i >= nx_spec) return;

  for (int j = 0; j < ny_spec; ++j) {
    const int iy = j + y_sp_st;
    if (iy == 0) continue;
    const cplx partner = mirror_partner(mirror, mirror_plane, i, j, k, ny_spec);
    div_u(i, j, k) = pair_bw(div_u(i, j, k), partner, iy, ay, by);
  }
  for (int j = 0; j < ny_spec; ++j) {
    const cplx d = div_u(i, j, k);
    real_t r = d.re, c = d.im;
    postprocess_dim13_bw(r, c, i, k, nx, nz, ax, bx, az, bz);
    div_u(i, j, k) = make_cplx(r, c);
  }
}

// 110 case. The spectral array is (nz/2+1, nx, ny): z (R2C) in dim1, a
// serial loop j over its nz_h modes; x in dim2, thread i; y in dim3, block
// k. x and y are cosine transformed and split into pairs (mode m with
// n - m), z needs no sign flip since j only reaches nz/2. nx and ny are the
// local loop bounds (x is split across ranks with cuFFTMp, y never is).

// Step 1: normalisation by the global size, then the z rotation.
__global__ void process_spectral_110_norm_z(Array3<cplx> div_u, int nz_h,
                                            int nx, int ny, int nz, int nx_glob,
                                            int ny_glob, const real_t *az,
                                            const real_t *bz) {
  const int i = threadIdx.x + blockIdx.x * blockDim.x;
  const int k = blockIdx.y;
  if (i >= nx || k >= ny) return;

  for (int j = 0; j < nz_h; ++j) {
    const cplx d = div_u(j, i, k);
    real_t r = normalise(d.re, nx_glob, ny_glob, nz);
    real_t c = normalise(d.im, nx_glob, ny_glob, nz);
    rotate_fw(r, c, load_ro(az + j), load_ro(bz + j));
    div_u(j, i, k) = make_cplx(r, c);
  }
}

// Steps 2 and 6 on a single rank: the x pair split (forward) or
// recombination (backward). Thread i in [1, nx/2] updates mode i and its
// partner nx - i; at the Nyquist mode of an even nx the two coincide and
// the second write repeats the first. x_sp_st offsets the coefficients.
template <bool forward>
__global__ void process_spectral_110_x_pair(Array3<cplx> div_u, int nz_h,
                                            int nx, int ny, int x_sp_st,
                                            const real_t *ax,
                                            const real_t *bx) {
  const int i = threadIdx.x + blockIdx.x * blockDim.x;
  const int k = blockIdx.y;
  if (i < 1 || i > nx / 2 || k >= ny) return;

  const int ip = nx - i;
  for (int j = 0; j < nz_h; ++j) {
    const cplx own = div_u(j, i, k), partner = div_u(j, ip, k);
    if (forward) {
      div_u(j, i, k) = pair_fw(own, partner, i + x_sp_st, ax, bx);
      div_u(j, ip, k) = pair_fw(partner, own, ip + x_sp_st, ax, bx);
    } else {
      div_u(j, i, k) = pair_bw(own, partner, i + x_sp_st, ax, bx);
      div_u(j, ip, k) = pair_bw(partner, own, ip + x_sp_st, ax, bx);
    }
  }
}

// Steps 3 and 5: the y pair split or recombination. Block k in [1, ny/2]
// updates mode k and its partner ny - k.
template <bool forward>
__global__ void process_spectral_110_y_pair(Array3<cplx> div_u, int nz_h,
                                            int nx, int ny, int y_sp_st,
                                            const real_t *ay,
                                            const real_t *by) {
  const int i = threadIdx.x + blockIdx.x * blockDim.x;
  const int k = blockIdx.y;
  if (i >= nx || k < 1 || k > ny / 2) return;

  const int kp = ny - k;
  for (int j = 0; j < nz_h; ++j) {
    const cplx own = div_u(j, i, k), partner = div_u(j, i, kp);
    if (forward) {
      div_u(j, i, k) = pair_fw(own, partner, k + y_sp_st, ay, by);
      div_u(j, i, kp) = pair_fw(partner, own, kp + y_sp_st, ay, by);
    } else {
      div_u(j, i, k) = pair_bw(own, partner, k + y_sp_st, ay, by);
      div_u(j, i, kp) = pair_bw(partner, own, kp + y_sp_st, ay, by);
    }
  }
}

// Step 4: the Poisson solve. Neither cosine direction has a Nyquist mode,
// so only the eps_wave test applies (no zeroing as in 010, #465).
__global__ void process_spectral_110_poisson(Array3<cplx> div_u,
                                             Array3In<cplx> waves, int nz_h,
                                             int nx, int ny) {
  const int i = threadIdx.x + blockIdx.x * blockDim.x;
  const int k = blockIdx.y;
  if (i >= nx || k >= ny) return;

  for (int j = 0; j < nz_h; ++j) {
    const cplx d = div_u(j, i, k);
    real_t r = d.re, c = d.im;
    poisson_divide(r, c, waves(j, i, k));
    div_u(j, i, k) = make_cplx(r, c);
  }
}

// Steps 2 and 6 on several ranks: the x pairing with the partner read from
// the dim2 mirror of the partner rank's slab, or from plane(j, k) for the
// first local mode. Only this rank's own modes are updated; global mode 0
// is self paired and left alone.
template <bool forward>
__global__ void process_spectral_110_x_pair_mirror(
    Array3<cplx> div_u, Array3In<cplx> mirror, Array3In<cplx> plane, int nz_h,
    int nx_l, int ny, int x_sp_st, const real_t *ax, const real_t *bx) {
  const int i = threadIdx.x + blockIdx.x * blockDim.x;
  const int k = blockIdx.y;
  if (i >= nx_l || k >= ny) return;

  const int ix = i + x_sp_st;
  if (ix == 0) return;
  for (int j = 0; j < nz_h; ++j) {
    const cplx partner = (i == 0) ? plane(j, k, 0) : mirror(j, nx_l - i, k);
    div_u(j, i, k) = forward ? pair_fw(div_u(j, i, k), partner, ix, ax, bx)
                             : pair_bw(div_u(j, i, k), partner, ix, ax, bx);
  }
}

// Step 7: the backward z rotation.
__global__ void process_spectral_110_z_bw(Array3<cplx> div_u, int nz_h, int nx,
                                          int ny, const real_t *az,
                                          const real_t *bz) {
  const int i = threadIdx.x + blockIdx.x * blockDim.x;
  const int k = blockIdx.y;
  if (i >= nx || k >= ny) return;

  for (int j = 0; j < nz_h; ++j) {
    const cplx d = div_u(j, i, k);
    real_t r = d.re, c = d.im;
    rotate_bw(r, c, load_ro(az + j), load_ro(bz + j));
    div_u(j, i, k) = make_cplx(r, c);
  }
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

// Spectral post-processing launchers. div_u is the complex (du_n1, du_n2, *)
// slab and waves (w_n1, w_n2, *); nx, ny, nz are the global grid sizes;
// the coefficient arrays (ax ... bz) are indexed by global 0-based mode.
// n_k is the number of dim3 modes in the slab, one block each.

extern "C" int x3d2_cuda_process_spectral_000(
    cplx *div_u, int du_n1, int du_n2, const cplx *waves, int w_n1, int w_n2,
    int nx_spec, int ny_spec, int n_k, int y_sp_st, int nx, int ny, int nz,
    const real_t *ax, const real_t *bx, const real_t *ay, const real_t *by,
    const real_t *az, const real_t *bz) {
  process_spectral_000<<<copy_grid(ny_spec, n_k), 16>>>(
      {div_u, du_n1, du_n2}, {waves, w_n1, w_n2}, nx_spec, ny_spec, y_sp_st, nx,
      ny, nz, ax, bx, ay, by, az, bz);
  X3D2_LAUNCH_RETURN();
}

extern "C" int x3d2_cuda_process_spectral_010(
    cplx *div_u, int du_n1, int du_n2, const cplx *waves, int w_n1, int w_n2,
    int nx_spec, int ny_spec, int n_k, int y_sp_st, int nx, int ny, int nz,
    const real_t *ax, const real_t *bx, const real_t *ay, const real_t *by,
    const real_t *az, const real_t *bz) {
  process_spectral_010<<<copy_grid(nx_spec, n_k), 16>>>(
      {div_u, du_n1, du_n2}, {waves, w_n1, w_n2}, nx_spec, ny_spec, y_sp_st, nx,
      ny, nz, ax, bx, ay, by, az, bz);
  X3D2_LAUNCH_RETURN();
}

extern "C" int x3d2_cuda_process_spectral_010_fw(
    cplx *div_u, int du_n1, int du_n2, int nx_spec, int ny_spec, int n_k,
    int y_sp_st, int z_off, int nx, int ny, int nz, const real_t *ax,
    const real_t *bx, const real_t *ay, const real_t *by, const real_t *az,
    const real_t *bz) {
  process_spectral_010_fw<<<copy_grid(nx_spec, n_k), 16>>>(
      {div_u, du_n1, du_n2}, nx_spec, ny_spec, y_sp_st, z_off, nx, ny, nz, ax,
      bx, ay, by, az, bz);
  X3D2_LAUNCH_RETURN();
}

extern "C" int x3d2_cuda_process_spectral_010_bw(
    cplx *div_u, int du_n1, int du_n2, int nx_spec, int ny_spec, int n_k,
    int y_sp_st, int z_off, int nx, int nz, const real_t *ax, const real_t *bx,
    const real_t *ay, const real_t *by, const real_t *az, const real_t *bz) {
  process_spectral_010_bw<<<copy_grid(nx_spec, n_k), 16>>>(
      {div_u, du_n1, du_n2}, nx_spec, ny_spec, y_sp_st, z_off, nx, nz, ax, bx,
      ay, by, az, bz);
  X3D2_LAUNCH_RETURN();
}

// a_re and a_im are (a_n1, a_n2, a_n3, 5) and rewritten in place; off and
// inc map point j of the n-point system to y index inc*j + off (0-based).
extern "C" int x3d2_cuda_process_spectral_010_poisson(
    cplx *div_u, int du_n1, int du_n2, real_t *a_re, real_t *a_im, int a_n1,
    int a_n2, int a_n3, int off, int inc, int nx_spec, int n, int n_k,
    int z_off, int nx, int nz) {
  process_spectral_010_poisson<<<copy_grid(nx_spec, n_k), 16>>>(
      {div_u, du_n1, du_n2}, {a_re, a_n1, a_n2, a_n3}, {a_im, a_n1, a_n2, a_n3},
      off, inc, nx_spec, n, z_off, nx, nz);
  X3D2_LAUNCH_RETURN();
}

extern "C" int x3d2_cuda_process_spectral_fw(cplx *div_u, int du_n1, int du_n2,
                                             int nx_spec, int ny_spec, int n_k,
                                             int nx, int ny, int nz,
                                             const real_t *ax, const real_t *bx,
                                             const real_t *az,
                                             const real_t *bz) {
  process_spectral_fw<<<copy_grid(nx_spec, n_k), 16>>>(
      {div_u, du_n1, du_n2}, nx_spec, ny_spec, nx, ny, nz, ax, bx, az, bz);
  X3D2_LAUNCH_RETURN();
}

// mirror is (m_n1, m_n2, *) and mirror_plane (p_n1, *).
extern "C" int x3d2_cuda_process_spectral_pair_fw(
    cplx *div_u, int du_n1, int du_n2, const cplx *mirror, int m_n1, int m_n2,
    const cplx *mirror_plane, int p_n1, const cplx *waves, int w_n1, int w_n2,
    int nx_spec, int ny_spec, int n_k, int y_sp_st, int nx, int nz,
    const real_t *ay, const real_t *by) {
  process_spectral_pair_fw<<<copy_grid(nx_spec, n_k), 16>>>(
      {div_u, du_n1, du_n2}, {mirror, m_n1, m_n2}, {mirror_plane, p_n1, 1},
      {waves, w_n1, w_n2}, nx_spec, ny_spec, y_sp_st, nx, nz, ay, by);
  X3D2_LAUNCH_RETURN();
}

extern "C" int x3d2_cuda_process_spectral_pair_bw(
    cplx *div_u, int du_n1, int du_n2, const cplx *mirror, int m_n1, int m_n2,
    const cplx *mirror_plane, int p_n1, int nx_spec, int ny_spec, int n_k,
    int y_sp_st, int nx, int nz, const real_t *ax, const real_t *bx,
    const real_t *ay, const real_t *by, const real_t *az, const real_t *bz) {
  process_spectral_pair_bw<<<copy_grid(nx_spec, n_k), 16>>>(
      {div_u, du_n1, du_n2}, {mirror, m_n1, m_n2}, {mirror_plane, p_n1, 1},
      nx_spec, ny_spec, y_sp_st, nx, nz, ax, bx, ay, by, az, bz);
  X3D2_LAUNCH_RETURN();
}

// 110 case: every launch has a thread per x mode and a block per y mode.

extern "C" int x3d2_cuda_process_spectral_110_norm_z(
    cplx *div_u, int du_n1, int du_n2, int nz_h, int nx, int ny, int nz,
    int nx_glob, int ny_glob, const real_t *az, const real_t *bz) {
  process_spectral_110_norm_z<<<copy_grid(nx, ny), 16>>>(
      {div_u, du_n1, du_n2}, nz_h, nx, ny, nz, nx_glob, ny_glob, az, bz);
  X3D2_LAUNCH_RETURN();
}

extern "C" int x3d2_cuda_process_spectral_110_x_pair_fw(
    cplx *div_u, int du_n1, int du_n2, int nz_h, int nx, int ny, int x_sp_st,
    const real_t *ax, const real_t *bx) {
  process_spectral_110_x_pair<true><<<copy_grid(nx, ny), 16>>>(
      {div_u, du_n1, du_n2}, nz_h, nx, ny, x_sp_st, ax, bx);
  X3D2_LAUNCH_RETURN();
}

extern "C" int x3d2_cuda_process_spectral_110_x_pair_bw(
    cplx *div_u, int du_n1, int du_n2, int nz_h, int nx, int ny, int x_sp_st,
    const real_t *ax, const real_t *bx) {
  process_spectral_110_x_pair<false><<<copy_grid(nx, ny), 16>>>(
      {div_u, du_n1, du_n2}, nz_h, nx, ny, x_sp_st, ax, bx);
  X3D2_LAUNCH_RETURN();
}

extern "C" int x3d2_cuda_process_spectral_110_y_pair_fw(
    cplx *div_u, int du_n1, int du_n2, int nz_h, int nx, int ny, int y_sp_st,
    const real_t *ay, const real_t *by) {
  process_spectral_110_y_pair<true><<<copy_grid(nx, ny), 16>>>(
      {div_u, du_n1, du_n2}, nz_h, nx, ny, y_sp_st, ay, by);
  X3D2_LAUNCH_RETURN();
}

extern "C" int x3d2_cuda_process_spectral_110_y_pair_bw(
    cplx *div_u, int du_n1, int du_n2, int nz_h, int nx, int ny, int y_sp_st,
    const real_t *ay, const real_t *by) {
  process_spectral_110_y_pair<false><<<copy_grid(nx, ny), 16>>>(
      {div_u, du_n1, du_n2}, nz_h, nx, ny, y_sp_st, ay, by);
  X3D2_LAUNCH_RETURN();
}

extern "C" int x3d2_cuda_process_spectral_110_poisson(
    cplx *div_u, int du_n1, int du_n2, const cplx *waves, int w_n1, int w_n2,
    int nz_h, int nx, int ny) {
  process_spectral_110_poisson<<<copy_grid(nx, ny), 16>>>(
      {div_u, du_n1, du_n2}, {waves, w_n1, w_n2}, nz_h, nx, ny);
  X3D2_LAUNCH_RETURN();
}

// mirror is (m_n1, m_n2, *) and plane (p_n1, *).
extern "C" int x3d2_cuda_process_spectral_110_x_pair_fw_mirror(
    cplx *div_u, int du_n1, int du_n2, const cplx *mirror, int m_n1, int m_n2,
    const cplx *plane, int p_n1, int nz_h, int nx_l, int ny, int x_sp_st,
    const real_t *ax, const real_t *bx) {
  process_spectral_110_x_pair_mirror<true><<<copy_grid(nx_l, ny), 16>>>(
      {div_u, du_n1, du_n2}, {mirror, m_n1, m_n2}, {plane, p_n1, 1}, nz_h, nx_l,
      ny, x_sp_st, ax, bx);
  X3D2_LAUNCH_RETURN();
}

extern "C" int x3d2_cuda_process_spectral_110_x_pair_bw_mirror(
    cplx *div_u, int du_n1, int du_n2, const cplx *mirror, int m_n1, int m_n2,
    const cplx *plane, int p_n1, int nz_h, int nx_l, int ny, int x_sp_st,
    const real_t *ax, const real_t *bx) {
  process_spectral_110_x_pair_mirror<false><<<copy_grid(nx_l, ny), 16>>>(
      {div_u, du_n1, du_n2}, {mirror, m_n1, m_n2}, {plane, p_n1, 1}, nz_h, nx_l,
      ny, x_sp_st, ax, bx);
  X3D2_LAUNCH_RETURN();
}

extern "C" int x3d2_cuda_process_spectral_110_z_bw(cplx *div_u, int du_n1,
                                                   int du_n2, int nz_h, int nx,
                                                   int ny, const real_t *az,
                                                   const real_t *bz) {
  process_spectral_110_z_bw<<<copy_grid(nx, ny), 16>>>({div_u, du_n1, du_n2},
                                                       nz_h, nx, ny, az, bz);
  X3D2_LAUNCH_RETURN();
}
