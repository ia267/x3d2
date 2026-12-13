// Reductions over pencil fields.
//
// The whole-field and slice reductions launch one thread per pencil lane,
// as a (n_i, ceil(n_j/SZ)) grid of SZ-thread blocks: lane i of block
// (b_i, b_j) is pencil line j = i + b_j*SZ < n_j of group b_i + b_j*n_i_pad.
// Each thread folds its line and adds it to a single device scalar with an
// atomic, so the order of the final sum, and its last bits, vary between
// runs. vector_norm_squared instead writes each line's sum for the host to
// add in a fixed order, and field_plane_sums sums in a fixed order: both
// are reproducible.
#include "common.cuh"

using namespace x3d2;

namespace {

__global__ void scalar_product(real_t *s, PencilIn<real_t> x,
                               PencilIn<real_t> y, int n, int n_i_pad,
                               int n_j) {
  const int i = threadIdx.x;
  int b;
  if (!pencil_line(n_i_pad, n_j, b)) return;

  real_t line_sum = 0;
  for (int j = 0; j < n; ++j) {
    line_sum += x(i, j, b) * y(i, j, b);
  }
  atomicAdd(s, line_sum);
}

// partial is (gridDim.y*SZ, n_i): the sum of line i + b_j*SZ of block
// column b_i, 0 past the last line.
__global__ void vector_norm_squared(real_t *partial, PencilIn<real_t> a,
                                    PencilIn<real_t> b_, PencilIn<real_t> c,
                                    int n, int n_i_pad, int n_j) {
  const int i = threadIdx.x;
  int b;
  real_t line_sum = 0;
  if (pencil_line(n_i_pad, n_j, b)) {
    for (int j = 0; j < n; ++j) {
      const real_t u = a(i, j, b), v = b_(i, j, b), w = c(i, j, b);
#ifdef X3D2_NO_FMAD
      // nvfortran's order without contraction, read from the PTX
      line_sum = (w * w + v * v) + (line_sum + u * u);
#else
      line_sum = fma(w, w, fma(v, v, fma(u, u, line_sum)));
#endif
    }
  }
  partial[i + blockIdx.y * SZ + (size_t)blockIdx.x * gridDim.y * SZ] = line_sum;
}

__global__ void field_max_sum(real_t *max_f, real_t *sum_f, PencilIn<real_t> f,
                              int n, int n_i_pad, int n_j) {
  const int i = threadIdx.x;
  int b;
  if (!pencil_line(n_i_pad, n_j, b)) return;

  real_t line_max = 0, line_sum = 0;
  for (int j = 0; j < n; ++j) {
    const real_t v = fabs(f(i, j, b));
    line_sum += v;
    line_max = fmax(line_max, v);
  }
  atomicAdd(sum_f, line_sum);
  atomic_max_real(max_f, line_max);
}

__global__ void volume_integral(real_t *s, PencilIn<real_t> f, int n,
                                int n_i_pad, int n_j) {
  const int i = threadIdx.x;
  int b;
  if (!pencil_line(n_i_pad, n_j, b)) return;

  real_t line_sum = 0;
  for (int j = 0; j < n; ++j) {
    line_sum += f(i, j, b);
  }
  atomicAdd(s, line_sum);
}

// Signed max and sum of the single point j = i_slice of every line.
__global__ void slice_max_sum(real_t *max_f, real_t *sum_f, PencilIn<real_t> f,
                              int i_slice, int n_i_pad, int n_j) {
  const int i = threadIdx.x;
  int b;
  if (!pencil_line(n_i_pad, n_j, b)) return;

  const real_t v = f(i, i_slice, b);
  atomicAdd(sum_f, v);
  atomic_max_real(max_f, v);
}

// Sum over (y, z) of w(y)*wz(z)*f(i_slice, y, z) of a DIR_X field, where
// the line is y and the group index b_i is z.
__global__ void x_slice_weighted_sum(real_t *sum_f, PencilIn<real_t> f,
                                     const real_t *__restrict__ w,
                                     const real_t *__restrict__ wz, int i_slice,
                                     int n_i_pad, int n_j) {
  const int i = threadIdx.x;
  int b;
  if (!pencil_line(n_i_pad, n_j, b)) return;

  const int j = i + blockIdx.y * SZ;
  atomicAdd(sum_f,
            load_ro(w + j) * load_ro(wz + blockIdx.x) * f(i, i_slice, b));
}

// First pass of field_plane_sums on a DIR_X field: partial(j, z) is the sum
// over x of line y = j at z. One thread per y; groups are ordered z fastest.
__global__ void field_plane_partial_sums(real_t *partial, PencilIn<real_t> f,
                                         int nx, int ny, int nz) {
  const int i = threadIdx.x;
  const int j = i + blockIdx.x * SZ;
  const int z = blockIdx.y;
  if (j >= ny) return;

  const int b = blockIdx.x * nz + z;
  real_t line_sum = 0;
  for (int k = 0; k < nx; ++k) {
    line_sum += f(i, k, b);
  }
  partial[F2(j, z, ny)] = line_sum;
}

// Second pass: sums(j) is the sum over z of partial(j, z), in order.
__global__ void field_plane_sums_reduce(real_t *sums,
                                        const real_t *__restrict__ partial,
                                        int ny, int nz) {
  const int j = threadIdx.x + blockIdx.x * blockDim.x;
  if (j >= ny) return;

  real_t plane_sum = 0;
  for (int z = 0; z < nz; ++z) {
    plane_sum += load_ro(partial + F2(j, z, ny));
  }
  sums[j] = plane_sum;
}

}  // namespace

// Launchers, called from Fortran (reductions.f90). The result scalars are
// device pointers that the caller has initialised; f_n2 is the
// dimension-2 extent of the (SZ, f_n2, *) field arrays, n the line length,
// n_j the number of lines per group and n_i (n_i_pad) the number of groups
// (in the padded layout). i_slice is 1-based, as in Fortran.

extern "C" int x3d2_cuda_scalar_product(real_t *s, const real_t *x,
                                        const real_t *y, int f_n2, int n,
                                        int n_i, int n_i_pad, int n_j) {
  scalar_product<<<line_grid(n_i, n_j), SZ>>>(s, {x, f_n2}, {y, f_n2}, n,
                                              n_i_pad, n_j);
  X3D2_LAUNCH_RETURN();
}

// partial is (ceil(n_j/SZ)*SZ, n_i); the caller adds its entries.
extern "C" int x3d2_cuda_vector_norm_squared(real_t *partial, const real_t *a,
                                             const real_t *b, const real_t *c,
                                             int f_n2, int n, int n_i,
                                             int n_i_pad, int n_j) {
  vector_norm_squared<<<line_grid(n_i, n_j), SZ>>>(
      partial, {a, f_n2}, {b, f_n2}, {c, f_n2}, n, n_i_pad, n_j);
  X3D2_LAUNCH_RETURN();
}

extern "C" int x3d2_cuda_field_max_sum(real_t *max_f, real_t *sum_f,
                                       const real_t *f, int f_n2, int n,
                                       int n_i, int n_i_pad, int n_j) {
  field_max_sum<<<line_grid(n_i, n_j), SZ>>>(max_f, sum_f, {f, f_n2}, n,
                                             n_i_pad, n_j);
  X3D2_LAUNCH_RETURN();
}

extern "C" int x3d2_cuda_volume_integral(real_t *s, const real_t *f, int f_n2,
                                         int n, int n_i, int n_i_pad, int n_j) {
  volume_integral<<<line_grid(n_i, n_j), SZ>>>(s, {f, f_n2}, n, n_i_pad, n_j);
  X3D2_LAUNCH_RETURN();
}

extern "C" int x3d2_cuda_slice_max_sum(real_t *max_f, real_t *sum_f,
                                       const real_t *f, int f_n2, int i_slice,
                                       int n_i, int n_i_pad, int n_j) {
  slice_max_sum<<<line_grid(n_i, n_j), SZ>>>(max_f, sum_f, {f, f_n2},
                                             i_slice - 1, n_i_pad, n_j);
  X3D2_LAUNCH_RETURN();
}

extern "C" int x3d2_cuda_x_slice_weighted_sum(real_t *sum_f, const real_t *f,
                                              int f_n2, const real_t *w,
                                              const real_t *wz, int i_slice,
                                              int n_i, int n_i_pad, int n_j) {
  x_slice_weighted_sum<<<line_grid(n_i, n_j), SZ>>>(sum_f, {f, f_n2}, w, wz,
                                                    i_slice - 1, n_i_pad, n_j);
  X3D2_LAUNCH_RETURN();
}

// sums(1:ny) of a DIR_X field f(SZ, f_n2, *) of real size (nx, ny, nz);
// partial is ny*nz device scratch.
extern "C" int x3d2_cuda_field_plane_sums(real_t *sums, real_t *partial,
                                          const real_t *f, int f_n2, int nx,
                                          int ny, int nz) {
  field_plane_partial_sums<<<dim3(ceil_div(ny, SZ), nz), SZ>>>(
      partial, {f, f_n2}, nx, ny, nz);
  const int threads = 64;
  field_plane_sums_reduce<<<ceil_div(ny, threads), threads>>>(sums, partial, ny,
                                                              nz);
  X3D2_LAUNCH_RETURN();
}
