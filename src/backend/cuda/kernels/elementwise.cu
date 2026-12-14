// Element-wise operations on pencil fields: one thread per pencil lane i and
// one block per pencil group b, looping over the pencil direction j. Each
// array is (SZ, n2, *) with its own n2.
#include "common.cuh"

using namespace x3d2;

namespace {

__global__ void copy(int n, Pencil<real_t> dst, PencilIn<real_t> src) {
  const int i = threadIdx.x;
  const int b = blockIdx.x;

  for (int j = 0; j < n; ++j) {
    dst(i, j, b) = src(i, j, b);
  }
}

__global__ void axpby(int n, real_t alpha, PencilIn<real_t> x, real_t beta,
                      Pencil<real_t> y) {
  const int i = threadIdx.x;
  const int b = blockIdx.x;

  // Written beta*y + alpha*x so that nvcc, which fuses the first product
  // into the FMA, contracts like nvfortran does alpha*x + beta*y: alpha*x
  // rounded, beta*y fused. The A/B test checks the two bitwise.
  for (int j = 0; j < n; ++j) {
    y(i, j, b) = beta * y(i, j, b) + alpha * x(i, j, b);
  }
}

__global__ void pwmul(Pencil<real_t> y, PencilIn<real_t> x, int n) {
  const int i = threadIdx.x;
  const int b = blockIdx.x;

  for (int j = 0; j < n; ++j) {
    y(i, j, b) = y(i, j, b) * x(i, j, b);
  }
}

__global__ void buffer_copy(Pencil<real_t> u_send_s, Pencil<real_t> u_send_e,
                            PencilIn<real_t> u, int n, int n_halo) {
  const int i = threadIdx.x;
  const int b = blockIdx.x;

  for (int j = 0; j < n_halo; ++j) {
    u_send_s(i, j, b) = u(i, j, b);
    u_send_e(i, j, b) = u(i, n - n_halo + j, b);
  }
}

__global__ void field_scale(Pencil<real_t> f, real_t alpha, int n) {
  const int i = threadIdx.x;
  const int b = blockIdx.x;

  for (int j = 0; j < n; ++j) {
    f(i, j, b) = alpha * f(i, j, b);
  }
}

__global__ void field_shift(Pencil<real_t> f, real_t c, int n) {
  const int i = threadIdx.x;
  const int b = blockIdx.x;

  for (int j = 0; j < n; ++j) {
    f(i, j, b) = f(i, j, b) + c;
  }
}

// d2u += correct(j)*du: the grid-stretching correction of a second
// derivative, with one coefficient per point j along the pencil.
__global__ void stretch_correct_add(Pencil<real_t> d2u, PencilIn<real_t> du,
                                    const real_t *__restrict__ correct,
                                    int n) {
  const int i = threadIdx.x;
  const int b = blockIdx.x;

  for (int j = 0; j < n; ++j) {
    d2u(i, j, b) = d2u(i, j, b) + load_ro(correct + j) * du(i, j, b);
  }
}

// Sets n elements to c, one element per thread over a grid-stride loop
__global__ void fill(real_t *a, long long n, real_t c) {
  for (long long k = blockIdx.x * (long long)blockDim.x + threadIdx.x; k < n;
       k += (long long)gridDim.x * blockDim.x)
    a[k] = c;
}

}  // namespace

// Launchers, called from Fortran (elementwise.f90). Each takes raw device
// pointers with the n2 extent of each array, and launches one block of SZ
// threads per pencil group.

extern "C" int x3d2_cuda_copy(int n, real_t *dst, int dst_n2,
                              const real_t *src, int src_n2, int n_groups) {
  copy<<<n_groups, SZ>>>(n, {dst, dst_n2}, {src, src_n2});
  X3D2_LAUNCH_RETURN();
}

extern "C" int x3d2_cuda_axpby(int n, real_t alpha, const real_t *x,
                               int x_n2, real_t beta, real_t *y, int y_n2,
                               int n_groups) {
  axpby<<<n_groups, SZ>>>(n, alpha, {x, x_n2}, beta, {y, y_n2});
  X3D2_LAUNCH_RETURN();
}

extern "C" int x3d2_cuda_pwmul(real_t *y, int y_n2, const real_t *x,
                               int x_n2, int n, int n_groups) {
  pwmul<<<n_groups, SZ>>>({y, y_n2}, {x, x_n2}, n);
  X3D2_LAUNCH_RETURN();
}

// u_send_s and u_send_e share the shape (SZ, send_n2, *).
extern "C" int x3d2_cuda_buffer_copy(real_t *u_send_s, real_t *u_send_e,
                                     int send_n2, const real_t *u, int u_n2,
                                     int n, int n_halo, int n_groups) {
  buffer_copy<<<n_groups, SZ>>>({u_send_s, send_n2}, {u_send_e, send_n2},
                                {u, u_n2}, n, n_halo);
  X3D2_LAUNCH_RETURN();
}

extern "C" int x3d2_cuda_field_scale(real_t *f, int f_n2, real_t alpha,
                                     int n, int n_groups) {
  field_scale<<<n_groups, SZ>>>({f, f_n2}, alpha, n);
  X3D2_LAUNCH_RETURN();
}

extern "C" int x3d2_cuda_field_shift(real_t *f, int f_n2, real_t c, int n,
                                     int n_groups) {
  field_shift<<<n_groups, SZ>>>({f, f_n2}, c, n);
  X3D2_LAUNCH_RETURN();
}

extern "C" int x3d2_cuda_stretch_correct_add(real_t *d2u, int d2u_n2,
                                             const real_t *du, int du_n2,
                                             const real_t *correct, int n,
                                             int n_groups) {
  stretch_correct_add<<<n_groups, SZ>>>({d2u, d2u_n2}, {du, du_n2}, correct, n);
  X3D2_LAUNCH_RETURN();
}

// The whole storage of a field block, padding included
extern "C" int x3d2_cuda_fill(real_t *a, long long n, real_t c) {
  if (n <= 0) return (int)cudaSuccess;
  const int threads = 256;
  const long long blocks = (n + threads - 1) / threads;
  fill<<<(int)(blocks < 65535 ? blocks : 65535), threads>>>(a, n, c);
  X3D2_LAUNCH_RETURN();
}
