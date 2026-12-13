// The Thomas algorithm for the compact schemes along an undecomposed pencil:
// build the right-hand side from the explicit stencil, eliminate forward and
// substitute backward, and for periodic lines apply the Sherman-Morrison
// correction. One thread per pencil lane i and one block per pencil group b;
// each thread solves its line j = 0..n-1 alone.
//
// u has n_rhs points along the pencil and du n_tds, but du must hold n_rhs:
// the forward sweep writes all n_rhs rows before the backward sweep reads
// back the first n_tds. The stencils are 9 wide (n_halo = 4): coeffs is the
// interior stencil and coeffs_s/coeffs_e, of shape (9, 4), the stencils of
// the first and last four rows.
//
// The arithmetic follows nvfortran's evaluation order, so the results are
// bitwise those of the CUDA Fortran kernels. The stencil sums are
// stencil_sum (see there); x - y*z fuses the product, and p1 - p2 of two
// products fuses the left one.
#include "common.cuh"

using namespace x3d2;

namespace {

constexpr int n_stencil = 9;

// One term c*u of a stencil sum.
struct Term {
  real_t c, u;
};

// The stencil sum t(0) + t(1) + ... + t(len-1) of the products c*u, as
// nvfortran evaluates the left-to-right Fortran sum: with contraction each
// product is fused into the running total; without it (Debug and
// X3D2_CUDA_NOFMA builds, at -O0 and -O3 alike) the sum is regrouped as
// (t0 + t1) + (((t2 + t3) + t4) + ... + t(len-1)), read from the SASS.
template <int len, typename Terms>
__device__ __forceinline__ real_t stencil_sum(Terms t) {
  static_assert(len >= 4, "stencil sums have at least four terms");
#ifdef X3D2_NO_FMAD
  Term a = t(2), b = t(3);
  real_t tail = a.c * a.u + b.c * b.u;
#pragma unroll
  for (int k = 4; k < len; ++k) {
    a = t(k);
    tail = tail + a.c * a.u;
  }
  a = t(0);
  b = t(1);
  return (a.c * a.u + b.c * b.u) + tail;
#else
  Term a = t(0);
  real_t acc = a.c * a.u;
#pragma unroll
  for (int k = 1; k < len; ++k) {
    a = t(k);
    acc = fma(a.c, a.u, acc);
  }
  return acc;
#endif
}

// Entry k of row r (0-based) of a (9, 4) boundary stencil array.
__device__ __forceinline__ real_t stencil(const real_t *c, int k, int r) {
  return load_ro(c + F2(k, r, n_stencil));
}

// Row r of the first four: stencil entries 4-r..8 on u(0..4+r).
template <int r>
__device__ __forceinline__ real_t start_row(const real_t *coeffs_s,
                                            PencilIn<real_t> u, int i, int b) {
  return stencil_sum<5 + r>(
      [&](int k) { return Term{stencil(coeffs_s, 4 - r + k, r), u(i, k, b)}; });
}

// Row r of the last four, at position j: stencil entries 0..7-r on
// u(j-4..j+3-r).
template <int r>
__device__ __forceinline__ real_t end_row(const real_t *coeffs_e,
                                          PencilIn<real_t> u, int i, int j,
                                          int b) {
  return stencil_sum<8 - r>(
      [&](int k) { return Term{stencil(coeffs_e, k, r), u(i, j - 4 + k, b)}; });
}

__global__ void der_univ_thom(Pencil<real_t> du, PencilIn<real_t> u, int n_tds,
                              int n_rhs, const real_t *__restrict__ coeffs_s,
                              const real_t *__restrict__ coeffs_e,
                              const real_t *__restrict__ coeffs,
                              const real_t *__restrict__ thom_f,
                              const real_t *__restrict__ thom_s,
                              const real_t *__restrict__ thom_w,
                              const real_t *__restrict__ strch) {
  const int i = threadIdx.x;
  const int b = blockIdx.x;

  real_t c[n_stencil];
#pragma unroll
  for (int k = 0; k < n_stencil; ++k) c[k] = coeffs[k];

  // The first four rows; row 0 has no elimination.
  real_t prev = start_row<0>(coeffs_s, u, i, b);
  du(i, 0, b) = prev;
  prev = fmadd(-prev, thom_s[1], start_row<1>(coeffs_s, u, i, b));
  du(i, 1, b) = prev;
  prev = fmadd(-prev, thom_s[2], start_row<2>(coeffs_s, u, i, b));
  du(i, 2, b) = prev;
  prev = fmadd(-prev, thom_s[3], start_row<3>(coeffs_s, u, i, b));
  du(i, 3, b) = prev;

  for (int j = 4; j < n_rhs - 4; ++j) {
    const real_t rhs = stencil_sum<n_stencil>(
        [&](int k) { return Term{c[k], u(i, j - 4 + k, b)}; });
    prev = fmadd(-prev, thom_s[j], rhs);
    du(i, j, b) = prev;
  }

  // The last four rows.
  int j = n_rhs - 4;
  prev = fmadd(-prev, thom_s[j], end_row<0>(coeffs_e, u, i, j, b));
  du(i, j, b) = prev;
  ++j;
  prev = fmadd(-prev, thom_s[j], end_row<1>(coeffs_e, u, i, j, b));
  du(i, j, b) = prev;
  ++j;
  prev = fmadd(-prev, thom_s[j], end_row<2>(coeffs_e, u, i, j, b));
  du(i, j, b) = prev;
  ++j;
  prev = fmadd(-prev, thom_s[j], end_row<3>(coeffs_e, u, i, j, b));
  du(i, j, b) = prev;

  // Backward substitution; du(j) = (du(j)*strch(j) - f(j)*du(j+1))*w(j).
  real_t next = du(i, n_tds - 1, b) * thom_w[n_tds - 1] * strch[n_tds - 1];
  du(i, n_tds - 1, b) = next;
  for (int j = n_tds - 2; j >= 0; --j) {
    next = fmadd(du(i, j, b), strch[j], -(thom_f[j] * next)) * thom_w[j];
    du(i, j, b) = next;
  }
}

__global__ void der_univ_thom_per(Pencil<real_t> du, PencilIn<real_t> u, int n,
                                  const real_t *__restrict__ coeffs,
                                  real_t alpha,
                                  const real_t *__restrict__ thom_f,
                                  const real_t *__restrict__ thom_s,
                                  const real_t *__restrict__ thom_w,
                                  const real_t *__restrict__ thom_p,
                                  const real_t *__restrict__ strch) {
  const int i = threadIdx.x;
  const int b = blockIdx.x;

  real_t c[n_stencil];
#pragma unroll
  for (int k = 0; k < n_stencil; ++k) c[k] = coeffs[k];

  // Row 0 has no elimination: thom_s(0) is zero, and du(n-1), which the
  // sweep would read, is not written yet (padded lanes can hold NaN).
  real_t prev = stencil_sum<n_stencil>(
      [&](int k) { return Term{c[k], u(i, (k - 4 + n) % n, b)}; });
  du(i, 0, b) = prev;

  for (int j = 1; j < n; ++j) {
    const real_t rhs = stencil_sum<n_stencil>(
        [&](int k) { return Term{c[k], u(i, (j - 4 + k + n) % n, b)}; });
    prev = fmadd(-prev, thom_s[j], rhs);
    du(i, j, b) = prev;
  }

  // Backward substitution; du(j) = (du(j) - f(j)*du(j+1))*w(j).
  real_t next = prev * thom_w[n - 1];
  const real_t du_last = next;
  du(i, n - 1, b) = next;
  for (int j = n - 2; j >= 0; --j) {
    next = fmadd(-thom_f[j], next, du(i, j, b)) * thom_w[j];
    du(i, j, b) = next;
  }

  // Sherman-Morrison: next is now du(0).
  const real_t ss = fmadd(-alpha, du_last, next) /
                    fmadd(-alpha, thom_p[n - 1], 1 + thom_p[0]);
  for (int j = 0; j < n; ++j)
    du(i, j, b) = fmadd(-ss, thom_p[j], du(i, j, b)) * strch[j];
}

}  // namespace

// du and u are (SZ, du_n2, n_groups) and (SZ, u_n2, n_groups) pencils; the
// coefficient arrays are those of cuda_tdsops_t.
extern "C" int x3d2_cuda_der_univ_thom(
    real_t *du, int du_n2, const real_t *u, int u_n2, int n_tds, int n_rhs,
    const real_t *coeffs_s, const real_t *coeffs_e, const real_t *coeffs,
    const real_t *thom_f, const real_t *thom_s, const real_t *thom_w,
    const real_t *strch, int n_groups) {
  der_univ_thom<<<n_groups, SZ>>>({du, du_n2}, {u, u_n2}, n_tds, n_rhs,
                                  coeffs_s, coeffs_e, coeffs, thom_f, thom_s,
                                  thom_w, strch);
  X3D2_LAUNCH_RETURN();
}

extern "C" int x3d2_cuda_der_univ_thom_per(
    real_t *du, int du_n2, const real_t *u, int u_n2, int n,
    const real_t *coeffs, real_t alpha, const real_t *thom_f,
    const real_t *thom_s, const real_t *thom_w, const real_t *thom_p,
    const real_t *strch, int n_groups) {
  der_univ_thom_per<<<n_groups, SZ>>>({du, du_n2}, {u, u_n2}, n, coeffs, alpha,
                                      thom_f, thom_s, thom_w, thom_p, strch);
  X3D2_LAUNCH_RETURN();
}
