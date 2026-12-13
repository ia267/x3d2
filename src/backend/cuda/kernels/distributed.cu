// The distributed compact solve along a decomposed direction: the first
// phase (der_univ_dist) builds the right-hand side from the local points and
// the neighbours' halos and eliminates locally, leaving each line's first
// and last values to couple the ranks; the second phase (der_univ_subs, or
// der_univ_subs_exact after the exact reduced solve) substitutes the
// coupling unknowns back. One thread per pencil lane i and one block per
// pencil group b; each thread solves its line j = 0..n-1 alone.
//
// Fields are (SZ, n2, n_groups) pencils. The halos u_s and u_e are
// (SZ, 4, n_groups): u_s holds the 4 points before this rank's first, u_e
// the 4 after its last. The send and receive buffers of the coupling values
// are (SZ, 1, n_groups).
//
// The arithmetic follows nvfortran's evaluation order, so the results are
// bitwise those of the CUDA Fortran kernels: the stencil sums are
// stencil_sum (common.cuh), and x - y*z fuses the product.
#include "common.cuh"

using namespace x3d2;

namespace {

// The halos are (SZ, n_halo, n_groups).
constexpr int n_halo = 4;

// u at position p of the line, p in [-4, n_rhs + 4): the halos hold the
// points beyond either end.
struct LineWithHalos {
  PencilIn<real_t> u, u_s, u_e;
  int n_rhs;
  __device__ __forceinline__ real_t operator()(int i, int p, int b) const {
    if (p < 0) return u_s(i, p + n_halo, b);
    if (p >= n_rhs) return u_e(i, p - n_rhs, b);
    return u(i, p, b);
  }
};

// Row r of the first four: coeffs_s(:, r) on positions r-4..r+4.
template <int r>
__device__ __forceinline__ real_t start_row(const real_t *coeffs_s,
                                            const LineWithHalos &u, int i,
                                            int b) {
  return stencil_sum<n_stencil>(
      [&](int k) { return Term{stencil(coeffs_s, k, r), u(i, r - 4 + k, b)}; });
}

// Row r of the last four, at position j: coeffs_e(:, r) on j-4..j+4.
template <int r>
__device__ __forceinline__ real_t end_row(const real_t *coeffs_e,
                                          const LineWithHalos &u, int i, int j,
                                          int b) {
  return stencil_sum<n_stencil>(
      [&](int k) { return Term{stencil(coeffs_e, k, r), u(i, j - 4 + k, b)}; });
}

__global__ void der_univ_dist(Pencil<real_t> du, Pencil<real_t> send_u_s,
                              Pencil<real_t> send_u_e, LineWithHalos u,
                              int n_tds, const real_t *__restrict__ coeffs_s,
                              const real_t *__restrict__ coeffs_e,
                              const real_t *__restrict__ coeffs,
                              const real_t *__restrict__ ffr,
                              const real_t *__restrict__ fbc,
                              const real_t *__restrict__ faf) {
  const int i = threadIdx.x;
  const int b = blockIdx.x;
  const int n_rhs = u.n_rhs;

  real_t c[n_stencil];
#pragma unroll
  for (int k = 0; k < n_stencil; ++k) c[k] = coeffs[k];

  // The first four rows: rows 0 and 1 are only scaled, and rows 2 and 3
  // both eliminate with faf(2).
  du(i, 0, b) = start_row<0>(coeffs_s, u, i, b) * faf[0];
  real_t prev = start_row<1>(coeffs_s, u, i, b) * faf[1];
  du(i, 1, b) = prev;
  prev = ffr[2] * fmadd(-faf[2], prev, start_row<2>(coeffs_s, u, i, b));
  du(i, 2, b) = prev;
  prev = ffr[3] * fmadd(-faf[2], prev, start_row<3>(coeffs_s, u, i, b));
  du(i, 3, b) = prev;

  const real_t alpha = faf[4];
  for (int j = 4; j < n_rhs - 4; ++j) {
    const real_t rhs = stencil_sum<n_stencil>(
        [&](int k) { return Term{c[k], u.u(i, j - 4 + k, b)}; });
    prev = ffr[j] * fmadd(-alpha, prev, rhs);
    du(i, j, b) = prev;
  }

  // The last four rows.
  int j = n_rhs - 4;
  prev = ffr[j] * fmadd(-faf[j], prev, end_row<0>(coeffs_e, u, i, j, b));
  du(i, j, b) = prev;
  ++j;
  prev = ffr[j] * fmadd(-faf[j], prev, end_row<1>(coeffs_e, u, i, j, b));
  du(i, j, b) = prev;
  ++j;
  prev = ffr[j] * fmadd(-faf[j], prev, end_row<2>(coeffs_e, u, i, j, b));
  du(i, j, b) = prev;
  ++j;
  prev = ffr[j] * fmadd(-faf[j], prev, end_row<3>(coeffs_e, u, i, j, b));
  du(i, j, b) = prev;

  send_u_e(i, 0, b) = du(i, n_tds - 1, b);

  // Backward pass of the hybrid algorithm, down to row 1; row n_tds - 2
  // starts it unchanged.
  real_t next = du(i, n_tds - 2, b);
  for (int j = n_tds - 3; j >= 1; --j) {
    next = fmadd(-fbc[j], next, du(i, j, b));
    du(i, j, b) = next;
  }
  const real_t first = ffr[0] * fmadd(-fbc[0], next, du(i, 0, b));
  du(i, 0, b) = first;
  send_u_s(i, 0, b) = first;
}

// The second phase from the line's first and last unknowns du_s and du_e:
// du(j) = (du(j) - sa(j)*du_s - sc(j)*du_e)*strch(j) inside, and the ends
// set to the unknowns.
__device__ __forceinline__ void substitute(Pencil<real_t> du, int i, int b,
                                           int n, real_t du_s, real_t du_e,
                                           const real_t *dist_sa,
                                           const real_t *dist_sc,
                                           const real_t *strch) {
  du(i, 0, b) = du_s * strch[0];
  for (int j = 1; j < n - 1; ++j)
    du(i, j, b) =
        fmadd(-dist_sc[j], du_e, fmadd(-dist_sa[j], du_s, du(i, j, b))) *
        strch[j];
  du(i, n - 1, b) = du_e * strch[n - 1];
}

__global__ void der_univ_subs(Pencil<real_t> du, PencilIn<real_t> recv_u_s,
                              PencilIn<real_t> recv_u_e, int n,
                              const real_t *__restrict__ dist_sa,
                              const real_t *__restrict__ dist_sc,
                              const real_t *__restrict__ strch) {
  const int i = threadIdx.x;
  const int b = blockIdx.x;

  // The 2x2 system of each end, valid for the symmetric Toeplitz interior
  // (see the CUDA Fortran original): at the start bl is known and ur
  // assumed equal, at the end the other way round.
  real_t bl = dist_sa[0];
  real_t recp = 1 / fmadd(-bl, bl, 1);
  const real_t du_s = recp * fmadd(-bl, recv_u_s(i, 0, b), du(i, 0, b));

  const real_t ur = dist_sc[n - 1];
  recp = 1 / fmadd(-ur, ur, 1);
  const real_t du_e = recp * fmadd(-ur, recv_u_e(i, 0, b), du(i, n - 1, b));

  substitute(du, i, b, n, du_s, du_e, dist_sa, dist_sc, strch);
}

__global__ void der_univ_subs_exact(Pencil<real_t> du, PencilIn<real_t> x_s,
                                    PencilIn<real_t> x_e, int n,
                                    const real_t *__restrict__ dist_sa,
                                    const real_t *__restrict__ dist_sc,
                                    const real_t *__restrict__ strch) {
  const int i = threadIdx.x;
  const int b = blockIdx.x;
  substitute(du, i, b, n, x_s(i, 0, b), x_e(i, 0, b), dist_sa, dist_sc, strch);
}

// The exact reduced solve (m_cuda_dist_reduced): one thread per line l of
// the nl lines, l = i + SZ*b of the (SZ, 1, n_groups) buffers.

// This rank's first values, then its last values: rows (nl, 2).
__global__ void pack_reduced_rows(real_t *__restrict__ rows,
                                  const real_t *__restrict__ d_s,
                                  const real_t *__restrict__ d_e, int nl) {
  const int l = threadIdx.x + blockIdx.x * blockDim.x;
  if (l >= nl) return;
  rows[l] = d_s[l];
  rows[l + nl] = d_e[l];
}

// rows (nl, 2, np) holds every rank's packed rows, rank p's as rows 2p and
// 2p+1 of the system; the solve overwrites them. The factorisation is that
// of reduced_lu_t (m_dist_reduced).
__global__ void solve_reduced_lines(
    real_t *__restrict__ x_s, real_t *__restrict__ x_e,
    real_t *__restrict__ rows, const real_t *__restrict__ lo,
    const real_t *__restrict__ den, const real_t *__restrict__ cp,
    const real_t *__restrict__ z, real_t corner_g, real_t zfac, int np, int me,
    int nl) {
  const int l = threadIdx.x + blockIdx.x * blockDim.x;
  if (l >= nl) return;
  // Row q of the system for this line.
  auto row = [&](int q) -> real_t & { return rows[l + (ptrdiff_t)nl * q]; };

  // Forward sweep, carrying the previous row in r.
  real_t r = 0;
  for (int q = 0; q < 2 * np; ++q) {
    r = fmadd(-lo[q], r, row(q)) / den[q];
    row(q) = r;
  }

  // Backward sweep; r enters as the last row, which is final.
  for (int q = 2 * np - 2; q >= 0; --q) {
    r = fmadd(-cp[q], r, row(q));
    row(q) = r;
  }

  // Sherman-Morrison correction; r is now row 0.
  const real_t fact = fmadd(corner_g, row(2 * np - 1), r) / zfac;
  x_s[l] = fmadd(-fact, z[2 * me], row(2 * me));
  x_e[l] = fmadd(-fact, z[2 * me + 1], row(2 * me + 1));
}

}  // namespace

// du is (SZ, du_n2, n_groups) and u (SZ, u_n2, n_groups); the coefficient
// arrays are those of cuda_tdsops_t (dist_fw = ffr, dist_bw = fbc,
// dist_af = faf).
extern "C" int x3d2_cuda_der_univ_dist(
    real_t *du, int du_n2, real_t *send_u_s, real_t *send_u_e, const real_t *u,
    int u_n2, const real_t *u_s, const real_t *u_e, int n_tds, int n_rhs,
    const real_t *coeffs_s, const real_t *coeffs_e, const real_t *coeffs,
    const real_t *ffr, const real_t *fbc, const real_t *faf, int n_groups) {
  const LineWithHalos line{{u, u_n2}, {u_s, n_halo}, {u_e, n_halo}, n_rhs};
  der_univ_dist<<<n_groups, SZ>>>({du, du_n2}, {send_u_s, 1}, {send_u_e, 1},
                                  line, n_tds, coeffs_s, coeffs_e, coeffs, ffr,
                                  fbc, faf);
  X3D2_LAUNCH_RETURN();
}

extern "C" int x3d2_cuda_der_univ_subs(real_t *du, int du_n2,
                                       const real_t *recv_u_s,
                                       const real_t *recv_u_e, int n,
                                       const real_t *dist_sa,
                                       const real_t *dist_sc,
                                       const real_t *strch, int n_groups) {
  der_univ_subs<<<n_groups, SZ>>>({du, du_n2}, {recv_u_s, 1}, {recv_u_e, 1}, n,
                                  dist_sa, dist_sc, strch);
  X3D2_LAUNCH_RETURN();
}

extern "C" int x3d2_cuda_der_univ_subs_exact(
    real_t *du, int du_n2, const real_t *x_s, const real_t *x_e, int n,
    const real_t *dist_sa, const real_t *dist_sc, const real_t *strch,
    int n_groups) {
  der_univ_subs_exact<<<n_groups, SZ>>>({du, du_n2}, {x_s, 1}, {x_e, 1}, n,
                                        dist_sa, dist_sc, strch);
  X3D2_LAUNCH_RETURN();
}

extern "C" int x3d2_cuda_pack_reduced_rows(real_t *rows, const real_t *d_s,
                                           const real_t *d_e, int nl) {
  pack_reduced_rows<<<ceil_div(nl, SZ), SZ>>>(rows, d_s, d_e, nl);
  X3D2_LAUNCH_RETURN();
}

// lo, den, cp and z have 2*np entries; me is this rank's 0-based position
// along the direction.
extern "C" int x3d2_cuda_solve_reduced_lines(real_t *x_s, real_t *x_e,
                                             real_t *rows, const real_t *lo,
                                             const real_t *den,
                                             const real_t *cp, const real_t *z,
                                             real_t corner_g, real_t zfac,
                                             int np, int me, int nl) {
  solve_reduced_lines<<<ceil_div(nl, SZ), SZ>>>(x_s, x_e, rows, lo, den, cp, z,
                                                corner_g, zfac, np, me, nl);
  X3D2_LAUNCH_RETURN();
}
