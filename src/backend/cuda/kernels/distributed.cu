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

// The fused transport terms of one velocity component along a decomposed
// direction: the first phase of three distributed solves at once, d1(u)
// (du), d1(u*v) (dud) and d2(u) (d2u), sharing the loads of u and v, and
// then one second phase that combines them into
// r_du = -1/2*(v*du + dud) + nu*d2u. Each solve is der_univ_dist's.

// The coefficient arrays of one operator (cuda_tdsops_t).
struct DistOp {
  const real_t *coeffs_s, *coeffs_e, *coeffs, *fw, *bw, *af;
};

// The stencil sum of row coefficients c(k) on positions p0..p0+8 of u, or
// of u*v for the d1(u*v) solve, whose terms are (c*u)*v.
template <bool uv, typename Coef>
__device__ __forceinline__ real_t row_sum(Coef c, const LineWithHalos &u,
                                          const LineWithHalos &v, int i, int p0,
                                          int b) {
  return stencil_sum<n_stencil>([&](int k) {
    const real_t uk = u(i, p0 + k, b);
    if (uv) return Term{c(k) * uk, v(i, p0 + k, b)};
    return Term{c(k), uk};
  });
}

// One forward-elimination step of der_univ_dist: rows 0 and 1 are only
// scaled by af, the others eliminate with factor a.
__device__ __forceinline__ real_t eliminate(real_t rhs, real_t prev,
                                            const real_t *fw, real_t a, int j) {
  return fw[j] * fmadd(-a, prev, rhs);
}

__global__ void transeq_3fused_dist(
    Pencil<real_t> du, Pencil<real_t> dud, Pencil<real_t> d2u,
    Pencil<real_t> send_du_s, Pencil<real_t> send_du_e,
    Pencil<real_t> send_dud_s, Pencil<real_t> send_dud_e,
    Pencil<real_t> send_d2u_s, Pencil<real_t> send_d2u_e, LineWithHalos u,
    LineWithHalos v, int n_tds, DistOp o1, DistOp ouv, DistOp o2) {
  const int i = threadIdx.x;
  const int b = blockIdx.x;
  const int n_rhs = u.n_rhs;

  // The first four rows, from column r of coeffs_s.
  real_t p1 = 0, puv = 0, p2 = 0;
#pragma unroll
  for (int r = 0; r < 4; ++r) {
    auto cs = [&](const DistOp &o) {
      return [=](int k) { return stencil(o.coeffs_s, k, r); };
    };
    const real_t s1 = row_sum<false>(cs(o1), u, v, i, r - 4, b);
    const real_t suv = row_sum<true>(cs(ouv), u, v, i, r - 4, b);
    const real_t s2 = row_sum<false>(cs(o2), u, v, i, r - 4, b);
    if (r < 2) {
      p1 = s1 * o1.af[r];
      puv = suv * ouv.af[r];
      p2 = s2 * o2.af[r];
    } else {
      p1 = eliminate(s1, p1, o1.fw, o1.af[2], r);
      puv = eliminate(suv, puv, ouv.fw, ouv.af[2], r);
      p2 = eliminate(s2, p2, o2.fw, o2.af[2], r);
    }
    du(i, r, b) = p1;
    dud(i, r, b) = puv;
    d2u(i, r, b) = p2;
  }

  // The interior, with the bulk coefficients and the window u, v(j-4..j+4)
  // in registers.
  real_t c1[n_stencil], cuv[n_stencil], c2[n_stencil];
  real_t uw[n_stencil], vw[n_stencil];
#pragma unroll
  for (int k = 0; k < n_stencil; ++k) {
    c1[k] = o1.coeffs[k];
    cuv[k] = ouv.coeffs[k];
    c2[k] = o2.coeffs[k];
  }
#pragma unroll
  for (int k = 0; k < n_stencil - 1; ++k) {
    uw[k] = u.u(i, k, b);
    vw[k] = v.u(i, k, b);
  }
  const real_t a1 = o1.af[4], auv = ouv.af[4], a2 = o2.af[4];
  for (int j = 4; j < n_rhs - 4; ++j) {
    uw[n_stencil - 1] = u.u(i, j + 4, b);
    vw[n_stencil - 1] = v.u(i, j + 4, b);
    const real_t s1 =
        stencil_sum<n_stencil>([&](int k) { return Term{c1[k], uw[k]}; });
    const real_t suv = stencil_sum<n_stencil>(
        [&](int k) { return Term{cuv[k] * uw[k], vw[k]}; });
    const real_t s2 =
        stencil_sum<n_stencil>([&](int k) { return Term{c2[k], uw[k]}; });
    p1 = eliminate(s1, p1, o1.fw, a1, j);
    puv = eliminate(suv, puv, ouv.fw, auv, j);
    p2 = eliminate(s2, p2, o2.fw, a2, j);
    du(i, j, b) = p1;
    dud(i, j, b) = puv;
    d2u(i, j, b) = p2;
#pragma unroll
    for (int k = 0; k < n_stencil - 1; ++k) {
      uw[k] = uw[k + 1];
      vw[k] = vw[k + 1];
    }
  }

  // The last four rows, from column r of coeffs_e.
#pragma unroll
  for (int r = 0; r < 4; ++r) {
    const int j = n_rhs - 4 + r;
    auto ce = [&](const DistOp &o) {
      return [=](int k) { return stencil(o.coeffs_e, k, r); };
    };
    p1 = eliminate(row_sum<false>(ce(o1), u, v, i, j - 4, b), p1, o1.fw,
                   o1.af[j], j);
    puv = eliminate(row_sum<true>(ce(ouv), u, v, i, j - 4, b), puv, ouv.fw,
                    ouv.af[j], j);
    p2 = eliminate(row_sum<false>(ce(o2), u, v, i, j - 4, b), p2, o2.fw,
                   o2.af[j], j);
    du(i, j, b) = p1;
    dud(i, j, b) = puv;
    d2u(i, j, b) = p2;
  }

  send_du_e(i, 0, b) = du(i, n_tds - 1, b);
  send_dud_e(i, 0, b) = dud(i, n_tds - 1, b);
  send_d2u_e(i, 0, b) = d2u(i, n_tds - 1, b);

  // Backward pass of the hybrid algorithm, down to row 1.
  real_t n1 = du(i, n_tds - 2, b), nuv = dud(i, n_tds - 2, b),
         n2 = d2u(i, n_tds - 2, b);
  for (int j = n_tds - 3; j >= 1; --j) {
    n1 = fmadd(-o1.bw[j], n1, du(i, j, b));
    nuv = fmadd(-ouv.bw[j], nuv, dud(i, j, b));
    n2 = fmadd(-o2.bw[j], n2, d2u(i, j, b));
    du(i, j, b) = n1;
    dud(i, j, b) = nuv;
    d2u(i, j, b) = n2;
  }
  n1 = o1.fw[0] * fmadd(-o1.bw[0], n1, du(i, 0, b));
  nuv = ouv.fw[0] * fmadd(-ouv.bw[0], nuv, dud(i, 0, b));
  n2 = o2.fw[0] * fmadd(-o2.bw[0], n2, d2u(i, 0, b));
  du(i, 0, b) = n1;
  dud(i, 0, b) = nuv;
  d2u(i, 0, b) = n2;
  send_du_s(i, 0, b) = n1;
  send_dud_s(i, 0, b) = nuv;
  send_d2u_s(i, 0, b) = n2;
}

// The second-phase coefficient arrays of one operator.
struct SubsOp {
  const real_t *sa, *sc, *strch;
};

// The 2x2 systems of der_univ_subs: the line's first and last unknowns.
__device__ __forceinline__ void line_ends(const SubsOp &o, real_t d_first,
                                          real_t d_last, real_t recv_s,
                                          real_t recv_e, int n, real_t &x_s,
                                          real_t &x_e) {
  const real_t bl = o.sa[0];
  x_s = (1 / fmadd(-bl, bl, 1)) * fmadd(-bl, recv_s, d_first);
  const real_t ur = o.sc[n - 1];
  x_e = (1 / fmadd(-ur, ur, 1)) * fmadd(-ur, recv_e, d_last);
}

__global__ void transeq_3fused_subs(
    Pencil<real_t> r_du, PencilIn<real_t> conv, PencilIn<real_t> dud,
    PencilIn<real_t> d2u, PencilIn<real_t> recv_du_s,
    PencilIn<real_t> recv_du_e, PencilIn<real_t> recv_dud_s,
    PencilIn<real_t> recv_dud_e, PencilIn<real_t> recv_d2u_s,
    PencilIn<real_t> recv_d2u_e, int n, real_t nu, SubsOp o1, SubsOp ouv,
    SubsOp o2, const real_t *__restrict__ strch_cor) {
  const int i = threadIdx.x;
  const int b = blockIdx.x;

  real_t du_s, du_e, dud_s, dud_e, d2u_s, d2u_e;
  line_ends(o1, r_du(i, 0, b), r_du(i, n - 1, b), recv_du_s(i, 0, b),
            recv_du_e(i, 0, b), n, du_s, du_e);
  line_ends(ouv, dud(i, 0, b), dud(i, n - 1, b), recv_dud_s(i, 0, b),
            recv_dud_e(i, 0, b), n, dud_s, dud_e);
  line_ends(o2, d2u(i, 0, b), d2u(i, n - 1, b), recv_d2u_s(i, 0, b),
            recv_d2u_e(i, 0, b), n, d2u_s, d2u_e);

  // r_du = -1/2*(conv*du + dud) + nu*(d2u + du*strch_cor) at the ends,
  // where each derivative is its unknown times its stretching.
  auto end_value = [&](int j, real_t x1, real_t xuv, real_t x2) {
    const real_t s1 = x1 * o1.strch[j];
    const real_t adv =
        fmadd(xuv, ouv.strch[j], conv(i, j, b) * x1 * o1.strch[j]);
    const real_t visc = fmadd(s1, strch_cor[j], x2 * o2.strch[j]);
    return fmadd(nu, visc, real_t(-0.5) * adv);
  };
  r_du(i, 0, b) = end_value(0, du_s, dud_s, d2u_s);

  for (int j = 1; j < n - 1; ++j) {
    const real_t t1 =
        fmadd(-o1.sc[j], du_e, fmadd(-o1.sa[j], du_s, r_du(i, j, b))) *
        o1.strch[j];
    const real_t tuv =
        fmadd(-ouv.sc[j], dud_e, fmadd(-ouv.sa[j], dud_s, dud(i, j, b))) *
        ouv.strch[j];
    const real_t t2 =
        fmadd(t1, strch_cor[j],
              fmadd(-o2.sc[j], d2u_e, fmadd(-o2.sa[j], d2u_s, d2u(i, j, b))) *
                  o2.strch[j]);
    r_du(i, j, b) = fmadd(nu, t2, real_t(-0.5) * fmadd(conv(i, j, b), t1, tuv));
  }

  r_du(i, n - 1, b) = end_value(n - 1, du_e, dud_e, d2u_e);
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

// rows (nl, 2, np) holds the packed rows of the np slots of the system (the
// window of ranks it solves, m_dist_reduced), slot p's as rows 2p and 2p+1;
// the solve overwrites them. The factorisation is that of reduced_lu_t.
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

// The pentadiagonal compact solves of one subdomain (compact10_penta and
// pentadiag): the right-hand side from u and its halos as in der_univ_dist,
// then the banded LU solve. The lower factor has the bands faf (first) and
// fsa (second) and a unit diagonal; the upper one has the reciprocal
// diagonal ffr, the first band fbw and the constant second band beta, with
// beta_s in row 0 (the Neumann variants change it). The coefficient arrays
// are those of cuda_tdsops_t: ffr = dist_fw, faf = dist_af, fsa = dist_sa,
// fbw = dist_bw.
struct PentaLU {
  const real_t *ffr, *faf, *fsa, *fbw;
  real_t beta, beta_s;

  // x(j) of the upper solve from y(j) and the next two unknowns.
  __device__ __forceinline__ real_t back(real_t y, real_t x1, real_t x2,
                                         real_t b, int j) const {
    return fmadd(-b, x2, fmadd(-fbw[j], x1, y)) * ffr[j];
  }
};

// One lower-solve step: y(j) from the right-hand side and y(j-1), y(j-2).
__device__ __forceinline__ real_t penta_lower(const PentaLU &lu, real_t rhs,
                                              real_t y1, real_t y2, int j) {
  return fmadd(-lu.fsa[j], y2, fmadd(-lu.faf[j], y1, rhs));
}

// du = A^-1 rhs(u) on the line of lane i of group b, A without the corners.
__device__ __forceinline__ void penta_solve_line(
    Pencil<real_t> du, const LineWithHalos &u, int i, int b, int n_tds,
    const real_t *coeffs_s, const real_t *coeffs_e, const real_t *coeffs,
    const PentaLU &lu) {
  const int n_rhs = u.n_rhs;

  // The bulk stencil has 7 points, entries 1..7 of the 9.
  real_t c[n_stencil];
#pragma unroll
  for (int k = 0; k < n_stencil; ++k) c[k] = coeffs[k];

  // The right-hand side and the lower solve together, row by row.
  real_t y2 = start_row<0>(coeffs_s, u, i, b);
  du(i, 0, b) = y2;
  real_t y1 = fmadd(-lu.faf[1], y2, start_row<1>(coeffs_s, u, i, b));
  du(i, 1, b) = y1;
  auto step = [&](real_t rhs, int j) {
    const real_t y = penta_lower(lu, rhs, y1, y2, j);
    du(i, j, b) = y;
    y2 = y1;
    y1 = y;
  };
  step(start_row<2>(coeffs_s, u, i, b), 2);
  step(start_row<3>(coeffs_s, u, i, b), 3);
  for (int j = 4; j < n_rhs - 4; ++j)
    step(stencil_sum<7>(
             [&](int k) { return Term{c[k + 1], u.u(i, j - 3 + k, b)}; }),
         j);
  int j = n_rhs - 4;
  step(end_row<0>(coeffs_e, u, i, j, b), j);
  ++j;
  step(end_row<1>(coeffs_e, u, i, j, b), j);
  ++j;
  step(end_row<2>(coeffs_e, u, i, j, b), j);
  ++j;
  step(end_row<3>(coeffs_e, u, i, j, b), j);

  // The upper solve.
  real_t x2 = du(i, n_tds - 1, b) * lu.ffr[n_tds - 1];
  du(i, n_tds - 1, b) = x2;
  real_t x1 =
      fmadd(-lu.fbw[n_tds - 2], x2, du(i, n_tds - 2, b)) * lu.ffr[n_tds - 2];
  du(i, n_tds - 2, b) = x1;
  for (int j = n_tds - 3; j >= 1; --j) {
    const real_t x = lu.back(du(i, j, b), x1, x2, lu.beta, j);
    du(i, j, b) = x;
    x2 = x1;
    x1 = x;
  }
  du(i, 0, b) = lu.back(du(i, 0, b), x1, x2, lu.beta_s, 0);
}

__global__ void der_penta_full(Pencil<real_t> du, LineWithHalos u, int n_tds,
                               const real_t *__restrict__ coeffs_s,
                               const real_t *__restrict__ coeffs_e,
                               const real_t *__restrict__ coeffs, PentaLU lu) {
  penta_solve_line(du, u, threadIdx.x, blockIdx.x, n_tds, coeffs_s, coeffs_e,
                   coeffs, lu);
}

// The longest line of the periodic solve, whose corrections Z are kept in
// shared memory.
constexpr int penta_n_max = 1024;

// The periodic solve by Sherman-Morrison-Woodbury: the cyclic matrix is
// A + U C with U = [e_0 | e_1 | e_(n-2) | e_(n-1)] and C holding the six
// corner entries (alpha and lu.beta), so with Z = A^-1 U and y = A^-1 rhs,
// x = y - Z c where (I + C Z) c = C y. Lanes 0..3 compute the columns of Z,
// the same for every lane, and each lane then solves its 4x4 system.
__global__ void der_penta_periodic(Pencil<real_t> du, LineWithHalos u,
                                   int n_tds,
                                   const real_t *__restrict__ coeffs_s,
                                   const real_t *__restrict__ coeffs_e,
                                   const real_t *__restrict__ coeffs,
                                   PentaLU lu, real_t alpha) {
  __shared__ real_t z_sh[4][penta_n_max];
  const int i = threadIdx.x;
  const int b = blockIdx.x;

  penta_solve_line(du, u, i, b, n_tds, coeffs_s, coeffs_e, coeffs, lu);

  // Column k of Z = A^-1 e_p, the same solve as the lines'.
  if (i < 4) {
    real_t *z = z_sh[i];
    const int p = i < 2 ? i : n_tds - 4 + i;
    for (int j = 0; j < n_tds; ++j) z[j] = 0;
    z[p] = 1;
    z[1] = fmadd(-lu.faf[1], z[0], z[1]);
    for (int j = 2; j < n_tds; ++j)
      z[j] = penta_lower(lu, z[j], z[j - 1], z[j - 2], j);
    z[n_tds - 1] = z[n_tds - 1] * lu.ffr[n_tds - 1];
    z[n_tds - 2] = fmadd(-lu.fbw[n_tds - 2], z[n_tds - 1], z[n_tds - 2]) *
                   lu.ffr[n_tds - 2];
    for (int j = n_tds - 3; j >= 1; --j)
      z[j] = lu.back(z[j], z[j + 1], z[j + 2], lu.beta, j);
    z[0] = lu.back(z[0], z[1], z[2], lu.beta_s, 0);
  }
  __syncthreads();

  // M = I + C Z, row-major m[r][k].
  const int nl = n_tds - 1;
  const real_t beta = lu.beta;
  real_t m[4][4];
#pragma unroll
  for (int k = 0; k < 4; ++k) {
    const real_t *z = z_sh[k];
    m[0][k] = fmadd(alpha, z[nl], beta * z[nl - 1]);
    m[1][k] = beta * z[nl];
    m[2][k] = beta * z[0];
    m[3][k] = fmadd(beta, z[1], alpha * z[0]);
  }
  // The diagonal entries are 1 + beta*z + alpha*z, summed left to right.
  m[0][0] = fmadd(alpha, z_sh[0][nl], fmadd(beta, z_sh[0][nl - 1], 1));
  m[1][1] = fmadd(beta, z_sh[1][nl], 1);
  m[2][2] = fmadd(beta, z_sh[2][0], 1);
  m[3][3] = fmadd(beta, z_sh[3][1], fmadd(alpha, z_sh[3][0], 1));

  // Doolittle LU of M without pivoting, in place.
#pragma unroll
  for (int k = 0; k < 3; ++k) {
#pragma unroll
    for (int r = k + 1; r < 4; ++r) {
      m[r][k] = m[r][k] / m[k][k];
#pragma unroll
      for (int q = k + 1; q < 4; ++q)
        m[r][q] = fmadd(-m[r][k], m[k][q], m[r][q]);
    }
  }

  // c = M^-1 C y.
  const real_t y0 = du(i, 0, b), y1 = du(i, 1, b);
  const real_t yl1 = du(i, nl - 1, b), yl = du(i, nl, b);
  real_t t[4] = {fmadd(alpha, yl, beta * yl1), beta * yl, beta * y0,
                 fmadd(beta, y1, alpha * y0)};
#pragma unroll
  for (int r = 1; r < 4; ++r)
#pragma unroll
    for (int k = 0; k < r; ++k) t[r] = fmadd(-m[r][k], t[k], t[r]);
#pragma unroll
  for (int r = 3; r >= 0; --r) {
#pragma unroll
    for (int k = r + 1; k < 4; ++k) t[r] = fmadd(-m[r][k], t[k], t[r]);
    t[r] = t[r] / m[r][r];
  }

  // x = y - Z c.
  for (int j = 0; j < n_tds; ++j) {
    real_t x = du(i, j, b);
#pragma unroll
    for (int k = 0; k < 4; ++k) x = fmadd(-z_sh[k][j], t[k], x);
    du(i, j, b) = x;
  }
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

// The fused transport solves. du, dud and d2u share their padded length
// out_n2 (blocks of one allocator); u and v are the velocity component and
// the convecting velocity, with their halos. Each operator's coefficient
// arrays are those of its cuda_tdsops_t, in DistOp order.
extern "C" int x3d2_cuda_transeq_3fused_dist(
    real_t *du, real_t *dud, real_t *d2u, int out_n2, real_t *send_du_s,
    real_t *send_du_e, real_t *send_dud_s, real_t *send_dud_e,
    real_t *send_d2u_s, real_t *send_d2u_e, const real_t *u, int u_n2,
    const real_t *u_s, const real_t *u_e, const real_t *v, int v_n2,
    const real_t *v_s, const real_t *v_e, int n_tds, int n_rhs,
    const real_t *du_coeffs_s, const real_t *du_coeffs_e,
    const real_t *du_coeffs, const real_t *du_fw, const real_t *du_bw,
    const real_t *du_af, const real_t *dud_coeffs_s, const real_t *dud_coeffs_e,
    const real_t *dud_coeffs, const real_t *dud_fw, const real_t *dud_bw,
    const real_t *dud_af, const real_t *d2u_coeffs_s,
    const real_t *d2u_coeffs_e, const real_t *d2u_coeffs, const real_t *d2u_fw,
    const real_t *d2u_bw, const real_t *d2u_af, int n_groups) {
  const LineWithHalos lu{{u, u_n2}, {u_s, n_halo}, {u_e, n_halo}, n_rhs};
  const LineWithHalos lv{{v, v_n2}, {v_s, n_halo}, {v_e, n_halo}, n_rhs};
  const DistOp o1{du_coeffs_s, du_coeffs_e, du_coeffs, du_fw, du_bw, du_af};
  const DistOp ouv{dud_coeffs_s, dud_coeffs_e, dud_coeffs,
                   dud_fw,       dud_bw,       dud_af};
  const DistOp o2{d2u_coeffs_s, d2u_coeffs_e, d2u_coeffs,
                  d2u_fw,       d2u_bw,       d2u_af};
  transeq_3fused_dist<<<n_groups, SZ>>>(
      {du, out_n2}, {dud, out_n2}, {d2u, out_n2}, {send_du_s, 1},
      {send_du_e, 1}, {send_dud_s, 1}, {send_dud_e, 1}, {send_d2u_s, 1},
      {send_d2u_e, 1}, lu, lv, n_tds, o1, ouv, o2);
  X3D2_LAUNCH_RETURN();
}

// r_du holds du on entry; r_du, dud and d2u share their padded length
// out_n2, and conv (the convecting velocity) has conv_n2.
extern "C" int x3d2_cuda_transeq_3fused_subs(
    real_t *r_du, const real_t *dud, const real_t *d2u, int out_n2,
    const real_t *conv, int conv_n2, const real_t *recv_du_s,
    const real_t *recv_du_e, const real_t *recv_dud_s, const real_t *recv_dud_e,
    const real_t *recv_d2u_s, const real_t *recv_d2u_e, int n, real_t nu,
    const real_t *du_sa, const real_t *du_sc, const real_t *du_strch,
    const real_t *dud_sa, const real_t *dud_sc, const real_t *dud_strch,
    const real_t *d2u_sa, const real_t *d2u_sc, const real_t *d2u_strch,
    const real_t *d2u_strch_cor, int n_groups) {
  transeq_3fused_subs<<<n_groups, SZ>>>(
      {r_du, out_n2}, {conv, conv_n2}, {dud, out_n2}, {d2u, out_n2},
      {recv_du_s, 1}, {recv_du_e, 1}, {recv_dud_s, 1}, {recv_dud_e, 1},
      {recv_d2u_s, 1}, {recv_d2u_e, 1}, n, nu, {du_sa, du_sc, du_strch},
      {dud_sa, dud_sc, dud_strch}, {d2u_sa, d2u_sc, d2u_strch}, d2u_strch_cor);
  X3D2_LAUNCH_RETURN();
}

extern "C" int x3d2_cuda_pack_reduced_rows(real_t *rows, const real_t *d_s,
                                           const real_t *d_e, int nl) {
  pack_reduced_rows<<<ceil_div(nl, SZ), SZ>>>(rows, d_s, d_e, nl);
  X3D2_LAUNCH_RETURN();
}

// lo, den, cp and z have 2*np entries; me is the 0-based slot of this
// rank's rows.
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

// The pentadiagonal solves of one subdomain; du is (SZ, du_n2, n_groups)
// and u (SZ, u_n2, n_groups), with ffr = dist_fw, faf = dist_af,
// fsa = dist_sa and fbw = dist_bw of the cuda_tdsops_t.
extern "C" int x3d2_cuda_der_penta_full(
    real_t *du, int du_n2, const real_t *u, int u_n2, const real_t *u_s,
    const real_t *u_e, int n_tds, int n_rhs, const real_t *coeffs_s,
    const real_t *coeffs_e, const real_t *coeffs, const real_t *ffr,
    const real_t *faf, const real_t *fsa, const real_t *fbw, real_t beta,
    real_t beta_s, int n_groups) {
  const LineWithHalos line{{u, u_n2}, {u_s, n_halo}, {u_e, n_halo}, n_rhs};
  der_penta_full<<<n_groups, SZ>>>({du, du_n2}, line, n_tds, coeffs_s, coeffs_e,
                                   coeffs, {ffr, faf, fsa, fbw, beta, beta_s});
  X3D2_LAUNCH_RETURN();
}

// As x3d2_cuda_der_penta_full, for the cyclic matrix with corner entries
// alpha and beta; n_tds is at most penta_n_max.
extern "C" int x3d2_cuda_der_penta_periodic(
    real_t *du, int du_n2, const real_t *u, int u_n2, const real_t *u_s,
    const real_t *u_e, int n_tds, int n_rhs, const real_t *coeffs_s,
    const real_t *coeffs_e, const real_t *coeffs, const real_t *ffr,
    const real_t *faf, const real_t *fsa, const real_t *fbw, real_t beta,
    real_t beta_s, real_t alpha, int n_groups) {
  if (n_tds > penta_n_max) return (int)cudaErrorInvalidValue;
  const LineWithHalos line{{u, u_n2}, {u_s, n_halo}, {u_e, n_halo}, n_rhs};
  der_penta_periodic<<<n_groups, SZ>>>(
      {du, du_n2}, line, n_tds, coeffs_s, coeffs_e, coeffs,
      {ffr, faf, fsa, fbw, beta, beta_s}, alpha);
  X3D2_LAUNCH_RETURN();
}
