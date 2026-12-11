// Labelled-region and point-source kernels: the actuator disc (labelled
// sums and axpy) and actuator line (point sampling, Gaussian sources)
// turbine models.
//
// The labelled kernels run one thread per pencil line of a DIR_X field, as
// the reductions do (reductions.cu). The point kernels address a DIR_X
// field by VERT position: x is along the pencil, y is split into SZ-lane
// blocks and z runs fastest among the groups, so the point (x, y, z), all
// 0-based and local, is f(y % SZ, x, z + (y / SZ)*n_i_pad).
#include "common.cuh"

using namespace x3d2;

namespace {

// The local and global VERT grid of this rank, for the point kernels.
struct LocalGrid {
  real_t d[3];  // grid spacing
  int n[3];     // local VERT dims
  int g[3];     // global VERT dims
  int o[3];     // offset of this rank in the global grid
  bool p[3];    // periodic
  int n_i_pad;  // padded number of z groups
};

// The 0-based label at a point, or -1 for the points outside [1, n_label].
__device__ __forceinline__ int label_index(real_t label, int n_label) {
  const int l = fortran_nint(label);
  return (l < 1 || l > n_label) ? -1 : l - 1;
}

// s(:, l) += sums of g*a, g*b and g*c over the points labelled l. Each
// thread accumulates runs of equal labels along its line and flushes a run
// when the label changes, so the atomics scale with the label changes
// rather than the points.
__global__ void labelled_sums(real_t *s, PencilIn<real_t> g,
                              PencilIn<real_t> label, PencilIn<real_t> a,
                              PencilIn<real_t> b_, PencilIn<real_t> c,
                              int n_label, int n, int n_i_pad, int n_j) {
  const int i = threadIdx.x;
  int b;
  if (!pencil_line(n_i_pad, n_j, b)) return;

  int l_run = -1;
  real_t sum_a = 0, sum_b = 0, sum_c = 0;
  for (int j = 0; j < n; ++j) {
    const int l = label_index(label(i, j, b), n_label);
    if (l != l_run) {
      if (l_run >= 0) {
        atomicAdd(s + F2(0, l_run, 3), sum_a);
        atomicAdd(s + F2(1, l_run, 3), sum_b);
        atomicAdd(s + F2(2, l_run, 3), sum_c);
      }
      l_run = l;
      sum_a = 0;
      sum_b = 0;
      sum_c = 0;
    }
    if (l >= 0) {
      const real_t gv = g(i, j, b);
      sum_a = fmadd(gv, a(i, j, b), sum_a);
      sum_b = fmadd(gv, b_(i, j, b), sum_b);
      sum_c = fmadd(gv, c(i, j, b), sum_c);
    }
  }
  if (l_run >= 0) {
    atomicAdd(s + F2(0, l_run, 3), sum_a);
    atomicAdd(s + F2(1, l_run, 3), sum_b);
    atomicAdd(s + F2(2, l_run, 3), sum_c);
  }
}

// a, b, c += coeffs(:, l)*g at the points labelled l.
__global__ void labelled_axpy(const real_t *__restrict__ coeffs,
                              PencilIn<real_t> g, PencilIn<real_t> label,
                              Pencil<real_t> a, Pencil<real_t> b_,
                              Pencil<real_t> c, int n_label, int n, int n_i_pad,
                              int n_j) {
  const int i = threadIdx.x;
  int b;
  if (!pencil_line(n_i_pad, n_j, b)) return;

  for (int j = 0; j < n; ++j) {
    const int l = label_index(label(i, j, b), n_label);
    if (l < 0) continue;
    const real_t gv = g(i, j, b);
    a(i, j, b) = fmadd(load_ro(coeffs + F2(0, l, 3)), gv, a(i, j, b));
    b_(i, j, b) = fmadd(load_ro(coeffs + F2(1, l, 3)), gv, b_(i, j, b));
    c(i, j, b) = fmadd(load_ro(coeffs + F2(2, l, 3)), gv, c(i, j, b));
  }
}

// Local 0-based index along direction d of the 0-based global index gi,
// wrapped when periodic; -1 when it is off this rank or outside the domain.
__device__ __forceinline__ int local_index(const LocalGrid &grid, int d,
                                           int gi) {
  if (grid.p[d]) gi = fortran_modulo(gi, grid.g[d]);
  const int l = gi - grid.o[d];
  return (gi < 0 || gi >= grid.g[d] || l < 0 || l >= grid.n[d]) ? -1 : l;
}

// The group of local point (y, z) in DIR_X storage.
__device__ __forceinline__ int x_group(const LocalGrid &grid, int y, int z) {
  return z + (y / SZ) * grid.n_i_pad;
}

// vals(:, p) = this rank's part of the trilinear interpolation of a, b and
// c at points(:, p), one thread per point; see field_sample_points.
__global__ void sample_points(real_t *vals, const real_t *__restrict__ points,
                              PencilIn<real_t> a, PencilIn<real_t> b,
                              PencilIn<real_t> c, int n_points,
                              LocalGrid grid) {
  const int p = threadIdx.x + blockIdx.x * blockDim.x;
  if (p >= n_points) return;

  real_t f[3];
  int i0[3];
  for (int d = 0; d < 3; ++d) {
    f[d] = load_ro(points + F2(d, p, 3)) / grid.d[d];
    i0[d] = (int)floor(f[d]);
    f[d] = f[d] - to_real(i0[d]);
  }

  real_t sa = 0, sb = 0, sc = 0;
  for (int o3 = 0; o3 < 2; ++o3) {
    const int z = local_index(grid, 2, i0[2] + o3);
    if (z < 0) continue;
    for (int o2 = 0; o2 < 2; ++o2) {
      const int y = local_index(grid, 1, i0[1] + o2);
      if (y < 0) continue;
      for (int o1 = 0; o1 < 2; ++o1) {
        const int x = local_index(grid, 0, i0[0] + o1);
        if (x < 0) continue;
        const real_t w = (o1 == 1 ? f[0] : 1 - f[0]) *
                         (o2 == 1 ? f[1] : 1 - f[1]) *
                         (o3 == 1 ? f[2] : 1 - f[2]);
        const int i = y % SZ, b_ = x_group(grid, y, z);
        sa = fmadd(w, a(i, x, b_), sa);
        sb = fmadd(w, b(i, x, b_), sb);
        sc = fmadd(w, c(i, x, b_), sc);
      }
    }
  }
  vals[F2(0, p, 3)] = sa;
  vals[F2(1, p, 3)] = sb;
  vals[F2(2, p, 3)] = sc;
}

// a, b, c += src(4:6, s)*exp(-dist^2/eps^2) within r_cut of the point
// src(1:3, s), over the 0-based global index box box(1:3, s)..box(4:6, s);
// see source_index_boxes. Box indices are wrapped across periodic
// boundaries and skipped where this rank does not own them. Blocks are
// (source, z in the box); threads stride y within the box. Sources
// overlap, so the adds are atomic.
__global__ void add_gaussian_sources(Pencil<real_t> a, Pencil<real_t> b,
                                     Pencil<real_t> c,
                                     const real_t *__restrict__ src,
                                     const int *__restrict__ box,
                                     real_t inv_eps2, real_t r_cut2,
                                     LocalGrid grid) {
  const int s = blockIdx.x;
  const int g_z = __ldg(box + F2(2, s, 6)) + blockIdx.y;
  if (g_z > __ldg(box + F2(5, s, 6))) return;
  const int z = local_index(grid, 2, g_z);
  if (z < 0) return;

  // (src - g*d)**2, contracted as nvfortran does
  const real_t tz = fmadd(-to_real(g_z), grid.d[2], load_ro(src + F2(2, s, 6)));
  const real_t dz2 = tz * tz;
  if (dz2 > r_cut2) return;
  const real_t src_x = load_ro(src + F2(0, s, 6));
  const real_t src_y = load_ro(src + F2(1, s, 6));
  const real_t ca = load_ro(src + F2(3, s, 6));
  const real_t cb = load_ro(src + F2(4, s, 6));
  const real_t cc = load_ro(src + F2(5, s, 6));
  const int x_lo = __ldg(box + F2(0, s, 6)), x_hi = __ldg(box + F2(3, s, 6));
  const int y_hi = __ldg(box + F2(4, s, 6));

  for (int g_y = __ldg(box + F2(1, s, 6)) + threadIdx.x; g_y <= y_hi;
       g_y += blockDim.x) {
    const int y = local_index(grid, 1, g_y);
    if (y < 0) continue;
    const real_t ty = fmadd(-to_real(g_y), grid.d[1], src_y);
    const real_t dyz2 = fmadd(ty, ty, dz2);
    if (dyz2 > r_cut2) continue;
    const int i = y % SZ, b_ = x_group(grid, y, z);
    for (int g_x = x_lo; g_x <= x_hi; ++g_x) {
      const int x = local_index(grid, 0, g_x);
      if (x < 0) continue;
      const real_t tx = fmadd(-to_real(g_x), grid.d[0], src_x);
      const real_t dist2 = fmadd(tx, tx, dyz2);
      if (dist2 > r_cut2) continue;
      const real_t kern = exp(-dist2 * inv_eps2);
      atomicAdd(&a(i, x, b_), ca * kern);
      atomicAdd(&b(i, x, b_), cb * kern);
      atomicAdd(&c(i, x, b_), cc * kern);
    }
  }
}

LocalGrid local_grid(const real_t *d, const int *dims, const int *gdims,
                     const int *offset, const int *periodic, int n_i_pad) {
  LocalGrid grid;
  for (int k = 0; k < 3; ++k) {
    grid.d[k] = d[k];
    grid.n[k] = dims[k];
    grid.g[k] = gdims[k];
    grid.o[k] = offset[k];
    grid.p[k] = periodic[k] != 0;
  }
  grid.n_i_pad = n_i_pad;
  return grid;
}

}  // namespace

// Launchers, called from Fortran (sources.f90). Fields are DIR_X device
// arrays (SZ, f_n2, *). For the labelled kernels n is the line length, n_j
// the number of lines per group and n_i (n_i_pad) the number of groups (in
// the padded layout); s is a device (3, n_label) array that the caller
// initialises. For the point kernels d, dims, gdims, offset and periodic
// are host arrays of 3: the grid spacing, the local and global VERT dims,
// the rank offset and 0/1 periodic flags.

extern "C" int x3d2_cuda_labelled_sums(real_t *s, const real_t *g,
                                       const real_t *label, const real_t *a,
                                       const real_t *b, const real_t *c,
                                       int f_n2, int n_label, int n, int n_i,
                                       int n_i_pad, int n_j) {
  labelled_sums<<<line_grid(n_i, n_j), SZ>>>(s, {g, f_n2}, {label, f_n2},
                                             {a, f_n2}, {b, f_n2}, {c, f_n2},
                                             n_label, n, n_i_pad, n_j);
  X3D2_LAUNCH_RETURN();
}

extern "C" int x3d2_cuda_labelled_axpy(const real_t *coeffs, const real_t *g,
                                       const real_t *label, real_t *a,
                                       real_t *b, real_t *c, int f_n2,
                                       int n_label, int n, int n_i, int n_i_pad,
                                       int n_j) {
  labelled_axpy<<<line_grid(n_i, n_j), SZ>>>(coeffs, {g, f_n2}, {label, f_n2},
                                             {a, f_n2}, {b, f_n2}, {c, f_n2},
                                             n_label, n, n_i_pad, n_j);
  X3D2_LAUNCH_RETURN();
}

extern "C" int x3d2_cuda_sample_points(real_t *vals, const real_t *points,
                                       const real_t *a, const real_t *b,
                                       const real_t *c, int f_n2, int n_points,
                                       const real_t *d, const int *dims,
                                       const int *gdims, const int *offset,
                                       const int *periodic, int n_i_pad) {
  const int threads = 64;
  sample_points<<<ceil_div(n_points, threads), threads>>>(
      vals, points, {a, f_n2}, {b, f_n2}, {c, f_n2}, n_points,
      local_grid(d, dims, gdims, offset, periodic, n_i_pad));
  X3D2_LAUNCH_RETURN();
}

// src(6, n_src) holds each source's point and coefficients, box(6, n_src)
// its global index box; nz_box is the largest box extent in z.
extern "C" int x3d2_cuda_add_gaussian_sources(
    real_t *a, real_t *b, real_t *c, int f_n2, const real_t *src,
    const int *box, int n_src, int nz_box, real_t inv_eps2, real_t r_cut2,
    const real_t *d, const int *dims, const int *gdims, const int *offset,
    const int *periodic, int n_i_pad) {
  add_gaussian_sources<<<dim3(n_src, nz_box), 64>>>(
      {a, f_n2}, {b, f_n2}, {c, f_n2}, src, box, inv_eps2, r_cut2,
      local_grid(d, dims, gdims, offset, periodic, n_i_pad));
  X3D2_LAUNCH_RETURN();
}
