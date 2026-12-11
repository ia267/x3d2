// Boundary faces, planes and bands of DIR_X fields.
//
// A DIR_X field is (SZ, n2, n_groups): lane i of group b is the x line at
// y = i + y_block*SZ, and the groups are ordered z fastest,
// b = y_block*nz + z. So a y-face is one lane of nz groups, an x-face is
// the first or last j of every group, and only the first
// ny - y_block*SZ lanes of the last y block are real.
#include "common.cuh"

using namespace x3d2;

namespace {

// Threads per block of the kernels that run along x.
constexpr int X_THREADS = 64;

// Lanes of group b that are real y lines: SZ except in the last y block.
__device__ __forceinline__ int real_lanes(int b, int ny, int nz) {
  return min(SZ, ny - (b / nz) * SZ);
}

// The y = 0 and y = ny - 1 lines of the groups for z: lane 0 of group z,
// and lane (ny - 1) % SZ of the last y block.
struct YFace {
  int lane_end, b_end;
  __device__ YFace(int z, int ny, int nz_stride)
      : lane_end((ny - 1) % SZ), b_end(z + (ny - 1) / SZ * nz_stride) {}
};

// --- y-faces: one thread per x point, one block row per z ----------------

__global__ void field_set_y_face(Pencil<real_t> f, real_t c_start, real_t c_end,
                                 int set_start, int set_end, int nx, int ny,
                                 int nz_stride) {
  const int j = threadIdx.x + blockIdx.x * blockDim.x;
  const int b = blockIdx.y;
  if (j >= nx) return;

  const YFace face(b, ny, nz_stride);
  if (set_start) f(0, j, b) = c_start;
  if (set_end) f(face.lane_end, j, face.b_end) = c_end;
}

__global__ void field_set_y_face_from_field(Pencil<real_t> f,
                                            PencilIn<real_t> f_start, int nx,
                                            int ny, int nz) {
  const int j = threadIdx.x + blockIdx.x * blockDim.x;
  const int b = blockIdx.y;
  if (j >= nx) return;

  const YFace face(b, ny, nz);
  f(0, j, b) = f_start(0, j, b);
  f(face.lane_end, j, face.b_end) = f_start(face.lane_end, j, face.b_end);
}

// p_start and p_end are (nx, nz) planes.
__global__ void field_set_y_face_from_plane(Pencil<real_t> f,
                                            const real_t *__restrict__ p_start,
                                            const real_t *__restrict__ p_end,
                                            int apply_end, int nx, int ny,
                                            int nz) {
  const int j = threadIdx.x + blockIdx.x * blockDim.x;
  const int b = blockIdx.y;
  if (j >= nx) return;

  const YFace face(b, ny, nz);
  f(0, j, b) = load_ro(p_start + F2(j, b, nx));
  if (apply_end)
    f(face.lane_end, j, face.b_end) = load_ro(p_end + F2(j, b, nx));
}

__global__ void field_add_y_face_from_field(Pencil<real_t> f,
                                            PencilIn<real_t> g, int set_start,
                                            int set_end, int nx, int ny,
                                            int nz) {
  const int j = threadIdx.x + blockIdx.x * blockDim.x;
  const int b = blockIdx.y;
  if (j >= nx) return;

  const YFace face(b, ny, nz);
  if (set_start) f(0, j, b) = f(0, j, b) + g(0, j, b);
  if (set_end) {
    f(face.lane_end, j, face.b_end) =
        f(face.lane_end, j, face.b_end) + g(face.lane_end, j, face.b_end);
  }
}

// The interior y-plane `lane` of the y block whose groups start at
// group_offset.
__global__ void field_set_y_plane(Pencil<real_t> f, real_t c, int lane,
                                  int group_offset, int nx) {
  const int j = threadIdx.x + blockIdx.x * blockDim.x;
  const int b = group_offset + blockIdx.y;
  if (j < nx) f(lane, j, b) = c;
}

// The drag law tau = drag_coeff*u_c*|u_h| from the velocity interpolated
// between the sample plane and the plane above it, written into one plane
// of stress (component 1: x, 3: z). Each plane is a lane and the group
// offset of its y block.
__global__ void field_set_abl_wall_stress(
    Pencil<real_t> stress, PencilIn<real_t> u, PencilIn<real_t> w,
    real_t drag_coeff, real_t upper_weight, int sample_lane, int upper_lane,
    int stress_lane, int sample_offset, int upper_offset, int stress_offset,
    int nx, int component) {
  const int j = threadIdx.x + blockIdx.x * blockDim.x;
  if (j >= nx) return;
  const int sample_b = sample_offset + blockIdx.y;
  const int upper_b = upper_offset + blockIdx.y;

  // nvfortran fuses the upper product into the FMA of each interpolation
  // and ws**2 into that of the speed; nvcc picks differently for the
  // speed, so the FMAs are explicit.
  const real_t lower_weight = 1 - upper_weight;
  const real_t us = fmadd(upper_weight, u(upper_lane, j, upper_b),
                          lower_weight * u(sample_lane, j, sample_b));
  const real_t ws = fmadd(upper_weight, w(upper_lane, j, upper_b),
                          lower_weight * w(sample_lane, j, sample_b));
  const real_t speed = sqrt(fmadd(ws, ws, us * us));
  const real_t uc = (component == 1) ? us : ws;
  stress(stress_lane, j, stress_offset + blockIdx.y) = drag_coeff * uc * speed;
}

// --- z-faces: one thread per x point, one block row per y block ----------

// The local z = 0 and z = nz - 1 planes; nz_pad is the group stride.
__global__ void field_set_z_face(Pencil<real_t> f, real_t c_start, real_t c_end,
                                 int set_start, int set_end, int nx, int ny,
                                 int nz, int nz_pad) {
  const int j = threadIdx.x + blockIdx.x * blockDim.x;
  const int y_block = blockIdx.y;
  if (j >= nx) return;

  const int n_lane = min(SZ, ny - y_block * SZ);
  for (int i = 0; i < n_lane; ++i) {
    if (set_start) f(i, j, y_block * nz_pad) = c_start;
    if (set_end) f(i, j, y_block * nz_pad + nz - 1) = c_end;
  }
}

// --- x-faces: one thread per lane, one block per group -------------------

// The convective outflow du/dt + Uc*du/dx = 0 at x = nx - 1, with
// c_end = Uc*dt/dx, plus the flow rate correction.
__device__ __forceinline__ real_t outflow(Pencil<real_t> f, int i, int nx,
                                          int b, real_t c_end,
                                          real_t flow_rate_diff) {
  const real_t last = f(i, nx - 1, b);
  return last - c_end * (last - f(i, nx - 2, b)) + flow_rate_diff;
}

__global__ void field_set_x_face(Pencil<real_t> f, real_t c_start, real_t c_end,
                                 int dirichlet_start, int dirichlet_end,
                                 real_t flow_rate_diff, int nx, int ny,
                                 int nz) {
  const int i = threadIdx.x;
  const int b = blockIdx.x;
  if (i >= real_lanes(b, ny, nz)) return;

  if (dirichlet_start) f(i, 0, b) = c_start;
  if (dirichlet_end)
    f(i, nx - 1, b) = outflow(f, i, nx, b, c_end, flow_rate_diff);
}

__global__ void field_set_x_face_from_field(Pencil<real_t> f,
                                            PencilIn<real_t> f_start,
                                            real_t c_end, int dirichlet_start,
                                            int dirichlet_end,
                                            real_t flow_rate_diff, int nx,
                                            int ny, int nz) {
  const int i = threadIdx.x;
  const int b = blockIdx.x;
  if (i >= real_lanes(b, ny, nz)) return;

  if (dirichlet_start) f(i, 0, b) = f_start(i, 0, b);
  if (dirichlet_end)
    f(i, nx - 1, b) = outflow(f, i, nx, b, c_end, flow_rate_diff);
}

// p_start and p_end are (ny, nz) planes.
__global__ void field_set_x_face_from_plane(Pencil<real_t> f,
                                            const real_t *__restrict__ p_start,
                                            const real_t *__restrict__ p_end,
                                            int apply_end, int nx, int ny,
                                            int nz) {
  const int i = threadIdx.x;
  const int b = blockIdx.x;
  if (i >= real_lanes(b, ny, nz)) return;

  const int y = (b / nz) * SZ + i, z = b % nz;
  f(i, 0, b) = load_ro(p_start + F2(y, z, ny));
  if (apply_end) f(i, nx - 1, b) = load_ro(p_end + F2(y, z, ny));
}

__global__ void add_scalar_x_face(Pencil<real_t> f, real_t c, int j_plane,
                                  int ny, int nz) {
  const int i = threadIdx.x;
  const int b = blockIdx.x;
  if (i >= real_lanes(b, ny, nz)) return;

  f(i, j_plane, b) = f(i, j_plane, b) + c;
}

__global__ void field_add_x_face_from_field(Pencil<real_t> f,
                                            PencilIn<real_t> g, int set_start,
                                            int set_end, int nx, int ny,
                                            int nz) {
  const int i = threadIdx.x;
  const int b = blockIdx.x;
  if (i >= real_lanes(b, ny, nz)) return;

  if (set_start) f(i, 0, b) = f(i, 0, b) + g(i, 0, b);
  if (set_end) f(i, nx - 1, b) = f(i, nx - 1, b) + g(i, nx - 1, b);
}

// --- x bands: band(i, y, z) = f(x = j_start + i, y, z) -------------------

// One thread per band point i, one block per (y, z).
__global__ void field_get_x_band(Array3<real_t> band, PencilIn<real_t> f,
                                 int j_start, int nz) {
  const int i = threadIdx.x + blockIdx.x * blockDim.x;
  const int y = blockIdx.y, z = blockIdx.z;
  if (i >= band.n1) return;

  band(i, y, z) = f(y % SZ, j_start + i, (y / SZ) * nz + z);
}

// f(x = j_start + i, y, z) = lambda(i)*band(i, y, z) + (1 - lambda(i))*f.
__global__ void field_blend_x_band(Pencil<real_t> f, Array3In<real_t> band,
                                   const real_t *__restrict__ lambda,
                                   int j_start, int nz) {
  const int i = threadIdx.x + blockIdx.x * blockDim.x;
  const int y = blockIdx.y, z = blockIdx.z;
  if (i >= band.n1) return;

  const int lane = y % SZ, b = (y / SZ) * nz + z;
  const real_t l = load_ro(lambda + i);
  // Written (1 - l)*f + l*band so that nvcc, which fuses the first product
  // into the FMA, contracts like nvfortran does l*band + (1 - l)*f.
  f(lane, j_start + i, b) =
      (1 - l) * f(lane, j_start + i, b) + l * band(i, y, z);
}

// Groups of a DIR_X field: the y blocks times nz.
unsigned int n_groups(int ny, int nz) { return ceil_div(ny, SZ) * nz; }

}  // namespace

// Launchers, called from Fortran (boundary.f90). f_n2 (g_n2) is the
// dimension-2 extent of the (SZ, f_n2, *) field. nx, ny and nz are the
// field's own extents; nz is also the group stride unless a separate
// nz_pad is passed. Flags are 0 or 1. Planes, j_start and j_plane are
// 1-based, as in Fortran.

extern "C" int x3d2_cuda_field_set_y_face(real_t *f, int f_n2, real_t c_start,
                                          real_t c_end, int set_start,
                                          int set_end, int nx, int ny, int nz,
                                          int nz_pad) {
  field_set_y_face<<<dim3(ceil_div(nx, X_THREADS), nz), X_THREADS>>>(
      {f, f_n2}, c_start, c_end, set_start, set_end, nx, ny, nz_pad);
  X3D2_LAUNCH_RETURN();
}

extern "C" int x3d2_cuda_field_set_y_face_from_field(real_t *f, int f_n2,
                                                     const real_t *f_start,
                                                     int f_start_n2, int nx,
                                                     int ny, int nz) {
  field_set_y_face_from_field<<<dim3(ceil_div(nx, X_THREADS), nz), X_THREADS>>>(
      {f, f_n2}, {f_start, f_start_n2}, nx, ny, nz);
  X3D2_LAUNCH_RETURN();
}

extern "C" int x3d2_cuda_field_set_y_face_from_plane(real_t *f, int f_n2,
                                                     const real_t *p_start,
                                                     const real_t *p_end,
                                                     int apply_end, int nx,
                                                     int ny, int nz) {
  field_set_y_face_from_plane<<<dim3(ceil_div(nx, X_THREADS), nz), X_THREADS>>>(
      {f, f_n2}, p_start, p_end, apply_end, nx, ny, nz);
  X3D2_LAUNCH_RETURN();
}

extern "C" int x3d2_cuda_field_add_y_face_from_field(real_t *f, int f_n2,
                                                     const real_t *g, int g_n2,
                                                     int set_start, int set_end,
                                                     int nx, int ny, int nz) {
  field_add_y_face_from_field<<<dim3(ceil_div(nx, X_THREADS), nz), X_THREADS>>>(
      {f, f_n2}, {g, g_n2}, set_start, set_end, nx, ny, nz);
  X3D2_LAUNCH_RETURN();
}

extern "C" int x3d2_cuda_field_set_y_plane(real_t *f, int f_n2, real_t c,
                                           int plane, int nx, int nz) {
  const int y = plane - 1;
  field_set_y_plane<<<dim3(ceil_div(nx, X_THREADS), nz), X_THREADS>>>(
      {f, f_n2}, c, y % SZ, (y / SZ) * nz, nx);
  X3D2_LAUNCH_RETURN();
}

extern "C" int x3d2_cuda_field_set_abl_wall_stress(
    real_t *stress, int stress_n2, const real_t *u, int u_n2, const real_t *w,
    int w_n2, real_t drag_coeff, real_t upper_weight, int sample_plane,
    int upper_plane, int stress_plane, int nx, int nz, int component) {
  const int s = sample_plane - 1, up = upper_plane - 1, st = stress_plane - 1;
  field_set_abl_wall_stress<<<dim3(ceil_div(nx, X_THREADS), nz), X_THREADS>>>(
      {stress, stress_n2}, {u, u_n2}, {w, w_n2}, drag_coeff, upper_weight,
      s % SZ, up % SZ, st % SZ, (s / SZ) * nz, (up / SZ) * nz, (st / SZ) * nz,
      nx, component);
  X3D2_LAUNCH_RETURN();
}

extern "C" int x3d2_cuda_field_set_z_face(real_t *f, int f_n2, real_t c_start,
                                          real_t c_end, int set_start,
                                          int set_end, int nx, int ny, int nz,
                                          int nz_pad) {
  field_set_z_face<<<dim3(ceil_div(nx, X_THREADS), ceil_div(ny, SZ)),
                     X_THREADS>>>({f, f_n2}, c_start, c_end, set_start, set_end,
                                  nx, ny, nz, nz_pad);
  X3D2_LAUNCH_RETURN();
}

extern "C" int x3d2_cuda_field_set_x_face(real_t *f, int f_n2, real_t c_start,
                                          real_t c_end, int dirichlet_start,
                                          int dirichlet_end,
                                          real_t flow_rate_diff, int nx, int ny,
                                          int nz) {
  field_set_x_face<<<n_groups(ny, nz), SZ>>>({f, f_n2}, c_start, c_end,
                                             dirichlet_start, dirichlet_end,
                                             flow_rate_diff, nx, ny, nz);
  X3D2_LAUNCH_RETURN();
}

extern "C" int x3d2_cuda_field_set_x_face_from_field(
    real_t *f, int f_n2, const real_t *f_start, int f_start_n2, real_t c_end,
    int dirichlet_start, int dirichlet_end, real_t flow_rate_diff, int nx,
    int ny, int nz) {
  field_set_x_face_from_field<<<n_groups(ny, nz), SZ>>>(
      {f, f_n2}, {f_start, f_start_n2}, c_end, dirichlet_start, dirichlet_end,
      flow_rate_diff, nx, ny, nz);
  X3D2_LAUNCH_RETURN();
}

extern "C" int x3d2_cuda_field_set_x_face_from_plane(real_t *f, int f_n2,
                                                     const real_t *p_start,
                                                     const real_t *p_end,
                                                     int apply_end, int nx,
                                                     int ny, int nz) {
  field_set_x_face_from_plane<<<n_groups(ny, nz), SZ>>>(
      {f, f_n2}, p_start, p_end, apply_end, nx, ny, nz);
  X3D2_LAUNCH_RETURN();
}

extern "C" int x3d2_cuda_add_scalar_x_face(real_t *f, int f_n2, real_t c,
                                           int j_plane, int ny, int nz) {
  add_scalar_x_face<<<n_groups(ny, nz), SZ>>>({f, f_n2}, c, j_plane - 1, ny,
                                              nz);
  X3D2_LAUNCH_RETURN();
}

extern "C" int x3d2_cuda_field_add_x_face_from_field(real_t *f, int f_n2,
                                                     const real_t *g, int g_n2,
                                                     int set_start, int set_end,
                                                     int nx, int ny, int nz) {
  field_add_x_face_from_field<<<n_groups(ny, nz), SZ>>>(
      {f, f_n2}, {g, g_n2}, set_start, set_end, nx, ny, nz);
  X3D2_LAUNCH_RETURN();
}

// band is (nband, ny, nz).
extern "C" int x3d2_cuda_field_get_x_band(real_t *band, const real_t *f,
                                          int f_n2, int j_start, int nband,
                                          int ny, int nz) {
  constexpr int threads = 32;
  field_get_x_band<<<dim3(ceil_div(nband, threads), ny, nz), threads>>>(
      {band, nband, ny}, {f, f_n2}, j_start - 1, nz);
  X3D2_LAUNCH_RETURN();
}

extern "C" int x3d2_cuda_field_blend_x_band(real_t *f, int f_n2,
                                            const real_t *band,
                                            const real_t *lambda, int j_start,
                                            int nband, int ny, int nz) {
  constexpr int threads = 32;
  field_blend_x_band<<<dim3(ceil_div(nband, threads), ny, nz), threads>>>(
      {f, f_n2}, {band, nband, ny}, lambda, j_start - 1, nz);
  X3D2_LAUNCH_RETURN();
}
