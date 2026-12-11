// Quantities derived from the velocity gradients, point by point: the
// vorticity magnitude, the Q-criterion, the Smagorinsky eddy viscosity and
// the SGS stress. One thread per pencil lane i and one block per pencil
// group b, looping over the whole pencil length j. Every field has the
// shape (SZ, n2, n_groups) of the output.
//
// The sums of products spell out their FMAs (fmadd): nvfortran fuses the
// right-hand product of a + b, and nvcc does not reliably pick the same
// one, so leaving the contraction to nvcc moves the results by a few ulp,
// and far more where the Q-criterion cancels.
#include "common.cuh"

using namespace x3d2;

namespace {

__global__ void vorticity_from_gradients(
    Pencil<real_t> vort, PencilIn<real_t> dudy, PencilIn<real_t> dudz,
    PencilIn<real_t> dvdx, PencilIn<real_t> dvdz, PencilIn<real_t> dwdx,
    PencilIn<real_t> dwdy, int n) {
  const int i = threadIdx.x;
  const int b = blockIdx.x;

  for (int j = 0; j < n; ++j) {
    const real_t wx = dwdy(i, j, b) - dvdz(i, j, b);
    const real_t wy = dudz(i, j, b) - dwdx(i, j, b);
    const real_t wz = dvdx(i, j, b) - dudy(i, j, b);
    vort(i, j, b) = sqrt(fmadd(wz, wz, fmadd(wy, wy, wx * wx)));
  }
}

// The nine gradients of the velocity, as one argument.
struct Gradients {
  PencilIn<real_t> dudx, dudy, dudz, dvdx, dvdy, dvdz, dwdx, dwdy, dwdz;
};

__global__ void qcriterion_from_gradients(Pencil<real_t> qcrit, Gradients g,
                                          int n) {
  const int i = threadIdx.x;
  const int b = blockIdx.x;

  for (int j = 0; j < n; ++j) {
    const real_t ux = g.dudx(i, j, b), vy = g.dvdy(i, j, b),
                 wz = g.dwdz(i, j, b);
    const real_t divu = ux + vy + wz;
    // 0.5*divu**2 - 0.5*(ux**2 + vy**2 + wz**2) - (the three cross terms)
    const real_t diag = fmadd(wz, wz, fmadd(vy, vy, ux * ux));
    real_t q = fmadd(real_t(0.5) * divu, divu, -(real_t(0.5) * diag));
    q = fmadd(-g.dudy(i, j, b), g.dvdx(i, j, b), q);
    q = fmadd(-g.dudz(i, j, b), g.dwdx(i, j, b), q);
    q = fmadd(-g.dvdz(i, j, b), g.dwdy(i, j, b), q);
    qcrit(i, j, b) = q;
  }
}

__global__ void smagorinsky_from_gradients(Pencil<real_t> nut,
                                           PencilIn<real_t> mixing_length_sq,
                                           Gradients g, int n) {
  const int i = threadIdx.x;
  const int b = blockIdx.x;

  for (int j = 0; j < n; ++j) {
    const real_t l_sq = mixing_length_sq(i, j, b);
    if (l_sq > 0) {
      const real_t ux = g.dudx(i, j, b), vy = g.dvdy(i, j, b),
                   wz = g.dwdz(i, j, b);
      const real_t sxy = g.dudy(i, j, b) + g.dvdx(i, j, b);
      const real_t sxz = g.dudz(i, j, b) + g.dwdx(i, j, b);
      const real_t syz = g.dvdz(i, j, b) + g.dwdy(i, j, b);
      // 0.5_dp*(x)**2 in Fortran is 0.5*(x*x), not (0.5*x)*x
      const real_t sij_sq =
          fmadd(wz, wz, fmadd(vy, vy, ux * ux)) + real_t(0.5) * (sxy * sxy) +
          real_t(0.5) * (sxz * sxz) + real_t(0.5) * (syz * syz);
      nut(i, j, b) = l_sq * sqrt(2 * sij_sq);
    } else {
      nut(i, j, b) = 0;
    }
  }
}

// stress = nut*(scale_a*gradient_a + scale_b*gradient_b) where nut > 0.
__global__ void sgs_stress_from_gradients(
    Pencil<real_t> stress, PencilIn<real_t> nut, PencilIn<real_t> gradient_a,
    PencilIn<real_t> gradient_b, real_t scale_a, real_t scale_b, int n) {
  const int i = threadIdx.x;
  const int b = blockIdx.x;

  for (int j = 0; j < n; ++j) {
    const real_t nu = nut(i, j, b);
    if (nu > 0) {
      stress(i, j, b) = nu * fmadd(scale_b, gradient_b(i, j, b),
                                   scale_a * gradient_a(i, j, b));
    } else {
      stress(i, j, b) = 0;
    }
  }
}

}  // namespace

// Launchers, called from Fortran (derived.f90). All fields are
// (SZ, n2, n_groups) and the kernels cover the whole of j = 1..n2.

extern "C" int x3d2_cuda_vorticity_from_gradients(
    real_t *vort, const real_t *dudy, const real_t *dudz, const real_t *dvdx,
    const real_t *dvdz, const real_t *dwdx, const real_t *dwdy, int n2,
    int n_groups) {
  vorticity_from_gradients<<<n_groups, SZ>>>({vort, n2}, {dudy, n2}, {dudz, n2},
                                             {dvdx, n2}, {dvdz, n2}, {dwdx, n2},
                                             {dwdy, n2}, n2);
  X3D2_LAUNCH_RETURN();
}

extern "C" int x3d2_cuda_qcriterion_from_gradients(
    real_t *qcrit, const real_t *dudx, const real_t *dudy, const real_t *dudz,
    const real_t *dvdx, const real_t *dvdy, const real_t *dvdz,
    const real_t *dwdx, const real_t *dwdy, const real_t *dwdz, int n2,
    int n_groups) {
  const Gradients g = {{dudx, n2}, {dudy, n2}, {dudz, n2},
                       {dvdx, n2}, {dvdy, n2}, {dvdz, n2},
                       {dwdx, n2}, {dwdy, n2}, {dwdz, n2}};
  qcriterion_from_gradients<<<n_groups, SZ>>>({qcrit, n2}, g, n2);
  X3D2_LAUNCH_RETURN();
}

extern "C" int x3d2_cuda_smagorinsky_from_gradients(
    real_t *nut, const real_t *mixing_length_sq, const real_t *dudx,
    const real_t *dudy, const real_t *dudz, const real_t *dvdx,
    const real_t *dvdy, const real_t *dvdz, const real_t *dwdx,
    const real_t *dwdy, const real_t *dwdz, int n2, int n_groups) {
  const Gradients g = {{dudx, n2}, {dudy, n2}, {dudz, n2},
                       {dvdx, n2}, {dvdy, n2}, {dvdz, n2},
                       {dwdx, n2}, {dwdy, n2}, {dwdz, n2}};
  smagorinsky_from_gradients<<<n_groups, SZ>>>({nut, n2},
                                               {mixing_length_sq, n2}, g, n2);
  X3D2_LAUNCH_RETURN();
}

extern "C" int x3d2_cuda_sgs_stress_from_gradients(
    real_t *stress, const real_t *nut, const real_t *gradient_a,
    const real_t *gradient_b, real_t scale_a, real_t scale_b, int n2,
    int n_groups) {
  sgs_stress_from_gradients<<<n_groups, SZ>>>(
      {stress, n2}, {nut, n2}, {gradient_a, n2}, {gradient_b, n2}, scale_a,
      scale_b, n2);
  X3D2_LAUNCH_RETURN();
}
