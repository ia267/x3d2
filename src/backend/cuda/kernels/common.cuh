// Shared definitions for the CUDA C++ kernels of the CUDA backend.
//
// The kernels are called from Fortran through extern "C" launchers, one per
// kernel, bound with iso_c_binding interfaces. Arrays arrive as raw device
// pointers to Fortran (column-major) storage, with their extents passed as
// scalars. Kernels index from 0, as C++ does: a launcher that receives a
// 1-based position from Fortran (a start index, a plane number) subtracts 1
// before passing it on, so no kernel deals with Fortran indices.
//
// Only portable CUDA is used (cuda_runtime.h, __syncthreads, atomicAdd,
// atomicCAS, static shared memory, __restrict__), so hipify converts the
// files without manual edits. No warp-size assumption is made: SZ-wide
// blocks stay correct on 64-lane AMD wavefronts.
#pragma once

#include <cuda_runtime.h>

#include <cmath>
#include <cstddef>

#ifdef SINGLE_PREC
typedef float real_t;
#else
typedef double real_t;
#endif

namespace x3d2 {

// Pencil width; must equal m_cuda_common:SZ (checked at backend init).
constexpr int SZ = 32;

// Laid out like Fortran complex(dp) and cufft(Double)Complex. The alignment
// is that of real_t, not 2*real_t, so a pointer to any element of a Fortran
// complex array is a valid cplx pointer.
struct cplx {
  real_t re, im;
};
static_assert(sizeof(cplx) == 2 * sizeof(real_t), "cplx must be two reals");
static_assert(alignof(cplx) == alignof(real_t), "cplx alignment");

// 0-based column-major offsets: F2(i, j, n1) is the offset of element
// (i, j) of an array of shape (n1, *); F3(i, j, k, n1, n2) that of element
// (i, j, k) of an array of shape (n1, n2, *). Element (0, 0, 0) is the
// Fortran a(1, 1, 1).
__host__ __device__ __forceinline__ ptrdiff_t F2(int i, int j, int n1) {
  return i + (ptrdiff_t)n1 * j;
}
__host__ __device__ __forceinline__ ptrdiff_t F3(int i, int j, int k, int n1,
                                                 int n2) {
  return i + (ptrdiff_t)n1 * (j + (ptrdiff_t)n2 * k);
}

// Read-only loads through the non-coherent cache, as __restrict__ const
// pointer parameters would get. Overloaded per element type so the views
// below stay generic; add an overload when a view of a new type is needed.
__device__ __forceinline__ double load_ro(const double *p) { return __ldg(p); }
__device__ __forceinline__ float load_ro(const float *p) { return __ldg(p); }
__device__ __forceinline__ cplx load_ro(const cplx *p) {
  return {load_ro(&p->re), load_ro(&p->im)};
}

// Views of a Fortran pencil array of shape (SZ, n2, *), indexed a(i, j, b)
// from 0: lane i, position j along the pencil, pencil group b. Pass them to
// kernels by value. PencilIn is read-only and loads with load_ro: a view
// holding a plain pointer would lose the read-only loads and, on some loops,
// make nvcc version the loop for aliasing. Checked on sm_80: an axpby kernel
// taking views compiles to the same SASS as the one taking __restrict__
// pointers and the F3 helper, and runs equally fast.
template <typename T>
struct PencilIn {
  const T *p;
  int n2;
  __device__ __forceinline__ T operator()(int i, int j, int b) const {
    return load_ro(p + F3(i, j, b, SZ, n2));
  }
};

template <typename T>
struct Pencil {
  T *p;
  int n2;
  __device__ __forceinline__ T &operator()(int i, int j, int b) const {
    return p[F3(i, j, b, SZ, n2)];
  }
};

// Views of a Fortran array of shape (n1, n2, *) with any n1, such as a
// DIR_C field (nx_padded, ny_padded, nz_padded), indexed a(i, j, k) from 0.
template <typename T>
struct Array3In {
  const T *p;
  int n1, n2;
  __device__ __forceinline__ T operator()(int i, int j, int k) const {
    return load_ro(p + F3(i, j, k, n1, n2));
  }
};

template <typename T>
struct Array3 {
  T *p;
  int n1, n2;
  __device__ __forceinline__ T &operator()(int i, int j, int k) const {
    return p[F3(i, j, k, n1, n2)];
  }
};

// Fortran modulo: the result has the sign of p.
__host__ __device__ __forceinline__ int fortran_modulo(int a, int p) {
  int r = a % p;
  if (r != 0 && ((r < 0) != (p < 0))) r += p;
  return r;
}

// Fortran nint: round half away from zero.
__device__ __forceinline__ int fortran_nint(real_t x) {
  return (int)round(x);
}

// Fortran real(i): an explicit integer to real_t conversion.
__host__ __device__ __forceinline__ real_t to_real(int i) {
  return (real_t)i;
}

// Atomic maximum of a real; CUDA has no native atomicMax for floating point.
__device__ __forceinline__ double atomic_max_real(double *addr, double val) {
  unsigned long long *a = reinterpret_cast<unsigned long long *>(addr);
  unsigned long long old = *a, assumed;
  do {
    assumed = old;
    if (!(__longlong_as_double(assumed) < val)) break;
    old = atomicCAS(a, assumed, (unsigned long long)__double_as_longlong(val));
  } while (assumed != old);
  return __longlong_as_double(old);
}
__device__ __forceinline__ float atomic_max_real(float *addr, float val) {
  unsigned int *a = reinterpret_cast<unsigned int *>(addr);
  unsigned int old = *a, assumed;
  do {
    assumed = old;
    if (!(__uint_as_float(assumed) < val)) break;
    old = atomicCAS(a, assumed, __float_as_uint(val));
  } while (assumed != old);
  return __uint_as_float(old);
}

// a*b + c as nvfortran contracts it: one FMA, or with contraction off
// (Debug and X3D2_CUDA_NOFMA builds) a rounded multiply and add. For the
// expressions where nvcc, left to itself, fuses a different product than
// nvfortran whichever way the source is written.
__device__ __forceinline__ real_t fmadd(real_t a, real_t b, real_t c) {
#ifdef X3D2_NO_FMAD
  return a * b + c;
#else
  return fma(a, b, c);
#endif
}

// Grid sizes: ceil(n/d) for the launch formulas of the Fortran call sites.
__host__ __forceinline__ unsigned int ceil_div(int n, int d) {
  return (unsigned int)((n - 1) / d + 1);
}

// One thread per pencil line, for the kernels that fold lines: a
// (n_i, ceil(n_j/SZ)) grid of SZ-thread blocks, where lane i of block
// (b_i, b_j) is line j = i + b_j*SZ < n_j of group b_i + b_j*n_i_pad.
// pencil_line gives the group of this block and whether this lane is a
// real line.
__device__ __forceinline__ bool pencil_line(int n_i_pad, int n_j, int &b) {
  b = blockIdx.x + blockIdx.y * n_i_pad;
  return threadIdx.x + blockIdx.y * SZ < n_j;
}
__host__ __forceinline__ dim3 line_grid(int n_i, int n_j) {
  return dim3(n_i, ceil_div(n_j, SZ));
}

}  // namespace x3d2

// Launchers return the launch status to the Fortran caller, which checks it
// with check_cuda. The legacy default stream is used, as the CUDA Fortran
// launches did, so ordering with the host's implicit device copies is kept.
#define X3D2_LAUNCH_RETURN() return (int)cudaGetLastError()
