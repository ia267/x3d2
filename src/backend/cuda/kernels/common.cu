// Build constants of the C++ kernels, compared against the Fortran side at
// backend initialisation so a mismatched build stops at once.
#include "common.cuh"

extern "C" int x3d2_cuda_sz() { return x3d2::SZ; }

extern "C" int x3d2_cuda_real_bytes() { return (int)sizeof(real_t); }
