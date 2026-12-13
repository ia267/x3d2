// The 3D real FFTs of the Poisson solver: the forward (R2C or D2Z) and
// backward (C2R or Z2D) plans and their buffers, behind an opaque handle.
//
// A transform on several ranks uses cuFFTMp, in place, in the descriptor
// buffer that cufftXtMalloc takes from the NVSHMEM heap; the real input and
// the complex output then share that buffer. Otherwise plain cuFFT runs out
// of place, between a real and a complex buffer. Fortran gets device
// pointers to the two views and does not need to know which is in use.
//
// The sizes are in Fortran order, n1 the fastest. A build without MPI
// (no -DMPI) has no cuFFTMp and always plans plain cuFFT.
#include <cufft.h>
#include <cufftXt.h>
#ifdef MPI
#include <cufftMp.h>
#include <mpi.h>
#endif

#include "common.cuh"

using namespace x3d2;

namespace {

#ifdef SINGLE_PREC
constexpr cufftType fw_type = CUFFT_R2C, bw_type = CUFFT_C2R;
#else
constexpr cufftType fw_type = CUFFT_D2Z, bw_type = CUFFT_Z2D;
#endif

struct Fft {
  cufftHandle fw = 0, bw = 0;
  bool fw_made = false, bw_made = false;
  bool mp = false;
#ifdef MPI
  // cufftMpAttachComm keeps a pointer to the communicator
  MPI_Comm comm = MPI_COMM_NULL;
#endif
  cudaLibXtDesc *desc = nullptr;  // cuFFTMp
  real_t *r = nullptr;            // plain cuFFT
  cplx *c = nullptr;
};

// Destroys both plans and returns the first failure
cufftResult destroy_plans(Fft *f) {
  cufftResult r = CUFFT_SUCCESS, r_bw = CUFFT_SUCCESS;
  if (f->fw_made) r = cufftDestroy(f->fw);
  if (f->bw_made) r_bw = cufftDestroy(f->bw);
  f->fw_made = f->bw_made = false;
  return r != CUFFT_SUCCESS ? r : r_bw;
}

// Makes one plan of the given type, on cuFFTMp when f->mp. A cuFFTMp
// failure is reported in *mp_err (the cuFFT code) and *mp_stage (1: attach,
// 2: plan) and leaves no plan; the caller then falls back to plain cuFFT. A
// plain cuFFT failure is returned.
cufftResult make_plan(Fft *f, cufftHandle *plan, bool *made, cufftType type,
                      const int n[3], bool auto_alloc, size_t *work,
                      int *mp_err, int *mp_stage) {
  *work = 0;
  cufftResult r = cufftCreate(plan);
  if (r != CUFFT_SUCCESS) return r;
  *made = true;
#ifdef MPI
  if (f->mp) {
    r = cufftMpAttachComm(*plan, CUFFT_COMM_MPI, &f->comm);
    int stage = 1;
    if (r == CUFFT_SUCCESS) {
      stage = 2;
      if (!auto_alloc) r = cufftSetAutoAllocation(*plan, 0);
      if (r == CUFFT_SUCCESS)
        r = cufftMakePlan3d(*plan, n[2], n[1], n[0], type, work);
    }
    if (r == CUFFT_SUCCESS) return r;
    *mp_err = (int)r;
    *mp_stage = stage;
    cufftDestroy(*plan);
    *made = false;
    return CUFFT_SUCCESS;
  }
#endif
  r = cufftMakePlan3d(*plan, n[2], n[1], n[0], type, work);
  if (r != CUFFT_SUCCESS) {
    cufftDestroy(*plan);
    *made = false;
  }
  return r;
}

}  // namespace

// Makes the forward and the backward plan on the global sizes n1, n2, n3,
// on cuFFTMp over the Fortran communicator comm when want_mp, else plain
// cuFFT. If cuFFTMp fails for either plan, both are made on plain cuFFT;
// *used_mp tells which, and *mp_err and *mp_stage give the first cuFFTMp
// failure (0 if none). With auto_alloc 0 a cuFFTMp plan does not allocate
// its workspace. work[0] and work[1] are the plans' workspace sizes. On
// failure nothing is left allocated and *h is null.
extern "C" int x3d2_fft_create(void **h, int n1, int n2, int n3, int want_mp,
                               int comm, int auto_alloc, long long work[2],
                               int *used_mp, int *mp_err, int *mp_stage) {
  *h = nullptr;
  *used_mp = 0;
  *mp_err = 0;
  *mp_stage = 0;
  work[0] = work[1] = 0;
  Fft *f = new Fft;
#ifdef MPI
  f->mp = want_mp != 0;
  f->comm = MPI_Comm_f2c(comm);
#else
  (void)want_mp;
  (void)comm;
#endif
  const int n[3] = {n1, n2, n3};
  size_t w_fw = 0, w_bw = 0;

  cufftResult r = make_plan(f, &f->fw, &f->fw_made, fw_type, n, auto_alloc,
                            &w_fw, mp_err, mp_stage);
  if (r == CUFFT_SUCCESS && f->mp && !f->fw_made) {
    f->mp = false;
    r = make_plan(f, &f->fw, &f->fw_made, fw_type, n, auto_alloc, &w_fw, mp_err,
                  mp_stage);
  }
  if (r == CUFFT_SUCCESS)
    r = make_plan(f, &f->bw, &f->bw_made, bw_type, n, auto_alloc, &w_bw, mp_err,
                  mp_stage);
  // A backward plan that falls back takes the forward plan with it
  if (r == CUFFT_SUCCESS && f->mp && !f->bw_made) {
    f->mp = false;
    cufftDestroy(f->fw);
    f->fw_made = false;
    r = make_plan(f, &f->fw, &f->fw_made, fw_type, n, auto_alloc, &w_fw, mp_err,
                  mp_stage);
    if (r == CUFFT_SUCCESS)
      r = make_plan(f, &f->bw, &f->bw_made, bw_type, n, auto_alloc, &w_bw,
                    mp_err, mp_stage);
  }
  if (r != CUFFT_SUCCESS) {
    destroy_plans(f);
    delete f;
    return (int)r;
  }

  work[0] = (long long)w_fw;
  work[1] = (long long)w_bw;
  *used_mp = f->mp;
  *h = f;
  return CUFFT_SUCCESS;
}

// The buffers of the transform: the cuFFTMp descriptor buffer, or a real
// buffer of n_real and a complex one of n_cplx elements for plain cuFFT.
extern "C" int x3d2_fft_alloc(void *h, long long n_real, long long n_cplx) {
  Fft *f = static_cast<Fft *>(h);
  if (f->mp)
    return (int)cufftXtMalloc(f->fw, &f->desc, CUFFT_XT_FORMAT_INPLACE);
  if (cudaMalloc(&f->r, n_real * sizeof(real_t)) != cudaSuccess ||
      cudaMalloc(&f->c, n_cplx * sizeof(cplx)) != cudaSuccess)
    return (int)CUFFT_ALLOC_FAILED;
  return CUFFT_SUCCESS;
}

// Device pointers to the real input and the complex output, null until
// x3d2_fft_alloc. Both point into the same buffer on cuFFTMp.
extern "C" void *x3d2_fft_real(void *h) {
  Fft *f = static_cast<Fft *>(h);
  return f->desc ? f->desc->descriptor->data[0] : (void *)f->r;
}

extern "C" void *x3d2_fft_spectral(void *h) {
  Fft *f = static_cast<Fft *>(h);
  return f->desc ? f->desc->descriptor->data[0] : (void *)f->c;
}

extern "C" int x3d2_fft_forward(void *h) {
  Fft *f = static_cast<Fft *>(h);
  if (f->mp)
    return (int)cufftXtExecDescriptor(f->fw, f->desc, f->desc, CUFFT_FORWARD);
#ifdef SINGLE_PREC
  return (int)cufftExecR2C(f->fw, f->r, reinterpret_cast<cufftComplex *>(f->c));
#else
  return (int)cufftExecD2Z(f->fw, f->r,
                           reinterpret_cast<cufftDoubleComplex *>(f->c));
#endif
}

extern "C" int x3d2_fft_backward(void *h) {
  Fft *f = static_cast<Fft *>(h);
  if (f->mp)
    return (int)cufftXtExecDescriptor(f->bw, f->desc, f->desc, CUFFT_INVERSE);
#ifdef SINGLE_PREC
  return (int)cufftExecC2R(f->bw, reinterpret_cast<cufftComplex *>(f->c), f->r);
#else
  return (int)cufftExecZ2D(f->bw, reinterpret_cast<cufftDoubleComplex *>(f->c),
                           f->r);
#endif
}

// Frees the buffers, then the plans, and the handle. Returns the first
// failure, after attempting every step.
extern "C" int x3d2_fft_destroy(void *h) {
  Fft *f = static_cast<Fft *>(h);
  if (!f) return CUFFT_SUCCESS;
  cufftResult r = CUFFT_SUCCESS;
  if (f->desc) r = cufftXtFree(f->desc);
  cudaFree(f->r);
  cudaFree(f->c);
  const cufftResult r_plans = destroy_plans(f);
  delete f;
  return (int)(r != CUFFT_SUCCESS ? r : r_plans);
}
