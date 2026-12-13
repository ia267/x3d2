program test_cuda_kernels_ab
  !! Per-kernel A/B harness: runs each legacy CUDA Fortran kernel (copied
  !! into legacy/ as m_legacy_cuda_*) and its CUDA C++ port on the same
  !! device inputs and compares the outputs. See m_cuda_ab_util for the
  !! comparison rules.
  use cudafor

  use m_common, only: dp
  use m_cuda_common, only: SZ, x3d2_cuda_sz, x3d2_cuda_real_bytes
  use m_cuda_ab_util, only: ab_check, ab_summary
  use m_cuda_ab_elementwise, only: ab_elementwise
  use m_cuda_ab_reorder, only: ab_reorder
  use m_cuda_ab_reductions, only: ab_reductions
  use m_cuda_ab_boundary, only: ab_boundary
  use m_cuda_ab_derived, only: ab_derived
  use m_cuda_ab_sources, only: ab_sources
  use m_cuda_ab_spectral, only: ab_spectral
  use m_cuda_ab_thomas, only: ab_thomas
  use m_cuda_ab_distributed, only: ab_distributed

  implicit none

  call ab_check('build constants: SZ', x3d2_cuda_sz() == SZ)
  call ab_check('build constants: real bytes', &
                x3d2_cuda_real_bytes() == storage_size(1._dp)/8)

  call ab_elementwise()
  call ab_reorder()
  call ab_reductions()
  call ab_boundary()
  call ab_derived()
  call ab_sources()
  call ab_spectral()
  call ab_thomas()
  call ab_distributed()

  call ab_summary()

end program test_cuda_kernels_ab
