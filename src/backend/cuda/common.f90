module m_cuda_common
  use iso_c_binding, only: c_int

  implicit none

  integer, parameter :: SZ = 32

  interface
    integer(c_int) function x3d2_cuda_sz() bind(c, name='x3d2_cuda_sz')
      !! SZ of the CUDA C++ kernels (kernels/common.cuh)
      import :: c_int
    end function x3d2_cuda_sz

    integer(c_int) function x3d2_cuda_real_bytes() &
      bind(c, name='x3d2_cuda_real_bytes')
      !! Bytes in the real type of the CUDA C++ kernels
      import :: c_int
    end function x3d2_cuda_real_bytes
  end interface

end module m_cuda_common
