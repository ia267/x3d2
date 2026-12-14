module m_cuda_errors
  !! CUDA and cuFFT counterparts of m_logger's check_mpi: turn a failed
  !! return code into a report naming the operation, the rank and the error,
  !! followed by an abort of the whole run.
  !!
  !! A CUDA failure is local to the rank that sees it, while its partners
  !! carry on into MPI and would wait for it forever, so these always abort
  !! the job rather than stopping the one rank.
  use iso_c_binding, only: c_char, c_int, c_null_char

  use m_gpu_runtime, only: x3d2_gpu_error_string
  use m_logger, only: abort_run, str

  implicit none

  private
  public :: check_cuda, check_cufft

contains

  subroutine check_cuda(ierr, operation)
    !! Abort the run if a CUDA runtime call did not return cudaSuccess (0).
    integer, intent(in) :: ierr
    character(len=*), intent(in) :: operation

    character(kind=c_char, len=256) :: msg

    if (ierr == 0) return

    call x3d2_gpu_error_string(int(ierr, c_int), msg, int(len(msg), c_int))
    call abort_run(operation//' failed: ' &
                   //trim(msg(:index(msg, c_null_char) - 1)) &
                   //' (CUDA error code '//str(ierr)//')')
  end subroutine check_cuda

  subroutine check_cufft(ierr, operation)
    !! Abort the run if a cuFFT call did not return CUFFT_SUCCESS (0).
    !! cuFFT has no error-string function, so only the code is reported.
    integer, intent(in) :: ierr
    character(len=*), intent(in) :: operation

    if (ierr == 0) return

    call abort_run(operation//' failed (cuFFT error code '//str(ierr)//')')
  end subroutine check_cufft

end module m_cuda_errors
