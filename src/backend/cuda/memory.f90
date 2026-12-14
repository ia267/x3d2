module m_cuda_memory
  !! Device memory of the CUDA backend, held in ordinary Fortran pointers.
  !!
  !! gpu_allocate takes the memory from the GPU runtime layer (runtime.cu)
  !! and points a contiguous Fortran pointer of the requested shape at it,
  !! so shape, size and contiguous slices work as for any array, and the
  !! kernel launchers get the device address. The host must never read or
  !! write the elements: every transfer goes through gpu_upload,
  !! gpu_download, gpu_copy or gpu_zero, which take the device address
  !! with c_loc. Only the default stream is used: the device-to-device copy
  !! and the zeroing are ordered with the kernels, and the host transfers
  !! return once the data has arrived.
  !!
  !! Each generic covers real(dp) and complex(dp) arrays of rank 1 to 3.
  use iso_c_binding, only: c_f_pointer, c_loc, c_ptr, c_size_t

  use m_common, only: dp
  use m_cuda_errors, only: check_cuda
  use m_gpu_runtime, only: x3d2_gpu_malloc, x3d2_gpu_free, &
                           x3d2_gpu_memset, x3d2_gpu_memcpy_h2d, &
                           x3d2_gpu_memcpy_d2h, x3d2_gpu_memcpy_d2d
  use m_logger, only: abort_run

  implicit none

  private
  public :: gpu_allocate, gpu_deallocate, gpu_upload, gpu_download, &
            gpu_copy, gpu_zero

  interface gpu_allocate
    !! Points p at new device memory of shape n
    module procedure gpu_allocate_r1, gpu_allocate_r2, gpu_allocate_r3, &
      gpu_allocate_c1, gpu_allocate_c2, gpu_allocate_c3
  end interface gpu_allocate

  interface gpu_deallocate
    !! Frees the device memory of p, if associated, and nullifies p
    module procedure gpu_deallocate_r1, gpu_deallocate_r2, gpu_deallocate_r3, &
      gpu_deallocate_c1, gpu_deallocate_c2, gpu_deallocate_c3
  end interface gpu_deallocate

  interface gpu_upload
    !! Copies the host array src into the device array dst
    module procedure gpu_upload_r1, gpu_upload_r2, gpu_upload_r3, &
      gpu_upload_c1, gpu_upload_c2, gpu_upload_c3
  end interface gpu_upload

  interface gpu_download
    !! Copies the device array src into the host array dst
    module procedure gpu_download_r1, gpu_download_r2, gpu_download_r3, &
      gpu_download_c1, gpu_download_c2, gpu_download_c3
  end interface gpu_download

  interface gpu_copy
    !! Copies the device array src into the device array dst, in stream order
    module procedure gpu_copy_r1, gpu_copy_r2, gpu_copy_r3, gpu_copy_c1, &
      gpu_copy_c2, gpu_copy_c3
  end interface gpu_copy

  interface gpu_zero
    !! Sets every element of the device array p to zero, in stream order
    module procedure gpu_zero_r1, gpu_zero_r2, gpu_zero_r3, gpu_zero_c1, &
      gpu_zero_c2, gpu_zero_c3
  end interface gpu_zero

contains

  subroutine check_size(n_dst, n_src, what)
    integer(c_size_t), intent(in) :: n_dst, n_src
    character(len=*), intent(in) :: what

    if (n_dst /= n_src) call abort_run(what//': the arrays differ in size')
  end subroutine check_size

  subroutine gpu_allocate_r1(p, n, what)
    real(dp), pointer, contiguous, intent(out) :: p(:)
    integer, intent(in) :: n(1)
    character(len=*), intent(in) :: what

    type(c_ptr) :: cp
    real(dp) :: elem

    call check_cuda(x3d2_gpu_malloc(cp, bytes_of(product(int(n, c_size_t)), &
                                                 storage_size(elem))), &
                    'device allocation of '//what)
    call c_f_pointer(cp, p, n)
  end subroutine gpu_allocate_r1

  subroutine gpu_deallocate_r1(p)
    real(dp), pointer, contiguous, intent(inout) :: p(:)

    if (.not. associated(p)) return
    call check_cuda(x3d2_gpu_free(c_loc(p)), 'device free')
    nullify (p)
  end subroutine gpu_deallocate_r1

  subroutine gpu_upload_r1(dst, src)
    real(dp), pointer, contiguous, intent(in) :: dst(:)
    real(dp), target, contiguous, intent(in) :: src(:)

    call check_size(size(dst, kind=c_size_t), size(src, kind=c_size_t), &
                    'gpu_upload')
    call check_cuda(x3d2_gpu_memcpy_h2d(c_loc(dst), c_loc(src), &
                                        bytes_of(size(src, kind=c_size_t), &
                                                 storage_size(src))), &
                    'host to device copy')
  end subroutine gpu_upload_r1

  subroutine gpu_download_r1(dst, src)
    real(dp), target, contiguous, intent(inout) :: dst(:)
    real(dp), pointer, contiguous, intent(in) :: src(:)

    call check_size(size(dst, kind=c_size_t), size(src, kind=c_size_t), &
                    'gpu_download')
    call check_cuda(x3d2_gpu_memcpy_d2h(c_loc(dst), c_loc(src), &
                                        bytes_of(size(dst, kind=c_size_t), &
                                                 storage_size(dst))), &
                    'device to host copy')
  end subroutine gpu_download_r1

  subroutine gpu_copy_r1(dst, src)
    real(dp), pointer, contiguous, intent(in) :: dst(:), src(:)

    call check_size(size(dst, kind=c_size_t), size(src, kind=c_size_t), &
                    'gpu_copy')
    call check_cuda(x3d2_gpu_memcpy_d2d(c_loc(dst), c_loc(src), &
                                        bytes_of(size(dst, kind=c_size_t), &
                                                 storage_size(dst))), &
                    'device to device copy')
  end subroutine gpu_copy_r1

  subroutine gpu_zero_r1(p)
    real(dp), pointer, contiguous, intent(in) :: p(:)

    ! An all-zero bit pattern is +0 in IEEE 754, real and imaginary parts
    call check_cuda(x3d2_gpu_memset(c_loc(p), 0, &
                                    bytes_of(size(p, kind=c_size_t), &
                                             storage_size(p))), &
                    'device memset')
  end subroutine gpu_zero_r1

  subroutine gpu_allocate_r2(p, n, what)
    real(dp), pointer, contiguous, intent(out) :: p(:, :)
    integer, intent(in) :: n(2)
    character(len=*), intent(in) :: what

    type(c_ptr) :: cp
    real(dp) :: elem

    call check_cuda(x3d2_gpu_malloc(cp, bytes_of(product(int(n, c_size_t)), &
                                                 storage_size(elem))), &
                    'device allocation of '//what)
    call c_f_pointer(cp, p, n)
  end subroutine gpu_allocate_r2

  subroutine gpu_deallocate_r2(p)
    real(dp), pointer, contiguous, intent(inout) :: p(:, :)

    if (.not. associated(p)) return
    call check_cuda(x3d2_gpu_free(c_loc(p)), 'device free')
    nullify (p)
  end subroutine gpu_deallocate_r2

  subroutine gpu_upload_r2(dst, src)
    real(dp), pointer, contiguous, intent(in) :: dst(:, :)
    real(dp), target, contiguous, intent(in) :: src(:, :)

    call check_size(size(dst, kind=c_size_t), size(src, kind=c_size_t), &
                    'gpu_upload')
    call check_cuda(x3d2_gpu_memcpy_h2d(c_loc(dst), c_loc(src), &
                                        bytes_of(size(src, kind=c_size_t), &
                                                 storage_size(src))), &
                    'host to device copy')
  end subroutine gpu_upload_r2

  subroutine gpu_download_r2(dst, src)
    real(dp), target, contiguous, intent(inout) :: dst(:, :)
    real(dp), pointer, contiguous, intent(in) :: src(:, :)

    call check_size(size(dst, kind=c_size_t), size(src, kind=c_size_t), &
                    'gpu_download')
    call check_cuda(x3d2_gpu_memcpy_d2h(c_loc(dst), c_loc(src), &
                                        bytes_of(size(dst, kind=c_size_t), &
                                                 storage_size(dst))), &
                    'device to host copy')
  end subroutine gpu_download_r2

  subroutine gpu_copy_r2(dst, src)
    real(dp), pointer, contiguous, intent(in) :: dst(:, :), src(:, :)

    call check_size(size(dst, kind=c_size_t), size(src, kind=c_size_t), &
                    'gpu_copy')
    call check_cuda(x3d2_gpu_memcpy_d2d(c_loc(dst), c_loc(src), &
                                        bytes_of(size(dst, kind=c_size_t), &
                                                 storage_size(dst))), &
                    'device to device copy')
  end subroutine gpu_copy_r2

  subroutine gpu_zero_r2(p)
    real(dp), pointer, contiguous, intent(in) :: p(:, :)

    ! An all-zero bit pattern is +0 in IEEE 754, real and imaginary parts
    call check_cuda(x3d2_gpu_memset(c_loc(p), 0, &
                                    bytes_of(size(p, kind=c_size_t), &
                                             storage_size(p))), &
                    'device memset')
  end subroutine gpu_zero_r2

  subroutine gpu_allocate_r3(p, n, what)
    real(dp), pointer, contiguous, intent(out) :: p(:, :, :)
    integer, intent(in) :: n(3)
    character(len=*), intent(in) :: what

    type(c_ptr) :: cp
    real(dp) :: elem

    call check_cuda(x3d2_gpu_malloc(cp, bytes_of(product(int(n, c_size_t)), &
                                                 storage_size(elem))), &
                    'device allocation of '//what)
    call c_f_pointer(cp, p, n)
  end subroutine gpu_allocate_r3

  subroutine gpu_deallocate_r3(p)
    real(dp), pointer, contiguous, intent(inout) :: p(:, :, :)

    if (.not. associated(p)) return
    call check_cuda(x3d2_gpu_free(c_loc(p)), 'device free')
    nullify (p)
  end subroutine gpu_deallocate_r3

  subroutine gpu_upload_r3(dst, src)
    real(dp), pointer, contiguous, intent(in) :: dst(:, :, :)
    real(dp), target, contiguous, intent(in) :: src(:, :, :)

    call check_size(size(dst, kind=c_size_t), size(src, kind=c_size_t), &
                    'gpu_upload')
    call check_cuda(x3d2_gpu_memcpy_h2d(c_loc(dst), c_loc(src), &
                                        bytes_of(size(src, kind=c_size_t), &
                                                 storage_size(src))), &
                    'host to device copy')
  end subroutine gpu_upload_r3

  subroutine gpu_download_r3(dst, src)
    real(dp), target, contiguous, intent(inout) :: dst(:, :, :)
    real(dp), pointer, contiguous, intent(in) :: src(:, :, :)

    call check_size(size(dst, kind=c_size_t), size(src, kind=c_size_t), &
                    'gpu_download')
    call check_cuda(x3d2_gpu_memcpy_d2h(c_loc(dst), c_loc(src), &
                                        bytes_of(size(dst, kind=c_size_t), &
                                                 storage_size(dst))), &
                    'device to host copy')
  end subroutine gpu_download_r3

  subroutine gpu_copy_r3(dst, src)
    real(dp), pointer, contiguous, intent(in) :: dst(:, :, :), src(:, :, :)

    call check_size(size(dst, kind=c_size_t), size(src, kind=c_size_t), &
                    'gpu_copy')
    call check_cuda(x3d2_gpu_memcpy_d2d(c_loc(dst), c_loc(src), &
                                        bytes_of(size(dst, kind=c_size_t), &
                                                 storage_size(dst))), &
                    'device to device copy')
  end subroutine gpu_copy_r3

  subroutine gpu_zero_r3(p)
    real(dp), pointer, contiguous, intent(in) :: p(:, :, :)

    ! An all-zero bit pattern is +0 in IEEE 754, real and imaginary parts
    call check_cuda(x3d2_gpu_memset(c_loc(p), 0, &
                                    bytes_of(size(p, kind=c_size_t), &
                                             storage_size(p))), &
                    'device memset')
  end subroutine gpu_zero_r3

  subroutine gpu_allocate_c1(p, n, what)
    complex(dp), pointer, contiguous, intent(out) :: p(:)
    integer, intent(in) :: n(1)
    character(len=*), intent(in) :: what

    type(c_ptr) :: cp
    complex(dp) :: elem

    call check_cuda(x3d2_gpu_malloc(cp, bytes_of(product(int(n, c_size_t)), &
                                                 storage_size(elem))), &
                    'device allocation of '//what)
    call c_f_pointer(cp, p, n)
  end subroutine gpu_allocate_c1

  subroutine gpu_deallocate_c1(p)
    complex(dp), pointer, contiguous, intent(inout) :: p(:)

    if (.not. associated(p)) return
    call check_cuda(x3d2_gpu_free(c_loc(p)), 'device free')
    nullify (p)
  end subroutine gpu_deallocate_c1

  subroutine gpu_upload_c1(dst, src)
    complex(dp), pointer, contiguous, intent(in) :: dst(:)
    complex(dp), target, contiguous, intent(in) :: src(:)

    call check_size(size(dst, kind=c_size_t), size(src, kind=c_size_t), &
                    'gpu_upload')
    call check_cuda(x3d2_gpu_memcpy_h2d(c_loc(dst), c_loc(src), &
                                        bytes_of(size(src, kind=c_size_t), &
                                                 storage_size(src))), &
                    'host to device copy')
  end subroutine gpu_upload_c1

  subroutine gpu_download_c1(dst, src)
    complex(dp), target, contiguous, intent(inout) :: dst(:)
    complex(dp), pointer, contiguous, intent(in) :: src(:)

    call check_size(size(dst, kind=c_size_t), size(src, kind=c_size_t), &
                    'gpu_download')
    call check_cuda(x3d2_gpu_memcpy_d2h(c_loc(dst), c_loc(src), &
                                        bytes_of(size(dst, kind=c_size_t), &
                                                 storage_size(dst))), &
                    'device to host copy')
  end subroutine gpu_download_c1

  subroutine gpu_copy_c1(dst, src)
    complex(dp), pointer, contiguous, intent(in) :: dst(:), src(:)

    call check_size(size(dst, kind=c_size_t), size(src, kind=c_size_t), &
                    'gpu_copy')
    call check_cuda(x3d2_gpu_memcpy_d2d(c_loc(dst), c_loc(src), &
                                        bytes_of(size(dst, kind=c_size_t), &
                                                 storage_size(dst))), &
                    'device to device copy')
  end subroutine gpu_copy_c1

  subroutine gpu_zero_c1(p)
    complex(dp), pointer, contiguous, intent(in) :: p(:)

    ! An all-zero bit pattern is +0 in IEEE 754, real and imaginary parts
    call check_cuda(x3d2_gpu_memset(c_loc(p), 0, &
                                    bytes_of(size(p, kind=c_size_t), &
                                             storage_size(p))), &
                    'device memset')
  end subroutine gpu_zero_c1

  subroutine gpu_allocate_c2(p, n, what)
    complex(dp), pointer, contiguous, intent(out) :: p(:, :)
    integer, intent(in) :: n(2)
    character(len=*), intent(in) :: what

    type(c_ptr) :: cp
    complex(dp) :: elem

    call check_cuda(x3d2_gpu_malloc(cp, bytes_of(product(int(n, c_size_t)), &
                                                 storage_size(elem))), &
                    'device allocation of '//what)
    call c_f_pointer(cp, p, n)
  end subroutine gpu_allocate_c2

  subroutine gpu_deallocate_c2(p)
    complex(dp), pointer, contiguous, intent(inout) :: p(:, :)

    if (.not. associated(p)) return
    call check_cuda(x3d2_gpu_free(c_loc(p)), 'device free')
    nullify (p)
  end subroutine gpu_deallocate_c2

  subroutine gpu_upload_c2(dst, src)
    complex(dp), pointer, contiguous, intent(in) :: dst(:, :)
    complex(dp), target, contiguous, intent(in) :: src(:, :)

    call check_size(size(dst, kind=c_size_t), size(src, kind=c_size_t), &
                    'gpu_upload')
    call check_cuda(x3d2_gpu_memcpy_h2d(c_loc(dst), c_loc(src), &
                                        bytes_of(size(src, kind=c_size_t), &
                                                 storage_size(src))), &
                    'host to device copy')
  end subroutine gpu_upload_c2

  subroutine gpu_download_c2(dst, src)
    complex(dp), target, contiguous, intent(inout) :: dst(:, :)
    complex(dp), pointer, contiguous, intent(in) :: src(:, :)

    call check_size(size(dst, kind=c_size_t), size(src, kind=c_size_t), &
                    'gpu_download')
    call check_cuda(x3d2_gpu_memcpy_d2h(c_loc(dst), c_loc(src), &
                                        bytes_of(size(dst, kind=c_size_t), &
                                                 storage_size(dst))), &
                    'device to host copy')
  end subroutine gpu_download_c2

  subroutine gpu_copy_c2(dst, src)
    complex(dp), pointer, contiguous, intent(in) :: dst(:, :), src(:, :)

    call check_size(size(dst, kind=c_size_t), size(src, kind=c_size_t), &
                    'gpu_copy')
    call check_cuda(x3d2_gpu_memcpy_d2d(c_loc(dst), c_loc(src), &
                                        bytes_of(size(dst, kind=c_size_t), &
                                                 storage_size(dst))), &
                    'device to device copy')
  end subroutine gpu_copy_c2

  subroutine gpu_zero_c2(p)
    complex(dp), pointer, contiguous, intent(in) :: p(:, :)

    ! An all-zero bit pattern is +0 in IEEE 754, real and imaginary parts
    call check_cuda(x3d2_gpu_memset(c_loc(p), 0, &
                                    bytes_of(size(p, kind=c_size_t), &
                                             storage_size(p))), &
                    'device memset')
  end subroutine gpu_zero_c2

  subroutine gpu_allocate_c3(p, n, what)
    complex(dp), pointer, contiguous, intent(out) :: p(:, :, :)
    integer, intent(in) :: n(3)
    character(len=*), intent(in) :: what

    type(c_ptr) :: cp
    complex(dp) :: elem

    call check_cuda(x3d2_gpu_malloc(cp, bytes_of(product(int(n, c_size_t)), &
                                                 storage_size(elem))), &
                    'device allocation of '//what)
    call c_f_pointer(cp, p, n)
  end subroutine gpu_allocate_c3

  subroutine gpu_deallocate_c3(p)
    complex(dp), pointer, contiguous, intent(inout) :: p(:, :, :)

    if (.not. associated(p)) return
    call check_cuda(x3d2_gpu_free(c_loc(p)), 'device free')
    nullify (p)
  end subroutine gpu_deallocate_c3

  subroutine gpu_upload_c3(dst, src)
    complex(dp), pointer, contiguous, intent(in) :: dst(:, :, :)
    complex(dp), target, contiguous, intent(in) :: src(:, :, :)

    call check_size(size(dst, kind=c_size_t), size(src, kind=c_size_t), &
                    'gpu_upload')
    call check_cuda(x3d2_gpu_memcpy_h2d(c_loc(dst), c_loc(src), &
                                        bytes_of(size(src, kind=c_size_t), &
                                                 storage_size(src))), &
                    'host to device copy')
  end subroutine gpu_upload_c3

  subroutine gpu_download_c3(dst, src)
    complex(dp), target, contiguous, intent(inout) :: dst(:, :, :)
    complex(dp), pointer, contiguous, intent(in) :: src(:, :, :)

    call check_size(size(dst, kind=c_size_t), size(src, kind=c_size_t), &
                    'gpu_download')
    call check_cuda(x3d2_gpu_memcpy_d2h(c_loc(dst), c_loc(src), &
                                        bytes_of(size(dst, kind=c_size_t), &
                                                 storage_size(dst))), &
                    'device to host copy')
  end subroutine gpu_download_c3

  subroutine gpu_copy_c3(dst, src)
    complex(dp), pointer, contiguous, intent(in) :: dst(:, :, :), src(:, :, :)

    call check_size(size(dst, kind=c_size_t), size(src, kind=c_size_t), &
                    'gpu_copy')
    call check_cuda(x3d2_gpu_memcpy_d2d(c_loc(dst), c_loc(src), &
                                        bytes_of(size(dst, kind=c_size_t), &
                                                 storage_size(dst))), &
                    'device to device copy')
  end subroutine gpu_copy_c3

  subroutine gpu_zero_c3(p)
    complex(dp), pointer, contiguous, intent(in) :: p(:, :, :)

    ! An all-zero bit pattern is +0 in IEEE 754, real and imaginary parts
    call check_cuda(x3d2_gpu_memset(c_loc(p), 0, &
                                    bytes_of(size(p, kind=c_size_t), &
                                             storage_size(p))), &
                    'device memset')
  end subroutine gpu_zero_c3

  pure integer(c_size_t) function bytes_of(n, bits)
    !! The bytes of n elements of bits bits each
    integer(c_size_t), intent(in) :: n
    integer, intent(in) :: bits

    bytes_of = n*int(bits/8, c_size_t)
  end function bytes_of

end module m_cuda_memory
