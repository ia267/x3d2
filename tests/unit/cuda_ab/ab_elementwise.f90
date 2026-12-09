module m_cuda_ab_elementwise
  !! A/B cases for the element-wise kernels (kernels/elementwise.cu).
  !!
  !! Every array gets its own padded n2, larger than the pencil length n,
  !! so a launcher that mixes up the extents of two arrays shows up as a
  !! difference. Outputs are compared over the whole array, padding
  !! included, which also catches writes beyond n.
  use cudafor

  use m_common, only: dp
  use m_cuda_common, only: SZ
  use m_cuda_errors, only: check_cuda
  use m_cuda_kernels_elementwise, only: x3d2_cuda_copy, x3d2_cuda_axpby, &
                                        x3d2_cuda_pwmul, &
                                        x3d2_cuda_buffer_copy, &
                                        x3d2_cuda_field_scale, &
                                        x3d2_cuda_field_shift
  use m_legacy_cuda_kernels_fieldops, only: legacy_copy => copy, &
                                            legacy_axpby => axpby, &
                                            legacy_pwmul => pwmul, &
                                           legacy_buffer_copy => buffer_copy, &
                                           legacy_field_scale => field_scale, &
                                            legacy_field_shift => field_shift
  use m_cuda_ab_util, only: fill_random, compare

  implicit none

  private
  public :: ab_elementwise

  integer, parameter :: n = 37, n_groups = 5, n_halo = 4
  integer, parameter :: x_n2 = n + 3, y_n2 = n + 5, send_n2 = n_halo + 2
  real(dp), parameter :: alpha = 0.7_dp, beta = -1.3_dp

contains

  subroutine ab_elementwise()
    real(dp), allocatable :: x(:, :, :), y(:, :, :), s(:, :, :)
    real(dp), device, allocatable :: x_d(:, :, :), ref_d(:, :, :), &
                                     new_d(:, :, :), ref2_d(:, :, :), &
                                     new2_d(:, :, :)

    allocate (x(SZ, x_n2, n_groups), y(SZ, y_n2, n_groups))
    allocate (s(SZ, send_n2, n_groups))
    call fill_random(x, size(x), 11, specials=.true.)
    call fill_random(y, size(y), 23, specials=.true.)
    call fill_random(s, size(s), 31)
    allocate (x_d, source=x)

    ! copy: dst(:, 1:n, :) = src(:, 1:n, :)
    allocate (ref_d, source=y); allocate (new_d, source=y)
    call legacy_copy<<<n_groups, SZ>>>(n, ref_d, x_d) !&
    call check_cuda(x3d2_cuda_copy(n, new_d, y_n2, x_d, x_n2, n_groups), &
                    'x3d2_cuda_copy')
    call compare('elementwise: copy', ref_d, new_d, size(y))

    ! axpby: y = alpha*x + beta*y
    ref_d = y; new_d = y
    call legacy_axpby<<<n_groups, SZ>>>(n, alpha, x_d, beta, ref_d) !&
    call check_cuda(x3d2_cuda_axpby(n, alpha, x_d, x_n2, beta, new_d, y_n2, &
                                    n_groups), 'x3d2_cuda_axpby')
    call compare('elementwise: axpby', ref_d, new_d, size(y))

    ! pwmul: y = y*x
    ref_d = y; new_d = y
    call legacy_pwmul<<<n_groups, SZ>>>(ref_d, x_d, n) !&
    call check_cuda(x3d2_cuda_pwmul(new_d, y_n2, x_d, x_n2, n, n_groups), &
                    'x3d2_cuda_pwmul')
    call compare('elementwise: pwmul', ref_d, new_d, size(y))

    ! field_scale: f = alpha*f
    ref_d = y; new_d = y
    call legacy_field_scale<<<n_groups, SZ>>>(ref_d, alpha, n) !&
    call check_cuda(x3d2_cuda_field_scale(new_d, y_n2, alpha, n, n_groups), &
                    'x3d2_cuda_field_scale')
    call compare('elementwise: field_scale', ref_d, new_d, size(y))

    ! field_shift: f = f + c
    ref_d = y; new_d = y
    call legacy_field_shift<<<n_groups, SZ>>>(ref_d, beta, n) !&
    call check_cuda(x3d2_cuda_field_shift(new_d, y_n2, beta, n, n_groups), &
                    'x3d2_cuda_field_shift')
    call compare('elementwise: field_shift', ref_d, new_d, size(y))

    ! buffer_copy: the first and last n_halo planes of u into two buffers
    deallocate (ref_d, new_d)
    allocate (ref_d, source=s); allocate (new_d, source=s)
    allocate (ref2_d, source=s); allocate (new2_d, source=s)
    call legacy_buffer_copy<<<n_groups, SZ>>>(ref_d, ref2_d, x_d, n, & !&
                                              n_halo)
    call check_cuda(x3d2_cuda_buffer_copy(new_d, new2_d, send_n2, x_d, x_n2, &
                                          n, n_halo, n_groups), &
                    'x3d2_cuda_buffer_copy')
    call compare('elementwise: buffer_copy start', ref_d, new_d, size(s))
    call compare('elementwise: buffer_copy end', ref2_d, new2_d, size(s))

  end subroutine ab_elementwise

end module m_cuda_ab_elementwise
