module m_cuda_kernels_elementwise
  !! Interfaces to the element-wise CUDA C++ kernels (elementwise.cu).
  !! Each launcher takes the dimension-2 extent of every array it indexes
  !! and the number of pencil groups, and returns the launch status.
  use iso_c_binding, only: c_int, c_long_long

  use m_common, only: dp

  implicit none

  interface
    integer(c_int) function x3d2_cuda_copy(n, dst, dst_n2, src, src_n2, &
                                           n_groups) &
      bind(c, name='x3d2_cuda_copy')
      import :: c_int, dp
      integer(c_int), value :: n, dst_n2, src_n2, n_groups
      !dir$ ignore_tkr (d) dst
      real(dp), intent(out) :: dst(*)
      !dir$ ignore_tkr (d) src
      real(dp), intent(in) :: src(*)
    end function x3d2_cuda_copy

    integer(c_int) function x3d2_cuda_axpby(n, alpha, x, x_n2, beta, y, &
                                            y_n2, n_groups) &
      bind(c, name='x3d2_cuda_axpby')
      import :: c_int, dp
      integer(c_int), value :: n, x_n2, y_n2, n_groups
      real(dp), value :: alpha, beta
      !dir$ ignore_tkr (d) x
      real(dp), intent(in) :: x(*)
      !dir$ ignore_tkr (d) y
      real(dp), intent(inout) :: y(*)
    end function x3d2_cuda_axpby

    integer(c_int) function x3d2_cuda_pwmul(y, y_n2, x, x_n2, n, n_groups) &
      bind(c, name='x3d2_cuda_pwmul')
      import :: c_int, dp
      integer(c_int), value :: y_n2, x_n2, n, n_groups
      !dir$ ignore_tkr (d) y
      real(dp), intent(inout) :: y(*)
      !dir$ ignore_tkr (d) x
      real(dp), intent(in) :: x(*)
    end function x3d2_cuda_pwmul

    integer(c_int) function x3d2_cuda_buffer_copy(u_send_s, u_send_e, &
                                                  send_n2, u, u_n2, n, &
                                                  n_halo, n_groups) &
      bind(c, name='x3d2_cuda_buffer_copy')
      import :: c_int, dp
      integer(c_int), value :: send_n2, u_n2, n, n_halo, n_groups
      !dir$ ignore_tkr (d) u_send_s, u_send_e
      real(dp), intent(inout) :: u_send_s(*), u_send_e(*)
      !dir$ ignore_tkr (d) u
      real(dp), intent(in) :: u(*)
    end function x3d2_cuda_buffer_copy

    integer(c_int) function x3d2_cuda_field_scale(f, f_n2, alpha, n, &
                                                  n_groups) &
      bind(c, name='x3d2_cuda_field_scale')
      import :: c_int, dp
      integer(c_int), value :: f_n2, n, n_groups
      real(dp), value :: alpha
      !dir$ ignore_tkr (d) f
      real(dp), intent(inout) :: f(*)
    end function x3d2_cuda_field_scale

    integer(c_int) function x3d2_cuda_field_shift(f, f_n2, c, n, n_groups) &
      bind(c, name='x3d2_cuda_field_shift')
      import :: c_int, dp
      integer(c_int), value :: f_n2, n, n_groups
      real(dp), value :: c
      !dir$ ignore_tkr (d) f
      real(dp), intent(inout) :: f(*)
    end function x3d2_cuda_field_shift

    integer(c_int) function x3d2_cuda_stretch_correct_add( &
      d2u, d2u_n2, du, du_n2, correct, n, n_groups) &
      bind(c, name='x3d2_cuda_stretch_correct_add')
      import :: c_int, dp
      integer(c_int), value :: d2u_n2, du_n2, n, n_groups
      !dir$ ignore_tkr (d) d2u
      real(dp), intent(inout) :: d2u(*)
      !dir$ ignore_tkr (d) du, correct
      real(dp), intent(in) :: du(*), correct(*)
    end function x3d2_cuda_stretch_correct_add

    integer(c_int) function x3d2_cuda_fill(a, n, c) &
      bind(c, name='x3d2_cuda_fill')
      !! Sets the n elements of a to c
      import :: c_int, c_long_long, dp
      !dir$ ignore_tkr (d) a
      real(dp), intent(out) :: a(*)
      integer(c_long_long), value :: n
      real(dp), value :: c
    end function x3d2_cuda_fill
  end interface

end module m_cuda_kernels_elementwise
