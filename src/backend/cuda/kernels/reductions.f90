module m_cuda_kernels_reductions
  !! Interfaces to the CUDA C++ reduction kernels (reductions.cu).
  !! Fields are (SZ, f_n2, *) device arrays; n is the line length, n_j the
  !! number of lines per group and n_i (n_i_pad) the number of groups (in
  !! the padded layout). Results go to device scalars that the caller
  !! initialises. Each launcher returns the launch status.
  use iso_c_binding, only: c_int

  use m_common, only: dp

  implicit none

  interface
    integer(c_int) function x3d2_cuda_scalar_product(s, x, y, f_n2, n, n_i, &
                                                     n_i_pad, n_j) &
      bind(c, name='x3d2_cuda_scalar_product')
      import :: c_int, dp
      !dir$ ignore_tkr (d) s
      real(dp), intent(inout) :: s
      !dir$ ignore_tkr (d) x, y
      real(dp), intent(in) :: x(*), y(*)
      integer(c_int), value :: f_n2, n, n_i, n_i_pad, n_j
    end function x3d2_cuda_scalar_product

    integer(c_int) function x3d2_cuda_vector_norm_squared( &
      partial, a, b, c, f_n2, n, n_i, n_i_pad, n_j) &
      bind(c, name='x3d2_cuda_vector_norm_squared')
      !! partial is (ceil(n_j/SZ)*SZ, n_i): each line's sum, 0 past the
      !! last line, for the caller to add in a fixed order.
      import :: c_int, dp
      !dir$ ignore_tkr (d) partial
      real(dp), intent(out) :: partial(*)
      !dir$ ignore_tkr (d) a, b, c
      real(dp), intent(in) :: a(*), b(*), c(*)
      integer(c_int), value :: f_n2, n, n_i, n_i_pad, n_j
    end function x3d2_cuda_vector_norm_squared

    integer(c_int) function x3d2_cuda_field_max_sum( &
      max_f, sum_f, f, f_n2, n, n_i, n_i_pad, n_j) &
      bind(c, name='x3d2_cuda_field_max_sum')
      import :: c_int, dp
      !dir$ ignore_tkr (d) max_f, sum_f
      real(dp), intent(inout) :: max_f, sum_f
      !dir$ ignore_tkr (d) f
      real(dp), intent(in) :: f(*)
      integer(c_int), value :: f_n2, n, n_i, n_i_pad, n_j
    end function x3d2_cuda_field_max_sum

    integer(c_int) function x3d2_cuda_volume_integral(s, f, f_n2, n, n_i, &
                                                      n_i_pad, n_j) &
      bind(c, name='x3d2_cuda_volume_integral')
      import :: c_int, dp
      !dir$ ignore_tkr (d) s
      real(dp), intent(inout) :: s
      !dir$ ignore_tkr (d) f
      real(dp), intent(in) :: f(*)
      integer(c_int), value :: f_n2, n, n_i, n_i_pad, n_j
    end function x3d2_cuda_volume_integral

    integer(c_int) function x3d2_cuda_slice_max_sum( &
      max_f, sum_f, f, f_n2, i_slice, n_i, n_i_pad, n_j) &
      bind(c, name='x3d2_cuda_slice_max_sum')
      import :: c_int, dp
      !dir$ ignore_tkr (d) max_f, sum_f
      real(dp), intent(inout) :: max_f, sum_f
      !dir$ ignore_tkr (d) f
      real(dp), intent(in) :: f(*)
      integer(c_int), value :: f_n2, i_slice, n_i, n_i_pad, n_j
    end function x3d2_cuda_slice_max_sum

    integer(c_int) function x3d2_cuda_x_slice_weighted_sum( &
      sum_f, f, f_n2, w, wz, i_slice, n_i, n_i_pad, n_j) &
      bind(c, name='x3d2_cuda_x_slice_weighted_sum')
      import :: c_int, dp
      !dir$ ignore_tkr (d) sum_f
      real(dp), intent(inout) :: sum_f
      !dir$ ignore_tkr (d) f, w, wz
      real(dp), intent(in) :: f(*), w(*), wz(*)
      integer(c_int), value :: f_n2, i_slice, n_i, n_i_pad, n_j
    end function x3d2_cuda_x_slice_weighted_sum

    integer(c_int) function x3d2_cuda_field_plane_sums( &
      sums, partial, f, f_n2, nx, ny, nz) &
      bind(c, name='x3d2_cuda_field_plane_sums')
      import :: c_int, dp
      !dir$ ignore_tkr (d) sums, partial
      real(dp), intent(out) :: sums(*), partial(*)
      !dir$ ignore_tkr (d) f
      real(dp), intent(in) :: f(*)
      integer(c_int), value :: f_n2, nx, ny, nz
    end function x3d2_cuda_field_plane_sums
  end interface

end module m_cuda_kernels_reductions
