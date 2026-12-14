module m_cuda_kernels_thom
  !! Interfaces to the CUDA C++ Thomas kernels (thomas.cu), which apply a
  !! compact scheme along undecomposed pencils. du and u are (SZ, n2,
  !! n_groups) device arrays, each passed with its own n2; du must hold
  !! n_rhs points. The coefficient arrays are those of cuda_tdsops_t. Each
  !! launcher returns the launch status.
  use iso_c_binding, only: c_int

  use m_common, only: dp

  implicit none

  interface
    integer(c_int) function x3d2_cuda_der_univ_thom( &
      du, du_n2, u, u_n2, n_tds, n_rhs, coeffs_s, coeffs_e, coeffs, &
      thom_f, thom_s, thom_w, strch, n_groups) &
      bind(c, name='x3d2_cuda_der_univ_thom')
      import :: c_int, dp
      !dir$ ignore_tkr (d) du
      real(dp), intent(inout) :: du(*)
      !dir$ ignore_tkr (d) u, coeffs_s, coeffs_e, coeffs, thom_f, thom_s
      !dir$ ignore_tkr (d) thom_w, strch
      real(dp), intent(in) :: u(*), coeffs_s(*), coeffs_e(*), &
                              coeffs(*), thom_f(*), thom_s(*), &
                              thom_w(*), strch(*)
      integer(c_int), value :: du_n2, u_n2, n_tds, n_rhs, n_groups
    end function x3d2_cuda_der_univ_thom

    integer(c_int) function x3d2_cuda_der_univ_thom_per( &
      du, du_n2, u, u_n2, n, coeffs, alpha, thom_f, thom_s, thom_w, &
      thom_p, strch, n_groups) &
      bind(c, name='x3d2_cuda_der_univ_thom_per')
      import :: c_int, dp
      !dir$ ignore_tkr (d) du
      real(dp), intent(inout) :: du(*)
      !dir$ ignore_tkr (d) u, coeffs, thom_f, thom_s, thom_w, thom_p, strch
      real(dp), intent(in) :: u(*), coeffs(*), thom_f(*), &
                              thom_s(*), thom_w(*), thom_p(*), &
                              strch(*)
      real(dp), value :: alpha
      integer(c_int), value :: du_n2, u_n2, n, n_groups
    end function x3d2_cuda_der_univ_thom_per
  end interface

end module m_cuda_kernels_thom
