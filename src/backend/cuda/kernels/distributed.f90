module m_cuda_kernels_dist
  !! Interfaces to the CUDA C++ kernels of the distributed compact solve,
  !! the fused transport terms, the exact reduced solve and the
  !! pentadiagonal solves (distributed.cu). Pencils are (SZ, n2, n_groups)
  !! device arrays passed with their own n2; halos are (SZ, 4, n_groups)
  !! and the coupling buffers (SZ, 1, n_groups). Each launcher returns the
  !! launch status.
  use iso_c_binding, only: c_int

  use m_common, only: dp

  implicit none

  interface
    integer(c_int) function x3d2_cuda_der_univ_dist( &
      du, du_n2, send_u_s, send_u_e, u, u_n2, u_s, u_e, n_tds, n_rhs, &
      coeffs_s, coeffs_e, coeffs, ffr, fbc, faf, n_groups) &
      bind(c, name='x3d2_cuda_der_univ_dist')
      import :: c_int, dp
      !dir$ ignore_tkr (d) du
      real(dp), intent(inout) :: du(*)
      !dir$ ignore_tkr (d) send_u_s, send_u_e
      real(dp), intent(out) :: send_u_s(*), send_u_e(*)
      !dir$ ignore_tkr (d) u, u_s, u_e, coeffs_s, coeffs_e, coeffs, ffr, fbc
      !dir$ ignore_tkr (d) faf
      real(dp), intent(in) :: u(*), u_s(*), u_e(*), coeffs_s(*), &
                              coeffs_e(*), coeffs(*), ffr(*), &
                              fbc(*), faf(*)
      integer(c_int), value :: du_n2, u_n2, n_tds, n_rhs, n_groups
    end function x3d2_cuda_der_univ_dist

    integer(c_int) function x3d2_cuda_der_univ_subs( &
      du, du_n2, recv_u_s, recv_u_e, n, dist_sa, dist_sc, strch, n_groups) &
      bind(c, name='x3d2_cuda_der_univ_subs')
      import :: c_int, dp
      !dir$ ignore_tkr (d) du
      real(dp), intent(inout) :: du(*)
      !dir$ ignore_tkr (d) recv_u_s, recv_u_e, dist_sa, dist_sc, strch
      real(dp), intent(in) :: recv_u_s(*), recv_u_e(*), &
                              dist_sa(*), dist_sc(*), strch(*)
      integer(c_int), value :: du_n2, n, n_groups
    end function x3d2_cuda_der_univ_subs

    integer(c_int) function x3d2_cuda_der_univ_subs_exact( &
      du, du_n2, x_s, x_e, n, dist_sa, dist_sc, strch, n_groups) &
      bind(c, name='x3d2_cuda_der_univ_subs_exact')
      import :: c_int, dp
      !dir$ ignore_tkr (d) du
      real(dp), intent(inout) :: du(*)
      !dir$ ignore_tkr (d) x_s, x_e, dist_sa, dist_sc, strch
      real(dp), intent(in) :: x_s(*), x_e(*), dist_sa(*), &
                              dist_sc(*), strch(*)
      integer(c_int), value :: du_n2, n, n_groups
    end function x3d2_cuda_der_univ_subs_exact

    integer(c_int) function x3d2_cuda_transeq_3fused_dist( &
      du, dud, d2u, out_n2, send_du_s, send_du_e, send_dud_s, send_dud_e, &
      send_d2u_s, send_d2u_e, u, u_n2, u_s, u_e, v, v_n2, v_s, v_e, n_tds, &
      n_rhs, du_coeffs_s, du_coeffs_e, du_coeffs, du_fw, du_bw, du_af, &
      dud_coeffs_s, dud_coeffs_e, dud_coeffs, dud_fw, dud_bw, dud_af, &
      d2u_coeffs_s, d2u_coeffs_e, d2u_coeffs, d2u_fw, d2u_bw, d2u_af, &
      n_groups) &
      bind(c, name='x3d2_cuda_transeq_3fused_dist')
      !! du, dud and d2u share the padded length out_n2.
      import :: c_int, dp
      !dir$ ignore_tkr (d) du, dud, d2u
      real(dp), intent(inout) :: du(*), dud(*), d2u(*)
      !dir$ ignore_tkr (d) send_du_s, send_du_e, send_dud_s, send_dud_e
      !dir$ ignore_tkr (d) send_d2u_s, send_d2u_e
      real(dp), intent(out) :: send_du_s(*), send_du_e(*), &
                               send_dud_s(*), send_dud_e(*), &
                               send_d2u_s(*), send_d2u_e(*)
      !dir$ ignore_tkr (d) u, u_s, u_e, v, v_s, v_e
      real(dp), intent(in) :: u(*), u_s(*), u_e(*), v(*), v_s(*), &
                              v_e(*)
      !dir$ ignore_tkr (d) du_coeffs_s, du_coeffs_e, du_coeffs, du_fw, du_bw
      !dir$ ignore_tkr (d) du_af
      real(dp), intent(in) :: du_coeffs_s(*), du_coeffs_e(*), &
                              du_coeffs(*), du_fw(*), du_bw(*), &
                              du_af(*)
      !dir$ ignore_tkr (d) dud_coeffs_s, dud_coeffs_e, dud_coeffs, dud_fw
      !dir$ ignore_tkr (d) dud_bw, dud_af
      real(dp), intent(in) :: dud_coeffs_s(*), dud_coeffs_e(*), &
                              dud_coeffs(*), dud_fw(*), dud_bw(*), &
                              dud_af(*)
      !dir$ ignore_tkr (d) d2u_coeffs_s, d2u_coeffs_e, d2u_coeffs, d2u_fw
      !dir$ ignore_tkr (d) d2u_bw, d2u_af
      real(dp), intent(in) :: d2u_coeffs_s(*), d2u_coeffs_e(*), &
                              d2u_coeffs(*), d2u_fw(*), d2u_bw(*), &
                              d2u_af(*)
      integer(c_int), value :: out_n2, u_n2, v_n2, n_tds, n_rhs, n_groups
    end function x3d2_cuda_transeq_3fused_dist

    integer(c_int) function x3d2_cuda_transeq_3fused_subs( &
      r_du, dud, d2u, out_n2, conv, conv_n2, recv_du_s, recv_du_e, &
      recv_dud_s, recv_dud_e, recv_d2u_s, recv_d2u_e, n, nu, du_sa, du_sc, &
      du_strch, dud_sa, dud_sc, dud_strch, d2u_sa, d2u_sc, d2u_strch, &
      d2u_strch_cor, n_groups) &
      bind(c, name='x3d2_cuda_transeq_3fused_subs')
      !! r_du holds du on entry; r_du, dud and d2u share out_n2.
      import :: c_int, dp
      !dir$ ignore_tkr (d) r_du
      real(dp), intent(inout) :: r_du(*)
      !dir$ ignore_tkr (d) dud, d2u, conv, recv_du_s, recv_du_e, recv_dud_s
      !dir$ ignore_tkr (d) recv_dud_e, recv_d2u_s, recv_d2u_e
      real(dp), intent(in) :: dud(*), d2u(*), conv(*), &
                              recv_du_s(*), recv_du_e(*), &
                              recv_dud_s(*), recv_dud_e(*), &
                              recv_d2u_s(*), recv_d2u_e(*)
      !dir$ ignore_tkr (d) du_sa, du_sc, du_strch, dud_sa, dud_sc, dud_strch
      !dir$ ignore_tkr (d) d2u_sa, d2u_sc, d2u_strch, d2u_strch_cor
      real(dp), intent(in) :: du_sa(*), du_sc(*), du_strch(*), &
                              dud_sa(*), dud_sc(*), dud_strch(*), &
                              d2u_sa(*), d2u_sc(*), d2u_strch(*), &
                              d2u_strch_cor(*)
      real(dp), value :: nu
      integer(c_int), value :: out_n2, conv_n2, n, n_groups
    end function x3d2_cuda_transeq_3fused_subs

    integer(c_int) function x3d2_cuda_pack_reduced_rows(rows, d_s, d_e, nl) &
      bind(c, name='x3d2_cuda_pack_reduced_rows')
      import :: c_int, dp
      !dir$ ignore_tkr (d) rows
      real(dp), intent(out) :: rows(*)
      !dir$ ignore_tkr (d) d_s, d_e
      real(dp), intent(in) :: d_s(*), d_e(*)
      integer(c_int), value :: nl
    end function x3d2_cuda_pack_reduced_rows

    integer(c_int) function x3d2_cuda_solve_reduced_lines( &
      x_s, x_e, rows, lo, den, cp, z, corner_g, zfac, np, me, nl) &
      bind(c, name='x3d2_cuda_solve_reduced_lines')
      import :: c_int, dp
      !dir$ ignore_tkr (d) x_s, x_e
      real(dp), intent(out) :: x_s(*), x_e(*)
      !dir$ ignore_tkr (d) rows
      real(dp), intent(inout) :: rows(*)
      !dir$ ignore_tkr (d) lo, den, cp, z
      real(dp), intent(in) :: lo(*), den(*), cp(*), z(*)
      real(dp), value :: corner_g, zfac
      integer(c_int), value :: np, me, nl
    end function x3d2_cuda_solve_reduced_lines

    integer(c_int) function x3d2_cuda_der_penta_full( &
      du, du_n2, u, u_n2, u_s, u_e, n_tds, n_rhs, coeffs_s, coeffs_e, &
      coeffs, ffr, faf, fsa, fbw, beta, beta_s, n_groups) &
      bind(c, name='x3d2_cuda_der_penta_full')
      import :: c_int, dp
      !dir$ ignore_tkr (d) du
      real(dp), intent(inout) :: du(*)
      !dir$ ignore_tkr (d) u, u_s, u_e, coeffs_s, coeffs_e, coeffs, ffr, faf
      !dir$ ignore_tkr (d) fsa, fbw
      real(dp), intent(in) :: u(*), u_s(*), u_e(*), coeffs_s(*), &
                              coeffs_e(*), coeffs(*), ffr(*), &
                              faf(*), fsa(*), fbw(*)
      real(dp), value :: beta, beta_s
      integer(c_int), value :: du_n2, u_n2, n_tds, n_rhs, n_groups
    end function x3d2_cuda_der_penta_full

    integer(c_int) function x3d2_cuda_der_penta_periodic( &
      du, du_n2, u, u_n2, u_s, u_e, n_tds, n_rhs, coeffs_s, coeffs_e, &
      coeffs, ffr, faf, fsa, fbw, beta, beta_s, alpha, n_groups) &
      bind(c, name='x3d2_cuda_der_penta_periodic')
      !! n_tds is at most 1024; a longer line returns an error.
      import :: c_int, dp
      !dir$ ignore_tkr (d) du
      real(dp), intent(inout) :: du(*)
      !dir$ ignore_tkr (d) u, u_s, u_e, coeffs_s, coeffs_e, coeffs, ffr, faf
      !dir$ ignore_tkr (d) fsa, fbw
      real(dp), intent(in) :: u(*), u_s(*), u_e(*), coeffs_s(*), &
                              coeffs_e(*), coeffs(*), ffr(*), &
                              faf(*), fsa(*), fbw(*)
      real(dp), value :: beta, beta_s, alpha
      integer(c_int), value :: du_n2, u_n2, n_tds, n_rhs, n_groups
    end function x3d2_cuda_der_penta_periodic
  end interface

end module m_cuda_kernels_dist
