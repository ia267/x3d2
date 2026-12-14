module m_cuda_exec_dist
  use cudafor, only: dim3

  use m_common, only: dp
  use m_cuda_common, only: SZ
  use m_cuda_dist_reduced, only: solve_reduced_exact_cuda
  use m_mesh_content, only: par_t
  use m_cuda_errors, only: check_cuda
  use m_cuda_kernels_dist, only: x3d2_cuda_der_univ_dist, &
                                 x3d2_cuda_der_univ_subs, &
                                 x3d2_cuda_der_univ_subs_exact, &
                                 x3d2_cuda_transeq_3fused_dist, &
                                 x3d2_cuda_transeq_3fused_subs, &
                                 x3d2_cuda_der_penta_full, &
                                 x3d2_cuda_der_penta_periodic
  use m_cuda_sendrecv, only: sendrecv_fields, sendrecv_3fields
  use m_cuda_tdsops, only: cuda_tdsops_t

  implicit none

contains

  subroutine exec_dist_tds_compact( &
    du, u, u_recv_s, u_recv_e, du_send_s, du_send_e, du_recv_s, du_recv_e, &
    tdsops, par, dir, blocks, threads &
    )
    !! Distributed compact solve along dir. The reduced system that couples
    !! the ranks is solved with the neighbour-only 2x2 approximation, or
    !! exactly on the device where tdsops%dist_exact asks for it (see
    !! m_dist_reduced and m_cuda_dist_reduced).
    implicit none

    ! du = d(u)
    real(dp), device, dimension(:, :, :), intent(out) :: du
    real(dp), device, dimension(:, :, :), intent(in) :: u, u_recv_s, u_recv_e

    ! The ones below are intent(out) just so that we can write data in them,
    ! not because we actually need the data they store later where this
    ! subroutine is called. We absolutely don't care the data they pass back
    real(dp), device, dimension(:, :, :), intent(out) :: &
      du_send_s, du_send_e, du_recv_s, du_recv_e

    type(cuda_tdsops_t), intent(in) :: tdsops
    type(par_t), intent(in) :: par
    integer, intent(in) :: dir
    type(dim3), intent(in) :: blocks, threads

    integer :: n_data

    n_data = SZ*blocks%x

    call check_cuda(x3d2_cuda_der_univ_dist( &
                    du, size(du, 2), du_send_s, du_send_e, u, size(u, 2), &
                    u_recv_s, u_recv_e, tdsops%n_tds, tdsops%n_rhs, &
                    tdsops%coeffs_s_dev, tdsops%coeffs_e_dev, &
                    tdsops%coeffs_dev, tdsops%dist_fw_dev, &
                    tdsops%dist_bw_dev, tdsops%dist_af_dev, blocks%x), &
                    'x3d2_cuda_der_univ_dist')

    if (tdsops%dist_exact .and. par%nproc_dir(dir) > 1) then
      call solve_reduced_exact_cuda(du_recv_s, du_recv_e, du_send_s, &
                                    du_send_e, tdsops, par, dir, blocks, &
                                    threads)

      call check_cuda(x3d2_cuda_der_univ_subs_exact( &
                      du, size(du, 2), du_recv_s, du_recv_e, tdsops%n_tds, &
                      tdsops%dist_sa_dev, tdsops%dist_sc_dev, &
                      tdsops%stretch_dev, blocks%x), &
                      'x3d2_cuda_der_univ_subs_exact')
    else
      ! halo exchange for 2x2 systems
      call sendrecv_fields(du_recv_s, du_recv_e, du_send_s, du_send_e, &
                           n_data, par%nproc_dir(dir), par%pprev(dir), &
                           par%pnext(dir))

      call check_cuda(x3d2_cuda_der_univ_subs( &
                      du, size(du, 2), du_recv_s, du_recv_e, tdsops%n_tds, &
                      tdsops%dist_sa_dev, tdsops%dist_sc_dev, &
                      tdsops%stretch_dev, blocks%x), &
                      'x3d2_cuda_der_univ_subs')
    end if

  end subroutine exec_dist_tds_compact

  subroutine exec_dist_transeq_3fused( &
    r_du, u, u_recv_s, u_recv_e, v, v_recv_s, v_recv_e, &
    dud, d2u, &
    du_send_s, du_send_e, du_recv_s, du_recv_e, &
    dud_send_s, dud_send_e, dud_recv_s, dud_recv_e, &
    d2u_send_s, d2u_send_e, d2u_recv_s, d2u_recv_e, &
    tdsops_du, tdsops_dud, tdsops_d2u, nu, nproc, pprev, pnext, &
    blocks, threads &
    )
    implicit none

    ! r_du = -1/2*(v*d1(u) + d1(u*v)) + nu*d2(u)
    !> The result array, it is also used as temporary storage
    real(dp), device, dimension(:, :, :), intent(out) :: r_du
    real(dp), device, dimension(:, :, :), intent(in) :: u, u_recv_s, u_recv_e
    real(dp), device, dimension(:, :, :), intent(in) :: v, v_recv_s, v_recv_e

    ! The ones below are intent(out) just so that we can write data in them,
    ! not because we actually need the data they store later where this
    ! subroutine is called. We absolutely don't care the data they pass back
    real(dp), device, dimension(:, :, :), intent(out) :: dud, d2u
    real(dp), device, dimension(:, :, :), intent(out) :: &
      du_send_s, du_send_e, du_recv_s, du_recv_e, &
      dud_send_s, dud_send_e, dud_recv_s, dud_recv_e, &
      d2u_send_s, d2u_send_e, d2u_recv_s, d2u_recv_e

    type(cuda_tdsops_t), intent(in) :: tdsops_du, tdsops_dud, tdsops_d2u
    real(dp), intent(in) :: nu
    integer, intent(in) :: nproc, pprev, pnext
    type(dim3), intent(in) :: blocks, threads

    integer :: n_data

    n_data = SZ*1*blocks%x

    ! r_du, dud and d2u are blocks of one allocator: one padded length
    call check_cuda(x3d2_cuda_transeq_3fused_dist( &
                    r_du, dud, d2u, size(r_du, 2), &
                    du_send_s, du_send_e, dud_send_s, dud_send_e, &
                    d2u_send_s, d2u_send_e, &
                    u, size(u, 2), u_recv_s, u_recv_e, &
                    v, size(v, 2), v_recv_s, v_recv_e, &
                    tdsops_du%n_tds, tdsops_du%n_rhs, &
                    tdsops_du%coeffs_s_dev, tdsops_du%coeffs_e_dev, &
                    tdsops_du%coeffs_dev, tdsops_du%dist_fw_dev, &
                    tdsops_du%dist_bw_dev, tdsops_du%dist_af_dev, &
                    tdsops_dud%coeffs_s_dev, tdsops_dud%coeffs_e_dev, &
                    tdsops_dud%coeffs_dev, tdsops_dud%dist_fw_dev, &
                    tdsops_dud%dist_bw_dev, tdsops_dud%dist_af_dev, &
                    tdsops_d2u%coeffs_s_dev, tdsops_d2u%coeffs_e_dev, &
                    tdsops_d2u%coeffs_dev, tdsops_d2u%dist_fw_dev, &
                    tdsops_d2u%dist_bw_dev, tdsops_d2u%dist_af_dev, &
                    blocks%x), 'x3d2_cuda_transeq_3fused_dist')

    ! halo exchange for 2x2 systems
    call sendrecv_3fields( &
      du_recv_s, du_recv_e, dud_recv_s, dud_recv_e, &
      d2u_recv_s, d2u_recv_e, &
      du_send_s, du_send_e, dud_send_s, dud_send_e, &
      d2u_send_s, d2u_send_e, &
      n_data, nproc, pprev, pnext &
      )

    call check_cuda(x3d2_cuda_transeq_3fused_subs( &
                    r_du, dud, d2u, size(r_du, 2), v, size(v, 2), &
                    du_recv_s, du_recv_e, dud_recv_s, dud_recv_e, &
                    d2u_recv_s, d2u_recv_e, tdsops_du%n_tds, nu, &
                    tdsops_du%dist_sa_dev, tdsops_du%dist_sc_dev, &
                    tdsops_du%stretch_dev, tdsops_dud%dist_sa_dev, &
                    tdsops_dud%dist_sc_dev, tdsops_dud%stretch_dev, &
                    tdsops_d2u%dist_sa_dev, tdsops_d2u%dist_sc_dev, &
                    tdsops_d2u%stretch_dev, tdsops_d2u%stretch_correct_dev, &
                    blocks%x), 'x3d2_cuda_transeq_3fused_subs')

  end subroutine exec_dist_transeq_3fused

  subroutine exec_dist_penta_compact( &
    du, u, u_recv_s, u_recv_e, &
    tdsops, blocks, threads &
    )
    !! Single-GPU non-periodic pentadiagonal compact-FD solve.
    !!
    !! One launch of der_penta_full does the complete forward and backward
    !! solve (5-band LU). No MPI exchange needed for single-GPU.
    !! For multi-GPU periodic extension, a distributed pentadiag reduction
    !! algorithm would be required (future work).
    implicit none

    real(dp), device, dimension(:, :, :), intent(out) :: du
    real(dp), device, dimension(:, :, :), intent(in) :: u, u_recv_s, u_recv_e

    type(cuda_tdsops_t), intent(in) :: tdsops
    type(dim3), intent(in) :: blocks, threads

    call check_cuda(x3d2_cuda_der_penta_full( &
                    du, size(du, 2), u, size(u, 2), u_recv_s, u_recv_e, &
                    tdsops%n_tds, tdsops%n_rhs, tdsops%coeffs_s_dev, &
                    tdsops%coeffs_e_dev, tdsops%coeffs_dev, &
                    tdsops%dist_fw_dev, tdsops%dist_af_dev, &
                    tdsops%dist_sa_dev, tdsops%dist_bw_dev, tdsops%beta, &
                    tdsops%beta_lhs_s, blocks%x), 'x3d2_cuda_der_penta_full')

  end subroutine exec_dist_penta_compact

  subroutine exec_dist_penta_periodic( &
    du, u, u_recv_s, u_recv_e, &
    tdsops, blocks, threads &
    )
    !! Cyclic pentadiagonal compact-FD solve via Sherman-Morrison-Woodbury.
    !! Halos u_recv_s/e must be set to periodic-extension values by the caller.
    implicit none

    real(dp), device, dimension(:, :, :), intent(out) :: du
    real(dp), device, dimension(:, :, :), intent(in) :: u, u_recv_s, u_recv_e

    type(cuda_tdsops_t), intent(in) :: tdsops
    type(dim3), intent(in) :: blocks, threads

    call check_cuda(x3d2_cuda_der_penta_periodic( &
                    du, size(du, 2), u, size(u, 2), u_recv_s, u_recv_e, &
                    tdsops%n_tds, tdsops%n_rhs, tdsops%coeffs_s_dev, &
                    tdsops%coeffs_e_dev, tdsops%coeffs_dev, &
                    tdsops%dist_fw_dev, tdsops%dist_af_dev, &
                    tdsops%dist_sa_dev, tdsops%dist_bw_dev, tdsops%beta, &
                    tdsops%beta_lhs_s, tdsops%alpha, blocks%x), &
                    'x3d2_cuda_der_penta_periodic')

  end subroutine exec_dist_penta_periodic

end module m_cuda_exec_dist
