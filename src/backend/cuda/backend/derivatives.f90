submodule(m_cuda_backend) s_cuda_backend_derivatives
  !! Compact derivative solves for the CUDA backend.
  implicit none

contains

  module subroutine tds_solve_cuda(self, du, u, tdsops)
    implicit none

    class(cuda_backend_t) :: self
    class(field_t), intent(inout) :: du
    class(field_t), intent(in) :: u
    class(tdsops_t), intent(in) :: tdsops

    type(dim3) :: blocks, threads

    ! Thomas is exact along an undecomposed line (see tdsops%prefer_thomas)
    if (tdsops%prefer_thomas) then
      call self%thom_solve(du, u, tdsops)
      return
    end if

    ! Check if direction matches for both in/out fields and dirps
    if (u%dir /= du%dir) then
      call abort_run('DIR mismatch between fields in tds_solve.')
    end if

    blocks = dim3(self%allocator%get_n_groups(u%dir), 1, 1)
    threads = dim3(SZ, 1, 1)

    if (u%data_loc /= NULL_LOC) then
      call du%set_data_loc(move_data_loc(u%data_loc, u%dir, tdsops%move))
    end if

    call tds_solve_dist(self, du, u, tdsops, blocks, threads)

  end subroutine tds_solve_cuda

  module subroutine stretch_correct_add_cuda(self, d2u, du, tdsops)
    !! [[m_base_backend(module):stretch_correct_add(subroutine)]]
    implicit none

    class(cuda_backend_t) :: self
    class(field_t), intent(inout) :: d2u
    class(field_t), intent(in) :: du
    class(tdsops_t), intent(in) :: tdsops

    real(dp), device, pointer, contiguous, dimension(:, :, :) :: d2u_d, du_d

    call resolve_field_t(d2u_d, d2u)
    call resolve_field_t(du_d, du)

    select type (tdsops)
    type is (cuda_tdsops_t)
      call check_cuda(x3d2_cuda_stretch_correct_add( &
                      d2u_d, size(d2u_d, 2), du_d, size(du_d, 2), &
                      tdsops%stretch_correct_dev, tdsops%n_tds, &
                      self%allocator%get_n_groups(d2u%dir)), &
                      'stretch_correct_add_cuda: kernel launch')
    class default
      call abort_run('Expected cuda_tdsops_t in stretch_correct_add_cuda.')
    end select

  end subroutine stretch_correct_add_cuda

  module subroutine thom_solve_cuda(self, du, u, tdsops)
    implicit none

    class(cuda_backend_t) :: self
    class(field_t), intent(inout) :: du
    class(field_t), intent(in) :: u
    class(tdsops_t), intent(in) :: tdsops

    real(dp), device, pointer, contiguous, dimension(:, :, :) :: du_d, u_d
    integer :: n_groups

    if (u%dir /= du%dir) then
      call abort_run('DIR mismatch between fields in thom_solve.')
    end if

    n_groups = self%allocator%get_n_groups(u%dir)

    if (u%data_loc /= NULL_LOC) then
      call du%set_data_loc(move_data_loc(u%data_loc, u%dir, tdsops%move))
    end if

    call resolve_field_t(du_d, du)
    call resolve_field_t(u_d, u)

    select type (tdsops)
    type is (cuda_tdsops_t)
      if (tdsops%periodic) then
        call check_cuda(x3d2_cuda_der_univ_thom_per( &
                        du_d, size(du_d, 2), u_d, size(u_d, 2), &
                        tdsops%n_tds, tdsops%coeffs_dev, tdsops%alpha, &
                        tdsops%thom_f_dev, tdsops%thom_s_dev, &
                        tdsops%thom_w_dev, tdsops%thom_p_dev, &
                        tdsops%stretch_dev, n_groups), &
                        'x3d2_cuda_der_univ_thom_per')
      else
        call check_cuda(x3d2_cuda_der_univ_thom( &
                        du_d, size(du_d, 2), u_d, size(u_d, 2), &
                        tdsops%n_tds, tdsops%n_rhs, tdsops%coeffs_s_dev, &
                        tdsops%coeffs_e_dev, tdsops%coeffs_dev, &
                        tdsops%thom_f_dev, tdsops%thom_s_dev, &
                        tdsops%thom_w_dev, tdsops%stretch_dev, n_groups), &
                        'x3d2_cuda_der_univ_thom')
      end if
    class default
      call abort_run('Expected cuda_tdsops_t in thom_solve_cuda.')
    end select

  end subroutine thom_solve_cuda

  module subroutine tds_solve_dist(self, du, u, tdsops, blocks, threads)
    implicit none

    class(cuda_backend_t) :: self
    class(field_t), intent(inout) :: du
    class(field_t), intent(in) :: u
    class(tdsops_t), intent(in) :: tdsops
    type(dim3), intent(in) :: blocks, threads

    real(dp), device, pointer, dimension(:, :, :) :: du_dev, u_dev

    type(cuda_tdsops_t), pointer :: tdsops_dev

    integer :: n_groups, dir

    dir = u%dir
    n_groups = self%allocator%get_n_groups(u%dir)

    call resolve_field_t(du_dev, du)
    call resolve_field_t(u_dev, u)

    select type (tdsops)
    type is (cuda_tdsops_t); tdsops_dev => tdsops
    end select

    call copy_into_buffers(self%u_send_s_dev, self%u_send_e_dev, u_dev, &
                           tdsops_dev%n_tds)

    call sendrecv_fields(self%u_recv_s_dev, self%u_recv_e_dev, &
                         self%u_send_s_dev, self%u_send_e_dev, &
                         SZ*self%n_halo*n_groups, &
                         self%mesh%par%nproc_dir(dir), &
                         self%mesh%par%pprev(dir), &
                         self%mesh%par%pnext(dir))

    call exec_dist_tds_compact( &
      du_dev, u_dev, &
      self%u_recv_s_dev, self%u_recv_e_dev, &
      self%du_send_s_dev, self%du_send_e_dev, &
      self%du_recv_s_dev, self%du_recv_e_dev, &
      tdsops_dev, self%mesh%par, dir, blocks, threads &
      )

  end subroutine tds_solve_dist

end submodule s_cuda_backend_derivatives
