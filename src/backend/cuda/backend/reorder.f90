submodule(m_cuda_backend) s_cuda_backend_reorder
  !! Field reordering between pencil directions for the CUDA backend.
  implicit none

contains

  module subroutine reorder_cuda(self, u_o, u_i, direction)
    implicit none

    class(cuda_backend_t) :: self
    class(field_t), intent(inout) :: u_o
    class(field_t), intent(in) :: u_i
    integer, intent(in) :: direction

    real(dp), device, pointer, contiguous, dimension(:, :, :) :: u_o_d, &
                                                                 u_i_d, u_t_d
    class(field_t), pointer :: u_temp
    integer :: nx_p, ny_p, nz_p
    integer, dimension(3) :: dims_padded

    call resolve_field_t(u_o_d, u_o)
    call resolve_field_t(u_i_d, u_i)

    dims_padded = self%allocator%get_padded_dims(DIR_C)
    nx_p = dims_padded(1)
    ny_p = dims_padded(2)
    nz_p = dims_padded(3)

    ! Reorders to or from DIR_C other than X2C and C2X go through a DIR_X
    ! temporary.
    u_temp => null()
    select case (direction)
    case (RDR_C2Y, RDR_C2Z, RDR_Y2C, RDR_Z2C)
      u_temp => self%allocator%get_block(DIR_X)
      call resolve_field_t(u_t_d, u_temp)
    end select

    select case (direction)
    case (RDR_X2Y)
      call launched(x3d2_cuda_reorder_x2y(u_o_d, size(u_o_d, 2), u_i_d, &
                                          size(u_i_d, 2), nx_p, ny_p, nz_p))
    case (RDR_X2Z)
      call launched(x3d2_cuda_reorder_x2z(u_o_d, size(u_o_d, 2), u_i_d, &
                                          size(u_i_d, 2), nx_p, ny_p, nz_p))
    case (RDR_Y2X)
      call launched(x3d2_cuda_reorder_y2x(u_o_d, size(u_o_d, 2), u_i_d, &
                                          size(u_i_d, 2), nx_p, ny_p, nz_p))
    case (RDR_Y2Z)
      call launched(x3d2_cuda_reorder_y2z(u_o_d, size(u_o_d, 2), u_i_d, &
                                          size(u_i_d, 2), nx_p, ny_p, nz_p))
    case (RDR_Z2X)
      call launched(x3d2_cuda_reorder_z2x(u_o_d, size(u_o_d, 2), u_i_d, &
                                          size(u_i_d, 2), nx_p, ny_p, nz_p))
    case (RDR_Z2Y)
      call launched(x3d2_cuda_reorder_z2y(u_o_d, size(u_o_d, 2), u_i_d, &
                                          size(u_i_d, 2), nx_p, ny_p, nz_p))
    case (RDR_C2X)
      call launched(x3d2_cuda_reorder_c2x(u_o_d, size(u_o_d, 2), u_i_d, &
                                          size(u_i_d, 1), size(u_i_d, 2), &
                                          nx_p, ny_p, nz_p))
    case (RDR_C2Y)
      call launched(x3d2_cuda_reorder_c2x(u_t_d, size(u_t_d, 2), u_i_d, &
                                          size(u_i_d, 1), size(u_i_d, 2), &
                                          nx_p, ny_p, nz_p))
      call launched(x3d2_cuda_reorder_x2y(u_o_d, size(u_o_d, 2), u_t_d, &
                                          size(u_t_d, 2), nx_p, ny_p, nz_p))
    case (RDR_C2Z)
      call launched(x3d2_cuda_reorder_c2x(u_t_d, size(u_t_d, 2), u_i_d, &
                                          size(u_i_d, 1), size(u_i_d, 2), &
                                          nx_p, ny_p, nz_p))
      call launched(x3d2_cuda_reorder_x2z(u_o_d, size(u_o_d, 2), u_t_d, &
                                          size(u_t_d, 2), nx_p, ny_p, nz_p))
    case (RDR_X2C)
      call launched(x3d2_cuda_reorder_x2c(u_o_d, size(u_o_d, 1), &
                                          size(u_o_d, 2), u_i_d, &
                                          size(u_i_d, 2), nx_p, ny_p, nz_p))
    case (RDR_Y2C)
      call launched(x3d2_cuda_reorder_y2x(u_t_d, size(u_t_d, 2), u_i_d, &
                                          size(u_i_d, 2), nx_p, ny_p, nz_p))
      call launched(x3d2_cuda_reorder_x2c(u_o_d, size(u_o_d, 1), &
                                          size(u_o_d, 2), u_t_d, &
                                          size(u_t_d, 2), nx_p, ny_p, nz_p))
    case (RDR_Z2C)
      call launched(x3d2_cuda_reorder_z2x(u_t_d, size(u_t_d, 2), u_i_d, &
                                          size(u_i_d, 2), nx_p, ny_p, nz_p))
      call launched(x3d2_cuda_reorder_x2c(u_o_d, size(u_o_d, 1), &
                                          size(u_o_d, 2), u_t_d, &
                                          size(u_t_d, 2), nx_p, ny_p, nz_p))
    case default
      call abort_run('Reorder direction is undefined.')
    end select

    if (associated(u_temp)) call self%allocator%release_block(u_temp)

    ! reorder keeps the data_loc the same
    call u_o%set_data_loc(u_i%data_loc)

  contains

    subroutine launched(ierr)
      integer, intent(in) :: ierr

      call check_cuda(ierr, 'reorder_cuda: kernel launch')
    end subroutine launched

  end subroutine reorder_cuda

  module subroutine sum_yintox_cuda(self, u, u_y)
    implicit none

    class(cuda_backend_t) :: self
    class(field_t), intent(inout) :: u
    class(field_t), intent(in) :: u_y

    real(dp), device, pointer, contiguous, dimension(:, :, :) :: u_d, u_y_d
    integer, dimension(3) :: dims_padded

    call resolve_field_t(u_d, u)
    call resolve_field_t(u_y_d, u_y)

    dims_padded = self%allocator%get_padded_dims(DIR_C)

    call check_cuda(x3d2_cuda_sum_yintox(u_d, size(u_d, 2), u_y_d, &
                                         size(u_y_d, 2), dims_padded(1), &
                                         dims_padded(2), dims_padded(3)), &
                    'sum_yintox_cuda: kernel launch')

  end subroutine sum_yintox_cuda

  module subroutine sum_zintox_cuda(self, u, u_z)
    implicit none

    class(cuda_backend_t) :: self
    class(field_t), intent(inout) :: u
    class(field_t), intent(in) :: u_z

    real(dp), device, pointer, contiguous, dimension(:, :, :) :: u_d, u_z_d
    integer, dimension(3) :: dims_padded

    call resolve_field_t(u_d, u)
    call resolve_field_t(u_z_d, u_z)

    dims_padded = self%allocator%get_padded_dims(DIR_C)

    call check_cuda(x3d2_cuda_sum_zintox(u_d, size(u_d, 2), u_z_d, &
                                         size(u_z_d, 2), dims_padded(1), &
                                         dims_padded(2), dims_padded(3)), &
                    'sum_zintox_cuda: kernel launch')

  end subroutine sum_zintox_cuda

end submodule s_cuda_backend_reorder
