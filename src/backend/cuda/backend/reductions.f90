submodule(m_cuda_backend) s_cuda_backend_reductions
  !! Field reductions for the CUDA backend.
  implicit none

contains

  module real(dp) function scalar_product_cuda(self, x, y) result(s)
    !! [[m_base_backend(module):scalar_product_base(function)]]
    implicit none

    class(cuda_backend_t) :: self
    class(field_t), intent(in) :: x, y

    real(dp), device, pointer, dimension(:, :, :) :: x_d, y_d
    real(dp), device, allocatable :: sum_d
    integer :: dims(3), dims_padded(3), n, n_i, n_i_pad, n_j, ierr
    type(dim3) :: blocks, threads

    if ((x%data_loc == NULL_LOC) .or. (y%data_loc == NULL_LOC)) then
      call abort_run("You must set the data_loc before calling scalar product")
    end if
    if ((x%data_loc /= y%data_loc) .or. (x%dir /= y%dir)) then
      call abort_run("Called scalar product with incompatible fields")
    end if

    call resolve_field_t(x_d, x)
    call resolve_field_t(y_d, y)

    allocate (sum_d)
    sum_d = 0._dp

    dims = self%mesh%get_dims(x%data_loc)
    dims_padded = self%allocator%get_padded_dims(DIR_C)

    if (x%dir == DIR_X) then
      n = dims(1); n_j = dims(2); n_i = dims(3); n_i_pad = dims_padded(3)
    else if (x%dir == DIR_Y) then
      n = dims(2); n_j = dims(1); n_i = dims(3); n_i_pad = dims_padded(3)
    else if (x%dir == DIR_Z) then
      n = dims(3); n_j = dims(2); n_i = dims(1); n_i_pad = dims_padded(1)
    else
      call abort_run('scalar_product_cuda does not support DIR_C fields!')
    end if

    blocks = dim3(n_i, (n_j - 1)/SZ + 1, 1)
    threads = dim3(SZ, 1, 1)
    call scalar_product<<<blocks, threads>>>(sum_d, x_d, y_d, & !&
                                             n, n_i_pad, n_j)

    s = sum_d

    call MPI_Allreduce(MPI_IN_PLACE, s, 1, MPI_X3D2_DP, MPI_SUM, &
                       MPI_COMM_WORLD, ierr)

  end function scalar_product_cuda

  module real(dp) function vector_norm_squared_cuda(self, a, b, c) &
    result(norm_squared)
    !! Global sum of a**2 + b**2 + c**2, with one MPI reduction.
    implicit none

    class(cuda_backend_t) :: self
    class(field_t), intent(in) :: a, b, c

    real(dp), device, pointer, dimension(:, :, :) :: a_d, b_d, c_d
    real(dp), device, allocatable :: norm_squared_d
    real(dp) :: local_sum
    integer :: dims(3), dims_padded(3), ierr
    type(dim3) :: blocks, threads

    if (a%data_loc == NULL_LOC .or. b%data_loc == NULL_LOC .or. &
        c%data_loc == NULL_LOC) then
      call abort_run('You must set data_loc before computing a vector norm.')
    end if
    if (a%data_loc /= b%data_loc .or. a%data_loc /= c%data_loc) then
      call abort_run('Vector-norm fields must use the same data location.')
    end if
    if (a%dir /= DIR_X .or. b%dir /= DIR_X .or. c%dir /= DIR_X) then
      call abort_run('Vector-norm fields must use DIR_X layout.')
    end if

    call resolve_field_t(a_d, a)
    call resolve_field_t(b_d, b)
    call resolve_field_t(c_d, c)

    allocate (norm_squared_d)
    norm_squared_d = 0._dp
    dims = self%mesh%get_dims(a%data_loc)
    dims_padded = self%allocator%get_padded_dims(DIR_C)

    blocks = dim3(dims(3), (dims(2) - 1)/SZ + 1, 1)
    threads = dim3(SZ, 1, 1)
    call vector_norm_squared<<<blocks, threads>>>( & !&
      norm_squared_d, a_d, b_d, c_d, dims(1), dims_padded(3), dims(2))

    local_sum = norm_squared_d
    call MPI_Allreduce(local_sum, norm_squared, 1, MPI_X3D2_DP, MPI_SUM, &
                       MPI_COMM_WORLD, ierr)

  end function vector_norm_squared_cuda

  module subroutine field_max_mean_cuda( &
    self, max_val, mean_val, f, enforced_data_loc)
    !! [[m_base_backend(module):field_max_mean_base(subroutine)]]
    implicit none

    class(cuda_backend_t) :: self
    real(dp), intent(out) :: max_val, mean_val
    class(field_t), intent(in) :: f
    integer, optional, intent(in) :: enforced_data_loc

    real(dp), device, pointer, dimension(:, :, :) :: f_d
    real(dp), device, allocatable :: max_d, sum_d
    integer :: data_loc, dims(3), dims_padded(3), n, n_i, n_i_pad, n_j, ierr
    type(dim3) :: blocks, threads

    if (f%data_loc == NULL_LOC .and. (.not. present(enforced_data_loc))) then
      call abort_run('The input field to cuda::field_max_mean does not have a &
                     &valid f%data_loc. You may enforce a data_loc of your &
                     &choice as last argument to carry on at your own risk!')
    end if

    if (present(enforced_data_loc)) then
      data_loc = enforced_data_loc
    else
      data_loc = f%data_loc
    end if

    dims = self%mesh%get_dims(data_loc)
    dims_padded = self%allocator%get_padded_dims(DIR_C)

    call resolve_field_t(f_d, f)

    allocate (max_d, sum_d)
    max_d = 0._dp; sum_d = 0._dp

    if (f%dir == DIR_X) then
      n = dims(1); n_j = dims(2); n_i = dims(3); n_i_pad = dims_padded(3)
    else if (f%dir == DIR_Y) then
      n = dims(2); n_j = dims(1); n_i = dims(3); n_i_pad = dims_padded(3)
    else if (f%dir == DIR_Z) then
      n = dims(3); n_j = dims(2); n_i = dims(1); n_i_pad = dims_padded(1)
    else
      call abort_run('field_max_mean does not support DIR_C fields!')
    end if

    blocks = dim3(n_i, (n_j - 1)/SZ + 1, 1)
    threads = dim3(SZ, 1, 1)
    call field_max_sum<<<blocks, threads>>>(max_d, sum_d, f_d, & !&
                                            n, n_i_pad, n_j)

    ! rank-local values, copy them first from device to host
    max_val = max_d
    mean_val = sum_d
    mean_val = mean_val/product(self%mesh%get_global_dims(data_loc))

    ! make sure all ranks have final values
    call MPI_Allreduce(MPI_IN_PLACE, max_val, 1, MPI_X3D2_DP, &
                       MPI_MAX, MPI_COMM_WORLD, ierr)
    call MPI_Allreduce(MPI_IN_PLACE, mean_val, 1, MPI_X3D2_DP, &
                       MPI_SUM, MPI_COMM_WORLD, ierr)

  end subroutine field_max_mean_cuda

  module subroutine slice_max_sum_cuda(self, max_val, sum_val, f, i_slice, &
                                       enforced_data_loc)
    !! [[m_base_backend(module):slice_max_sum_base(subroutine)]]
    implicit none
    class(cuda_backend_t) :: self
    real(dp), intent(out) :: max_val, sum_val
    class(field_t), intent(in) :: f
    integer, intent(in) :: i_slice
    integer, optional, intent(in) :: enforced_data_loc

    real(dp), device, pointer, dimension(:, :, :) :: f_d
    real(dp), device, allocatable :: max_d, sum_d
    integer :: data_loc, dims(3), dims_padded(3), n, n_i, n_i_pad, n_j
    type(dim3) :: blocks, threads

    if (f%data_loc == NULL_LOC .and. (.not. present(enforced_data_loc))) then
      call abort_run('The input field to cuda::slice_max_sum does not have a &
                     &valid f%data_loc. You may enforce a data_loc of your &
                     &choice as last argument to carry on at your own risk!')
    end if

    if (present(enforced_data_loc)) then
      data_loc = enforced_data_loc
    else
      data_loc = f%data_loc
    end if

    dims = self%mesh%get_dims(data_loc)
    dims_padded = self%allocator%get_padded_dims(DIR_C)

    if (f%dir == DIR_X) then
      n = dims(1); n_j = dims(2); n_i = dims(3); n_i_pad = dims_padded(3)
    else if (f%dir == DIR_Y) then
      n = dims(2); n_j = dims(1); n_i = dims(3); n_i_pad = dims_padded(3)
    else if (f%dir == DIR_Z) then
      n = dims(3); n_j = dims(2); n_i = dims(1); n_i_pad = dims_padded(1)
    else
      call abort_run('slice_max_sum does not support DIR_C fields!')
    end if

    if (i_slice < 1 .or. i_slice > n) then
      call abort_run('slice_max_sum: i_slice out of range')
    end if

    call resolve_field_t(f_d, f)
    allocate (max_d, sum_d)
    max_d = -huge(1._dp); sum_d = 0._dp

    blocks = dim3(n_i, (n_j - 1)/SZ + 1, 1)
    threads = dim3(SZ, 1, 1)
    call slice_max_sum_kernel<<<blocks, threads>>>(max_d, sum_d, f_d, & !&
                                                   i_slice, n_i_pad, n_j)

    ! Rank-local values; caller is responsible for MPI_Allreduce.
    max_val = max_d
    sum_val = sum_d

  end subroutine slice_max_sum_cuda

  module subroutine x_slice_weighted_sum_cuda( &
    self, sum_val, f, i_slice, y_weights, z_weights)
    !! [[m_base_backend(module):x_slice_weighted_sum_base(subroutine)]]
    implicit none
    class(cuda_backend_t) :: self
    real(dp), intent(out) :: sum_val
    class(field_t), intent(in) :: f
    integer, intent(in) :: i_slice
    real(dp), intent(in) :: y_weights(:)
    real(dp), optional, intent(in) :: z_weights(:)

    real(dp), device, pointer, dimension(:, :, :) :: f_d
    real(dp), device, allocatable :: sum_d, w_d(:), wz_d(:)
    integer :: dims(3), dims_padded(3)
    type(dim3) :: blocks, threads

    if (f%dir /= DIR_X) &
      call abort_run('x_slice_weighted_sum: only supported for DIR_X fields.')
    if (f%data_loc == NULL_LOC) &
      call abort_run('x_slice_weighted_sum: requires a valid data_loc.')

    dims = self%mesh%get_dims(f%data_loc)
    dims_padded = self%allocator%get_padded_dims(DIR_C)

    if (i_slice < 1 .or. i_slice > dims(1)) &
      call abort_run('x_slice_weighted_sum: i_slice out of range')
    if (size(y_weights) /= dims(2)) &
      call abort_run('x_slice_weighted_sum: one weight per y point needed')

    call resolve_field_t(f_d, f)
    allocate (sum_d, w_d(dims(2)), wz_d(dims(3)))
    sum_d = 0._dp
    w_d = y_weights
    wz_d = z_weight_line(z_weights, dims(3))

    blocks = dim3(dims(3), (dims(2) - 1)/SZ + 1, 1)
    threads = dim3(SZ, 1, 1)
    call x_slice_weighted_sum_kernel<<<blocks, threads>>>( & !&
      sum_d, f_d, w_d, wz_d, i_slice, dims_padded(3), dims(2))

    ! Rank-local value; caller is responsible for MPI_Allreduce.
    sum_val = sum_d

  end subroutine x_slice_weighted_sum_cuda

  module real(dp) function field_volume_integral_cuda(self, f) result(s)
    !! volume integral of a field
    implicit none

    class(cuda_backend_t) :: self
    class(field_t), intent(in) :: f

    real(dp), device, pointer, dimension(:, :, :) :: f_d
    real(dp), device, allocatable :: integral_d
    integer :: dims(3), dims_padded(3), ierr
    type(dim3) :: blocks, threads

    if (f%data_loc == NULL_LOC) then
      call abort_run('You must set the data_loc before calling volume &
                     &integral.')
    end if
    if (f%dir /= DIR_X) then
      call abort_run('Volume integral can only be called on DIR_X fields.')
    end if

    call resolve_field_t(f_d, f)

    allocate (integral_d)
    integral_d = 0._dp

    dims = self%mesh%get_dims(f%data_loc)
    dims_padded = self%allocator%get_padded_dims(DIR_C)

    blocks = dim3(dims(3), (dims(2) - 1)/SZ + 1, 1)
    threads = dim3(SZ, 1, 1)
    call volume_integral<<<blocks, threads>>>(integral_d, f_d, & !&
                                              dims(1), dims_padded(3), dims(2))

    s = integral_d

    call MPI_Allreduce(MPI_IN_PLACE, s, 1, MPI_X3D2_DP, MPI_SUM, &
                       MPI_COMM_WORLD, ierr)

  end function field_volume_integral_cuda

  module subroutine field_plane_sums_cuda(self, sums, f)
    !! [[m_base_backend(module):field_plane_sums(subroutine)]]
    implicit none

    class(cuda_backend_t) :: self
    real(dp), intent(out) :: sums(:)
    class(field_t), intent(in) :: f

    real(dp), device, pointer, dimension(:, :, :) :: f_d
    real(dp), device, allocatable :: partial_d(:, :), sums_d(:)
    type(dim3) :: blocks, threads
    integer :: dims(3)

    if (f%dir /= DIR_X) &
      call abort_run('field_plane_sums is only supported for DIR_X fields.')
    if (f%data_loc == NULL_LOC) &
      call abort_run('field_plane_sums requires a valid data_loc.')

    dims = self%mesh%get_dims(f%data_loc)
    if (size(sums) < dims(2)) &
      call abort_run('field_plane_sums: sums is smaller than the y extent.')

    call resolve_field_t(f_d, f)
    allocate (partial_d(dims(2), dims(3)), sums_d(dims(2)))

    ! Sum along x for every (y, z) line, then over z for every y, each in a
    ! fixed order so the result is reproducible.
    blocks = dim3((dims(2) - 1)/SZ + 1, dims(3), 1)
    threads = dim3(SZ, 1, 1)
    call field_plane_partial_sums<<<blocks, threads>>>( &          !&
      partial_d, f_d, dims(1), dims(2), dims(3))
    blocks = dim3((dims(2) - 1)/64 + 1, 1, 1)
    threads = dim3(64, 1, 1)
    call field_plane_sums_reduce<<<blocks, threads>>>( &           !&
      sums_d, partial_d, dims(2), dims(3))

    sums(1:dims(2)) = sums_d
    deallocate (partial_d, sums_d)

  end subroutine field_plane_sums_cuda

end submodule s_cuda_backend_reductions
