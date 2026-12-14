submodule(m_cuda_backend) s_cuda_backend_boundary
  !! Boundary faces, planes and bands for the CUDA backend.
  implicit none

contains

  module subroutine field_set_face_cuda(self, f, c_start, c_end, face, &
                                        bc_start, bc_end, flow_rate_diff)
    implicit none

    class(cuda_backend_t) :: self
    class(field_t), intent(inout) :: f
    real(dp), intent(in) :: c_start, c_end
    integer, intent(in) :: face
    integer, optional, intent(in) :: bc_start, bc_end
    real(dp), optional, intent(in) :: flow_rate_diff

    real(dp), device, pointer, contiguous, dimension(:, :, :) :: f_d
    integer :: dims(3), dims_padded(3)
    integer :: bc_s, bc_e
    real(dp) :: flow_rate_diff_val
    logical :: set_start, set_end

    if (f%dir /= DIR_X) then
      call abort_run('Setting a field face is only supported for DIR_X &
                     &fields.')
    end if
    if (f%data_loc == NULL_LOC) then
      call abort_run('field_set_face requires a valid data_loc.')
    end if

    ! --- Resolve optional arguments with safe defaults ---
    bc_s = BC_DIRICHLET
    bc_e = BC_DIRICHLET
    flow_rate_diff_val = 0._dp

    if (present(bc_start)) bc_s = bc_start
    if (present(bc_end)) bc_e = bc_end
    if (present(flow_rate_diff)) flow_rate_diff_val = flow_rate_diff

    call resolve_field_t(f_d, f)
    dims = self%mesh%get_dims(f%data_loc)

    select case (face)
    case (X_FACE)
      call check_cuda(x3d2_cuda_field_set_x_face( &
                      f_d, size(f_d, 2), c_start, c_end, &
                      flag(bc_s == BC_DIRICHLET), flag(bc_e == BC_DIRICHLET), &
                      flow_rate_diff_val, dims(1), dims(2), dims(3)), &
                      'field_set_face_cuda: X_FACE launch')

    case (Y_FACE)
      ! Only Dirichlet faces carry a prescribed value; a non-Dirichlet face
      ! is left untouched so the two y-faces can differ (ABL: no-slip floor,
      ! free-slip lid). Both default to Dirichlet, preserving the historical
      ! behaviour of writing both faces.
      dims_padded = self%allocator%get_padded_dims(DIR_C)
      call check_cuda(x3d2_cuda_field_set_y_face( &
                      f_d, size(f_d, 2), c_start, c_end, &
                      flag(bc_s == BC_DIRICHLET), flag(bc_e == BC_DIRICHLET), &
                      dims(1), dims(2), dims(3), dims_padded(3)), &
                      'field_set_face_cuda: Y_FACE launch')

    case (Z_FACE)
      ! z is decomposed: only the ranks holding a global z face set it
      call self%z_face_owned(bc_start, bc_end, set_start, set_end)
      dims_padded = self%allocator%get_padded_dims(DIR_C)
      call check_cuda(x3d2_cuda_field_set_z_face( &
                      f_d, size(f_d, 2), c_start, c_end, flag(set_start), &
                      flag(set_end), dims(1), dims(2), dims(3), &
                      dims_padded(3)), 'field_set_face_cuda: Z_FACE launch')

    case default
      call abort_run('face is undefined.')
    end select

  end subroutine field_set_face_cuda

  module subroutine field_set_y_plane_cuda(self, f, c, plane)
    !! [[m_base_backend(module):field_set_y_plane(subroutine)]]
    implicit none

    class(cuda_backend_t) :: self
    class(field_t), intent(inout) :: f
    real(dp), intent(in) :: c
    integer, intent(in) :: plane

    real(dp), device, pointer, contiguous, dimension(:, :, :) :: f_d
    integer :: dims(3)

    if (f%dir /= DIR_X) &
      call abort_run('field_set_y_plane is only supported for DIR_X fields.')
    if (f%data_loc == NULL_LOC) &
      call abort_run('field_set_y_plane requires a valid data_loc.')

    call resolve_field_t(f_d, f)
    dims = self%mesh%get_dims(f%data_loc)
    if (plane < 1 .or. plane > dims(2)) &
      call abort_run('field_set_y_plane: plane outside the domain.')

    call check_cuda(x3d2_cuda_field_set_y_plane(f_d, size(f_d, 2), c, plane, &
                                                dims(1), dims(3)), &
                    'field_set_y_plane_cuda: kernel launch')

  end subroutine field_set_y_plane_cuda

  module subroutine field_set_abl_wall_stress_cuda( &
    self, stress, u, w, sample_plane, sample_weight, stress_plane, &
    drag_coeff, component)
    !! [[m_base_backend(module):field_set_abl_wall_stress(subroutine)]]
    implicit none
    class(cuda_backend_t) :: self
    class(field_t), intent(inout) :: stress
    class(field_t), intent(in) :: u, w
    integer, intent(in) :: sample_plane, stress_plane, component
    real(dp), intent(in) :: sample_weight, drag_coeff
    real(dp), device, pointer, contiguous, dimension(:, :, :) :: stress_d, &
                                                                 u_d, w_d
    integer :: dims(3), upper_plane

    if (stress%dir /= DIR_X .or. u%dir /= DIR_X .or. w%dir /= DIR_X) &
      call abort_run('ABL wall stress requires DIR_X fields.')
    if (stress%data_loc /= VERT .or. u%data_loc /= VERT .or. &
        w%data_loc /= VERT) &
      call abort_run('ABL wall stress requires vertex fields.')
    dims = self%mesh%get_dims(VERT)
    if (min(sample_plane, stress_plane) < 1 .or. &
        max(sample_plane, stress_plane) > dims(2)) &
      call abort_run('ABL wall stress plane is outside the domain.')
    if (component /= 1 .and. component /= 3) &
      call abort_run('Invalid ABL wall stress component.')
    upper_plane = abl_wall_upper_plane(sample_plane, sample_weight, dims(2))

    call resolve_field_t(stress_d, stress)
    call resolve_field_t(u_d, u)
    call resolve_field_t(w_d, w)
    call check_cuda(x3d2_cuda_field_set_abl_wall_stress( &
                    stress_d, size(stress_d, 2), u_d, size(u_d, 2), w_d, &
                    size(w_d, 2), drag_coeff, sample_weight, sample_plane, &
                    upper_plane, stress_plane, dims(1), dims(3), component), &
                    'field_set_abl_wall_stress_cuda: kernel launch')
  end subroutine field_set_abl_wall_stress_cuda

  module subroutine field_shift_blend_x_band_cuda( &
    self, f, lambda, i_start, i_offset, nshift, z_plane_rank)
    !! [[m_base_backend(module):field_shift_blend_x_band(subroutine)]]
    !!
    !! The band stays on the device: it is gathered into a buffer, shifted
    !! in z with device-to-device copies and GPU-aware MPI for the planes
    !! held by other ranks, and blended back.
    implicit none
    class(cuda_backend_t) :: self
    class(field_t), intent(inout) :: f
    real(dp), intent(in) :: lambda(:)
    integer, intent(in) :: i_start, i_offset, nshift
    integer, intent(in) :: z_plane_rank(:)
    real(dp), device, pointer, contiguous, dimension(:, :, :) :: f_d
    real(dp), device, allocatable :: band_d(:, :, :), shifted_d(:, :, :)
    real(dp), device, allocatable :: lambda_d(:)
    integer, allocatable :: requests(:)
    integer :: dims(3), nband, nz, z_offset, rank, k, kg, k_src, k_dst
    integer :: n_plane, n_req, ierr

    if (f%dir /= DIR_X .or. f%data_loc /= VERT) &
      call abort_run('Shifted x band blend requires a DIR_X vertex field.')
    dims = self%mesh%get_dims(VERT)
    nband = size(lambda)
    nz = size(z_plane_rank)
    z_offset = self%mesh%par%n_offset(3)
    rank = self%mesh%par%nrank
    n_plane = nband*dims(2)

    call resolve_field_t(f_d, f)
    allocate (band_d(nband, dims(2), dims(3)))
    allocate (shifted_d(nband, dims(2), dims(3)))
    allocate (lambda_d(nband))
    lambda_d = lambda

    call check_cuda(x3d2_cuda_field_get_x_band(band_d, f_d, size(f_d, 2), &
                                               i_start, nband, dims(2), &
                                               dims(3)), &
                    'field_shift_blend_x_band_cuda: band gather')

    do k = 1, dims(3)
      k_src = shifted_z_source(z_offset + k, nshift, nz)
      if (z_plane_rank(k_src) == rank) &
        shifted_d(:, :, k) = band_d(:, :, k_src - z_offset)
    end do

    allocate (requests(2*dims(3)))
    n_req = 0
#ifdef MPI
    ! The band must be complete before MPI reads device memory
    call check_cuda(x3d2_gpu_device_sync(), &
                    'cudaDeviceSynchronize in field_shift_blend_x_band')
    do k = 1, dims(3)
      kg = z_offset + k
      k_src = shifted_z_source(kg, nshift, nz)
      if (z_plane_rank(k_src) /= rank) then
        n_req = n_req + 1
        call MPI_Irecv(shifted_d(:, :, k), n_plane, MPI_X3D2_DP, &
                       z_plane_rank(k_src), kg, MPI_COMM_WORLD, &
                       requests(n_req), ierr)
      end if
      k_dst = shifted_z_source(kg, -nshift, nz)
      if (z_plane_rank(k_dst) /= rank) then
        n_req = n_req + 1
        call MPI_Isend(band_d(:, :, k), n_plane, MPI_X3D2_DP, &
                       z_plane_rank(k_dst), k_dst, MPI_COMM_WORLD, &
                       requests(n_req), ierr)
      end if
    end do
    if (n_req > 0) &
      call MPI_Waitall(n_req, requests, MPI_STATUSES_IGNORE, ierr)
#else
    if (any(z_plane_rank /= rank)) &
      call abort_run('Shifted x band blend needs MPI for a decomposed z.')
#endif

    call check_cuda(x3d2_cuda_field_blend_x_band(f_d, size(f_d, 2), &
                                                 shifted_d, lambda_d, &
                                                 i_start + i_offset, nband, &
                                                 dims(2), dims(3)), &
                    'field_shift_blend_x_band_cuda: blend')

    ! Keep the buffers alive until the blend has read them
    call check_cuda(x3d2_gpu_device_sync(), &
                    'cudaDeviceSynchronize in field_shift_blend_x_band')
    deallocate (band_d, shifted_d, lambda_d)
  end subroutine field_shift_blend_x_band_cuda

  module subroutine field_set_face_from_field_cuda( &
    self, f, f_start, c_end, face, bc_start, bc_end, flow_rate_diff)
    !! Set a face of `f` using values supplied by another field `f_start`.
    !! Both fields must be DIR_X VERT pencil-layout. X_FACE uses the inlet
    !! plane (pencil index 1) of f_start plus a convective outflow update
    !! at the right face. Y_FACE copies the bottom and top y-pencil planes
    !! of f_start onto the corresponding planes of f (Dirichlet only).
    implicit none
    class(cuda_backend_t) :: self
    class(field_t), intent(inout) :: f
    class(field_t), intent(in) :: f_start
    real(dp), intent(in) :: c_end
    integer, intent(in) :: face
    integer, optional, intent(in) :: bc_start, bc_end
    real(dp), optional, intent(in) :: flow_rate_diff

    real(dp), device, pointer, contiguous, dimension(:, :, :) :: f_d, f_start_d
    integer :: dims(3)
    integer :: bc_s, bc_e
    real(dp) :: flow_rate_diff_val

    if (f%dir /= DIR_X) &
      call abort_run('field_set_face_from_field: only supported for DIR_X &
                     &fields.')
    if (f_start%dir /= DIR_X) &
      call abort_run('field_set_face_from_field: f_start must be DIR_X.')

    ! Defaults - same convention as field_set_face_cuda
    bc_s = BC_DIRICHLET
    bc_e = BC_DIRICHLET
    flow_rate_diff_val = 0._dp
    if (present(bc_start)) bc_s = bc_start
    if (present(bc_end)) bc_e = bc_end
    if (present(flow_rate_diff)) flow_rate_diff_val = flow_rate_diff

    call resolve_field_t(f_d, f)
    call resolve_field_t(f_start_d, f_start)

    ! The BC fields are always built as VERT in the case setup, so we
    ! query the dims with VERT unconditionally here (in common.f90
    ! NULL_LOC = -1 and VERT = 0, so the two are distinct).
    dims = self%mesh%get_dims(VERT)

    select case (face)
    case (X_FACE)
      call check_cuda(x3d2_cuda_field_set_x_face_from_field( &
                      f_d, size(f_d, 2), f_start_d, size(f_start_d, 2), &
                      c_end, flag(bc_s == BC_DIRICHLET), &
                      flag(bc_e == BC_DIRICHLET), flow_rate_diff_val, &
                      dims(1), dims(2), dims(3)), &
                      'field_set_face_from_field_cuda: X_FACE launch')

    case (Y_FACE)
      if (bc_s /= BC_DIRICHLET .or. bc_e /= BC_DIRICHLET) then
        call abort_run( &
          'field_set_face_from_field: Y_FACE only supports BC_DIRICHLET.')
      end if
      call check_cuda(x3d2_cuda_field_set_y_face_from_field( &
                      f_d, size(f_d, 2), f_start_d, size(f_start_d, 2), &
                      dims(1), dims(2), dims(3)), &
                      'field_set_face_from_field_cuda: Y_FACE launch')

    case (Z_FACE)
      call abort_run('field_set_face_from_field: Z_FACE is not yet supported.')

    case default
      call abort_run('field_set_face_from_field: face is undefined.')
    end select

  end subroutine field_set_face_from_field_cuda

  module subroutine set_field_face_data_cuda( &
    self, f, data_start, data_end, face)
    !! [[m_base_backend(module):set_field_face_data(subroutine)]]
    !! The host planes are copied to small device arrays and one kernel
    !! scatters them into the face planes of the DIR_X field.
    implicit none
    class(cuda_backend_t) :: self
    class(field_t), intent(inout) :: f
    real(dp), dimension(:, :), intent(in) :: data_start
    real(dp), dimension(:, :), optional, intent(in) :: data_end
    integer, intent(in) :: face

    real(dp), device, pointer, contiguous, dimension(:, :, :) :: f_d
    real(dp), device, allocatable, dimension(:, :) :: p_start_d, p_end_d
    integer :: dims(3), apply_end

    if (f%dir /= DIR_X) &
      call abort_run('set_field_face_data: only supported for DIR_X fields.')
    if (f%data_loc == NULL_LOC) &
      call abort_run('set_field_face_data: requires a valid data_loc.')

    call resolve_field_t(f_d, f)
    dims = self%mesh%get_dims(f%data_loc)

    apply_end = 0
    if (present(data_end)) apply_end = 1

    allocate (p_start_d(size(data_start, 1), size(data_start, 2)))
    p_start_d = data_start
    ! When data_end is absent the kernel never reads its end plane argument,
    ! so p_end_d is a 1x1 placeholder instead of a full plane.
    if (present(data_end)) then
      allocate (p_end_d(size(data_end, 1), size(data_end, 2)))
      p_end_d = data_end
    else
      allocate (p_end_d(1, 1))
    end if

    select case (face)
    case (X_FACE)
      if (size(data_start, 1) /= dims(2) .or. size(data_start, 2) /= dims(3)) &
        call abort_run('set_field_face_data: X_FACE planes must be (ny, nz).')
      if (present(data_end)) then
        if (size(data_end, 1) /= dims(2) .or. size(data_end, 2) /= dims(3)) &
          call abort_run('set_field_face_data: X_FACE planes must be &
                         &(ny, nz).')
      end if
      call check_cuda(x3d2_cuda_field_set_x_face_from_plane( &
                      f_d, size(f_d, 2), p_start_d, p_end_d, apply_end, &
                      dims(1), dims(2), dims(3)), &
                      'set_field_face_data_cuda: X_FACE launch')

    case (Y_FACE)
      if (size(data_start, 1) /= dims(1) .or. size(data_start, 2) /= dims(3)) &
        call abort_run('set_field_face_data: Y_FACE planes must be (nx, nz).')
      if (present(data_end)) then
        if (size(data_end, 1) /= dims(1) .or. size(data_end, 2) /= dims(3)) &
          call abort_run('set_field_face_data: Y_FACE planes must be &
                         &(nx, nz).')
      end if
      call check_cuda(x3d2_cuda_field_set_y_face_from_plane( &
                      f_d, size(f_d, 2), p_start_d, p_end_d, apply_end, &
                      dims(1), dims(2), dims(3)), &
                      'set_field_face_data_cuda: Y_FACE launch')

    case default
      call abort_run('set_field_face_data: only X_FACE and Y_FACE supported.')
    end select

    ! Deallocation of the plane arrays synchronises with the kernel.
    deallocate (p_start_d, p_end_d)

  end subroutine set_field_face_data_cuda

  module subroutine field_add_const_x_face_cuda(self, f, c, at_end)
    !! [[m_base_backend(module):field_add_const_x_face_base(subroutine)]]
    implicit none
    class(cuda_backend_t) :: self
    class(field_t), intent(inout) :: f
    real(dp), intent(in) :: c
    logical, intent(in) :: at_end

    real(dp), device, pointer, contiguous, dimension(:, :, :) :: f_d
    integer :: dims(3), i_plane

    if (f%dir /= DIR_X) &
      call abort_run('field_add_const_x_face: only supported for DIR_X &
                     &fields.')
    if (f%data_loc == NULL_LOC) &
      call abort_run('field_add_const_x_face: requires a valid data_loc.')

    call resolve_field_t(f_d, f)
    dims = self%mesh%get_dims(f%data_loc)

    if (at_end) then
      i_plane = dims(1)   ! global x = nx (outlet)
    else
      i_plane = 1         ! global x = 1  (inlet)
    end if

    call check_cuda(x3d2_cuda_add_scalar_x_face(f_d, size(f_d, 2), c, &
                                                i_plane, dims(2), dims(3)), &
                    'field_add_const_x_face_cuda: kernel launch')

  end subroutine field_add_const_x_face_cuda

  module subroutine field_add_face_from_field_cuda( &
    self, f, g, face, bc_start, bc_end)
    !! [[m_base_backend(module):field_add_face_from_field(subroutine)]]
    implicit none
    class(cuda_backend_t) :: self
    class(field_t), intent(inout) :: f
    class(field_t), intent(in) :: g
    integer, intent(in) :: face, bc_start, bc_end

    real(dp), device, pointer, contiguous, dimension(:, :, :) :: f_d, g_d
    integer :: dims(3)
    logical :: set_start, set_end

    if (f%dir /= DIR_X .or. g%dir /= DIR_X) &
      call abort_run('field_add_face_from_field: only supported for DIR_X &
                     &fields.')
    if (f%data_loc == NULL_LOC) &
      call abort_run('field_add_face_from_field: requires a valid data_loc.')

    set_start = (bc_start == BC_DIRICHLET)
    set_end = (bc_end == BC_DIRICHLET)

    call resolve_field_t(f_d, f)
    call resolve_field_t(g_d, g)

    dims = self%mesh%get_dims(f%data_loc)

    select case (face)
    case (X_FACE)
      call check_cuda(x3d2_cuda_field_add_x_face_from_field( &
                      f_d, size(f_d, 2), g_d, size(g_d, 2), flag(set_start), &
                      flag(set_end), dims(1), dims(2), dims(3)), &
                      'field_add_face_from_field_cuda: X_FACE launch')
    case (Y_FACE)
      call check_cuda(x3d2_cuda_field_add_y_face_from_field( &
                      f_d, size(f_d, 2), g_d, size(g_d, 2), flag(set_start), &
                      flag(set_end), dims(1), dims(2), dims(3)), &
                      'field_add_face_from_field_cuda: Y_FACE launch')
    case default
      call abort_run('field_add_face_from_field: only X_FACE and Y_FACE &
                     &supported.')
    end select

  end subroutine field_add_face_from_field_cuda

  pure integer function flag(set)
    !! A logical as the 0 or 1 the C++ launchers take
    logical, intent(in) :: set

    flag = merge(1, 0, set)
  end function flag

end submodule s_cuda_backend_boundary
