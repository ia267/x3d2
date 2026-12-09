submodule(m_cuda_backend) s_cuda_backend_sources
  !! Labelled-region and point-source operations for the CUDA backend.
  implicit none

contains

  module subroutine field_labelled_sums_cuda(self, sums, g, label, a, b, c)
    !! [[m_base_backend(module):field_labelled_sums_base(subroutine)]]
    implicit none

    class(cuda_backend_t) :: self
    real(dp), intent(out) :: sums(:, :)
    class(field_t), intent(in) :: g, label, a, b, c

    real(dp), device, pointer, dimension(:, :, :) :: g_d, label_d, a_d, &
                                                     b_d, c_d
    real(dp), device, allocatable :: sums_d(:, :)
    integer :: dims(3), dims_padded(3)
    type(dim3) :: blocks, threads

    call check_labelled_fields(g, label, a, b, c)

    call resolve_field_t(g_d, g)
    call resolve_field_t(label_d, label)
    call resolve_field_t(a_d, a)
    call resolve_field_t(b_d, b)
    call resolve_field_t(c_d, c)

    allocate (sums_d(3, size(sums, 2)))
    sums_d = 0._dp
    dims = self%mesh%get_dims(g%data_loc)
    dims_padded = self%allocator%get_padded_dims(DIR_C)

    blocks = dim3(dims(3), (dims(2) - 1)/SZ + 1, 1)
    threads = dim3(SZ, 1, 1)
    call labelled_sums<<<blocks, threads>>>( & !&
      sums_d, g_d, label_d, a_d, b_d, c_d, size(sums, 2), &
      dims(1), dims_padded(3), dims(2))

    sums = sums_d

  end subroutine field_labelled_sums_cuda

  module subroutine field_labelled_axpy_cuda(self, coeffs, g, label, a, b, c)
    !! [[m_base_backend(module):field_labelled_axpy_base(subroutine)]]
    implicit none

    class(cuda_backend_t) :: self
    real(dp), intent(in) :: coeffs(:, :)
    class(field_t), intent(in) :: g, label
    class(field_t), intent(inout) :: a, b, c

    real(dp), device, pointer, dimension(:, :, :) :: g_d, label_d, a_d, &
                                                     b_d, c_d
    real(dp), device, allocatable :: coeffs_d(:, :)
    integer :: dims(3), dims_padded(3)
    type(dim3) :: blocks, threads

    call check_labelled_fields(g, label, a, b, c)

    call resolve_field_t(g_d, g)
    call resolve_field_t(label_d, label)
    call resolve_field_t(a_d, a)
    call resolve_field_t(b_d, b)
    call resolve_field_t(c_d, c)

    coeffs_d = coeffs
    dims = self%mesh%get_dims(g%data_loc)
    dims_padded = self%allocator%get_padded_dims(DIR_C)

    blocks = dim3(dims(3), (dims(2) - 1)/SZ + 1, 1)
    threads = dim3(SZ, 1, 1)
    call labelled_axpy<<<blocks, threads>>>( & !&
      coeffs_d, g_d, label_d, a_d, b_d, c_d, size(coeffs, 2), &
      dims(1), dims_padded(3), dims(2))

  end subroutine field_labelled_axpy_cuda

  module subroutine field_sample_points_cuda(self, vals, points, a, b, c)
    !! [[m_base_backend(module):field_sample_points_base(subroutine)]]
    implicit none

    class(cuda_backend_t) :: self
    real(dp), intent(out) :: vals(:, :)
    real(dp), intent(in) :: points(:, :)
    class(field_t), intent(in) :: a, b, c

    real(dp), device, pointer, dimension(:, :, :) :: a_d, b_d, c_d
    real(dp), device, allocatable :: vals_d(:, :), points_d(:, :)
    integer :: dims(3), gdims(3), offset(3), dims_padded(3), n
    real(dp) :: d(3)
    type(dim3) :: blocks, threads

    call check_point_fields(a, b, c)

    n = size(points, 2)
    vals = 0._dp
    if (n == 0) return

    call resolve_field_t(a_d, a)
    call resolve_field_t(b_d, b)
    call resolve_field_t(c_d, c)

    allocate (vals_d(3, n))
    points_d = points
    d = self%mesh%geo%d
    dims = self%mesh%get_dims(VERT)
    gdims = self%mesh%get_global_dims(VERT)
    offset = self%mesh%par%n_offset
    dims_padded = self%allocator%get_padded_dims(DIR_C)

    threads = dim3(64, 1, 1)
    blocks = dim3((n - 1)/64 + 1, 1, 1)
    call sample_points<<<blocks, threads>>>( & !&
      vals_d, points_d, a_d, b_d, c_d, n, d(1), d(2), d(3), &
      dims(1), dims(2), dims(3), gdims(1), gdims(2), gdims(3), &
      offset(1), offset(2), offset(3), self%mesh%grid%periodic_BC(1), &
      self%mesh%grid%periodic_BC(2), self%mesh%grid%periodic_BC(3), &
      dims_padded(3))

    vals = vals_d

  end subroutine field_sample_points_cuda

  module subroutine field_add_gaussian_sources_cuda( &
    self, a, b, c, points, coeffs, eps, r_cut)
    !! [[m_base_backend(module):field_add_gaussian_sources_base(subroutine)]]
    implicit none

    class(cuda_backend_t) :: self
    class(field_t), intent(inout) :: a, b, c
    real(dp), intent(in) :: points(:, :), coeffs(:, :)
    real(dp), intent(in) :: eps, r_cut

    real(dp), device, pointer, dimension(:, :, :) :: a_d, b_d, c_d
    real(dp), device, allocatable :: src_d(:, :)
    integer, device, allocatable :: box_d(:, :)
    integer :: box(6, size(points, 2)), offset(3), dims_padded(3), n, nz_box
    integer :: dims(3), gdims(3)
    real(dp) :: src(6, size(points, 2)), d(3)
    logical :: periodic(3)
    type(dim3) :: blocks, threads

    call check_point_fields(a, b, c)

    n = size(points, 2)
    if (n == 0) return
    call source_index_boxes(self%mesh, points, r_cut, box(1:3, :), &
                            box(4:6, :))
    nz_box = maxval(box(6, :) - box(3, :) + 1)
    if (nz_box < 1) return

    call resolve_field_t(a_d, a)
    call resolve_field_t(b_d, b)
    call resolve_field_t(c_d, c)

    ! One copy each for the sources and their boxes
    allocate (src_d(6, n), box_d(6, n))
    src(1:3, :) = points
    src(4:6, :) = coeffs
    src_d = src
    box_d = box
    d = self%mesh%geo%d
    dims = self%mesh%get_dims(VERT)
    gdims = self%mesh%get_global_dims(VERT)
    offset = self%mesh%par%n_offset
    periodic = self%mesh%grid%periodic_BC
    dims_padded = self%allocator%get_padded_dims(DIR_C)

    threads = dim3(64, 1, 1)
    blocks = dim3(n, nz_box, 1)
    call add_gaussian_sources<<<blocks, threads>>>( & !&
      a_d, b_d, c_d, src_d, box_d, n, 1._dp/eps**2, r_cut**2, &
      d(1), d(2), d(3), dims(1), dims(2), dims(3), &
      gdims(1), gdims(2), gdims(3), offset(1), offset(2), offset(3), &
      periodic(1), periodic(2), periodic(3), dims_padded(3))

  end subroutine field_add_gaussian_sources_cuda

end submodule s_cuda_backend_sources
