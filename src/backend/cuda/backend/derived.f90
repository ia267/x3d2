submodule(m_cuda_backend) s_cuda_backend_derived
  !! Quantities derived from velocity gradients for the CUDA backend.
  implicit none

contains

  module subroutine compute_vorticity_cuda( &
    self, field_out, dudx, dudy, dudz, dvdx, dvdy, dvdz, dwdx, dwdy, dwdz)
    implicit none

    class(cuda_backend_t) :: self
    class(field_t), intent(inout) :: field_out
    class(field_t), intent(in) :: dudx, dudy, dudz
    class(field_t), intent(in) :: dvdx, dvdy, dvdz
    class(field_t), intent(in) :: dwdx, dwdy, dwdz

    real(dp), device, pointer, contiguous, dimension(:, :, :) :: &
      vort_d, dudy_d, dudz_d, dvdx_d, dvdz_d, dwdx_d, dwdy_d

    call resolve_field_t(vort_d, field_out)
    call resolve_field_t(dudy_d, dudy)
    call resolve_field_t(dudz_d, dudz)
    call resolve_field_t(dvdx_d, dvdx)
    call resolve_field_t(dvdz_d, dvdz)
    call resolve_field_t(dwdx_d, dwdx)
    call resolve_field_t(dwdy_d, dwdy)

    call check_same_shape(vort_d, dudy_d, dudz_d, dvdx_d, dvdz_d, dwdx_d, &
                          dwdy_d)
    call check_cuda(x3d2_cuda_vorticity_from_gradients( &
                    vort_d, dudy_d, dudz_d, dvdx_d, dvdz_d, dwdx_d, dwdy_d, &
                    size(vort_d, 2), size(vort_d, 3)), &
                    'compute_vorticity_cuda: kernel launch')

  end subroutine compute_vorticity_cuda

  module subroutine compute_qcriterion_cuda( &
    self, field_out, dudx, dudy, dudz, dvdx, dvdy, dvdz, dwdx, dwdy, dwdz)
    implicit none

    class(cuda_backend_t) :: self
    class(field_t), intent(inout) :: field_out
    class(field_t), intent(in) :: dudx, dudy, dudz
    class(field_t), intent(in) :: dvdx, dvdy, dvdz
    class(field_t), intent(in) :: dwdx, dwdy, dwdz

    real(dp), device, pointer, contiguous, dimension(:, :, :) :: &
      qcrit_d, dudx_d, dudy_d, dudz_d, dvdx_d, dvdy_d, dvdz_d, dwdx_d, &
      dwdy_d, dwdz_d

    call resolve_field_t(qcrit_d, field_out)
    call resolve_field_t(dudx_d, dudx)
    call resolve_field_t(dudy_d, dudy)
    call resolve_field_t(dudz_d, dudz)
    call resolve_field_t(dvdx_d, dvdx)
    call resolve_field_t(dvdy_d, dvdy)
    call resolve_field_t(dvdz_d, dvdz)
    call resolve_field_t(dwdx_d, dwdx)
    call resolve_field_t(dwdy_d, dwdy)
    call resolve_field_t(dwdz_d, dwdz)

    call check_same_shape(qcrit_d, dudx_d, dudy_d, dudz_d, dvdx_d, dvdy_d, &
                          dvdz_d, dwdx_d, dwdy_d, dwdz_d)
    call check_cuda(x3d2_cuda_qcriterion_from_gradients( &
                    qcrit_d, dudx_d, dudy_d, dudz_d, dvdx_d, dvdy_d, dvdz_d, &
                    dwdx_d, dwdy_d, dwdz_d, size(qcrit_d, 2), &
                    size(qcrit_d, 3)), &
                    'compute_qcriterion_cuda: kernel launch')

  end subroutine compute_qcriterion_cuda

  module subroutine compute_smagorinsky_nut_cuda( &
    self, nut, mixing_length_sq, dudx, dudy, dudz, dvdx, dvdy, dvdz, &
    dwdx, dwdy, dwdz)
    implicit none

    class(cuda_backend_t) :: self
    class(field_t), intent(inout) :: nut
    class(field_t), intent(in) :: mixing_length_sq
    class(field_t), intent(in) :: dudx, dudy, dudz
    class(field_t), intent(in) :: dvdx, dvdy, dvdz
    class(field_t), intent(in) :: dwdx, dwdy, dwdz

    real(dp), device, pointer, contiguous, dimension(:, :, :) :: &
      nut_d, mixing_length_sq_d, dudx_d, dudy_d, dudz_d, &
      dvdx_d, dvdy_d, dvdz_d, dwdx_d, dwdy_d, dwdz_d

    call resolve_field_t(nut_d, nut)
    call resolve_field_t(mixing_length_sq_d, mixing_length_sq)
    call resolve_field_t(dudx_d, dudx)
    call resolve_field_t(dudy_d, dudy)
    call resolve_field_t(dudz_d, dudz)
    call resolve_field_t(dvdx_d, dvdx)
    call resolve_field_t(dvdy_d, dvdy)
    call resolve_field_t(dvdz_d, dvdz)
    call resolve_field_t(dwdx_d, dwdx)
    call resolve_field_t(dwdy_d, dwdy)
    call resolve_field_t(dwdz_d, dwdz)

    call check_same_shape(nut_d, mixing_length_sq_d, dudx_d, dudy_d, dudz_d, &
                          dvdx_d, dvdy_d, dvdz_d, dwdx_d, dwdy_d, dwdz_d)
    call check_cuda(x3d2_cuda_smagorinsky_from_gradients( &
                    nut_d, mixing_length_sq_d, dudx_d, dudy_d, dudz_d, &
                    dvdx_d, dvdy_d, dvdz_d, dwdx_d, dwdy_d, dwdz_d, &
                    size(nut_d, 2), size(nut_d, 3)), &
                    'compute_smagorinsky_nut_cuda: kernel launch')

  end subroutine compute_smagorinsky_nut_cuda

  module subroutine compute_sgs_stress_cuda( &
    self, stress, nut, gradient_a, gradient_b, scale_a, scale_b)
    implicit none

    class(cuda_backend_t) :: self
    class(field_t), intent(inout) :: stress
    class(field_t), intent(in) :: nut, gradient_a, gradient_b
    real(dp), intent(in) :: scale_a, scale_b

    real(dp), device, pointer, contiguous, dimension(:, :, :) :: &
      stress_d, nut_d, gradient_a_d, gradient_b_d

    call resolve_field_t(stress_d, stress)
    call resolve_field_t(nut_d, nut)
    call resolve_field_t(gradient_a_d, gradient_a)
    call resolve_field_t(gradient_b_d, gradient_b)

    call check_same_shape(stress_d, nut_d, gradient_a_d, gradient_b_d)
    call check_cuda(x3d2_cuda_sgs_stress_from_gradients( &
                    stress_d, nut_d, gradient_a_d, gradient_b_d, scale_a, &
                    scale_b, size(stress_d, 2), size(stress_d, 3)), &
                    'compute_sgs_stress_cuda: kernel launch')
  end subroutine compute_sgs_stress_cuda

  subroutine check_same_shape(out, a, b, c, d, e, f, g, h, i, k)
    !! The derived kernels index every field with the extents of the
    !! output; abort if an input has another shape.
    real(dp), device, intent(in) :: out(:, :, :), a(:, :, :), b(:, :, :), &
                                    c(:, :, :)
    real(dp), device, intent(in), optional :: d(:, :, :), e(:, :, :), &
                                              f(:, :, :), g(:, :, :), &
                                              h(:, :, :), i(:, :, :), &
                                              k(:, :, :)

    logical :: same

    same = all(shape(a) == shape(out)) .and. all(shape(b) == shape(out)) &
           .and. all(shape(c) == shape(out))
    if (present(d)) same = same .and. all(shape(d) == shape(out))
    if (present(e)) same = same .and. all(shape(e) == shape(out))
    if (present(f)) same = same .and. all(shape(f) == shape(out))
    if (present(g)) same = same .and. all(shape(g) == shape(out))
    if (present(h)) same = same .and. all(shape(h) == shape(out))
    if (present(i)) same = same .and. all(shape(i) == shape(out))
    if (present(k)) same = same .and. all(shape(k) == shape(out))
    if (.not. same) &
      call abort_run('Derived-quantity fields must all have the same shape.')
  end subroutine check_same_shape

end submodule s_cuda_backend_derived
