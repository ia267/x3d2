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

    real(dp), device, pointer, dimension(:, :, :) :: &
      vort_d, dudy_d, dudz_d, dvdx_d, dvdz_d, dwdx_d, dwdy_d
    type(dim3) :: blocks, threads
    integer :: n

    call resolve_field_t(vort_d, field_out)
    call resolve_field_t(dudy_d, dudy)
    call resolve_field_t(dudz_d, dudz)
    call resolve_field_t(dvdx_d, dvdx)
    call resolve_field_t(dvdz_d, dvdz)
    call resolve_field_t(dwdx_d, dwdx)
    call resolve_field_t(dwdy_d, dwdy)

    n = size(vort_d, dim=2)
    blocks = dim3(size(vort_d, dim=3), 1, 1)
    threads = dim3(SZ, 1, 1)
    call vorticity_from_gradients<<<blocks, threads>>>( &
      vort_d, dudy_d, dudz_d, dvdx_d, dvdz_d, dwdx_d, dwdy_d, n) !&

  end subroutine compute_vorticity_cuda

  module subroutine compute_qcriterion_cuda( &
    self, field_out, dudx, dudy, dudz, dvdx, dvdy, dvdz, dwdx, dwdy, dwdz)
    implicit none

    class(cuda_backend_t) :: self
    class(field_t), intent(inout) :: field_out
    class(field_t), intent(in) :: dudx, dudy, dudz
    class(field_t), intent(in) :: dvdx, dvdy, dvdz
    class(field_t), intent(in) :: dwdx, dwdy, dwdz

    real(dp), device, pointer, dimension(:, :, :) :: &
      qcrit_d, dudx_d, dudy_d, dudz_d, dvdx_d, dvdy_d, dvdz_d, dwdx_d, &
      dwdy_d, dwdz_d
    type(dim3) :: blocks, threads
    integer :: n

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

    n = size(qcrit_d, dim=2)
    blocks = dim3(size(qcrit_d, dim=3), 1, 1)
    threads = dim3(SZ, 1, 1)
    call qcriterion_from_gradients<<<blocks, threads>>>( &
      qcrit_d, dudx_d, dudy_d, dudz_d, dvdx_d, dvdy_d, dvdz_d, dwdx_d, &
      dwdy_d, dwdz_d, n) !&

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

    real(dp), device, pointer, dimension(:, :, :) :: &
      nut_d, mixing_length_sq_d, dudx_d, dudy_d, dudz_d, &
      dvdx_d, dvdy_d, dvdz_d, dwdx_d, dwdy_d, dwdz_d
    type(dim3) :: blocks, threads
    integer :: n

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

    n = size(nut_d, dim=2)
    blocks = dim3(size(nut_d, dim=3), 1, 1)
    threads = dim3(SZ, 1, 1)
    call smagorinsky_from_gradients<<<blocks, threads>>>( &
      nut_d, mixing_length_sq_d, dudx_d, dudy_d, dudz_d, &
      dvdx_d, dvdy_d, dvdz_d, dwdx_d, dwdy_d, dwdz_d, n) !&

  end subroutine compute_smagorinsky_nut_cuda

  module subroutine compute_sgs_stress_cuda( &
    self, stress, nut, gradient_a, gradient_b, scale_a, scale_b)
    implicit none

    class(cuda_backend_t) :: self
    class(field_t), intent(inout) :: stress
    class(field_t), intent(in) :: nut, gradient_a, gradient_b
    real(dp), intent(in) :: scale_a, scale_b

    real(dp), device, pointer, dimension(:, :, :) :: &
      stress_d, nut_d, gradient_a_d, gradient_b_d
    type(dim3) :: blocks, threads
    integer :: n

    call resolve_field_t(stress_d, stress)
    call resolve_field_t(nut_d, nut)
    call resolve_field_t(gradient_a_d, gradient_a)
    call resolve_field_t(gradient_b_d, gradient_b)

    n = size(stress_d, dim=2)
    blocks = dim3(size(stress_d, dim=3), 1, 1)
    threads = dim3(SZ, 1, 1)
    call sgs_stress_from_gradients<<<blocks, threads>>>( & !&
      stress_d, nut_d, gradient_a_d, gradient_b_d, &
      scale_a, scale_b, n) !&
  end subroutine compute_sgs_stress_cuda

end submodule s_cuda_backend_derived
