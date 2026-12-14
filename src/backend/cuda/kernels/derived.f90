module m_cuda_kernels_derived
  !! Interfaces to the CUDA C++ kernels for quantities derived from the
  !! velocity gradients (derived.cu). Every field is an (SZ, n2, n_groups)
  !! device array of the output's shape, and the kernels cover all of
  !! j = 1..n2. Each launcher returns the launch status.
  use iso_c_binding, only: c_int

  use m_common, only: dp

  implicit none

  interface
    integer(c_int) function x3d2_cuda_vorticity_from_gradients( &
      vort, dudy, dudz, dvdx, dvdz, dwdx, dwdy, n2, n_groups) &
      bind(c, name='x3d2_cuda_vorticity_from_gradients')
      import :: c_int, dp
      !dir$ ignore_tkr (d) vort
      real(dp), intent(out) :: vort(*)
      !dir$ ignore_tkr (d) dudy, dudz, dvdx, dvdz, dwdx, dwdy
      real(dp), intent(in) :: dudy(*), dudz(*), dvdx(*), dvdz(*), &
                              dwdx(*), dwdy(*)
      integer(c_int), value :: n2, n_groups
    end function x3d2_cuda_vorticity_from_gradients

    integer(c_int) function x3d2_cuda_qcriterion_from_gradients( &
      qcrit, dudx, dudy, dudz, dvdx, dvdy, dvdz, dwdx, dwdy, dwdz, n2, &
      n_groups) &
      bind(c, name='x3d2_cuda_qcriterion_from_gradients')
      import :: c_int, dp
      !dir$ ignore_tkr (d) qcrit
      real(dp), intent(out) :: qcrit(*)
      !dir$ ignore_tkr (d) dudx, dudy, dudz, dvdx, dvdy, dvdz, dwdx, dwdy, dwdz
      real(dp), intent(in) :: dudx(*), dudy(*), dudz(*), &
                              dvdx(*), dvdy(*), dvdz(*), &
                              dwdx(*), dwdy(*), dwdz(*)
      integer(c_int), value :: n2, n_groups
    end function x3d2_cuda_qcriterion_from_gradients

    integer(c_int) function x3d2_cuda_smagorinsky_from_gradients( &
      nut, mixing_length_sq, dudx, dudy, dudz, dvdx, dvdy, dvdz, dwdx, &
      dwdy, dwdz, n2, n_groups) &
      bind(c, name='x3d2_cuda_smagorinsky_from_gradients')
      import :: c_int, dp
      !dir$ ignore_tkr (d) nut
      real(dp), intent(out) :: nut(*)
      !dir$ ignore_tkr (d) mixing_length_sq
      real(dp), intent(in) :: mixing_length_sq(*)
      !dir$ ignore_tkr (d) dudx, dudy, dudz, dvdx, dvdy, dvdz, dwdx, dwdy, dwdz
      real(dp), intent(in) :: dudx(*), dudy(*), dudz(*), &
                              dvdx(*), dvdy(*), dvdz(*), &
                              dwdx(*), dwdy(*), dwdz(*)
      integer(c_int), value :: n2, n_groups
    end function x3d2_cuda_smagorinsky_from_gradients

    integer(c_int) function x3d2_cuda_sgs_stress_from_gradients( &
      stress, nut, gradient_a, gradient_b, scale_a, scale_b, n2, n_groups) &
      bind(c, name='x3d2_cuda_sgs_stress_from_gradients')
      import :: c_int, dp
      !dir$ ignore_tkr (d) stress
      real(dp), intent(out) :: stress(*)
      !dir$ ignore_tkr (d) nut, gradient_a, gradient_b
      real(dp), intent(in) :: nut(*), gradient_a(*), gradient_b(*)
      real(dp), value :: scale_a, scale_b
      integer(c_int), value :: n2, n_groups
    end function x3d2_cuda_sgs_stress_from_gradients
  end interface

end module m_cuda_kernels_derived
