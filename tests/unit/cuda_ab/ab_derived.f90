module m_cuda_ab_derived
  !! A/B cases for the derived-quantity kernels (kernels/derived.cu) and
  !! stretch_correct_add (kernels/elementwise.cu).
  !!
  !! The inputs are uniform in [-1, 1) with -0.0, subnormals and large
  !! values mixed in, so about half of the mixing lengths and eddy
  !! viscosities are not positive and both branches of the Smagorinsky and
  !! SGS kernels run; some are exactly zero, the edge of the branch. The outputs start from their own random data and are
  !! compared bit for bit over the whole array.
  use cudafor

  use m_common, only: dp
  use m_cuda_common, only: SZ
  use m_cuda_errors, only: check_cuda
  use m_cuda_kernels_derived, only: x3d2_cuda_vorticity_from_gradients, &
                                    x3d2_cuda_qcriterion_from_gradients, &
                                    x3d2_cuda_smagorinsky_from_gradients, &
                                    x3d2_cuda_sgs_stress_from_gradients
  use m_cuda_kernels_elementwise, only: x3d2_cuda_stretch_correct_add
  use m_legacy_cuda_kernels_fieldops, only: &
    legacy_vorticity => vorticity_from_gradients, &
    legacy_qcriterion => qcriterion_from_gradients, &
    legacy_smagorinsky => smagorinsky_from_gradients, &
    legacy_sgs_stress => sgs_stress_from_gradients, &
    legacy_stretch_correct_add => stretch_correct_add
  use m_cuda_ab_util, only: fill_random, compare

  implicit none

  private
  public :: ab_derived

  integer, parameter :: n2 = 37, n_groups = 5, n_tds = n2 - 4, &
                        du_n2 = n2 + 2
  real(dp), parameter :: scale_a = 0.7_dp, scale_b = -1.3_dp

contains

  subroutine ab_derived()
    real(dp), allocatable :: grad(:, :, :, :), out(:, :, :), du(:, :, :), &
                             correct(:)
    real(dp), device, allocatable :: g1(:, :, :), g2(:, :, :), g3(:, :, :), &
                                     g4(:, :, :), g5(:, :, :), g6(:, :, :), &
                                     g7(:, :, :), g8(:, :, :), g9(:, :, :), &
                                     ml_d(:, :, :), ref_d(:, :, :), &
                                     new_d(:, :, :), du_d(:, :, :), &
                                     correct_d(:)
    integer :: k, n

    allocate (grad(SZ, n2, n_groups, 10), out(SZ, n2, n_groups))
    do k = 1, 10
      call fill_random(grad(:, :, :, k), SZ*n2*n_groups, 100 + k, &
                       specials=.true.)
    end do
    call fill_random(out, size(out), 97)
    ! Exact zeros in the mixing length and eddy viscosity: both kernels
    ! give +0 there, where nut*(...) would give the sign of the gradients
    grad(1:SZ:3, 2:n2:5, :, 10) = 0._dp
    allocate (g1, source=grad(:, :, :, 1))
    allocate (g2, source=grad(:, :, :, 2))
    allocate (g3, source=grad(:, :, :, 3))
    allocate (g4, source=grad(:, :, :, 4))
    allocate (g5, source=grad(:, :, :, 5))
    allocate (g6, source=grad(:, :, :, 6))
    allocate (g7, source=grad(:, :, :, 7))
    allocate (g8, source=grad(:, :, :, 8))
    allocate (g9, source=grad(:, :, :, 9))
    allocate (ml_d, source=grad(:, :, :, 10))
    allocate (ref_d, source=out); allocate (new_d, source=out)
    n = size(out)

    ! g1..g9 are dudx, dudy, dudz, dvdx, dvdy, dvdz, dwdx, dwdy, dwdz
    call legacy_vorticity<<<n_groups, SZ>>>( & !&
      ref_d, g2, g3, g4, g6, g7, g8, n2)
    call check_cuda(x3d2_cuda_vorticity_from_gradients( &
                    new_d, g2, g3, g4, g6, g7, g8, n2, n_groups), &
                    'x3d2_cuda_vorticity_from_gradients')
    call compare('derived: vorticity', ref_d, new_d, n)

    ref_d = out; new_d = out
    call legacy_qcriterion<<<n_groups, SZ>>>( & !&
      ref_d, g1, g2, g3, g4, g5, g6, g7, g8, g9, n2)
    call check_cuda(x3d2_cuda_qcriterion_from_gradients( &
                    new_d, g1, g2, g3, g4, g5, g6, g7, g8, g9, n2, n_groups), &
                    'x3d2_cuda_qcriterion_from_gradients')
    call compare('derived: qcriterion', ref_d, new_d, n)

    ref_d = out; new_d = out
    call legacy_smagorinsky<<<n_groups, SZ>>>( & !&
      ref_d, ml_d, g1, g2, g3, g4, g5, g6, g7, g8, g9, n2)
    call check_cuda(x3d2_cuda_smagorinsky_from_gradients( &
                    new_d, ml_d, g1, g2, g3, g4, g5, g6, g7, g8, g9, n2, &
                    n_groups), 'x3d2_cuda_smagorinsky_from_gradients')
    ! Without FMAs nvfortran reassociates the six-term strain sum, and
    ! differently at -O0 and at -O3; the C++ adds it left to right, as
    ! nvfortran does when it contracts. Bitwise in the default builds.
    call compare('derived: smagorinsky', ref_d, new_d, n, strict_ulp=2)

    ! The eddy viscosity is ml_d, half of it not positive
    ref_d = out; new_d = out
    call legacy_sgs_stress<<<n_groups, SZ>>>( & !&
      ref_d, ml_d, g2, g4, scale_a, scale_b, n2)
    call check_cuda(x3d2_cuda_sgs_stress_from_gradients( &
                    new_d, ml_d, g2, g4, scale_a, scale_b, n2, n_groups), &
                    'x3d2_cuda_sgs_stress_from_gradients')
    call compare('derived: sgs_stress', ref_d, new_d, n)

    ! stretch_correct_add over the first n_tds points; du has its own n2
    allocate (du(SZ, du_n2, n_groups), correct(n_tds))
    call fill_random(du, size(du), 113, specials=.true.)
    call fill_random(correct, size(correct), 127)
    allocate (du_d, source=du); allocate (correct_d, source=correct)
    ref_d = out; new_d = out
    call legacy_stretch_correct_add<<<n_groups, SZ>>>( & !&
      ref_d, du_d, correct_d, n_tds)
    call check_cuda(x3d2_cuda_stretch_correct_add( &
                    new_d, n2, du_d, du_n2, correct_d, n_tds, n_groups), &
                    'x3d2_cuda_stretch_correct_add')
    call compare('elementwise: stretch_correct_add', ref_d, new_d, n)

  end subroutine ab_derived

end module m_cuda_ab_derived
