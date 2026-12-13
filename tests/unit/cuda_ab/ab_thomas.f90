module m_cuda_ab_thomas
  !! A/B cases for the Thomas kernels (kernels/thomas.cu).
  !!
  !! The coefficients are those of real cuda_tdsops_t operators: every
  !! operation, Dirichlet, Neumann and periodic ends (the midpoint
  !! operators allow no Dirichlet end), v2p (n_rhs = n_tds + 1) and p2v,
  !! on a randomly stretched line. The inputs are uniform in [-1, 1) with
  !! -0.0, subnormals and large values mixed in. du and u have different
  !! padded lengths, and du starts from random data; it is
  !! compared bit for bit over the whole array.
  use cudafor

  use m_common, only: dp, BC_PERIODIC, BC_NEUMANN, BC_DIRICHLET
  use m_cuda_common, only: SZ
  use m_cuda_errors, only: check_cuda
  use m_cuda_tdsops, only: cuda_tdsops_t
  use m_cuda_kernels_thom, only: x3d2_cuda_der_univ_thom, &
                                 x3d2_cuda_der_univ_thom_per
  use m_legacy_cuda_kernels_thom, only: legacy_thom => der_univ_thom, &
                                        legacy_thom_per => der_univ_thom_per
  use m_cuda_ab_util, only: fill_random, compare

  implicit none

  private
  public :: ab_thomas

  integer, parameter :: n_groups = 5
  integer, parameter :: du_pad = 3, u_pad = 1 ! extra points past n_rhs
  real(dp), parameter :: filter_alpha = 0.47_dp

contains

  subroutine ab_thomas()
    integer :: n

    do n = 13, 37, 24
      call thomas_case('first-deriv', 'compact6', '', BC_DIRICHLET, &
                       BC_DIRICHLET, n)
      call thomas_case('first-deriv', 'compact6', '', BC_NEUMANN, &
                       BC_DIRICHLET, n)
      call thomas_case('second-deriv', 'compact6', '', BC_NEUMANN, &
                       BC_NEUMANN, n)
      call thomas_case('second-deriv', 'compact6', '', BC_DIRICHLET, &
                       BC_NEUMANN, n)
      call thomas_case('interpolate', 'classic', 'v2p', BC_NEUMANN, &
                       BC_NEUMANN, n)
      call thomas_case('interpolate', 'classic', 'p2v', BC_NEUMANN, &
                       BC_NEUMANN, n)
      call thomas_case('stag-deriv', 'compact6', 'v2p', BC_NEUMANN, &
                       BC_NEUMANN, n)
      call thomas_case('stag-deriv', 'compact6', 'p2v', BC_NEUMANN, &
                       BC_NEUMANN, n)
      call thomas_case('filter', 'compact6', '', BC_DIRICHLET, &
                       BC_NEUMANN, n)

      call thomas_case('first-deriv', 'compact6', '', BC_PERIODIC, &
                       BC_PERIODIC, n)
      call thomas_case('second-deriv', 'compact6', '', BC_PERIODIC, &
                       BC_PERIODIC, n)
      call thomas_case('interpolate', 'classic', 'v2p', BC_PERIODIC, &
                       BC_PERIODIC, n)
      call thomas_case('stag-deriv', 'compact6', 'p2v', BC_PERIODIC, &
                       BC_PERIODIC, n)
      call thomas_case('filter', 'compact6', '', BC_PERIODIC, &
                       BC_PERIODIC, n)
    end do
  end subroutine ab_thomas

  subroutine thomas_case(operation, scheme, from_to, bc_start, bc_end, &
                         n_tds)
    character(*), intent(in) :: operation, scheme, from_to
    integer, value :: bc_start, bc_end, n_tds

    type(cuda_tdsops_t) :: op
    real(dp), allocatable :: u(:, :, :), du(:, :, :), stretch(:)
    real(dp), device, allocatable :: u_d(:, :, :), ref_d(:, :, :), &
                                     new_d(:, :, :)
    real(dp) :: delta
    integer :: du_n2, u_n2
    character(96) :: tag

    allocate (stretch(n_tds))
    call fill_random(stretch, n_tds, 300 + n_tds)
    stretch = 1._dp + 0.5_dp*stretch ! in [0.5, 1.5)
    delta = 1._dp/n_tds

    if (len(from_to) > 0) then
      op = cuda_tdsops_t(n_tds, delta, operation, scheme, bc_start, bc_end, &
                         stretch=stretch, from_to=from_to, sym=.false., &
                         filter_alpha=filter_alpha)
    else
      op = cuda_tdsops_t(n_tds, delta, operation, scheme, bc_start, bc_end, &
                         stretch=stretch, sym=.false., &
                         filter_alpha=filter_alpha)
    end if

    write (tag, '(a, " ", a, " ", a, " bc=", i0, ",", i0, " n_tds=", i0, &
           &" n_rhs=", i0)') operation, scheme, from_to, bc_start, bc_end, &
      n_tds, op%n_rhs
    du_n2 = op%n_rhs + du_pad
    u_n2 = op%n_rhs + u_pad

    allocate (u(SZ, u_n2, n_groups), du(SZ, du_n2, n_groups))
    call fill_random(u, size(u), 301 + n_tds, specials=.true.)
    call fill_random(du, size(du), 302 + n_tds)
    allocate (u_d, source=u)
    allocate (ref_d, source=du); allocate (new_d, source=du)

    if (op%periodic) then
      call legacy_thom_per<<<n_groups, SZ>>>( & !&
        ref_d, u_d, op%n_tds, op%coeffs_dev, op%alpha, op%thom_f_dev, &
        op%thom_s_dev, op%thom_w_dev, op%thom_p_dev, op%stretch_dev)
      call check_cuda(x3d2_cuda_der_univ_thom_per( &
                      new_d, du_n2, u_d, u_n2, op%n_tds, op%coeffs_dev, &
                      op%alpha, op%thom_f_dev, op%thom_s_dev, &
                      op%thom_w_dev, op%thom_p_dev, op%stretch_dev, &
                      n_groups), 'x3d2_cuda_der_univ_thom_per')
    else
      call legacy_thom<<<n_groups, SZ>>>( & !&
        ref_d, u_d, op%n_tds, op%n_rhs, op%coeffs_s_dev, op%coeffs_e_dev, &
        op%coeffs_dev, op%thom_f_dev, op%thom_s_dev, op%thom_w_dev, &
        op%stretch_dev)
      call check_cuda(x3d2_cuda_der_univ_thom( &
                      new_d, du_n2, u_d, u_n2, op%n_tds, op%n_rhs, &
                      op%coeffs_s_dev, op%coeffs_e_dev, op%coeffs_dev, &
                      op%thom_f_dev, op%thom_s_dev, op%thom_w_dev, &
                      op%stretch_dev, n_groups), 'x3d2_cuda_der_univ_thom')
    end if
    call compare('thomas: '//trim(tag), ref_d, new_d, size(ref_d))
  end subroutine thomas_case

end module m_cuda_ab_thomas
