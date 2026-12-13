module m_cuda_ab_distributed
  !! A/B cases for the distributed compact solve (kernels/distributed.cu).
  !!
  !! The derivative cases use real cuda_tdsops_t operators, as a decomposed
  !! direction builds them: halo ends on an inner rank, and a physical end
  !! (Dirichlet or Neumann) on the first or last rank, for every operation,
  !! with v2p (n_rhs = n_tds + 1 on a last rank) and p2v, on a randomly
  !! stretched line. The reduced-solve cases use random factors, with the
  !! pivots kept away from zero, for several rank counts and positions.
  !!
  !! The inputs are uniform in [-1, 1) with -0.0, subnormals and large values
  !! mixed in. du and u have different padded lengths, and every output
  !! starts from random data and is compared bit for bit over the whole array.
  use cudafor

  use m_common, only: dp, BC_HALO, BC_NEUMANN, BC_DIRICHLET
  use m_cuda_common, only: SZ
  use m_cuda_errors, only: check_cuda
  use m_cuda_tdsops, only: cuda_tdsops_t
  use m_cuda_kernels_dist, only: x3d2_cuda_der_univ_dist, &
                                 x3d2_cuda_der_univ_subs, &
                                 x3d2_cuda_der_univ_subs_exact, &
                                 x3d2_cuda_pack_reduced_rows, &
                                 x3d2_cuda_solve_reduced_lines
  use m_legacy_cuda_kernels_dist, only: &
    legacy_dist => der_univ_dist, legacy_subs => der_univ_subs, &
    legacy_subs_exact => der_univ_subs_exact, &
    legacy_pack => pack_reduced_rows, legacy_solve => solve_reduced_lines
  use m_cuda_ab_util, only: fill_random, compare

  implicit none

  private
  public :: ab_distributed

  integer, parameter :: n_groups = 5, n_halo = 4
  integer, parameter :: du_pad = 3, u_pad = 1 ! extra points past n_rhs
  real(dp), parameter :: filter_alpha = 0.47_dp

contains

  subroutine ab_distributed()
    integer :: n

    do n = 13, 37, 24
      call dist_case('first-deriv', 'compact6', '', BC_HALO, BC_HALO, n)
      call dist_case('first-deriv', 'compact6', '', BC_DIRICHLET, BC_HALO, &
                     n)
      call dist_case('first-deriv', 'compact6', '', BC_HALO, BC_NEUMANN, n)
      call dist_case('second-deriv', 'compact6', '', BC_HALO, BC_HALO, n)
      call dist_case('second-deriv', 'compact6', '', BC_NEUMANN, BC_HALO, &
                     n)
      call dist_case('second-deriv', 'compact6', '', BC_HALO, &
                     BC_DIRICHLET, n)
      call dist_case('interpolate', 'classic', 'v2p', BC_HALO, BC_HALO, n)
      call dist_case('interpolate', 'classic', 'v2p', BC_HALO, BC_NEUMANN, &
                     n)
      call dist_case('interpolate', 'classic', 'p2v', BC_NEUMANN, BC_HALO, &
                     n)
      call dist_case('stag-deriv', 'compact6', 'v2p', BC_HALO, BC_NEUMANN, &
                     n)
      call dist_case('stag-deriv', 'compact6', 'p2v', BC_HALO, BC_HALO, n)
      call dist_case('filter', 'compact6', '', BC_HALO, BC_HALO, n)
      call dist_case('filter', 'compact6', '', BC_DIRICHLET, BC_HALO, n)
      ! Random coefficients, so a wrong coefficient index shows even where
      ! a real operator has equal entries (faf(3) = faf(4), for one)
      call dist_case('first-deriv', 'compact6', '', BC_HALO, BC_HALO, n, &
                     random_coeffs=.true.)
    end do

    call reduced_case(1, 0)
    call reduced_case(2, 1)
    call reduced_case(4, 0)
    call reduced_case(4, 2)
    call reduced_case(5, 4)
  end subroutine ab_distributed

  subroutine dist_case(operation, scheme, from_to, bc_start, bc_end, n_tds, &
                       random_coeffs)
    !! The first phase, then both second phases from the first phase's
    !! result. With random_coeffs, every coefficient array of the operator
    !! is replaced by random values in [-1, 1).
    character(*), intent(in) :: operation, scheme, from_to
    integer, value :: bc_start, bc_end, n_tds
    logical, optional, intent(in) :: random_coeffs

    type(cuda_tdsops_t) :: op
    real(dp), allocatable :: u(:, :, :), du(:, :, :), halo(:, :, :, :), &
                             edge(:, :, :, :), stretch(:), first(:, :, :)
    real(dp), device, allocatable :: u_d(:, :, :), u_s(:, :, :), &
                                     u_e(:, :, :), ref_d(:, :, :), &
                                     new_d(:, :, :), ref_ss(:, :, :), &
                                     ref_se(:, :, :), new_ss(:, :, :), &
                                     new_se(:, :, :), recv_s(:, :, :), &
                                     recv_e(:, :, :)
    real(dp) :: delta
    integer :: du_n2, u_n2, n_rhs
    character(96) :: tag

    allocate (stretch(n_tds))
    call fill_random(stretch, n_tds, 400 + n_tds)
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
    n_rhs = op%n_rhs

    write (tag, '(a, " ", a, " ", a, " bc=", i0, ",", i0, " n_tds=", i0, &
           &" n_rhs=", i0)') operation, scheme, from_to, bc_start, bc_end, &
      n_tds, n_rhs
    if (present(random_coeffs)) then
      if (random_coeffs) then
        call randomise(op, 405 + n_tds)
        tag = 'random '//tag
      end if
    end if
    du_n2 = n_rhs + du_pad
    u_n2 = n_rhs + u_pad

    allocate (u(SZ, u_n2, n_groups), du(SZ, du_n2, n_groups))
    allocate (halo(SZ, n_halo, n_groups, 2), edge(SZ, 1, n_groups, 4))
    call fill_random(u, size(u), 401 + n_tds, specials=.true.)
    call fill_random(halo, size(halo), 402 + n_tds, specials=.true.)
    call fill_random(du, size(du), 403 + n_tds)
    call fill_random(edge, size(edge), 404 + n_tds)
    allocate (u_d, source=u)
    allocate (u_s, source=halo(:, :, :, 1))
    allocate (u_e, source=halo(:, :, :, 2))
    allocate (ref_d, source=du); allocate (new_d, source=du)
    allocate (ref_ss, source=edge(:, :, :, 1))
    allocate (new_ss, source=edge(:, :, :, 1))
    allocate (ref_se, source=edge(:, :, :, 2))
    allocate (new_se, source=edge(:, :, :, 2))
    allocate (recv_s, source=edge(:, :, :, 3))
    allocate (recv_e, source=edge(:, :, :, 4))

    call legacy_dist<<<n_groups, SZ>>>( & !&
      ref_d, ref_ss, ref_se, u_d, u_s, u_e, n_tds, n_rhs, op%coeffs_s_dev, &
      op%coeffs_e_dev, op%coeffs_dev, op%dist_fw_dev, op%dist_bw_dev, &
      op%dist_af_dev)
    call check_cuda(x3d2_cuda_der_univ_dist( &
                    new_d, du_n2, new_ss, new_se, u_d, u_n2, u_s, u_e, &
                    n_tds, n_rhs, op%coeffs_s_dev, op%coeffs_e_dev, &
                    op%coeffs_dev, op%dist_fw_dev, op%dist_bw_dev, &
                    op%dist_af_dev, n_groups), 'x3d2_cuda_der_univ_dist')
    call compare('distributed: dist '//trim(tag), ref_d, new_d, size(ref_d))
    call compare('distributed: dist send_s '//trim(tag), ref_ss, new_ss, &
                 size(ref_ss))
    call compare('distributed: dist send_e '//trim(tag), ref_se, new_se, &
                 size(ref_se))

    ! Both second phases start from the legacy first phase
    allocate (first, mold=du)
    first = ref_d
    call legacy_subs<<<n_groups, SZ>>>( & !&
      ref_d, recv_s, recv_e, n_tds, op%dist_sa_dev, op%dist_sc_dev, &
      op%stretch_dev)
    new_d = first
    call check_cuda(x3d2_cuda_der_univ_subs( &
                    new_d, du_n2, recv_s, recv_e, n_tds, op%dist_sa_dev, &
                    op%dist_sc_dev, op%stretch_dev, n_groups), &
                    'x3d2_cuda_der_univ_subs')
    call compare('distributed: subs '//trim(tag), ref_d, new_d, size(ref_d))

    ref_d = first; new_d = first
    call legacy_subs_exact<<<n_groups, SZ>>>( & !&
      ref_d, recv_s, recv_e, n_tds, op%dist_sa_dev, op%dist_sc_dev, &
      op%stretch_dev)
    call check_cuda(x3d2_cuda_der_univ_subs_exact( &
                    new_d, du_n2, recv_s, recv_e, n_tds, op%dist_sa_dev, &
                    op%dist_sc_dev, op%stretch_dev, n_groups), &
                    'x3d2_cuda_der_univ_subs_exact')
    call compare('distributed: subs_exact '//trim(tag), ref_d, new_d, &
                 size(ref_d))
  end subroutine dist_case

  subroutine randomise(op, seed)
    !! Replace the operator's device coefficient arrays with random values.
    type(cuda_tdsops_t), intent(inout) :: op
    integer, intent(in) :: seed

    real(dp), allocatable :: c2(:, :), c1(:)

    allocate (c2(size(op%coeffs_s_dev, 1), size(op%coeffs_s_dev, 2)))
    call fill_random(c2, size(c2), seed); op%coeffs_s_dev = c2
    call fill_random(c2, size(c2), seed + 1); op%coeffs_e_dev = c2
    allocate (c1(size(op%coeffs_dev)))
    call fill_random(c1, size(c1), seed + 2); op%coeffs_dev = c1
    deallocate (c1); allocate (c1(size(op%dist_fw_dev)))
    call fill_random(c1, size(c1), seed + 3); op%dist_fw_dev = c1
    call fill_random(c1, size(c1), seed + 4); op%dist_bw_dev = c1
    call fill_random(c1, size(c1), seed + 5); op%dist_af_dev = c1
    call fill_random(c1, size(c1), seed + 6); op%dist_sa_dev = c1
    call fill_random(c1, size(c1), seed + 7); op%dist_sc_dev = c1
  end subroutine randomise

  subroutine reduced_case(np, me)
    !! Pack this rank's rows, then solve the gathered system of np ranks;
    !! the gathered rows are random, as the gather itself is MPI.
    integer, value :: np, me

    integer, parameter :: nl = SZ*n_groups
    real(dp), allocatable :: d(:, :), rows(:), fac(:, :), out(:, :), &
                             packed(:)
    real(dp), device, allocatable :: d_s(:), d_e(:), ref_rows(:), &
                                     new_rows(:), ref_all(:), new_all(:), &
                                     lo(:), den(:), cp(:), z(:), &
                                     ref_xs(:), ref_xe(:), new_xs(:), &
                                     new_xe(:)
    real(dp) :: corner_g, zfac
    character(32) :: tag

    write (tag, '(" np=", i0, " me=", i0)') np, me
    allocate (d(nl, 2), rows(2*nl*np), fac(2*np, 4), out(nl, 3), &
              packed(2*nl))
    call fill_random(d, size(d), 500 + np, specials=.true.)
    call fill_random(rows, size(rows), 501 + np, specials=.true.)
    call fill_random(fac, size(fac), 502 + np)
    call fill_random(out, size(out), 503 + np)
    call fill_random(packed, size(packed), 504 + np)
    fac(:, 2) = 1.5_dp + 0.5_dp*fac(:, 2) ! the pivots, in [1, 2)
    corner_g = 0.3_dp*fac(1, 1)
    zfac = 1.2_dp + 0.1_dp*fac(1, 3)

    allocate (d_s, source=d(:, 1)); allocate (d_e, source=d(:, 2))
    allocate (ref_rows, source=packed); allocate (new_rows, source=packed)
    call legacy_pack<<<n_groups, SZ>>>(ref_rows, d_s, d_e, nl) !&
    call check_cuda(x3d2_cuda_pack_reduced_rows(new_rows, d_s, d_e, nl), &
                    'x3d2_cuda_pack_reduced_rows')
    call compare('distributed: pack_reduced_rows'//trim(tag), ref_rows, &
                 new_rows, size(ref_rows))

    allocate (lo, source=fac(:, 1)); allocate (den, source=fac(:, 2))
    allocate (cp, source=fac(:, 3)); allocate (z, source=fac(:, 4))
    allocate (ref_all, source=rows); allocate (new_all, source=rows)
    allocate (ref_xs, source=out(:, 2)); allocate (new_xs, source=out(:, 2))
    allocate (ref_xe, source=out(:, 3)); allocate (new_xe, source=out(:, 3))
    call legacy_solve<<<n_groups, SZ>>>( & !&
      ref_xs, ref_xe, ref_all, lo, den, cp, z, corner_g, zfac, np, me, nl)
    call check_cuda(x3d2_cuda_solve_reduced_lines( &
                    new_xs, new_xe, new_all, lo, den, cp, z, corner_g, &
                    zfac, np, me, nl), 'x3d2_cuda_solve_reduced_lines')
    call compare('distributed: solve_reduced rows'//trim(tag), ref_all, &
                 new_all, size(ref_all))
    call compare('distributed: solve_reduced x_s'//trim(tag), ref_xs, &
                 new_xs, size(ref_xs))
    call compare('distributed: solve_reduced x_e'//trim(tag), ref_xe, &
                 new_xe, size(ref_xe))
  end subroutine reduced_case

end module m_cuda_ab_distributed
