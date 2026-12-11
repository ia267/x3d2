module m_cuda_ab_sources
  !! A/B cases for the labelled-region and point-source kernels
  !! (kernels/sources.cu).
  !!
  !! The fields are DIR_X, (SZ, f_n2, 2*n_i_pad): x along the pencil (nx of
  !! f_n2 real), y in two SZ-lane blocks (ny = SZ + 7 real) and z the group
  !! (nz of n_i_pad real). Outside the real points the fields hold large
  !! values, so a kernel that reads padding shows up in its result, and the
  !! outputs are compared over the whole array, so one that writes padding
  !! does too.
  !!
  !! The labels run in stretches along x and include labels out of range
  !! and half-integers, the rounding cases of nint. The point kernels run on
  !! two grids: the whole domain, periodic in x and z, and a rank in the
  !! middle of a larger domain, periodic in y only. Labelled sums and
  !! overlapping sources add with atomics in any order and are compared
  !! with a relative tolerance; sources that do not overlap add once per
  !! point and are compared bit for bit, as is everything else.
  use cudafor

  use m_common, only: dp
  use m_cuda_common, only: SZ
  use m_cuda_errors, only: check_cuda
  use m_cuda_kernels_sources, only: x3d2_cuda_labelled_sums, &
                                    x3d2_cuda_labelled_axpy, &
                                    x3d2_cuda_sample_points, &
                                    x3d2_cuda_add_gaussian_sources
  use m_legacy_cuda_kernels_fieldops, only: &
    legacy_labelled_sums => labelled_sums, &
    legacy_labelled_axpy => labelled_axpy, &
    legacy_sample_points => sample_points, &
    legacy_add_gaussian_sources => add_gaussian_sources
  use m_cuda_ab_util, only: fill_random, compare

  implicit none

  private
  public :: ab_sources

  integer, parameter :: nx = 37, f_n2 = nx + 3, ny = SZ + 7, nz = 5, &
                        n_i_pad = 6, n_groups = 2*n_i_pad, n_label = 4, &
                        n_points = 300, snap_stride = 17
  real(dp), parameter :: junk = 1.e6_dp, d(3) = [0.1_dp, 0.07_dp, 0.13_dp]

  type :: grid_t
    character(16) :: name
    integer :: gdims(3), offset(3)
    logical :: periodic(3)
  end type grid_t

contains

  subroutine ab_sources()
    type(grid_t) :: grids(2)
    integer :: k

    call labelled_cases()

    grids(1) = grid_t('whole periodic', [nx, ny, nz], [0, 0, 0], &
                      [.true., .false., .true.])
    grids(2) = grid_t('inner rank', [nx, ny + 21, nz + 7], [0, 5, 3], &
                      [.false., .true., .false.])
    do k = 1, size(grids)
      call point_cases(grids(k))
    end do
  end subroutine ab_sources

  subroutine labelled_cases()
    real(dp), allocatable :: g(:, :, :), label(:, :, :), a(:, :, :), &
                             b(:, :, :), c(:, :, :), coeffs(:, :)
    real(dp), device, allocatable :: g_d(:, :, :), label_d(:, :, :), &
                                     a_d(:, :, :), b_d(:, :, :), &
                                     c_d(:, :, :), coeffs_d(:, :), &
                                     ref_d(:, :, :), new_d(:, :, :), &
                                     refb_d(:, :, :), newb_d(:, :, :), &
                                     refc_d(:, :, :), newc_d(:, :, :), &
                                     sref_d(:, :), snew_d(:, :)
    integer :: i, j, k
    real(dp) :: tol

    tol = 1.e4_dp*epsilon(1._dp)

    allocate (g(SZ, f_n2, n_groups), label(SZ, f_n2, n_groups), &
              a(SZ, f_n2, n_groups), b(SZ, f_n2, n_groups), &
              c(SZ, f_n2, n_groups), coeffs(3, n_label))
    call fill_random(g, size(g), 61)
    call fill_random(a, size(a), 67)
    call fill_random(b, size(b), 71)
    call fill_random(c, size(c), 73)
    call fill_random(coeffs, size(coeffs), 79)
    ! Runs of four points along x, labels 0 to n_label + 1
    do k = 1, n_groups
      do j = 1, f_n2
        do i = 1, SZ
          label(i, j, k) = real(mod((j - 1)/4 + i + k, n_label + 2), dp)
        end do
      end do
    end do
    ! Rounding and range cases, each at its own x (7, 11, ..., 19, chosen
    ! only to be distinct and inside nx) so none overwrites another
    label(1:SZ:5, 7, :) = 1.5_dp
    label(2:SZ:7, 11, :) = -0.5_dp
    label(3:SZ:9, 13, :) = n_label + 0.5_dp
    label(:, 17, 3) = 2.4999_dp
    label(4:SZ:6, 19, :) = -1.5_dp
    call poison_padding(g); call poison_padding(a)
    call poison_padding(b); call poison_padding(c)
    allocate (g_d, source=g); allocate (label_d, source=label)
    allocate (a_d, source=a); allocate (b_d, source=b)
    allocate (c_d, source=c); allocate (coeffs_d, source=coeffs)
    allocate (sref_d(3, n_label), snew_d(3, n_label))

    sref_d = 0._dp; snew_d = 0._dp
    call legacy_labelled_sums<<<line_grid(), SZ>>>( & !&
      sref_d, g_d, label_d, a_d, b_d, c_d, n_label, nx, n_i_pad, ny)
    call check_cuda(x3d2_cuda_labelled_sums(snew_d, g_d, label_d, a_d, b_d, &
                                            c_d, f_n2, n_label, nx, nz, &
                                            n_i_pad, ny), &
                    'x3d2_cuda_labelled_sums')
    call compare('sources: labelled_sums', sref_d, snew_d, 3*n_label, tol)

    allocate (ref_d, source=a); allocate (new_d, source=a)
    allocate (refb_d, source=b); allocate (newb_d, source=b)
    allocate (refc_d, source=c); allocate (newc_d, source=c)
    call legacy_labelled_axpy<<<line_grid(), SZ>>>( & !&
      coeffs_d, g_d, label_d, ref_d, refb_d, refc_d, n_label, nx, &
      n_i_pad, ny)
    call check_cuda(x3d2_cuda_labelled_axpy(coeffs_d, g_d, label_d, new_d, &
                                            newb_d, newc_d, f_n2, n_label, &
                                            nx, nz, n_i_pad, ny), &
                    'x3d2_cuda_labelled_axpy')
    call compare('sources: labelled_axpy a', ref_d, new_d, size(a))
    call compare('sources: labelled_axpy b', refb_d, newb_d, size(b))
    call compare('sources: labelled_axpy c', refc_d, newc_d, size(c))
  end subroutine labelled_cases

  subroutine point_cases(grid)
    type(grid_t), intent(in) :: grid

    real(dp), allocatable :: a(:, :, :), b(:, :, :), c(:, :, :), &
                             points(:, :), r(:, :)
    real(dp), device, allocatable :: a_d(:, :, :), b_d(:, :, :), &
                                     c_d(:, :, :), points_d(:, :), &
                                     vref_d(:, :), vnew_d(:, :)
    integer :: dir, p, periodic(3)
    character(:), allocatable :: tag

    tag = 'sources: '//trim(grid%name)//': '
    periodic = merge(1, 0, grid%periodic)

    allocate (a(SZ, f_n2, n_groups), b(SZ, f_n2, n_groups), &
              c(SZ, f_n2, n_groups))
    call fill_random(a, size(a), 83)
    call fill_random(b, size(b), 89)
    call fill_random(c, size(c), 97)
    call poison_padding(a); call poison_padding(b); call poison_padding(c)
    allocate (a_d, source=a); allocate (b_d, source=b)
    allocate (c_d, source=c)

    ! Points across the whole domain and two cells beyond it
    allocate (points(3, n_points), r(3, n_points))
    call fill_random(r, size(r), 101)
    do p = 1, n_points
      do dir = 1, 3
        points(dir, p) = (0.5_dp*(r(dir, p) + 1._dp)*(grid%gdims(dir) + 4) &
                          - 2._dp)*d(dir)
      end do
    end do
    ! and every snap_stride-th exactly on a grid point, where the weights
    ! are 0 and 1 (any stride would do; 17 spreads them over the domain)
    do p = 1, n_points, snap_stride
      points(:, p) = d*nint(points(:, p)/d)
    end do
    allocate (points_d, source=points)
    allocate (vref_d(3, n_points), vnew_d(3, n_points))
    vref_d = junk; vnew_d = junk

    call legacy_sample_points<<<(n_points - 1)/64 + 1, 64>>>( & !&
      vref_d, points_d, a_d, b_d, c_d, n_points, d(1), d(2), d(3), &
      nx, ny, nz, grid%gdims(1), grid%gdims(2), grid%gdims(3), &
      grid%offset(1), grid%offset(2), grid%offset(3), grid%periodic(1), &
      grid%periodic(2), grid%periodic(3), n_i_pad)
    call check_cuda(x3d2_cuda_sample_points(vnew_d, points_d, a_d, b_d, c_d, &
                                            f_n2, n_points, d, &
                                            [nx, ny, nz], grid%gdims, &
                                            grid%offset, periodic, n_i_pad), &
                    'x3d2_cuda_sample_points')
    call compare(tag//'sample_points', vref_d, vnew_d, 3*n_points)

    ! Four sources at least 2*r_cut apart in x (also across the periodic
    ! x boundary of the first grid), one near the y edge of the inner rank
    call gaussian_case(tag//'separate gaussian_sources', grid, a, b, c, &
                       reshape([0.05_dp, 0.3_dp, 0.5_dp, &
                                1.0_dp, 1.5_dp, 0.45_dp, &
                                1.9_dp, 2.9_dp, 0.55_dp, &
                                2.8_dp, 2.0_dp, 0.6_dp], [3, 4]), &
                       0.3_dp)
    ! Eight overlapping sources
    call fill_random(r(:, 1:8), 24, 103)
    do p = 1, 8
      r(:, p) = [1.8_dp, 1.4_dp, 0.5_dp] + 0.1_dp*r(:, p)
    end do
    call gaussian_case(tag//'overlapping gaussian_sources', grid, a, b, c, &
                       r(:, 1:8), 0.3_dp)
  end subroutine point_cases

  subroutine gaussian_case(name, grid, a, b, c, points, r_cut)
    character(*), intent(in) :: name
    type(grid_t), intent(in) :: grid
    real(dp), intent(in) :: a(:, :, :), b(:, :, :), c(:, :, :), &
                            points(:, :), r_cut

    real(dp), allocatable :: src(:, :)
    integer, allocatable :: box(:, :)
    real(dp), device, allocatable :: src_d(:, :), ref_d(:, :, :), &
                                     new_d(:, :, :), refb_d(:, :, :), &
                                     newb_d(:, :, :), refc_d(:, :, :), &
                                     newc_d(:, :, :)
    integer, device, allocatable :: box_d(:, :)
    integer :: n, s, dir, nz_box
    real(dp) :: eps, tol

    n = size(points, 2)
    eps = 0.5_dp*r_cut
    allocate (src(6, n), box(6, n))
    src(1:3, :) = points
    call fill_random(src(4:6, :), 3*n, 107)
    ! As source_index_boxes
    do s = 1, n
      do dir = 1, 3
        box(dir, s) = ceiling((points(dir, s) - r_cut)/d(dir))
        box(dir + 3, s) = floor((points(dir, s) + r_cut)/d(dir))
        if (.not. grid%periodic(dir)) then
          box(dir, s) = max(box(dir, s), 0)
          box(dir + 3, s) = min(box(dir + 3, s), grid%gdims(dir) - 1)
        end if
      end do
    end do
    nz_box = maxval(box(6, :) - box(3, :) + 1)
    allocate (src_d, source=src); allocate (box_d, source=box)
    allocate (ref_d, source=a); allocate (new_d, source=a)
    allocate (refb_d, source=b); allocate (newb_d, source=b)
    allocate (refc_d, source=c); allocate (newc_d, source=c)

    call legacy_add_gaussian_sources<<<dim3(n, nz_box, 1), 64>>>( & !&
      ref_d, refb_d, refc_d, src_d, box_d, n, 1._dp/eps**2, r_cut**2, &
      d(1), d(2), d(3), nx, ny, nz, grid%gdims(1), grid%gdims(2), &
      grid%gdims(3), grid%offset(1), grid%offset(2), grid%offset(3), &
      grid%periodic(1), grid%periodic(2), grid%periodic(3), n_i_pad)
    call check_cuda(x3d2_cuda_add_gaussian_sources( &
                    new_d, newb_d, newc_d, f_n2, src_d, box_d, n, nz_box, &
                    1._dp/eps**2, r_cut**2, d, [nx, ny, nz], grid%gdims, &
                    grid%offset, merge(1, 0, grid%periodic), n_i_pad), &
                    'x3d2_cuda_add_gaussian_sources')
    if (index(name, 'overlapping') > 0) then
      ! The increments, so the tolerance scales with the sources rather
      ! than the junk in the padding (where both increments are 0)
      tol = 1.e4_dp*epsilon(1._dp)
      call increment(ref_d, a); call increment(new_d, a)
      call increment(refb_d, b); call increment(newb_d, b)
      call increment(refc_d, c); call increment(newc_d, c)
      call compare(name//' a', ref_d, new_d, size(a), tol)
      call compare(name//' b', refb_d, newb_d, size(b), tol)
      call compare(name//' c', refc_d, newc_d, size(c), tol)
    else
      call compare(name//' a', ref_d, new_d, size(a))
      call compare(name//' b', refb_d, newb_d, size(b))
      call compare(name//' c', refc_d, newc_d, size(c))
    end if
  end subroutine gaussian_case

  subroutine increment(f_d, f0)
    !! f_d = f_d - f0
    real(dp), device, intent(inout) :: f_d(:, :, :)
    real(dp), intent(in) :: f0(:, :, :)

    real(dp), allocatable :: f(:, :, :)

    f = f_d
    f_d = f - f0
  end subroutine increment

  function line_grid() result(grid)
    type(dim3) :: grid

    grid = dim3(nz, (ny - 1)/SZ + 1, 1)
  end function line_grid

  subroutine poison_padding(f)
    !! junk outside the real (nx, ny, nz) points of a DIR_X field
    real(dp), intent(inout) :: f(:, :, :)

    integer :: k, kz, ky

    f(:, nx + 1:, :) = junk
    do k = 1, n_groups
      kz = mod(k - 1, n_i_pad) + 1
      ky = (k - 1)/n_i_pad
      if (kz > nz) f(:, :, k) = junk
      if (ky == 1) f(ny - SZ + 1:, :, k) = junk
    end do
  end subroutine poison_padding

end module m_cuda_ab_sources
