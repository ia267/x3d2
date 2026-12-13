module m_cuda_ab_reductions
  !! A/B cases for the reduction kernels (kernels/reductions.cu).
  !!
  !! The field is (SZ, f_n2, 2*n_i_pad): two blocks of lines in j, the
  !! second only partly real (n_j = SZ + 7), and n_i of n_i_pad groups per
  !! block real. Everything outside the real lines holds large values, so a
  !! kernel that reads a padded lane or group shows up in the result.
  !!
  !! Sums use atomics, so their order and last bits vary; they are compared
  !! with a relative tolerance. Maxima, the per-line partial sums of
  !! vector_norm_squared and field_plane_sums are order-independent and
  !! compared bit for bit.
  use cudafor
  use ieee_arithmetic, only: ieee_value, ieee_quiet_nan

  use m_common, only: dp
  use m_cuda_common, only: SZ
  use m_cuda_errors, only: check_cuda
  use m_cuda_kernels_reductions, only: x3d2_cuda_scalar_product, &
                                       x3d2_cuda_vector_norm_squared, &
                                       x3d2_cuda_field_max_sum, &
                                       x3d2_cuda_volume_integral, &
                                       x3d2_cuda_slice_max_sum, &
                                       x3d2_cuda_x_slice_weighted_sum, &
                                       x3d2_cuda_field_plane_sums
  use m_legacy_cuda_kernels_fieldops, only: &
    legacy_scalar_product => scalar_product, &
    legacy_vector_norm_squared => vector_norm_squared, &
    legacy_field_max_sum => field_max_sum, &
    legacy_volume_integral => volume_integral, &
    legacy_slice_max_sum => slice_max_sum_kernel, &
    legacy_x_slice_weighted_sum => x_slice_weighted_sum_kernel, &
    legacy_field_plane_partial_sums => field_plane_partial_sums, &
    legacy_field_plane_sums_reduce => field_plane_sums_reduce
  use m_cuda_ab_util, only: fill_random, compare

  implicit none

  private
  public :: ab_reductions

  integer, parameter :: n = 37, f_n2 = n + 3, n_i = 5, n_i_pad = 6, &
                        n_j = SZ + 7, n_groups = 2*n_i_pad, i_slice = 11
  real(dp), parameter :: junk = 1.e6_dp

contains

  subroutine ab_reductions()
    real(dp), allocatable :: f(:, :, :), g(:, :, :), h(:, :, :), w(:), wz(:)
    real(dp), device, allocatable :: f_d(:, :, :), g_d(:, :, :), &
                                     h_d(:, :, :), w_d(:), wz_d(:), &
                                     ref_d(:), new_d(:), part_d(:, :), &
                                     ref_p(:, :), new_p(:, :)
    real(dp) :: tol

    tol = 1.e4_dp*epsilon(1._dp)

    allocate (f(SZ, f_n2, n_groups), g(SZ, f_n2, n_groups), &
              h(SZ, f_n2, n_groups), w(n_j), wz(n_i))
    call fill_random(f, size(f), 41)
    call fill_random(g, size(g), 43)
    call fill_random(h, size(h), 47)
    call fill_random(w, size(w), 53)
    call fill_random(wz, size(wz), 59)
    call poison_padding(f); call poison_padding(g); call poison_padding(h)
    allocate (f_d, source=f); allocate (g_d, source=g)
    allocate (h_d, source=h)
    allocate (w_d, source=w); allocate (wz_d, source=wz)
    allocate (ref_d(n_j), new_d(n_j), part_d(n_j, n_i_pad))
    allocate (ref_p(((n_j - 1)/SZ + 1)*SZ, n_i), &
              new_p(((n_j - 1)/SZ + 1)*SZ, n_i))

    ref_d = 0._dp; new_d = 0._dp
    call legacy_scalar_product<<<grid(), SZ>>>(ref_d(1), f_d, g_d, & !&
                                               n, n_i_pad, n_j)
    call check_cuda(x3d2_cuda_scalar_product(new_d(1), f_d, g_d, f_n2, n, &
                                             n_i, n_i_pad, n_j), &
                    'x3d2_cuda_scalar_product')
    call compare('reductions: scalar_product', ref_d, new_d, 1, tol)

    ! One partial sum per line slot, 0 past the last line: no atomics
    ref_p = junk; new_p = junk
    call legacy_vector_norm_squared<<<grid(), SZ>>>( & !&
      ref_p, f_d, g_d, h_d, n, n_i_pad, n_j)
    call check_cuda(x3d2_cuda_vector_norm_squared(new_p, f_d, g_d, h_d, &
                                                  f_n2, n, n_i, n_i_pad, &
                                                  n_j), &
                    'x3d2_cuda_vector_norm_squared')
    call compare('reductions: vector_norm_squared', ref_p, new_p, &
                 size(ref_p))

    ref_d = 0._dp; new_d = 0._dp
    call legacy_volume_integral<<<grid(), SZ>>>(ref_d(1), f_d, & !&
                                                n, n_i_pad, n_j)
    call check_cuda(x3d2_cuda_volume_integral(new_d(1), f_d, f_n2, n, n_i, &
                                              n_i_pad, n_j), &
                    'x3d2_cuda_volume_integral')
    call compare('reductions: volume_integral', ref_d, new_d, 1, tol)

    call max_sum_cases('', f_d)

    ref_d = 0._dp; new_d = 0._dp
    call legacy_x_slice_weighted_sum<<<grid(), SZ>>>( & !&
      ref_d(1), f_d, w_d, wz_d, i_slice, n_i_pad, n_j)
    call check_cuda(x3d2_cuda_x_slice_weighted_sum(new_d(1), f_d, f_n2, w_d, &
                                                   wz_d, i_slice, n_i, &
                                                   n_i_pad, n_j), &
                    'x3d2_cuda_x_slice_weighted_sum')
    call compare('reductions: x_slice_weighted_sum', ref_d, new_d, 1, tol)

    ! field_plane_sums over the n_i_pad groups of each line block as z
    ref_d = junk; new_d = junk
    call legacy_field_plane_partial_sums<<<dim3(2, n_i_pad, 1), SZ>>>( & !&
      part_d, f_d, n, n_j, n_i_pad)
    call legacy_field_plane_sums_reduce<<<1, 64>>>( & !&
      ref_d, part_d, n_j, n_i_pad)
    part_d = junk
    call check_cuda(x3d2_cuda_field_plane_sums(new_d, part_d, f_d, f_n2, n, &
                                               n_j, n_i_pad), &
                    'x3d2_cuda_field_plane_sums')
    call compare('reductions: field_plane_sums', ref_d, new_d, n_j)

    ! A NaN in a real line: the maxima must treat it as the legacy does
    f(3, 5, 2) = ieee_value(1._dp, ieee_quiet_nan)
    f(4, i_slice, 2) = ieee_value(1._dp, ieee_quiet_nan)
    f_d = f
    call max_sum_cases(' with NaN', f_d, max_only=.true.)

  end subroutine ab_reductions

  subroutine max_sum_cases(tag, f_d, max_only)
    !! field_max_sum and slice_max_sum: the maxima bitwise, the sums with
    !! a tolerance unless max_only.
    character(*), intent(in) :: tag
    real(dp), device, intent(in) :: f_d(:, :, :)
    logical, intent(in), optional :: max_only

    real(dp), device, allocatable :: ref_d(:), new_d(:)
    real(dp) :: tol
    logical :: sums

    tol = 1.e4_dp*epsilon(1._dp)
    sums = .true.
    if (present(max_only)) sums = .not. max_only
    allocate (ref_d(2), new_d(2))

    ref_d = 0._dp; new_d = 0._dp
    call legacy_field_max_sum<<<grid(), SZ>>>(ref_d(1), ref_d(2), f_d, & !&
                                              n, n_i_pad, n_j)
    call check_cuda(x3d2_cuda_field_max_sum(new_d(1), new_d(2), f_d, f_n2, &
                                            n, n_i, n_i_pad, n_j), &
                    'x3d2_cuda_field_max_sum')
    call compare('reductions: field_max_sum max'//tag, ref_d, new_d, 1)
    if (sums) call compare('reductions: field_max_sum sum'//tag, &
                           ref_d(2:2), new_d(2:2), 1, tol)

    ref_d(1) = -huge(1._dp); ref_d(2) = 0._dp
    new_d(1) = -huge(1._dp); new_d(2) = 0._dp
    call legacy_slice_max_sum<<<grid(), SZ>>>(ref_d(1), ref_d(2), f_d, & !&
                                              i_slice, n_i_pad, n_j)
    call check_cuda(x3d2_cuda_slice_max_sum(new_d(1), new_d(2), f_d, f_n2, &
                                            i_slice, n_i, n_i_pad, n_j), &
                    'x3d2_cuda_slice_max_sum')
    call compare('reductions: slice_max_sum max'//tag, ref_d, new_d, 1)
    if (sums) call compare('reductions: slice_max_sum sum'//tag, &
                           ref_d(2:2), new_d(2:2), 1, tol)
  end subroutine max_sum_cases

  type(dim3) function grid()
    grid = dim3(n_i, (n_j - 1)/SZ + 1, 1)
  end function grid

  subroutine poison_padding(a)
    !! Large values outside the real lines and groups, and in j > n.
    real(dp), intent(inout) :: a(:, :, :)
    integer :: i, b

    a(:, n + 1:, :) = junk
    do b = 1, n_groups
      if (mod(b - 1, n_i_pad) + 1 > n_i) a(:, :, b) = junk
      if (b > n_i_pad) then
        do i = 1, SZ
          if (i + SZ > n_j) a(i, :, b) = junk
        end do
      end if
    end do
  end subroutine poison_padding

end module m_cuda_ab_reductions
