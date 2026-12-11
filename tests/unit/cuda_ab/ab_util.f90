module m_cuda_ab_util
  !! Helpers for the A/B harness that compares the legacy CUDA Fortran
  !! kernels with their CUDA C++ ports on identical device inputs.
  !!
  !! Deterministic kernels are compared bit for bit in every build; a
  !! difference fails unless the case allows it, and then only with FMA
  !! contraction off (X3D2_AB_NO_FMAD: Debug, or X3D2_CUDA_NOFMA), where
  !! nvfortran reassociates some sums that nvcc does not. Kernels that
  !! reduce with atomics are compared against a relative tolerance instead.
  use cudafor
  use iso_fortran_env, only: int32, int64, output_unit
  use ieee_arithmetic, only: ieee_is_nan

  use m_common, only: dp, sp

  implicit none

  private
  public :: fill_random, fill_int_random, compare, compare_int, compare_sp, &
            ab_summary, ab_fail, ab_check

  integer :: n_cases = 0, n_fail = 0

  interface compare
    module procedure compare_real
  end interface compare

contains

  subroutine fill_random(a, n, seed, specials)
    !! Uniform values in [-1, 1) with, optionally, a sprinkling of -0.0,
    !! subnormals and large magnitudes. A fixed seed keeps runs repeatable.
    real(dp), intent(out) :: a(*)
    integer, intent(in) :: n, seed
    logical, intent(in), optional :: specials

    integer :: i, put(64), m
    real(dp) :: r

    call random_seed(size=m)
    put(1:m) = [(seed + 37*i, i=1, m)]
    call random_seed(put=put(1:m))
    do i = 1, n
      call random_number(r)
      a(i) = 2._dp*r - 1._dp
    end do
    if (present(specials)) then
      if (specials) then
        do i = 1, n, 97
          a(i) = -0._dp
        end do
        do i = 13, n, 101
          a(i) = tiny(1._dp)*0.375_dp
        end do
        do i = 29, n, 103
          a(i) = -tiny(1._dp)*0.625_dp
        end do
        do i = 41, n, 107
          a(i) = a(i)*1.e10_dp
        end do
      end if
    end if
  end subroutine fill_random

  subroutine fill_int_random(a, n, seed, lo, hi)
    integer, intent(out) :: a(*)
    integer, intent(in) :: n, seed, lo, hi

    real(dp) :: r(n)

    call fill_random(r, n, seed)
    a(1:n) = lo + int((0.5_dp*r + 0.5_dp)*(hi - lo + 1))
    a(1:n) = min(a(1:n), hi)
  end subroutine fill_int_random

  pure integer(int64) function ordered(x) result(o)
    !! Map the bits of x to an integer that orders like x, so the distance
    !! between two mapped values is their distance in ulp.
    real(dp), intent(in) :: x

    if (storage_size(x) == 64) then
      o = transfer(x, 0_int64)
      if (o < 0) o = -huge(o) - 1_int64 - o
    else
      o = int(transfer(x, 0_int32), int64)
      if (o < 0) o = -int(huge(0_int32), int64) - 1_int64 - o
    end if
  end function ordered

  pure integer(int64) function ulp_distance(x, y) result(d)
    !! |ordered(x) - ordered(y)|, saturated at huge: across zero the
    !! difference can exceed the int64 range (2.0 and -2.0 are 2**63 apart
    !! in double precision).
    real(dp), intent(in) :: x, y
    integer(int64) :: a, b

    a = ordered(x)
    b = ordered(y)
    if ((a >= 0) .eqv. (b >= 0)) then
      d = abs(a - b)
    else if (abs(a) > huge(d) - abs(b)) then
      d = huge(d)
    else
      d = abs(a) + abs(b)
    end if
  end function ulp_distance

  pure logical function same_bits(x, y)
    !! Bitwise equality, except that any two NaNs match: IEEE 754 leaves
    !! the sign of a NaN result unspecified, and nvfortran adds NaNs in
    !! either operand order within one kernel, so the C++ port cannot be
    !! held to the same NaN signs. A NaN where the other has a number
    !! still differs.
    real(dp), intent(in) :: x, y

    if (ieee_is_nan(x) .and. ieee_is_nan(y)) then
      same_bits = .true.
    else if (storage_size(x) == 64) then
      same_bits = transfer(x, 0_int64) == transfer(y, 0_int64)
    else
      same_bits = transfer(x, 0_int32) == transfer(y, 0_int32)
    end if
  end function same_bits

  subroutine compare_real(name, ref_d, new_d, n, tol, nofma_ulp)
    !! Compare n values of the legacy (ref_d) and C++ (new_d) outputs.
    !! Without tol the comparison is bitwise; with tol it is relative to the
    !! largest magnitude of the reference. Zeros of opposite sign fail
    !! either way. nofma_ulp lets a case differ by that many ulp in the
    !! X3D2_AB_NO_FMAD builds, for a kernel whose sum nvfortran reassociates
    !! when it does not contract into FMAs; the caller says why.
    character(*), intent(in) :: name
    real(dp), device, intent(in) :: ref_d(*), new_d(*)
    integer, intent(in) :: n
    real(dp), intent(in), optional :: tol
    integer, intent(in), optional :: nofma_ulp

    real(dp), allocatable :: ref(:), new(:)
    integer :: i, n_diff, n_zero_sign
    integer(int64) :: ulp, max_ulp
    real(dp) :: scale, rel
    logical :: ok

    allocate (ref(n), new(n))
    ref = ref_d(1:n)
    new = new_d(1:n)
    n_cases = n_cases + 1

    if (present(tol)) then
      scale = max(maxval(abs(ref)), tiny(1._dp))
      rel = maxval(abs(ref - new))/scale
      n_zero_sign = count(ref == 0 .and. new == 0 .and. &
                          (sign(1._dp, ref) /= sign(1._dp, new)))
      ok = rel <= tol .and. all(ieee_same_class(ref, new)) &
           .and. n_zero_sign == 0
      write (output_unit, '(a, a, a, es10.3, a, es10.3, a)') 'AB ', name, &
        ': TOLERANCE rel=', rel, ' (tol ', tol, ')'
      if (n_zero_sign > 0) &
        write (output_unit, '(a, a, a, i0, a)') 'AB ', name, ': ', &
        n_zero_sign, ' zeros of opposite sign'
      if (.not. ok) call ab_fail(name)
      return
    end if

    n_diff = 0
    n_zero_sign = 0
    max_ulp = 0
    do i = 1, n
      if (same_bits(ref(i), new(i))) cycle
      n_diff = n_diff + 1
      if (ref(i) /= ref(i) .or. new(i) /= new(i)) then
        max_ulp = huge(max_ulp)
      else
        ulp = ulp_distance(ref(i), new(i))
        if (ulp == 0) then
          ! +0.0 against -0.0: FMA contraction rounds a zero result to +0
          ! either way, so this is a logic difference, such as a branch
          ! that multiplies by zero where the other writes 0
          ulp = 1
          n_zero_sign = n_zero_sign + 1
        end if
        max_ulp = max(max_ulp, ulp)
      end if
    end do

    if (n_diff == 0) then
      write (output_unit, '(a, a, a, i0, a)') 'AB ', name, ': IDENTICAL (', &
        n, ' values)'
      return
    end if
    write (output_unit, '(a, a, a, i0, a, i0, a, i0, a)') 'AB ', name, &
      ': MAXULP ', max_ulp, ' (', n_diff, ' of ', n, ' values differ)'
    if (n_zero_sign > 0) then
      write (output_unit, '(a, a, a, i0, a)') 'AB ', name, ': ', &
        n_zero_sign, ' zeros of opposite sign'
      call ab_fail(name)
      return
    end if
#ifdef X3D2_AB_NO_FMAD
    if (present(nofma_ulp)) then
      if (max_ulp <= nofma_ulp) return
    end if
#endif
    call ab_fail(name)
  end subroutine compare_real

  elemental logical function ieee_same_class(x, y)
    !! Both finite, or both not: a tolerance must not hide a NaN.
    real(dp), intent(in) :: x, y

    ieee_same_class = (x == x .and. abs(x) <= huge(x)) .eqv. &
                      (y == y .and. abs(y) <= huge(y))
  end function ieee_same_class

  subroutine compare_sp(name, ref_d, new_d, n)
    !! Bitwise comparison of n single precision values, for the kernels
    !! that convert their output to single precision in any build.
    character(*), intent(in) :: name
    real(sp), device, intent(in) :: ref_d(*), new_d(*)
    integer, intent(in) :: n

    real(sp), allocatable :: ref(:), new(:)
    integer :: n_diff

    allocate (ref(n), new(n))
    ref = ref_d(1:n)
    new = new_d(1:n)
    n_cases = n_cases + 1
    n_diff = count(transfer(ref, 0_int32, n) /= transfer(new, 0_int32, n))
    if (n_diff == 0) then
      write (output_unit, '(a, a, a, i0, a)') 'AB ', name, ': IDENTICAL (', &
        n, ' values)'
    else
      write (output_unit, '(a, a, a, i0, a, i0, a)') 'AB ', name, ': ', &
        n_diff, ' of ', n, ' values differ'
      call ab_fail(name)
    end if
  end subroutine compare_sp

  subroutine compare_int(name, ref_d, new_d, n)
    character(*), intent(in) :: name
    integer, device, intent(in) :: ref_d(*), new_d(*)
    integer, intent(in) :: n

    integer, allocatable :: ref(:), new(:)

    allocate (ref(n), new(n))
    ref = ref_d(1:n)
    new = new_d(1:n)
    n_cases = n_cases + 1
    if (all(ref == new)) then
      write (output_unit, '(a, a, a, i0, a)') 'AB ', name, ': IDENTICAL (', &
        n, ' values)'
    else
      write (output_unit, '(a, a, a, i0, a, i0, a)') 'AB ', name, ': ', &
        count(ref /= new), ' of ', n, ' integers differ'
      call ab_fail(name)
    end if
  end subroutine compare_int

  subroutine ab_check(name, condition)
    character(*), intent(in) :: name
    logical, intent(in) :: condition

    n_cases = n_cases + 1
    if (condition) then
      write (output_unit, '(a, a, a)') 'AB ', name, ': OK'
    else
      call ab_fail(name)
    end if
  end subroutine ab_check

  subroutine ab_fail(name)
    character(*), intent(in) :: name

    n_fail = n_fail + 1
    write (output_unit, '(a, a)') 'AB FAILED: ', name
  end subroutine ab_fail

  subroutine ab_summary()
    write (output_unit, '(a, i0, a, i0, a)') 'AB summary: ', n_cases, &
      ' comparisons, ', n_fail, ' failed'
    if (n_fail > 0) error stop 1
  end subroutine ab_summary

end module m_cuda_ab_util
