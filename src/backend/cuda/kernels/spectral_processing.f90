module m_cuda_spectral
  use cudafor

  use m_common, only: dp

  implicit none

  ! Threshold below which a spectral coefficient is treated as zero. Must
  ! scale with the working precision: single-precision roundoff leaves
  ! ~1e-13 noise in wave numbers that should vanish (e.g. Nyquist modes),
  ! and dividing by that noise corrupts the pressure field.
  real(dp), parameter :: eps_wave = epsilon(1._dp)

contains

  ! ------------------------------------------------------------------
  ! SHARED POINTWISE TRANSFORMS
  !
  ! The paired split of one mode against its mirror, used by the 110
  ! x mirror kernels. The 000, 010 and 100 kernels now live in
  ! spectral.cu.
  ! ------------------------------------------------------------------

  attributes(device) function pair_fw(own, partner, i2, a2, b2) result(res)
    !! Forward paired split of one dim2 mode against its mirror. The rule
    !! is symmetric, so the partner entry is pair_fw(partner, own, i2_rev).
    implicit none

    complex(dp), intent(in) :: own, partner
    integer, intent(in) :: i2
    real(dp), intent(in) :: a2(*), b2(*)
    complex(dp) :: res

    real(dp) :: l_r, l_c, r_r, r_c

    l_r = real(own, kind=dp)
    l_c = aimag(own)
    r_r = real(partner, kind=dp)
    r_c = aimag(partner)

    res = 0.5_dp*cmplx( & !&
      l_r*b2(i2) + l_c*a2(i2) + r_r*b2(i2) - r_c*a2(i2), &
      -l_r*a2(i2) + l_c*b2(i2) + r_r*a2(i2) + r_c*b2(i2), kind=dp &
      )

  end function pair_fw

  attributes(device) function pair_bw(own, partner, i2, a2, b2) result(res)
    !! Backward counterpart of pair_fw, symmetric in the same way.
    implicit none

    complex(dp), intent(in) :: own, partner
    integer, intent(in) :: i2
    real(dp), intent(in) :: a2(*), b2(*)
    complex(dp) :: res

    real(dp) :: l_r, l_c, r_r, r_c

    l_r = real(own, kind=dp)
    l_c = aimag(own)
    r_r = real(partner, kind=dp)
    r_c = aimag(partner)

    res = cmplx( & !&
      l_r*b2(i2) - l_c*a2(i2) + r_r*a2(i2) + r_c*b2(i2), &
      l_r*a2(i2) + l_c*b2(i2) - r_r*b2(i2) + r_c*a2(i2), kind=dp &
      )

  end function pair_bw

! ------------------------------------------------------------------
  ! 110 SPECTRAL KERNELS (7 separate launches)
  !
  ! Spectral array layout: (nz/2+1, nx, ny) — Z R2C in dim1
  ! Thread layout:
  !   i = threadIdx → X (dim2, up to nx)
  !   k = blockIdx%y → Y (dim3, up to ny)
  !   serial loop j → Z R2C modes (dim1, nz/2+1)
  !
  ! Launch config for all:
  !   blocks = dim3((nx-1)/tsize+1, ny, 1)
  !   threads = dim3(min(nx, tsize), 1, 1)
  !
  ! Arguments use PHYSICAL names (nx,ny,nz) not spectral-dim names,
  ! to avoid confusion with the transposed layout.
  ! ------------------------------------------------------------------

  attributes(global) subroutine process_spectral_110_norm_z( &
    div_u, nz_h, nx, ny, nz, nx_glob, ny_glob, az, bz &
    )
    !! Step 1 (forward): normalise + Z periodic post-process
    !! Z is dim1 (serial j loop), periodic R2C — no sign flip needed
    !! since j only goes to nz/2+1.
    !! nx, ny are the local loop bounds (equal to nx_glob, ny_glob on a
    !! single rank); the normalisation divisor always needs the globals.
    implicit none

    complex(dp), device, intent(inout), dimension(:, :, :) :: div_u ! (nz/2+1, nx, ny)
    real(dp), device, intent(in), dimension(:) :: az, bz
    integer, value, intent(in) :: nz_h  ! nz/2+1
    integer, value, intent(in) :: nx, ny, nz
    integer, value, intent(in) :: nx_glob, ny_glob

    integer :: i, j, k
    real(dp) :: tmp_r, tmp_c, div_r, div_c

    i = threadIdx%x + (blockIdx%x - 1)*blockDim%x  ! X index
    k = blockIdx%y                                   ! Y index

    if (i <= nx .and. k <= ny) then
      do j = 1, nz_h
        div_r = real(div_u(j, i, k), kind=dp)/nx_glob/ny_glob/nz
        div_c = aimag(div_u(j, i, k))/nx_glob/ny_glob/nz

        ! Z periodic post-process (forward)
        tmp_r = div_r
        tmp_c = div_c
        div_r = tmp_r*bz(j) + tmp_c*az(j)
        div_c = tmp_c*bz(j) - tmp_r*az(j)
        ! No sign flip: j <= nz/2+1 always, so j > nz/2+1 is never true

        div_u(j, i, k) = cmplx(div_r, div_c, kind=dp)
      end do
    end if

  end subroutine process_spectral_110_norm_z

  attributes(global) subroutine process_spectral_110_x_pair_fw( &
    div_u, nz_h, nx, ny, x_sp_st, ax, bx &
    )
    !! Step 2 (forward): X paired even/odd split
    !! X is dim2 (thread i). Only i in [2, nx/2+1] executes.
    !! Writes to i and nx-i+2. Race-free (pair doesn't enter).
    implicit none

    complex(dp), device, intent(inout), dimension(:, :, :) :: div_u ! (nz/2+1, nx, ny)
    real(dp), device, intent(in), dimension(:) :: ax, bx
    integer, value, intent(in) :: nz_h, nx, ny
    integer, value, intent(in) :: x_sp_st

    integer :: i, j, k, ix, ix_pair
    real(dp) :: l_r, l_c, r_r, r_c

    i = threadIdx%x + (blockIdx%x - 1)*blockDim%x  ! X index
    k = blockIdx%y                                   ! Y index
    ! Note: when i == nx/2+1 (even nx), ix_pair == i (Nyquist self-pair).
    ! Both writes produce the same result, second is a harmless overwrite.
    if (i >= 2 .and. i <= nx/2 + 1 .and. k <= ny) then
      ix = i + x_sp_st
      ix_pair = nx - i + 2
      do j = 1, nz_h
        l_r = real(div_u(j, i, k), kind=dp)
        l_c = aimag(div_u(j, i, k))
        r_r = real(div_u(j, ix_pair, k), kind=dp)
        r_c = aimag(div_u(j, ix_pair, k))

        div_u(j, i, k) = 0.5_dp*cmplx( & !&
          l_r*bx(ix) + l_c*ax(ix) + r_r*bx(ix) - r_c*ax(ix), &
          -l_r*ax(ix) + l_c*bx(ix) + r_r*ax(ix) + r_c*bx(ix), kind=dp &
          )
        div_u(j, ix_pair, k) = 0.5_dp*cmplx( & !&
          r_r*bx(ix_pair + x_sp_st) + r_c*ax(ix_pair + x_sp_st) &
            + l_r*bx(ix_pair + x_sp_st) - l_c*ax(ix_pair + x_sp_st), &
          -r_r*ax(ix_pair + x_sp_st) + r_c*bx(ix_pair + x_sp_st) &
            + l_r*ax(ix_pair + x_sp_st) + l_c*bx(ix_pair + x_sp_st), &
          kind=dp &
          )
      end do
    end if

  end subroutine process_spectral_110_x_pair_fw

  attributes(global) subroutine process_spectral_110_y_pair_fw( &
    div_u, nz_h, nx, ny, y_sp_st, ay, by &
    )
    !! Step 3 (forward): Y paired even/odd split
    !! Y is dim3 (blockIdx%y = k). Only k in [2, ny/2+1] executes.
    !! Writes to k and ny-k+2. Race-free (pair block doesn't enter).
    implicit none

    complex(dp), device, intent(inout), dimension(:, :, :) :: div_u ! (nz/2+1, nx, ny)
    real(dp), device, intent(in), dimension(:) :: ay, by
    integer, value, intent(in) :: nz_h, nx, ny
    integer, value, intent(in) :: y_sp_st

    integer :: i, j, k, iy, iy_pair
    real(dp) :: l_r, l_c, r_r, r_c

    i = threadIdx%x + (blockIdx%x - 1)*blockDim%x  ! X index
    k = blockIdx%y                                   ! Y index

    if (i <= nx .and. k >= 2 .and. k <= ny/2 + 1) then
      iy = k + y_sp_st
      iy_pair = ny - k + 2
      do j = 1, nz_h
        l_r = real(div_u(j, i, k), kind=dp)
        l_c = aimag(div_u(j, i, k))
        r_r = real(div_u(j, i, iy_pair), kind=dp)
        r_c = aimag(div_u(j, i, iy_pair))

        div_u(j, i, k) = 0.5_dp*cmplx( & !&
          l_r*by(iy) + l_c*ay(iy) + r_r*by(iy) - r_c*ay(iy), &
          -l_r*ay(iy) + l_c*by(iy) + r_r*ay(iy) + r_c*by(iy), kind=dp &
          )
        div_u(j, i, iy_pair) = 0.5_dp*cmplx( & !&
          r_r*by(iy_pair + y_sp_st) + r_c*ay(iy_pair + y_sp_st) &
            + l_r*by(iy_pair + y_sp_st) - l_c*ay(iy_pair + y_sp_st), &
          -r_r*ay(iy_pair + y_sp_st) + r_c*by(iy_pair + y_sp_st) &
            + l_r*ay(iy_pair + y_sp_st) + l_c*by(iy_pair + y_sp_st), &
          kind=dp &
          )
      end do
    end if

  end subroutine process_spectral_110_y_pair_fw

  attributes(global) subroutine process_spectral_110_poisson( &
    div_u, waves, nz_h, nx, ny &
    )
    !! Step 4: Poisson solve — divide by waves
    !! x and y are cosine transformed, so neither has a Nyquist mode and the
    !! only singular entry is the mean, which the eps_wave test handles. The
    !! x Nyquist zeroing of the 010 case must not be copied here: in this
    !! layout x index nx/2 + 1 is the regular cosine mode N/2 (#465).
    implicit none

    complex(dp), device, intent(inout), dimension(:, :, :) :: div_u ! (nz/2+1, nx, ny)
    complex(dp), device, intent(in), dimension(:, :, :) :: waves    ! (nz/2+1, nx, ny)
    integer, value, intent(in) :: nz_h, nx, ny

    integer :: i, j, k
    real(dp) :: div_r, div_c, tmp_r, tmp_c

    i = threadIdx%x + (blockIdx%x - 1)*blockDim%x  ! X index
    k = blockIdx%y                                   ! Y index

    if (i <= nx .and. k <= ny) then
      do j = 1, nz_h
        div_r = real(div_u(j, i, k), kind=dp)
        div_c = aimag(div_u(j, i, k))

        tmp_r = real(waves(j, i, k), kind=dp)
        tmp_c = aimag(waves(j, i, k))
        if (abs(tmp_r) < eps_wave) then
          div_r = 0._dp
        else
          div_r = -div_r/tmp_r
        end if
        if (abs(tmp_c) < eps_wave) then
          div_c = 0._dp
        else
          div_c = -div_c/tmp_c
        end if

        div_u(j, i, k) = cmplx(div_r, div_c, kind=dp)
      end do
    end if

  end subroutine process_spectral_110_poisson

  attributes(global) subroutine process_spectral_110_y_pair_bw( &
    div_u, nz_h, nx, ny, y_sp_st, ay, by &
    )
    !! Step 5 (backward): Y paired even/odd recombine
    implicit none

    complex(dp), device, intent(inout), dimension(:, :, :) :: div_u ! (nz/2+1, nx, ny)
    real(dp), device, intent(in), dimension(:) :: ay, by
    integer, value, intent(in) :: nz_h, nx, ny
    integer, value, intent(in) :: y_sp_st

    integer :: i, j, k, iy, iy_pair
    real(dp) :: l_r, l_c, r_r, r_c

    i = threadIdx%x + (blockIdx%x - 1)*blockDim%x
    k = blockIdx%y

    if (i <= nx .and. k >= 2 .and. k <= ny/2 + 1) then
      iy = k + y_sp_st
      iy_pair = ny - k + 2
      do j = 1, nz_h
        l_r = real(div_u(j, i, k), kind=dp)
        l_c = aimag(div_u(j, i, k))
        r_r = real(div_u(j, i, iy_pair), kind=dp)
        r_c = aimag(div_u(j, i, iy_pair))

        div_u(j, i, k) = cmplx( & !&
          l_r*by(iy) - l_c*ay(iy) + r_r*ay(iy) + r_c*by(iy), &
          l_r*ay(iy) + l_c*by(iy) - r_r*by(iy) + r_c*ay(iy), kind=dp &
          )
        div_u(j, i, iy_pair) = cmplx( & !&
          r_r*by(iy_pair + y_sp_st) - r_c*ay(iy_pair + y_sp_st) &
            + l_r*ay(iy_pair + y_sp_st) + l_c*by(iy_pair + y_sp_st), &
          r_r*ay(iy_pair + y_sp_st) + r_c*by(iy_pair + y_sp_st) &
            - l_r*by(iy_pair + y_sp_st) + l_c*ay(iy_pair + y_sp_st), &
          kind=dp &
          )
      end do
    end if

  end subroutine process_spectral_110_y_pair_bw

  attributes(global) subroutine process_spectral_110_x_pair_bw( &
    div_u, nz_h, nx, ny, x_sp_st, ax, bx &
    )
    !! Step 6 (backward): X paired even/odd recombine
    implicit none

    complex(dp), device, intent(inout), dimension(:, :, :) :: div_u ! (nz/2+1, nx, ny)
    real(dp), device, intent(in), dimension(:) :: ax, bx
    integer, value, intent(in) :: nz_h, nx, ny
    integer, value, intent(in) :: x_sp_st

    integer :: i, j, k, ix, ix_pair
    real(dp) :: l_r, l_c, r_r, r_c

    i = threadIdx%x + (blockIdx%x - 1)*blockDim%x
    k = blockIdx%y

    if (i >= 2 .and. i <= nx/2 + 1 .and. k <= ny) then
      ix = i + x_sp_st
      ix_pair = nx - i + 2
      do j = 1, nz_h
        l_r = real(div_u(j, i, k), kind=dp)
        l_c = aimag(div_u(j, i, k))
        r_r = real(div_u(j, ix_pair, k), kind=dp)
        r_c = aimag(div_u(j, ix_pair, k))

        div_u(j, i, k) = cmplx( & !&
          l_r*bx(ix) - l_c*ax(ix) + r_r*ax(ix) + r_c*bx(ix), &
          l_r*ax(ix) + l_c*bx(ix) - r_r*bx(ix) + r_c*ax(ix), kind=dp &
          )
        div_u(j, ix_pair, k) = cmplx( & !&
          r_r*bx(ix_pair + x_sp_st) - r_c*ax(ix_pair + x_sp_st) &
            + l_r*ax(ix_pair + x_sp_st) + l_c*bx(ix_pair + x_sp_st), &
          r_r*ax(ix_pair + x_sp_st) + r_c*bx(ix_pair + x_sp_st) &
            - l_r*bx(ix_pair + x_sp_st) + l_c*ax(ix_pair + x_sp_st), &
          kind=dp &
          )
      end do
    end if

  end subroutine process_spectral_110_x_pair_bw

  attributes(global) subroutine process_spectral_110_x_pair_fw_mirror( &
    div_u, mirror, plane, nz_h, nx_l, ny, x_sp_st, ax, bx &
    )
    !! Multi-rank counterpart of process_spectral_110_x_pair_fw: the X
    !! paired split, but the partner mode lives on another rank, reached
    !! through the dim2 mirror exchange (see exchange_dim2_mirror). Unlike
    !! the single-rank kernel this only updates this rank's own modes;
    !! the partner rank updates its own copy the same way.
    !! At the global Nyquist mode (even grid size) the mirror
    !! partner is this rank's own pre-update value, so the formula below
    !! self-pairs it exactly as the single-rank kernel does.
    implicit none

    complex(dp), device, intent(inout), dimension(:, :, :) :: div_u ! (nz/2+1, nx_l, ny)
    complex(dp), device, intent(in), dimension(:, :, :) :: mirror ! dim2 mirror of div_u
    complex(dp), device, intent(in), dimension(:, :) :: plane ! extra mirror plane
    real(dp), device, intent(in), dimension(:) :: ax, bx
    integer, value, intent(in) :: nz_h, nx_l, ny
    integer, value, intent(in) :: x_sp_st

    integer :: i, j, k, ix
    complex(dp) :: partner

    i = threadIdx%x + (blockIdx%x - 1)*blockDim%x  ! local X index
    k = blockIdx%y                                   ! Y index

    if (i <= nx_l .and. k <= ny) then
      ix = i + x_sp_st

      ! global mode 1 is self paired, never touched here
      if (ix /= 1) then
        do j = 1, nz_h
          if (i == 1) then
            partner = plane(j, k)
          else
            partner = mirror(j, nx_l - i + 2, k)
          end if

          div_u(j, i, k) = pair_fw(div_u(j, i, k), partner, ix, ax, bx)
        end do
      end if
    end if

  end subroutine process_spectral_110_x_pair_fw_mirror

  attributes(global) subroutine process_spectral_110_x_pair_bw_mirror( &
    div_u, mirror, plane, nz_h, nx_l, ny, x_sp_st, ax, bx &
    )
    !! Multi-rank counterpart of process_spectral_110_x_pair_bw, see
    !! process_spectral_110_x_pair_fw_mirror.
    implicit none

    complex(dp), device, intent(inout), dimension(:, :, :) :: div_u ! (nz/2+1, nx_l, ny)
    complex(dp), device, intent(in), dimension(:, :, :) :: mirror ! dim2 mirror of div_u
    complex(dp), device, intent(in), dimension(:, :) :: plane ! extra mirror plane
    real(dp), device, intent(in), dimension(:) :: ax, bx
    integer, value, intent(in) :: nz_h, nx_l, ny
    integer, value, intent(in) :: x_sp_st

    integer :: i, j, k, ix
    complex(dp) :: partner

    i = threadIdx%x + (blockIdx%x - 1)*blockDim%x
    k = blockIdx%y

    if (i <= nx_l .and. k <= ny) then
      ix = i + x_sp_st

      if (ix /= 1) then
        do j = 1, nz_h
          if (i == 1) then
            partner = plane(j, k)
          else
            partner = mirror(j, nx_l - i + 2, k)
          end if

          div_u(j, i, k) = pair_bw(div_u(j, i, k), partner, ix, ax, bx)
        end do
      end if
    end if

  end subroutine process_spectral_110_x_pair_bw_mirror

  attributes(global) subroutine process_spectral_110_z_bw( &
    div_u, nz_h, nx, ny, az, bz &
    )
    !! Step 7 (backward): Z periodic undo
    implicit none

    complex(dp), device, intent(inout), dimension(:, :, :) :: div_u ! (nz/2+1, nx, ny)
    real(dp), device, intent(in), dimension(:) :: az, bz
    integer, value, intent(in) :: nz_h, nx, ny

    integer :: i, j, k
    real(dp) :: tmp_r, tmp_c, div_r, div_c

    i = threadIdx%x + (blockIdx%x - 1)*blockDim%x
    k = blockIdx%y

    if (i <= nx .and. k <= ny) then
      do j = 1, nz_h
        div_r = real(div_u(j, i, k), kind=dp)
        div_c = aimag(div_u(j, i, k))

        tmp_r = div_r
        tmp_c = div_c
        div_r = tmp_r*bz(j) - tmp_c*az(j)
        div_c = tmp_c*bz(j) + tmp_r*az(j)
        ! No sign flip: j <= nz/2+1 always

        div_u(j, i, k) = cmplx(div_r, div_c, kind=dp)
      end do
    end if

  end subroutine process_spectral_110_z_bw

end module m_cuda_spectral
