module m_cuda_ab_reorder
  !! A/B cases for the reorder kernels (kernels/reorder.cu).
  !!
  !! The padded domain is nx_p x ny_p x nz_p with nx_p /= ny_p, so a swapped
  !! pair of dimensions shows up. Every array is allocated with more room
  !! along its first two dimensions than the kernels index, and outputs start
  !! from random values and are compared whole, so a launcher passing the
  !! wrong extent, or a kernel writing outside its range, shows up as a
  !! difference. The legacy kernels are launched as the CUDA Fortran
  !! backend launched them.
  use cudafor
  use ieee_arithmetic, only: ieee_value, ieee_quiet_nan

  use m_common, only: dp, sp
  use m_cuda_common, only: SZ
  use m_cuda_errors, only: check_cuda
  use m_cuda_kernels_reorder, only: x3d2_cuda_reorder_x2y, &
                                    x3d2_cuda_reorder_x2z, &
                                    x3d2_cuda_reorder_y2x, &
                                    x3d2_cuda_reorder_y2z, &
                                    x3d2_cuda_reorder_z2x, &
                                    x3d2_cuda_reorder_z2y, &
                                    x3d2_cuda_reorder_c2x, &
                                    x3d2_cuda_reorder_x2c, &
                                    x3d2_cuda_sum_yintox, &
                                    x3d2_cuda_sum_zintox, &
                                    x3d2_cuda_pack_x2c_wp, &
                                    x3d2_cuda_pack_x2c_sp, &
                                    x3d2_cuda_pack_c_wp, x3d2_cuda_pack_c_sp
  use m_legacy_cuda_kernels_reorder, only: legacy_x2y => reorder_x2y, &
                                           legacy_x2z => reorder_x2z, &
                                           legacy_y2x => reorder_y2x, &
                                           legacy_y2z => reorder_y2z, &
                                           legacy_z2x => reorder_z2x, &
                                           legacy_z2y => reorder_z2y, &
                                           legacy_c2x => reorder_c2x, &
                                           legacy_x2c => reorder_x2c, &
                                           legacy_sum_y => sum_yintox, &
                                           legacy_sum_z => sum_zintox, &
                                           legacy_pack_x2c_dp => pack_x2c_dp, &
                                           legacy_pack_x2c_sp => pack_x2c_sp, &
                                           legacy_pack_c_dp => pack_c_dp, &
                                           legacy_pack_c_sp => pack_c_sp
  use m_cuda_ab_util, only: fill_random, compare, compare_sp

  implicit none

  private
  public :: ab_reorder

  ! Padded domain, and the unpadded part of it exported by the pack kernels
  integer, parameter :: nx_p = 2*SZ, ny_p = 3*SZ, nz_p = 5
  integer, parameter :: nx = 2*SZ - 7, ny = 2*SZ + 9, nz = 4
  ! Array extents, each beyond what the kernels index
  integer, parameter :: x_n2 = nx_p + 3, y_n2 = ny_p + 5, z_n2 = nz_p + 2
  integer, parameter :: c_n1 = nx_p + 2, c_n2 = ny_p + 1
  integer, parameter :: x_n3 = (ny_p/SZ)*nz_p, y_n3 = (nx_p/SZ)*nz_p, &
                        z_n3 = (nx_p/SZ)*ny_p

contains

  subroutine ab_reorder()
    real(dp), allocatable :: x(:, :, :), y(:, :, :), z(:, :, :), &
                             c(:, :, :), o(:, :, :)
    real(dp), device, allocatable :: x_d(:, :, :), y_d(:, :, :), &
                                     z_d(:, :, :), c_d(:, :, :)
    real(dp), device, allocatable :: ref_d(:, :, :), new_d(:, :, :)
    real(sp), device, allocatable :: ref_sp_d(:, :, :), new_sp_d(:, :, :)
    real(sp), allocatable :: o_sp(:, :, :)
    real(dp), allocatable :: xn(:, :, :), yn(:, :, :), zn(:, :, :)
    real(dp), device, allocatable :: yn_d(:, :, :), zn_d(:, :, :)
    real(dp) :: nan
    type(dim3) :: tiled, tile_threads, xz, xz_threads

    nan = ieee_value(nan, ieee_quiet_nan)

    allocate (x(SZ, x_n2, x_n3), y(SZ, y_n2, y_n3), z(SZ, z_n2, z_n3))
    allocate (c(c_n1, c_n2, nz_p))
    call fill_random(x, size(x), 41, specials=.true.)
    call fill_random(y, size(y), 43, specials=.true.)
    call fill_random(z, size(z), 47, specials=.true.)
    call fill_random(c, size(c), 53, specials=.true.)
    allocate (x_d, source=x); allocate (y_d, source=y)
    allocate (z_d, source=z); allocate (c_d, source=c)

    tiled = dim3(nx_p/SZ, ny_p/SZ, nz_p)
    tile_threads = dim3(min(SZ, 32), min(SZ, 32), 1)
    xz = dim3(nx_p, ny_p/SZ, 1)
    xz_threads = dim3(SZ, 1, 1)

    ! Each output starts as a copy of the input of its layout, which has
    ! its own seed, so an output left unwritten cannot match by accident.

    ! DIR_X to DIR_Y
    allocate (ref_d, source=y); allocate (new_d, source=y)
    call legacy_x2y<<<dim3(nx_p/SZ, nz_p, ny_p/SZ), tile_threads>>>( & !&
      ref_d, x_d, nz_p)
    call check_cuda(x3d2_cuda_reorder_x2y(new_d, y_n2, x_d, x_n2, nx_p, &
                                          ny_p, nz_p), 'reorder_x2y')
    call compare('reorder: x2y', ref_d, new_d, size(y))

    ! DIR_Z to DIR_Y
    ref_d = y; new_d = y
    call legacy_z2y<<<tiled, tile_threads>>>(ref_d, z_d, nx_p, nz_p) !&
    call check_cuda(x3d2_cuda_reorder_z2y(new_d, y_n2, z_d, z_n2, nx_p, &
                                          ny_p, nz_p), 'reorder_z2y')
    call compare('reorder: z2y', ref_d, new_d, size(y))
    deallocate (ref_d, new_d)

    ! DIR_Y to DIR_X
    allocate (ref_d, source=x); allocate (new_d, source=x)
    call legacy_y2x<<<tiled, tile_threads>>>(ref_d, y_d, nz_p) !&
    call check_cuda(x3d2_cuda_reorder_y2x(new_d, x_n2, y_d, y_n2, nx_p, &
                                          ny_p, nz_p), 'reorder_y2x')
    call compare('reorder: y2x', ref_d, new_d, size(x))

    ! DIR_Z to DIR_X
    ref_d = x; new_d = x
    call legacy_z2x<<<xz, xz_threads>>>(ref_d, z_d, nz_p) !&
    call check_cuda(x3d2_cuda_reorder_z2x(new_d, x_n2, z_d, z_n2, nx_p, &
                                          ny_p, nz_p), 'reorder_z2x')
    call compare('reorder: z2x', ref_d, new_d, size(x))

    ! DIR_C to DIR_X
    ref_d = x; new_d = x
    call legacy_c2x<<<tiled, tile_threads>>>(ref_d, c_d, nz_p) !&
    call check_cuda(x3d2_cuda_reorder_c2x(new_d, x_n2, c_d, c_n1, c_n2, &
                                          nx_p, ny_p, nz_p), 'reorder_c2x')
    call compare('reorder: c2x', ref_d, new_d, size(x))

    ! u_x += u_y and u_x += u_z, each reordered to DIR_X
    ref_d = x; new_d = x
    call legacy_sum_y<<<tiled, tile_threads>>>(ref_d, y_d, nz_p) !&
    call check_cuda(x3d2_cuda_sum_yintox(new_d, x_n2, y_d, y_n2, nx_p, &
                                         ny_p, nz_p), 'sum_yintox')
    call compare('reorder: sum_yintox', ref_d, new_d, size(x))

    ref_d = x; new_d = x
    call legacy_sum_z<<<xz, xz_threads>>>(ref_d, z_d, nz_p) !&
    call check_cuda(x3d2_cuda_sum_zintox(new_d, x_n2, z_d, z_n2, nx_p, &
                                         ny_p, nz_p), 'sum_zintox')
    call compare('reorder: sum_zintox', ref_d, new_d, size(x))

    ! The same sums with NaNs in both operands: the NaNs must land in the
    ! same places (their signs are not compared, see same_bits).
    xn = x; yn = y; zn = z
    xn(:, :, 1:x_n3:2) = -nan; yn(:, :, 1:y_n3:3) = nan
    zn(:, :, 1:z_n3:3) = nan
    allocate (yn_d, source=yn); allocate (zn_d, source=zn)
    ref_d = xn; new_d = xn
    call legacy_sum_y<<<tiled, tile_threads>>>(ref_d, yn_d, nz_p) !&
    call check_cuda(x3d2_cuda_sum_yintox(new_d, x_n2, yn_d, y_n2, nx_p, &
                                         ny_p, nz_p), 'sum_yintox')
    call compare('reorder: sum_yintox NaN', ref_d, new_d, size(x))

    ref_d = xn; new_d = xn
    call legacy_sum_z<<<xz, xz_threads>>>(ref_d, zn_d, nz_p) !&
    call check_cuda(x3d2_cuda_sum_zintox(new_d, x_n2, zn_d, z_n2, nx_p, &
                                         ny_p, nz_p), 'sum_zintox')
    call compare('reorder: sum_zintox NaN', ref_d, new_d, size(x))
    deallocate (ref_d, new_d)

    ! DIR_X and DIR_Y to DIR_Z
    allocate (ref_d, source=z); allocate (new_d, source=z)
    call legacy_x2z<<<xz, xz_threads>>>(ref_d, x_d, nz_p) !&
    call check_cuda(x3d2_cuda_reorder_x2z(new_d, z_n2, x_d, x_n2, nx_p, &
                                          ny_p, nz_p), 'reorder_x2z')
    call compare('reorder: x2z', ref_d, new_d, size(z))

    ref_d = z; new_d = z
    call legacy_y2z<<<tiled, tile_threads>>>(ref_d, y_d, nx_p, nz_p) !&
    call check_cuda(x3d2_cuda_reorder_y2z(new_d, z_n2, y_d, y_n2, nx_p, &
                                          ny_p, nz_p), 'reorder_y2z')
    call compare('reorder: y2z', ref_d, new_d, size(z))
    deallocate (ref_d, new_d)

    ! DIR_X to DIR_C
    allocate (ref_d, source=c); allocate (new_d, source=c)
    call legacy_x2c<<<tiled, tile_threads>>>(ref_d, x_d, nz_p) !&
    call check_cuda(x3d2_cuda_reorder_x2c(new_d, c_n1, c_n2, x_d, x_n2, &
                                          nx_p, ny_p, nz_p), 'reorder_x2c')
    call compare('reorder: x2c', ref_d, new_d, size(c))
    deallocate (ref_d, new_d)

    ! Unpadded exports into (nx, ny, nz), launched as
    ! export_field_to_device_cuda launched the CUDA Fortran kernels
    allocate (o(nx, ny, nz), o_sp(nx, ny, nz))
    call fill_random(o, size(o), 59)
    o_sp = real(o, sp)
    allocate (ref_d, source=o); allocate (new_d, source=o)
    allocate (ref_sp_d, source=o_sp); allocate (new_sp_d, source=o_sp)

    call legacy_pack_x2c_dp<<<dim3((nx + SZ - 1)/SZ, (ny + SZ - 1)/SZ, & !&
                                   nz), dim3(min(SZ, 32), min(SZ, 8), 1)>>>( &
      ref_d, x_d, nx, ny, nz_p)
    call check_cuda(x3d2_cuda_pack_x2c_wp(new_d, x_d, x_n2, nx, ny, nz, &
                                          nz_p), 'pack_x2c_wp')
    call compare('reorder: pack_x2c_wp', ref_d, new_d, size(ref_d))

    call legacy_pack_x2c_sp<<<dim3((nx + SZ - 1)/SZ, (ny + SZ - 1)/SZ, & !&
                                   nz), dim3(min(SZ, 32), min(SZ, 8), 1)>>>( &
      ref_sp_d, x_d, nx, ny, nz_p)
    call check_cuda(x3d2_cuda_pack_x2c_sp(new_sp_d, x_d, x_n2, nx, ny, nz, &
                                          nz_p), 'pack_x2c_sp')
    call compare_sp('reorder: pack_x2c_sp', ref_sp_d, new_sp_d, size(o_sp))

    ref_d = o; new_d = o
    ref_sp_d = o_sp; new_sp_d = o_sp
    call legacy_pack_c_dp<<<dim3((nx + SZ - 1)/SZ, ny, nz), & !&
                            dim3(SZ, 1, 1)>>>(ref_d, c_d, nx, ny)
    call check_cuda(x3d2_cuda_pack_c_wp(new_d, c_d, c_n1, c_n2, nx, ny, nz), &
                    'pack_c_wp')
    call compare('reorder: pack_c_wp', ref_d, new_d, size(ref_d))

    call legacy_pack_c_sp<<<dim3((nx + SZ - 1)/SZ, ny, nz), & !&
                            dim3(SZ, 1, 1)>>>(ref_sp_d, c_d, nx, ny)
    call check_cuda(x3d2_cuda_pack_c_sp(new_sp_d, c_d, c_n1, c_n2, nx, ny, &
                                        nz), 'pack_c_sp')
    call compare_sp('reorder: pack_c_sp', ref_sp_d, new_sp_d, size(o_sp))

  end subroutine ab_reorder

end module m_cuda_ab_reorder
