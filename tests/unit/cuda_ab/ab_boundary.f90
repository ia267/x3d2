module m_cuda_ab_boundary
  !! A/B cases for the boundary kernels (kernels/boundary.cu).
  !!
  !! A DIR_X field of nx x ny x nz with ny = SZ + 7, so the last y block is
  !! partly padding, and spare room in j and in the groups: f is
  !! (SZ, nx + 3, n_y_blocks*nz_pad) with nz_pad > nz. Each kernel is
  !! launched as the CUDA Fortran backend launched the legacy one, and the
  !! whole array is compared, so a write to a padded lane, j or group shows
  !! up. Every kernel is deterministic and compared bit for bit.
  use cudafor

  use m_common, only: dp
  use m_cuda_common, only: SZ
  use m_cuda_errors, only: check_cuda
  use m_cuda_kernels_boundary
  use m_legacy_cuda_kernels_fieldops, only: &
    legacy_set_y_face => field_set_y_face, &
    legacy_set_z_face => field_set_z_face, &
    legacy_set_y_plane => field_set_y_plane, &
    legacy_abl_wall_stress => field_set_abl_wall_stress, &
    legacy_get_x_band => field_get_x_band, &
    legacy_blend_x_band => field_blend_x_band, &
    legacy_y_face_from_field => field_set_y_face_from_field, &
    legacy_set_x_face => field_set_x_face, &
    legacy_x_face_from_field => field_set_x_face_from_field, &
    legacy_y_face_from_plane => field_set_y_face_from_plane, &
    legacy_x_face_from_plane => field_set_x_face_from_plane, &
    legacy_add_scalar_x_face => add_scalar_x_face, &
    legacy_add_x_face_from_field => field_add_x_face_from_field, &
    legacy_add_y_face_from_field => field_add_y_face_from_field
  use m_cuda_ab_util, only: fill_random, compare

  implicit none

  private
  public :: ab_boundary

  integer, parameter :: nx = 37, f_n2 = nx + 3, ny = SZ + 7, nz = 3, &
                        nz_pad = nz + 1, n_y_blocks = (ny - 1)/SZ + 1, &
                        n_groups = n_y_blocks*nz_pad, nband = 5, &
                        band_start = 4
  !> y-planes in the first block, at a block edge and in the last block;
  !> the inlet and the outlet x-planes
  integer, parameter :: y_planes(3) = [1, SZ, ny], x_planes(2) = [1, nx]
  integer, parameter :: BC_NEUMANN = 1, BC_DIRICHLET = 2
  real(dp), parameter :: c_start = 0.25_dp, c_end = -0.75_dp, &
                         flow_rate_diff = 0.125_dp
  !> The legacy launch shapes: one thread per x point and a block row per z
  !> (y-faces) or per y block (z-faces), one block per group (x-faces).
  type(dim3), parameter :: y_grid = dim3((nx - 1)/64 + 1, nz, 1), &
                           z_grid = dim3((nx - 1)/64 + 1, n_y_blocks, 1), &
                           x_grid = dim3(1, n_y_blocks*nz, 1)

contains

  subroutine ab_boundary()
    real(dp), allocatable :: f(:, :, :), g(:, :, :), lambda(:), &
                             band(:, :, :), px(:, :), py(:, :)
    real(dp), device, allocatable :: g_d(:, :, :), ref_d(:, :, :), &
                                     new_d(:, :, :), lambda_d(:), &
                                     band_d(:, :, :), bref_d(:, :, :), &
                                     bnew_d(:, :, :), px_d(:, :), &
                                     px2_d(:, :), py_d(:, :), py2_d(:, :)
    integer :: k, bc_s, bc_e, apply_end, component, n
    logical :: set_s, set_e
    character(len=24) :: tag

    allocate (f(SZ, f_n2, n_groups), g(SZ, f_n2, n_groups))
    call fill_random(f, size(f), 61)
    call fill_random(g, size(g), 67)
    allocate (g_d, source=g); allocate (ref_d, source=f)
    allocate (new_d, source=f)
    n = size(f)

    ! Faces with a set_start/set_end pair, in all three combinations
    do k = 1, 3
      set_s = k /= 2; set_e = k /= 1
      bc_s = merge(BC_DIRICHLET, BC_NEUMANN, set_s)
      bc_e = merge(BC_DIRICHLET, BC_NEUMANN, set_e)
      write (tag, '(a, l1, l1, a)') ' (', set_s, set_e, ')'

      ref_d = f; new_d = f
      call legacy_set_y_face<<<y_grid, 64>>>( & !&
        ref_d, c_start, c_end, set_s, set_e, flow_rate_diff, nx, ny, nz_pad)
      call check_cuda(x3d2_cuda_field_set_y_face( &
                      new_d, f_n2, c_start, c_end, flag(set_s), flag(set_e), &
                      nx, ny, nz, nz_pad), 'x3d2_cuda_field_set_y_face')
      call compare('boundary: set_y_face'//trim(tag), ref_d, new_d, n)

      ref_d = f; new_d = f
      call legacy_set_z_face<<<z_grid, 64>>>( & !&
        ref_d, c_start, c_end, set_s, set_e, nx, ny, nz, nz_pad)
      call check_cuda(x3d2_cuda_field_set_z_face( &
                      new_d, f_n2, c_start, c_end, flag(set_s), flag(set_e), &
                      nx, ny, nz, nz_pad), 'x3d2_cuda_field_set_z_face')
      call compare('boundary: set_z_face'//trim(tag), ref_d, new_d, n)

      ref_d = f; new_d = f
      call legacy_set_x_face<<<x_grid, 64>>>( & !&
        ref_d, c_start, c_end, bc_s, bc_e, flow_rate_diff, nx, ny, nz)
      call check_cuda(x3d2_cuda_field_set_x_face( &
                      new_d, f_n2, c_start, c_end, flag(set_s), flag(set_e), &
                      flow_rate_diff, nx, ny, nz), &
                      'x3d2_cuda_field_set_x_face')
      call compare('boundary: set_x_face'//trim(tag), ref_d, new_d, n)

      ref_d = f; new_d = f
      call legacy_x_face_from_field<<<x_grid, 64>>>( & !&
        ref_d, g_d, c_end, bc_s, bc_e, flow_rate_diff, nx, ny, nz)
      call check_cuda(x3d2_cuda_field_set_x_face_from_field( &
                      new_d, f_n2, g_d, f_n2, c_end, flag(set_s), &
                      flag(set_e), flow_rate_diff, nx, ny, nz), &
                      'x3d2_cuda_field_set_x_face_from_field')
      call compare('boundary: set_x_face_from_field'//trim(tag), ref_d, &
                   new_d, n)

      ref_d = f; new_d = f
      call legacy_add_x_face_from_field<<<x_grid, 64>>>( & !&
        ref_d, g_d, set_s, set_e, nx, ny, nz)
      call check_cuda(x3d2_cuda_field_add_x_face_from_field( &
                      new_d, f_n2, g_d, f_n2, flag(set_s), flag(set_e), nx, &
                      ny, nz), 'x3d2_cuda_field_add_x_face_from_field')
      call compare('boundary: add_x_face_from_field'//trim(tag), ref_d, &
                   new_d, n)

      ref_d = f; new_d = f
      call legacy_add_y_face_from_field<<<y_grid, 64>>>( & !&
        ref_d, g_d, set_s, set_e, nx, ny, nz)
      call check_cuda(x3d2_cuda_field_add_y_face_from_field( &
                      new_d, f_n2, g_d, f_n2, flag(set_s), flag(set_e), nx, &
                      ny, nz), 'x3d2_cuda_field_add_y_face_from_field')
      call compare('boundary: add_y_face_from_field'//trim(tag), ref_d, &
                   new_d, n)
    end do

    ref_d = f; new_d = f
    call legacy_y_face_from_field<<<y_grid, 64>>>( & !&
      ref_d, g_d, nx, ny, nz)
    call check_cuda(x3d2_cuda_field_set_y_face_from_field( &
                    new_d, f_n2, g_d, f_n2, nx, ny, nz), &
                    'x3d2_cuda_field_set_y_face_from_field')
    call compare('boundary: set_y_face_from_field', ref_d, new_d, n)

    do k = 1, 3
      ref_d = f; new_d = f
      call set_y_plane_cases(y_planes(k))
    end do

    ! Face data from host planes, with and without the end plane
    allocate (px(ny, nz), py(nx, nz))
    call fill_random(px, size(px), 71)
    call fill_random(py, size(py), 73)
    allocate (px_d, source=px); allocate (px2_d, source=-px)
    allocate (py_d, source=py); allocate (py2_d, source=-py)
    do apply_end = 0, 1
      write (tag, '(a, i0, a)') ' (end ', apply_end, ')'
      ref_d = f; new_d = f
      call legacy_x_face_from_plane<<<x_grid, 64>>>( & !&
        ref_d, px_d, px2_d, apply_end, nx, ny, nz)
      call check_cuda(x3d2_cuda_field_set_x_face_from_plane( &
                      new_d, f_n2, px_d, px2_d, apply_end, nx, ny, nz), &
                      'x3d2_cuda_field_set_x_face_from_plane')
      call compare('boundary: set_x_face_from_plane'//trim(tag), ref_d, &
                   new_d, n)

      ref_d = f; new_d = f
      call legacy_y_face_from_plane<<<y_grid, 64>>>( & !&
        ref_d, py_d, py2_d, apply_end, nx, ny, nz)
      call check_cuda(x3d2_cuda_field_set_y_face_from_plane( &
                      new_d, f_n2, py_d, py2_d, apply_end, nx, ny, nz), &
                      'x3d2_cuda_field_set_y_face_from_plane')
      call compare('boundary: set_y_face_from_plane'//trim(tag), ref_d, &
                   new_d, n)
    end do

    ! A constant added to the inlet and the outlet plane
    do k = 1, 2
      ref_d = f; new_d = f
      call legacy_add_scalar_x_face<<<x_grid, 64>>>( & !&
        ref_d, c_end, x_planes(k), nx, ny, nz)
      call check_cuda(x3d2_cuda_add_scalar_x_face(new_d, f_n2, c_end, &
                                                  x_planes(k), ny, nz), &
                      'x3d2_cuda_add_scalar_x_face')
      call compare('boundary: add_scalar_x_face', ref_d, new_d, n)
    end do

    ! ABL wall stress: sample and upper planes in different y blocks
    do component = 1, 3, 2
      ref_d = f; new_d = f
      call abl_stress_case(component, g, ref_d, new_d)
      call compare('boundary: abl_wall_stress', ref_d, new_d, n)
    end do

    ! The x band: gather, then blend back
    allocate (band(nband, ny, nz), lambda(nband))
    call fill_random(band, size(band), 79)
    call fill_random(lambda, size(lambda), 83)
    allocate (bref_d, source=band); allocate (bnew_d, source=band)
    allocate (band_d, source=-band); allocate (lambda_d, source=lambda)
    call legacy_get_x_band<<<dim3((nband - 1)/32 + 1, ny, nz), 32>>>( & !&
      bref_d, g_d, band_start, nz)
    call check_cuda(x3d2_cuda_field_get_x_band(bnew_d, g_d, f_n2, &
                                               band_start, nband, ny, nz), &
                    'x3d2_cuda_field_get_x_band')
    call compare('boundary: get_x_band', bref_d, bnew_d, size(band))

    ref_d = f; new_d = f
    call legacy_blend_x_band<<<dim3((nband - 1)/32 + 1, ny, nz), 32>>>( & !&
      ref_d, band_d, lambda_d, band_start, nz)
    call check_cuda(x3d2_cuda_field_blend_x_band(new_d, f_n2, band_d, &
                                                 lambda_d, band_start, &
                                                 nband, ny, nz), &
                    'x3d2_cuda_field_blend_x_band')
    call compare('boundary: blend_x_band', ref_d, new_d, n)

  contains

    subroutine set_y_plane_cases(plane)
      integer, intent(in) :: plane

      call legacy_set_y_plane<<<y_grid, 64>>>( & !&
        ref_d, c_start, mod(plane - 1, SZ) + 1, nz*((plane - 1)/SZ), nx)
      call check_cuda(x3d2_cuda_field_set_y_plane(new_d, f_n2, c_start, &
                                                  plane, nx, nz), &
                      'x3d2_cuda_field_set_y_plane')
      call compare('boundary: set_y_plane', ref_d, new_d, n)
    end subroutine set_y_plane_cases

  end subroutine ab_boundary

  subroutine abl_stress_case(component, u, ref_d, new_d)
    !! The stress plane is written into ref_d and new_d, from u and
    !! w = -u/2.
    integer, intent(in) :: component
    real(dp), intent(in) :: u(:, :, :)
    real(dp), device, intent(inout) :: ref_d(:, :, :), new_d(:, :, :)

    integer, parameter :: sample_plane = SZ, upper_plane = SZ + 1, &
                          stress_plane = 2
    real(dp), parameter :: weight = 0.3_dp, drag = 0.0125_dp
    real(dp), device, allocatable :: u_d(:, :, :), w_d(:, :, :)

    allocate (u_d, source=u)
    allocate (w_d, source=-0.5_dp*u)
    call legacy_abl_wall_stress<<<y_grid, 64>>>( & !&
      ref_d, u_d, w_d, drag, weight, mod(sample_plane - 1, SZ) + 1, &
      mod(upper_plane - 1, SZ) + 1, mod(stress_plane - 1, SZ) + 1, &
      nz*((sample_plane - 1)/SZ), nz*((upper_plane - 1)/SZ), &
      nz*((stress_plane - 1)/SZ), nx, component)
    call check_cuda(x3d2_cuda_field_set_abl_wall_stress( &
                    new_d, f_n2, u_d, f_n2, w_d, f_n2, drag, weight, &
                    sample_plane, upper_plane, stress_plane, nx, nz, &
                    component), 'x3d2_cuda_field_set_abl_wall_stress')
  end subroutine abl_stress_case

  pure integer function flag(set)
    logical, intent(in) :: set

    flag = merge(1, 0, set)
  end function flag

end module m_cuda_ab_boundary
