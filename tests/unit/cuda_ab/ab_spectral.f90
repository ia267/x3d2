module m_cuda_ab_spectral
  !! A/B cases for the FFT Poisson solver kernels (kernels/spectral.cu).
  !!
  !! Data movement: every array has padded leading extents, different
  !! between source and destination, and every destination starts from the
  !! same junk on both sides and is compared whole, so a kernel that writes
  !! outside its range, or uses the wrong extent, shows up. The folds are
  !! run on odd and even line lengths, since an odd line has a centre entry.
  !!
  !! The sizes are value dummies: nvfortran 26.5 at -fast, inlining a case
  !! with a by-reference size dummy, passes the size itself instead of its
  !! address in the kernel argument array of a legacy launch, and the
  !! launch segfaults in the driver.
  !!
  !! Post-processing: the wave numbers carry exact zeros, values below
  !! and just above eps_wave and negative values, so every branch of the
  !! Poisson divide is taken; the slabs carry y and z offsets so the sign
  !! flips, the self paired mode and the Nyquist zeroing are all reached.
  !! The pentadiagonal solve updates its matrices in place, and those are
  !! compared too.
  use cudafor

  use m_common, only: dp
  use m_cuda_errors, only: check_cuda
  use m_cuda_kernels_spectral, only: &
    x3d2_cuda_memcpy3d, x3d2_cuda_memcpy3d_transpose, &
    x3d2_cuda_memcpy3d_transpose_back, x3d2_cuda_transpose_xyz_to_zxy, &
    x3d2_cuda_transpose_zxy_to_xyz, x3d2_cuda_pack_zslab_to_alltoall, &
    x3d2_cuda_unpack_alltoall_to_zslab, x3d2_cuda_unpack_110_yslab, &
    x3d2_cuda_pack_110_yslab, x3d2_cuda_pack_010_yslab, &
    x3d2_cuda_unpack_010_yslab, x3d2_cuda_enforce_periodicity_x, &
    x3d2_cuda_undo_periodicity_x, x3d2_cuda_enforce_periodicity_y, &
    x3d2_cuda_undo_periodicity_y, x3d2_cuda_enforce_periodicity_xy, &
    x3d2_cuda_undo_periodicity_xy, x3d2_cuda_pack_spectral_plane, &
    x3d2_cuda_process_spectral_000, x3d2_cuda_process_spectral_010, &
    x3d2_cuda_process_spectral_010_fw, x3d2_cuda_process_spectral_010_bw, &
    x3d2_cuda_process_spectral_010_poisson, x3d2_cuda_process_spectral_fw, &
    x3d2_cuda_process_spectral_pair_fw, x3d2_cuda_process_spectral_pair_bw, &
    x3d2_cuda_process_spectral_110_norm_z, &
    x3d2_cuda_process_spectral_110_x_pair_fw, &
    x3d2_cuda_process_spectral_110_x_pair_bw, &
    x3d2_cuda_process_spectral_110_y_pair_fw, &
    x3d2_cuda_process_spectral_110_y_pair_bw, &
    x3d2_cuda_process_spectral_110_poisson, &
    x3d2_cuda_process_spectral_110_x_pair_fw_mirror, &
    x3d2_cuda_process_spectral_110_x_pair_bw_mirror, &
    x3d2_cuda_process_spectral_110_z_bw
  use m_legacy_cuda_spectral, only: &
    legacy_memcpy3d => memcpy3D, &
    legacy_memcpy3d_transpose => memcpy3D_with_transpose, &
    legacy_memcpy3d_transpose_back => memcpy3D_with_transpose_back, &
    legacy_transpose_xyz_to_zxy => transpose_xyz_to_zxy, &
    legacy_transpose_zxy_to_xyz => transpose_zxy_to_xyz, &
    legacy_pack_zslab_to_alltoall => pack_zslab_to_alltoall, &
    legacy_unpack_alltoall_to_zslab => unpack_alltoall_to_zslab, &
    legacy_unpack_110_yslab => unpack_110_yslab, &
    legacy_pack_110_yslab => pack_110_yslab, &
    legacy_pack_010_yslab => pack_010_yslab, &
    legacy_unpack_010_yslab => unpack_010_yslab, &
    legacy_enforce_periodicity_x => enforce_periodicity_x, &
    legacy_undo_periodicity_x => undo_periodicity_x, &
    legacy_enforce_periodicity_y => enforce_periodicity_y, &
    legacy_undo_periodicity_y => undo_periodicity_y, &
    legacy_enforce_periodicity_xy => enforce_periodicity_xy, &
    legacy_undo_periodicity_xy => undo_periodicity_xy, &
    legacy_pack_spectral_plane => pack_spectral_plane, &
    legacy_process_spectral_000 => process_spectral_000, &
    legacy_process_spectral_010 => process_spectral_010, &
    legacy_process_spectral_010_fw => process_spectral_010_fw, &
    legacy_process_spectral_010_bw => process_spectral_010_bw, &
    legacy_process_spectral_010_poisson => process_spectral_010_poisson, &
    legacy_process_spectral_fw => process_spectral_fw, &
    legacy_process_spectral_pair_fw => process_spectral_pair_fw, &
    legacy_process_spectral_pair_bw => process_spectral_pair_bw, &
    legacy_110_norm_z => process_spectral_110_norm_z, &
    legacy_110_x_pair_fw => process_spectral_110_x_pair_fw, &
    legacy_110_x_pair_bw => process_spectral_110_x_pair_bw, &
    legacy_110_y_pair_fw => process_spectral_110_y_pair_fw, &
    legacy_110_y_pair_bw => process_spectral_110_y_pair_bw, &
    legacy_110_poisson => process_spectral_110_poisson, &
    legacy_110_x_pair_fw_mirror => process_spectral_110_x_pair_fw_mirror, &
    legacy_110_x_pair_bw_mirror => process_spectral_110_x_pair_bw_mirror, &
    legacy_110_z_bw => process_spectral_110_z_bw
  use m_cuda_ab_util, only: fill_random, compare

  implicit none

  private
  public :: ab_spectral

  real(dp), parameter :: junk = 1.e6_dp
  !> Length of every coefficient array, longer than any index into it
  integer, parameter :: n_coef = 64

contains

  subroutine ab_spectral()
    call copy_cases(13, 37, 5)
    call transpose_110_cases(13, 37, 5)
    call transpose_110_cases(12, 37, 6)
    call slab_cases(7, 5, 3, 3)
    call slab_cases(6, 4, 2, 3)
    call periodicity_cases(13, 37, 5)
    call periodicity_cases(12, 36, 4)
    call periodicity_cases(257, 259, 2) ! several blocks, partial last
    call plane_case(13, 5)
    call postprocess_000_case(12, 40, 6, 37, 3)
    call postprocess_000_case(13, 36, 5, 36, 0)
    call postprocess_010_case(40, 37, 6, 0)
    call postprocess_010_case(40, 36, 5, 3)
    call postprocess_010_slab_case(40, 37, 8, 8, 0, 0)
    call postprocess_010_slab_case(40, 36, 8, 4, 4, 3)
    call poisson_010_case(40, 12, 8, 8, 0, 0, 2)
    call poisson_010_case(40, 12, 8, 8, 0, 1, 2)
    call poisson_010_case(40, 12, 8, 8, 0, 0, 1)
    call poisson_010_case(40, 12, 8, 4, 2, 0, 2)
    call poisson_010_case(40, 12, 8, 4, 2, 1, 2)
    call poisson_010_case(40, 13, 8, 4, 4, 0, 1)
    call staged_case(40, 19, 6, 0)
    call staged_case(40, 18, 5, 4)
    call chain_110_case(10, 37, 9, 0, 0)
    call chain_110_case(9, 36, 8, 3, 2)
    call mirror_110_case(10, 19, 8, 0)
    call mirror_110_case(9, 18, 7, 5)
  end subroutine ab_spectral

  subroutine copy_cases(nx, ny, nz)
    !! memcpy3d and the x/y transposes of the 100 case
    integer, value :: nx, ny, nz

    real(dp), allocatable :: f(:, :, :), t(:, :, :)
    real(dp), device, allocatable :: f_d(:, :, :), t_d(:, :, :), &
                                     ref_d(:, :, :), new_d(:, :, :)

    allocate (f(nx + 3, ny + 2, nz + 1), t(ny + 2, nx + 1, nz))
    call fill_random(f, size(f), 201)
    call fill_random(t, size(t), 203)
    allocate (f_d, source=f); allocate (t_d, source=t)

    allocate (ref_d(nx + 5, ny + 1, nz), new_d(nx + 5, ny + 1, nz))
    ref_d = junk; new_d = junk
    call legacy_memcpy3d<<<dim3((ny - 1)/16 + 1, nz, 1), 16>>>( & !&
      ref_d, f_d, nx, ny, nz)
    call check_cuda(x3d2_cuda_memcpy3d(new_d, nx + 5, ny + 1, f_d, nx + 3, &
                                       ny + 2, nx, ny, nz), &
                    'x3d2_cuda_memcpy3d')
    call compare('spectral: memcpy3d', ref_d, new_d, size(ref_d))
    deallocate (ref_d, new_d)

    allocate (ref_d(ny + 2, nx + 1, nz), new_d(ny + 2, nx + 1, nz))
    ref_d = junk; new_d = junk
    call legacy_memcpy3d_transpose<<<dim3((nx - 1)/16 + 1, nz, 1), 16>>>( & !&
      ref_d, f_d, nx, ny, nz)
    call check_cuda(x3d2_cuda_memcpy3d_transpose( &
                    new_d, ny + 2, nx + 1, f_d, nx + 3, ny + 2, nx, ny, nz), &
                    'x3d2_cuda_memcpy3d_transpose')
    call compare('spectral: memcpy3d_transpose', ref_d, new_d, size(ref_d))
    deallocate (ref_d, new_d)

    allocate (ref_d(nx + 3, ny + 2, nz + 1), new_d(nx + 3, ny + 2, nz + 1))
    ref_d = junk; new_d = junk
    call legacy_memcpy3d_transpose_back<<<dim3((nx - 1)/16 + 1, nz, 1), & !&
                                          16>>>(ref_d, t_d, nx, ny, nz)
    call check_cuda(x3d2_cuda_memcpy3d_transpose_back( &
                    new_d, nx + 3, ny + 2, t_d, ny + 2, nx + 1, nx, ny, nz), &
                    'x3d2_cuda_memcpy3d_transpose_back')
    call compare('spectral: memcpy3d_transpose_back', ref_d, new_d, &
                 size(ref_d))
  end subroutine copy_cases

  subroutine transpose_110_cases(nx, ny, nz)
    !! The (x, y, z) <-> (z, x, y) transposes, with and without the z fold
    integer, value :: nx, ny, nz

    real(dp), allocatable :: f(:, :, :), t(:, :, :)
    real(dp), device, allocatable :: f_d(:, :, :), t_d(:, :, :), &
                                     ref_d(:, :, :), new_d(:, :, :)
    integer :: tpb, fold
    character(32) :: tag

    allocate (f(nx + 3, ny + 2, nz + 1), t(nz + 2, nx + 1, ny))
    call fill_random(f, size(f), 211)
    call fill_random(t, size(t), 213)
    allocate (f_d, source=f); allocate (t_d, source=t)
    allocate (ref_d(nz + 2, nx + 1, ny), new_d(nz + 2, nx + 1, ny))
    tpb = min(ny, 256)

    do fold = 0, 1
      write (tag, '(a, i0, a, i0)') ' nz=', nz, ' fold=', fold
      deallocate (ref_d, new_d)
      allocate (ref_d(nz + 2, nx + 1, ny), new_d(nz + 2, nx + 1, ny))
      ref_d = junk; new_d = junk
      call legacy_transpose_xyz_to_zxy<<<dim3(nz, (ny - 1)/tpb + 1, 1), & !&
                                         tpb>>>(ref_d, f_d, nx, ny, nz, &
                                                fold == 1)
      call check_cuda(x3d2_cuda_transpose_xyz_to_zxy( &
                      new_d, nz + 2, nx + 1, f_d, nx + 3, ny + 2, nx, ny, &
                      nz, fold), 'x3d2_cuda_transpose_xyz_to_zxy')
      call compare('spectral: transpose_xyz_to_zxy'//trim(tag), ref_d, &
                   new_d, size(ref_d))

      deallocate (ref_d, new_d)
      allocate (ref_d(nx + 3, ny + 2, nz + 1), new_d(nx + 3, ny + 2, nz + 1))
      ref_d = junk; new_d = junk
      call legacy_transpose_zxy_to_xyz<<<dim3(nz, (ny - 1)/tpb + 1, 1), & !&
                                         tpb>>>(ref_d, t_d, nx, ny, nz, &
                                                fold == 1)
      call check_cuda(x3d2_cuda_transpose_zxy_to_xyz( &
                      new_d, nx + 3, ny + 2, t_d, nz + 2, nx + 1, nx, ny, &
                      nz, fold), 'x3d2_cuda_transpose_zxy_to_xyz')
      call compare('spectral: transpose_zxy_to_xyz'//trim(tag), ref_d, &
                   new_d, size(ref_d))
    end do
  end subroutine transpose_110_cases

  subroutine slab_cases(nx, ny_l, nz_l, nproc)
    !! The MPI_Alltoall buffer packing of the 110 and 010 slab moves, on a
    !! buffer (nz_l, nx, ny_l, nproc) with padded leading extents
    integer, value :: nx, ny_l, nz_l, nproc

    integer, parameter :: b1 = 1, b2 = 2, b3 = 1 ! buffer padding
    real(dp), allocatable :: buf(:, :, :, :), zs(:, :, :), ys(:, :, :), &
                             ys010(:, :, :)
    real(dp), device, allocatable :: buf_d(:, :, :, :), zs_d(:, :, :), &
                                     ys_d(:, :, :), ys010_d(:, :, :), &
                                     bref_d(:, :, :, :), bnew_d(:, :, :, :), &
                                     ref_d(:, :, :), new_d(:, :, :)
    integer :: tpb, nz, fold, n1, n2, n3
    type(dim3) :: grid
    character(32) :: tag

    nz = nproc*nz_l
    tpb = min(ny_l, 256)
    grid = dim3(nz_l, (ny_l - 1)/tpb + 1, 1)
    n1 = nz_l + b1; n2 = nx + b2; n3 = ny_l + b3
    write (tag, '(a, i0)') ' nz=', nz

    allocate (buf(n1, n2, n3, nproc), zs(nx + 2, nproc*ny_l + 1, nz_l + 1), &
              ys(2*(nz/2 + 1), nx + 1, ny_l), ys010(nx + 1, ny_l + 2, nz + 1))
    call fill_random(buf, size(buf), 221)
    call fill_random(zs, size(zs), 223)
    call fill_random(ys, size(ys), 227)
    call fill_random(ys010, size(ys010), 229)
    allocate (buf_d, source=buf); allocate (zs_d, source=zs)
    allocate (ys_d, source=ys); allocate (ys010_d, source=ys010)
    allocate (bref_d(n1, n2, n3, nproc), bnew_d(n1, n2, n3, nproc))

    bref_d = junk; bnew_d = junk
    call legacy_pack_zslab_to_alltoall<<<grid, tpb>>>( & !&
      bref_d, zs_d, nx, ny_l, nz_l, nproc)
    call check_cuda(x3d2_cuda_pack_zslab_to_alltoall( &
                    bnew_d, n1, n2, n3, zs_d, nx + 2, nproc*ny_l + 1, nx, &
                    ny_l, nz_l, nproc), 'x3d2_cuda_pack_zslab_to_alltoall')
    call compare('spectral: pack_zslab_to_alltoall'//trim(tag), bref_d, &
                 bnew_d, size(bref_d))

    allocate (ref_d, mold=zs_d); allocate (new_d, mold=zs_d)
    ref_d = junk; new_d = junk
    call legacy_unpack_alltoall_to_zslab<<<grid, tpb>>>( & !&
      ref_d, buf_d, nx, ny_l, nz_l, nproc)
    call check_cuda(x3d2_cuda_unpack_alltoall_to_zslab( &
                    new_d, nx + 2, nproc*ny_l + 1, buf_d, n1, n2, n3, nx, &
                    ny_l, nz_l, nproc), 'x3d2_cuda_unpack_alltoall_to_zslab')
    call compare('spectral: unpack_alltoall_to_zslab'//trim(tag), ref_d, &
                 new_d, size(ref_d))
    deallocate (ref_d, new_d)

    do fold = 0, 1
      allocate (ref_d, mold=ys_d); allocate (new_d, mold=ys_d)
      ref_d = junk; new_d = junk
      call legacy_unpack_110_yslab<<<grid, tpb>>>( & !&
        ref_d, buf_d, nx, ny_l, nz_l, nproc, fold == 1)
      call check_cuda(x3d2_cuda_unpack_110_yslab( &
                      new_d, 2*(nz/2 + 1), nx + 1, buf_d, n1, n2, n3, nx, &
                      ny_l, nz_l, nproc, fold), 'x3d2_cuda_unpack_110_yslab')
      call compare('spectral: unpack_110_yslab'//trim(tag)//' fold='// &
                   achar(48 + fold), ref_d, new_d, size(ref_d))
      deallocate (ref_d, new_d)

      bref_d = junk; bnew_d = junk
      call legacy_pack_110_yslab<<<grid, tpb>>>( & !&
        bref_d, ys_d, nx, ny_l, nz_l, nproc, fold == 1)
      call check_cuda(x3d2_cuda_pack_110_yslab( &
                      bnew_d, n1, n2, n3, ys_d, 2*(nz/2 + 1), nx + 1, nx, &
                      ny_l, nz_l, nproc, fold), 'x3d2_cuda_pack_110_yslab')
      call compare('spectral: pack_110_yslab'//trim(tag)//' fold='// &
                   achar(48 + fold), bref_d, bnew_d, size(bref_d))
    end do

    bref_d = junk; bnew_d = junk
    call legacy_pack_010_yslab<<<grid, tpb>>>( & !&
      bref_d, ys010_d, nx, ny_l, nz_l, nproc)
    call check_cuda(x3d2_cuda_pack_010_yslab( &
                    bnew_d, n1, n2, n3, ys010_d, nx + 1, ny_l + 2, nx, ny_l, &
                    nz_l, nproc), 'x3d2_cuda_pack_010_yslab')
    call compare('spectral: pack_010_yslab'//trim(tag), bref_d, bnew_d, &
                 size(bref_d))

    allocate (ref_d, mold=ys010_d); allocate (new_d, mold=ys010_d)
    ref_d = junk; new_d = junk
    call legacy_unpack_010_yslab<<<grid, tpb>>>( & !&
      ref_d, buf_d, nx, ny_l, nz_l, nproc)
    call check_cuda(x3d2_cuda_unpack_010_yslab( &
                    new_d, nx + 1, ny_l + 2, buf_d, n1, n2, n3, nx, ny_l, &
                    nz_l, nproc), 'x3d2_cuda_unpack_010_yslab')
    call compare('spectral: unpack_010_yslab'//trim(tag), ref_d, new_d, &
                 size(ref_d))
  end subroutine slab_cases

  subroutine periodicity_cases(nx, ny, nz)
    !! The x, y and xy folds and their inverses on padded fields
    integer, value :: nx, ny, nz

    integer, parameter :: p1 = 3, p2 = 2, p3 = 1 ! field padding
    real(dp), allocatable :: f(:, :, :)
    real(dp), device, allocatable :: f_d(:, :, :), ref_d(:, :, :), &
                                     new_d(:, :, :)
    integer :: n1, n2, tpb
    character(32) :: tag

    n1 = nx + p1; n2 = ny + p2
    write (tag, '(a, i0, a, i0)') ' nx=', nx, ' ny=', ny
    allocate (f(n1, n2, nz + p3))
    call fill_random(f, size(f), 231)
    allocate (f_d, source=f)
    allocate (ref_d, mold=f_d); allocate (new_d, mold=f_d)

    ref_d = junk; new_d = junk
    call legacy_enforce_periodicity_x<<<nz, ny>>>(ref_d, f_d, nx) !&
    call check_cuda(x3d2_cuda_enforce_periodicity_x(new_d, f_d, n1, n2, nx, &
                                                    ny, nz), &
                    'x3d2_cuda_enforce_periodicity_x')
    call compare('spectral: enforce_periodicity_x'//trim(tag), ref_d, &
                 new_d, size(ref_d))

    ref_d = junk; new_d = junk
    call legacy_undo_periodicity_x<<<nz, ny>>>(ref_d, f_d, nx) !&
    call check_cuda(x3d2_cuda_undo_periodicity_x(new_d, f_d, n1, n2, nx, ny, &
                                                 nz), &
                    'x3d2_cuda_undo_periodicity_x')
    call compare('spectral: undo_periodicity_x'//trim(tag), ref_d, new_d, &
                 size(ref_d))

    ref_d = junk; new_d = junk
    call legacy_enforce_periodicity_y<<<nz, nx>>>(ref_d, f_d, ny) !&
    call check_cuda(x3d2_cuda_enforce_periodicity_y(new_d, f_d, n1, n2, nx, &
                                                    ny, nz), &
                    'x3d2_cuda_enforce_periodicity_y')
    call compare('spectral: enforce_periodicity_y'//trim(tag), ref_d, &
                 new_d, size(ref_d))

    ref_d = junk; new_d = junk
    call legacy_undo_periodicity_y<<<nz, nx>>>(ref_d, f_d, ny) !&
    call check_cuda(x3d2_cuda_undo_periodicity_y(new_d, f_d, n1, n2, nx, ny, &
                                                 nz), &
                    'x3d2_cuda_undo_periodicity_y')
    call compare('spectral: undo_periodicity_y'//trim(tag), ref_d, new_d, &
                 size(ref_d))

    tpb = min(ny, 256)
    ref_d = junk; new_d = junk
    call legacy_enforce_periodicity_xy<<<dim3(nz, (ny - 1)/tpb + 1, 1), & !&
                                         tpb>>>(ref_d, f_d, nx, ny)
    call check_cuda(x3d2_cuda_enforce_periodicity_xy(new_d, f_d, n1, n2, nx, &
                                                     ny, nz), &
                    'x3d2_cuda_enforce_periodicity_xy')
    call compare('spectral: enforce_periodicity_xy'//trim(tag), ref_d, &
                 new_d, size(ref_d))

    ref_d = junk; new_d = junk
    call legacy_undo_periodicity_xy<<<dim3(nz, (ny - 1)/tpb + 1, 1), & !&
                                      tpb>>>(ref_d, f_d, nx, ny)
    call check_cuda(x3d2_cuda_undo_periodicity_xy(new_d, f_d, n1, n2, nx, &
                                                  ny, nz), &
                    'x3d2_cuda_undo_periodicity_xy')
    call compare('spectral: undo_periodicity_xy'//trim(tag), ref_d, new_d, &
                 size(ref_d))
  end subroutine periodicity_cases

  subroutine plane_case(nx_spec, nz_spec)
    !! pack_spectral_plane, complex
    integer, value :: nx_spec, nz_spec

    real(dp), allocatable :: re(:, :, :), im(:, :, :)
    complex(dp), allocatable :: c(:, :, :)
    complex(dp), device, allocatable :: c_d(:, :, :), pref_d(:, :), &
                                        pnew_d(:, :)

    allocate (re(nx_spec + 2, 4, nz_spec + 1), im(nx_spec + 2, 4, nz_spec + 1))
    call fill_random(re, size(re), 241)
    call fill_random(im, size(im), 243)
    c = cmplx(re, im, kind=dp)
    allocate (c_d, source=c)
    allocate (pref_d(nx_spec + 1, nz_spec + 2), &
              pnew_d(nx_spec + 1, nz_spec + 2))
    pref_d = cmplx(junk, -junk, kind=dp); pnew_d = pref_d

    call legacy_pack_spectral_plane<<<dim3((nx_spec - 1)/16 + 1, nz_spec, & !&
                                           1), 16>>>(pref_d, c_d, nx_spec, &
                                                     nz_spec)
    call check_cuda(x3d2_cuda_pack_spectral_plane( &
                    pnew_d, nx_spec + 1, c_d, nx_spec + 2, 4, nx_spec, &
                    nz_spec), 'x3d2_cuda_pack_spectral_plane')
    call compare_cplx('spectral: pack_spectral_plane', pref_d, pnew_d, &
                      size(pref_d))
  end subroutine plane_case

  subroutine random_cplx(c_d, n1, n2, n3, seed)
    !! Random complex field, every entry (padding included) filled
    complex(dp), device, allocatable, intent(out) :: c_d(:, :, :)
    integer, value :: n1, n2, n3, seed

    real(dp), allocatable :: re(:, :, :), im(:, :, :)

    allocate (re(n1, n2, n3), im(n1, n2, n3))
    call fill_random(re, size(re), seed)
    call fill_random(im, size(im), seed + 1)
    allocate (c_d(n1, n2, n3))
    c_d = cmplx(re, im, kind=dp)
  end subroutine random_cplx

  subroutine random_waves(w_d, n1, n2, n3, seed)
    !! Wave numbers, mostly well away from zero, with a sprinkling of
    !! exact zeros, values below and just above eps and negative values.
    complex(dp), device, allocatable, intent(out) :: w_d(:, :, :)
    integer, value :: n1, n2, n3, seed

    real(dp), allocatable :: re(:, :, :), im(:, :, :)
    real(dp) :: eps
    integer :: i, j, k, l

    eps = epsilon(1._dp)
    allocate (re(n1, n2, n3), im(n1, n2, n3))
    call fill_random(re, size(re), seed)
    call fill_random(im, size(im), seed + 1)
    re = abs(re) + 0.25_dp
    im = abs(im) + 0.25_dp
    do k = 1, n3
      do j = 1, n2
        do i = 1, n1
          l = i + n1*(j - 1 + n2*(k - 1))
          if (mod(l, 7) == 0) re(i, j, k) = 0._dp
          if (mod(l, 11) == 0) im(i, j, k) = 0.5_dp*eps
          if (mod(l, 13) == 0) re(i, j, k) = -0.5_dp
          if (mod(l, 17) == 0) im(i, j, k) = -0.25_dp*eps
          if (mod(l, 19) == 0) re(i, j, k) = 2._dp*eps
          if (mod(l, 23) == 0) im(i, j, k) = -0.75_dp
        end do
      end do
    end do
    allocate (w_d(n1, n2, n3))
    w_d = cmplx(re, im, kind=dp)
  end subroutine random_waves

  subroutine random_coeffs(ax, bx, ay, by, az, bz, seed)
    real(dp), device, allocatable, intent(out) :: ax(:), bx(:), ay(:), &
                                                  by(:), az(:), bz(:)
    integer, value :: seed

    real(dp) :: h(n_coef, 6)

    call fill_random(h, size(h), seed)
    allocate (ax(n_coef), bx(n_coef), ay(n_coef), by(n_coef), az(n_coef), &
              bz(n_coef))
    ax = h(:, 1); bx = h(:, 2); ay = h(:, 3)
    by = h(:, 4); az = h(:, 5); bz = h(:, 6)
  end subroutine random_coeffs

  subroutine postprocess_000_case(nx, ny, nz, ny_spec, y_sp_st)
    !! process_spectral_000 on a y slab starting at y_sp_st
    integer, value :: nx, ny, nz, ny_spec, y_sp_st

    complex(dp), device, allocatable :: ref_d(:, :, :), new_d(:, :, :), &
                                        w_d(:, :, :)
    real(dp), device, allocatable :: ax(:), bx(:), ay(:), by(:), az(:), bz(:)
    integer :: nx_spec

    nx_spec = nx/2 + 1
    call random_cplx(ref_d, nx_spec + 2, ny_spec + 1, nz + 1, 301)
    allocate (new_d, mold=ref_d)
    new_d = ref_d
    call random_waves(w_d, nx_spec + 1, ny_spec + 2, nz, 311)
    call random_coeffs(ax, bx, ay, by, az, bz, 321)

    call legacy_process_spectral_000<<<dim3((ny_spec - 1)/16 + 1, nz, 1), & !&
                                       16>>>(ref_d, w_d, nx_spec, ny_spec, &
                                             y_sp_st, nx, ny, nz, ax, bx, &
                                             ay, by, az, bz)
    call check_cuda(x3d2_cuda_process_spectral_000( &
                    new_d, size(new_d, 1), size(new_d, 2), w_d, &
                    size(w_d, 1), size(w_d, 2), nx_spec, ny_spec, nz, &
                    y_sp_st, nx, ny, nz, ax, bx, ay, by, az, bz), &
                    'x3d2_cuda_process_spectral_000')
    call compare_cplx('spectral: process_spectral_000', ref_d, new_d, &
                      size(ref_d))
  end subroutine postprocess_000_case

  subroutine postprocess_010_case(nx, ny_spec, nz, y_sp_st)
    !! process_spectral_010, the single rank kernel (also the 100 case)
    integer, value :: nx, ny_spec, nz, y_sp_st

    complex(dp), device, allocatable :: ref_d(:, :, :), new_d(:, :, :), &
                                        w_d(:, :, :)
    real(dp), device, allocatable :: ax(:), bx(:), ay(:), by(:), az(:), bz(:)
    integer :: nx_spec, ny

    nx_spec = nx/2 + 1
    ny = ny_spec + y_sp_st
    call random_cplx(ref_d, nx_spec + 2, ny_spec + 1, nz + 1, 331)
    allocate (new_d, mold=ref_d)
    new_d = ref_d
    call random_waves(w_d, nx_spec + 1, ny_spec + 2, nz, 341)
    call random_coeffs(ax, bx, ay, by, az, bz, 351)

    call legacy_process_spectral_010<<<dim3((nx_spec - 1)/16 + 1, nz, 1), & !&
                                       16>>>(ref_d, w_d, nx_spec, ny_spec, &
                                             y_sp_st, nx, ny, nz, ax, bx, &
                                             ay, by, az, bz)
    call check_cuda(x3d2_cuda_process_spectral_010( &
                    new_d, size(new_d, 1), size(new_d, 2), w_d, &
                    size(w_d, 1), size(w_d, 2), nx_spec, ny_spec, nz, &
                    y_sp_st, nx, ny, nz, ax, bx, ay, by, az, bz), &
                    'x3d2_cuda_process_spectral_010')
    call compare_cplx('spectral: process_spectral_010', ref_d, new_d, &
                      size(ref_d))
  end subroutine postprocess_010_case

  subroutine postprocess_010_slab_case(nx, ny_spec, nz, n_k, z_off, &
                                       y_sp_st)
    !! process_spectral_010_fw then _bw on a z block starting at z_off
    integer, value :: nx, ny_spec, nz, n_k, z_off, y_sp_st

    complex(dp), device, allocatable :: ref_d(:, :, :), new_d(:, :, :)
    real(dp), device, allocatable :: ax(:), bx(:), ay(:), by(:), az(:), bz(:)
    integer :: nx_spec, ny

    nx_spec = nx/2 + 1
    ny = ny_spec + y_sp_st
    call random_cplx(ref_d, nx_spec + 2, ny_spec + 1, n_k + 1, 361)
    allocate (new_d, mold=ref_d)
    new_d = ref_d
    call random_coeffs(ax, bx, ay, by, az, bz, 371)

    call legacy_process_spectral_010_fw<<<dim3((nx_spec - 1)/16 + 1, & !&
                                               n_k, 1), 16>>>( &
      ref_d, nx_spec, ny_spec, y_sp_st, z_off, nx, ny, nz, ax, bx, ay, by, &
      az, bz)
    call check_cuda(x3d2_cuda_process_spectral_010_fw( &
                    new_d, size(new_d, 1), size(new_d, 2), nx_spec, &
                    ny_spec, n_k, y_sp_st, z_off, nx, ny, nz, ax, bx, ay, &
                    by, az, bz), 'x3d2_cuda_process_spectral_010_fw')
    call compare_cplx('spectral: process_spectral_010_fw', ref_d, new_d, &
                      size(ref_d))

    call legacy_process_spectral_010_bw<<<dim3((nx_spec - 1)/16 + 1, & !&
                                               n_k, 1), 16>>>( &
      ref_d, nx_spec, ny_spec, y_sp_st, z_off, nx, ny, nz, ax, bx, ay, by, &
      az, bz)
    call check_cuda(x3d2_cuda_process_spectral_010_bw( &
                    new_d, size(new_d, 1), size(new_d, 2), nx_spec, &
                    ny_spec, n_k, y_sp_st, z_off, nx, nz, ax, bx, ay, by, &
                    az, bz), 'x3d2_cuda_process_spectral_010_bw')
    call compare_cplx('spectral: process_spectral_010_bw', ref_d, new_d, &
                      size(ref_d))
  end subroutine postprocess_010_slab_case

  subroutine poisson_010_case(nx, ny, nz, n_k, z_off, off, inc)
    !! process_spectral_010_poisson: the odd (off 0) and even (off 1)
    !! sweeps of the symmetric case with inc 2, and the full sweep with
    !! inc 1. Zero and tiny diagonals take the eps guarded branches.
    integer, value :: nx, ny, nz, n_k, z_off, off, inc

    complex(dp), device, allocatable :: ref_d(:, :, :), new_d(:, :, :)
    real(dp), allocatable :: a(:, :, :, :)
    real(dp), device, allocatable :: re_ref(:, :, :, :), im_ref(:, :, :, :), &
                                     re_new(:, :, :, :), im_new(:, :, :, :)
    integer :: nx_spec, n

    nx_spec = nx/2 + 1
    n = ny
    if (inc == 2) n = ny/2
    call random_cplx(ref_d, nx_spec + 2, ny + 1, n_k + 1, 381 + off)
    allocate (new_d, mold=ref_d)
    new_d = ref_d

    allocate (a(nx_spec + 1, n + 1, n_k + 1, 5))
    call fill_random(a, size(a), 391 + off)
    a(:, :, :, 3) = a(:, :, :, 3) + 2.5_dp
    a(2, 1, 1, 3) = 0._dp
    a(3, n - 1, 1, 3) = 0._dp
    a(4, 2, 2, 3) = 0.25_dp*epsilon(1._dp)
    allocate (re_ref, source=a)
    allocate (re_new, source=a)
    call fill_random(a, size(a), 393 + off)
    a(:, :, :, 3) = a(:, :, :, 3) - 2.5_dp
    a(5, 1, 1, 3) = 0._dp
    a(6, n - 1, 2, 3) = -0.5_dp*epsilon(1._dp)
    allocate (im_ref, source=a)
    allocate (im_new, source=a)

    call legacy_process_spectral_010_poisson<<<dim3((nx_spec - 1)/16 + 1, & !&
                                                    n_k, 1), 16>>>( &
      ref_d, re_ref, im_ref, off, inc, nx_spec, n, z_off, nx, ny, nz)
    call check_cuda(x3d2_cuda_process_spectral_010_poisson( &
                    new_d, size(new_d, 1), size(new_d, 2), re_new, im_new, &
                    size(re_new, 1), size(re_new, 2), size(re_new, 3), &
                    off, inc, nx_spec, n, n_k, z_off, nx, nz), &
                    'x3d2_cuda_process_spectral_010_poisson')
    call compare_cplx('spectral: process_spectral_010_poisson', ref_d, &
                      new_d, size(ref_d))
    call compare('spectral: process_spectral_010_poisson a_re', re_ref, &
                 re_new, size(re_ref))
    call compare('spectral: process_spectral_010_poisson a_im', im_ref, &
                 im_new, size(im_ref))
  end subroutine poisson_010_case

  subroutine staged_case(nx, ny_spec, nz, y_sp_st)
    !! The three staged launches of the dim2 mirror postprocess. With
    !! y_sp_st = 0 the slab holds global mode 1, which is left alone.
    integer, value :: nx, ny_spec, nz, y_sp_st

    complex(dp), device, allocatable :: ref_d(:, :, :), new_d(:, :, :), &
                                        w_d(:, :, :), m_d(:, :, :), &
                                        mp_d(:, :, :)
    real(dp), device, allocatable :: ax(:), bx(:), ay(:), by(:), az(:), bz(:)
    integer :: nx_spec, ny

    nx_spec = nx/2 + 1
    ny = 2*ny_spec
    call random_cplx(ref_d, nx_spec + 2, ny_spec + 1, nz + 1, 401)
    allocate (new_d, mold=ref_d)
    new_d = ref_d
    call random_cplx(m_d, nx_spec + 1, ny_spec + 2, nz + 1, 411)
    call random_cplx(mp_d, nx_spec + 2, nz + 1, 1, 421)
    call random_waves(w_d, nx_spec + 1, ny_spec + 2, nz, 431)
    call random_coeffs(ax, bx, ay, by, az, bz, 441)

    call legacy_process_spectral_fw<<<dim3((nx_spec - 1)/16 + 1, nz, 1), & !&
                                      16>>>(ref_d, nx_spec, ny_spec, nx, ny, &
                                            nz, ax, bx, az, bz)
    call check_cuda(x3d2_cuda_process_spectral_fw( &
                    new_d, size(new_d, 1), size(new_d, 2), nx_spec, &
                    ny_spec, nz, nx, ny, nz, ax, bx, az, bz), &
                    'x3d2_cuda_process_spectral_fw')
    call compare_cplx('spectral: process_spectral_fw', ref_d, new_d, &
                      size(ref_d))

    call legacy_process_spectral_pair_fw<<<dim3((nx_spec - 1)/16 + 1, & !&
                                                nz, 1), 16>>>( &
      ref_d, m_d, mp_d(:, :, 1), w_d, nx_spec, ny_spec, y_sp_st, nx, nz, &
      ay, by)
    call check_cuda(x3d2_cuda_process_spectral_pair_fw( &
                    new_d, size(new_d, 1), size(new_d, 2), m_d, &
                    size(m_d, 1), size(m_d, 2), mp_d, size(mp_d, 1), w_d, &
                    size(w_d, 1), size(w_d, 2), nx_spec, ny_spec, nz, &
                    y_sp_st, nx, nz, ay, by), &
                    'x3d2_cuda_process_spectral_pair_fw')
    call compare_cplx('spectral: process_spectral_pair_fw', ref_d, new_d, &
                      size(ref_d))

    call legacy_process_spectral_pair_bw<<<dim3((nx_spec - 1)/16 + 1, & !&
                                                nz, 1), 16>>>( &
      ref_d, m_d, mp_d(:, :, 1), nx_spec, ny_spec, y_sp_st, nx, nz, ax, bx, &
      ay, by, az, bz)
    call check_cuda(x3d2_cuda_process_spectral_pair_bw( &
                    new_d, size(new_d, 1), size(new_d, 2), m_d, &
                    size(m_d, 1), size(m_d, 2), mp_d, size(mp_d, 1), &
                    nx_spec, ny_spec, nz, y_sp_st, nx, nz, ax, bx, ay, by, &
                    az, bz), 'x3d2_cuda_process_spectral_pair_bw')
    call compare_cplx('spectral: process_spectral_pair_bw', ref_d, new_d, &
                      size(ref_d))
  end subroutine staged_case

  subroutine chain_110_case(nz, nx, ny, x_sp_st, y_sp_st)
    !! The seven single rank 110 launches in order, compared after each.
    !! An even nx has a Nyquist mode that pairs with itself.
    integer, value :: nz, nx, ny, x_sp_st, y_sp_st

    complex(dp), device, allocatable :: ref_d(:, :, :), new_d(:, :, :), &
                                        w_d(:, :, :)
    real(dp), device, allocatable :: ax(:), bx(:), ay(:), by(:), az(:), bz(:)
    integer :: nz_h, n1, n2
    type(dim3) :: grid

    nz_h = nz/2 + 1
    call random_cplx(ref_d, nz_h + 1, nx + 2, ny + 1, 451)
    allocate (new_d, mold=ref_d)
    new_d = ref_d
    n1 = size(new_d, 1); n2 = size(new_d, 2)
    call random_waves(w_d, nz_h + 2, nx + 1, ny, 461)
    call random_coeffs(ax, bx, ay, by, az, bz, 471)
    grid = dim3((nx - 1)/16 + 1, ny, 1)

    call legacy_110_norm_z<<<grid, 16>>>(ref_d, nz_h, nx, ny, nz, nx + 2, & !&
                                         ny + 1, az, bz)
    call check_cuda(x3d2_cuda_process_spectral_110_norm_z( &
                    new_d, n1, n2, nz_h, nx, ny, nz, nx + 2, ny + 1, az, &
                    bz), 'x3d2_cuda_process_spectral_110_norm_z')
    call compare_cplx('spectral: 110_norm_z', ref_d, new_d, size(ref_d))

    call legacy_110_x_pair_fw<<<grid, 16>>>(ref_d, nz_h, nx, ny, x_sp_st, & !&
                                            ax, bx)
    call check_cuda(x3d2_cuda_process_spectral_110_x_pair_fw( &
                    new_d, n1, n2, nz_h, nx, ny, x_sp_st, ax, bx), &
                    'x3d2_cuda_process_spectral_110_x_pair_fw')
    call compare_cplx('spectral: 110_x_pair_fw', ref_d, new_d, size(ref_d))

    call legacy_110_y_pair_fw<<<grid, 16>>>(ref_d, nz_h, nx, ny, y_sp_st, & !&
                                            ay, by)
    call check_cuda(x3d2_cuda_process_spectral_110_y_pair_fw( &
                    new_d, n1, n2, nz_h, nx, ny, y_sp_st, ay, by), &
                    'x3d2_cuda_process_spectral_110_y_pair_fw')
    call compare_cplx('spectral: 110_y_pair_fw', ref_d, new_d, size(ref_d))

    call legacy_110_poisson<<<grid, 16>>>(ref_d, w_d, nz_h, nx, ny)
    call check_cuda(x3d2_cuda_process_spectral_110_poisson( &
                    new_d, n1, n2, w_d, size(w_d, 1), size(w_d, 2), nz_h, &
                    nx, ny), 'x3d2_cuda_process_spectral_110_poisson')
    call compare_cplx('spectral: 110_poisson', ref_d, new_d, size(ref_d))

    call legacy_110_y_pair_bw<<<grid, 16>>>(ref_d, nz_h, nx, ny, y_sp_st, & !&
                                            ay, by)
    call check_cuda(x3d2_cuda_process_spectral_110_y_pair_bw( &
                    new_d, n1, n2, nz_h, nx, ny, y_sp_st, ay, by), &
                    'x3d2_cuda_process_spectral_110_y_pair_bw')
    call compare_cplx('spectral: 110_y_pair_bw', ref_d, new_d, size(ref_d))

    call legacy_110_x_pair_bw<<<grid, 16>>>(ref_d, nz_h, nx, ny, x_sp_st, & !&
                                            ax, bx)
    call check_cuda(x3d2_cuda_process_spectral_110_x_pair_bw( &
                    new_d, n1, n2, nz_h, nx, ny, x_sp_st, ax, bx), &
                    'x3d2_cuda_process_spectral_110_x_pair_bw')
    call compare_cplx('spectral: 110_x_pair_bw', ref_d, new_d, size(ref_d))

    call legacy_110_z_bw<<<grid, 16>>>(ref_d, nz_h, nx, ny, az, bz)
    call check_cuda(x3d2_cuda_process_spectral_110_z_bw( &
                    new_d, n1, n2, nz_h, nx, ny, az, bz), &
                    'x3d2_cuda_process_spectral_110_z_bw')
    call compare_cplx('spectral: 110_z_bw', ref_d, new_d, size(ref_d))
  end subroutine chain_110_case

  subroutine mirror_110_case(nz, nx_l, ny, x_sp_st)
    !! The mirror-aware x pair split and recombination of several ranks.
    !! With x_sp_st = 0 the slab holds global mode 1, which is left alone.
    integer, value :: nz, nx_l, ny, x_sp_st

    complex(dp), device, allocatable :: ref_d(:, :, :), new_d(:, :, :), &
                                        m_d(:, :, :), p_d(:, :, :)
    real(dp), device, allocatable :: ax(:), bx(:), ay(:), by(:), az(:), bz(:)
    integer :: nz_h, n1, n2
    type(dim3) :: grid

    nz_h = nz/2 + 1
    call random_cplx(ref_d, nz_h + 1, nx_l + 2, ny + 1, 481)
    allocate (new_d, mold=ref_d)
    new_d = ref_d
    n1 = size(new_d, 1); n2 = size(new_d, 2)
    call random_cplx(m_d, nz_h + 2, nx_l + 1, ny + 1, 491)
    call random_cplx(p_d, nz_h + 3, ny + 1, 1, 501)
    call random_coeffs(ax, bx, ay, by, az, bz, 511)
    grid = dim3((nx_l - 1)/16 + 1, ny, 1)

    call legacy_110_x_pair_fw_mirror<<<grid, 16>>>( & !&
      ref_d, m_d, p_d(:, :, 1), nz_h, nx_l, ny, x_sp_st, ax, bx)
    call check_cuda(x3d2_cuda_process_spectral_110_x_pair_fw_mirror( &
                    new_d, n1, n2, m_d, size(m_d, 1), size(m_d, 2), p_d, &
                    size(p_d, 1), nz_h, nx_l, ny, x_sp_st, ax, bx), &
                    'x3d2_cuda_process_spectral_110_x_pair_fw_mirror')
    call compare_cplx('spectral: 110_x_pair_fw_mirror', ref_d, new_d, &
                      size(ref_d))

    call legacy_110_x_pair_bw_mirror<<<grid, 16>>>( & !&
      ref_d, m_d, p_d(:, :, 1), nz_h, nx_l, ny, x_sp_st, ax, bx)
    call check_cuda(x3d2_cuda_process_spectral_110_x_pair_bw_mirror( &
                    new_d, n1, n2, m_d, size(m_d, 1), size(m_d, 2), p_d, &
                    size(p_d, 1), nz_h, nx_l, ny, x_sp_st, ax, bx), &
                    'x3d2_cuda_process_spectral_110_x_pair_bw_mirror')
    call compare_cplx('spectral: 110_x_pair_bw_mirror', ref_d, new_d, &
                      size(ref_d))
  end subroutine mirror_110_case

  subroutine compare_cplx(name, ref_d, new_d, n)
    !! Bitwise comparison of n complex values, as 2n reals
    character(*), intent(in) :: name
    complex(dp), device, intent(in) :: ref_d(*), new_d(*)
    integer, intent(in) :: n

    complex(dp), allocatable :: ref(:), new(:)
    real(dp), device, allocatable :: ref_r(:), new_r(:)

    allocate (ref(n), new(n))
    ref = ref_d(1:n)
    new = new_d(1:n)
    allocate (ref_r(2*n), new_r(2*n))
    ref_r = transfer(ref, 1._dp, 2*n)
    new_r = transfer(new, 1._dp, 2*n)
    call compare(name, ref_r, new_r, 2*n)
  end subroutine compare_cplx

end module m_cuda_ab_spectral
