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
    x3d2_cuda_undo_periodicity_xy, x3d2_cuda_pack_spectral_plane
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
    legacy_pack_spectral_plane => pack_spectral_plane
  use m_cuda_ab_util, only: fill_random, compare

  implicit none

  private
  public :: ab_spectral

  real(dp), parameter :: junk = 1.e6_dp

contains

  subroutine ab_spectral()
    call copy_cases(13, 37, 5)
    call transpose_110_cases(13, 37, 5)
    call transpose_110_cases(12, 37, 6)
    call slab_cases(7, 5, 3, 3)
    call slab_cases(6, 4, 2, 3)
    call periodicity_cases(13, 37, 5)
    call periodicity_cases(12, 36, 4)
    call plane_case(13, 5)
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
