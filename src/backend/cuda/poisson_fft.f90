module m_cuda_poisson_fft
  use iso_c_binding, only: c_loc, c_ptr, c_null_ptr, c_f_pointer, c_int, &
                           c_long_long
  use m_mpi, only: MPI_COMM_WORLD, MPI_COMPLEX, MPI_DOUBLE_COMPLEX, &
                   MPI_STATUS_IGNORE, MPI_Sendrecv, &
                   MPI_Alltoall

  use m_common, only: dp, CELL, is_sp, MPI_X3D2_DP
  use m_field, only: field_t
  use m_mesh
  use m_poisson_fft, only: poisson_fft_t, poisson_bc_code, fft_bc_class
  use m_tdsops, only: dirps_t

  use m_cuda_allocator, only: cuda_field_t
  use m_gpu_runtime, only: x3d2_gpu_stream_sync
  use m_cuda_memory, only: gpu_allocate, gpu_copy, gpu_zero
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
  use m_logger, only: log_info, log_warn, abort_run, check_mpi, str
  use m_cuda_errors, only: check_cuda, check_cufft
  use m_cuda_fft, only: x3d2_fft_create, x3d2_fft_alloc, x3d2_fft_real, &
                        x3d2_fft_spectral, x3d2_fft_forward, x3d2_fft_backward

  implicit none

  type, abstract, extends(poisson_fft_t) :: cuda_poisson_fft_t
    !! FFT based Poisson solver, the state and the plain transform that
    !! every boundary condition case shares. Each case extends this type
    !! with its own buffers, see cuda_poisson_000_t to cuda_poisson_11x_t.

    !> Local domain sized array storing the spectral equivalence constants
    complex(dp), device, allocatable, dimension(:, :, :) :: waves_dev
    !> Wave numbers in x, y, and z
    real(dp), device, allocatable, dimension(:) :: ax_dev, bx_dev, &
                                                   ay_dev, by_dev, &
                                                   az_dev, bz_dev
    !> The forward and backward transforms and their buffers (fft.cu)
    type(c_ptr) :: fft = c_null_ptr

    !> Flag to indicate whether cuFFTMp is used
    logical :: use_cufftmp = .true.

    !> The real input and output of the transform, and its complex spectrum
    !> (nx_spec, ny_spec, nz_spec). On cuFFTMp both view the descriptor
    !> buffer, which the transform works in in place, and the real view is
    !> the padded local slab (2*(n1/2 + 1), n2, n3). On plain cuFFT they are
    !> two buffers, the real one unpadded. create_plans sets them.
    real(dp), pointer, contiguous, &
      dimension(:, :, :) :: r_view => null()
    complex(dp), pointer, contiguous, &
      dimension(:, :, :) :: c_view => null()
    !> dim2 mirror of the local spectral slab, used by the 010, 100 and 110
    !> cases to reach the paired split partner that lives on another rank.
    !> Only init_dim2_mirror allocates it. The stretched 010 case on multiple
    !> ranks does not allocate it. init_cuda decides the cuFFTMp requirement
    !> from the case and the rank count, not from the allocation status.
    complex(dp), pointer, contiguous, dimension(:, :, :) :: &
      c_mirror_dev => null()
    !> Staging copy of the local slab, sent in place of c_view itself.
    !> In the cuFFTMp path c_view points into the descriptor buffer,
    !> which is cufftXtMalloc memory and therefore lives in the NVSHMEM
    !> symmetric heap. UCX does not reliably classify such a pointer as
    !> device memory: when it falls back to the host CMA transport it calls
    !> process_vm_readv on it and the job aborts with EFAULT. Copying into
    !> ordinary device memory first makes the exchange independent of which
    !> transport UCX happens to select.
    complex(dp), pointer, contiguous, dimension(:, :, :) :: &
      c_slab_send_dev => null()
    !> The single dim2 plane that falls outside the mirrored slab
    complex(dp), pointer, contiguous, dimension(:, :) :: &
      c_plane_send_dev => null(), c_plane_recv_dev => null()
    !> Ranks holding the mirror slab and the extra mirror plane
    integer :: mirror_slab_rank = 0, mirror_plane_rank = 0
    !> All-to-all buffers of the slab redistribution, sized
    !> (nz_l, nx, ny_l, nproc). The 110 case moves the field between the
    !> physical Z-slab (nx, ny, nz_l) and the cuFFTMp Y-slab
    !> (2*(nz/2+1), nx, ny_l). The stretched 010 case moves the spectral
    !> field between the cuFFTMp Y-slab and a Z-slab, with nx = 2*nx_spec
    !> on the real view. Ordinary device memory, for the same reason as
    !> c_slab_send_dev.
    real(dp), device, allocatable, dimension(:, :, :, :) :: r_a2a_send_dev, &
                                                            r_a2a_recv_dev
  contains
    procedure :: init => init_cuda
    procedure :: init_case
    procedure :: create_plans
    procedure :: init_dim2_mirror
    procedure :: fft_forward => fft_forward_cuda
    procedure :: fft_backward => fft_backward_cuda
    procedure :: exchange_dim2_mirror
  end type cuda_poisson_fft_t

  type, extends(cuda_poisson_fft_t) :: cuda_poisson_000_t
    !! Periodic in x, y and z
  contains
    procedure :: solve_poisson => solve_poisson_000_cuda
    procedure :: fft_postprocess => fft_postprocess_000_cuda
  end type cuda_poisson_000_t

  type, extends(cuda_poisson_fft_t) :: cuda_poisson_010_t
    !! Periodic in x and z, non-periodic in y, the only case that supports
    !! stretching in y
    !> Stretching operator matrices stores
    real(dp), device, allocatable, dimension(:, :, :, :) :: &
      store_a_odd_re_dev, store_a_odd_im_dev, &
      store_a_even_re_dev, store_a_even_im_dev, &
      store_a_re_dev, store_a_im_dev
    !> Stretching operator matrices
    real(dp), device, allocatable, dimension(:, :, :, :) :: &
      a_odd_re_dev, a_odd_im_dev, a_even_re_dev, a_even_im_dev, &
      a_re_dev, a_im_dev
    !> On multiple ranks the stretched y solve runs on the Z-slab
    !> (nx/2+1, ny, nz/nproc) of the spectral field, which holds whole y
    !> lines. The slab redistribution fills it from the cuFFTMp Y-slab.
    complex(dp), device, allocatable, dimension(:, :, :) :: c_zslab_dev
  contains
    procedure :: init_case => init_case_010
    procedure :: fft_postprocess => fft_postprocess_010_cuda
    procedure :: enforce_periodicity => enforce_periodicity_y_cuda
    procedure :: undo_periodicity => undo_periodicity_y_cuda
    procedure :: redistribute_010_to_zslab
    procedure :: redistribute_010_to_yslab
  end type cuda_poisson_010_t

  type, extends(cuda_poisson_fft_t) :: cuda_poisson_100_t
    !! Non-periodic in x, periodic in y and z
  contains
    procedure :: init_case => init_case_100
    procedure :: fft_forward => fft_forward_100_cuda
    procedure :: fft_backward => fft_backward_100_cuda
    procedure :: fft_postprocess => fft_postprocess_100_cuda
    procedure :: enforce_periodicity => enforce_periodicity_x_cuda
    procedure :: undo_periodicity => undo_periodicity_x_cuda
  end type cuda_poisson_100_t

  type, extends(cuda_poisson_fft_t) :: cuda_poisson_11x_t
    !! Non-periodic in x and y, and in z either periodic (110) or not (111).
    !! Like Incompact3d's poisson_11x, both cases share the (nz/2+1, nx, ny)
    !! spectral layout and postprocess. 111 folds z as well, inside the
    !! kernels that move the field into and out of the transform buffer
    !! (the transpose on one rank, the Y-slab unpack and pack on several),
    !! where z is whole, so the r2c transform stands in for a cosine
    !! transform; waves_set and the half-angle az, bz of a non-periodic z do
    !! the rest.
    !> Fold z on the way into the transform buffer, and unfold on the way
    !> out (111)
    logical :: fold_z = .false.
  contains
    procedure :: init_case => init_case_110
    procedure :: create_plans => create_plans_110
    procedure :: fft_forward => fft_forward_110_cuda
    procedure :: fft_backward => fft_backward_110_cuda
    procedure :: fft_postprocess => fft_postprocess_110_cuda
    procedure :: enforce_periodicity => enforce_periodicity_xy_cuda
    procedure :: undo_periodicity => undo_periodicity_xy_cuda
    procedure :: redistribute_110_to_yslab
    procedure :: redistribute_110_to_zslab
  end type cuda_poisson_11x_t

  private :: sync_or_abort, redistribution_alltoall, alloc_views, &
             redistribute_010_to_zslab, redistribute_010_to_yslab, &
             init_cuda, postprocess_dim2_mirror

  !> create_fft is deliberately public: the static memory estimator
  !> (m_cuda_memcheck_device, src/backend/cuda/memcheck_device.f90)
  !> calls it standalone (plans only, no mesh/case/fields) to capture the
  !> real cuFFT/cuFFTMp workspace size, instead of duplicating the plan
  !> creation a second time.

contains

  subroutine sync_or_abort(context)
    !! Waits for the default stream so that MPI can read the device buffers.
    !! `context` names the caller in the message printed on failure.
    implicit none

    character(len=*), intent(in) :: context

    call check_cuda(x3d2_gpu_stream_sync(), &
                    'CUDA synchronisation before the '//context)

  end subroutine sync_or_abort

  subroutine create_fft(fft, use_cufftmp, fft_n, label, work, stat, &
                        no_auto_alloc)
    !! Creates the forward and the backward FFT plan on the global plan
    !! dimensions fft_n, on cuFFTMp when use_cufftmp, falling back to plain
    !! cuFFT for both if cuFFTMp fails for either; use_cufftmp is then
    !! false. A failure of plain cuFFT stops the run, or with stat present
    !! returns its cuFFT code there, leaving nothing allocated. work gets
    !! the workspace sizes of the two plans in bytes. With no_auto_alloc
    !! true a cuFFTMp plan does not allocate its workspace. Shared by the
    !! solver init and the x3d2-memcheck probe; label is appended to the
    !! plan names in the messages.
    implicit none

    type(c_ptr), intent(out) :: fft
    logical, intent(inout) :: use_cufftmp
    integer, intent(in) :: fft_n(3)
    character(*), intent(in) :: label
    integer(c_long_long), optional, intent(out) :: work(2)
    integer, optional, intent(out) :: stat
    logical, optional, intent(in) :: no_auto_alloc

    integer(c_long_long) :: w(2)
    integer(c_int) :: used_mp, mp_err, mp_stage
    integer :: ierr, auto_alloc

    auto_alloc = 1
    if (present(no_auto_alloc)) then
      if (no_auto_alloc) auto_alloc = 0
    end if

    ! A build without MPI has no cuFFTMp: fft.cu then plans plain cuFFT
    ierr = x3d2_fft_create(fft, fft_n(1), fft_n(2), fft_n(3), &
                           merge(1, 0, use_cufftmp), MPI_COMM_WORLD, &
                           auto_alloc, w, used_mp, mp_err, mp_stage)
    if (mp_err /= 0) then
      if (mp_stage == 1) then
        call log_warn('cuFFTMp: MPI attach failed (error '//str(mp_err)//')')
      else
        call log_warn('cuFFTMp: Plan creation failed (error ' &
                      //str(mp_err)//')')
      end if
      call log_warn('Falling back to cuFFT')
    end if
    if (present(stat)) then
      stat = ierr
      if (ierr /= 0) return
    end if
    call check_cufft(ierr, '3D FFT plan generation'//label)

    use_cufftmp = used_mp == 1
    if (present(work)) work = w

  end subroutine create_fft

  pure function cuda_fft_decomp_reason(bc_code, cdims, nproc_dir) &
    result(reason)
    !! The reason the solver cannot run the BC class bc_code on the cell
    !! dimensions cdims and the decomposition nproc_dir, blank when it can.
    !! The text is the message the solver init aborts with. Shared by the
    !! solver init and x3d2-memcheck.
    implicit none

    integer, intent(in) :: bc_code
    integer, intent(in) :: cdims(3), nproc_dir(3)
    character(len=110) :: reason

    integer :: nproc

    reason = ''
    nproc = product(nproc_dir)
    if ((bc_code == FFT_BC_010 .or. bc_code == FFT_BC_100 &
         .or. fft_bc_is_11x(bc_code)) &
        .and. nproc > 1 .and. (nproc_dir(1) /= 1 .or. nproc_dir(2) /= 1)) then
      reason = 'The 010, 100, 110 and 111 cases on multiple ranks need a 1D &
               &z decomposition, nproc_dir must be [1, 1, nproc].'
    else if (bc_code == FFT_BC_010 .and. nproc > 1 &
             .and. mod(cdims(2), nproc_dir(3)) /= 0) then
      reason = 'The 010 case on multiple ranks needs the number of y &
               &cells to divide by the number of ranks.'
    else if (bc_code == FFT_BC_100 .and. nproc > 1 &
             .and. mod(cdims(1), nproc_dir(3)) /= 0) then
      reason = 'The 100 case on multiple ranks needs the number of x &
               &cells to divide by the number of ranks.'
    else if (fft_bc_is_11x(bc_code) .and. nproc > 1 &
             .and. (mod(cdims(1), nproc_dir(3)) /= 0 &
                    .or. mod(cdims(2), nproc_dir(3)) /= 0)) then
      reason = 'The 110 and 111 cases on multiple ranks need the number of &
               &x and y cells to divide by the number of ranks.'
    end if

  end function cuda_fft_decomp_reason

  pure subroutine cuda_fft_spectral_dims(bc_code, dims_glob, dims_loc, &
                                         nproc_dir, nrank_dir, n_spec, n_sp_st)
    !! The size n_spec and the offset n_sp_st of the local spectral pencil in
    !! the permuted state, for the BC class bc_code on the cell dimensions
    !! dims_glob and dims_loc, the decomposition nproc_dir and the rank
    !! position nrank_dir. A BC class the solver does not support gives
    !! zeros. Shared by the solver init and the x3d2-memcheck estimate.
    implicit none

    integer, intent(in) :: bc_code
    integer, intent(in) :: dims_glob(3), dims_loc(3)
    integer, intent(in) :: nproc_dir(3), nrank_dir(3)
    integer, intent(out) :: n_spec(3), n_sp_st(3)

    n_spec = 0
    n_sp_st = 0

    if (bc_code == FFT_BC_100) then
      n_spec(1) = dims_loc(2)/2 + 1
      n_spec(2) = dims_loc(1)/nproc_dir(3)
      n_spec(3) = dims_glob(3)

      n_sp_st(1) = 0
      n_sp_st(2) = dims_loc(1)/nproc_dir(3)*nrank_dir(3)
      n_sp_st(3) = 0

    else if (fft_bc_is_11x(bc_code)) then
      ! R2C Z-transpose: spectral array is (nz/2+1, nx, ny) on 1 rank.
      ! dim1 = Z R2C modes, dim2 = X spectrum, dim3 = Y full spectrum.
      ! On P ranks the cuFFTMp Y-slab transform shuffles the spectral
      ! output to split dim2 (X) instead of leaving it whole, same as the
      ! 100 case's dim2 split.
      n_spec(1) = dims_glob(3)/2 + 1
      if (product(nproc_dir) > 1) then
        n_spec(2) = dims_loc(1)/nproc_dir(3)
        n_sp_st(2) = dims_loc(1)/nproc_dir(3)*nrank_dir(3)
      else
        n_spec(2) = dims_loc(1)
        n_sp_st(2) = 0
      end if
      n_spec(3) = dims_loc(2)

      n_sp_st(1) = 0
      n_sp_st(3) = 0

    else if (bc_code == FFT_BC_010 .or. bc_code == FFT_BC_000) then
      n_spec(1) = dims_loc(1)/2 + 1
      n_spec(2) = dims_loc(2)/nproc_dir(3)
      n_spec(3) = dims_glob(3)

      n_sp_st(1) = 0
      n_sp_st(2) = dims_loc(2)/nproc_dir(3)*nrank_dir(3)
      n_sp_st(3) = 0
    end if

  end subroutine cuda_fft_spectral_dims

  pure subroutine cuda_fft_plan_setup(bc_code, dims_glob, dims_loc, fft_n, &
                                      fft_n_loc)
    !! The cuFFT plan dimensions of a BC class. The 100 case
    !! transposes X<->Y and runs the FFT on (ny, nx, nz), the 110 and 111
    !! cases transpose to (nz, nx, ny) with R2C along Z, and the 000 and 010
    !! cases
    !! run it on (nx, ny, nz). fft_n holds the global plan dimensions and
    !! fft_n_loc the local extents of the first two. Shared by the solver
    !! init and the x3d2-memcheck probe.
    implicit none

    integer, intent(in) :: bc_code
    integer, intent(in) :: dims_glob(3), dims_loc(3)
    integer, intent(out) :: fft_n(3), fft_n_loc(2)

    if (bc_code == FFT_BC_100) then
      ! 100: transpose X<->Y, FFT on (ny, nx, nz)
      fft_n = [dims_glob(2), dims_glob(1), dims_glob(3)]
      fft_n_loc = [dims_loc(2), dims_loc(1)]
    else if (fft_bc_is_11x(bc_code)) then
      ! 110, 111: transpose to (nz, nx, ny), R2C along Z
      fft_n = [dims_glob(3), dims_glob(1), dims_glob(2)]
      fft_n_loc = [dims_glob(3), dims_loc(1)]
    else
      ! 000, 010: FFT on (nx, ny, nz)
      fft_n = dims_glob
      fft_n_loc = [dims_loc(1), dims_loc(2)]
    end if

  end subroutine cuda_fft_plan_setup

  subroutine create_cuda_poisson_fft(poisson_fft, mesh, xdirps, ydirps, &
                                     zdirps, lowmem)
    !! Allocates the solver type of the mesh's boundary condition case and
    !! initialises it.
    implicit none

    class(poisson_fft_t), pointer, intent(out) :: poisson_fft
    type(mesh_t), target, intent(in) :: mesh
    type(dirps_t), intent(in) :: xdirps, ydirps, zdirps
    logical, optional, intent(in) :: lowmem

    select case (poisson_bc_code(mesh%grid%periodic_BC))
    case ('000')
      allocate (cuda_poisson_000_t :: poisson_fft)
    case ('010')
      allocate (cuda_poisson_010_t :: poisson_fft)
    case ('100')
      allocate (cuda_poisson_100_t :: poisson_fft)
    case ('110', '111')
      allocate (cuda_poisson_11x_t :: poisson_fft)
    case default
      call abort_run('Requested BCs are not supported in FFT-based Poisson &
                     &solver!')
    end select

    select type (poisson_fft)
    class is (cuda_poisson_fft_t)
      call poisson_fft%init(mesh, xdirps, ydirps, zdirps, lowmem)
    end select

  end subroutine create_cuda_poisson_fft

  subroutine init_cuda(self, mesh, xdirps, ydirps, zdirps, lowmem)
    implicit none

    class(cuda_poisson_fft_t) :: self
    type(mesh_t), target, intent(in) :: mesh
    type(dirps_t), intent(in) :: xdirps, ydirps, zdirps
    logical, optional, intent(in) :: lowmem

    integer :: nx, ny, nz

    character(len=110) :: reason

    integer :: dims_glob(3), dims_loc(3), n_spec(3), n_sp_st(3)
    integer :: n_blk(3), blk_st(3)
    integer :: fft_n(3), fft_n_loc(2)
    integer :: fft_bc

    ! Set ahead of everything else, base_init reads it
    self%bc_code = poisson_bc_code(mesh%grid%periodic_BC)

    ! The decomposition checks, the spectral extents and the plan setup are
    ! the helpers x3d2-memcheck shares, so the estimate follows the solver.
    ! They take the case from self%bc_code, not from mesh%grid%bc_code, so
    ! the solver classifies the BCs in one place.
    fft_bc = fft_bc_class(self%bc_code)

    ! 1D decomposition along Z in real domain, and along Y in spectral space
    if (mesh%par%nproc_dir(2) /= 1) &
      call log_warn('nproc_dir in y-dir must be 1')
    dims_glob = mesh%get_global_dims(CELL)
    dims_loc = mesh%get_dims(CELL)
    reason = cuda_fft_decomp_reason(fft_bc, dims_loc, &
                                    mesh%par%nproc_dir)
    if (len_trim(reason) > 0) call abort_run(trim(reason))

    ! Work out the spectral dimensions in the permuted state
    call cuda_fft_spectral_dims(fft_bc, dims_glob, dims_loc, &
                                mesh%par%nproc_dir, mesh%par%nrank_dir, &
                                n_spec, n_sp_st)

    ! On multiple ranks the 010 case moves the spectral field to z-slabs to
    ! solve the stretched y system, and the tests check only top-bottom
    ! stretching there. Stop ahead of base_init, which builds the stretching
    ! matrices.
    if (self%bc_code == '010' .and. mesh%geo%stretched(2) &
        .and. mesh%par%nproc > 1 &
        .and. trim(mesh%geo%stretching(2)) /= 'top-bottom') then
      call abort_run('The 010 case on multiple ranks supports only &
                     &top-bottom y stretching.')
    end if

    ! The z-slabs of the stretched y solve split z evenly over the ranks
    if (self%bc_code == '010' .and. mesh%geo%stretched(2) &
        .and. mesh%par%nproc > 1 &
        .and. mod(dims_glob(3), mesh%par%nproc) /= 0) then
      call abort_run('The 010 case with y stretching on multiple ranks &
                     &needs the number of z cells to divide by the number &
                     &of ranks.')
    end if

    ! The stretching matrices cover the local spectral pencil. On multiple
    ! ranks they cover the z-slab (nx/2+1, ny, nz/nproc) of this rank, where
    ! the stretched y solve runs.
    n_blk = n_spec
    blk_st = n_sp_st
    if (mesh%par%nproc > 1) then
      n_blk = [n_spec(1), dims_glob(2), dims_glob(3)/mesh%par%nproc]
      blk_st = [0, 0, n_blk(3)*mesh%par%nrank]
    end if

    call self%base_init(mesh, xdirps, ydirps, zdirps, n_spec, n_sp_st, &
                        n_blk, blk_st)

    nx = self%nx_glob
    ny = self%ny_glob
    nz = self%nz_glob

    ! Determine FFT plan dimensions and types
    call cuda_fft_plan_setup(fft_bc, dims_glob, dims_loc, fft_n, fft_n_loc)

    allocate (self%waves_dev(self%nx_spec, self%ny_spec, self%nz_spec))
    self%waves_dev = self%waves

    allocate (self%ax_dev(nx), self%bx_dev(nx))
    allocate (self%ay_dev(ny), self%by_dev(ny))
    allocate (self%az_dev(nz), self%bz_dev(nz))
    self%ax_dev = self%ax; self%bx_dev = self%bx
    self%ay_dev = self%ay; self%by_dev = self%by
    self%az_dev = self%az; self%bz_dev = self%bz

    ! will store the a matrix coefficients in GPU memory if (.not. lowmem)
    ! and do a device-to-device copy at each iter. Otherwise copy from host.
    ! lowmem is .false. by default
    if (present(lowmem)) self%lowmem = lowmem

    ! Try cuFFTMp first, with automatic fallback to cuFFT if not supported
    self%use_cufftmp = .true.

    ! init_case must run before create_plans: the 010, 100 and 110 cases set up
    ! their device state there.
    call self%init_case(mesh)

    call self%create_plans(mesh, fft_n, fft_n_loc)

    ! use_cufftmp is only settled once create_fft has run, because plain
    ! cuFFT is a fallback taken inside it, so unlike the decomposition checks
    ! above this one cannot move ahead of the plans. The 010, 100 and 110
    ! cases need cuFFTMp on more than one rank.
    if (self%bc_code /= '000' &
        .and. mesh%par%nproc > 1 .and. (.not. self%use_cufftmp)) then
      call abort_run('The 010, 100, 110 and 111 cases on multiple ranks need &
                     &cuFFTMp, plain cuFFT cannot decompose the transform.')
    end if

  end subroutine init_cuda

  subroutine init_case(self, mesh)
    !! Sets up the device state of the case ahead of the FFT plans. The 000
    !! case needs nothing beyond the shared state.
    implicit none

    class(cuda_poisson_fft_t) :: self
    type(mesh_t), intent(in) :: mesh
  end subroutine init_case

  subroutine init_case_010(self, mesh)
    implicit none

    class(cuda_poisson_010_t) :: self
    type(mesh_t), intent(in) :: mesh

    integer :: nz_l

    ! The stretched solve on multiple ranks uses the z-slabs and the all to
    ! all buffers below, never the dim2 mirror.
    if (.not. (self%stretched_y .and. mesh%par%nproc > 1)) then
      call self%init_dim2_mirror(mesh)
    end if

    if (self%stretched_y .and. mesh%par%nproc > 1) then
      nz_l = self%nz_glob/mesh%par%nproc
      allocate (self%c_zslab_dev(self%nx_spec, self%ny_glob, nz_l))
      allocate (self%r_a2a_send_dev(nz_l, 2*self%nx_spec, self%ny_spec, &
                                    mesh%par%nproc))
      allocate (self%r_a2a_recv_dev(nz_l, 2*self%nx_spec, self%ny_spec, &
                                    mesh%par%nproc))
    end if

    ! if stretching in y is 'centred' or 'top-bottom'
    if (self%stretched_y .and. self%stretched_y_sym) then
      self%a_odd_re_dev = self%a_odd_re
      self%a_odd_im_dev = self%a_odd_im
      self%a_even_re_dev = self%a_even_re
      self%a_even_im_dev = self%a_even_im
      if (.not. self%lowmem) then
        self%store_a_odd_re_dev = self%a_odd_re
        self%store_a_odd_im_dev = self%a_odd_im
        self%store_a_even_re_dev = self%a_even_re
        self%store_a_even_im_dev = self%a_even_im
      end if
    !! if stretching in y is 'bottom'
    else if (self%stretched_y .and. (.not. self%stretched_y_sym)) then
      self%a_re_dev = self%a_re
      self%a_im_dev = self%a_im
      if (.not. self%lowmem) then
        self%store_a_re_dev = self%a_re
        self%store_a_im_dev = self%a_im
      end if
    end if

  end subroutine init_case_010

  subroutine init_case_100(self, mesh)
    implicit none

    class(cuda_poisson_100_t) :: self
    type(mesh_t), intent(in) :: mesh

    call self%init_dim2_mirror(mesh)

  end subroutine init_case_100

  subroutine init_case_110(self, mesh)
    implicit none

    class(cuda_poisson_11x_t) :: self
    type(mesh_t), intent(in) :: mesh

    self%fold_z = .not. self%periodic_z

    ! The Y-slab redistribution assumes every rank holds nz/nproc cells.
    ! The mesh splits the vertices, so a non-periodic z (111) has that only
    ! when its cell count divides by the number of ranks.
    if (mesh%par%nproc > 1 &
        .and. mod(self%nz_glob, mesh%par%nproc_dir(3)) /= 0) then
      call abort_run('The 110 and 111 cases on multiple ranks need the &
                     &number of z cells to divide by the number of ranks.')
    end if

    call self%init_dim2_mirror(mesh)

  end subroutine init_case_110

  subroutine init_dim2_mirror(self, mesh)
    !! The 010, 100 and 110 cases pair each dim2 spectral mode with its mirror,
    !! which cuFFTMp may place on another rank. Slab index r of P owns global
    !! dim2 modes [r*m + 1, (r + 1)*m] with m = ny_spec, and the mirror of
    !! that range is slab P - 1 - r shifted up by one plane, so the extra
    !! plane comes from slab P - r. Both partners are symmetric. A single
    !! rank holds every partner itself and allocates nothing.
    implicit none

    class(cuda_poisson_fft_t) :: self
    type(mesh_t), intent(in) :: mesh

    if (mesh%par%nproc == 1) return

    self%mirror_slab_rank = mesh%par%nproc_dir(3) - 1 - mesh%par%nrank_dir(3)
    self%mirror_plane_rank = mod(mesh%par%nproc_dir(3) &
                                 - mesh%par%nrank_dir(3), &
                                 mesh%par%nproc_dir(3))

    call gpu_allocate(self%c_mirror_dev, &
                      [self%nx_spec, self%ny_spec, self%nz_spec], &
                      'the dim2 mirror slab')
    call gpu_allocate(self%c_slab_send_dev, &
                      [self%nx_spec, self%ny_spec, self%nz_spec], &
                      'the dim2 mirror send slab')
    call gpu_allocate(self%c_plane_send_dev, [self%nx_spec, self%nz_spec], &
                      'the dim2 mirror send plane')
    call gpu_allocate(self%c_plane_recv_dev, [self%nx_spec, self%nz_spec], &
                      'the dim2 mirror plane')

  end subroutine init_dim2_mirror

  subroutine create_plans(self, mesh, fft_n, fft_n_loc)
    !! Standard R2C/C2R plans on the grid permuted into the spectral layout,
    !! with cuFFTMp fallback. This serves the 000, 010 and 100 cases. fft_n
    !! and fft_n_loc are the plan dimensions from cuda_fft_plan_setup.
    implicit none

    class(cuda_poisson_fft_t) :: self
    type(mesh_t), intent(in) :: mesh
    integer, intent(in) :: fft_n(3), fft_n_loc(2)

    call create_fft(self%fft, self%use_cufftmp, fft_n, '')

    ! cuFFTMp works in place in the padded local slab
    if (self%use_cufftmp) then
      call alloc_views(self, [2*(fft_n_loc(1)/2 + 1), fft_n_loc(2), &
                              self%nz_loc])
      call log_info('Using cuFFTMp for FFT')
    else
      call alloc_views(self, [fft_n_loc(1), fft_n_loc(2), self%nz_loc])
      call log_info('Using cuFFT for FFT')
    end if

  end subroutine create_plans

  subroutine create_plans_110(self, mesh, fft_n, fft_n_loc)
    !! R2C with Z-transpose, on (nz, nx, ny). A single rank keeps the plain
    !! cuFFT path; on multiple ranks cuFFTMp distributes the transform, and
    !! the physical Z-slab is redistributed into its Y-slab input through an
    !! MPI_Alltoall (see redistribute_110_to_yslab).
    implicit none

    class(cuda_poisson_11x_t) :: self
    type(mesh_t), intent(in) :: mesh
    integer, intent(in) :: fft_n(3), fft_n_loc(2)

    integer :: nx, ny, nz, ny_l

    nx = self%nx_glob
    ny = self%ny_glob
    nz = self%nz_glob

    self%use_cufftmp = mesh%par%nproc > 1

    call create_fft(self%fft, self%use_cufftmp, fft_n, ' (110)')

    if (self%use_cufftmp) then
      ! The real view is the cuFFTMp Y-slab (2*(nz/2+1), nx, ny_l)
      ny_l = ny/mesh%par%nproc_dir(3)
      call alloc_views(self, [2*(nz/2 + 1), nx, ny_l])

      ! All-to-all buffers between the physical Z-slab (nx, ny, nz_l) and
      ! the cuFFTMp Y-slab (nz, nx, ny_l), sized (nz_l, nx, ny_l, nproc).
      allocate (self%r_a2a_send_dev(self%nz_loc, nx, ny_l, &
                                    mesh%par%nproc_dir(3)))
      allocate (self%r_a2a_recv_dev(self%nz_loc, nx, ny_l, &
                                    mesh%par%nproc_dir(3)))

      call log_info('Using cuFFTMp R2C (Z-transpose) for FFT (110 case)')
    else
      ! Transposed real workspace (nz, nx, ny)
      call alloc_views(self, [nz, nx, ny])

      call log_info('Using cuFFT R2C (Z-transpose) for FFT (110 case)')
    end if

  end subroutine create_plans_110

  subroutine alloc_views(self, r_ext)
    !! Allocates the transform buffers and points r_view, with extents
    !! r_ext, and c_view at them
    implicit none

    class(cuda_poisson_fft_t) :: self
    integer, intent(in) :: r_ext(3)

    integer :: c_ext(3)

    c_ext = [self%nx_spec, self%ny_spec, self%nz_spec]
    ! The counts pass 2**31 on one GPU from about 1300**3
    call check_cufft(x3d2_fft_alloc(self%fft, &
                                    product(int(r_ext, c_long_long)), &
                                    product(int(c_ext, c_long_long))), &
                     'FFT buffer allocation')
    call c_f_pointer(x3d2_fft_real(self%fft), self%r_view, r_ext)
    call c_f_pointer(x3d2_fft_spectral(self%fft), self%c_view, c_ext)

  end subroutine alloc_views

  subroutine solve_poisson_000_cuda(self, f, temp)
    !! The 000 case has nothing to reorder, so it transforms f in place.
    implicit none

    class(cuda_poisson_000_t) :: self
    class(field_t), intent(inout) :: f, temp

    call self%fft_forward(f)
    call self%fft_postprocess
    call self%fft_backward(f)

  end subroutine solve_poisson_000_cuda

  subroutine fft_forward_110_cuda(self, f)
    !! Forward FFT for the 110 and 111 cases: transpose
    !! (nx,ny,nz)->(nz,nx,ny), folding z in 111, then R2C
    implicit none

    class(cuda_poisson_11x_t) :: self
    class(field_t), intent(in) :: f

    real(dp), pointer, contiguous :: padded_dev(:, :, :)

    select type (f)
    type is (cuda_field_t)
      padded_dev => f%data_d
    end select

    if (self%use_cufftmp) then
      ! Redistribute the physical Z-slab (nx, ny, nz_l) into the cuFFTMp
      ! Y-slab (2*(nz/2+1), nx, ny_l) through an MPI_Alltoall, in place of
      ! the local transpose the single rank path uses.
      call self%redistribute_110_to_yslab(padded_dev, self%r_view)
    else
      ! Transpose (nx, ny, nz) -> (nz, nx, ny)
      call check_cuda(x3d2_cuda_transpose_xyz_to_zxy( &
                      self%r_view, size(self%r_view, 1), &
                      size(self%r_view, 2), &
                      padded_dev, size(padded_dev, 1), size(padded_dev, 2), &
                      self%nx_loc, self%ny_loc, self%nz_loc, &
                      merge(1, 0, self%fold_z)), 'transpose_xyz_to_zxy')
    end if

    call check_cufft(x3d2_fft_forward(self%fft), &
                     'Forward R2C FFT (110 Z-transpose case)')

  end subroutine fft_forward_110_cuda

  subroutine fft_backward_110_cuda(self, f)
    !! Backward FFT for the 110 and 111 cases: C2R then transpose
    !! (nz,nx,ny)->(nx,ny,nz), unfolding z in 111
    implicit none

    class(cuda_poisson_11x_t) :: self
    class(field_t), intent(inout) :: f

    real(dp), pointer, contiguous :: padded_dev(:, :, :)

    select type (f)
    type is (cuda_field_t)
      padded_dev => f%data_d
    end select

    call check_cufft(x3d2_fft_backward(self%fft), &
                     'Backward C2R FFT (110 Z-transpose case)')

    ! ensure untouched padded/halo entries are deterministic
    call gpu_zero(padded_dev)

    if (self%use_cufftmp) then
      ! Redistribute the cuFFTMp Y-slab back into the physical Z-slab
      ! (nx, ny, nz_l) through an MPI_Alltoall, in place of the local
      ! transpose the single rank path uses.
      call self%redistribute_110_to_zslab(self%r_view, padded_dev)
    else
      ! Transpose (nz, nx, ny) -> (nx, ny, nz)
      call check_cuda(x3d2_cuda_transpose_zxy_to_xyz( &
                      padded_dev, size(padded_dev, 1), size(padded_dev, 2), &
                      self%r_view, size(self%r_view, 1), &
                      size(self%r_view, 2), &
                      self%nx_loc, self%ny_loc, self%nz_loc, &
                      merge(1, 0, self%fold_z)), 'transpose_zxy_to_xyz')
    end if
  end subroutine fft_backward_110_cuda

  subroutine redistribution_alltoall(self, count, slab)
    !! Syncs the device, then swaps the packed slab buffers between all
    !! ranks, count reals per rank pair. The slab text ('Y' or 'Z') names the
    !! target in the failure message.
    implicit none

    class(cuda_poisson_fft_t) :: self
    integer, intent(in) :: count
    character(len=*), intent(in) :: slab

    integer :: ierr_mpi

    ! Ordinary device memory, but still owed a sync before MPI reads it, for
    ! the same reason as the dim2 mirror exchange (see exchange_dim2_mirror).
    call sync_or_abort('slab redistribution')

#ifdef MPI
    call MPI_Alltoall(self%r_a2a_send_dev, count, MPI_X3D2_DP, &
                      self%r_a2a_recv_dev, count, MPI_X3D2_DP, &
                      MPI_COMM_WORLD, ierr_mpi)
#else
    call abort_run('The slab redistribution needs more than one rank, but &
                   &this build was configured without MPI')
#endif
    call check_mpi(ierr_mpi, 'The slab redistribution to the ' &
                   //slab//'-slab')
  end subroutine redistribution_alltoall

  subroutine redistribute_110_to_yslab(self, zslab, yslab)
    !! Redistributes the 110 field from the physical Z-slab (nx, ny, nz_l)
    !! to the cuFFTMp Y-slab real view (2*(nz/2+1), nx, ny_l), ahead of the
    !! forward transform. See the comment above pack_zslab_to_alltoall.
    implicit none

    class(cuda_poisson_11x_t) :: self
    real(dp), dimension(:, :, :), intent(in) :: zslab
    real(dp), dimension(:, :, :), intent(inout) :: yslab

    integer :: nx, ny_l, nz_l, nproc

    nx = self%nx_glob
    nz_l = self%nz_loc
    nproc = self%mesh%par%nproc_dir(3)
    ny_l = size(yslab, 3)

    call check_cuda(x3d2_cuda_pack_zslab_to_alltoall( &
                    self%r_a2a_send_dev, size(self%r_a2a_send_dev, 1), &
                    size(self%r_a2a_send_dev, 2), &
                    size(self%r_a2a_send_dev, 3), &
                    zslab, size(zslab, 1), size(zslab, 2), &
                    nx, ny_l, nz_l, nproc), 'pack_zslab_to_alltoall')

    call redistribution_alltoall(self, nz_l*nx*ny_l, 'Y')

    call check_cuda(x3d2_cuda_unpack_110_yslab( &
                    yslab, size(yslab, 1), size(yslab, 2), &
                    self%r_a2a_recv_dev, size(self%r_a2a_recv_dev, 1), &
                    size(self%r_a2a_recv_dev, 2), &
                    size(self%r_a2a_recv_dev, 3), &
                    nx, ny_l, nz_l, nproc, merge(1, 0, self%fold_z)), &
                    'unpack_110_yslab')

  end subroutine redistribute_110_to_yslab

  subroutine redistribute_110_to_zslab(self, yslab, zslab)
    !! Inverse of redistribute_110_to_yslab, after the backward transform.
    implicit none

    class(cuda_poisson_11x_t) :: self
    real(dp), dimension(:, :, :), intent(in) :: yslab
    real(dp), dimension(:, :, :), intent(inout) :: zslab

    integer :: nx, ny_l, nz_l, nproc

    nx = self%nx_glob
    nz_l = self%nz_loc
    nproc = self%mesh%par%nproc_dir(3)
    ny_l = size(yslab, 3)

    call check_cuda(x3d2_cuda_pack_110_yslab( &
                    self%r_a2a_send_dev, size(self%r_a2a_send_dev, 1), &
                    size(self%r_a2a_send_dev, 2), &
                    size(self%r_a2a_send_dev, 3), &
                    yslab, size(yslab, 1), size(yslab, 2), &
                    nx, ny_l, nz_l, nproc, merge(1, 0, self%fold_z)), &
                    'pack_110_yslab')

    call redistribution_alltoall(self, nz_l*nx*ny_l, 'Z')

    call check_cuda(x3d2_cuda_unpack_alltoall_to_zslab( &
                    zslab, size(zslab, 1), size(zslab, 2), &
                    self%r_a2a_recv_dev, size(self%r_a2a_recv_dev, 1), &
                    size(self%r_a2a_recv_dev, 2), &
                    size(self%r_a2a_recv_dev, 3), &
                    nx, ny_l, nz_l, nproc), 'unpack_alltoall_to_zslab')

  end subroutine redistribute_110_to_zslab

  subroutine redistribute_010_to_zslab(self, yslab, zslab)
    !! Redistributes the stretched 010 spectral field from the cuFFTMp
    !! Y-slab real view (2*nx_spec, ny_l, nz) to the Z-slab
    !! (2*nx_spec, ny, nz_l), ahead of the stretched y solve.
    implicit none

    class(cuda_poisson_010_t) :: self
    real(dp), dimension(:, :, :), intent(in) :: yslab
    real(dp), dimension(:, :, :), intent(inout) :: zslab

    integer :: nx, ny_l, nz_l, nproc

    nx = 2*self%nx_spec
    ny_l = self%ny_spec
    nproc = self%mesh%par%nproc
    nz_l = self%nz_glob/nproc

    call check_cuda(x3d2_cuda_pack_010_yslab( &
                    self%r_a2a_send_dev, size(self%r_a2a_send_dev, 1), &
                    size(self%r_a2a_send_dev, 2), &
                    size(self%r_a2a_send_dev, 3), &
                    yslab, size(yslab, 1), size(yslab, 2), &
                    nx, ny_l, nz_l, nproc), 'pack_010_yslab')

    call redistribution_alltoall(self, nz_l*nx*ny_l, 'Z')

    call check_cuda(x3d2_cuda_unpack_alltoall_to_zslab( &
                    zslab, size(zslab, 1), size(zslab, 2), &
                    self%r_a2a_recv_dev, size(self%r_a2a_recv_dev, 1), &
                    size(self%r_a2a_recv_dev, 2), &
                    size(self%r_a2a_recv_dev, 3), &
                    nx, ny_l, nz_l, nproc), 'unpack_alltoall_to_zslab')

  end subroutine redistribute_010_to_zslab

  subroutine redistribute_010_to_yslab(self, zslab, yslab)
    !! Inverse of redistribute_010_to_zslab, after the stretched y solve.
    implicit none

    class(cuda_poisson_010_t) :: self
    real(dp), dimension(:, :, :), intent(in) :: zslab
    real(dp), dimension(:, :, :), intent(inout) :: yslab

    integer :: nx, ny_l, nz_l, nproc

    nx = 2*self%nx_spec
    ny_l = self%ny_spec
    nproc = self%mesh%par%nproc
    nz_l = self%nz_glob/nproc

    call check_cuda(x3d2_cuda_pack_zslab_to_alltoall( &
                    self%r_a2a_send_dev, size(self%r_a2a_send_dev, 1), &
                    size(self%r_a2a_send_dev, 2), &
                    size(self%r_a2a_send_dev, 3), &
                    zslab, size(zslab, 1), size(zslab, 2), &
                    nx, ny_l, nz_l, nproc), 'pack_zslab_to_alltoall')

    call redistribution_alltoall(self, nz_l*nx*ny_l, 'Y')

    call check_cuda(x3d2_cuda_unpack_010_yslab( &
                    yslab, size(yslab, 1), size(yslab, 2), &
                    self%r_a2a_recv_dev, size(self%r_a2a_recv_dev, 1), &
                    size(self%r_a2a_recv_dev, 2), &
                    size(self%r_a2a_recv_dev, 3), &
                    nx, ny_l, nz_l, nproc), 'unpack_010_yslab')

  end subroutine redistribute_010_to_yslab

  subroutine fft_forward_100_cuda(self, f)
  !! Forward FFT for non-periodic-X case
  !! We transpose X<->Y so that the non-periodic direction becomes the
  !! "Y" direction in the transposed space, then use the same FFT approach as 010
    implicit none

    class(cuda_poisson_100_t) :: self
    class(field_t), intent(in) :: f

    real(dp), pointer, contiguous :: padded_dev(:, :, :)

    select type (f)
    type is (cuda_field_t)
      padded_dev => f%data_d
    end select

    ! Copy with transpose: src(nx,ny,nz) -> dst(ny,nx,nz). On cuFFTMp the
    ! real view is (2*(ny/2 +1), nx, nz), see issue #279.
    call check_cuda(x3d2_cuda_memcpy3d_transpose( &
                    self%r_view, size(self%r_view, 1), size(self%r_view, 2), &
                    padded_dev, size(padded_dev, 1), size(padded_dev, 2), &
                    self%nx_loc, self%ny_loc, self%nz_loc), &
                    'memcpy3D_with_transpose')

    call check_cufft(x3d2_fft_forward(self%fft), &
                     'Forward 3D FFT execution (100 case)')

  end subroutine fft_forward_100_cuda

  subroutine fft_backward_100_cuda(self, f)
    implicit none

    class(cuda_poisson_100_t) :: self
    class(field_t), intent(inout) :: f

    real(dp), pointer, contiguous :: padded_dev(:, :, :)

    select type (f)
    type is (cuda_field_t)
      padded_dev => f%data_d
    end select

    call check_cufft(x3d2_fft_backward(self%fft), &
                     'Backward 3D FFT execution (100 case)')

    ! ensure untouched padded/halo entries are deterministic
    if (.not. self%use_cufftmp) call gpu_zero(padded_dev)

    ! Copy with transpose back: src(ny,nx,nz) -> dst(nx,ny,nz)
    call check_cuda(x3d2_cuda_memcpy3d_transpose_back( &
                    padded_dev, size(padded_dev, 1), size(padded_dev, 2), &
                    self%r_view, size(self%r_view, 1), size(self%r_view, 2), &
                    self%nx_loc, self%ny_loc, self%nz_loc), &
                    'memcpy3D_with_transpose_back')

  end subroutine fft_backward_100_cuda

  subroutine fft_forward_cuda(self, f)
    implicit none

    class(cuda_poisson_fft_t) :: self
    class(field_t), intent(in) :: f

    real(dp), pointer, contiguous :: padded_dev(:, :, :)

    select type (f)
    type is (cuda_field_t)
      padded_dev => f%data_d
    end select

    call check_cuda(x3d2_cuda_memcpy3d( &
                    self%r_view, size(self%r_view, 1), size(self%r_view, 2), &
                    padded_dev, size(padded_dev, 1), size(padded_dev, 2), &
                    self%nx_loc, self%ny_loc, self%nz_loc), &
                    'memcpy3D')

    call check_cufft(x3d2_fft_forward(self%fft), 'Forward 3D FFT execution')

  end subroutine fft_forward_cuda

  subroutine fft_backward_cuda(self, f)
    implicit none

    class(cuda_poisson_fft_t) :: self
    class(field_t), intent(inout) :: f

    real(dp), pointer, contiguous :: padded_dev(:, :, :)

    select type (f)
    type is (cuda_field_t)
      padded_dev => f%data_d
    end select

    call check_cufft(x3d2_fft_backward(self%fft), &
                     'Backward 3D FFT execution')

    ! ensure untouched padded/halo entries are deterministic
    if (.not. self%use_cufftmp) call gpu_zero(padded_dev)

    call check_cuda(x3d2_cuda_memcpy3d( &
                    padded_dev, size(padded_dev, 1), size(padded_dev, 2), &
                    self%r_view, size(self%r_view, 1), size(self%r_view, 2), &
                    self%nx_loc, self%ny_loc, self%nz_loc), &
                    'memcpy3D')

  end subroutine fft_backward_cuda

  subroutine fft_postprocess_000_cuda(self)
    implicit none

    class(cuda_poisson_000_t) :: self

    complex(dp), dimension(:, :, :), pointer, contiguous :: c_dev

    c_dev => self%c_view

    ! Postprocess div_u in spectral space
    call check_cuda(x3d2_cuda_process_spectral_000( &
                    c_dev, size(c_dev, 1), size(c_dev, 2), self%waves_dev, &
                    size(self%waves_dev, 1), size(self%waves_dev, 2), &
                    self%nx_spec, self%ny_spec, self%nz_spec, &
                    self%sp_st(2), &
                    self%nx_glob, self%ny_glob, self%nz_glob, &
                    self%ax_dev, self%bx_dev, self%ay_dev, self%by_dev, &
                    self%az_dev, self%bz_dev), 'process_spectral_000')

  end subroutine fft_postprocess_000_cuda

  subroutine fft_postprocess_100_cuda(self)
    implicit none

    class(cuda_poisson_100_t) :: self

    complex(dp), dimension(:, :, :), pointer, contiguous :: c_dev

    c_dev => self%c_view

    ! Note the spectral component names describe the 010 layout, so in
    ! the 100 case nx_spec counts Y (R2C) modes, ny_spec counts the local
    ! X modes, and sp_st(2) is the X mode offset. On a single rank the X
    ! paired split reads its partner straight out of div_u, which is what
    ! the 010 kernel already does, so it is reused with swapped arguments:
    ! - Swap nx <-> ny for grid sizes
    ! - Swap ax,bx <-> ay,by for wave coefficients
    ! - Use sp_st(2) for the dim2 offset (X modes after transpose)
    if (self%mesh%par%nproc == 1) then
      call check_cuda(x3d2_cuda_process_spectral_010( &
                      c_dev, size(c_dev, 1), size(c_dev, 2), self%waves_dev, &
                      size(self%waves_dev, 1), size(self%waves_dev, 2), &
                      self%nx_spec, self%ny_spec, self%nz_spec, &
                      self%sp_st(2), &
                      self%ny_glob, self%nx_glob, &  ! SWAP nx <-> ny
                      self%nz_glob, &
                      self%ay_dev, self%by_dev, &  ! dim1, periodic Y
                      self%ax_dev, self%bx_dev, &  ! dim2, non-periodic X
                      self%az_dev, self%bz_dev), &  ! dim3, Z
                      'process_spectral_010 (100)')
      return
    end if

    ! On multiple ranks the X paired split reaches its partner through a
    ! mirror exchange, so the same work is staged across three launches.
    ! The same argument swap as above applies.

    call postprocess_dim2_mirror(self, c_dev, &
                                 self%ny_glob, self%nx_glob, self%nz_glob, &  ! SWAP nx <-> ny
                                 self%ay_dev, self%by_dev, &  ! dim1, periodic Y
                                 self%ax_dev, self%bx_dev, &  ! dim2, non-periodic X
                                 self%az_dev, self%bz_dev)  ! dim3, Z
  end subroutine fft_postprocess_100_cuda

  subroutine postprocess_dim2_mirror(self, c_dev, &
                                     n1_glob, n2_glob, n3_glob, &
                                     a1_dev, b1_dev, a2_dev, b2_dev, &
                                     a3_dev, b3_dev)
    !! Staged spectral postprocess for a paired split along dim2, which
    !! reaches its partner modes through a mirror exchange. The dim1, dim2
    !! and dim3 sizes and coefficients follow the staged kernels, so the 010
    !! case passes x, y, z and the 100 case passes y, x, z.
    implicit none

    class(cuda_poisson_fft_t) :: self
    complex(dp), dimension(:, :, :), pointer, contiguous, &
      intent(inout) :: c_dev
    integer, intent(in) :: n1_glob, n2_glob, n3_glob
    real(dp), device, dimension(:), intent(in) :: a1_dev, b1_dev, a2_dev, &
                                                  b2_dev, a3_dev, b3_dev

    ! Stage 1: normalisation, then the dim1 (R2C) and dim3 postprocess
    call check_cuda(x3d2_cuda_process_spectral_fw( &
                    c_dev, size(c_dev, 1), size(c_dev, 2), &
                    self%nx_spec, self%ny_spec, self%nz_spec, &
                    n1_glob, n2_glob, n3_glob, &
                    a1_dev, b1_dev, &  ! dim1 coefficients
                    a3_dev, b3_dev), &  ! dim3 coefficients
                    'process_spectral_fw')

    ! Fetch the dim2 pairing partners that live on other ranks
    call self%exchange_dim2_mirror(c_dev)

    ! Stage 2: dim2 paired split (forward), then the Poisson solve
    call check_cuda(x3d2_cuda_process_spectral_pair_fw( &
                    c_dev, size(c_dev, 1), size(c_dev, 2), &
                    self%c_mirror_dev, size(self%c_mirror_dev, 1), &
                    size(self%c_mirror_dev, 2), &
                    self%c_plane_recv_dev, size(self%c_plane_recv_dev, 1), &
                    self%waves_dev, size(self%waves_dev, 1), &
                    size(self%waves_dev, 2), &
                    self%nx_spec, self%ny_spec, self%nz_spec, &
                    self%sp_st(2), &  ! dim2 offset
                    n1_glob, n3_glob, &
                    a2_dev, b2_dev), &  ! dim2 coefficients
                    'process_spectral_pair_fw')

    ! Stage 2 rewrote every mode, so the mirror is stale and is refreshed
    call self%exchange_dim2_mirror(c_dev)

    ! Stage 3: dim2 paired recombination (backward), then the dim1 and dim3
    ! postprocess
    call check_cuda(x3d2_cuda_process_spectral_pair_bw( &
                    c_dev, size(c_dev, 1), size(c_dev, 2), &
                    self%c_mirror_dev, size(self%c_mirror_dev, 1), &
                    size(self%c_mirror_dev, 2), &
                    self%c_plane_recv_dev, size(self%c_plane_recv_dev, 1), &
                    self%nx_spec, self%ny_spec, self%nz_spec, &
                    self%sp_st(2), &  ! dim2 offset
                    n1_glob, n3_glob, &
                    a1_dev, b1_dev, &  ! dim1 coefficients
                    a2_dev, b2_dev, &  ! dim2 coefficients
                    a3_dev, b3_dev), &  ! dim3 coefficients
                    'process_spectral_pair_bw')
  end subroutine postprocess_dim2_mirror

  subroutine exchange_dim2_mirror(self, c_dev)
    !! Fills c_mirror_dev and c_plane_recv_dev with the dim2 mirror of the
    !! local spectral slab, so that the paired split can read its
    !! partner mode without going looking for it in another rank's memory.
    !!
    !! Slab index r of P owns global dim2 modes [r*m + 1, (r + 1)*m], with
    !! m = ny_spec. Local mode j pairs with global mode
    !! (P - r)*m - j + 2, which is local mode m - j + 2 of slab P - 1 - r
    !! for j >= 2, and the first mode of slab P - r for j = 1. One slab
    !! sized exchange plus one plane sized exchange therefore covers the
    !! whole pairing, and both partners are symmetric so the rank that
    !! sends is the rank that receives.
    implicit none

    class(cuda_poisson_fft_t) :: self
    complex(dp), dimension(:, :, :), pointer, contiguous, intent(in) :: c_dev

    integer :: n_slab, n_plane, mpi_cplx, nrank, ierr_mpi
    integer :: tag_slab = 2345, tag_plane = 2346

    ! MPI cannot take the first dim2 plane strided out of c_dev, so pack it
    call check_cuda(x3d2_cuda_pack_spectral_plane( &
                    self%c_plane_send_dev, size(self%c_plane_send_dev, 1), &
                    c_dev, size(c_dev, 1), size(c_dev, 2), &
                    self%nx_spec, self%nz_spec), 'pack_spectral_plane')

    nrank = self%mesh%par%nrank

    ! Copy the slab out of the descriptor allocation before MPI sees it, see
    ! the comment on c_slab_send_dev. Done ahead of the synchronisation below
    ! so that one sync covers the packing kernel and this copy together.
    if (self%mirror_slab_rank /= nrank) then
      call gpu_copy(self%c_slab_send_dev, c_dev)
    end if

    if (is_sp) then
      mpi_cplx = MPI_COMPLEX
    else
      mpi_cplx = MPI_DOUBLE_COMPLEX
    end if

    n_slab = self%nx_spec*self%ny_spec*self%nz_spec
    n_plane = self%nx_spec*self%nz_spec

    ! Make sure the staged kernel and the packing above have landed before
    ! MPI reads the device buffers. This is only reached on multiple ranks.
    ! fft_postprocess_100_cuda returns early for the single rank path, and
    ! fft_postprocess_110_cuda only gets here inside its use_cufftmp branch.
    call sync_or_abort('dim2 mirror exchange')

    ! On the middle rank when P is odd the mirror is the local slab itself.
    ! It is still copied out rather than read in place, so that the pairing
    ! kernels always see pre-update values.
    if (self%mirror_slab_rank == nrank) then
      call gpu_copy(self%c_mirror_dev, c_dev)
    else
#ifdef MPI
      call MPI_Sendrecv(self%c_slab_send_dev, n_slab, mpi_cplx, &
                        self%mirror_slab_rank, tag_slab, &
                        self%c_mirror_dev, n_slab, mpi_cplx, &
                        self%mirror_slab_rank, tag_slab, &
                        MPI_COMM_WORLD, MPI_STATUS_IGNORE, ierr_mpi)
#else
      call abort_run('The dim2 mirror slab exchange needs more than one rank, &
                     &but this build was configured without MPI')
#endif
      call check_mpi(ierr_mpi, 'The dim2 mirror slab exchange')
    end if

    if (self%mirror_plane_rank == nrank) then
      call gpu_copy(self%c_plane_recv_dev, self%c_plane_send_dev)
    else
#ifdef MPI
      call MPI_Sendrecv(self%c_plane_send_dev, n_plane, mpi_cplx, &
                        self%mirror_plane_rank, tag_plane, &
                        self%c_plane_recv_dev, n_plane, mpi_cplx, &
                        self%mirror_plane_rank, tag_plane, &
                        MPI_COMM_WORLD, MPI_STATUS_IGNORE, ierr_mpi)
#else
      call abort_run('The dim2 mirror plane exchange needs more than one &
                     &rank, but this build was configured without MPI')
#endif
      call check_mpi(ierr_mpi, 'The dim2 mirror plane exchange')
    end if

  end subroutine exchange_dim2_mirror

  subroutine fft_postprocess_010_cuda(self)
    implicit none

    class(cuda_poisson_010_t) :: self

    complex(dp), dimension(:, :, :), pointer, contiguous :: c_dev
    real(dp), dimension(:, :, :), pointer :: r_yslab, r_zslab
    integer :: off, inc
    integer :: ny_solve, y_st_solve, z_off, nz_l, n_k

    c_dev => self%c_view

    ! Postprocess div_u in spectral space
    if (.not. self%stretched_y .and. self%mesh%par%nproc == 1) then
      call check_cuda(x3d2_cuda_process_spectral_010( &
                      c_dev, size(c_dev, 1), size(c_dev, 2), self%waves_dev, &
                      size(self%waves_dev, 1), size(self%waves_dev, 2), &
                      self%nx_spec, self%ny_spec, self%nz_spec, &
                      self%sp_st(2), &
                      self%nx_glob, self%ny_glob, self%nz_glob, &
                      self%ax_dev, self%bx_dev, self%ay_dev, self%by_dev, &
                      self%az_dev, self%bz_dev), 'process_spectral_010')
    else if (.not. self%stretched_y) then
      ! On multiple ranks the y paired split reaches its partner through a
      ! mirror exchange, so the same work is staged across three launches.
      ! The staged kernels take the dim1, dim2, dim3 order, which for the
      ! 010 case is x, y, z.
      call postprocess_dim2_mirror(self, c_dev, &
                                   self%nx_glob, self%ny_glob, self%nz_glob, &
                                   self%ax_dev, self%bx_dev, &  ! dim1, X
                                   self%ay_dev, self%by_dev, &  ! dim2, Y
                                   self%az_dev, self%bz_dev)  ! dim3, Z
    else
      ny_solve = self%ny_spec
      y_st_solve = self%sp_st(2)
      z_off = 0
      n_k = self%nz_spec

      ! On multiple ranks each rank holds a y-slab, but the stretched y
      ! system couples the whole y line. Move the spectral field to the
      ! z-slab (nx_spec, ny, nz/nproc) of each rank, and run the single rank
      ! solve on it. The slab redistribution works on the real views.
      if (self%mesh%par%nproc > 1) then
        nz_l = self%nz_glob/self%mesh%par%nproc
        z_off = nz_l*self%mesh%par%nrank

        call c_f_pointer(x3d2_fft_real(self%fft), r_yslab, &
                         [2*self%nx_spec, self%ny_spec, self%nz_spec])
        call c_f_pointer(c_loc(self%c_zslab_dev), r_zslab, &
                         [2*self%nx_spec, self%ny_glob, nz_l])

        call redistribute_010_to_zslab(self, r_yslab, r_zslab)

        call c_f_pointer(c_loc(self%c_zslab_dev), c_dev, &
                         [self%nx_spec, self%ny_glob, nz_l])
        ny_solve = self%ny_glob
        y_st_solve = 0
        n_k = nz_l
      end if

      call check_cuda(x3d2_cuda_process_spectral_010_fw( &
                      c_dev, size(c_dev, 1), size(c_dev, 2), &
                      self%nx_spec, ny_solve, n_k, y_st_solve, z_off, &
                      self%nx_glob, self%ny_glob, self%nz_glob, &
                      self%ax_dev, self%bx_dev, self%ay_dev, self%by_dev, &
                      self%az_dev, self%bz_dev), 'process_spectral_010_fw')

      ! if stretching in y is 'centred' or 'top-bottom'
      if (self%stretched_y_sym) then
        ! copy from host to device if lowmem else from device stores
        if (self%lowmem) then
          self%a_odd_re_dev = self%a_odd_re
          self%a_odd_im_dev = self%a_odd_im
          self%a_even_re_dev = self%a_even_re
          self%a_even_im_dev = self%a_even_im
        else
          self%a_odd_re_dev = self%store_a_odd_re_dev
          self%a_odd_im_dev = self%store_a_odd_im_dev
          self%a_even_re_dev = self%store_a_even_re_dev
          self%a_even_im_dev = self%store_a_even_im_dev
        end if
        ! start from the first odd entry and continue with odd ones
        off = 0
        inc = 2
        call check_cuda(x3d2_cuda_process_spectral_010_poisson( &
                        c_dev, size(c_dev, 1), size(c_dev, 2), &
                        self%a_odd_re_dev, self%a_odd_im_dev, &
                        size(self%a_odd_re_dev, 1), &
                        size(self%a_odd_re_dev, 2), &
                        size(self%a_odd_re_dev, 3), off, inc, &
                        self%nx_spec, ny_solve/2, n_k, z_off, self%nx_glob, &
                        self%nz_glob), 'process_spectral_010_poisson (odd)')
        ! start from the first even entry and continue with even ones
        off = 1
        call check_cuda(x3d2_cuda_process_spectral_010_poisson( &
                        c_dev, size(c_dev, 1), size(c_dev, 2), &
                        self%a_even_re_dev, self%a_even_im_dev, &
                        size(self%a_even_re_dev, 1), &
                        size(self%a_even_re_dev, 2), &
                        size(self%a_even_re_dev, 3), off, inc, &
                        self%nx_spec, ny_solve/2, n_k, z_off, self%nx_glob, &
                        self%nz_glob), 'process_spectral_010_poisson (even)')
      !! if stretching in y is 'bottom'
      else
        ! copy from host to device if lowmem else from device stores
        if (self%lowmem) then
          self%a_re_dev = self%a_re
          self%a_im_dev = self%a_im
        else
          self%a_re_dev = self%store_a_re_dev
          self%a_im_dev = self%store_a_im_dev
        end if
        ! start from the first entry and increment 1
        off = 0
        inc = 1
        call check_cuda(x3d2_cuda_process_spectral_010_poisson( &
                        c_dev, size(c_dev, 1), size(c_dev, 2), &
                        self%a_re_dev, self%a_im_dev, &
                        size(self%a_re_dev, 1), size(self%a_re_dev, 2), &
                        size(self%a_re_dev, 3), off, inc, &
                        self%nx_spec, ny_solve, n_k, z_off, self%nx_glob, &
                        self%nz_glob), 'process_spectral_010_poisson')
      end if

      call check_cuda(x3d2_cuda_process_spectral_010_bw( &
                      c_dev, size(c_dev, 1), size(c_dev, 2), &
                      self%nx_spec, ny_solve, n_k, y_st_solve, z_off, &
                      self%nx_glob, self%nz_glob, &
                      self%ax_dev, self%bx_dev, self%ay_dev, self%by_dev, &
                      self%az_dev, self%bz_dev), 'process_spectral_010_bw')

      ! Move the solution back to the y-slab in the descriptor
      if (self%mesh%par%nproc > 1) then
        call redistribute_010_to_yslab(self, r_zslab, r_yslab)
      end if
    end if

  end subroutine fft_postprocess_010_cuda

  subroutine fft_postprocess_110_cuda(self)
    !! Spectral post-processing for 110 case (R2C Z-transpose).
    !! Spectral array is (nz/2+1, nx, ny) = (nx_spec, ny_spec, nz_spec).
    !! Thread i->X (ny_spec), blockIdx%y k->Y (nz_spec), serial j->Z (nx_spec).
    !! On a single rank X and Y are both whole, so 7 kernel launches avoid
    !! cross-block race conditions. On multiple ranks cuFFTMp splits X
    !! across ranks, so the X pairing reaches its partner through the
    !! dim2 mirror exchange (see exchange_dim2_mirror) instead, adding two
    !! more launches.
    implicit none

    class(cuda_poisson_11x_t) :: self

    complex(dp), dimension(:, :, :), pointer, contiguous :: c_dev
    integer :: nz_h, n1, n2

    c_dev => self%c_view

    nz_h = self%nx_spec  ! = nz/2+1 (1st dim of spectral array)

    n1 = size(c_dev, 1)
    n2 = size(c_dev, 2)

    ! Every launch has a thread per X mode (ny_spec = local nx) and a block
    ! per Y mode (nz_spec = ny)

    ! Step 1: normalise + Z periodic forward
    call check_cuda(x3d2_cuda_process_spectral_110_norm_z( &
                    c_dev, n1, n2, nz_h, self%ny_spec, self%nz_spec, &
                    self%nz_glob, self%nx_glob, self%ny_glob, self%az_dev, &
                    self%bz_dev), 'process_spectral_110_norm_z')

    ! On multiple ranks X is split across ranks by cuFFTMp, reached through
    ! the dim2 mirror. Y stays whole (self%sp_st(3) is always 0), so its
    ! pair kernels are the same on one rank and on several.
    if (.not. self%use_cufftmp) then
      ! Step 2: X paired split (forward)
      call check_cuda(x3d2_cuda_process_spectral_110_x_pair_fw( &
                      c_dev, n1, n2, nz_h, self%ny_spec, self%nz_spec, &
                      self%sp_st(2), self%ax_dev, self%bx_dev), &
                      'process_spectral_110_x_pair_fw')
    else
      ! Fetch the X pairing partners that live on other ranks
      call self%exchange_dim2_mirror(c_dev)

      ! Step 2: X paired split (forward), mirror-aware
      call check_cuda(x3d2_cuda_process_spectral_110_x_pair_fw_mirror( &
                      c_dev, n1, n2, self%c_mirror_dev, &
                      size(self%c_mirror_dev, 1), size(self%c_mirror_dev, 2), &
                      self%c_plane_recv_dev, size(self%c_plane_recv_dev, 1), &
                      nz_h, self%ny_spec, self%nz_spec, self%sp_st(2), &
                      self%ax_dev, self%bx_dev), &
                      'process_spectral_110_x_pair_fw_mirror')
    end if

    ! Step 3: Y paired split (forward)
    call check_cuda(x3d2_cuda_process_spectral_110_y_pair_fw( &
                    c_dev, n1, n2, nz_h, self%ny_spec, self%nz_spec, &
                    self%sp_st(3), self%ay_dev, self%by_dev), &
                    'process_spectral_110_y_pair_fw')

    ! Step 4: Poisson solve
    call check_cuda(x3d2_cuda_process_spectral_110_poisson( &
                    c_dev, n1, n2, self%waves_dev, size(self%waves_dev, 1), &
                    size(self%waves_dev, 2), nz_h, self%ny_spec, &
                    self%nz_spec), 'process_spectral_110_poisson')

    ! Step 5: Y paired recombine (backward)
    call check_cuda(x3d2_cuda_process_spectral_110_y_pair_bw( &
                    c_dev, n1, n2, nz_h, self%ny_spec, self%nz_spec, &
                    self%sp_st(3), self%ay_dev, self%by_dev), &
                    'process_spectral_110_y_pair_bw')

    if (.not. self%use_cufftmp) then
      ! Step 6: X paired recombine (backward)
      call check_cuda(x3d2_cuda_process_spectral_110_x_pair_bw( &
                      c_dev, n1, n2, nz_h, self%ny_spec, self%nz_spec, &
                      self%sp_st(2), self%ax_dev, self%bx_dev), &
                      'process_spectral_110_x_pair_bw')
    else
      ! Steps 2 to 5 rewrote every mode, so the mirror is stale
      call self%exchange_dim2_mirror(c_dev)

      ! Step 6: X paired recombine (backward), mirror-aware
      call check_cuda(x3d2_cuda_process_spectral_110_x_pair_bw_mirror( &
                      c_dev, n1, n2, self%c_mirror_dev, &
                      size(self%c_mirror_dev, 1), size(self%c_mirror_dev, 2), &
                      self%c_plane_recv_dev, size(self%c_plane_recv_dev, 1), &
                      nz_h, self%ny_spec, self%nz_spec, self%sp_st(2), &
                      self%ax_dev, self%bx_dev), &
                      'process_spectral_110_x_pair_bw_mirror')
    end if

    ! Step 7: Z periodic undo (backward)
    call check_cuda(x3d2_cuda_process_spectral_110_z_bw( &
                    c_dev, n1, n2, nz_h, self%ny_spec, self%nz_spec, &
                    self%az_dev, self%bz_dev), 'process_spectral_110_z_bw')

  end subroutine fft_postprocess_110_cuda

  subroutine enforce_periodicity_x_cuda(self, f_out, f_in)
    implicit none

    class(cuda_poisson_100_t) :: self
    class(field_t), intent(inout) :: f_out
    class(field_t), intent(in) :: f_in

    real(dp), pointer, contiguous, dimension(:, :, :) :: f_out_dev, &
                                                         f_in_dev

    select type (f_out)
    type is (cuda_field_t)
      f_out_dev => f_out%data_d
    end select
    select type (f_in)
    type is (cuda_field_t)
      f_in_dev => f_in%data_d
    end select

    ! cuFFT path can consume stale padded/halo entries.
    if (.not. self%use_cufftmp) call gpu_zero(f_out_dev)

    call check_cuda(x3d2_cuda_enforce_periodicity_x( &
                    f_out_dev, f_in_dev, size(f_out_dev, 1), &
                    size(f_out_dev, 2), self%nx_glob, self%ny_loc, &
                    self%nz_loc), 'enforce_periodicity_x')

  end subroutine enforce_periodicity_x_cuda

  subroutine undo_periodicity_x_cuda(self, f_out, f_in)
    implicit none

    class(cuda_poisson_100_t) :: self
    class(field_t), intent(inout) :: f_out
    class(field_t), intent(in) :: f_in

    real(dp), pointer, contiguous, dimension(:, :, :) :: f_out_dev, &
                                                         f_in_dev

    select type (f_out)
    type is (cuda_field_t)
      f_out_dev => f_out%data_d
    end select
    select type (f_in)
    type is (cuda_field_t)
      f_in_dev => f_in%data_d
    end select

    ! cuFFT path can consume stale padded/halo entries.
    if (.not. self%use_cufftmp) call gpu_zero(f_out_dev)

    call check_cuda(x3d2_cuda_undo_periodicity_x( &
                    f_out_dev, f_in_dev, size(f_out_dev, 1), &
                    size(f_out_dev, 2), self%nx_glob, self%ny_loc, &
                    self%nz_loc), 'undo_periodicity_x')

  end subroutine undo_periodicity_x_cuda

  subroutine enforce_periodicity_y_cuda(self, f_out, f_in)
    implicit none

    class(cuda_poisson_010_t) :: self
    class(field_t), intent(inout) :: f_out
    class(field_t), intent(in) :: f_in

    real(dp), pointer, contiguous, dimension(:, :, :) :: f_out_dev, &
                                                         f_in_dev

    select type (f_out)
    type is (cuda_field_t)
      f_out_dev => f_out%data_d
    end select
    select type (f_in)
    type is (cuda_field_t)
      f_in_dev => f_in%data_d
    end select

    ! cuFFT path can consume stale padded/halo entries.
    if (.not. self%use_cufftmp) call gpu_zero(f_out_dev)

    call check_cuda(x3d2_cuda_enforce_periodicity_y( &
                    f_out_dev, f_in_dev, size(f_out_dev, 1), &
                    size(f_out_dev, 2), self%nx_loc, self%ny_glob, &
                    self%nz_loc), 'enforce_periodicity_y')

  end subroutine enforce_periodicity_y_cuda

  subroutine undo_periodicity_y_cuda(self, f_out, f_in)
    implicit none

    class(cuda_poisson_010_t) :: self
    class(field_t), intent(inout) :: f_out
    class(field_t), intent(in) :: f_in

    real(dp), pointer, contiguous, dimension(:, :, :) :: f_out_dev, &
                                                         f_in_dev

    select type (f_out)
    type is (cuda_field_t)
      f_out_dev => f_out%data_d
    end select
    select type (f_in)
    type is (cuda_field_t)
      f_in_dev => f_in%data_d
    end select

    ! cuFFT path can consume stale padded/halo entries.
    if (.not. self%use_cufftmp) call gpu_zero(f_out_dev)

    call check_cuda(x3d2_cuda_undo_periodicity_y( &
                    f_out_dev, f_in_dev, size(f_out_dev, 1), &
                    size(f_out_dev, 2), self%nx_loc, self%ny_glob, &
                    self%nz_loc), 'undo_periodicity_y')

  end subroutine undo_periodicity_y_cuda

  subroutine enforce_periodicity_xy_cuda(self, f_out, f_in)
    implicit none

    class(cuda_poisson_11x_t) :: self
    class(field_t), intent(inout) :: f_out
    class(field_t), intent(in) :: f_in

    real(dp), pointer, contiguous, dimension(:, :, :) :: f_out_dev, &
                                                         f_in_dev

    select type (f_out)
    type is (cuda_field_t)
      f_out_dev => f_out%data_d
    end select
    select type (f_in)
    type is (cuda_field_t)
      f_in_dev => f_in%data_d
    end select

    call gpu_zero(f_out_dev)

    call check_cuda(x3d2_cuda_enforce_periodicity_xy( &
                    f_out_dev, f_in_dev, size(f_out_dev, 1), &
                    size(f_out_dev, 2), self%nx_glob, self%ny_glob, &
                    self%nz_loc), 'enforce_periodicity_xy')

  end subroutine enforce_periodicity_xy_cuda

  subroutine undo_periodicity_xy_cuda(self, f_out, f_in)
    implicit none

    class(cuda_poisson_11x_t) :: self
    class(field_t), intent(inout) :: f_out
    class(field_t), intent(in) :: f_in

    real(dp), pointer, contiguous, dimension(:, :, :) :: f_out_dev, &
                                                         f_in_dev

    select type (f_out)
    type is (cuda_field_t)
      f_out_dev => f_out%data_d
    end select
    select type (f_in)
    type is (cuda_field_t)
      f_in_dev => f_in%data_d
    end select

    call gpu_zero(f_out_dev)

    call check_cuda(x3d2_cuda_undo_periodicity_xy( &
                    f_out_dev, f_in_dev, size(f_out_dev, 1), &
                    size(f_out_dev, 2), self%nx_glob, self%ny_glob, &
                    self%nz_loc), 'undo_periodicity_xy')

  end subroutine undo_periodicity_xy_cuda

end module m_cuda_poisson_fft
