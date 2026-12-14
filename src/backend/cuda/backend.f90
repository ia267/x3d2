module m_cuda_backend
  use iso_c_binding, only: c_ptr
  use cudafor, only: dim3
  use m_mpi, only: MPI_COMM_WORLD, MPI_IN_PLACE, MPI_MAX, MPI_SUM, &
                   MPI_STATUSES_IGNORE, MPI_Allreduce, MPI_Irecv, MPI_Isend, &
                   MPI_Waitall

  use m_allocator, only: allocator_t
  use m_base_backend, only: base_backend_t, source_index_boxes, &
                            check_point_fields, check_labelled_fields, &
                            abl_wall_upper_plane, shifted_z_source, &
                            z_weight_line
  use m_common, only: dp, sp, MPI_X3D2_DP, move_data_loc, get_rdr_from_dirs, &
                      RDR_X2Y, RDR_X2Z, RDR_Y2X, RDR_Y2Z, RDR_Z2X, RDR_Z2Y, &
                      RDR_C2X, RDR_C2Y, RDR_C2Z, RDR_X2C, RDR_Y2C, RDR_Z2C, &
                      DIR_X, DIR_Y, DIR_Z, DIR_C, VERT, NULL_LOC, &
                      X_FACE, Y_FACE, Z_FACE, BC_DIRICHLET
  use m_field, only: field_t
  use m_mesh, only: mesh_t
  use m_tdsops, only: dirps_t, tdsops_t

  use m_cuda_allocator, only: cuda_allocator_t, cuda_field_t
  use m_gpu_runtime, only: x3d2_gpu_device_sync, x3d2_gpu_stream_sync, &
                           x3d2_gpu_memory_bus
  use m_cuda_common, only: SZ, x3d2_cuda_sz, x3d2_cuda_real_bytes
  use m_cuda_exec_dist, only: exec_dist_transeq_3fused, exec_dist_tds_compact
  use m_cuda_poisson_fft, only: create_cuda_poisson_fft
  use m_cuda_sendrecv, only: sendrecv_fields, sendrecv_3fields
  use m_cuda_tdsops, only: cuda_tdsops_t
  use m_cuda_kernels_elementwise, only: x3d2_cuda_copy, x3d2_cuda_axpby, &
                                        x3d2_cuda_pwmul, &
                                        x3d2_cuda_buffer_copy, &
                                        x3d2_cuda_field_scale, &
                                        x3d2_cuda_field_shift, &
                                        x3d2_cuda_stretch_correct_add
  use m_cuda_kernels_boundary, only: x3d2_cuda_field_set_y_face, &
                                     x3d2_cuda_field_set_y_face_from_field, &
                                     x3d2_cuda_field_set_y_face_from_plane, &
                                     x3d2_cuda_field_add_y_face_from_field, &
                                     x3d2_cuda_field_set_y_plane, &
                                     x3d2_cuda_field_set_abl_wall_stress, &
                                     x3d2_cuda_field_set_z_face, &
                                     x3d2_cuda_field_set_x_face, &
                                     x3d2_cuda_field_set_x_face_from_field, &
                                     x3d2_cuda_field_set_x_face_from_plane, &
                                     x3d2_cuda_add_scalar_x_face, &
                                     x3d2_cuda_field_add_x_face_from_field, &
                                     x3d2_cuda_field_get_x_band, &
                                     x3d2_cuda_field_blend_x_band
  use m_cuda_kernels_thom, only: x3d2_cuda_der_univ_thom, &
                                 x3d2_cuda_der_univ_thom_per
  use m_cuda_kernels_derived, only: x3d2_cuda_vorticity_from_gradients, &
                                    x3d2_cuda_qcriterion_from_gradients, &
                                    x3d2_cuda_smagorinsky_from_gradients, &
                                    x3d2_cuda_sgs_stress_from_gradients
  use m_cuda_kernels_sources, only: x3d2_cuda_labelled_sums, &
                                    x3d2_cuda_labelled_axpy, &
                                    x3d2_cuda_sample_points, &
                                    x3d2_cuda_add_gaussian_sources
  use m_cuda_kernels_reductions, only: x3d2_cuda_scalar_product, &
                                       x3d2_cuda_vector_norm_squared, &
                                       x3d2_cuda_field_max_sum, &
                                       x3d2_cuda_volume_integral, &
                                       x3d2_cuda_slice_max_sum, &
                                       x3d2_cuda_x_slice_weighted_sum, &
                                       x3d2_cuda_field_plane_sums
  use m_cuda_kernels_reorder, only: x3d2_cuda_reorder_x2y, &
                                    x3d2_cuda_reorder_x2z, &
                                    x3d2_cuda_reorder_y2x, &
                                    x3d2_cuda_reorder_y2z, &
                                    x3d2_cuda_reorder_z2x, &
                                    x3d2_cuda_reorder_z2y, &
                                    x3d2_cuda_reorder_c2x, &
                                    x3d2_cuda_reorder_x2c, &
                                    x3d2_cuda_pack_x2c_wp, &
                                    x3d2_cuda_pack_x2c_sp, &
                                    x3d2_cuda_pack_c_wp, x3d2_cuda_pack_c_sp, &
                                    x3d2_cuda_sum_yintox, x3d2_cuda_sum_zintox
  use m_logger, only: abort_run, str
  use m_cuda_errors, only: check_cuda
  use m_cuda_memory, only: gpu_allocate, gpu_upload, gpu_download

  implicit none

  type, extends(base_backend_t) :: cuda_backend_t
    !character(len=*), parameter :: name = 'cuda'
    !> Halo buffers in device memory (m_cuda_memory)
    real(dp), pointer, contiguous, dimension(:, :, :) :: &
      u_recv_s_dev, u_recv_e_dev, u_send_s_dev, u_send_e_dev, &
      v_recv_s_dev, v_recv_e_dev, v_send_s_dev, v_send_e_dev, &
      w_recv_s_dev, w_recv_e_dev, w_send_s_dev, w_send_e_dev, &
      du_send_s_dev, du_send_e_dev, du_recv_s_dev, du_recv_e_dev, &
      dud_send_s_dev, dud_send_e_dev, dud_recv_s_dev, dud_recv_e_dev, &
      d2u_send_s_dev, d2u_send_e_dev, d2u_recv_s_dev, d2u_recv_e_dev
    type(dim3) :: xblocks, xthreads, yblocks, ythreads, zblocks, zthreads
  contains
    procedure :: alloc_tdsops => alloc_cuda_tdsops
    procedure :: transeq_x => transeq_x_cuda
    procedure :: transeq_y => transeq_y_cuda
    procedure :: transeq_z => transeq_z_cuda
    procedure :: transeq_species => transeq_species_cuda
    procedure :: tds_solve => tds_solve_cuda
    procedure :: thom_solve => thom_solve_cuda
    procedure :: stretch_correct_add => stretch_correct_add_cuda
    procedure :: reorder => reorder_cuda
    procedure :: sum_yintox => sum_yintox_cuda
    procedure :: sum_zintox => sum_zintox_cuda
    procedure :: veccopy => veccopy_cuda
    procedure :: vecadd => vecadd_cuda
    procedure :: vecmult => vecmult_cuda
    procedure :: scalar_product => scalar_product_cuda
    procedure :: vector_norm_squared => vector_norm_squared_cuda
    procedure :: field_labelled_sums => field_labelled_sums_cuda
    procedure :: field_labelled_axpy => field_labelled_axpy_cuda
    procedure :: field_sample_points => field_sample_points_cuda
    procedure :: field_add_gaussian_sources => &
      field_add_gaussian_sources_cuda
    procedure :: field_max_mean => field_max_mean_cuda
    procedure :: slice_max_sum => slice_max_sum_cuda
    procedure :: x_slice_weighted_sum => x_slice_weighted_sum_cuda
    procedure :: field_scale => field_scale_cuda
    procedure :: field_shift => field_shift_cuda
    procedure :: field_set_face => field_set_face_cuda
    procedure :: field_set_y_plane => field_set_y_plane_cuda
    procedure :: field_plane_sums => field_plane_sums_cuda
    procedure :: field_set_abl_wall_stress => field_set_abl_wall_stress_cuda
    procedure :: field_shift_blend_x_band => field_shift_blend_x_band_cuda
    procedure :: field_set_face_from_field => field_set_face_from_field_cuda
    procedure :: set_field_face_data => set_field_face_data_cuda
    procedure :: field_add_const_x_face => field_add_const_x_face_cuda
    procedure :: field_add_face_from_field => field_add_face_from_field_cuda
    procedure :: compute_vorticity => compute_vorticity_cuda
    procedure :: compute_qcriterion => compute_qcriterion_cuda
    procedure :: compute_smagorinsky_nut => compute_smagorinsky_nut_cuda
    procedure :: compute_sgs_stress => compute_sgs_stress_cuda
    procedure :: field_volume_integral => field_volume_integral_cuda
    procedure :: copy_data_to_f => copy_data_to_f_cuda
    procedure :: copy_f_to_data => copy_f_to_data_cuda
    procedure :: init_poisson_fft => init_cuda_poisson_fft
    procedure :: sync => sync_cuda
    procedure :: supports_device_field_export => &
      supports_device_field_export_cuda
    procedure :: export_field_to_device => export_field_to_device_cuda
    procedure :: get_device_bw_info => get_device_bw_info_cuda
    procedure :: transeq_cuda_dist
    procedure :: transeq_cuda_thom
    procedure :: tds_solve_dist
  end type cuda_backend_t

  interface cuda_backend_t
    module procedure init
  end interface cuda_backend_t

  interface
    ! Transport equation right-hand sides (backend/transport.f90)
    module subroutine transeq_x_cuda(self, du, dv, dw, u, v, w, nu, dirps)
      class(cuda_backend_t) :: self
      class(field_t), intent(inout) :: du, dv, dw
      class(field_t), intent(in) :: u, v, w
      real(dp), intent(in) :: nu
      type(dirps_t), intent(in) :: dirps
    end subroutine transeq_x_cuda

    module subroutine transeq_y_cuda(self, du, dv, dw, u, v, w, nu, dirps)
      class(cuda_backend_t) :: self
      class(field_t), intent(inout) :: du, dv, dw
      class(field_t), intent(in) :: u, v, w
      real(dp), intent(in) :: nu
      type(dirps_t), intent(in) :: dirps
    end subroutine transeq_y_cuda

    module subroutine transeq_z_cuda(self, du, dv, dw, u, v, w, nu, dirps)
      class(cuda_backend_t) :: self
      class(field_t), intent(inout) :: du, dv, dw
      class(field_t), intent(in) :: u, v, w
      real(dp), intent(in) :: nu
      type(dirps_t), intent(in) :: dirps
    end subroutine transeq_z_cuda

    module subroutine transeq_species_cuda( &
      self, dspec, uvw, spec, nu, dirps, sync)
      class(cuda_backend_t) :: self
      class(field_t), intent(inout) :: dspec
      class(field_t), intent(in) :: uvw, spec
      real(dp), intent(in) :: nu
      type(dirps_t), intent(in) :: dirps
      logical, intent(in) :: sync
    end subroutine transeq_species_cuda

    module subroutine transeq_cuda_dist(self, du, dv, dw, u, v, w, nu, dirps, &
                                        blocks, threads)
      class(cuda_backend_t) :: self
      class(field_t), intent(inout) :: du, dv, dw
      class(field_t), intent(in) :: u, v, w
      real(dp), intent(in) :: nu
      type(dirps_t), intent(in) :: dirps
      type(dim3), intent(in) :: blocks, threads
    end subroutine transeq_cuda_dist

    module subroutine transeq_cuda_thom(self, du, dv, dw, u, v, w, dirps)
      class(cuda_backend_t) :: self
      class(field_t), intent(inout) :: du, dv, dw
      class(field_t), intent(in) :: u, v, w
      type(dirps_t), intent(in) :: dirps
    end subroutine transeq_cuda_thom

    module subroutine copy_into_buffers(u_send_s_dev, u_send_e_dev, u_dev, n)
      real(dp), dimension(:, :, :), intent(out) :: u_send_s_dev, &
                                                   u_send_e_dev
      real(dp), dimension(:, :, :), intent(in) :: u_dev
      integer, intent(in) :: n
    end subroutine copy_into_buffers

    ! Compact derivative solves (backend/derivatives.f90)
    module subroutine tds_solve_cuda(self, du, u, tdsops)
      class(cuda_backend_t) :: self
      class(field_t), intent(inout) :: du
      class(field_t), intent(in) :: u
      class(tdsops_t), intent(in) :: tdsops
    end subroutine tds_solve_cuda

    module subroutine stretch_correct_add_cuda(self, d2u, du, tdsops)
      class(cuda_backend_t) :: self
      class(field_t), intent(inout) :: d2u
      class(field_t), intent(in) :: du
      class(tdsops_t), intent(in) :: tdsops
    end subroutine stretch_correct_add_cuda

    module subroutine thom_solve_cuda(self, du, u, tdsops)
      class(cuda_backend_t) :: self
      class(field_t), intent(inout) :: du
      class(field_t), intent(in) :: u
      class(tdsops_t), intent(in) :: tdsops
    end subroutine thom_solve_cuda

    module subroutine tds_solve_dist(self, du, u, tdsops, blocks, threads)
      class(cuda_backend_t) :: self
      class(field_t), intent(inout) :: du
      class(field_t), intent(in) :: u
      class(tdsops_t), intent(in) :: tdsops
      type(dim3), intent(in) :: blocks, threads
    end subroutine tds_solve_dist

    ! Field reordering between pencil directions (backend/reorder.f90)
    module subroutine reorder_cuda(self, u_o, u_i, direction)
      class(cuda_backend_t) :: self
      class(field_t), intent(inout) :: u_o
      class(field_t), intent(in) :: u_i
      integer, intent(in) :: direction
    end subroutine reorder_cuda

    module subroutine sum_yintox_cuda(self, u, u_y)
      class(cuda_backend_t) :: self
      class(field_t), intent(inout) :: u
      class(field_t), intent(in) :: u_y
    end subroutine sum_yintox_cuda

    module subroutine sum_zintox_cuda(self, u, u_z)
      class(cuda_backend_t) :: self
      class(field_t), intent(inout) :: u
      class(field_t), intent(in) :: u_z
    end subroutine sum_zintox_cuda

    ! Element-wise field operations (backend/fieldops.f90)
    module subroutine veccopy_cuda(self, dst, src)
      class(cuda_backend_t) :: self
      class(field_t), intent(inout) :: dst
      class(field_t), intent(in) :: src
    end subroutine veccopy_cuda

    module subroutine vecadd_cuda(self, a, x, b, y)
      class(cuda_backend_t) :: self
      real(dp), intent(in) :: a
      class(field_t), intent(in) :: x
      real(dp), intent(in) :: b
      class(field_t), intent(inout) :: y
    end subroutine vecadd_cuda

    module subroutine vecmult_cuda(self, y, x)
      class(cuda_backend_t) :: self
      class(field_t), intent(inout) :: y
      class(field_t), intent(in) :: x
    end subroutine vecmult_cuda

    module subroutine field_scale_cuda(self, f, a)
      class(cuda_backend_t) :: self
      class(field_t), intent(in) :: f
      real(dp), intent(in) :: a
    end subroutine field_scale_cuda

    module subroutine field_shift_cuda(self, f, a)
      class(cuda_backend_t) :: self
      class(field_t), intent(in) :: f
      real(dp), intent(in) :: a
    end subroutine field_shift_cuda

    ! Field reductions (backend/reductions.f90)
    module real(dp) function scalar_product_cuda(self, x, y) result(s)
      class(cuda_backend_t) :: self
      class(field_t), intent(in) :: x, y
    end function scalar_product_cuda

    module real(dp) function vector_norm_squared_cuda(self, a, b, c) &
      result(norm_squared)
      class(cuda_backend_t) :: self
      class(field_t), intent(in) :: a, b, c
    end function vector_norm_squared_cuda

    module subroutine field_max_mean_cuda( &
      self, max_val, mean_val, f, enforced_data_loc)
      class(cuda_backend_t) :: self
      real(dp), intent(out) :: max_val, mean_val
      class(field_t), intent(in) :: f
      integer, optional, intent(in) :: enforced_data_loc
    end subroutine field_max_mean_cuda

    module subroutine slice_max_sum_cuda(self, max_val, sum_val, f, i_slice, &
                                         enforced_data_loc)
      class(cuda_backend_t) :: self
      real(dp), intent(out) :: max_val, sum_val
      class(field_t), intent(in) :: f
      integer, intent(in) :: i_slice
      integer, optional, intent(in) :: enforced_data_loc
    end subroutine slice_max_sum_cuda

    module subroutine x_slice_weighted_sum_cuda( &
      self, sum_val, f, i_slice, y_weights, z_weights)
      class(cuda_backend_t) :: self
      real(dp), intent(out) :: sum_val
      class(field_t), intent(in) :: f
      integer, intent(in) :: i_slice
      real(dp), intent(in) :: y_weights(:)
      real(dp), optional, intent(in) :: z_weights(:)
    end subroutine x_slice_weighted_sum_cuda

    module real(dp) function field_volume_integral_cuda(self, f) result(s)
      class(cuda_backend_t) :: self
      class(field_t), intent(in) :: f
    end function field_volume_integral_cuda

    module subroutine field_plane_sums_cuda(self, sums, f)
      class(cuda_backend_t) :: self
      real(dp), intent(out) :: sums(:)
      class(field_t), intent(in) :: f
    end subroutine field_plane_sums_cuda

    ! Boundary faces, planes and bands (backend/boundary.f90)
    module subroutine field_set_face_cuda(self, f, c_start, c_end, face, &
                                          bc_start, bc_end, flow_rate_diff)
      class(cuda_backend_t) :: self
      class(field_t), intent(inout) :: f
      real(dp), intent(in) :: c_start, c_end
      integer, intent(in) :: face
      integer, optional, intent(in) :: bc_start, bc_end
      real(dp), optional, intent(in) :: flow_rate_diff
    end subroutine field_set_face_cuda

    module subroutine field_set_y_plane_cuda(self, f, c, plane)
      class(cuda_backend_t) :: self
      class(field_t), intent(inout) :: f
      real(dp), intent(in) :: c
      integer, intent(in) :: plane
    end subroutine field_set_y_plane_cuda

    module subroutine field_set_abl_wall_stress_cuda( &
      self, stress, u, w, sample_plane, sample_weight, stress_plane, &
      drag_coeff, component)
      class(cuda_backend_t) :: self
      class(field_t), intent(inout) :: stress
      class(field_t), intent(in) :: u, w
      integer, intent(in) :: sample_plane, stress_plane, component
      real(dp), intent(in) :: sample_weight, drag_coeff
    end subroutine field_set_abl_wall_stress_cuda

    module subroutine field_shift_blend_x_band_cuda( &
      self, f, lambda, i_start, i_offset, nshift, z_plane_rank)
      class(cuda_backend_t) :: self
      class(field_t), intent(inout) :: f
      real(dp), intent(in) :: lambda(:)
      integer, intent(in) :: i_start, i_offset, nshift
      integer, intent(in) :: z_plane_rank(:)
    end subroutine field_shift_blend_x_band_cuda

    module subroutine field_set_face_from_field_cuda( &
      self, f, f_start, c_end, face, bc_start, bc_end, flow_rate_diff)
      class(cuda_backend_t) :: self
      class(field_t), intent(inout) :: f
      class(field_t), intent(in) :: f_start
      real(dp), intent(in) :: c_end
      integer, intent(in) :: face
      integer, optional, intent(in) :: bc_start, bc_end
      real(dp), optional, intent(in) :: flow_rate_diff
    end subroutine field_set_face_from_field_cuda

    module subroutine set_field_face_data_cuda( &
      self, f, data_start, data_end, face)
      class(cuda_backend_t) :: self
      class(field_t), intent(inout) :: f
      real(dp), dimension(:, :), intent(in) :: data_start
      real(dp), dimension(:, :), optional, intent(in) :: data_end
      integer, intent(in) :: face
    end subroutine set_field_face_data_cuda

    module subroutine field_add_const_x_face_cuda(self, f, c, at_end)
      class(cuda_backend_t) :: self
      class(field_t), intent(inout) :: f
      real(dp), intent(in) :: c
      logical, intent(in) :: at_end
    end subroutine field_add_const_x_face_cuda

    module subroutine field_add_face_from_field_cuda( &
      self, f, g, face, bc_start, bc_end)
      class(cuda_backend_t) :: self
      class(field_t), intent(inout) :: f
      class(field_t), intent(in) :: g
      integer, intent(in) :: face, bc_start, bc_end
    end subroutine field_add_face_from_field_cuda

    ! Quantities derived from velocity gradients (backend/derived.f90)
    module subroutine compute_vorticity_cuda( &
      self, field_out, dudx, dudy, dudz, dvdx, dvdy, dvdz, dwdx, dwdy, dwdz)
      class(cuda_backend_t) :: self
      class(field_t), intent(inout) :: field_out
      class(field_t), intent(in) :: dudx, dudy, dudz
      class(field_t), intent(in) :: dvdx, dvdy, dvdz
      class(field_t), intent(in) :: dwdx, dwdy, dwdz
    end subroutine compute_vorticity_cuda

    module subroutine compute_qcriterion_cuda( &
      self, field_out, dudx, dudy, dudz, dvdx, dvdy, dvdz, dwdx, dwdy, dwdz)
      class(cuda_backend_t) :: self
      class(field_t), intent(inout) :: field_out
      class(field_t), intent(in) :: dudx, dudy, dudz
      class(field_t), intent(in) :: dvdx, dvdy, dvdz
      class(field_t), intent(in) :: dwdx, dwdy, dwdz
    end subroutine compute_qcriterion_cuda

    module subroutine compute_smagorinsky_nut_cuda( &
      self, nut, mixing_length_sq, dudx, dudy, dudz, dvdx, dvdy, dvdz, &
      dwdx, dwdy, dwdz)
      class(cuda_backend_t) :: self
      class(field_t), intent(inout) :: nut
      class(field_t), intent(in) :: mixing_length_sq
      class(field_t), intent(in) :: dudx, dudy, dudz
      class(field_t), intent(in) :: dvdx, dvdy, dvdz
      class(field_t), intent(in) :: dwdx, dwdy, dwdz
    end subroutine compute_smagorinsky_nut_cuda

    module subroutine compute_sgs_stress_cuda( &
      self, stress, nut, gradient_a, gradient_b, scale_a, scale_b)
      class(cuda_backend_t) :: self
      class(field_t), intent(inout) :: stress
      class(field_t), intent(in) :: nut, gradient_a, gradient_b
      real(dp), intent(in) :: scale_a, scale_b
    end subroutine compute_sgs_stress_cuda

    ! Labelled-region and point-source operations (backend/sources.f90)
    module subroutine field_labelled_sums_cuda(self, sums, g, label, a, b, c)
      class(cuda_backend_t) :: self
      real(dp), intent(out) :: sums(:, :)
      class(field_t), intent(in) :: g, label, a, b, c
    end subroutine field_labelled_sums_cuda

    module subroutine field_labelled_axpy_cuda(self, coeffs, g, label, a, b, c)
      class(cuda_backend_t) :: self
      real(dp), intent(in) :: coeffs(:, :)
      class(field_t), intent(in) :: g, label
      class(field_t), intent(inout) :: a, b, c
    end subroutine field_labelled_axpy_cuda

    module subroutine field_sample_points_cuda(self, vals, points, a, b, c)
      class(cuda_backend_t) :: self
      real(dp), intent(out) :: vals(:, :)
      real(dp), intent(in) :: points(:, :)
      class(field_t), intent(in) :: a, b, c
    end subroutine field_sample_points_cuda

    module subroutine field_add_gaussian_sources_cuda( &
      self, a, b, c, points, coeffs, eps, r_cut)
      class(cuda_backend_t) :: self
      class(field_t), intent(inout) :: a, b, c
      real(dp), intent(in) :: points(:, :), coeffs(:, :)
      real(dp), intent(in) :: eps, r_cut
    end subroutine field_add_gaussian_sources_cuda
  end interface

contains

  function init(mesh, allocator) result(backend)
    implicit none

    type(mesh_t), target, intent(inout) :: mesh
    class(allocator_t), target, intent(inout) :: allocator
    type(cuda_backend_t) :: backend

    integer :: n_groups, halo_shape(3), edge_shape(3)

    ! The C++ kernels are compiled separately from the Fortran: make sure
    ! they agree on the pencil width and the working precision.
    if (x3d2_cuda_sz() /= SZ) then
      call abort_run('CUDA kernels were built with SZ = ' &
                     //str(int(x3d2_cuda_sz()))//', the backend uses SZ = ' &
                     //str(SZ))
    end if
    if (x3d2_cuda_real_bytes() /= storage_size(1._dp)/8) then
      call abort_run('CUDA kernels and backend were built with different &
                     &precisions (SINGLE_PREC)')
    end if

    call backend%base_init()

    select type (allocator)
    type is (cuda_allocator_t)
      ! class level access to the allocator
      backend%allocator => allocator
    end select
    backend%mesh => mesh

    backend%xthreads = dim3(SZ, 1, 1)
    backend%xblocks = dim3(backend%allocator%get_n_groups(DIR_X), 1, 1)
    backend%ythreads = dim3(SZ, 1, 1)
    backend%yblocks = dim3(backend%allocator%get_n_groups(DIR_Y), 1, 1)
    backend%zthreads = dim3(SZ, 1, 1)
    backend%zblocks = dim3(backend%allocator%get_n_groups(DIR_Z), 1, 1)

    ! Buffer size should be big enough for the largest MPI exchange.
    n_groups = maxval([backend%allocator%get_n_groups(DIR_X), &
                       backend%allocator%get_n_groups(DIR_Y), &
                       backend%allocator%get_n_groups(DIR_Z)])
    ! The halo buffers, and the edge buffers of one plane
    halo_shape = [SZ, backend%n_halo, n_groups]
    edge_shape = [SZ, 1, n_groups]

    call gpu_allocate(backend%u_send_s_dev, halo_shape, 'a halo buffer')
    call gpu_allocate(backend%u_send_e_dev, halo_shape, 'a halo buffer')
    call gpu_allocate(backend%u_recv_s_dev, halo_shape, 'a halo buffer')
    call gpu_allocate(backend%u_recv_e_dev, halo_shape, 'a halo buffer')
    call gpu_allocate(backend%v_send_s_dev, halo_shape, 'a halo buffer')
    call gpu_allocate(backend%v_send_e_dev, halo_shape, 'a halo buffer')
    call gpu_allocate(backend%v_recv_s_dev, halo_shape, 'a halo buffer')
    call gpu_allocate(backend%v_recv_e_dev, halo_shape, 'a halo buffer')
    call gpu_allocate(backend%w_send_s_dev, halo_shape, 'a halo buffer')
    call gpu_allocate(backend%w_send_e_dev, halo_shape, 'a halo buffer')
    call gpu_allocate(backend%w_recv_s_dev, halo_shape, 'a halo buffer')
    call gpu_allocate(backend%w_recv_e_dev, halo_shape, 'a halo buffer')

    call gpu_allocate(backend%du_send_s_dev, edge_shape, 'a halo buffer')
    call gpu_allocate(backend%du_send_e_dev, edge_shape, 'a halo buffer')
    call gpu_allocate(backend%du_recv_s_dev, edge_shape, 'a halo buffer')
    call gpu_allocate(backend%du_recv_e_dev, edge_shape, 'a halo buffer')
    call gpu_allocate(backend%dud_send_s_dev, edge_shape, 'a halo buffer')
    call gpu_allocate(backend%dud_send_e_dev, edge_shape, 'a halo buffer')
    call gpu_allocate(backend%dud_recv_s_dev, edge_shape, 'a halo buffer')
    call gpu_allocate(backend%dud_recv_e_dev, edge_shape, 'a halo buffer')
    call gpu_allocate(backend%d2u_send_s_dev, edge_shape, 'a halo buffer')
    call gpu_allocate(backend%d2u_send_e_dev, edge_shape, 'a halo buffer')
    call gpu_allocate(backend%d2u_recv_s_dev, edge_shape, 'a halo buffer')
    call gpu_allocate(backend%d2u_recv_e_dev, edge_shape, 'a halo buffer')

  end function init

  subroutine alloc_cuda_tdsops( &
    self, tdsops, n_tds, delta, operation, scheme, bc_start, bc_end, &
    stretch, stretch_correct, n_halo, from_to, sym, c_nu, nu0_nu, &
    filter_alpha &
    )
    implicit none

    class(cuda_backend_t) :: self
    class(tdsops_t), allocatable, intent(inout) :: tdsops
    integer, intent(in) :: n_tds
    real(dp), intent(in) :: delta
    character(*), intent(in) :: operation, scheme
    integer, intent(in) :: bc_start, bc_end
    real(dp), optional, intent(in) :: stretch(:), stretch_correct(:)
    integer, optional, intent(in) :: n_halo
    character(*), optional, intent(in) :: from_to
    logical, optional, intent(in) :: sym
    real(dp), optional, intent(in) :: c_nu, nu0_nu
    real(dp), optional, intent(in) :: filter_alpha

    allocate (cuda_tdsops_t :: tdsops)

    select type (tdsops)
    type is (cuda_tdsops_t)
      tdsops = cuda_tdsops_t(n_tds, delta, operation, scheme, bc_start, &
                             bc_end, stretch, stretch_correct, n_halo, &
                             from_to, sym, c_nu, nu0_nu, filter_alpha)
    end select

  end subroutine alloc_cuda_tdsops

  subroutine sync_cuda(self)
    implicit none

    class(cuda_backend_t) :: self
    call check_cuda(x3d2_gpu_device_sync(), 'cudaDeviceSynchronize')

  end subroutine sync_cuda

  logical function supports_device_field_export_cuda(self, f)
    implicit none

    class(cuda_backend_t), intent(in) :: self
    class(field_t), intent(in) :: f

    select type (f)
    type is (cuda_field_t)
      supports_device_field_export_cuda = .true.
    class default
      supports_device_field_export_cuda = .false.
    end select

  end function supports_device_field_export_cuda

  subroutine export_field_to_device_cuda(self, buffer, f, dims, to_sp)
    !! DIR_X fields are reordered and unpadded by a single kernel. DIR_C
    !! fields are unpadded directly, and DIR_Y/DIR_Z fields are reordered
    !! to DIR_C first. Precision conversion happens in the same kernel.
    implicit none

    class(cuda_backend_t) :: self
    type(c_ptr), intent(in) :: buffer
    class(field_t), intent(in) :: f
    integer, intent(in) :: dims(3)
    logical, intent(in) :: to_sp

    real(dp), pointer, contiguous, dimension(:, :, :) :: f_d, out_dp
    real(sp), pointer, contiguous, dimension(:, :, :) :: out_sp
    class(field_t), pointer :: f_c
    integer :: dims_padded(3), ierr

    dims_padded = self%allocator%get_padded_dims(DIR_C)
    if (any(dims < 1) .or. any(dims > dims_padded)) then
      call abort_run("export_field_to_device: dims exceed the field extent")
    end if

    if (to_sp) then
      call c_f_pointer(buffer, out_sp, dims)
    else
      call c_f_pointer(buffer, out_dp, dims)
    end if

    f_c => null()
    if (f%dir == DIR_X) then
      call resolve_field_t(f_d, f)
      if (to_sp) then
        ierr = x3d2_cuda_pack_x2c_sp(out_sp, f_d, size(f_d, 2), dims(1), &
                                     dims(2), dims(3), dims_padded(3))
      else
        ierr = x3d2_cuda_pack_x2c_wp(out_dp, f_d, size(f_d, 2), dims(1), &
                                     dims(2), dims(3), dims_padded(3))
      end if
    else
      if (f%dir == DIR_C) then
        call resolve_field_t(f_d, f)
      else
        f_c => self%allocator%get_block(DIR_C)
        call self%reorder(f_c, f, get_rdr_from_dirs(f%dir, DIR_C))
        call resolve_field_t(f_d, f_c)
      end if

      if (to_sp) then
        ierr = x3d2_cuda_pack_c_sp(out_sp, f_d, size(f_d, 1), size(f_d, 2), &
                                   dims(1), dims(2), dims(3))
      else
        ierr = x3d2_cuda_pack_c_wp(out_dp, f_d, size(f_d, 1), size(f_d, 2), &
                                   dims(1), dims(2), dims(3))
      end if
    end if
    call check_cuda(ierr, "export_field_to_device: kernel launch")

    ! Complete the pack before a consumer on another stream reads it.
    call check_cuda(x3d2_gpu_stream_sync(), &
                    "export_field_to_device: stream synchronisation")

    if (associated(f_c)) call self%allocator%release_block(f_c)

  end subroutine export_field_to_device_cuda

  subroutine get_device_bw_info_cuda(self, mem_clock_rt, mem_bus_width, &
                                     available)
    implicit none

    class(cuda_backend_t) :: self
    integer, intent(out) :: mem_clock_rt
    integer, intent(out) :: mem_bus_width
    logical, intent(out) :: available
    available = x3d2_gpu_memory_bus(mem_clock_rt, mem_bus_width) == 0

  end subroutine get_device_bw_info_cuda

  subroutine copy_data_to_f_cuda(self, f, data)
    class(cuda_backend_t), intent(inout) :: self
    class(field_t), intent(inout) :: f
    real(dp), dimension(:, :, :), intent(inout) :: data

    select type (f)
    type is (cuda_field_t)
      call gpu_upload(f%data_d, data)
    end select
  end subroutine copy_data_to_f_cuda

  subroutine copy_f_to_data_cuda(self, data, f)
    class(cuda_backend_t), intent(inout) :: self
    real(dp), dimension(:, :, :), intent(out) :: data
    class(field_t), intent(in) :: f

    select type (f)
    type is (cuda_field_t)
      call gpu_download(data, f%data_d)
    end select
  end subroutine copy_f_to_data_cuda

  subroutine init_cuda_poisson_fft(self, mesh, xdirps, ydirps, zdirps, lowmem)
    implicit none

    class(cuda_backend_t) :: self
    type(mesh_t), target, intent(in) :: mesh
    type(dirps_t), intent(in) :: xdirps, ydirps, zdirps
    logical, optional, intent(in) :: lowmem

    call create_cuda_poisson_fft(self%poisson_fft, mesh, xdirps, ydirps, &
                                 zdirps, lowmem)

  end subroutine init_cuda_poisson_fft

  subroutine resolve_field_t(u_dev, u)
    real(dp), pointer, dimension(:, :, :), intent(out) :: u_dev
    class(field_t), intent(in) :: u

    select type (u)
    type is (cuda_field_t)
      u_dev => u%data_d
    end select

  end subroutine resolve_field_t

end module m_cuda_backend
