module m_cuda_kernels_boundary
  !! Interfaces to the CUDA C++ boundary kernels (boundary.cu), which set
  !! faces, planes and bands of DIR_X fields. Each field is passed with the
  !! dimension-2 extent of its (SZ, n2, *) array; nx, ny and nz are the
  !! field's extents. Flags are 0 or 1. Planes and positions along x are
  !! 1-based. Each launcher returns the launch status.
  use iso_c_binding, only: c_int

  use m_common, only: dp

  implicit none

  interface
    integer(c_int) function x3d2_cuda_field_set_y_face( &
      f, f_n2, c_start, c_end, set_start, set_end, nx, ny, nz, nz_pad) &
      bind(c, name='x3d2_cuda_field_set_y_face')
      import :: c_int, dp
      !dir$ ignore_tkr (d) f
      real(dp), intent(inout) :: f(*)
      real(dp), value :: c_start, c_end
      integer(c_int), value :: f_n2, set_start, set_end, nx, ny, nz, nz_pad
    end function x3d2_cuda_field_set_y_face

    integer(c_int) function x3d2_cuda_field_set_y_face_from_field( &
      f, f_n2, f_start, f_start_n2, nx, ny, nz) &
      bind(c, name='x3d2_cuda_field_set_y_face_from_field')
      import :: c_int, dp
      !dir$ ignore_tkr (d) f
      real(dp), intent(inout) :: f(*)
      !dir$ ignore_tkr (d) f_start
      real(dp), intent(in) :: f_start(*)
      integer(c_int), value :: f_n2, f_start_n2, nx, ny, nz
    end function x3d2_cuda_field_set_y_face_from_field

    integer(c_int) function x3d2_cuda_field_set_y_face_from_plane( &
      f, f_n2, p_start, p_end, apply_end, nx, ny, nz) &
      bind(c, name='x3d2_cuda_field_set_y_face_from_plane')
      import :: c_int, dp
      !dir$ ignore_tkr (d) f
      real(dp), intent(inout) :: f(*)
      !dir$ ignore_tkr (d) p_start, p_end
      real(dp), intent(in) :: p_start(*), p_end(*)
      integer(c_int), value :: f_n2, apply_end, nx, ny, nz
    end function x3d2_cuda_field_set_y_face_from_plane

    integer(c_int) function x3d2_cuda_field_add_y_face_from_field( &
      f, f_n2, g, g_n2, set_start, set_end, nx, ny, nz) &
      bind(c, name='x3d2_cuda_field_add_y_face_from_field')
      import :: c_int, dp
      !dir$ ignore_tkr (d) f
      real(dp), intent(inout) :: f(*)
      !dir$ ignore_tkr (d) g
      real(dp), intent(in) :: g(*)
      integer(c_int), value :: f_n2, g_n2, set_start, set_end, nx, ny, nz
    end function x3d2_cuda_field_add_y_face_from_field

    integer(c_int) function x3d2_cuda_field_set_y_plane(f, f_n2, c, plane, &
                                                        nx, nz) &
      bind(c, name='x3d2_cuda_field_set_y_plane')
      import :: c_int, dp
      !dir$ ignore_tkr (d) f
      real(dp), intent(inout) :: f(*)
      real(dp), value :: c
      integer(c_int), value :: f_n2, plane, nx, nz
    end function x3d2_cuda_field_set_y_plane

    integer(c_int) function x3d2_cuda_field_set_abl_wall_stress( &
      stress, stress_n2, u, u_n2, w, w_n2, drag_coeff, upper_weight, &
      sample_plane, upper_plane, stress_plane, nx, nz, component) &
      bind(c, name='x3d2_cuda_field_set_abl_wall_stress')
      import :: c_int, dp
      !dir$ ignore_tkr (d) stress
      real(dp), intent(inout) :: stress(*)
      !dir$ ignore_tkr (d) u, w
      real(dp), intent(in) :: u(*), w(*)
      real(dp), value :: drag_coeff, upper_weight
      integer(c_int), value :: stress_n2, u_n2, w_n2, sample_plane, &
                               upper_plane, stress_plane, nx, nz, component
    end function x3d2_cuda_field_set_abl_wall_stress

    integer(c_int) function x3d2_cuda_field_set_z_face( &
      f, f_n2, c_start, c_end, set_start, set_end, nx, ny, nz, nz_pad) &
      bind(c, name='x3d2_cuda_field_set_z_face')
      import :: c_int, dp
      !dir$ ignore_tkr (d) f
      real(dp), intent(inout) :: f(*)
      real(dp), value :: c_start, c_end
      integer(c_int), value :: f_n2, set_start, set_end, nx, ny, nz, nz_pad
    end function x3d2_cuda_field_set_z_face

    integer(c_int) function x3d2_cuda_field_set_x_face( &
      f, f_n2, c_start, c_end, dirichlet_start, dirichlet_end, &
      flow_rate_diff, nx, ny, nz) &
      bind(c, name='x3d2_cuda_field_set_x_face')
      import :: c_int, dp
      !dir$ ignore_tkr (d) f
      real(dp), intent(inout) :: f(*)
      real(dp), value :: c_start, c_end, flow_rate_diff
      integer(c_int), value :: f_n2, dirichlet_start, dirichlet_end, nx, &
                               ny, nz
    end function x3d2_cuda_field_set_x_face

    integer(c_int) function x3d2_cuda_field_set_x_face_from_field( &
      f, f_n2, f_start, f_start_n2, c_end, dirichlet_start, dirichlet_end, &
      flow_rate_diff, nx, ny, nz) &
      bind(c, name='x3d2_cuda_field_set_x_face_from_field')
      import :: c_int, dp
      !dir$ ignore_tkr (d) f
      real(dp), intent(inout) :: f(*)
      !dir$ ignore_tkr (d) f_start
      real(dp), intent(in) :: f_start(*)
      real(dp), value :: c_end, flow_rate_diff
      integer(c_int), value :: f_n2, f_start_n2, dirichlet_start, &
                               dirichlet_end, nx, ny, nz
    end function x3d2_cuda_field_set_x_face_from_field

    integer(c_int) function x3d2_cuda_field_set_x_face_from_plane( &
      f, f_n2, p_start, p_end, apply_end, nx, ny, nz) &
      bind(c, name='x3d2_cuda_field_set_x_face_from_plane')
      import :: c_int, dp
      !dir$ ignore_tkr (d) f
      real(dp), intent(inout) :: f(*)
      !dir$ ignore_tkr (d) p_start, p_end
      real(dp), intent(in) :: p_start(*), p_end(*)
      integer(c_int), value :: f_n2, apply_end, nx, ny, nz
    end function x3d2_cuda_field_set_x_face_from_plane

    integer(c_int) function x3d2_cuda_add_scalar_x_face(f, f_n2, c, &
                                                        j_plane, ny, nz) &
      bind(c, name='x3d2_cuda_add_scalar_x_face')
      import :: c_int, dp
      !dir$ ignore_tkr (d) f
      real(dp), intent(inout) :: f(*)
      real(dp), value :: c
      integer(c_int), value :: f_n2, j_plane, ny, nz
    end function x3d2_cuda_add_scalar_x_face

    integer(c_int) function x3d2_cuda_field_add_x_face_from_field( &
      f, f_n2, g, g_n2, set_start, set_end, nx, ny, nz) &
      bind(c, name='x3d2_cuda_field_add_x_face_from_field')
      import :: c_int, dp
      !dir$ ignore_tkr (d) f
      real(dp), intent(inout) :: f(*)
      !dir$ ignore_tkr (d) g
      real(dp), intent(in) :: g(*)
      integer(c_int), value :: f_n2, g_n2, set_start, set_end, nx, ny, nz
    end function x3d2_cuda_field_add_x_face_from_field

    integer(c_int) function x3d2_cuda_field_get_x_band( &
      band, f, f_n2, j_start, nband, ny, nz) &
      bind(c, name='x3d2_cuda_field_get_x_band')
      import :: c_int, dp
      !dir$ ignore_tkr (d) band
      real(dp), intent(out) :: band(*)
      !dir$ ignore_tkr (d) f
      real(dp), intent(in) :: f(*)
      integer(c_int), value :: f_n2, j_start, nband, ny, nz
    end function x3d2_cuda_field_get_x_band

    integer(c_int) function x3d2_cuda_field_blend_x_band( &
      f, f_n2, band, lambda, j_start, nband, ny, nz) &
      bind(c, name='x3d2_cuda_field_blend_x_band')
      import :: c_int, dp
      !dir$ ignore_tkr (d) f
      real(dp), intent(inout) :: f(*)
      !dir$ ignore_tkr (d) band, lambda
      real(dp), intent(in) :: band(*), lambda(*)
      integer(c_int), value :: f_n2, j_start, nband, ny, nz
    end function x3d2_cuda_field_blend_x_band
  end interface

end module m_cuda_kernels_boundary
