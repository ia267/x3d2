module m_cuda_kernels_reorder
  !! Interfaces to the CUDA C++ reorder kernels (reorder.cu). Pencil arrays
  !! are passed with their dimension-2 extent, DIR_C arrays with their first
  !! two extents; nx_p, ny_p and nz_p are the padded dimensions of the
  !! domain, from which each launcher takes its launch shape. Every launcher
  !! returns the launch status.
  use iso_c_binding, only: c_int

  use m_common, only: dp, sp

  implicit none

  interface
    integer(c_int) function x3d2_cuda_reorder_x2y(u_y, y_n2, u_x, x_n2, &
                                                  nx_p, ny_p, nz_p) &
      bind(c, name='x3d2_cuda_reorder_x2y')
      import :: c_int, dp
      integer(c_int), value :: y_n2, x_n2, nx_p, ny_p, nz_p
      !dir$ ignore_tkr (d) u_y
      real(dp), intent(out) :: u_y(*)
      !dir$ ignore_tkr (d) u_x
      real(dp), intent(in) :: u_x(*)
    end function x3d2_cuda_reorder_x2y

    integer(c_int) function x3d2_cuda_reorder_x2z(u_z, z_n2, u_x, x_n2, &
                                                  nx_p, ny_p, nz_p) &
      bind(c, name='x3d2_cuda_reorder_x2z')
      import :: c_int, dp
      integer(c_int), value :: z_n2, x_n2, nx_p, ny_p, nz_p
      !dir$ ignore_tkr (d) u_z
      real(dp), intent(out) :: u_z(*)
      !dir$ ignore_tkr (d) u_x
      real(dp), intent(in) :: u_x(*)
    end function x3d2_cuda_reorder_x2z

    integer(c_int) function x3d2_cuda_reorder_y2x(u_x, x_n2, u_y, y_n2, &
                                                  nx_p, ny_p, nz_p) &
      bind(c, name='x3d2_cuda_reorder_y2x')
      import :: c_int, dp
      integer(c_int), value :: x_n2, y_n2, nx_p, ny_p, nz_p
      !dir$ ignore_tkr (d) u_x
      real(dp), intent(out) :: u_x(*)
      !dir$ ignore_tkr (d) u_y
      real(dp), intent(in) :: u_y(*)
    end function x3d2_cuda_reorder_y2x

    integer(c_int) function x3d2_cuda_reorder_y2z(u_z, z_n2, u_y, y_n2, &
                                                  nx_p, ny_p, nz_p) &
      bind(c, name='x3d2_cuda_reorder_y2z')
      import :: c_int, dp
      integer(c_int), value :: z_n2, y_n2, nx_p, ny_p, nz_p
      !dir$ ignore_tkr (d) u_z
      real(dp), intent(out) :: u_z(*)
      !dir$ ignore_tkr (d) u_y
      real(dp), intent(in) :: u_y(*)
    end function x3d2_cuda_reorder_y2z

    integer(c_int) function x3d2_cuda_reorder_z2x(u_x, x_n2, u_z, z_n2, &
                                                  nx_p, ny_p, nz_p) &
      bind(c, name='x3d2_cuda_reorder_z2x')
      import :: c_int, dp
      integer(c_int), value :: x_n2, z_n2, nx_p, ny_p, nz_p
      !dir$ ignore_tkr (d) u_x
      real(dp), intent(out) :: u_x(*)
      !dir$ ignore_tkr (d) u_z
      real(dp), intent(in) :: u_z(*)
    end function x3d2_cuda_reorder_z2x

    integer(c_int) function x3d2_cuda_reorder_z2y(u_y, y_n2, u_z, z_n2, &
                                                  nx_p, ny_p, nz_p) &
      bind(c, name='x3d2_cuda_reorder_z2y')
      import :: c_int, dp
      integer(c_int), value :: y_n2, z_n2, nx_p, ny_p, nz_p
      !dir$ ignore_tkr (d) u_y
      real(dp), intent(out) :: u_y(*)
      !dir$ ignore_tkr (d) u_z
      real(dp), intent(in) :: u_z(*)
    end function x3d2_cuda_reorder_z2y

    integer(c_int) function x3d2_cuda_sum_yintox(u_x, x_n2, u_y, y_n2, &
                                                 nx_p, ny_p, nz_p) &
      bind(c, name='x3d2_cuda_sum_yintox')
      import :: c_int, dp
      integer(c_int), value :: x_n2, y_n2, nx_p, ny_p, nz_p
      !dir$ ignore_tkr (d) u_x
      real(dp), intent(inout) :: u_x(*)
      !dir$ ignore_tkr (d) u_y
      real(dp), intent(in) :: u_y(*)
    end function x3d2_cuda_sum_yintox

    integer(c_int) function x3d2_cuda_sum_zintox(u_x, x_n2, u_z, z_n2, &
                                                 nx_p, ny_p, nz_p) &
      bind(c, name='x3d2_cuda_sum_zintox')
      import :: c_int, dp
      integer(c_int), value :: x_n2, z_n2, nx_p, ny_p, nz_p
      !dir$ ignore_tkr (d) u_x
      real(dp), intent(inout) :: u_x(*)
      !dir$ ignore_tkr (d) u_z
      real(dp), intent(in) :: u_z(*)
    end function x3d2_cuda_sum_zintox

    integer(c_int) function x3d2_cuda_reorder_c2x(u_x, x_n2, u_c, c_n1, c_n2, &
                                                  nx_p, ny_p, nz_p) &
      bind(c, name='x3d2_cuda_reorder_c2x')
      import :: c_int, dp
      integer(c_int), value :: x_n2, c_n1, c_n2, nx_p, ny_p, nz_p
      !dir$ ignore_tkr (d) u_x
      real(dp), intent(out) :: u_x(*)
      !dir$ ignore_tkr (d) u_c
      real(dp), intent(in) :: u_c(*)
    end function x3d2_cuda_reorder_c2x

    integer(c_int) function x3d2_cuda_reorder_x2c(u_c, c_n1, c_n2, u_x, x_n2, &
                                                  nx_p, ny_p, nz_p) &
      bind(c, name='x3d2_cuda_reorder_x2c')
      import :: c_int, dp
      integer(c_int), value :: c_n1, c_n2, x_n2, nx_p, ny_p, nz_p
      !dir$ ignore_tkr (d) u_c
      real(dp), intent(out) :: u_c(*)
      !dir$ ignore_tkr (d) u_x
      real(dp), intent(in) :: u_x(*)
    end function x3d2_cuda_reorder_x2c

    integer(c_int) function x3d2_cuda_pack_x2c_wp(u_c, u_x, x_n2, nx, ny, &
                                                  nz, nz_p) &
      bind(c, name='x3d2_cuda_pack_x2c_wp')
      !! DIR_X field u_x into u_c(nx, ny, nz), without the padding
      import :: c_int, dp
      integer(c_int), value :: x_n2, nx, ny, nz, nz_p
      !dir$ ignore_tkr (d) u_c
      real(dp), intent(out) :: u_c(*)
      !dir$ ignore_tkr (d) u_x
      real(dp), intent(in) :: u_x(*)
    end function x3d2_cuda_pack_x2c_wp

    integer(c_int) function x3d2_cuda_pack_c_wp(u_o, u_c, c_n1, c_n2, nx, &
                                                ny, nz) &
      bind(c, name='x3d2_cuda_pack_c_wp')
      !! DIR_C field u_c into u_o(nx, ny, nz), without the padding
      import :: c_int, dp
      integer(c_int), value :: c_n1, c_n2, nx, ny, nz
      !dir$ ignore_tkr (d) u_o
      real(dp), intent(out) :: u_o(*)
      !dir$ ignore_tkr (d) u_c
      real(dp), intent(in) :: u_c(*)
    end function x3d2_cuda_pack_c_wp

    integer(c_int) function x3d2_cuda_pack_x2c_sp(u_c, u_x, x_n2, nx, ny, &
                                                  nz, nz_p) &
      bind(c, name='x3d2_cuda_pack_x2c_sp')
      !! DIR_X field u_x into u_c(nx, ny, nz), without the padding
      import :: c_int, dp, sp
      integer(c_int), value :: x_n2, nx, ny, nz, nz_p
      !dir$ ignore_tkr (d) u_c
      real(sp), intent(out) :: u_c(*)
      !dir$ ignore_tkr (d) u_x
      real(dp), intent(in) :: u_x(*)
    end function x3d2_cuda_pack_x2c_sp

    integer(c_int) function x3d2_cuda_pack_c_sp(u_o, u_c, c_n1, c_n2, nx, &
                                                ny, nz) &
      bind(c, name='x3d2_cuda_pack_c_sp')
      !! DIR_C field u_c into u_o(nx, ny, nz), without the padding
      import :: c_int, dp, sp
      integer(c_int), value :: c_n1, c_n2, nx, ny, nz
      !dir$ ignore_tkr (d) u_o
      real(sp), intent(out) :: u_o(*)
      !dir$ ignore_tkr (d) u_c
      real(dp), intent(in) :: u_c(*)
    end function x3d2_cuda_pack_c_sp
  end interface

end module m_cuda_kernels_reorder
