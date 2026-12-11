module m_cuda_kernels_spectral
  !! Interfaces to the CUDA C++ kernels of the FFT Poisson solvers
  !! (spectral.cu). Each array comes with its leading extents (n1, n2[, n3]);
  !! nx, ny, nz, or the slab sizes, are the logical sizes. fold_z is 0 or 1.
  !! Each launcher returns the launch status.
  use iso_c_binding, only: c_int

  use m_common, only: dp

  implicit none

  interface
    integer(c_int) function x3d2_cuda_memcpy3d( &
      dst, dst_n1, dst_n2, src, src_n1, src_n2, nx, ny, nz) &
      bind(c, name='x3d2_cuda_memcpy3d')
      !! dst(1:nx, 1:ny, 1:nz) = src(1:nx, 1:ny, 1:nz)
      import :: c_int, dp
      real(dp), device, intent(inout) :: dst(*)
      real(dp), device, intent(in) :: src(*)
      integer(c_int), value :: dst_n1, dst_n2, src_n1, src_n2, nx, ny, nz
    end function x3d2_cuda_memcpy3d

    integer(c_int) function x3d2_cuda_memcpy3d_transpose( &
      dst, dst_n1, dst_n2, src, src_n1, src_n2, nx, ny, nz) &
      bind(c, name='x3d2_cuda_memcpy3d_transpose')
      !! dst(j, i, k) = src(i, j, k) over (nx, ny, nz)
      import :: c_int, dp
      real(dp), device, intent(inout) :: dst(*)
      real(dp), device, intent(in) :: src(*)
      integer(c_int), value :: dst_n1, dst_n2, src_n1, src_n2, nx, ny, nz
    end function x3d2_cuda_memcpy3d_transpose

    integer(c_int) function x3d2_cuda_memcpy3d_transpose_back( &
      dst, dst_n1, dst_n2, src, src_n1, src_n2, nx, ny, nz) &
      bind(c, name='x3d2_cuda_memcpy3d_transpose_back')
      !! dst(i, j, k) = src(j, i, k) over (nx, ny, nz)
      import :: c_int, dp
      real(dp), device, intent(inout) :: dst(*)
      real(dp), device, intent(in) :: src(*)
      integer(c_int), value :: dst_n1, dst_n2, src_n1, src_n2, nx, ny, nz
    end function x3d2_cuda_memcpy3d_transpose_back

    integer(c_int) function x3d2_cuda_transpose_xyz_to_zxy( &
      dst, dst_n1, dst_n2, src, src_n1, src_n2, nx, ny, nz, fold_z) &
      bind(c, name='x3d2_cuda_transpose_xyz_to_zxy')
      !! dst(k, i, j) = src(i, j, k), k folded with fold_z (111)
      import :: c_int, dp
      real(dp), device, intent(inout) :: dst(*)
      real(dp), device, intent(in) :: src(*)
      integer(c_int), value :: dst_n1, dst_n2, src_n1, src_n2, nx, ny, nz, &
                               fold_z
    end function x3d2_cuda_transpose_xyz_to_zxy

    integer(c_int) function x3d2_cuda_transpose_zxy_to_xyz( &
      dst, dst_n1, dst_n2, src, src_n1, src_n2, nx, ny, nz, fold_z) &
      bind(c, name='x3d2_cuda_transpose_zxy_to_xyz')
      !! The inverse of x3d2_cuda_transpose_xyz_to_zxy
      import :: c_int, dp
      real(dp), device, intent(inout) :: dst(*)
      real(dp), device, intent(in) :: src(*)
      integer(c_int), value :: dst_n1, dst_n2, src_n1, src_n2, nx, ny, nz, &
                               fold_z
    end function x3d2_cuda_transpose_zxy_to_xyz

    integer(c_int) function x3d2_cuda_pack_zslab_to_alltoall( &
      sendbuf, buf_n1, buf_n2, buf_n3, src, src_n1, src_n2, nx, ny_l, nz_l, &
      nproc) bind(c, name='x3d2_cuda_pack_zslab_to_alltoall')
      !! sendbuf(k, i, j, s) = src(i, (s-1)*ny_l + j, k)
      import :: c_int, dp
      real(dp), device, intent(inout) :: sendbuf(*)
      real(dp), device, intent(in) :: src(*)
      integer(c_int), value :: buf_n1, buf_n2, buf_n3, src_n1, src_n2, nx, &
                               ny_l, nz_l, nproc
    end function x3d2_cuda_pack_zslab_to_alltoall

    integer(c_int) function x3d2_cuda_unpack_alltoall_to_zslab( &
      dst, dst_n1, dst_n2, recvbuf, buf_n1, buf_n2, buf_n3, nx, ny_l, nz_l, &
      nproc) bind(c, name='x3d2_cuda_unpack_alltoall_to_zslab')
      !! The inverse of x3d2_cuda_pack_zslab_to_alltoall
      import :: c_int, dp
      real(dp), device, intent(inout) :: dst(*)
      real(dp), device, intent(in) :: recvbuf(*)
      integer(c_int), value :: dst_n1, dst_n2, buf_n1, buf_n2, buf_n3, nx, &
                               ny_l, nz_l, nproc
    end function x3d2_cuda_unpack_alltoall_to_zslab

    integer(c_int) function x3d2_cuda_unpack_110_yslab( &
      dst, dst_n1, dst_n2, recvbuf, buf_n1, buf_n2, buf_n3, nx, ny_l, nz_l, &
      nproc, fold_z) bind(c, name='x3d2_cuda_unpack_110_yslab')
      !! dst((s-1)*nz_l + k, i, j) = recvbuf(k, i, j, s), z folded with
      !! fold_z (111)
      import :: c_int, dp
      real(dp), device, intent(inout) :: dst(*)
      real(dp), device, intent(in) :: recvbuf(*)
      integer(c_int), value :: dst_n1, dst_n2, buf_n1, buf_n2, buf_n3, nx, &
                               ny_l, nz_l, nproc, fold_z
    end function x3d2_cuda_unpack_110_yslab

    integer(c_int) function x3d2_cuda_pack_110_yslab( &
      sendbuf, buf_n1, buf_n2, buf_n3, src, src_n1, src_n2, nx, ny_l, nz_l, &
      nproc, fold_z) bind(c, name='x3d2_cuda_pack_110_yslab')
      !! The inverse of x3d2_cuda_unpack_110_yslab
      import :: c_int, dp
      real(dp), device, intent(inout) :: sendbuf(*)
      real(dp), device, intent(in) :: src(*)
      integer(c_int), value :: buf_n1, buf_n2, buf_n3, src_n1, src_n2, nx, &
                               ny_l, nz_l, nproc, fold_z
    end function x3d2_cuda_pack_110_yslab

    integer(c_int) function x3d2_cuda_pack_010_yslab( &
      sendbuf, buf_n1, buf_n2, buf_n3, src, src_n1, src_n2, nx, ny_l, nz_l, &
      nproc) bind(c, name='x3d2_cuda_pack_010_yslab')
      !! sendbuf(k, i, j, s) = src(i, j, (s-1)*nz_l + k)
      import :: c_int, dp
      real(dp), device, intent(inout) :: sendbuf(*)
      real(dp), device, intent(in) :: src(*)
      integer(c_int), value :: buf_n1, buf_n2, buf_n3, src_n1, src_n2, nx, &
                               ny_l, nz_l, nproc
    end function x3d2_cuda_pack_010_yslab

    integer(c_int) function x3d2_cuda_unpack_010_yslab( &
      dst, dst_n1, dst_n2, recvbuf, buf_n1, buf_n2, buf_n3, nx, ny_l, nz_l, &
      nproc) bind(c, name='x3d2_cuda_unpack_010_yslab')
      !! The inverse of x3d2_cuda_pack_010_yslab
      import :: c_int, dp
      real(dp), device, intent(inout) :: dst(*)
      real(dp), device, intent(in) :: recvbuf(*)
      integer(c_int), value :: dst_n1, dst_n2, buf_n1, buf_n2, buf_n3, nx, &
                               ny_l, nz_l, nproc
    end function x3d2_cuda_unpack_010_yslab

    integer(c_int) function x3d2_cuda_enforce_periodicity_x( &
      f_out, f_in, n1, n2, nx, ny, nz) &
      bind(c, name='x3d2_cuda_enforce_periodicity_x')
      !! Folds x lines of nx points (gathering); f_out and f_in are
      !! (n1, n2, *)
      import :: c_int, dp
      real(dp), device, intent(inout) :: f_out(*)
      real(dp), device, intent(in) :: f_in(*)
      integer(c_int), value :: n1, n2, nx, ny, nz
    end function x3d2_cuda_enforce_periodicity_x

    integer(c_int) function x3d2_cuda_undo_periodicity_x( &
      f_out, f_in, n1, n2, nx, ny, nz) &
      bind(c, name='x3d2_cuda_undo_periodicity_x')
      import :: c_int, dp
      real(dp), device, intent(inout) :: f_out(*)
      real(dp), device, intent(in) :: f_in(*)
      integer(c_int), value :: n1, n2, nx, ny, nz
    end function x3d2_cuda_undo_periodicity_x

    integer(c_int) function x3d2_cuda_enforce_periodicity_y( &
      f_out, f_in, n1, n2, nx, ny, nz) &
      bind(c, name='x3d2_cuda_enforce_periodicity_y')
      import :: c_int, dp
      real(dp), device, intent(inout) :: f_out(*)
      real(dp), device, intent(in) :: f_in(*)
      integer(c_int), value :: n1, n2, nx, ny, nz
    end function x3d2_cuda_enforce_periodicity_y

    integer(c_int) function x3d2_cuda_undo_periodicity_y( &
      f_out, f_in, n1, n2, nx, ny, nz) &
      bind(c, name='x3d2_cuda_undo_periodicity_y')
      import :: c_int, dp
      real(dp), device, intent(inout) :: f_out(*)
      real(dp), device, intent(in) :: f_in(*)
      integer(c_int), value :: n1, n2, nx, ny, nz
    end function x3d2_cuda_undo_periodicity_y

    integer(c_int) function x3d2_cuda_enforce_periodicity_xy( &
      f_out, f_in, n1, n2, nx, ny, nz) &
      bind(c, name='x3d2_cuda_enforce_periodicity_xy')
      import :: c_int, dp
      real(dp), device, intent(inout) :: f_out(*)
      real(dp), device, intent(in) :: f_in(*)
      integer(c_int), value :: n1, n2, nx, ny, nz
    end function x3d2_cuda_enforce_periodicity_xy

    integer(c_int) function x3d2_cuda_undo_periodicity_xy( &
      f_out, f_in, n1, n2, nx, ny, nz) &
      bind(c, name='x3d2_cuda_undo_periodicity_xy')
      import :: c_int, dp
      real(dp), device, intent(inout) :: f_out(*)
      real(dp), device, intent(in) :: f_in(*)
      integer(c_int), value :: n1, n2, nx, ny, nz
    end function x3d2_cuda_undo_periodicity_xy

    integer(c_int) function x3d2_cuda_pack_spectral_plane( &
      plane, plane_n1, div_u, div_n1, div_n2, nx_spec, nz_spec) &
      bind(c, name='x3d2_cuda_pack_spectral_plane')
      !! plane(i, k) = div_u(i, 1, k)
      import :: c_int, dp
      complex(dp), device, intent(inout) :: plane(*)
      complex(dp), device, intent(in) :: div_u(*)
      integer(c_int), value :: plane_n1, div_n1, div_n2, nx_spec, nz_spec
    end function x3d2_cuda_pack_spectral_plane

    ! Spectral post-processing of the 000, 010 and 100 cases. div_u and
    ! waves are complex (n1, n2, *) slabs; nx, ny, nz are the global sizes;
    ! n_k is the number of dim3 modes in the slab.

    integer(c_int) function x3d2_cuda_process_spectral_000( &
      div_u, du_n1, du_n2, waves, w_n1, w_n2, nx_spec, ny_spec, n_k, &
      y_sp_st, nx, ny, nz, ax, bx, ay, by, az, bz) &
      bind(c, name='x3d2_cuda_process_spectral_000')
      import :: c_int, dp
      complex(dp), device, intent(inout) :: div_u(*)
      complex(dp), device, intent(in) :: waves(*)
      real(dp), device, intent(in) :: ax(*), bx(*), ay(*), by(*), az(*), &
                                      bz(*)
      integer(c_int), value :: du_n1, du_n2, w_n1, w_n2, nx_spec, ny_spec, &
                               n_k, y_sp_st, nx, ny, nz
    end function x3d2_cuda_process_spectral_000

    integer(c_int) function x3d2_cuda_process_spectral_010( &
      div_u, du_n1, du_n2, waves, w_n1, w_n2, nx_spec, ny_spec, n_k, &
      y_sp_st, nx, ny, nz, ax, bx, ay, by, az, bz) &
      bind(c, name='x3d2_cuda_process_spectral_010')
      import :: c_int, dp
      complex(dp), device, intent(inout) :: div_u(*)
      complex(dp), device, intent(in) :: waves(*)
      real(dp), device, intent(in) :: ax(*), bx(*), ay(*), by(*), az(*), &
                                      bz(*)
      integer(c_int), value :: du_n1, du_n2, w_n1, w_n2, nx_spec, ny_spec, &
                               n_k, y_sp_st, nx, ny, nz
    end function x3d2_cuda_process_spectral_010

    integer(c_int) function x3d2_cuda_process_spectral_010_fw( &
      div_u, du_n1, du_n2, nx_spec, ny_spec, n_k, y_sp_st, z_off, nx, ny, &
      nz, ax, bx, ay, by, az, bz) &
      bind(c, name='x3d2_cuda_process_spectral_010_fw')
      import :: c_int, dp
      complex(dp), device, intent(inout) :: div_u(*)
      real(dp), device, intent(in) :: ax(*), bx(*), ay(*), by(*), az(*), &
                                      bz(*)
      integer(c_int), value :: du_n1, du_n2, nx_spec, ny_spec, n_k, &
                               y_sp_st, z_off, nx, ny, nz
    end function x3d2_cuda_process_spectral_010_fw

    integer(c_int) function x3d2_cuda_process_spectral_010_bw( &
      div_u, du_n1, du_n2, nx_spec, ny_spec, n_k, y_sp_st, z_off, nx, nz, &
      ax, bx, ay, by, az, bz) &
      bind(c, name='x3d2_cuda_process_spectral_010_bw')
      import :: c_int, dp
      complex(dp), device, intent(inout) :: div_u(*)
      real(dp), device, intent(in) :: ax(*), bx(*), ay(*), by(*), az(*), &
                                      bz(*)
      integer(c_int), value :: du_n1, du_n2, nx_spec, ny_spec, n_k, &
                               y_sp_st, z_off, nx, nz
    end function x3d2_cuda_process_spectral_010_bw

    integer(c_int) function x3d2_cuda_process_spectral_010_poisson( &
      div_u, du_n1, du_n2, a_re, a_im, a_n1, a_n2, a_n3, off, inc, &
      nx_spec, n, n_k, z_off, nx, nz) &
      bind(c, name='x3d2_cuda_process_spectral_010_poisson')
      !! a_re and a_im are (a_n1, a_n2, a_n3, 5), rewritten in place; point
      !! j (0-based) of the n-point system is y index inc*j + off.
      import :: c_int, dp
      complex(dp), device, intent(inout) :: div_u(*)
      real(dp), device, intent(inout) :: a_re(*), a_im(*)
      integer(c_int), value :: du_n1, du_n2, a_n1, a_n2, a_n3, off, inc, &
                               nx_spec, n, n_k, z_off, nx, nz
    end function x3d2_cuda_process_spectral_010_poisson

    integer(c_int) function x3d2_cuda_process_spectral_fw( &
      div_u, du_n1, du_n2, nx_spec, ny_spec, n_k, nx, ny, nz, ax, bx, az, &
      bz) bind(c, name='x3d2_cuda_process_spectral_fw')
      import :: c_int, dp
      complex(dp), device, intent(inout) :: div_u(*)
      real(dp), device, intent(in) :: ax(*), bx(*), az(*), bz(*)
      integer(c_int), value :: du_n1, du_n2, nx_spec, ny_spec, n_k, nx, ny, &
                               nz
    end function x3d2_cuda_process_spectral_fw

    integer(c_int) function x3d2_cuda_process_spectral_pair_fw( &
      div_u, du_n1, du_n2, mirror, m_n1, m_n2, mirror_plane, p_n1, waves, &
      w_n1, w_n2, nx_spec, ny_spec, n_k, y_sp_st, nx, nz, ay, by) &
      bind(c, name='x3d2_cuda_process_spectral_pair_fw')
      import :: c_int, dp
      complex(dp), device, intent(inout) :: div_u(*)
      complex(dp), device, intent(in) :: mirror(*), mirror_plane(*), waves(*)
      real(dp), device, intent(in) :: ay(*), by(*)
      integer(c_int), value :: du_n1, du_n2, m_n1, m_n2, p_n1, w_n1, w_n2, &
                               nx_spec, ny_spec, n_k, y_sp_st, nx, nz
    end function x3d2_cuda_process_spectral_pair_fw

    integer(c_int) function x3d2_cuda_process_spectral_pair_bw( &
      div_u, du_n1, du_n2, mirror, m_n1, m_n2, mirror_plane, p_n1, &
      nx_spec, ny_spec, n_k, y_sp_st, nx, nz, ax, bx, ay, by, az, bz) &
      bind(c, name='x3d2_cuda_process_spectral_pair_bw')
      import :: c_int, dp
      complex(dp), device, intent(inout) :: div_u(*)
      complex(dp), device, intent(in) :: mirror(*), mirror_plane(*)
      real(dp), device, intent(in) :: ax(*), bx(*), ay(*), by(*), az(*), &
                                      bz(*)
      integer(c_int), value :: du_n1, du_n2, m_n1, m_n2, p_n1, nx_spec, &
                               ny_spec, n_k, y_sp_st, nx, nz
    end function x3d2_cuda_process_spectral_pair_bw

    integer(c_int) function x3d2_cuda_process_spectral_110_norm_z( &
      div_u, du_n1, du_n2, nz_h, nx, ny, nz, nx_glob, ny_glob, az, bz) &
      bind(c, name='x3d2_cuda_process_spectral_110_norm_z')
      !! 110 case, div_u is (nz_h, nx, ny) with nz_h = nz/2 + 1
      import :: c_int, dp
      complex(dp), device, intent(inout) :: div_u(*)
      real(dp), device, intent(in) :: az(*), bz(*)
      integer(c_int), value :: du_n1, du_n2, nz_h, nx, ny, nz, nx_glob, &
                               ny_glob
    end function x3d2_cuda_process_spectral_110_norm_z

    integer(c_int) function x3d2_cuda_process_spectral_110_x_pair_fw( &
      div_u, du_n1, du_n2, nz_h, nx, ny, x_sp_st, ax, bx) &
      bind(c, name='x3d2_cuda_process_spectral_110_x_pair_fw')
      import :: c_int, dp
      complex(dp), device, intent(inout) :: div_u(*)
      real(dp), device, intent(in) :: ax(*), bx(*)
      integer(c_int), value :: du_n1, du_n2, nz_h, nx, ny, x_sp_st
    end function x3d2_cuda_process_spectral_110_x_pair_fw

    integer(c_int) function x3d2_cuda_process_spectral_110_x_pair_bw( &
      div_u, du_n1, du_n2, nz_h, nx, ny, x_sp_st, ax, bx) &
      bind(c, name='x3d2_cuda_process_spectral_110_x_pair_bw')
      import :: c_int, dp
      complex(dp), device, intent(inout) :: div_u(*)
      real(dp), device, intent(in) :: ax(*), bx(*)
      integer(c_int), value :: du_n1, du_n2, nz_h, nx, ny, x_sp_st
    end function x3d2_cuda_process_spectral_110_x_pair_bw

    integer(c_int) function x3d2_cuda_process_spectral_110_y_pair_fw( &
      div_u, du_n1, du_n2, nz_h, nx, ny, y_sp_st, ay, by) &
      bind(c, name='x3d2_cuda_process_spectral_110_y_pair_fw')
      import :: c_int, dp
      complex(dp), device, intent(inout) :: div_u(*)
      real(dp), device, intent(in) :: ay(*), by(*)
      integer(c_int), value :: du_n1, du_n2, nz_h, nx, ny, y_sp_st
    end function x3d2_cuda_process_spectral_110_y_pair_fw

    integer(c_int) function x3d2_cuda_process_spectral_110_y_pair_bw( &
      div_u, du_n1, du_n2, nz_h, nx, ny, y_sp_st, ay, by) &
      bind(c, name='x3d2_cuda_process_spectral_110_y_pair_bw')
      import :: c_int, dp
      complex(dp), device, intent(inout) :: div_u(*)
      real(dp), device, intent(in) :: ay(*), by(*)
      integer(c_int), value :: du_n1, du_n2, nz_h, nx, ny, y_sp_st
    end function x3d2_cuda_process_spectral_110_y_pair_bw

    integer(c_int) function x3d2_cuda_process_spectral_110_poisson( &
      div_u, du_n1, du_n2, waves, w_n1, w_n2, nz_h, nx, ny) &
      bind(c, name='x3d2_cuda_process_spectral_110_poisson')
      import :: c_int, dp
      complex(dp), device, intent(inout) :: div_u(*)
      complex(dp), device, intent(in) :: waves(*)
      integer(c_int), value :: du_n1, du_n2, w_n1, w_n2, nz_h, nx, ny
    end function x3d2_cuda_process_spectral_110_poisson

    integer(c_int) function x3d2_cuda_process_spectral_110_x_pair_fw_mirror( &
      div_u, du_n1, du_n2, mirror, m_n1, m_n2, plane, p_n1, nz_h, nx_l, ny, &
      x_sp_st, ax, bx) &
      bind(c, name='x3d2_cuda_process_spectral_110_x_pair_fw_mirror')
      import :: c_int, dp
      complex(dp), device, intent(inout) :: div_u(*)
      complex(dp), device, intent(in) :: mirror(*), plane(*)
      real(dp), device, intent(in) :: ax(*), bx(*)
      integer(c_int), value :: du_n1, du_n2, m_n1, m_n2, p_n1, nz_h, nx_l, &
                               ny, x_sp_st
    end function x3d2_cuda_process_spectral_110_x_pair_fw_mirror

    integer(c_int) function x3d2_cuda_process_spectral_110_x_pair_bw_mirror( &
      div_u, du_n1, du_n2, mirror, m_n1, m_n2, plane, p_n1, nz_h, nx_l, ny, &
      x_sp_st, ax, bx) &
      bind(c, name='x3d2_cuda_process_spectral_110_x_pair_bw_mirror')
      import :: c_int, dp
      complex(dp), device, intent(inout) :: div_u(*)
      complex(dp), device, intent(in) :: mirror(*), plane(*)
      real(dp), device, intent(in) :: ax(*), bx(*)
      integer(c_int), value :: du_n1, du_n2, m_n1, m_n2, p_n1, nz_h, nx_l, &
                               ny, x_sp_st
    end function x3d2_cuda_process_spectral_110_x_pair_bw_mirror

    integer(c_int) function x3d2_cuda_process_spectral_110_z_bw( &
      div_u, du_n1, du_n2, nz_h, nx, ny, az, bz) &
      bind(c, name='x3d2_cuda_process_spectral_110_z_bw')
      import :: c_int, dp
      complex(dp), device, intent(inout) :: div_u(*)
      real(dp), device, intent(in) :: az(*), bz(*)
      integer(c_int), value :: du_n1, du_n2, nz_h, nx, ny
    end function x3d2_cuda_process_spectral_110_z_bw
  end interface

end module m_cuda_kernels_spectral
