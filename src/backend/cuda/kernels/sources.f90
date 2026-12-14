module m_cuda_kernels_sources
  !! Interfaces to the CUDA C++ labelled-region and point-source kernels
  !! (sources.cu). Fields are DIR_X (SZ, f_n2, *) device arrays. For the
  !! labelled kernels n is the line length, n_j the number of lines per
  !! group and n_i (n_i_pad) the number of groups (in the padded layout).
  !! For the point kernels d, dims, gdims, offset and periodic are host
  !! arrays of 3: the grid spacing, the local and global VERT dims, the rank
  !! offset and 0/1 periodic flags. Each launcher returns the launch status.
  use iso_c_binding, only: c_int

  use m_common, only: dp

  implicit none

  interface
    integer(c_int) function x3d2_cuda_labelled_sums( &
      s, g, label, a, b, c, f_n2, n_label, n, n_i, n_i_pad, n_j) &
      bind(c, name='x3d2_cuda_labelled_sums')
      !! s(1:3, l) += sums of g*a, g*b and g*c over the points labelled l;
      !! s is (3, n_label), initialised by the caller.
      import :: c_int, dp
      !dir$ ignore_tkr (d) s
      real(dp), intent(inout) :: s(*)
      !dir$ ignore_tkr (d) g, label, a, b, c
      real(dp), intent(in) :: g(*), label(*), a(*), b(*), c(*)
      integer(c_int), value :: f_n2, n_label, n, n_i, n_i_pad, n_j
    end function x3d2_cuda_labelled_sums

    integer(c_int) function x3d2_cuda_labelled_axpy( &
      coeffs, g, label, a, b, c, f_n2, n_label, n, n_i, n_i_pad, n_j) &
      bind(c, name='x3d2_cuda_labelled_axpy')
      !! a, b, c += coeffs(1:3, l)*g at the points labelled l.
      import :: c_int, dp
      !dir$ ignore_tkr (d) coeffs, g, label
      real(dp), intent(in) :: coeffs(*), g(*), label(*)
      !dir$ ignore_tkr (d) a, b, c
      real(dp), intent(inout) :: a(*), b(*), c(*)
      integer(c_int), value :: f_n2, n_label, n, n_i, n_i_pad, n_j
    end function x3d2_cuda_labelled_axpy

    integer(c_int) function x3d2_cuda_sample_points( &
      vals, points, a, b, c, f_n2, n_points, d, dims, gdims, offset, &
      periodic, n_i_pad) bind(c, name='x3d2_cuda_sample_points')
      !! vals(1:3, p) = this rank's part of the trilinear interpolation of
      !! a, b and c at points(1:3, p).
      import :: c_int, dp
      !dir$ ignore_tkr (d) vals
      real(dp), intent(out) :: vals(*)
      !dir$ ignore_tkr (d) points, a, b, c
      real(dp), intent(in) :: points(*), a(*), b(*), c(*)
      integer(c_int), value :: f_n2, n_points, n_i_pad
      real(dp), intent(in) :: d(3)
      integer(c_int), intent(in) :: dims(3), gdims(3), offset(3), &
                                    periodic(3)
    end function x3d2_cuda_sample_points

    integer(c_int) function x3d2_cuda_add_gaussian_sources( &
      a, b, c, f_n2, src, box, n_src, nz_box, inv_eps2, r_cut2, d, dims, &
      gdims, offset, periodic, n_i_pad) &
      bind(c, name='x3d2_cuda_add_gaussian_sources')
      !! a, b, c += src(4:6, s)*exp(-dist**2*inv_eps2) within r_cut of the
      !! point src(1:3, s), over the 0-based global index box
      !! box(1:3, s)..box(4:6, s); nz_box is the largest box extent in z.
      import :: c_int, dp
      !dir$ ignore_tkr (d) a, b, c
      real(dp), intent(inout) :: a(*), b(*), c(*)
      !dir$ ignore_tkr (d) src
      real(dp), intent(in) :: src(*)
      !dir$ ignore_tkr (d) box
      integer(c_int), intent(in) :: box(*)
      integer(c_int), value :: f_n2, n_src, nz_box, n_i_pad
      real(dp), value :: inv_eps2, r_cut2
      real(dp), intent(in) :: d(3)
      integer(c_int), intent(in) :: dims(3), gdims(3), offset(3), &
                                    periodic(3)
    end function x3d2_cuda_add_gaussian_sources
  end interface

end module m_cuda_kernels_sources
