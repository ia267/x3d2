module m_cuda_fft
  !! Interfaces to the 3D real FFT handle of fft.cu: the forward and
  !! backward plans on cuFFTMp or plain cuFFT, and their buffers. The sizes
  !! are in Fortran order, n1 the fastest. Every function but the two view
  !! functions returns a cuFFT result code, 0 on success.
  use iso_c_binding, only: c_int, c_long_long, c_ptr

  implicit none

  interface
    integer(c_int) function x3d2_fft_create( &
      h, n1, n2, n3, want_mp, comm, auto_alloc, work, used_mp, mp_err, &
      mp_stage) bind(c, name='x3d2_fft_create')
      !! Plans on cuFFTMp over the communicator comm when want_mp is
      !! non-zero, falling back to plain cuFFT for both plans if either
      !! fails there; used_mp tells which, and mp_err and mp_stage (1:
      !! attach, 2: plan) the first cuFFTMp failure. With auto_alloc 0 a
      !! cuFFTMp plan does not allocate its workspace. work holds the
      !! forward and backward workspace sizes in bytes.
      import :: c_int, c_long_long, c_ptr
      type(c_ptr), intent(out) :: h
      integer(c_int), value :: n1, n2, n3, want_mp, comm, auto_alloc
      integer(c_long_long), intent(out) :: work(2)
      integer(c_int), intent(out) :: used_mp, mp_err, mp_stage
    end function x3d2_fft_create

    integer(c_int) function x3d2_fft_alloc(h, n_real, n_cplx) &
      bind(c, name='x3d2_fft_alloc')
      !! The cuFFTMp descriptor buffer, or the plain cuFFT real and complex
      !! buffers of n_real and n_cplx elements.
      import :: c_int, c_long_long, c_ptr
      type(c_ptr), value :: h
      integer(c_long_long), value :: n_real, n_cplx
    end function x3d2_fft_alloc

    type(c_ptr) function x3d2_fft_real(h) bind(c, name='x3d2_fft_real')
      !! The device address of the real input and output
      import :: c_ptr
      type(c_ptr), value :: h
    end function x3d2_fft_real

    type(c_ptr) function x3d2_fft_spectral(h) &
      bind(c, name='x3d2_fft_spectral')
      !! The device address of the complex spectrum, the same as the real
      !! one on cuFFTMp
      import :: c_ptr
      type(c_ptr), value :: h
    end function x3d2_fft_spectral

    integer(c_int) function x3d2_fft_forward(h) &
      bind(c, name='x3d2_fft_forward')
      import :: c_int, c_ptr
      type(c_ptr), value :: h
    end function x3d2_fft_forward

    integer(c_int) function x3d2_fft_backward(h) &
      bind(c, name='x3d2_fft_backward')
      import :: c_int, c_ptr
      type(c_ptr), value :: h
    end function x3d2_fft_backward

    integer(c_int) function x3d2_fft_destroy(h) &
      bind(c, name='x3d2_fft_destroy')
      !! Frees the buffers, the plans and the handle
      import :: c_int, c_ptr
      type(c_ptr), value :: h
    end function x3d2_fft_destroy
  end interface

end module m_cuda_fft
