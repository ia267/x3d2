submodule(m_cuda_backend) s_cuda_backend_fieldops
  !! Element-wise field operations for the CUDA backend.
  implicit none

contains

  module subroutine veccopy_cuda(self, dst, src)
    implicit none

    class(cuda_backend_t) :: self
    class(field_t), intent(inout) :: dst
    class(field_t), intent(in) :: src

    real(dp), device, pointer, contiguous, dimension(:, :, :) :: dst_d, src_d

    call resolve_field_t(dst_d, dst)
    call resolve_field_t(src_d, src)

    call check_cuda(x3d2_cuda_copy(size(src_d, 2), dst_d, size(dst_d, 2), &
                                   src_d, size(src_d, 2), size(src_d, 3)), &
                    'veccopy_cuda: kernel launch')

  end subroutine veccopy_cuda

  module subroutine vecadd_cuda(self, a, x, b, y)
    implicit none

    class(cuda_backend_t) :: self
    real(dp), intent(in) :: a
    class(field_t), intent(in) :: x
    real(dp), intent(in) :: b
    class(field_t), intent(inout) :: y

    real(dp), device, pointer, contiguous, dimension(:, :, :) :: x_d, y_d

    call resolve_field_t(x_d, x)
    call resolve_field_t(y_d, y)

    call check_cuda(x3d2_cuda_axpby(size(x_d, 2), a, x_d, size(x_d, 2), b, &
                                    y_d, size(y_d, 2), size(x_d, 3)), &
                    'vecadd_cuda: kernel launch')

  end subroutine vecadd_cuda

  module subroutine vecmult_cuda(self, y, x)
    !! [[m_base_backend(module):vecmult_base(subroutine)]]
    implicit none

    class(cuda_backend_t) :: self
    class(field_t), intent(inout) :: y
    class(field_t), intent(in) :: x
    real(dp), device, pointer, contiguous, dimension(:, :, :) :: x_d, y_d

    call resolve_field_t(x_d, x)
    call resolve_field_t(y_d, y)

    call check_cuda(x3d2_cuda_pwmul(y_d, size(y_d, 2), x_d, size(x_d, 2), &
                                    size(y_d, 2), size(y_d, 3)), &
                    'vecmult_cuda: kernel launch')

  end subroutine vecmult_cuda

  module subroutine field_scale_cuda(self, f, a)
    implicit none

    class(cuda_backend_t) :: self
    class(field_t), intent(in) :: f
    real(dp), intent(in) :: a

    real(dp), device, pointer, contiguous, dimension(:, :, :) :: f_d

    call resolve_field_t(f_d, f)

    call check_cuda(x3d2_cuda_field_scale(f_d, size(f_d, 2), a, &
                                          size(f_d, 2), size(f_d, 3)), &
                    'field_scale_cuda: kernel launch')

  end subroutine field_scale_cuda

  module subroutine field_shift_cuda(self, f, a)
    implicit none

    class(cuda_backend_t) :: self
    class(field_t), intent(in) :: f
    real(dp), intent(in) :: a

    real(dp), device, pointer, contiguous, dimension(:, :, :) :: f_d

    call resolve_field_t(f_d, f)

    call check_cuda(x3d2_cuda_field_shift(f_d, size(f_d, 2), a, &
                                          size(f_d, 2), size(f_d, 3)), &
                    'field_shift_cuda: kernel launch')

  end subroutine field_shift_cuda

end submodule s_cuda_backend_fieldops
