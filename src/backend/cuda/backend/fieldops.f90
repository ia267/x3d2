submodule(m_cuda_backend) s_cuda_backend_fieldops
  !! Element-wise field operations for the CUDA backend.
  implicit none

contains

  module subroutine veccopy_cuda(self, dst, src)
    implicit none

    class(cuda_backend_t) :: self
    class(field_t), intent(inout) :: dst
    class(field_t), intent(in) :: src

    real(dp), device, pointer, dimension(:, :, :) :: dst_d, src_d
    type(dim3) :: blocks, threads
    integer :: n

    call resolve_field_t(dst_d, dst)
    call resolve_field_t(src_d, src)

    n = size(src_d, dim=2)
    blocks = dim3(size(src_d, dim=3), 1, 1)
    threads = dim3(SZ, 1, 1)
    call copy<<<blocks, threads>>>(n, dst_d, src_d) !&

  end subroutine veccopy_cuda

  module subroutine vecadd_cuda(self, a, x, b, y)
    implicit none

    class(cuda_backend_t) :: self
    real(dp), intent(in) :: a
    class(field_t), intent(in) :: x
    real(dp), intent(in) :: b
    class(field_t), intent(inout) :: y

    real(dp), device, pointer, dimension(:, :, :) :: x_d, y_d
    type(dim3) :: blocks, threads
    integer :: nx

    call resolve_field_t(x_d, x)
    call resolve_field_t(y_d, y)

    nx = size(x_d, dim=2)
    blocks = dim3(size(x_d, dim=3), 1, 1)
    threads = dim3(SZ, 1, 1)
    call axpby<<<blocks, threads>>>(nx, a, x_d, b, y_d) !&

  end subroutine vecadd_cuda

  module subroutine vecmult_cuda(self, y, x)
    !! [[m_base_backend(module):vecmult_base(subroutine)]]
    implicit none

    class(cuda_backend_t) :: self
    class(field_t), intent(inout) :: y
    class(field_t), intent(in) :: x
    real(dp), device, pointer, dimension(:, :, :) :: x_d, y_d
    type(dim3) :: blocks, threads
    integer :: n

    call resolve_field_t(x_d, x)
    call resolve_field_t(y_d, y)

    n = size(y_d, dim=2)
    blocks = dim3(size(y_d, dim=3), 1, 1)
    threads = dim3(SZ, 1, 1)
    call pwmul<<<blocks, threads>>>(y_d, x_d, n) !&

  end subroutine vecmult_cuda

  module subroutine field_scale_cuda(self, f, a)
    implicit none

    class(cuda_backend_t) :: self
    class(field_t), intent(in) :: f
    real(dp), intent(in) :: a

    real(dp), device, pointer, dimension(:, :, :) :: f_d
    type(dim3) :: blocks, threads
    integer :: n

    call resolve_field_t(f_d, f)

    n = size(f_d, dim=2)
    blocks = dim3(size(f_d, dim=3), 1, 1)
    threads = dim3(SZ, 1, 1)
    call field_scale<<<blocks, threads>>>(f_d, a, n) !&

  end subroutine field_scale_cuda

  module subroutine field_shift_cuda(self, f, a)
    implicit none

    class(cuda_backend_t) :: self
    class(field_t), intent(in) :: f
    real(dp), intent(in) :: a

    real(dp), device, pointer, dimension(:, :, :) :: f_d
    type(dim3) :: blocks, threads
    integer :: n

    call resolve_field_t(f_d, f)

    n = size(f_d, dim=2)
    blocks = dim3(size(f_d, dim=3), 1, 1)
    threads = dim3(SZ, 1, 1)
    call field_shift<<<blocks, threads>>>(f_d, a, n) !&

  end subroutine field_shift_cuda

end submodule s_cuda_backend_fieldops
