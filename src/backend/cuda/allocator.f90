module m_cuda_allocator
  use iso_c_binding, only: c_long_long

  use m_allocator, only: allocator_t
  use m_common, only: dp
  use m_cuda_errors, only: check_cuda
  use m_cuda_kernels_elementwise, only: x3d2_cuda_fill
  use m_cuda_memory, only: gpu_allocate, gpu_deallocate
  use m_field, only: field_t
  use m_mesh, only: mesh_t

  implicit none

  type, extends(allocator_t) :: cuda_allocator_t
  contains
    procedure :: create_block => create_cuda_block
  end type cuda_allocator_t

  interface cuda_allocator_t
    module procedure cuda_allocator_init
  end interface cuda_allocator_t

  type, extends(field_t) :: cuda_field_t
    !> The device storage of the block, from gpu_allocate, and its view in
    !> the current shape. The host never touches the elements.
    real(dp), pointer, contiguous, private :: p_data_d(:) => null()
    real(dp), pointer, contiguous :: data_d(:, :, :) => null()
  contains
    procedure :: fill => fill_cuda
    procedure :: get_shape => get_shape_cuda
    procedure :: set_shape => set_shape_cuda
    procedure :: free_data => free_data_cuda
  end type cuda_field_t

  interface cuda_field_t
    module procedure cuda_field_init
  end interface cuda_field_t

contains

  function cuda_field_init(ngrid, next, id) result(f)
    integer, intent(in) :: ngrid, id
    type(cuda_field_t), pointer, intent(in) :: next
    type(cuda_field_t) :: f

    call gpu_allocate(f%p_data_d, [ngrid], 'a field block')
    f%refcount = 0
    f%next => next
    f%id = id
  end function cuda_field_init

  subroutine fill_cuda(self, c)
    implicit none

    class(cuda_field_t) :: self
    real(dp), intent(in) :: c

    call check_cuda(x3d2_cuda_fill(self%p_data_d, &
                                   size(self%p_data_d, kind=c_long_long), c), &
                    'x3d2_cuda_fill')

  end subroutine fill_cuda

  subroutine free_data_cuda(self)
    !! Free the device storage of the block, then the base class releases the
    !! host storage, which is unallocated for a device block.
    implicit none

    class(cuda_field_t) :: self

    call gpu_deallocate(self%p_data_d)
    nullify (self%data_d)
    call self%field_t%free_data()

  end subroutine free_data_cuda

  function get_shape_cuda(self) result(dims)
    implicit none

    class(cuda_field_t) :: self
    integer :: dims(3)

    dims = shape(self%data_d)

  end function get_shape_cuda

  subroutine set_shape_cuda(self, dims)
    implicit none

    class(cuda_field_t) :: self
    integer, intent(in) :: dims(3)

    self%data_d(1:dims(1), 1:dims(2), 1:dims(3)) => self%p_data_d

  end subroutine set_shape_cuda

  function cuda_allocator_init(dims, sz) result(allocator)
    integer, intent(in) :: dims(3), sz
    type(cuda_allocator_t) :: allocator

    allocator%allocator_t = allocator_t(dims, sz)
  end function cuda_allocator_init

  function create_cuda_block(self, next) result(ptr)
    class(cuda_allocator_t), intent(inout) :: self
    type(cuda_field_t), pointer, intent(in) :: next
    type(cuda_field_t), pointer :: newblock
    class(field_t), pointer :: ptr
    allocate (newblock)
    self%next_id = self%next_id + 1
    newblock = cuda_field_t(self%ngrid, next, id=self%next_id)
    ptr => newblock
  end function create_cuda_block

end module m_cuda_allocator
