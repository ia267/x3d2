module m_gpu_runtime
  !! Interfaces to the GPU runtime calls of runtime.cu: device selection,
  !! memory information, synchronisation, device memory and copies. Every
  !! function returns the runtime error code, 0 on success; check_cuda
  !! turns a failure into an abort. Sizes are in bytes. Only the default
  !! stream is used.
  use iso_c_binding, only: c_char, c_int, c_ptr, c_size_t

  implicit none

  interface
    integer(c_int) function x3d2_gpu_device_count(n) &
      bind(c, name='x3d2_gpu_device_count')
      import :: c_int
      integer(c_int), intent(out) :: n
    end function x3d2_gpu_device_count

    integer(c_int) function x3d2_gpu_set_device(device) &
      bind(c, name='x3d2_gpu_set_device')
      import :: c_int
      integer(c_int), value :: device
    end function x3d2_gpu_set_device

    integer(c_int) function x3d2_gpu_get_device(device) &
      bind(c, name='x3d2_gpu_get_device')
      import :: c_int
      integer(c_int), intent(out) :: device
    end function x3d2_gpu_get_device

    integer(c_int) function x3d2_gpu_device_sync() &
      bind(c, name='x3d2_gpu_device_sync')
      import :: c_int
    end function x3d2_gpu_device_sync

    integer(c_int) function x3d2_gpu_stream_sync() &
      bind(c, name='x3d2_gpu_stream_sync')
      !! Waits for the default stream, the one every kernel runs on
      import :: c_int
    end function x3d2_gpu_stream_sync

    integer(c_int) function x3d2_gpu_mem_info(free_bytes, total_bytes) &
      bind(c, name='x3d2_gpu_mem_info')
      import :: c_int, c_size_t
      integer(c_size_t), intent(out) :: free_bytes, total_bytes
    end function x3d2_gpu_mem_info

    integer(c_int) function x3d2_gpu_memory_bus(clock_khz, width_bits) &
      bind(c, name='x3d2_gpu_memory_bus')
      !! The peak memory clock and the memory bus width of the current
      !! device
      import :: c_int
      integer(c_int), intent(out) :: clock_khz, width_bits
    end function x3d2_gpu_memory_bus

    integer(c_int) function x3d2_gpu_pci_bus_id(buf, len, device) &
      bind(c, name='x3d2_gpu_pci_bus_id')
      !! The PCI bus id of a device, NUL-terminated in buf
      import :: c_char, c_int
      character(kind=c_char), dimension(*), intent(out) :: buf
      integer(c_int), value :: len, device
    end function x3d2_gpu_pci_bus_id

    subroutine x3d2_gpu_error_string(err, buf, len) &
      bind(c, name='x3d2_gpu_error_string')
      !! The message of an error code, NUL-terminated in buf
      import :: c_char, c_int
      integer(c_int), value :: err, len
      character(kind=c_char), dimension(*), intent(out) :: buf
    end subroutine x3d2_gpu_error_string

    integer(c_int) function x3d2_gpu_malloc(ptr, bytes) &
      bind(c, name='x3d2_gpu_malloc')
      import :: c_int, c_ptr, c_size_t
      type(c_ptr), intent(out) :: ptr
      integer(c_size_t), value :: bytes
    end function x3d2_gpu_malloc

    integer(c_int) function x3d2_gpu_free(ptr) bind(c, name='x3d2_gpu_free')
      import :: c_int, c_ptr
      type(c_ptr), value :: ptr
    end function x3d2_gpu_free

    integer(c_int) function x3d2_gpu_memset(ptr, value, bytes) &
      bind(c, name='x3d2_gpu_memset')
      !! Sets every byte to value, in stream order
      import :: c_int, c_ptr, c_size_t
      type(c_ptr), value :: ptr
      integer(c_int), value :: value
      integer(c_size_t), value :: bytes
    end function x3d2_gpu_memset

    integer(c_int) function x3d2_gpu_memcpy_h2d(dst, src, bytes) &
      bind(c, name='x3d2_gpu_memcpy_h2d')
      import :: c_int, c_ptr, c_size_t
      type(c_ptr), value :: dst, src
      integer(c_size_t), value :: bytes
    end function x3d2_gpu_memcpy_h2d

    integer(c_int) function x3d2_gpu_memcpy_d2h(dst, src, bytes) &
      bind(c, name='x3d2_gpu_memcpy_d2h')
      import :: c_int, c_ptr, c_size_t
      type(c_ptr), value :: dst, src
      integer(c_size_t), value :: bytes
    end function x3d2_gpu_memcpy_d2h

    integer(c_int) function x3d2_gpu_memcpy_d2d(dst, src, bytes) &
      bind(c, name='x3d2_gpu_memcpy_d2d')
      !! In stream order, like the kernels around it
      import :: c_int, c_ptr, c_size_t
      type(c_ptr), value :: dst, src
      integer(c_size_t), value :: bytes
    end function x3d2_gpu_memcpy_d2d
  end interface

end module m_gpu_runtime
