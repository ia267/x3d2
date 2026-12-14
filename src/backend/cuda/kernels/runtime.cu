// The GPU runtime calls of the host Fortran: device selection, memory
// information, synchronisation, device memory and copies.
//
// The Fortran side reached these through cudafor. Behind this file they are
// plain C entry points named x3d2_gpu_*, each a thin wrapper of one runtime
// call, so the Fortran needs no CUDA Fortran and the file maps one to one
// onto HIP. Every function except x3d2_gpu_error_string returns the runtime
// error code, 0 on success.
//
// Only the default stream is used, as everywhere in the backend: memset and
// the device-to-device copy are ordered with the kernels on it, and the
// copies to and from the host return once the data has arrived.
#include <cuda_runtime.h>

#include <cstddef>
#include <cstring>

extern "C" int x3d2_gpu_device_count(int *n) {
  *n = 0;
  return (int)cudaGetDeviceCount(n);
}

extern "C" int x3d2_gpu_set_device(int device) {
  return (int)cudaSetDevice(device);
}

extern "C" int x3d2_gpu_get_device(int *device) {
  return (int)cudaGetDevice(device);
}

extern "C" int x3d2_gpu_device_sync() { return (int)cudaDeviceSynchronize(); }

// Waits for the default stream, the one every kernel runs on
extern "C" int x3d2_gpu_stream_sync() { return (int)cudaStreamSynchronize(0); }

extern "C" int x3d2_gpu_mem_info(size_t *free_bytes, size_t *total_bytes) {
  return (int)cudaMemGetInfo(free_bytes, total_bytes);
}

// The peak memory clock in kHz and the memory bus width in bits of the
// current device, for the bandwidth estimate
extern "C" int x3d2_gpu_memory_bus(int *clock_khz, int *width_bits) {
  int device;
  cudaError_t r = cudaGetDevice(&device);
  if (r == cudaSuccess)
    r = cudaDeviceGetAttribute(clock_khz, cudaDevAttrMemoryClockRate, device);
  if (r == cudaSuccess)
    r = cudaDeviceGetAttribute(width_bits, cudaDevAttrGlobalMemoryBusWidth,
                               device);
  return (int)r;
}

// The PCI bus id of a device as a NUL-terminated string in buf of len bytes
extern "C" int x3d2_gpu_pci_bus_id(char *buf, int len, int device) {
  return (int)cudaDeviceGetPCIBusId(buf, len, device);
}

// The message of a runtime error code, NUL-terminated and cut to fit len
// bytes
extern "C" void x3d2_gpu_error_string(int err, char *buf, int len) {
  if (len < 1) return;
  std::strncpy(buf, cudaGetErrorString((cudaError_t)err), len - 1);
  buf[len - 1] = '\0';
}

extern "C" int x3d2_gpu_malloc(void **ptr, size_t bytes) {
  *ptr = nullptr;
  return (int)cudaMalloc(ptr, bytes);
}

extern "C" int x3d2_gpu_free(void *ptr) { return (int)cudaFree(ptr); }

// Sets bytes bytes to the byte value, in stream order
extern "C" int x3d2_gpu_memset(void *ptr, int value, size_t bytes) {
  return (int)cudaMemset(ptr, value, bytes);
}

extern "C" int x3d2_gpu_memcpy_h2d(void *dst, const void *src, size_t bytes) {
  return (int)cudaMemcpy(dst, src, bytes, cudaMemcpyHostToDevice);
}

extern "C" int x3d2_gpu_memcpy_d2h(void *dst, const void *src, size_t bytes) {
  return (int)cudaMemcpy(dst, src, bytes, cudaMemcpyDeviceToHost);
}

// In stream order, like the kernels around it
extern "C" int x3d2_gpu_memcpy_d2d(void *dst, const void *src, size_t bytes) {
  return (int)cudaMemcpyAsync(dst, src, bytes, cudaMemcpyDeviceToDevice, 0);
}
