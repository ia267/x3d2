# Per-kernel A/B harness (X3D2_CUDA_AB_TESTS): the legacy CUDA Fortran
# kernels, copied into legacy/ and renamed m_legacy_cuda_*, run against the
# CUDA C++ ports on the same device buffers. Both sides get the production
# GPU flags, so FMA contraction matches the real build; X3D2_CUDA_NOFMA turns
# it off on both sides. Any bitwise difference fails, bar the few cases that
# allow some ulp when contraction is off.
set(_ab_gpu_flags "-cpp" "-cuda" "${NVHPC_GPU_FLAG}")
if(CMAKE_BUILD_TYPE STREQUAL "Release")
  list(APPEND _ab_gpu_flags "-O3" "-fast")
endif()

file(GLOB _ab_legacy_src CONFIGURE_DEPENDS
  "${CMAKE_CURRENT_SOURCE_DIR}/legacy/*.f90")
add_library(x3d2_cuda_ab_legacy STATIC ${_ab_legacy_src})
set_target_properties(x3d2_cuda_ab_legacy PROPERTIES
  Fortran_MODULE_DIRECTORY "${CMAKE_CURRENT_BINARY_DIR}/modules/legacy")
target_include_directories(x3d2_cuda_ab_legacy INTERFACE
  "${CMAKE_CURRENT_BINARY_DIR}/modules/legacy")
target_compile_options(x3d2_cuda_ab_legacy PRIVATE ${_ab_gpu_flags})
target_link_libraries(x3d2_cuda_ab_legacy PRIVATE x3d2_poisson)

add_executable(test_cuda_kernels_ab ab_util.f90 ab_elementwise.f90
               ab_reorder.f90 ab_reductions.f90
               ab_boundary.f90 ab_derived.f90 ab_sources.f90
               ab_spectral.f90 ab_thomas.f90 ab_distributed.f90
               test_cuda_kernels_ab.f90)
set_target_properties(test_cuda_kernels_ab PROPERTIES
  Fortran_MODULE_DIRECTORY "${CMAKE_CURRENT_BINARY_DIR}/modules/ab")
target_compile_options(test_cuda_kernels_ab PRIVATE ${_ab_gpu_flags})
# FMA contraction is off in Debug (-O0 nvfortran, --fmad=false nvcc) and
# with X3D2_CUDA_NOFMA: only there may a case allow a few ulp (nofma_ulp).
if(X3D2_CUDA_NOFMA OR CMAKE_BUILD_TYPE STREQUAL "Debug")
  target_compile_definitions(test_cuda_kernels_ab PRIVATE X3D2_AB_NO_FMAD)
endif()
target_link_libraries(test_cuda_kernels_ab PRIVATE x3d2_cuda_ab_legacy
                      x3d2_poisson)
if(WITH_MPI)
  target_link_libraries(test_cuda_kernels_ab PRIVATE MPI::MPI_Fortran)
endif()
target_link_options(test_cuda_kernels_ab PRIVATE "-cuda" "${NVHPC_GPU_FLAG}")

add_test(NAME test_cuda_kernels_ab COMMAND $<TARGET_FILE:test_cuda_kernels_ab>)
set_tests_properties(test_cuda_kernels_ab PROPERTIES LABELS "unit;cuda;ab")
