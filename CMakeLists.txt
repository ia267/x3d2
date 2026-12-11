# Set mininum CMake requirement
cmake_minimum_required(VERSION 3.13)

# Define project languages
project(x3d2 LANGUAGES Fortran CXX C)

# Require OpenMP
find_package(OpenMP REQUIRED)

# MPI option (default ON).  A build without it is a single serial rank: see
# src/mpi.f90, which stands in for the MPI entities the code uses.
option(WITH_MPI "Enable MPI" ON)
if(WITH_MPI)
  # The version string tells the implementations apart below.
  set(MPI_DETERMINE_LIBRARY_VERSION TRUE)
  find_package(MPI REQUIRED)
  add_definitions("-DMPI")

  # Only Open MPI needs --oversubscribe, and only it accepts the flag: it
  # refuses to start more ranks than the node has slots, where the Hydra
  # launchers of Intel MPI and MPICH oversubscribe unasked and reject the
  # option outright.  The multi-rank tests ask for up to 4 ranks, so the
  # launcher in tests/CMakeLists.txt takes the flag from here.
  set(MPIEXEC_OVERSUBSCRIBE_FLAG "")
  if(MPI_Fortran_LIBRARY_VERSION_STRING MATCHES "Open MPI")
    set(MPIEXEC_OVERSUBSCRIBE_FLAG "--oversubscribe")
  endif()

  # An implementation is free to leave routines out of the `mpi` module: Intel
  # MPI gives no explicit interface to the ones taking a choice buffer, nor to
  # MPI_Cart_coords, so those names cannot be re-exported from m_mpi by use
  # association.  Ask this MPI whether it has them and let src/mpi.f90 declare
  # them external where it does not, rather than guessing from the compiler.
  include(CheckFortranSourceCompiles)
  set(CMAKE_REQUIRED_LIBRARIES MPI::MPI_Fortran)
  check_fortran_source_compiles("
program main
  use mpi, only: MPI_Allreduce, MPI_Alltoall, MPI_Bcast, MPI_Cart_coords, &
                 MPI_Irecv, MPI_Isend, MPI_Reduce, MPI_Sendrecv, MPI_Waitall
  implicit none
end program main"
    MPI_MODULE_HAS_INTERFACES SRC_EXT f90)
  unset(CMAKE_REQUIRED_LIBRARIES)
  if(NOT MPI_MODULE_HAS_INTERFACES)
    add_definitions("-DMPI_MODULE_LACKS_INTERFACES")
  endif()
endif()

# Toggleable build type (default Release)
if(NOT CMAKE_BUILD_TYPE AND NOT CMAKE_CONFIGURATION_TYPES)
  set(CMAKE_BUILD_TYPE Release CACHE STRING "Choose type of build" FORCE)
endif()
set_property(CACHE CMAKE_BUILD_TYPE PROPERTY STRINGS "Debug;Release")

# Single precision option (default OFF)
option(SINGLE_PREC "Enable single precision" OFF)
option(X3D2_FAST_MATH "Use fast-math flags (GNU and Flang Release, Intel all build types)" OFF)
mark_as_advanced(X3D2_FAST_MATH)

# Intel Fortran defaults to -fp-model=fast, so x3d2, 2decomp-fft and the ADIOS2
# Fortran bindings get the model explicitly.  This covers every Fortran source
# in this project, including the tests.
if(CMAKE_Fortran_COMPILER_ID STREQUAL "Intel" OR
   CMAKE_Fortran_COMPILER_ID STREQUAL "IntelLLVM")
  if(X3D2_FAST_MATH)
    set(X3D2_INTEL_FP_MODEL "-fp-model=fast")
  else()
    set(X3D2_INTEL_FP_MODEL "-fp-model=precise")
  endif()
  add_compile_options("$<$<COMPILE_LANGUAGE:Fortran>:${X3D2_INTEL_FP_MODEL}>")
endif()
if(SINGLE_PREC)
  add_definitions("-DSINGLE_PREC")
endif()

# Backend for GPU offloading options (default OFF)
set(ENABLE_BACKEND OFF CACHE STRING "")
set_property(CACHE ENABLE_BACKEND PROPERTY STRINGS OFF CUDA OMP_TGT)

# ADIOS2 option (default OFF)
option(WITH_ADIOS2 "Enable ADIOS2 for I/O" OFF)
option(WITH_ADIOS2_GPU_AWARE "Enable GPU-aware ADIOS2 I/O with the CUDA backend" OFF)

if(WITH_ADIOS2_GPU_AWARE)
  if(NOT WITH_ADIOS2)
    message(FATAL_ERROR "WITH_ADIOS2_GPU_AWARE=ON requires WITH_ADIOS2=ON")
  endif()
  if(NOT ENABLE_BACKEND STREQUAL "CUDA")
    message(FATAL_ERROR "WITH_ADIOS2_GPU_AWARE=ON requires ENABLE_BACKEND=CUDA")
  endif()
  add_compile_definitions(X3D2_ADIOS2_CUDA)
endif()

# FFT option (default ON)
option(WITH_2DECOMPFFT "Enable Poisson based FFT solver on the OpenMP backend" ON)
if(WITH_2DECOMPFFT AND NOT WITH_MPI)
  message(STATUS
    "2decomp-fft requires MPI: disabling WITH_2DECOMPFFT for this serial build")
  set(WITH_2DECOMPFFT OFF)
endif()

list(APPEND CMAKE_MODULE_PATH "${CMAKE_SOURCE_DIR}/cmake")

set(CMAKE_Fortran_MODULE_DIRECTORY ${PROJECT_BINARY_DIR}/include)

# Backend specific checks
if (${ENABLE_BACKEND} STREQUAL "CUDA" OR ${ENABLE_BACKEND} STREQUAL "OMP_TGT")
  set(BACKEND_ARCH "" CACHE STRING "Target GPU architecture, e.g. cc80 for NVIDIA, gfx942 for AMD, or pvc / spir64 for Intel")
  if ("${BACKEND_ARCH}" STREQUAL "")
    message(FATAL_ERROR
       "CUDA and OMP_TGT backends require BACKEND_ARCH=<arch> (replaces CUDA_ARCH / OMP_TGT_ARCH), e.g. cc80, gfx942 or pvc")
  endif()
endif()
# NVHPC picks the CUDA toolkit matching the installed driver. On a node without
# a GPU (driver version 0) it falls back to its configured default, which may
# not be bundled with the SDK. Naming a bundled version (e.g. 12.6) is a
# fallback for that case and lets the code compile without a GPU.
set(BACKEND_CUDA_VERSION "" CACHE STRING "Fallback CUDA toolkit version for NVHPC -gpu=cudaX.Y (empty: compiler default)")
set(NVHPC_GPU_FLAG "-gpu=${BACKEND_ARCH}")
if (NOT "${BACKEND_CUDA_VERSION}" STREQUAL "")
  set(NVHPC_GPU_FLAG "${NVHPC_GPU_FLAG},cuda${BACKEND_CUDA_VERSION}")
endif()
if (${ENABLE_BACKEND} STREQUAL "CUDA")
  if(NOT (CMAKE_Fortran_COMPILER_ID STREQUAL "NVHPC" OR CMAKE_Fortran_COMPILER_ID STREQUAL "PGI"))
    message(FATAL_ERROR "CUDA backend require NVHPC and PGI compiler")
  endif()
  if(NOT BACKEND_ARCH MATCHES "^cc[0-9]+$")
    message(FATAL_ERROR "For Nvidia GPU, BACKEND_ARCH must be specified as ccXX")
  endif()

  # The GPU kernels are CUDA C++ (backend/cuda/kernels/*.cu), built by the
  # nvcc of the NVHPC install whose nvfortran builds the host code.
  if(CMAKE_VERSION VERSION_LESS 3.18)
    message(FATAL_ERROR "The CUDA backend needs CMake 3.18 or newer")
  endif()
  string(REGEX REPLACE "^cc" "" X3D2_CUDA_ARCH "${BACKEND_ARCH}")
  set(CMAKE_CUDA_ARCHITECTURES ${X3D2_CUDA_ARCH})
  set(CMAKE_CUDA_STANDARD 17)
  set(CMAKE_CUDA_STANDARD_REQUIRED ON)
  set(CMAKE_CUDA_FLAGS_RELEASE "-O3")
  # At -O0 (the Fortran Debug flags) nvfortran contracts nothing into FMAs,
  # while nvcc still does: turn contraction off to keep Debug results those
  # of the CUDA Fortran kernels. Release contracts on both sides.
  # X3D2_NO_FMAD tells the kernels' explicit FMAs (fmadd in common.cuh) to
  # follow suit. X3D2_FORTRAN_O0 marks the other -O0 differences, such as
  # chained divisions that nvfortran folds into one only when optimising.
  set(CMAKE_CUDA_FLAGS_DEBUG "-g --fmad=false -DX3D2_NO_FMAD -DX3D2_FORTRAN_O0")
  # nvfortran compiles CUDA Fortran device code with single precision
  # denormals flushed to zero in every build type (-g -O0 included); nvcc
  # keeps them unless told otherwise. Match it so the C++ kernels give the
  # results of the kernels they replace. Double precision never flushes.
  string(APPEND CMAKE_CUDA_FLAGS " --ftz=true")
  # nvcc's host compiler is the C++ compiler, not the first g++ on PATH (an
  # NVHPC module can put its own, newer GCC there). It must be in the cache:
  # CMake's CUDA compiler check, run by enable_language, reads it from there.
  if(NOT DEFINED CMAKE_CUDA_HOST_COMPILER AND NOT DEFINED ENV{CUDAHOSTCXX})
    set(CMAKE_CUDA_HOST_COMPILER "${CMAKE_CXX_COMPILER}" CACHE FILEPATH
        "Host compiler for nvcc")
  endif()
  # nvcc comes from a CUDA toolkit bundled with the NVHPC install of
  # nvfortran: BACKEND_CUDA_VERSION when set, else the newest bundled one.
  # NVHPC's compilers/bin/nvcc is not used: it picks the toolkit from the
  # installed driver and, given a driver newer than every bundled toolkit,
  # falls back to an older one (CUDA 11.8 for NVHPC 25.3 on a CUDA 13
  # driver), which cannot parse current glibc headers.
  # The install is that of the Fortran compiler, not of the first nvfortran
  # on PATH, and the compiler may be an MPI wrapper whose nvfortran is
  # resolved only at run time: ask the compiler which rcfile it reads.
  if(NOT DEFINED CMAKE_CUDA_COMPILER AND NOT DEFINED ENV{CUDACXX})
    execute_process(COMMAND "${CMAKE_Fortran_COMPILER}" -dryrun -V
                    OUTPUT_VARIABLE _nvhpc_dryrun
                    ERROR_VARIABLE _nvhpc_dryrun)
    string(REGEX MATCH "rcfile ([^\n]*)/compilers/bin/[.]nvfortranrc" _m
           "${_nvhpc_dryrun}")
    if(_m)
      get_filename_component(_nvhpc_root "${CMAKE_MATCH_1}" REALPATH)
      file(GLOB _nvhpc_nvccs "${_nvhpc_root}/cuda/*/bin/nvcc")
      set(_nvcc "")
      set(_nvcc_version "0")
      foreach(_candidate IN LISTS _nvhpc_nvccs)
        string(REGEX MATCH "/cuda/([0-9]+[.][0-9]+)/bin/nvcc$" _m
               "${_candidate}")
        if(NOT _m)
          continue()
        endif()
        set(_v "${CMAKE_MATCH_1}")
        if("${BACKEND_CUDA_VERSION}" STREQUAL "")
          if(_v VERSION_GREATER _nvcc_version)
            set(_nvcc "${_candidate}")
            set(_nvcc_version "${_v}")
          endif()
        elseif(_v VERSION_EQUAL BACKEND_CUDA_VERSION)
          set(_nvcc "${_candidate}")
        endif()
      endforeach()
      if(_nvcc)
        set(CMAKE_CUDA_COMPILER "${_nvcc}" CACHE FILEPATH "CUDA compiler")
      endif()
    endif()
  endif()
  # nvfortran links the programs and, with -cuda, the shared cudart of the
  # toolkit selected below, which is the one nvcc compiles against. CMake must
  # not add its own: nvfortran's device link (nvlink) also rejects any object
  # after the cudadevrt that CMake would add with it.
  set(CMAKE_CUDA_RUNTIME_LIBRARY None)
  enable_language(CUDA)

  # One CUDA runtime per process: nvfortran must target the toolkit of nvcc.
  # Left to itself it picks the toolkit matching the driver, or its own
  # fallback, which need not be the nvcc one.
  string(REGEX MATCH "^[0-9]+[.][0-9]+" X3D2_NVCC_VERSION
         "${CMAKE_CUDA_COMPILER_VERSION}")
  if("${BACKEND_CUDA_VERSION}" STREQUAL "")
    set(NVHPC_GPU_FLAG "${NVHPC_GPU_FLAG},cuda${X3D2_NVCC_VERSION}")
  elseif(NOT BACKEND_CUDA_VERSION VERSION_EQUAL X3D2_NVCC_VERSION)
    message(FATAL_ERROR
      "BACKEND_CUDA_VERSION=${BACKEND_CUDA_VERSION} differs from the CUDA "
      "${X3D2_NVCC_VERSION} of nvcc (${CMAKE_CUDA_COMPILER}); use the nvcc of "
      "that toolkit, e.g. -DCMAKE_CUDA_COMPILER=<NVHPC>/cuda/${BACKEND_CUDA_VERSION}/bin/nvcc")
  endif()

  option(X3D2_CUDA_NOFMA
    "Turn off FMA contraction in device code (nvfortran and nvcc)" OFF)
  if(X3D2_CUDA_NOFMA)
    set(NVHPC_GPU_FLAG "${NVHPC_GPU_FLAG},nofma")
    string(APPEND CMAKE_CUDA_FLAGS " --fmad=false -DX3D2_NO_FMAD")
  endif()
  option(X3D2_CUDA_AB_TESTS
    "Build the A/B harness comparing the legacy CUDA Fortran kernels with the C++ ports" OFF)
elseif (${ENABLE_BACKEND} STREQUAL "OMP_TGT")
  # Classic ifort has no device offload; ifx (IntelLLVM) does, see below.
  if(CMAKE_Fortran_COMPILER_ID STREQUAL "Intel")
    message(FATAL_ERROR
      "The OMP_TGT backend needs ifx (IntelLLVM): classic ifort cannot offload. "
      "Build the CPU backend with ENABLE_BACKEND=OFF.")
  endif()
  # FindOpenMP's version probe fails to compile with ifx (OpenMP_Fortran_VERSION
  # comes back empty), and every ifx that offloads implements OpenMP 5.x.
  if("${OpenMP_Fortran_VERSION}" STREQUAL "" AND
     CMAKE_Fortran_COMPILER_ID STREQUAL "IntelLLVM")
    message(STATUS "OpenMP Fortran version not detected with ifx: assuming 5.x")
  elseif("${OpenMP_Fortran_VERSION}" VERSION_LESS "4.5")
    message(FATAL_ERROR "OpenMP Fortran version ${OpenMP_Fortran_VERSION} is detected, but at least 4.5 is required with OMP_TGT.")
  endif()
  if(${CMAKE_Fortran_COMPILER_ID} STREQUAL "GNU" OR
     ${CMAKE_Fortran_COMPILER_ID} STREQUAL "LLVMFlang" OR
     ${CMAKE_Fortran_COMPILER_ID} STREQUAL "Flang")
    if(NOT BACKEND_ARCH MATCHES "^gfx[0-9]+[a-f]?$")
      message(FATAL_ERROR "For AMD GPU, BACKEND_ARCH must be specified as gfxXXX")
    endif()
    if(NOT "${BACKEND_CUDA_VERSION}" STREQUAL "")
      message(WARNING "BACKEND_CUDA_VERSION applies to NVHPC only and is ignored with ${CMAKE_Fortran_COMPILER_ID}")
    endif()
  endif()
  if(CMAKE_Fortran_COMPILER_ID STREQUAL "IntelLLVM")
    # BACKEND_ARCH=spir64 builds SPIR-V that the GPU driver compiles at first
    # launch (JIT) and runs on any Intel GPU.  Any other value names the device
    # to compile for ahead of time with ocloc, e.g. pvc (Data Center GPU Max)
    # or bmg (Arc B-series); `ocloc compile --help` lists the names.
    if(NOT BACKEND_ARCH MATCHES "^[A-Za-z0-9_.-]+$")
      message(FATAL_ERROR
        "For Intel GPU, BACKEND_ARCH must be spir64 (JIT) or an ocloc device name, e.g. pvc")
    endif()
    if(NOT "${BACKEND_CUDA_VERSION}" STREQUAL "")
      message(WARNING "BACKEND_CUDA_VERSION applies to NVHPC only and is ignored with ${CMAKE_Fortran_COMPILER_ID}")
    endif()
    if(BACKEND_ARCH STREQUAL "spir64")
      set(_intel_offload_flags "-fopenmp-targets=spir64")
    else()
      set(_intel_offload_flags
        "-fopenmp-targets=spir64_gen"
        "SHELL:-Xopenmp-target-backend \"-device ${BACKEND_ARCH}\"")
    endif()
    # The offload targets must reach every compile and the final link, so hang
    # them on the imported target as the NVHPC branch below does.
    set_property(TARGET OpenMP::OpenMP_Fortran APPEND PROPERTY
      INTERFACE_COMPILE_OPTIONS ${_intel_offload_flags})
    set_property(TARGET OpenMP::OpenMP_Fortran APPEND PROPERTY
      INTERFACE_LINK_OPTIONS ${_intel_offload_flags})
  endif()
  if(CMAKE_Fortran_COMPILER_ID STREQUAL "NVHPC" OR CMAKE_Fortran_COMPILER_ID STREQUAL "PGI")
    if(NOT BACKEND_ARCH MATCHES "^cc[0-9]+$")
      message(FATAL_ERROR "For Nvidia GPU, BACKEND_ARCH must be specified as ccXX")
    endif()
    # FindOpenMP supplies -mp, which targets the CPU with NVHPC.  Compile and
    # link target regions for the GPU when this backend is selected.
    set_target_properties(OpenMP::OpenMP_Fortran PROPERTIES
      INTERFACE_COMPILE_OPTIONS "-mp=gpu;${NVHPC_GPU_FLAG}"
      INTERFACE_LINK_OPTIONS "-mp=gpu;${NVHPC_GPU_FLAG}")
    # FindOpenMP can pull CUDA runtime libraries into the target in an order
    # that nvlink rejects.  Let -mp=gpu add them in the correct order.
    get_target_property(_omp_fortran_libs OpenMP::OpenMP_Fortran INTERFACE_LINK_LIBRARIES)
    if(_omp_fortran_libs)
      list(FILTER _omp_fortran_libs EXCLUDE REGEX "cuda")
      set_target_properties(OpenMP::OpenMP_Fortran PROPERTIES
        INTERFACE_LINK_LIBRARIES "${_omp_fortran_libs}")
    endif()
  endif()
endif()

# Give the imported target the link option FindOpenMP omits: every target that
# links OpenMP::OpenMP_Fortran picks it up, executables and tests alike.
if(CMAKE_Fortran_COMPILER_ID STREQUAL "GNU" AND OpenMP_Fortran_FLAGS)
  set_property(TARGET OpenMP::OpenMP_Fortran APPEND PROPERTY
    INTERFACE_LINK_OPTIONS "SHELL:${OpenMP_Fortran_FLAGS}")
endif()

# Flang links libomp.so out of its own installation, which is not on the
# loader's default search path, and neither the driver nor FindOpenMP (it
# reports only -fopenmp here) leaves a library path behind for CMake to turn
# into an RPATH.  Binaries then link but fail to start.  Locate the runtime and
# put its directory on the RPATH instead, so running the build does not depend
# on LD_LIBRARY_PATH being set.
set(FLANG_OPENMP_RUNTIME_DIR "" CACHE PATH
  "Directory holding flang's libomp.so; detected automatically when empty")
mark_as_advanced(FLANG_OPENMP_RUNTIME_DIR)
if(CMAKE_Fortran_COMPILER_ID STREQUAL "LLVMFlang" OR
   CMAKE_Fortran_COMPILER_ID STREQUAL "Flang")
  set(_flang_libomp_dir "${FLANG_OPENMP_RUNTIME_DIR}")
  if(_flang_libomp_dir)
    if(NOT EXISTS "${_flang_libomp_dir}/libomp.so")
      message(FATAL_ERROR
        "FLANG_OPENMP_RUNTIME_DIR is set to ${_flang_libomp_dir}, but "
        "libomp.so is not there. Point it at the directory holding the flang "
        "OpenMP runtime, or leave it empty to detect it automatically.")
    endif()
  else()
    # Ask the driver first: it knows about resource and per-target directories
    # that cannot be guessed from the install prefix alone.  It answers with the
    # bare name when it cannot find the file, and some builds reject the option
    # outright, so the result has to be checked rather than trusted.
    execute_process(
      COMMAND "${CMAKE_Fortran_COMPILER}" -print-file-name=libomp.so
      OUTPUT_VARIABLE _flang_libomp
      OUTPUT_STRIP_TRAILING_WHITESPACE
      ERROR_QUIET)
    if(IS_ABSOLUTE "${_flang_libomp}" AND EXISTS "${_flang_libomp}")
      get_filename_component(_flang_libomp_dir "${_flang_libomp}" DIRECTORY)
    else()
      # Fall back to searching the toolchain the driver was invoked from, which
      # covers both a plain LLVM install (lib/, or lib/<triple>/ when OpenMP is
      # built as an LLVM_ENABLE_RUNTIMES project) and the ROCm layout.
      get_filename_component(_flang_root "${CMAKE_Fortran_COMPILER}" DIRECTORY)
      get_filename_component(_flang_root "${_flang_root}" DIRECTORY)
      file(GLOB _flang_libomp_hints "${_flang_root}/lib/*")
      find_library(FLANG_OPENMP_RUNTIME
        NAMES omp
        HINTS "${_flang_root}/lib" "${_flang_root}/lib64" ${_flang_libomp_hints}
        NO_DEFAULT_PATH
        DOC "Path to flang's OpenMP runtime library")
      if(FLANG_OPENMP_RUNTIME)
        get_filename_component(_flang_libomp_dir "${FLANG_OPENMP_RUNTIME}" DIRECTORY)
      endif()
      unset(_flang_libomp_hints)
      unset(_flang_root)
    endif()
    unset(_flang_libomp)
  endif()
  if(_flang_libomp_dir)
    set_property(TARGET OpenMP::OpenMP_Fortran APPEND PROPERTY
      INTERFACE_LINK_OPTIONS "LINKER:-rpath,${_flang_libomp_dir}")
    message(STATUS "Flang OpenMP runtime found in ${_flang_libomp_dir}")
  else()
    message(WARNING
      "Could not locate libomp.so for ${CMAKE_Fortran_COMPILER}. Point "
      "FLANG_OPENMP_RUNTIME_DIR at the directory holding it, or the built "
      "binaries will only run with that directory on LD_LIBRARY_PATH.")
  endif()
  unset(_flang_libomp_dir)
endif()

enable_testing()
include(ThirdPartyADIOS2)
include(ThirdPartyDecomp2D)
if(WITH_ADIOS2_GPU_AWARE AND ADIOS2_FOUND AND NOT TARGET adios2::core_cuda)
  message(FATAL_ERROR "WITH_ADIOS2_GPU_AWARE=ON requires CUDA-enabled ADIOS2")
endif()
add_subdirectory(src)
add_subdirectory(tests)
