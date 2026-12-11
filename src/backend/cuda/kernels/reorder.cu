// Reordering between the pencil layouts. A DIR_X/Y/Z field is a Pencil of
// shape (SZ, n, *), n being its padded extent along the pencil; a DIR_C
// field is an Array3 of shape (nx_padded, ny_padded, nz_padded). Each array
// comes with its own extents, and each launcher chooses its launch shape
// from the padded dimensions of the domain.
#include "common.cuh"

using namespace x3d2;

namespace {

// Threads of a tiled kernel's block; a block of TILE_X x TILE_Y threads
// strides over its SZ x SZ tile.
constexpr int TILE_X = SZ < 32 ? SZ : 32;
constexpr int TILE_Y = SZ < 32 ? SZ : 32;
// The export kernel uses a shorter block: 32 x 32 exceeds the register
// budget per block once the precision conversion is added.
constexpr int PACK_Y = SZ < 8 ? SZ : 8;

// Transpose an SZ x SZ tile through shared memory: element (i, j) of the
// tile is load(i, j), then store(i, j, v) receives v = element (j, i).
// i runs along threadIdx.x and j along threadIdx.y, so with load and store
// both indexing their arrays by i first, both global passes are coalesced.
// The tile is laid out as the CUDA Fortran kernels had it, tile[j][i].
template <int TX, int TY, typename Load, typename Store>
__device__ __forceinline__ void transpose_tile(Load load, Store store) {
  __shared__ real_t tile[SZ][SZ];

  for (int jj = 0; jj < SZ; jj += TY) {
    for (int ii = 0; ii < SZ; ii += TX) {
      const int i = threadIdx.x + ii, j = threadIdx.y + jj;
      tile[j][i] = load(i, j);
    }
  }

  __syncthreads();

  for (int jj = 0; jj < SZ; jj += TY) {
    for (int ii = 0; ii < SZ; ii += TX) {
      const int i = threadIdx.x + ii, j = threadIdx.y + jj;
      store(i, j, tile[i][j]);
    }
  }
}

// Grid (nx_padded/SZ, ny_padded/SZ, nz_padded) for the tiled kernels below,
// except reorder_x2y, whose grid is (nx_padded/SZ, nz_padded, ny_padded/SZ).

__global__ void reorder_c2x(Pencil<real_t> u_x, Array3In<real_t> u_c, int nz) {
  const int b_i = blockIdx.x, b_j = blockIdx.y, b_k = blockIdx.z;
  transpose_tile<TILE_X, TILE_Y>(
      [&](int i, int j) { return u_c(i + b_i * SZ, j + b_j * SZ, b_k); },
      [&](int i, int j, real_t v) {
        u_x(i, j + b_i * SZ, b_k + b_j * nz) = v;
      });
}

__global__ void reorder_x2c(Array3<real_t> u_c, PencilIn<real_t> u_x, int nz) {
  const int b_i = blockIdx.x, b_j = blockIdx.y, b_k = blockIdx.z;
  transpose_tile<TILE_X, TILE_Y>(
      [&](int i, int j) { return u_x(i, j + b_i * SZ, b_k + b_j * nz); },
      [&](int i, int j, real_t v) {
        u_c(i + b_i * SZ, j + b_j * SZ, b_k) = v;
      });
}

__global__ void reorder_x2y(Pencil<real_t> u_y, PencilIn<real_t> u_x, int nz) {
  const int b_i = blockIdx.x, b_j = blockIdx.y, b_k = blockIdx.z;
  transpose_tile<TILE_X, TILE_Y>(
      [&](int i, int j) { return u_x(i, j + b_i * SZ, b_j + b_k * nz); },
      [&](int i, int j, real_t v) {
        u_y(i, j + b_k * SZ, b_j + b_i * nz) = v;
      });
}

__global__ void reorder_y2x(Pencil<real_t> u_x, PencilIn<real_t> u_y, int nz) {
  const int b_i = blockIdx.x, b_j = blockIdx.y, b_k = blockIdx.z;
  transpose_tile<TILE_X, TILE_Y>(
      [&](int i, int j) { return u_y(i, j + b_j * SZ, b_k + b_i * nz); },
      [&](int i, int j, real_t v) {
        u_x(i, j + b_i * SZ, b_k + b_j * nz) = v;
      });
}

__global__ void reorder_y2z(Pencil<real_t> u_z, PencilIn<real_t> u_y, int nx,
                            int nz) {
  const int b_i = blockIdx.x, b_j = blockIdx.y, b_k = blockIdx.z;
  transpose_tile<TILE_X, TILE_Y>(
      [&](int i, int j) { return u_y(i, j + b_j * SZ, b_k + b_i * nz); },
      [&](int i, int j, real_t v) {
        u_z(i, b_k, j + b_i * SZ + b_j * nx) = v;
      });
}

__global__ void reorder_z2y(Pencil<real_t> u_y, PencilIn<real_t> u_z, int nx,
                            int nz) {
  const int b_i = blockIdx.x, b_j = blockIdx.y, b_k = blockIdx.z;
  transpose_tile<TILE_X, TILE_Y>(
      [&](int i, int j) { return u_z(i, b_k, j + b_i * SZ + b_j * nx); },
      [&](int i, int j, real_t v) {
        u_y(i, j + b_j * SZ, b_k + b_i * nz) = v;
      });
}

// u_x += u_y reordered to DIR_X
__global__ void sum_yintox(Pencil<real_t> u_x, PencilIn<real_t> u_y, int nz) {
  const int b_i = blockIdx.x, b_j = blockIdx.y, b_k = blockIdx.z;
  transpose_tile<TILE_X, TILE_Y>(
      [&](int i, int j) { return u_y(i, j + b_j * SZ, b_k + b_i * nz); },
      [&](int i, int j, real_t v) {
        u_x(i, j + b_i * SZ, b_k + b_j * nz) += v;
      });
}

// Between DIR_X and DIR_Z each pencil lane i reads and writes contiguous
// runs, so no tile is needed. Grid (nx_padded, ny_padded/SZ), SZ threads.

__global__ void reorder_x2z(Pencil<real_t> u_z, PencilIn<real_t> u_x, int nz) {
  const int i = threadIdx.x, b_i = blockIdx.x, b_j = blockIdx.y;
  const int nx = gridDim.x;

  for (int j = 0; j < nz; ++j) {
    u_z(i, j, b_i + b_j * nx) = u_x(i, b_i, j + b_j * nz);
  }
}

__global__ void reorder_z2x(Pencil<real_t> u_x, PencilIn<real_t> u_z, int nz) {
  const int i = threadIdx.x, b_i = blockIdx.x, b_j = blockIdx.y;
  const int nx = gridDim.x;

  for (int j = 0; j < nz; ++j) {
    u_x(i, b_i, j + b_j * nz) = u_z(i, j, b_i + b_j * nx);
  }
}

// u_x += u_z reordered to DIR_X
__global__ void sum_zintox(Pencil<real_t> u_x, PencilIn<real_t> u_z, int nz) {
  const int i = threadIdx.x, b_i = blockIdx.x, b_j = blockIdx.y;
  const int nx = gridDim.x;

  for (int j = 0; j < nz; ++j) {
    u_x(i, b_i, j + b_j * nz) += u_z(i, j, b_i + b_j * nx);
  }
}

// Reorder a DIR_X field into an unpadded (nx, ny, nz) Cartesian array in one
// pass: reorder_x2c followed by dropping the padding, converting to Tout.
// Grid (ceil(nx/SZ), ceil(ny/SZ), nz); the padded input is always in range,
// so only the stores are guarded.
template <typename Tout>
__global__ void pack_x2c(Array3<Tout> u_c, PencilIn<real_t> u_x, int nx, int ny,
                         int nz_padded) {
  const int b_i = blockIdx.x, b_j = blockIdx.y, b_k = blockIdx.z;
  transpose_tile<TILE_X, PACK_Y>(
      [&](int i, int j) { return u_x(i, j + b_i * SZ, b_k + b_j * nz_padded); },
      [&](int i, int j, real_t v) {
        const int ic = i + b_i * SZ, jc = j + b_j * SZ;
        if (ic < nx && jc < ny) u_c(ic, jc, b_k) = (Tout)v;
      });
}

// Copy the unpadded (nx, ny, nz) part of a DIR_C field, converting to Tout.
// Grid (ceil(nx/SZ), ny, nz), SZ threads.
template <typename Tout>
__global__ void pack_c(Array3<Tout> u_o, Array3In<real_t> u_c, int nx, int ny) {
  const int i = threadIdx.x + blockIdx.x * blockDim.x;
  const int j = blockIdx.y, k = blockIdx.z;

  if (i < nx && j < ny) u_o(i, j, k) = (Tout)u_c(i, j, k);
}

const dim3 tile_threads(TILE_X, TILE_Y);

}  // namespace

// Launchers, called from Fortran (reorder.f90). Pencil arrays come with their
// n2 extent, DIR_C and unpadded arrays with n1 and n2. nx_p, ny_p and nz_p
// are the padded dimensions of the domain; nx_p and ny_p are multiples of SZ.

extern "C" int x3d2_cuda_reorder_c2x(real_t *u_x, int x_n2, const real_t *u_c,
                                     int c_n1, int c_n2, int nx_p, int ny_p,
                                     int nz_p) {
  reorder_c2x<<<dim3(nx_p / SZ, ny_p / SZ, nz_p), tile_threads>>>(
      {u_x, x_n2}, {u_c, c_n1, c_n2}, nz_p);
  X3D2_LAUNCH_RETURN();
}

extern "C" int x3d2_cuda_reorder_x2c(real_t *u_c, int c_n1, int c_n2,
                                     const real_t *u_x, int x_n2, int nx_p,
                                     int ny_p, int nz_p) {
  reorder_x2c<<<dim3(nx_p / SZ, ny_p / SZ, nz_p), tile_threads>>>(
      {u_c, c_n1, c_n2}, {u_x, x_n2}, nz_p);
  X3D2_LAUNCH_RETURN();
}

extern "C" int x3d2_cuda_reorder_x2y(real_t *u_y, int y_n2, const real_t *u_x,
                                     int x_n2, int nx_p, int ny_p, int nz_p) {
  reorder_x2y<<<dim3(nx_p / SZ, nz_p, ny_p / SZ), tile_threads>>>(
      {u_y, y_n2}, {u_x, x_n2}, nz_p);
  X3D2_LAUNCH_RETURN();
}

extern "C" int x3d2_cuda_reorder_y2x(real_t *u_x, int x_n2, const real_t *u_y,
                                     int y_n2, int nx_p, int ny_p, int nz_p) {
  reorder_y2x<<<dim3(nx_p / SZ, ny_p / SZ, nz_p), tile_threads>>>(
      {u_x, x_n2}, {u_y, y_n2}, nz_p);
  X3D2_LAUNCH_RETURN();
}

extern "C" int x3d2_cuda_reorder_y2z(real_t *u_z, int z_n2, const real_t *u_y,
                                     int y_n2, int nx_p, int ny_p, int nz_p) {
  reorder_y2z<<<dim3(nx_p / SZ, ny_p / SZ, nz_p), tile_threads>>>(
      {u_z, z_n2}, {u_y, y_n2}, nx_p, nz_p);
  X3D2_LAUNCH_RETURN();
}

extern "C" int x3d2_cuda_reorder_z2y(real_t *u_y, int y_n2, const real_t *u_z,
                                     int z_n2, int nx_p, int ny_p, int nz_p) {
  reorder_z2y<<<dim3(nx_p / SZ, ny_p / SZ, nz_p), tile_threads>>>(
      {u_y, y_n2}, {u_z, z_n2}, nx_p, nz_p);
  X3D2_LAUNCH_RETURN();
}

extern "C" int x3d2_cuda_reorder_x2z(real_t *u_z, int z_n2, const real_t *u_x,
                                     int x_n2, int nx_p, int ny_p, int nz_p) {
  reorder_x2z<<<dim3(nx_p, ny_p / SZ), SZ>>>({u_z, z_n2}, {u_x, x_n2}, nz_p);
  X3D2_LAUNCH_RETURN();
}

extern "C" int x3d2_cuda_reorder_z2x(real_t *u_x, int x_n2, const real_t *u_z,
                                     int z_n2, int nx_p, int ny_p, int nz_p) {
  reorder_z2x<<<dim3(nx_p, ny_p / SZ), SZ>>>({u_x, x_n2}, {u_z, z_n2}, nz_p);
  X3D2_LAUNCH_RETURN();
}

extern "C" int x3d2_cuda_sum_yintox(real_t *u_x, int x_n2, const real_t *u_y,
                                    int y_n2, int nx_p, int ny_p, int nz_p) {
  sum_yintox<<<dim3(nx_p / SZ, ny_p / SZ, nz_p), tile_threads>>>(
      {u_x, x_n2}, {u_y, y_n2}, nz_p);
  X3D2_LAUNCH_RETURN();
}

extern "C" int x3d2_cuda_sum_zintox(real_t *u_x, int x_n2, const real_t *u_z,
                                    int z_n2, int nx_p, int ny_p, int nz_p) {
  sum_zintox<<<dim3(nx_p, ny_p / SZ), SZ>>>({u_x, x_n2}, {u_z, z_n2}, nz_p);
  X3D2_LAUNCH_RETURN();
}

// Unpadded export of a DIR_X field into u_c of shape (nx, ny, nz), in the
// working precision (_wp) or in single precision (_sp).
template <typename Tout>
static int launch_pack_x2c(Tout *u_c, const real_t *u_x, int x_n2, int nx,
                           int ny, int nz, int nz_p) {
  pack_x2c<Tout>
      <<<dim3(ceil_div(nx, SZ), ceil_div(ny, SZ), nz), dim3(TILE_X, PACK_Y)>>>(
          {u_c, nx, ny}, {u_x, x_n2}, nx, ny, nz_p);
  X3D2_LAUNCH_RETURN();
}

extern "C" int x3d2_cuda_pack_x2c_wp(real_t *u_c, const real_t *u_x, int x_n2,
                                     int nx, int ny, int nz, int nz_p) {
  return launch_pack_x2c(u_c, u_x, x_n2, nx, ny, nz, nz_p);
}

extern "C" int x3d2_cuda_pack_x2c_sp(float *u_c, const real_t *u_x, int x_n2,
                                     int nx, int ny, int nz, int nz_p) {
  return launch_pack_x2c(u_c, u_x, x_n2, nx, ny, nz, nz_p);
}

// Unpadded export of a DIR_C field u_c into u_o of shape (nx, ny, nz).
template <typename Tout>
static int launch_pack_c(Tout *u_o, const real_t *u_c, int c_n1, int c_n2,
                         int nx, int ny, int nz) {
  pack_c<Tout><<<dim3(ceil_div(nx, SZ), ny, nz), SZ>>>(
      {u_o, nx, ny}, {u_c, c_n1, c_n2}, nx, ny);
  X3D2_LAUNCH_RETURN();
}

extern "C" int x3d2_cuda_pack_c_wp(real_t *u_o, const real_t *u_c, int c_n1,
                                   int c_n2, int nx, int ny, int nz) {
  return launch_pack_c(u_o, u_c, c_n1, c_n2, nx, ny, nz);
}

extern "C" int x3d2_cuda_pack_c_sp(float *u_o, const real_t *u_c, int c_n1,
                                   int c_n2, int nx, int ny, int nz) {
  return launch_pack_c(u_o, u_c, c_n1, c_n2, nx, ny, nz);
}
