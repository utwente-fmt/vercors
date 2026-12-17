//:: cases CudaMatMulTiled
//:: tool silicon
//:: verdict Pass

#include <cuda_runtime.h>

#define N 32
#define TILE 16
//@ inline pure int N() = 32;
//@ inline pure int TILE() = 16;

// C = A * B for N x N matrices with TILE x TILE tiles in shared memory, as in the
// usual CUDA matrix multiplication sample, without templates. Verified: memory
// safety and data race freedom, including the shared tiles.
//
// After the first barrier each thread may read its row of As and its column of
// Bs: 1\TILE of each element, as TILE threads read it.
/*@
  kernel_dim 2;
  context blockDim.x == TILE() && blockDim.y == TILE() && gridDim.x == N() / TILE() && gridDim.y == N() / TILE();
  context_everywhere n == N();
  context_everywhere A != NULL && B != NULL && C != NULL;
  context_everywhere \pointer_length(A) == N() * N() && \pointer_length(B) == N() * N() && \pointer_length(C) == N() * N();
  context (\forall* int i; 0 <= i && i < N() * N(); Perm({:A[i]:}, 1\(N() * N())) ** Perm({:2:B[i]:}, 1\(N() * N())));
  context Perm({:3:C[(blockIdx.y * TILE() + threadIdx.y) * N() + blockIdx.x * TILE() + threadIdx.x]:}, write);
  requires Perm({:As[threadIdx.y * TILE() + threadIdx.x]:}, write) ** Perm({:2:Bs[threadIdx.y * TILE() + threadIdx.x]:}, write);
@*/
__global__ void matMulTiled(const float *A, const float *B, float *C, int n) {
  __shared__ float As[TILE * TILE];
  __shared__ float Bs[TILE * TILE];
  int tx = threadIdx.x;
  int ty = threadIdx.y;
  int row = blockIdx.y * TILE + ty;
  int col = blockIdx.x * TILE + tx;
  float sum = 0;

  /*@
    loop_invariant 0 <= t && t <= N() / TILE();
    loop_invariant tx == threadIdx.x && ty == threadIdx.y;
    loop_invariant row == blockIdx.y * TILE() + ty && col == blockIdx.x * TILE() + tx;
    loop_invariant (\forall* int i; 0 <= i && i < N() * N(); Perm({:A[i]:}, 1\(N() * N())) ** Perm({:2:B[i]:}, 1\(N() * N())));
    loop_invariant Perm({:3:C[row * N() + col]:}, write);
    loop_invariant Perm({:As[ty * TILE() + tx]:}, write) ** Perm({:2:Bs[ty * TILE() + tx]:}, write);
  @*/
  for (int t = 0; t < N / TILE; t++) {
    As[ty * TILE + tx] = A[row * n + t * TILE + tx];
    Bs[ty * TILE + tx] = B[(t * TILE + ty) * n + col];

    /*@
      requires Perm({:As[threadIdx.y * TILE() + threadIdx.x]:}, write) ** Perm({:2:Bs[threadIdx.y * TILE() + threadIdx.x]:}, write);
      ensures (\forall* int k; 0 <= k && k < TILE(); Perm({:As[threadIdx.y * TILE() + k]:}, 1\TILE())) ** (\forall* int k; 0 <= k && k < TILE(); Perm({:Bs[k * TILE() + threadIdx.x]:}, 1\TILE()));
    @*/
    __syncthreads();

    /*@
      loop_invariant 0 <= k && k <= TILE();
      loop_invariant tx == threadIdx.x && ty == threadIdx.y;
      loop_invariant (\forall* int k; 0 <= k && k < TILE(); Perm({:As[ty * TILE() + k]:}, 1\TILE())) ** (\forall* int k; 0 <= k && k < TILE(); Perm({:Bs[k * TILE() + tx]:}, 1\TILE()));
    @*/
    for (int k = 0; k < TILE; k++) {
      sum = sum + As[ty * TILE + k] * Bs[k * TILE + tx];
    }

    /*@
      requires (\forall* int k; 0 <= k && k < TILE(); Perm({:As[threadIdx.y * TILE() + k]:}, 1\TILE())) ** (\forall* int k; 0 <= k && k < TILE(); Perm({:Bs[k * TILE() + threadIdx.x]:}, 1\TILE()));
      ensures Perm({:As[threadIdx.y * TILE() + threadIdx.x]:}, write) ** Perm({:2:Bs[threadIdx.y * TILE() + threadIdx.x]:}, write);
    @*/
    __syncthreads();
  }
  C[row * n + col] = sum;
}
