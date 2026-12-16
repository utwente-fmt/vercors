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
// After the first barrier every thread may read the whole tile: it gets
// 1\(TILE * TILE) of every element, which adds up to 1 for the TILE * TILE
// threads of a block. (Giving each thread only its row of As and column of Bs
// is not injective over the threads, which the barrier encoding cannot handle
// yet.) The barrier contracts have no explicit triggers: the encoding
// quantifies them over the threads, so a trigger would have to mention
// threadIdx.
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
      ensures (\forall* int i; 0 <= i && i < TILE() * TILE(); Perm(As[i], 1\(TILE() * TILE())) ** Perm(Bs[i], 1\(TILE() * TILE())));
    @*/
    __syncthreads();

    /*@
      loop_invariant 0 <= k && k <= TILE();
      loop_invariant tx == threadIdx.x && ty == threadIdx.y;
      loop_invariant (\forall* int i; 0 <= i && i < TILE() * TILE(); Perm({:As[i]:}, 1\(TILE() * TILE())) ** Perm({:2:Bs[i]:}, 1\(TILE() * TILE())));
    @*/
    for (int k = 0; k < TILE; k++) {
      sum = sum + As[ty * TILE + k] * Bs[k * TILE + tx];
    }

    /*@
      requires (\forall* int i; 0 <= i && i < TILE() * TILE(); Perm(As[i], 1\(TILE() * TILE())) ** Perm(Bs[i], 1\(TILE() * TILE())));
      ensures Perm({:As[threadIdx.y * TILE() + threadIdx.x]:}, write) ** Perm({:2:Bs[threadIdx.y * TILE() + threadIdx.x]:}, write);
    @*/
    __syncthreads();
  }
  C[row * n + col] = sum;
}
