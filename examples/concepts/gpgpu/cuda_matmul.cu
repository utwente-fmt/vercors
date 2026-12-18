//:: cases CudaMatMul
//:: tool silicon
//:: verdict Pass

#include <cuda_runtime.h>

#define N 32
#define TILE 16
//@ inline pure int N() = 32;
//@ inline pure int TILE() = 16;

// C = A * B for N x N matrices, one thread per element of C, in a 2D grid.
// Verified: memory safety and data race freedom.
/*@
  extract_body
  kernel_dim 2;
  context blockDim.x == TILE() && blockDim.y == TILE() && gridDim.x == N() / TILE() && gridDim.y == N() / TILE();
  context_everywhere n == N();
  context_everywhere A != NULL && B != NULL && C != NULL;
  context_everywhere \pointer_length(A) == N() * N() && \pointer_length(B) == N() * N() && \pointer_length(C) == N() * N();
  context (\forall* int i; 0 <= i && i < N() * N(); Perm({:A[i]:}, 1\(N() * N())) ** Perm({:2:B[i]:}, 1\(N() * N())));
  context Perm({:3:C[(blockIdx.y * TILE() + threadIdx.y) * N() + blockIdx.x * TILE() + threadIdx.x]:}, write);
@*/
__global__ void matMul(/*@unique<1>*/ const float *A, /*@unique<2>*/ const float *B, /*@unique<3>*/ float *C, int n) {
  int row = blockIdx.y * blockDim.y + threadIdx.y;
  int col = blockIdx.x * blockDim.x + threadIdx.x;
  float sum = 0;
  /*@
    loop_invariant 0 <= k && k <= n;
    loop_invariant 0 <= row && row < N() && 0 <= col && col < N();
    loop_invariant (\forall* int i; 0 <= i && i < N() * N(); Perm({:A[i]:}, 1\(N() * N())) ** Perm({:2:B[i]:}, 1\(N() * N())));
  @*/
  for (int k = 0; k < n; k++) {
    sum = sum + A[row * n + k] * B[k * n + col];
  }
  C[row * n + col] = sum;
}
