//:: cases CudaMatMulTiled
//:: tool silicon
//:: verdict Pass

// C = A * B for N x N matrices with TILE x TILE tiles in shared memory, as in
// the usual CUDA matrix multiplication sample, without templates. Verified:
// memory safety, data race freedom, and that the result is the matrix product,
// on the GPU (the kernel) and on the host (checked against a reference).
//
// - The specification uses ghost sequences _A and _B with the contents of A and
//   B, and a pure function dot over them, so that it needs no permissions.
// - After the first barrier each thread may read its row of As and its column
//   of Bs: 1\TILE of each element, as TILE threads read it.
// - The kernel body and the inner loop are verified separately (extract_body,
//   extract), so the inner loop states everything it needs.
// - A, B, C and the two tiles have unique types (unique<1> .. unique<5>), so
//   the prover knows that they do not alias.
// - Macros are not expanded in specifications, so N and TILE also exist as
//   pure functions.
// - The matrices hold small whole numbers, so that every sum is exact in float
//   and the check on the host also holds at run time.
#include <cuda_runtime.h>
#include <stdio.h>
#include <stdlib.h>
#include <assert.h>

#define N 32
#define TILE 16
// Separate heaps for the matrices and tiles, so that they cannot alias
#define UNIQUE_A /*@ unique<1> @*/
#define UNIQUE_B /*@ unique<2> @*/
#define UNIQUE_C /*@ unique<3> @*/
#define UNIQUE_AS /*@ unique<4> @*/
#define UNIQUE_BS /*@ unique<5> @*/
//@ inline pure int N() = 32;
//@ inline pure int TILE() = 16;

/*@
  requires |a| == N() * N() && |b| == N() * N();
  requires 0 <= row && row < N() && 0 <= col && col < N() && 0 <= k && k <= N();
  decreases k;
pure float dot(seq<float> a, seq<float> b, int row, int col, int k) =
  k == 0 ? (float) 0 : dot(a, b, row, col, k - 1) + a[row * N() + k - 1] * b[(k - 1) * N() + col];
@*/

/*@ extract_body
  kernel_dim 2;
  given seq<float> _A;
  given seq<float> _B;
  context blockDim.x == TILE() && blockDim.y == TILE() && gridDim.x == N() / TILE() && gridDim.y == N() / TILE();
  context_everywhere n == N();
  context_everywhere |_A| == N() * N() && |_B| == N() * N();
  context_everywhere A != NULL && B != NULL && C != NULL;
  context_everywhere \pointer_length(A) == N() * N() && \pointer_length(B) == N() * N() && \pointer_length(C) == N() * N();
  context (\forall* int i; 0 <= i && i < N() * N(); Perm({:A[i]:}, 1\(N() * N())));
  context (\forall* int i; 0 <= i && i < N() * N(); Perm({:B[i]:}, 1\(N() * N())));
  context (\forall int i; 0 <= i && i < N() * N(); {:A[i]:} == _A[i]);
  context (\forall int i; 0 <= i && i < N() * N(); {:B[i]:} == _B[i]);
  context Perm({:C[(blockIdx.y * TILE() + threadIdx.y) * N() + blockIdx.x * TILE() + threadIdx.x]:}, write);
  requires Perm({:As[threadIdx.y * TILE() + threadIdx.x]:}, write) ** Perm({:2:Bs[threadIdx.y * TILE() + threadIdx.x]:}, write);
  ensures {:C[(blockIdx.y * TILE() + threadIdx.y) * N() + blockIdx.x * TILE() + threadIdx.x]:}
    == dot(_A, _B, blockIdx.y * TILE() + threadIdx.y, blockIdx.x * TILE() + threadIdx.x, N());
@*/
__global__ void matMulTiled(UNIQUE_A const float *A, UNIQUE_B const float *B, UNIQUE_C float *C, int n) {
  UNIQUE_AS __shared__ float As[TILE * TILE];
  UNIQUE_BS __shared__ float Bs[TILE * TILE];
  int tx = threadIdx.x;
  int ty = threadIdx.y;
  int row = blockIdx.y * TILE + ty;
  int col = blockIdx.x * TILE + tx;
  float sum = 0;

  /*@
    loop_invariant 0 <= t && t <= N() / TILE();
    loop_invariant tx == threadIdx.x && ty == threadIdx.y;
    loop_invariant row == blockIdx.y * TILE() + ty && col == blockIdx.x * TILE() + tx;
    loop_invariant (\forall* int i; 0 <= i && i < N() * N(); Perm({:A[i]:}, 1\(N() * N())));
    loop_invariant (\forall* int i; 0 <= i && i < N() * N(); Perm({:B[i]:}, 1\(N() * N())));
    loop_invariant (\forall int i; 0 <= i && i < N() * N(); {:A[i]:} == _A[i]);
    loop_invariant (\forall int i; 0 <= i && i < N() * N(); {:B[i]:} == _B[i]);
    loop_invariant Perm({:C[row * N() + col]:}, write);
    loop_invariant Perm({:As[ty * TILE() + tx]:}, write) ** Perm({:2:Bs[ty * TILE() + tx]:}, write);
    loop_invariant sum == dot(_A, _B, row, col, t * TILE());
    decreases N() / TILE() - t;
  @*/
  for (int t = 0; t < N / TILE; t++) {
    As[ty * TILE + tx] = A[row * n + t * TILE + tx];
    Bs[ty * TILE + tx] = B[(t * TILE + ty) * n + col];

    /*@
      context 0 <= t && t < N() / TILE();
      requires Perm({:As[threadIdx.y * TILE() + threadIdx.x]:}, write) ** Perm({:2:Bs[threadIdx.y * TILE() + threadIdx.x]:}, write);
      requires {:As[threadIdx.y * TILE() + threadIdx.x]:} == _A[(blockIdx.y * TILE() + threadIdx.y) * N() + t * TILE() + threadIdx.x];
      requires {:2:Bs[threadIdx.y * TILE() + threadIdx.x]:} == _B[(t * TILE() + threadIdx.y) * N() + blockIdx.x * TILE() + threadIdx.x];
      ensures (\forall* int k; 0 <= k && k < TILE(); Perm({:As[threadIdx.y * TILE() + k]:}, 1\TILE()));
      ensures (\forall* int k; 0 <= k && k < TILE(); Perm({:Bs[k * TILE() + threadIdx.x]:}, 1\TILE()));
      ensures (\forall int k; 0 <= k && k < TILE(); {:As[threadIdx.y * TILE() + k]:} == _A[(blockIdx.y * TILE() + threadIdx.y) * N() + t * TILE() + k]);
      ensures (\forall int k; 0 <= k && k < TILE(); {:Bs[k * TILE() + threadIdx.x]:} == _B[(t * TILE() + k) * N() + blockIdx.x * TILE() + threadIdx.x]);
    @*/
    __syncthreads();

    //@ extract(decreases)
    /*@
      loop_invariant 0 <= k && k <= TILE();
      loop_invariant As != NULL && Bs != NULL && \pointer_length(As) == TILE() * TILE() && \pointer_length(Bs) == TILE() * TILE();
      loop_invariant |_A| == N() * N() && |_B| == N() * N();
      loop_invariant 0 <= threadIdx.x && threadIdx.x < TILE() && 0 <= threadIdx.y && threadIdx.y < TILE();
      loop_invariant 0 <= row && row < N() && 0 <= col && col < N();
      loop_invariant 0 <= t && t < N() / TILE();
      loop_invariant tx == threadIdx.x && ty == threadIdx.y;
      loop_invariant row == blockIdx.y * TILE() + ty && col == blockIdx.x * TILE() + tx;
      loop_invariant (\forall* int j; 0 <= j && j < TILE(); Perm({:As[ty * TILE() + j]:}, 1\TILE()));
      loop_invariant (\forall* int j; 0 <= j && j < TILE(); Perm({:Bs[j * TILE() + tx]:}, 1\TILE()));
      loop_invariant (\forall int j; 0 <= j && j < TILE(); {:As[ty * TILE() + j]:} == _A[row * N() + t * TILE() + j]);
      loop_invariant (\forall int j; 0 <= j && j < TILE(); {:Bs[j * TILE() + tx]:} == _B[(t * TILE() + j) * N() + col]);
      loop_invariant sum == dot(_A, _B, row, col, t * TILE() + k);
      decreases TILE() - k;
    @*/
    for (int k = 0; k < TILE; k++) {
      sum = sum + As[ty * TILE + k] * Bs[k * TILE + tx];
    }

    /*@
      requires (\forall* int k; 0 <= k && k < TILE(); Perm({:As[threadIdx.y * TILE() + k]:}, 1\TILE()));
      requires (\forall* int k; 0 <= k && k < TILE(); Perm({:Bs[k * TILE() + threadIdx.x]:}, 1\TILE()));
      ensures Perm({:As[threadIdx.y * TILE() + threadIdx.x]:}, write) ** Perm({:2:Bs[threadIdx.y * TILE() + threadIdx.x]:}, write);
    @*/
    __syncthreads();
  }
  C[row * n + col] = sum;
}

// The CUDA calls are not checked: main is verified assuming that they succeed
//@ requires cuda_assume_alloc_succeeds() && cuda_assume_copies_succeed() && cuda_assume_launch_succeeds();
//@ exits \exit_status == 1;
int main() {
  float *h_A = (float *)malloc(N * N * sizeof(float));
  float *h_B = (float *)malloc(N * N * sizeof(float));
  float *h_C = (float *)malloc(N * N * sizeof(float));
  if (h_A == NULL || h_B == NULL || h_C == NULL) {
    fprintf(stderr, "Failed to allocate host matrices!\n");
    exit(EXIT_FAILURE);
  }

  // Small whole numbers, so that every sum is exact in float
  //@ ghost seq<float> _A = seq<float>{};
  //@ ghost seq<float> _B = seq<float>{};
  /*@
    loop_invariant 0 <= i && i <= N() * N();
    loop_invariant (\forall* int j; 0 <= j && j < N() * N(); Perm({:h_A[j]:}, write));
    loop_invariant (\forall* int j; 0 <= j && j < N() * N(); Perm({:h_B[j]:}, write));
    loop_invariant |_A| == i && |_B| == i;
    loop_invariant (\forall int j; 0 <= j && j < i; {:h_A[j]:} == _A[j]);
    loop_invariant (\forall int j; 0 <= j && j < i; {:h_B[j]:} == _B[j]);
  @*/
  for (int i = 0; i < N * N; i++) {
    h_A[i] = (float)(i % 7);
    h_B[i] = (float)(i % 5);
    //@ ghost _A = _A + seq<float>{h_A[i]};
    //@ ghost _B = _B + seq<float>{h_B[i]};
  }

  UNIQUE_A float *d_A;
  UNIQUE_B float *d_B;
  UNIQUE_C float *d_C;
  cudaMalloc((void **)&d_A, N * N * sizeof(float));
  cudaMalloc((void **)&d_B, N * N * sizeof(float));
  cudaMalloc((void **)&d_C, N * N * sizeof(float));
  cudaMemcpy(d_A, h_A, N * N * sizeof(float), cudaMemcpyHostToDevice);
  cudaMemcpy(d_B, h_B, N * N * sizeof(float), cudaMemcpyHostToDevice);

  dim3 block(TILE, TILE);
  dim3 grid(N / TILE, N / TILE);
  matMulTiled<<<grid, block>>>(d_A, d_B, d_C, N) /*@ given {_A = _A, _B = _B} @*/;
  cudaDeviceSynchronize();
  cudaMemcpy(h_C, d_C, N * N * sizeof(float), cudaMemcpyDeviceToHost);

  // Check against a reference computed on the host
  /*@
    loop_invariant 0 <= r && r <= N();
    loop_invariant |_A| == N() * N() && |_B| == N() * N();
    loop_invariant (\forall* int j; 0 <= j && j < N() * N(); Perm({:h_A[j]:}, write));
    loop_invariant (\forall* int j; 0 <= j && j < N() * N(); Perm({:h_B[j]:}, write));
    loop_invariant (\forall* int j; 0 <= j && j < N() * N(); Perm({:h_C[j]:}, write));
    loop_invariant (\forall int j; 0 <= j && j < N() * N(); {:h_A[j]:} == _A[j]);
    loop_invariant (\forall int j; 0 <= j && j < N() * N(); {:h_B[j]:} == _B[j]);
    loop_invariant (\forall int i, int j; 0 <= i && i < N() && 0 <= j && j < N(); {:h_C[i * N() + j]:} == dot(_A, _B, i, j, N()));
  @*/
  for (int r = 0; r < N; r++) {
    /*@
      loop_invariant 0 <= r && r < N() && 0 <= c && c <= N();
      loop_invariant |_A| == N() * N() && |_B| == N() * N();
      loop_invariant (\forall* int j; 0 <= j && j < N() * N(); Perm({:h_A[j]:}, write));
      loop_invariant (\forall* int j; 0 <= j && j < N() * N(); Perm({:h_B[j]:}, write));
      loop_invariant (\forall* int j; 0 <= j && j < N() * N(); Perm({:h_C[j]:}, write));
      loop_invariant (\forall int j; 0 <= j && j < N() * N(); {:h_A[j]:} == _A[j]);
      loop_invariant (\forall int j; 0 <= j && j < N() * N(); {:h_B[j]:} == _B[j]);
      loop_invariant (\forall int i, int j; 0 <= i && i < N() && 0 <= j && j < N(); {:h_C[i * N() + j]:} == dot(_A, _B, i, j, N()));
    @*/
    for (int c = 0; c < N; c++) {
      float expected = 0;
      /*@
        loop_invariant 0 <= r && r < N() && 0 <= c && c < N() && 0 <= k && k <= N();
        loop_invariant |_A| == N() * N() && |_B| == N() * N();
        loop_invariant (\forall* int j; 0 <= j && j < N() * N(); Perm({:h_A[j]:}, write));
        loop_invariant (\forall* int j; 0 <= j && j < N() * N(); Perm({:h_B[j]:}, write));
        loop_invariant (\forall int j; 0 <= j && j < N() * N(); {:h_A[j]:} == _A[j]);
        loop_invariant (\forall int j; 0 <= j && j < N() * N(); {:h_B[j]:} == _B[j]);
        loop_invariant expected == dot(_A, _B, r, c, k);
      @*/
      for (int k = 0; k < N; k++) {
        expected = expected + h_A[r * N + k] * h_B[k * N + c];
      }
      assert(h_C[r * N + c] == expected);
    }
  }
  printf("Test PASSED\n");

  cudaFree(d_A);
  cudaFree(d_B);
  cudaFree(d_C);
  free(h_A);
  free(h_B);
  free(h_C);
  return 0;
}
