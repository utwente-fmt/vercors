//:: cases CudaVectorAddSample
//:: tool silicon
//:: verdict Pass

// Vector addition C = A + B, in the style of the usual CUDA introduction
// sample: host arrays, device arrays, copies, a launch with a rounded-up grid,
// and a check of the result on the host.
#include <cuda_runtime.h>
#include <stdio.h>
#include <stdlib.h>
#include <assert.h>

#define N 1000
#define THREADS_PER_BLOCK 256
#define BLOCKS ((N + THREADS_PER_BLOCK - 1) / THREADS_PER_BLOCK)
// Macros are not expanded in specifications, so they get a pure function each.
//@ inline pure int N() = 1000;
//@ inline pure int THREADS_PER_BLOCK() = 256;
//@ inline pure int BLOCKS() = 4;

/*@
  extract_body
  kernel_dim 1;
  context blockDim.x == THREADS_PER_BLOCK() && gridDim.x == BLOCKS();
  context_everywhere numElements == N();
  context_everywhere A != NULL && B != NULL && C != NULL;
  context_everywhere \pointer_length(A) == N() && \pointer_length(B) == N() && \pointer_length(C) == N();
  context \gtid < N() ==> Perm({:A[\gtid]:}, 1\2) ** Perm({:2:B[\gtid]:}, 1\2) ** Perm({:3:C[\gtid]:}, write);
  ensures \gtid < N() ==> {:3:C[\gtid]:} == A[\gtid] + B[\gtid];
@*/
__global__ void vectorAdd(/*@unique<1>*/ const float *A, /*@unique<2>*/ const float *B, /*@unique<3>*/ float *C, int numElements) {
  int i = blockDim.x * blockIdx.x + threadIdx.x;
  if (i < numElements) {
    C[i] = A[i] + B[i];
  }
}

// The CUDA calls are not checked: main is verified assuming that they succeed
//@ requires cuda_assume_alloc_succeeds() && cuda_assume_copies_succeed() && cuda_assume_launch_succeeds();
//@ exits \exit_status == 1;
int main() {
  float *h_A = (float *)malloc(N * sizeof(float));
  float *h_B = (float *)malloc(N * sizeof(float));
  float *h_C = (float *)malloc(N * sizeof(float));
  if (h_A == NULL || h_B == NULL || h_C == NULL) {
    fprintf(stderr, "Failed to allocate host vectors!\n");
    exit(EXIT_FAILURE);
  }

  /*@
    loop_invariant 0 <= i && i <= N();
    loop_invariant (\forall* int j; 0 <= j && j < N(); Perm({:h_A[j]:}, write) ** Perm({:2:h_B[j]:}, write));
    loop_invariant (\forall int j; 0 <= j && j < i; {:h_A[j]:} == j && {:2:h_B[j]:} == 2 * j);
  @*/
  for (int i = 0; i < N; i++) {
    h_A[i] = i;
    h_B[i] = 2 * i;
  }

  /*@unique<1>*/ float *d_A;
  /*@unique<2>*/ float *d_B;
  /*@unique<3>*/ float *d_C;
  cudaMalloc((void **)&d_A, N * sizeof(float));
  cudaMalloc((void **)&d_B, N * sizeof(float));
  cudaMalloc((void **)&d_C, N * sizeof(float));
  cudaMemcpy(d_A, h_A, N * sizeof(float), cudaMemcpyHostToDevice);
  cudaMemcpy(d_B, h_B, N * sizeof(float), cudaMemcpyHostToDevice);

  vectorAdd<<<BLOCKS, THREADS_PER_BLOCK>>>(d_A, d_B, d_C, N);
  cudaDeviceSynchronize();

  cudaMemcpy(h_C, d_C, N * sizeof(float), cudaMemcpyDeviceToHost);

  /*@
    loop_invariant 0 <= i && i <= N();
    loop_invariant (\forall* int j; 0 <= j && j < N(); Perm({:h_C[j]:}, write));
    loop_invariant (\forall int j; 0 <= j && j < N(); {:h_C[j]:} == 3 * j);
  @*/
  for (int i = 0; i < N; i++) {
    assert(h_C[i] == 3 * i);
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
