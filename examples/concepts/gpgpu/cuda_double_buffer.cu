//:: cases CudaDoubleBuffer
//:: tool silicon
//:: verdict Pass

// Double buffering: while the GPU computes on one buffer, the next chunk of the
// input is copied to the other buffer. Then the buffers swap places. The copies
// and the kernels are on two streams, so they overlap.
#include <cuda_runtime.h>
#include <stdlib.h>
#include <assert.h>

// The input has any number of chunks of 128 elements

/*@
  extract_body
  kernel_dim 1;
  context blockDim.x == 32 && gridDim.x == 4;
  context_everywhere total != NULL && \pointer_length(total) == 128;
  context_everywhere buf != NULL && \pointer_length(buf) == 128;
  context Perm({:buf[\gtid]:}, 1\2);
  context Perm({:total[\gtid]:}, write);
  ensures {:total[\gtid]:} == \old(total[\gtid]) + buf[\gtid];
@*/
__global__ void add(/*@unique<1>*/ int *total, /*@unique<2>*/ int *buf) {
  int i = blockIdx.x * blockDim.x + threadIdx.x;
  total[i] = total[i] + buf[i];
}

// Stops the program when a call failed
//@ ensures status == 0;
//@ exits \exit_status == 1;
void check(cudaError_t status) {
  if (status != cudaSuccess) exit(1);
}

/*@
  requires chunks > 0;
  requires input != NULL && \pointer_length(input) == 128 * chunks;
  context (\forall* int j; 0 <= j && j < 128 * chunks; Perm({:input[j]:}, 1\2));
  requires (\forall int j; 0 <= j && j < 128 * chunks; {:input[j]:} == 1);
  requires result != NULL && \pointer_length(result) == 128;
  context (\forall* int j; 0 <= j && j < 128; Perm({:result[j]:}, write));
  ensures (\forall int j; 0 <= j && j < 128; {:result[j]:} == chunks);
@*/
//@ exits \exit_status == 1;
void sum_chunks(/*@unique<3>*/ int *input, /*@unique<4>*/ int *result, int chunks) {
  /*@unique<1>*/ int *total;
  /*@unique<2>*/ int *current;
  /*@unique<2>*/ int *next;
  check(cudaMalloc(&total, 128 * sizeof(int)));
  check(cudaMalloc(&current, 128 * sizeof(int)));
  check(cudaMalloc(&next, 128 * sizeof(int)));
  cudaStream_t copy;
  cudaStream_t compute;
  check(cudaStreamCreate(&copy));
  check(cudaStreamCreate(&compute));

  // The first chunk
  check(cudaMemset(total, 0, 128 * sizeof(int)));
  check(cudaMemcpyAsync(current, input, 128 * sizeof(int), cudaMemcpyHostToDevice, copy));
  check(cudaDeviceSynchronize());

  /*@
    loop_invariant 0 <= i && i <= chunks;
    loop_invariant Perm(copy, write) ** Perm(compute, write);
    loop_invariant cuda_stream(copy) ** cuda_stream(compute);
    loop_invariant total != NULL && \pointer_length(total) == 128;
    loop_invariant current != NULL && \pointer_length(current) == 128;
    loop_invariant next != NULL && \pointer_length(next) == 128;
    // (whole blocks, so that they can be freed)
    loop_invariant \pointer_block_offset(current) == 0 && \pointer_block_offset(next) == 0;
    loop_invariant (\forall* int j; 0 <= j && j < 128 * chunks; Perm({:input[j]:}, 1\2));
    loop_invariant (\forall int j; 0 <= j && j < 128 * chunks; {:input[j]:} == 1);
    loop_invariant (\forall* int j; 0 <= j && j < 128; Perm({:total[j]:}, write));
    loop_invariant (\forall* int j; 0 <= j && j < 128; Perm({:current[j]:}, write));
    loop_invariant (\forall* int j; 0 <= j && j < 128; Perm({:next[j]:}, write));
    loop_invariant (\forall int j; 0 <= j && j < 128; {:total[j]:} == i);
    loop_invariant i < chunks ==> (\forall int j; 0 <= j && j < 128; {:current[j]:} == 1);
  @*/
  for (int i = 0; i < chunks; i++) {
    // Compute on this chunk, and copy the next one meanwhile
    add<<<4, 32, 0, compute>>>(total, current);
    check(cudaGetLastError());
    if (i + 1 < chunks) {
      check(cudaMemcpyAsync(next, input + (i + 1) * 128, 128 * sizeof(int),
                            cudaMemcpyHostToDevice, copy));
    }
    check(cudaStreamSynchronize(compute));
    check(cudaStreamSynchronize(copy));
    // Swap the buffers
    /*@unique<2>*/ int *tmp = current;
    current = next;
    next = tmp;
  }

  check(cudaMemcpy(result, total, 128 * sizeof(int), cudaMemcpyDeviceToHost));
  check(cudaStreamDestroy(copy));
  check(cudaStreamDestroy(compute));
  cudaFree(total);
  cudaFree(current);
  cudaFree(next);
}

//@ exits \exit_status == 1;
int main() {
  /*@unique<3>*/ int *input;
  /*@unique<4>*/ int *result;
  check(cudaMallocHost(&input, 8 * 128 * sizeof(int)));
  check(cudaMallocHost(&result, 128 * sizeof(int)));
  /*@
    loop_invariant 0 <= i && i <= 1024;
    loop_invariant (\forall* int j; 0 <= j && j < 1024; Perm({:input[j]:}, write));
    loop_invariant (\forall int j; 0 <= j && j < i; {:input[j]:} == 1);
  @*/
  for (int i = 0; i < 8 * 128; i++) input[i] = 1;
  sum_chunks(input, result, 8);
  // Only true when each chunk arrives before it is used
  assert(result[100] == 8);
  cudaFreeHost(input);
  cudaFreeHost(result);
  return 0;
}
