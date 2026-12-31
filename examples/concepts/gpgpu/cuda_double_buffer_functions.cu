//:: cases CudaDoubleBufferFunctions
//:: tool silicon
//:: verdict Pass

// As cuda_double_buffer.cu, with the copy of a chunk in a function of its own: its
// contract says what the stream has when the function returns.
#include <cuda_runtime.h>
#include <stdlib.h>
#include <assert.h>

/*@
  extract_body
  kernel_dim 1;
  context blockDim.x == 32 && n == 32 * gridDim.x;
  context_everywhere total != NULL && \pointer_length(total) == n;
  context_everywhere buf != NULL && \pointer_length(buf) == n;
  context Perm({:buf[\gtid]:}, 1\2);
  context Perm({:total[\gtid]:}, write);
  ensures {:total[\gtid]:} == \old(total[\gtid]) + buf[\gtid];
@*/
__global__ void add(/*@unique<1>*/ int *total, /*@unique<2>*/ int *buf, int n) {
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
  // An asynchronous copy may fail later. That error is not visible in another function, so assume that there is none
  requires cuda_assume_copies_succeed() && cuda_assume_launch_succeeds();
  context copy > 0 ** cuda_stream(copy);
  requires n > 0 && next != NULL && \pointer_length(next) == n;
  requires 0 <= first && input != NULL && first + n <= \pointer_length(input);
  requires (\forall* int j; 0 <= j && j < n; Perm({:next[j]:}, write));
  requires (\forall* int j; first <= j && j < first + n; Perm({:input[j]:}, 1\2));
  requires (\forall int j; first <= j && j < first + n; {:input[j]:} == 1);
  // The chunk is in the view of the stream: it is there when the work of the stream is done
  ensures (\forall* int j; 0 <= j && j < n; Perm({:\stream_view(copy, next)[j]:}, write));
  ensures (\forall* int j; first <= j && j < first + n; Perm({:\stream_view(copy, input)[j]:}, 1\2));
  ensures (\forall int j; 0 <= j && j < n; {:\stream_view(copy, next)[j]:} == 1);
  ensures (\forall int j; first <= j && j < first + n; {:\stream_view(copy, input)[j]:} == 1);
@*/
//@ exits \exit_status == 1;
void start_upload(/*@ device @*/ /*@unique<2>*/ int *next, /*@unique<3>*/ int *input, int first, int n, cudaStream_t copy) {
  check(cudaMemcpyAsync(next, input + first, n * sizeof(int), cudaMemcpyHostToDevice, copy));
  // Element j of the array is element j - first of the chunk
  //@ assert (\forall int j; first <= j && j < first + n; {:\stream_view(copy, input) + j:} == \stream_view(copy, input + first) + (j - first));
}

/*@
  requires cuda_assume_copies_succeed() && cuda_assume_launch_succeeds();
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
    loop_invariant copy > 0 ** cuda_stream(copy) ** cuda_stream(compute);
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
    add<<<4, 32, 0, compute>>>(total, current, 128);
    check(cudaGetLastError());
    if (i + 1 < chunks) {
      start_upload(next, input, (i + 1) * 128, 128, copy);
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
