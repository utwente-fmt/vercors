//:: cases CudaReverse
//:: tool silicon
//:: verdict Pass

#include <cuda_runtime.h>

// Each block of 32 threads reverses its part of the array a, for any number of
// blocks. A thread writes its element of the shared memory tmp before the
// barrier, and reads the element of another thread after it. The contract of
// the barrier exchanges the permissions. The ghost sequence xs has the contents
// of a at the launch. (The Lean development of the paper has the same kernel.)
/*@
  extract_body
  kernel_dim 1;
  given seq<int> xs;
  context blockDim.x == 32;
  context_everywhere a != NULL && \pointer_length(a) == 32 * gridDim.x;
  context_everywhere |xs| == 32 * gridDim.x;
  context Perm({:a[\gtid]:}, write);
  requires {:a[\gtid]:} == xs[\gtid];
  requires Perm({:tmp[\ltid]:}, write);
  ensures {:a[\gtid]:} == xs[blockIdx.x * 32 + 31 - threadIdx.x];
@*/
__global__ void reverse(/*@unique<1>*/ int *a) {
  __shared__ int tmp[32];
  int i = blockIdx.x * blockDim.x + threadIdx.x;
  tmp[threadIdx.x] = a[i];
  /*@
    context Perm({:a[blockIdx.x * 32 + threadIdx.x]:}, write);
    requires Perm({:tmp[threadIdx.x]:}, write);
    requires {:tmp[threadIdx.x]:} == xs[blockIdx.x * 32 + threadIdx.x];
    ensures Perm({:tmp[31 - threadIdx.x]:}, write);
    ensures {:tmp[31 - threadIdx.x]:} == xs[blockIdx.x * 32 + 31 - threadIdx.x];
  @*/
  __syncthreads();
  a[i] = tmp[31 - threadIdx.x];
}
