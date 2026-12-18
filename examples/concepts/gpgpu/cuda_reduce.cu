//:: cases CudaReduce
//:: tool silicon
//:: verdict Pass

#include <cuda_runtime.h>

#define BLOCK 256
//@ inline pure int BLOCK() = 256;

// Sum per block, by halving the number of active threads in each step, as in
// the usual CUDA reduction sample. Verified: memory safety and data race
// freedom. In each step, thread tid < stride owns s[tid] and s[tid + stride];
// the barrier hands s[tid + stride / 2] to thread tid for the next step, and
// s[0] to thread 0 after the last step.
/*@
  extract_body
  kernel_dim 1;
  context blockDim.x == BLOCK() && gridDim.x == 4;
  context_everywhere in != NULL && \pointer_length(in) == 4 * BLOCK();
  context_everywhere out != NULL && \pointer_length(out) == 4;
  context Perm({:in[blockIdx.x * BLOCK() + threadIdx.x]:}, 1\2);
  context threadIdx.x == 0 ==> Perm({:out[blockIdx.x]:}, write);
  requires Perm({:s[threadIdx.x]:}, write);
@*/
__global__ void reduceSum(/*@unique<1>*/ const int *in, /*@unique<2>*/ int *out) {
  __shared__ int s[BLOCK];
  int tid = threadIdx.x;
  s[tid] = in[blockIdx.x * BLOCK + tid];

  /*@
    requires Perm({:s[threadIdx.x]:}, write);
    ensures threadIdx.x < BLOCK() / 2 ==> Perm({:s[threadIdx.x]:}, write) ** Perm({:s[threadIdx.x + BLOCK() / 2]:}, write);
  @*/
  __syncthreads();

  /*@
    loop_invariant 0 <= stride && stride <= BLOCK() / 2;
    loop_invariant tid == threadIdx.x;
    loop_invariant tid < stride ==> Perm({:s[tid]:}, write) ** Perm({:s[tid + stride]:}, write);
    loop_invariant stride == 0 && tid == 0 ==> Perm(s[0], write);
  @*/
  for (int stride = BLOCK / 2; stride > 0; stride = stride / 2) {
    if (tid < stride) {
      s[tid] = s[tid] + s[tid + stride];
    }
    /*@
      context 0 < stride && stride <= BLOCK() / 2;
      requires threadIdx.x < stride ==> Perm({:s[threadIdx.x]:}, write) ** Perm({:s[threadIdx.x + stride]:}, write);
      ensures threadIdx.x < stride / 2 ==> Perm({:s[threadIdx.x]:}, write) ** Perm({:s[threadIdx.x + stride / 2]:}, write);
      ensures stride == 1 && threadIdx.x == 0 ==> Perm(s[0], write);
    @*/
    __syncthreads();
  }
  if (tid == 0) {
    out[blockIdx.x] = s[0];
  }
}
