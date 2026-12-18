//:: cases DynamicSharedCuda
//:: tool silicon
//:: verdict Pass

#include <cuda.h>

/*@
  extract_body
  kernel_dim 1;
  context blockDim.x == 32;
  context gridDim.x > 0;

  context in != NULL && out != NULL;
  context \pointer_length(in) == 1;
  context \pointer_length(out) == n;
  context n > 0;
  context blockDim.x * gridDim.x >= n;
  context Perm(in[0], write \ (blockDim.x * gridDim.x));
  context \gtid<n ==> Perm({:out[\gtid]:}, write);

  context \shared_mem_size(s) == 1;
  requires \ltid == 0 ==> Perm(s[0], write);

  ensures \gtid<n ==> {:out[\gtid]:} == \old(out[\gtid]) + in[0];
@*/
__global__ void blur_x(/*@unique<1>*/ int* in, /*@unique<2>*/ int* out, int n) {
  extern __shared__ int s[];
  int tid = blockIdx.x * blockDim.x + threadIdx.x;
  // The value of out before the barrier (\old in a barrier contract is not
  // supported together with extract_body)
  //@ ghost int out0 = tid < n ? out[tid] : 0;
  if(threadIdx.x == 0) {
    s[threadIdx.x] = in[0];
  }

  /*@
    context Perm(in[0], write \ (blockDim.x * gridDim.x));
    context blockIdx.x * blockDim.x + threadIdx.x<n ==> Perm({:out[blockIdx.x * blockDim.x + threadIdx.x]:}, write);
    context blockIdx.x * blockDim.x + threadIdx.x<n ==> out0 == {:out[blockIdx.x * blockDim.x + threadIdx.x]:};

    requires threadIdx.x == 0 ==> Perm(s[0], write);
    requires threadIdx.x == 0 ==> s[0] == in[0];

    ensures Perm(s[0], write \ blockDim.x);

    ensures s[0] == in[0];
  @*/
  __syncthreads();

  if(tid < n) {
    out[tid] += s[0];
  }
}
