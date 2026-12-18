//:: cases CudaGridStride
//:: tool silicon
//:: verdict Pass

#include <cuda_runtime.h>

// A grid-stride loop, as is common in CUDA: thread g of the 64 threads handles
// elements g, g + 64, g + 128 and g + 192. Verified: memory safety, race
// freedom and the result. Each thread owns its elements by an index that
// depends on the thread (\gtid + 64 * k), so that the quantifier over the
// threads can be triggered; ownership by a condition such as i % 64 == \gtid
// cannot.
/*@
  extract_body
  kernel_dim 1;
  context blockDim.x == 32 && gridDim.x == 2;
  context_everywhere a != NULL && \pointer_length(a) == 256;
  context (\forall* int k; 0 <= k && k < 4; Perm({:a[\gtid + 64 * k]:}, write));
  ensures (\forall int k; 0 <= k && k < 4; {:a[\gtid + 64 * k]:} == 2 * \old(a[\gtid + 64 * k]));
@*/
__global__ void scale(/*@unique<1>*/ int* a) {
  /*@
    loop_invariant \gtid <= i && i <= 256 + \gtid && (i - \gtid) % 64 == 0;
    loop_invariant (\forall* int k; 0 <= k && k < 4; Perm({:a[\gtid + 64 * k]:}, write));
    loop_invariant (\forall int k; 0 <= k && k < 4 && \gtid + 64 * k < i; {:a[\gtid + 64 * k]:} == 2 * \old(a[\gtid + 64 * k]));
    loop_invariant (\forall int k; 0 <= k && k < 4 && \gtid + 64 * k >= i; {:a[\gtid + 64 * k]:} == \old(a[\gtid + 64 * k]));
  @*/
  for (int i = blockIdx.x * blockDim.x + threadIdx.x; i < 256; i += blockDim.x * gridDim.x) {
    a[i] = 2 * a[i];
  }
}
