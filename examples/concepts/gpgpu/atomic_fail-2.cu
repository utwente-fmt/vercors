//:: cases BasicCuda
//:: tool silicon
//:: verdict Fail

#include <cuda.h>

//missing kernel_invariant for atomic operation

// No extract_body: the atomics need the kernel invariant, which an extracted
// kernel body cannot use.
/*@
    kernel_dim 1;
    context_everywhere blockDim.x > 0;
    context_everywhere gridDim.x == 1;
    context_everywhere in != NULL && out != NULL;
    context_everywhere blockDim.x <= len;
    context_everywhere \pointer_length(in) >= len;
    context_everywhere \pointer_length(out) >= 1;
    context_everywhere (\forall* int i; 0<=i && i < len ; Perm({:in[i]:}, read));
@*/
__global__ void example(/*@unique<1>*/ int in[], int len, /*@unique<2>*/ int* out) {
    int tid = threadIdx.x;
    int tmp = in[tid];
    atomicAdd(out, tmp);
}

