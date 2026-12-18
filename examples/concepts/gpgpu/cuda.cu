//:: cases BasicCuda
//:: tool silicon
//:: verdict Pass

#include <cuda.h>

/*@
    extract_body
    kernel_dim 1;
    context_everywhere a != NULL && \pointer_length(a) >= blockDim.x;
    context gridDim.x == 1;
    context Perm({:a[threadIdx.x]:}, write);
@*/
__global__ void example(/*@unique<1>*/ int a[]) {
    int tid = threadIdx.x;
    a[tid] = tid;
    /*@
        context Perm({:a[threadIdx.x]:}, write);
    @*/
    __syncthreads();
    a[tid] = a[tid] * 2;
}