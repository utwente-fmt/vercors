//:: cases AtomicFail3
//:: tool silicon
//:: verdict Fail

#include <cuda.h>

// The atomic breaks the kernel invariant: count[0] can become negative.
/*@
    context_everywhere blockDim.x == 32 && blockDim.y == 1 && blockDim.z == 1;
    context_everywhere gridDim.x == 1 && gridDim.y == 1 && gridDim.z == 1;
    context_everywhere count != NULL && \pointer_length(count) >= 1;
    kernel_invariant Perm(count[0], write) ** count[0] >= 0;
@*/
__global__ void example(int* count) {
    atomicAdd(count, -1);
}
