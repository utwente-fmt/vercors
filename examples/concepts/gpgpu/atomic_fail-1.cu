//:: cases AtomicFail
//:: tool silicon
//:: verdict Fail

#include <cuda.h>


// No unique types: in and out alias here.
/*@
    extract_body
    kernel_dim 1;
    context_everywhere blockDim.x > 0;
    context_everywhere gridDim.x == 1;
    context_everywhere in != NULL && out != NULL;
    context_everywhere blockDim.x <= len;
    context_everywhere \pointer_length(in) >= len;
    context_everywhere \pointer_length(out) >= 1;
    context_everywhere (\forall* int i; 0<=i && i < len ; Perm({:in[i]:}, read));
    kernel_invariant Perm(out[0], write);
@*/
__global__ void example(int in[], int len, int* out) {
    int tid = threadIdx.x;
    int tmp = in[tid];
    atomicAdd(out, tmp);
}

// The CUDA calls are not checked: main is verified assuming that they succeed
//@ requires cuda_assume_alloc_succeeds() && cuda_assume_copies_succeed() && cuda_assume_launch_succeeds();
int main() {
  int size = 100;
  int* d_a;
  cudaMalloc(&d_a, size * sizeof(int));
  int* out = &d_a[0];
  // The kernel invariant is not established: out is part of in, which the
  // threads also read
  example<<<1,size>>>(d_a, size, out);
  cudaDeviceSynchronize();

  cudaFree(d_a);
  return 0;
}
