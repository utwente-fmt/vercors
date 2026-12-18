//:: cases CudaHistogram
//:: tool silicon
//:: verdict Pass

#include <cuda_runtime.h>

#define N 1024
#define BINS 16
//@ inline pure int N() = 1024;
//@ inline pure int BINS() = 16;

// Histogram: every thread counts its element in one of BINS bins, with an
// atomic increment, as in the usual CUDA histogram sample. Verified: memory
// safety and race freedom (the bins are in the kernel invariant, so only
// atomics may access them), and that bins never become negative.
// No extract_body: the atomics need the kernel invariant, which an extracted
// kernel body cannot use.
/*@
  kernel_dim 1;
  context blockDim.x == 256 && gridDim.x == N() / 256;
  context_everywhere data != NULL && \pointer_length(data) == N();
  context_everywhere bins != NULL && \pointer_length(bins) == BINS();
  context Perm({:data[\gtid]:}, 1\2);
  kernel_invariant (\forall* int b; 0 <= b && b < BINS(); Perm({:bins[b]:}, write));
  kernel_invariant (\forall int b; 0 <= b && b < BINS(); {:bins[b]:} >= 0);
@*/
__global__ void histogram(/*@unique<1>*/ const int *data, /*@unique<2>*/ int *bins) {
  int i = blockIdx.x * blockDim.x + threadIdx.x;
  int v = data[i];
  int b = v % BINS;
  if (b < 0) {
    b = -b;
  }
  atomicAdd(&bins[b], 1);
}
