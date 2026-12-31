//:: cases CudaJacobi
//:: tool silicon
//:: verdict Pass

#include <cuda_runtime.h>
#include <stdio.h>
#include <stdlib.h>
#include <assert.h>

#define N 32
#define TILE 16
//@ inline pure int N() = 32;
//@ inline pure int TILE() = 16;

//@ inline pure bool interior(int r, int c) = 0 < r && r < N() - 1 && 0 < c && c < N() - 1;

/*@
  requires |g| == N() * N() && interior(r, c);
pure float stencil(seq<float> g, int r, int c) =
  (g[(r - 1) * N() + c] + g[(r + 1) * N() + c] + g[r * N() + c - 1] + g[r * N() + c + 1]) / 4;
@*/

// One step of a Jacobi iteration on an N x N grid in a 2D launch: every
// interior point becomes the average of its four neighbours; the border stays
// as it is. Verified: memory safety, race freedom, and the result, on the GPU
// (the kernel) and on the host (checked against the host). As in
// cuda_matmul_tiled.cu, the specification uses a ghost sequence _in with the
// input and a pure function over it.
/*@
  extract_body
  kernel_dim 2;
  given seq<float> _in;
  context_everywhere |_in| == N() * N();
  context blockDim.x == TILE() && blockDim.y == TILE() && gridDim.x == N() / TILE() && gridDim.y == N() / TILE();
  context_everywhere in != NULL && out != NULL;
  context_everywhere \pointer_length(in) == N() * N() && \pointer_length(out) == N() * N();
  context (\forall* int i; 0 <= i && i < N() * N(); Perm({:in[i]:}, 1\(N() * N())));
  context (\forall int i; 0 <= i && i < N() * N(); {:in[i]:} == _in[i]);
  context Perm({:2:out[(blockIdx.y * TILE() + threadIdx.y) * N() + (blockIdx.x * TILE() + threadIdx.x)]:}, write);
  ensures interior((blockIdx.y * TILE() + threadIdx.y), (blockIdx.x * TILE() + threadIdx.x)) ==> {:2:out[(blockIdx.y * TILE() + threadIdx.y) * N() + (blockIdx.x * TILE() + threadIdx.x)]:} == stencil(_in, (blockIdx.y * TILE() + threadIdx.y), (blockIdx.x * TILE() + threadIdx.x));
  ensures !interior((blockIdx.y * TILE() + threadIdx.y), (blockIdx.x * TILE() + threadIdx.x)) ==> {:2:out[(blockIdx.y * TILE() + threadIdx.y) * N() + (blockIdx.x * TILE() + threadIdx.x)]:} == _in[(blockIdx.y * TILE() + threadIdx.y) * N() + (blockIdx.x * TILE() + threadIdx.x)];
@*/
__global__ void jacobi(/*@unique<1>*/ const float *in, /*@unique<2>*/ float *out) {
  int r = blockIdx.y * TILE + threadIdx.y;
  int c = blockIdx.x * TILE + threadIdx.x;
  if (0 < r && r < N - 1 && 0 < c && c < N - 1) {
    out[r * N + c] = (in[(r - 1) * N + c] + in[(r + 1) * N + c] + in[r * N + c - 1] + in[r * N + c + 1]) / 4;
  } else {
    out[r * N + c] = in[r * N + c];
  }
}

// The CUDA calls are not checked: main is verified assuming that they succeed
//@ requires cuda_assume_alloc_succeeds() && cuda_assume_copies_succeed() && cuda_assume_launch_succeeds();
//@ exits \exit_status == 1;
int main() {
  float *h_in = (float *)malloc(N * N * sizeof(float));
  float *h_out = (float *)malloc(N * N * sizeof(float));
  if (h_in == NULL || h_out == NULL) {
    fprintf(stderr, "Failed to allocate host grids!\n");
    exit(EXIT_FAILURE);
  }
  //@ ghost seq<float> _in = seq<float>{};
  /*@
    loop_invariant 0 <= i && i <= N() * N();
    loop_invariant (\forall* int j; 0 <= j && j < N() * N(); Perm({:h_in[j]:}, write));
    loop_invariant |_in| == i;
    loop_invariant (\forall int j; 0 <= j && j < i; {:h_in[j]:} == _in[j]);
  @*/
  for (int i = 0; i < N * N; i++) {
    h_in[i] = (float)(i % 13);
    //@ ghost _in = _in + seq<float>{h_in[i]};
  }

  /*@unique<1>*/ float *d_in;
  /*@unique<2>*/ float *d_out;
  cudaMalloc((void **)&d_in, N * N * sizeof(float));
  cudaMalloc((void **)&d_out, N * N * sizeof(float));
  cudaMemcpy(d_in, h_in, N * N * sizeof(float), cudaMemcpyHostToDevice);
  dim3 block(TILE, TILE);
  dim3 grid(N / TILE, N / TILE);
  jacobi<<<grid, block>>>(d_in, d_out) /*@ given {_in = _in} @*/;
  cudaDeviceSynchronize();
  cudaMemcpy(h_out, d_out, N * N * sizeof(float), cudaMemcpyDeviceToHost);

  // Check the interior against the host; dividing by 4 is exact
  /*@
    loop_invariant 1 <= r && r <= N() - 1;
    loop_invariant |_in| == N() * N();
    loop_invariant (\forall* int j; 0 <= j && j < N() * N(); Perm({:h_in[j]:}, write));
    loop_invariant (\forall* int j; 0 <= j && j < N() * N(); Perm({:h_out[j]:}, write));
    loop_invariant (\forall int j; 0 <= j && j < N() * N(); {:h_in[j]:} == _in[j]);
    loop_invariant (\forall int i, int j; interior(i, j); {:h_out[i * N() + j]:} == stencil(_in, i, j));
  @*/
  for (int r = 1; r < N - 1; r++) {
    /*@
      loop_invariant 1 <= r && r < N() - 1 && 1 <= c && c <= N() - 1;
      loop_invariant |_in| == N() * N();
      loop_invariant (\forall* int j; 0 <= j && j < N() * N(); Perm({:h_in[j]:}, write));
      loop_invariant (\forall* int j; 0 <= j && j < N() * N(); Perm({:h_out[j]:}, write));
      loop_invariant (\forall int j; 0 <= j && j < N() * N(); {:h_in[j]:} == _in[j]);
      loop_invariant (\forall int i, int j; interior(i, j); {:h_out[i * N() + j]:} == stencil(_in, i, j));
    @*/
    for (int c = 1; c < N - 1; c++) {
      float expected = (h_in[(r - 1) * N + c] + h_in[(r + 1) * N + c] + h_in[r * N + c - 1] + h_in[r * N + c + 1]) / 4;
      assert(h_out[r * N + c] == expected);
    }
  }
  printf("Test PASSED\n");

  cudaFree(d_in);
  cudaFree(d_out);
  free(h_in);
  free(h_out);
  return 0;
}
