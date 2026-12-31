//:: cases CudaTranspose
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

// out = transpose(in) for an N x N matrix, through a TILE x TILE tile in shared
// memory that is padded by one column against bank conflicts, as in the usual
// CUDA transpose sample. Verified: memory safety, race freedom (the barrier
// hands tile[x][y] to the thread that wrote tile[y][x]) and the result, on the
// GPU and on the host (checked against the input). The specification uses a
// ghost sequence _in with the input.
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
  context Perm({:2:out[(blockIdx.x * TILE() + threadIdx.y) * N() + blockIdx.y * TILE() + threadIdx.x]:}, write);
  requires Perm({:tile[threadIdx.y][threadIdx.x]:}, write);
  ensures {:2:out[(blockIdx.x * TILE() + threadIdx.y) * N() + blockIdx.y * TILE() + threadIdx.x]:}
    == _in[(blockIdx.y * TILE() + threadIdx.x) * N() + blockIdx.x * TILE() + threadIdx.y];
@*/
__global__ void transpose(/*@unique<1>*/ const float *in, /*@unique<2>*/ float *out) {
  __shared__ float tile[TILE][TILE + 1];
  int x = blockIdx.x * TILE + threadIdx.x;
  int y = blockIdx.y * TILE + threadIdx.y;
  tile[threadIdx.y][threadIdx.x] = in[y * N + x];
  /*@
    context (\forall* int i; 0 <= i && i < N() * N(); Perm({:in[i]:}, 1\(N() * N())));
    context (\forall int i; 0 <= i && i < N() * N(); {:in[i]:} == _in[i]);
    requires Perm({:tile[threadIdx.y][threadIdx.x]:}, write);
    requires {:tile[threadIdx.y][threadIdx.x]:} == _in[(blockIdx.y * TILE() + threadIdx.y) * N() + blockIdx.x * TILE() + threadIdx.x];
    ensures Perm({:tile[threadIdx.x][threadIdx.y]:}, write);
    ensures {:tile[threadIdx.x][threadIdx.y]:} == _in[(blockIdx.y * TILE() + threadIdx.x) * N() + blockIdx.x * TILE() + threadIdx.y];
  @*/
  __syncthreads();
  x = blockIdx.y * TILE + threadIdx.x;
  y = blockIdx.x * TILE + threadIdx.y;
  out[y * N + x] = tile[threadIdx.x][threadIdx.y];
}

// The CUDA calls are not checked: main is verified assuming that they succeed
//@ requires cuda_assume_alloc_succeeds() && cuda_assume_copies_succeed() && cuda_assume_launch_succeeds();
//@ exits \exit_status == 1;
int main() {
  float *h_in = (float *)malloc(N * N * sizeof(float));
  float *h_out = (float *)malloc(N * N * sizeof(float));
  if (h_in == NULL || h_out == NULL) {
    fprintf(stderr, "Failed to allocate host matrices!\n");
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
    h_in[i] = (float)i;
    //@ ghost _in = _in + seq<float>{h_in[i]};
  }

  /*@unique<1>*/ float *d_in;
  /*@unique<2>*/ float *d_out;
  cudaMalloc((void **)&d_in, N * N * sizeof(float));
  cudaMalloc((void **)&d_out, N * N * sizeof(float));
  cudaMemcpy(d_in, h_in, N * N * sizeof(float), cudaMemcpyHostToDevice);
  dim3 block(TILE, TILE);
  dim3 grid(N / TILE, N / TILE);
  transpose<<<grid, block>>>(d_in, d_out) /*@ given {_in = _in} @*/;
  cudaDeviceSynchronize();
  cudaMemcpy(h_out, d_out, N * N * sizeof(float), cudaMemcpyDeviceToHost);

  /*@
    loop_invariant 0 <= r && r <= N();
    loop_invariant |_in| == N() * N();
    loop_invariant (\forall* int j; 0 <= j && j < N() * N(); Perm({:h_in[j]:}, write));
    loop_invariant (\forall* int j; 0 <= j && j < N() * N(); Perm({:h_out[j]:}, write));
    loop_invariant (\forall int j; 0 <= j && j < N() * N(); {:h_in[j]:} == _in[j]);
    loop_invariant (\forall int i, int j; 0 <= i && i < N() && 0 <= j && j < N(); {:h_out[i * N() + j]:} == _in[j * N() + i]);
  @*/
  for (int r = 0; r < N; r++) {
    /*@
      loop_invariant 0 <= r && r < N() && 0 <= c && c <= N();
      loop_invariant |_in| == N() * N();
      loop_invariant (\forall* int j; 0 <= j && j < N() * N(); Perm({:h_in[j]:}, write));
      loop_invariant (\forall* int j; 0 <= j && j < N() * N(); Perm({:h_out[j]:}, write));
      loop_invariant (\forall int j; 0 <= j && j < N() * N(); {:h_in[j]:} == _in[j]);
      loop_invariant (\forall int i, int j; 0 <= i && i < N() && 0 <= j && j < N(); {:h_out[i * N() + j]:} == _in[j * N() + i]);
    @*/
    for (int c = 0; c < N; c++) {
      assert(h_out[r * N + c] == h_in[c * N + r]);
    }
  }
  printf("Test PASSED\n");

  cudaFree(d_in);
  cudaFree(d_out);
  free(h_in);
  free(h_out);
  return 0;
}
