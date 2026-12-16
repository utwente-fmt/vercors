//:: cases VectorAddHostCuda
//:: tool silicon
//:: verdict Pass

// A complete CUDA program: host memory, device memory, copies and a kernel launch.
#include <cuda_runtime.h>
#include <stdlib.h>

/*@
  kernel_dim 1;
  context blockDim.x == 32 && gridDim.x == 4;
  context a != NULL && b != NULL && c != NULL;
  context \pointer_length(a) == n && \pointer_length(b) == n && \pointer_length(c) == n;
  context \gtid < n ==> Perm({:a[\gtid]:}, 1\2) ** Perm({:2:b[\gtid]:}, 1\2) ** Perm({:3:c[\gtid]:}, write);
  ensures \gtid < n ==> {:c[\gtid]:} == a[\gtid] + b[\gtid];
@*/
__global__ void vecAdd(float* a, float* b, float* c, int n) {
  int i = blockIdx.x * blockDim.x + threadIdx.x;
  if (i < n) {
    c[i] = a[i] + b[i];
  }
}

void host() {
  int n = 128;
  float* h_a = (float*) malloc(n * sizeof(float));
  float* h_b = (float*) malloc(n * sizeof(float));
  float* h_c = (float*) malloc(n * sizeof(float));
  //@ assume h_a != NULL && h_b != NULL && h_c != NULL;
  float* d_a;
  float* d_b;
  float* d_c;
  cudaMalloc((void**)&d_a, n * sizeof(float));
  cudaMalloc((void**)&d_b, n * sizeof(float));
  cudaMalloc(&d_c, n * sizeof(float));
  cudaMemcpy(d_a, h_a, n * sizeof(float), cudaMemcpyHostToDevice);
  cudaMemcpy(d_b, h_b, n * sizeof(float), cudaMemcpyHostToDevice);
  vecAdd<<<4, 32>>>(d_a, d_b, d_c, n);
  cudaDeviceSynchronize();
  cudaMemcpy(h_c, d_c, n * sizeof(float), cudaMemcpyDeviceToHost);
  //@ assert h_c[5] == h_a[5] + h_b[5];
  cudaFree(d_a);
  cudaFree(d_b);
  cudaFree(d_c);
  free(h_a);
  free(h_b);
  free(h_c);
}
