package vct.test.integration.examples

import vct.test.integration.helper.VercorsSpec

class GpgpuSpec extends VercorsSpec {

  vercors should verify using silicon example "concepts/gpgpu/cuda.cu"
  vercors should verify using silicon example "concepts/gpgpu/cuda_atomic.cu"
  vercors should verify using silicon example "concepts/gpgpu/simple_vector_cuda.cu"
  vercors should verify using silicon example "concepts/gpgpu/opencl_vector_simple.cl"
  vercors should verify using silicon flag ("--no-smoke-checks") example "concepts/gpgpu/opencl_vector_add.cl"
  vercors should verify using silicon example "concepts/gpgpu/opencl_add.cl"
  vercors should verify using silicon example "concepts/gpgpu/cuda_blur.cu"
  vercors should verify using silicon example "concepts/gpgpu/cuda_vector_add_sample.cu"
  vercors should verify using silicon example "concepts/gpgpu/cuda_matmul.cu"
  vercors should verify using silicon example "concepts/gpgpu/cuda_matmul_tiled.cu"
  vercors should verify using silicon example "concepts/gpgpu/cuda_reduce.cu"
  vercors should verify using silicon example "concepts/gpgpu/cuda_jacobi.cu"
  vercors should verify using silicon example "concepts/gpgpu/cuda_transpose.cu"
  vercors should verify using silicon example "concepts/gpgpu/cuda_reverse.cu"
  vercors should verify using silicon example "concepts/gpgpu/cuda_histogram.cu"
  vercors should verify using silicon example "concepts/gpgpu/cuda_grid_stride.cu"

  vercors should verify using silicon example "concepts/gpgpu/dynamic_shared_cuda.cu"
  vercors should verify using silicon example "concepts/gpgpu/dynamic_shared_opencl.cl"
  vercors should verify using silicon example "concepts/gpgpu/static_shared_cuda.cu"
  vercors should verify using silicon example "concepts/gpgpu/static_shared_opencl.cl"

  vercors should verify using silicon example "concepts/gpgpu/global_fence_opencl.cl"

  vercors should verify using silicon flags("--prover-config:smt.arith.solver=6") example "concepts/gpgpu/prefixsum-drf.pvl"
  vercors should verify using silicon flags("--prover-config:smt.arith.solver=6") example "concepts/gpgpu/summation-kernel-1.pvl"

  vercors should fail withCode "preFailed:perm" using silicon example "concepts/gpgpu/atomic_fail-1.cu"
  vercors should fail withCode "ptrPerm" using silicon example "concepts/gpgpu/atomic_fail-2.cu"
  // An atomic that breaks the kernel invariant used to be only logged
  vercors should fail withCode "notMaintained:false" using silicon example "concepts/gpgpu/atomic_fail-3.cu"

  vercors should verify using silicon example "concepts/gpgpu/xswap.cl"
  vercors should verify using silicon example "concepts/gpgpu/xtrsv.cl"

  vercors should error withCode "wrongGPUDimension" in "Wrong gpu dimension" opencl """
// vercors-only: the wrong dimension is only used in the specification
/*@
  extract_body
  kernel_dim 1;
  context get_local_size(4) == 32;
@*/
__kernel void addArrays(__global int* a) {
    return;
}
    """

  vercors should fail withCode "postExtractedKernelFailed:false" using silicon in "Extract false post" opencl
    """

/*@ extract_body
  kernel_dim 1;
  context get_local_size(0) == 1 && get_num_groups(0) == 1;
  context a != NULL && \pointer_length(a) >= 1;
  context Perm({:a[0]:}, write);
  requires a[0] == 0;
  ensures a[0] == 1; @*/
__kernel void addArrays(__global int* a, int size) {
    int tid = get_global_id(0);
    a[tid] += 2;
}
      """

  vercors should fail withCode "postExtractedKernelFailed:false,postExtractedKernelUnsatisfiable" using silicon in "Extracted kernel with an unsatisfiable postcondition" opencl
    """
/*@ extract_body
  kernel_dim 1;
  context get_local_size(0) == 32;
  context get_num_groups(0) == 10;
  context a != NULL && \pointer_length(a) >= get_local_size(0)*get_num_groups(0);
  context Perm({:a[\gtid]:}, write);
  ensures {:a[\gtid]:} > 0 && {:a[\gtid]:} < 0;
@*/
__kernel void f(__global int* a) {
    int tid = get_global_id(0);
    a[tid] = tid;
}
      """

  vercors should fail withCode "callDecreasesFailed" using silicon in "Nondecreasing kernel with extracted body" opencl
    """
// vercors-only: host code that calls the kernel directly is not valid OpenCL
#include <stdlib.h>

//@ extract_body
/*@
  kernel_dim 1;
  context get_local_size(0) == 1 && get_num_groups(0) == 1;
  context a != NULL && \pointer_length(a) >= 1;
  context Perm({:a[0]:}, write);
  requires a[0] == 0;
  @*/
__kernel void addArrays(__global int* a, int size) {
    int tid = get_global_id(0);
    a[tid] += 2;
}

//@ decreases;
void main() {
    int* a = (int*)malloc(sizeof(int) * 1);
    //@ assume a != NULL;
    a[0] = 0;
    // This is abviously not how you can normally call an OpenCL kernel
    // Beter host support for OpenCL would be nice
    addArrays(1, 1, 1, 1, 1, 1, a, 1);
}
"""
  // The with/then ghost blocks of a GPU atomic used to be dropped silently.
  vercors should verify using silicon in "Atomic then block is executed after the atomic" cuda
"""
#include <cuda.h>

/*@
  kernel_dim 1;
  context blockDim.x == 32;
  context gridDim.x == 1;
  context_everywhere out != NULL && \pointer_length(out) == 1;
  kernel_invariant Perm(out[0], write) ** out[0] >= 0;
@*/
__global__ void count(int* out) {
  atomicAdd(out, 1) /*@ then { assert out[0] >= 1; } @*/;
}
"""

  vercors should verify using silicon in "Kernel and device function with C linkage" cuda
"""
#include <cuda.h>

extern "C" {

//@ ensures \result == x * 2;
__device__ int twice(int x) {
  return x + x;
}

/*@
  kernel_dim 1;
  context blockDim.x == 32 && gridDim.x == 1;
  context_everywhere a != NULL && \pointer_length(a) == 32;
  context Perm({:a[threadIdx.x]:}, write);
  ensures {:a[threadIdx.x]:} == \old(a[threadIdx.x]) * 2;
@*/
__global__ void double_all(int* a) {
  a[threadIdx.x] = twice(a[threadIdx.x]);
}

}

extern "C" /*@ kernel_dim 1; @*/ __global__ void nothing() {}
"""

  vercors should verify using silicon in "Printing from a kernel and the host" cuda
"""
#include <cuda.h>
#include <stdio.h>

/*@
  kernel_dim 1;
  context blockDim.x == 4 && gridDim.x == 1;
  context_everywhere a != NULL && \pointer_length(a) == 4;
  context Perm({:a[threadIdx.x]:}, 1\2);
@*/
__global__ void show(int* a) {
  printf("Thread %d has %d\n", threadIdx.x, a[threadIdx.x]);
}

// The CUDA calls are not checked
//@ requires cuda_assume_alloc_succeeds() && cuda_assume_copies_succeed() && cuda_assume_launch_succeeds() && cuda_assume_mapped_memory();
int main() {
  int* a;
  cudaMalloc(&a, 4 * sizeof(int));
  show<<<1, 4>>>(a);
  cudaDeviceSynchronize();
  cudaFree(a);
  printf("done\n");
  return 0;
}
"""

  vercors should fail withCode "ptrPerm" using silicon in "Printing memory without permission" cuda
"""
#include <cuda.h>
#include <stdio.h>

/*@
  kernel_dim 1;
  context blockDim.x == 4 && gridDim.x == 1;
  context_everywhere a != NULL && \pointer_length(a) == 4;
  context Perm({:a[threadIdx.x]:}, 1\2);
@*/
__global__ void show(int* a) {
  printf("Thread %d has %d\n", threadIdx.x, a[(threadIdx.x + 1) % 4]);
}

// The CUDA calls are not checked
//@ requires cuda_assume_alloc_succeeds() && cuda_assume_copies_succeed() && cuda_assume_launch_succeeds() && cuda_assume_mapped_memory();
int main() {
  int* a;
  cudaMalloc(&a, 4 * sizeof(int));
  show<<<1, 4>>>(a);
  cudaDeviceSynchronize();
  cudaFree(a);
  printf("done\n");
  return 0;
}
"""

  // A barrier in a 2D kernel that hands out more permission than the threads of
  // the block have: TILE threads each get 1\8 of a column element of Bs
  vercors should fail withCode "inconsistent:perm" using silicon in "Barrier that hands out too much permission in 2D" cuda
"""
#include <cuda.h>

/*@
  extract_body
  kernel_dim 2;
  context blockDim.x == 16 && blockDim.y == 16 && gridDim.x == 1 && gridDim.y == 1;
  requires Perm({:Bs[threadIdx.y * 16 + threadIdx.x]:}, write);
@*/
__global__ void k() {
  __shared__ float Bs[256];
  Bs[threadIdx.y * 16 + threadIdx.x] = 0;
  /*@
    requires Perm({:Bs[threadIdx.y * 16 + threadIdx.x]:}, write);
    ensures (\forall* int k; 0 <= k && k < 16; Perm({:Bs[k * 16 + threadIdx.x]:}, 1\8));
  @*/
  __syncthreads();
}
"""

  // The extracted body did not know the length of shared memory
  vercors should verify using silicon in "Extracted kernel body with shared memory" cuda
"""
#include <cuda.h>

/*@ extract_body
  kernel_dim 1;
  context blockDim.x == 16 && gridDim.x == 1;
  context_everywhere a != NULL && \pointer_length(a) == 16;
  context Perm({:a[threadIdx.x]:}, write);
  requires Perm({:s[threadIdx.x]:}, write);
  ensures {:a[threadIdx.x]:} == threadIdx.x;
@*/
__global__ void k(int* a) {
  __shared__ int s[16];
  s[threadIdx.x] = threadIdx.x;
  a[threadIdx.x] = s[threadIdx.x];
}
"""

  vercors should verify using silicon in "Kernel with unique pointer parameters" cuda
"""
#include <cuda.h>

/*@
  kernel_dim 1;
  context blockDim.x == 16 && gridDim.x == 1;
  context_everywhere a != NULL && \pointer_length(a) == 16;
  context_everywhere b != NULL && \pointer_length(b) == 16;
  context Perm({:a[threadIdx.x]:}, 1\2);
  context Perm({:b[threadIdx.x]:}, write);
  ensures {:b[threadIdx.x]:} == a[threadIdx.x];
@*/
__global__ void copy(/*@ unique<1> @*/ const int* a, /*@ unique<2> @*/ int* b) {
  b[threadIdx.x] = a[threadIdx.x];
}
"""

  // Host and device memory: host code may not access device memory, nor give
  // host memory to a kernel
  vercors should error withCode "deviceMemoryOnHost" in "Host code reads device memory" cuda
"""
#include <cuda_runtime.h>
#include <stdlib.h>

/*@
  kernel_dim 1;
  context blockDim.x == 4 && gridDim.x == 1;
  context_everywhere a != NULL && \pointer_length(a) == 4;
  context Perm({:a[threadIdx.x]:}, write);
  ensures {:a[threadIdx.x]:} == 1;
@*/
__global__ void one(int* a) {
  a[threadIdx.x] = 1;
}

// vercors-only: nvcc cannot know that this reads device memory
int main() {
  int* d_a;
  cudaMalloc((void**)&d_a, 4 * sizeof(int));
  one<<<1, 4>>>(d_a);
  int x = d_a[0];
  cudaFree(d_a);
  return 0;
}
"""

  vercors should error withCode "hostMemoryToKernel" in "Kernel launched with host memory" cuda
"""
#include <cuda_runtime.h>
#include <stdlib.h>

/*@
  kernel_dim 1;
  context blockDim.x == 4 && gridDim.x == 1;
  context_everywhere a != NULL && \pointer_length(a) == 4;
  context Perm({:a[threadIdx.x]:}, write);
  ensures {:a[threadIdx.x]:} == 1;
@*/
__global__ void one(int* a) {
  a[threadIdx.x] = 1;
}

// vercors-only: nvcc cannot know that this is host memory
int main() {
  int* h_a = (int*) malloc(4 * sizeof(int));
  if (h_a == NULL) return 1;
  one<<<1, 4>>>(h_a);
  free(h_a);
  return 0;
}
"""

  vercors should error withCode "wrongMemoryKind" in "cudaMemcpy with the wrong kind" cuda
"""
#include <cuda_runtime.h>
#include <stdlib.h>

/*@
  kernel_dim 1;
  context blockDim.x == 4 && gridDim.x == 1;
  context_everywhere a != NULL && \pointer_length(a) == 4;
  context Perm({:a[threadIdx.x]:}, write);
  ensures {:a[threadIdx.x]:} == 1;
@*/
__global__ void one(int* a) {
  a[threadIdx.x] = 1;
}

// vercors-only: nvcc does not check the kind of a copy
int main() {
  int* d_a;
  int* h_a = (int*) malloc(4 * sizeof(int));
  if (h_a == NULL) return 1;
  cudaMalloc((void**)&d_a, 4 * sizeof(int));
  one<<<1, 4>>>(d_a);
  cudaMemcpy(d_a, h_a, 4 * sizeof(int), cudaMemcpyDeviceToHost);
  cudaFree(d_a);
  free(h_a);
  return 0;
}
"""

  vercors should error withCode "wrongMemoryKind" in "free of device memory" cuda
"""
#include <cuda_runtime.h>
#include <stdlib.h>

/*@
  kernel_dim 1;
  context blockDim.x == 4 && gridDim.x == 1;
  context_everywhere a != NULL && \pointer_length(a) == 4;
  context Perm({:a[threadIdx.x]:}, write);
  ensures {:a[threadIdx.x]:} == 1;
@*/
__global__ void one(int* a) {
  a[threadIdx.x] = 1;
}

// vercors-only: nvcc cannot know that this is device memory
int main() {
  int* d_a;
  cudaMalloc((void**)&d_a, 4 * sizeof(int));
  free(d_a);
  return 0;
}
"""

  vercors should error withCode "wrongMemoryKind" in "Device pointer passed to a parameter that is not device" cuda
"""
// vercors-only: nvcc does not know which memory a parameter is for
#include <cuda_runtime.h>

//@ context p != NULL ** \pointer_length(p) == 4 ** Perm(p[0], write);
void set(int* p) {
  p[0] = 1;
}

int main() {
  int* d_a;
  cudaMalloc((void**)&d_a, 4 * sizeof(int));
  set(d_a);
  cudaFree(d_a);
  return 0;
}
"""

  vercors should error withCode "wrongMemoryKind" in "Host pointer passed to a device parameter" cuda
"""
// vercors-only: nvcc does not know which memory a parameter is for
#include <cuda_runtime.h>
#include <stdlib.h>

void keep(/*@ device @*/ int* p) {
}

int main() {
  int* h_a = (int*) malloc(4 * sizeof(int));
  if (h_a == NULL) return 1;
  keep(h_a);
  free(h_a);
  return 0;
}
"""

  // `device` is only a keyword in specifications
  vercors should verify using silicon in "A variable named device" cuda
"""
#include <cuda_runtime.h>

int main() {
  int device = 0;
  device = device + 1;
  return device - 1;
}
"""

  vercors should verify using silicon in "Device pointer passed to a host function" cuda
"""
#include <cuda_runtime.h>
#include <stdlib.h>

/*@
  kernel_dim 1;
  context blockDim.x == 4 && gridDim.x == 1;
  context_everywhere a != NULL && \pointer_length(a) == 4;
  context Perm({:a[threadIdx.x]:}, write);
  ensures {:a[threadIdx.x]:} == 1;
@*/
__global__ void one(int* a) {
  a[threadIdx.x] = 1;
}

//@ context a != NULL ** \pointer_length(a) == 4 ** (\forall* int i; 0 <= i && i < 4; Perm(a[i], write));
//@ requires cuda_assume_launch_succeeds();
//@ ensures (\forall int i; 0 <= i && i < 4; {:a[i]:} == 1);
void launch(/*@ device @*/ int* a) {
  one<<<1, 4>>>(a);
}

// The CUDA calls are not checked
//@ requires cuda_assume_alloc_succeeds() && cuda_assume_copies_succeed() && cuda_assume_launch_succeeds() && cuda_assume_mapped_memory();
int main() {
  int* d_a;
  int* h_a = (int*) malloc(4 * sizeof(int));
  if (h_a == NULL) return 1;
  cudaMalloc((void**)&d_a, 4 * sizeof(int));
  launch(d_a);
  cudaMemcpy(h_a, d_a, 4 * sizeof(int), cudaMemcpyDeviceToHost);
  //@ assert h_a[2] == 1;
  cudaFree(d_a);
  free(h_a);
  return 0;
}
"""

  // Every number in the structs is 0
  vercors should verify using silicon in "cudaMemset of structs to zero" cuda
"""
#include <cuda_runtime.h>

struct Inner { unsigned char r; int c; };
struct Pair { int a; int b; struct Inner in; };

//@ requires d != NULL ** \pointer_length(d) == 16;
//@ requires (\forall* int i; 0 <= i && i < 16; Perm(d[i], write));
void test(/*@ device @*/ struct Pair* d) {
  if (cudaMemset(d, 0, 16 * sizeof(struct Pair)) == cudaSuccess) {
    //@ assert d[3].a == 0 && d[4].b == 0 && d[5].in.c == 0;
  }
}
"""

  vercors should verify using silicon in "cudaMemset of characters with a unique number" cuda
"""
#include <cuda_runtime.h>

//@ requires d != NULL ** \pointer_length(d) == 16;
//@ requires (\forall* int i; 0 <= i && i < 16; Perm(d[i], write));
void test(/*@ device @*/ /*@unique<1>*/ unsigned char* d) {
  cudaMemset(d, 0, 16 * sizeof(unsigned char));
}
"""

  vercors should fail withCode "assertFailed:false" using silicon in "cudaMemset of structs to another value" cuda
"""
#include <cuda_runtime.h>

struct Inner { unsigned char r; int c; };
struct Pair { int a; int b; struct Inner in; };

//@ requires d != NULL ** \pointer_length(d) == 16;
//@ requires (\forall* int i; 0 <= i && i < 16; Perm(d[i], write));
void test(/*@ device @*/ struct Pair* d) {
  if (cudaMemset(d, 1, 16 * sizeof(struct Pair)) == cudaSuccess) {
    //@ assert d[3].a == 0 && d[4].b == 0 && d[5].in.c == 0;
  }
}
"""

  // The status of the runtime is unknown, so the check of the error is reachable
  vercors should verify using silicon in "cudaMemset to zero and checking for errors" cuda
"""
#include <cuda_runtime.h>
#include <stdio.h>
#include <stdlib.h>
#include <assert.h>

int main() {
  int* d;
  int* h = (int*) malloc(16 * sizeof(int));
  if (h == NULL) return 1;
  if (cudaMalloc((void**)&d, 16 * sizeof(int)) != cudaSuccess) return 1;
  cudaMemset(d, 0, 16 * sizeof(int));
  cudaError_t err = cudaGetLastError();
  if (err != cudaSuccess) {
    printf("error: %s\n", cudaGetErrorString(err));
    return 1;
  }
  if (cudaMemcpy(h, d, 16 * sizeof(int), cudaMemcpyDeviceToHost) != cudaSuccess) return 1;
  assert(h[3] == 0);
  cudaFree(d);
  free(h);
  return 0;
}
"""

  vercors should verify using silicon in "min and max in a kernel" cuda
"""
#include <cuda_runtime.h>
/*@
  kernel_dim 1;
  context blockDim.x == 32 && gridDim.x == 1;
  context_everywhere a != NULL && \pointer_length(a) == 32;
  context Perm({:a[threadIdx.x]:}, write);
  ensures 0 <= {:a[threadIdx.x]:} && a[threadIdx.x] <= 10;
@*/
__global__ void clamp(int* a) {
  unsigned int i = threadIdx.x;
  a[i] = min(a[i], 10);
  a[i] = max(a[i], 0);
}
"""

  // A global constant is its value, and needs no permission
  vercors should verify using silicon in "Global constant used in a kernel" cuda
"""
#include <cuda_runtime.h>
const int N = 64;
/*@
  kernel_dim 1;
  context blockDim.x == 64 && gridDim.x == 1;
  context_everywhere a != NULL && \pointer_length(a) == 64;
  context Perm({:a[threadIdx.x]:}, write);
  ensures {:a[threadIdx.x]:} == N;
@*/
__global__ void k(int* a) {
  if (threadIdx.x < N) a[threadIdx.x] = N;
}
"""

  // Ownership by a condition on the thread cannot be triggered; this used to
  // crash in Viper
  vercors should error withCode "triggerMissesThread" in "Kernel quantifier whose trigger misses the thread" cuda
"""
#include <cuda_runtime.h>
// vercors-only: valid CUDA; the specification cannot be triggered
/*@
  extract_body
  kernel_dim 1;
  context blockDim.x == 32 && gridDim.x == 2;
  context_everywhere a != NULL && \pointer_length(a) == 256;
  context (\forall* int i; 0 <= i && i < 256 && i % 64 == \gtid; Perm({:a[i]:}, write));
@*/
__global__ void scale(float* a) {
  /*@
    loop_invariant \gtid <= i && i % 64 == \gtid;
    loop_invariant (\forall* int j; 0 <= j && j < 256 && j % 64 == \gtid; Perm({:a[j]:}, write));
  @*/
  for (int i = blockIdx.x * blockDim.x + threadIdx.x; i < 256; i += blockDim.x * gridDim.x) {
    a[i] = 2 * a[i];
  }
}
"""

  // A barrier contract that does not use the thread variables is scaled over
  // all threads: 256 threads may each get 1\256 of s[0], but not 1\2
  vercors should verify using silicon in "Barrier permission scaled over all threads in 2D" cuda
"""
#include <cuda.h>
/*@
  extract_body
  kernel_dim 2;
  context blockDim.x == 16 && blockDim.y == 16 && gridDim.x == 1 && gridDim.y == 1;
  requires threadIdx.x == 0 && threadIdx.y == 0 ==> Perm(s[0], write);
@*/
__global__ void k() {
  __shared__ int s[1];
  /*@
    requires threadIdx.x == 0 && threadIdx.y == 0 ==> Perm(s[0], write);
    ensures Perm(s[0], 1\256);
  @*/
  __syncthreads();
}
"""

  vercors should fail withCode "inconsistent:perm,kernelBarrierUnsatisfiable" using silicon in "Barrier permission too large once scaled over all threads in 2D" cuda
"""
#include <cuda.h>
/*@
  extract_body
  kernel_dim 2;
  context blockDim.x == 16 && blockDim.y == 16 && gridDim.x == 1 && gridDim.y == 1;
  requires threadIdx.x == 0 && threadIdx.y == 0 ==> Perm(s[0], write);
@*/
__global__ void k() {
  __shared__ int s[1];
  /*@
    requires threadIdx.x == 0 && threadIdx.y == 0 ==> Perm(s[0], write);
    ensures Perm(s[0], 1\2);
  @*/
  __syncthreads();
}
"""

  // Other preprocessor directives used to be taken for line markers
  vercors should verify using silicon in "Loop with pragma unroll" cuda
"""
#include <cuda.h>

/*@
  kernel_dim 1;
  context blockDim.x == 32 && gridDim.x == 1;
  context_everywhere a != NULL && \pointer_length(a) == 32;
  context Perm({:a[threadIdx.x]:}, write);
  ensures {:a[threadIdx.x]:} == 4;
@*/
__global__ void fill(int* a) {
  int s = 0;
  //@ loop_invariant 0 <= i && i <= 4 && s == i;
  #pragma unroll
  for (int i = 0; i < 4; i++) {
    s = s + 1;
  }
  a[threadIdx.x] = s;
}
"""

  vercors should fail withCode "assertFailed:false" using silicon in "Atomic then block is not dropped" cuda
"""
#include <cuda.h>

/*@
  kernel_dim 1;
  context blockDim.x == 32;
  context gridDim.x == 1;
  context_everywhere out != NULL && \pointer_length(out) == 1;
  kernel_invariant Perm(out[0], write);
@*/
__global__ void count(int* out) {
  atomicAdd(out, 1) /*@ then { assert false; } @*/;
}
"""

  vercors should fail withCode "assertFailed:false" using silicon in "Atomic with block is not dropped" cuda
"""
#include <cuda.h>

/*@
  kernel_dim 1;
  context blockDim.x == 32;
  context gridDim.x == 1;
  context_everywhere out != NULL && \pointer_length(out) == 1;
  kernel_invariant Perm(out[0], write);
@*/
__global__ void count(int* out) {
  /*@ with { assert false; } @*/ atomicAdd(out, 1);
}
"""

  // The barrier check used to only consider dynamic shared memory.
  // (A barrier with only some fences exists in OpenCL; CUDA's __syncthreads fences everything.)
  vercors should error withCode "redistributingBarrier" in "Redistributing static shared memory needs a local fence" opencl
"""
// vercors-only: valid OpenCL; VerCors rejects the barrier specification
/*@
  extract_body
  kernel_dim 1;
  context get_local_size(0) == 32;

  context in != NULL && out != NULL;
  context \pointer_length(in) == 1;
  context \pointer_length(out) == n;
  context get_local_size(0) * get_num_groups(0) >= n;
  context Perm(in[0], write \ (get_local_size(0) * get_num_groups(0)));
  context \gtid<n ==> Perm({:out[\gtid]:}, write);

  requires \ltid == 0 ==> Perm(s[0], write);

  ensures \gtid<n ==> {:out[\gtid]:} == \old(out[\gtid]) + in[0];
@*/
__kernel void blur_x(/*@unique<1>*/ global int* in, global int* out, int n) {
  local int s[1];
  int tid = get_global_id(0);
  if(get_local_id(0) == 0) {
    s[get_local_id(0)] = in[0];
  }

  /*@
    context Perm(in[0], write \ (get_local_size(0) * get_num_groups(0)));
    context \gtid<n ==> Perm({:out[\gtid]:}, write);
    context \gtid<n ==> \old(out[\gtid]) == {:out[\gtid]:};

    requires \ltid == 0 ==> Perm(s[0], write);
    requires \ltid == 0 ==> s[0] == in[0];

    ensures Perm(s[0], write \ get_local_size(0));

    ensures s[0] == in[0];
  @*/
  barrier(CLK_GLOBAL_MEM_FENCE);

  if(tid < n) {
    out[tid] += s[0];
  }
}
"""

  // The third launch argument (dynamic shared memory in bytes) used to be unsupported,
  // so kernels with dynamic shared memory could not be launched.
  vercors should verify using silicon in "Kernel launch passes dynamic shared memory size" cuda
"""
#include <cuda.h>

/*@
  extract_body
  kernel_dim 1;
  context blockDim.x == 32;
  context gridDim.x == 1;
  requires \shared_mem_size(s) == 32;
  requires Perm(s[\ltid], write);
@*/
__global__ void fill() {
  extern __shared__ int s[];
  s[threadIdx.x] = 1;
}

void host() {
  fill<<<1, 32, 32 * sizeof(int)>>>();
}
"""

  vercors should fail withCode "preFailed:false" using silicon in "Kernel launch without shared memory size gives zero dynamic shared memory" cuda
"""
#include <cuda.h>

/*@
  extract_body
  kernel_dim 1;
  context blockDim.x == 32;
  context gridDim.x == 1;
  requires \shared_mem_size(s) == 32;
  requires Perm(s[\ltid], write);
@*/
__global__ void fill() {
  extern __shared__ int s[];
  s[threadIdx.x] = 1;
}

void host() {
  fill<<<1, 32>>>();
}
"""

  // An empty argument list used to be a parse error.
  vercors should verify using silicon in "Kernel launch without arguments" cuda
"""
#include <cuda.h>

/*@
  extract_body
  kernel_dim 1;
  context blockDim.x == 32;
  context gridDim.x == 1;
@*/
__global__ void nothing() {
}

void host() {
  nothing<<<1, 32>>>();
}
"""

  // OpenCL builtins do not exist in CUDA.
  vercors should error withCode "noSuchName" in "OpenCL builtins are not available in CUDA" cuda
"""
// vercors-only: the OpenCL builtin is only used in the specification
#include <cuda.h>

/*@
  extract_body
  kernel_dim 1;
  context get_local_size(0) == 32;
@*/
__global__ void k(int* a) {
}
"""

  // kernel_dim: every kernel states how many dimensions it uses.
  vercors should error withCode "missingKernelDim" in "Kernel without kernel_dim" cuda
"""
// vercors-only: valid CUDA; VerCors requires kernel_dim
#include <cuda.h>

/*@
  extract_body
  context blockDim.x == 32 && gridDim.x == 1;
@*/
__global__ void k(int* a) {
}
"""

  vercors should error withCode "kernelDimExceeded" in "Kernel uses a dimension beyond its kernel_dim" cuda
"""
// vercors-only: valid CUDA; VerCors rejects the specification
#include <cuda.h>

/*@
  extract_body
  kernel_dim 1;
  context blockDim.x == 32 && gridDim.x == 1;
@*/
__global__ void k(int* a) {
  int y = threadIdx.y;
}
"""

  vercors should error withCode "wrongKernelDim" in "Kernel dimension must be 1, 2 or 3" cuda
"""
// vercors-only: valid CUDA; VerCors rejects the specification
#include <cuda.h>

/*@
  extract_body
  kernel_dim 4;
  context blockDim.x == 32 && gridDim.x == 1;
@*/
__global__ void k(int* a) {
}
"""

  vercors should error withCode "kernelDimOnNonKernel" in "kernel_dim on a function that is not a kernel" c
"""
/*@
  kernel_dim 1;
@*/
void f(int* a) {
}
"""

  vercors should error withCode "kernelDimExceeded" in "Kernel with kernel_dim 1 may not mention the unused dimensions" cuda
"""
#include <cuda.h>
// vercors-only: valid CUDA; VerCors rejects the specification

/*@
  extract_body
  kernel_dim 1;
  context blockDim.x == 32 && blockDim.y == 1;
  context gridDim.x == 1;
  context a != NULL && \pointer_length(a) == 32;
  context Perm({:a[threadIdx.x]:}, write);
  ensures a[threadIdx.x] == threadIdx.x;
@*/
__global__ void k(int* a) {
  a[threadIdx.x] = threadIdx.x;
}
"""

  vercors should verify using silicon in "Two-dimensional kernel" cuda
"""
#include <cuda.h>

/*@
  extract_body
  kernel_dim 2;
  context blockDim.x == 4 && blockDim.y == 4 && gridDim.x == 1;
  context a != NULL && \pointer_length(a) == 16;
  context Perm({:a[threadIdx.y * 4 + threadIdx.x]:}, write);
  ensures {:a[threadIdx.y * 4 + threadIdx.x]:} == threadIdx.x + threadIdx.y;
@*/
__global__ void k(int* a) {
  a[threadIdx.y * 4 + threadIdx.x] = threadIdx.x + threadIdx.y;
}
"""

  vercors should verify using silicon in "Kernel with a too high kernel_dim still verifies (with a warning)" cuda
"""
#include <cuda.h>

/*@
  extract_body
  kernel_dim 2;
  context blockDim.x == 32 && gridDim.x == 1;
@*/
__global__ void k() {
  int x = threadIdx.x;
}
"""

  vercors should fail withCode "preFailed:false" using silicon in "Launching a kernel_dim 1 kernel with a two-dimensional block fails" cuda
"""
#include <cuda.h>

/*@
  kernel_dim 1;
  context blockDim.x == 32 && gridDim.x == 1;
@*/
__global__ void k() {
}

void host() {
  dim3 block;
  block.x = 32;
  block.y = 2;
  block.z = 1;
  k<<<1, block>>>();
}
"""

  vercors should verify using silicon in "Kernel launch with a dim3 block" cuda
"""
#include <cuda.h>

/*@
  kernel_dim 1;
  context blockDim.x == 32 && gridDim.x == 1;
@*/
__global__ void k() {
}

void host() {
  dim3 block;
  block.x = 32;
  block.y = 1;
  block.z = 1;
  k<<<1, block>>>();
}
"""

  // Host side: cudaMalloc, cudaMemcpy, cudaFree
  vercors should verify using silicon example "concepts/gpgpu/vector_add_host.cu"

  vercors should fail withCode "assertFailed:false" using silicon in "Wrong assertion about the result copied back from the device" cuda
"""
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
  //@ assert h_c[5] == h_a[5] + h_b[6];
  cudaFree(d_a);
  cudaFree(d_b);
  cudaFree(d_c);
  free(h_a);
  free(h_b);
  free(h_c);
}
"""

  // A size in bytes: n / sizeof(float) whole elements, which may be negative
  vercors should fail withCode "mallocNegativeSize" using silicon in "cudaMalloc with a size in bytes that may be negative" cuda
"""
#include <cuda_runtime.h>

void host(int n) {
  float* d;
  cudaMalloc(&d, n);
}
"""

  vercors should verify using silicon in "Two-dimensional launch with dim3 constructors" cuda
"""
#include <cuda_runtime.h>

/*@
  kernel_dim 2;
  context blockDim.x == 16 && blockDim.y == 16 && gridDim.x == 2 && gridDim.y == 2;
@*/
__global__ void k() {
  int i = threadIdx.x + threadIdx.y;
}

void host() {
  dim3 grid(2, 2);
  dim3 block(16, 16);
  k<<<grid, block>>>();
}
"""

  vercors should fail withCode "preFailed:false" using silicon in "Launch with a grid that does not match the kernel contract" cuda
"""
#include <cuda_runtime.h>

/*@
  kernel_dim 2;
  context blockDim.x == 16 && blockDim.y == 16 && gridDim.x == 2 && gridDim.y == 2;
@*/
__global__ void k() {
  int i = threadIdx.x + threadIdx.y;
}

void host() {
  dim3 grid(2, 3);
  dim3 block(16, 16);
  k<<<grid, block>>>();
}
"""

  // https://github.com/utwente-fmt/vercors/issues/852
  // vercors should verify using silicon example "concepts/gpgpu/GPGPU-Example-updates.cu"
  // https://github.com/utwente-fmt/vercors/issues/856
  // Atomics return the old value; the memory they update is in the kernel
  // invariant
  vercors should verify using silicon in "Atomic add that uses the old value" cuda
"""
#include <cuda_runtime.h>

/*@
  kernel_dim 1;
  context blockDim.x == 32 && gridDim.x == 1;
  context_everywhere count != NULL && \pointer_length(count) == 1;
  kernel_invariant Perm(count[0], write) ** count[0] >= 0;
@*/
__global__ void ticket(int* count) {
  int old = atomicAdd(count, 1);
  //@ assert old >= 0;
}
"""

  vercors should verify using silicon in "atomicMax, atomicMin, atomicExch and atomicCAS" cuda
"""
#include <cuda_runtime.h>

/*@
  kernel_dim 1;
  context blockDim.x == 32 && gridDim.x == 1;
  context_everywhere m != NULL && \pointer_length(m) == 4;
  kernel_invariant (\forall* int i; 0 <= i && i < 4; Perm(m[i], write));
  kernel_invariant (\forall int i; 0 <= i && i < 4; m[i] >= 0);
@*/
__global__ void k(int* m) {
  int a = atomicMax(&m[0], (int) threadIdx.x);
  int b = atomicMin(&m[1], (int) threadIdx.x);
  int c = atomicExch(&m[2], 7);
  int d = atomicCAS(&m[3], 0, 1);
  //@ assert a >= 0 && b >= 0 && c >= 0 && d >= 0;
}
"""

  vercors should fail withCode "notMaintained:false" using silicon in "atomicSub that breaks the kernel invariant" cuda
"""
#include <cuda_runtime.h>

/*@
  kernel_dim 1;
  context blockDim.x == 32 && gridDim.x == 1;
  context_everywhere count != NULL && \pointer_length(count) == 1;
  kernel_invariant Perm(count[0], write) ** count[0] >= 0;
@*/
__global__ void k(int* count) {
  atomicSub(count, 1);
}
"""

  // An extracted kernel body (extract_body) can use the kernel invariant in
  // its atomics. The invariant only knows from context_everywhere that count
  // is not NULL.
  vercors should verify using silicon in "Atomic in a kernel with extract_body" cuda
"""
#include <cuda_runtime.h>

/*@
  extract_body
  kernel_dim 1;
  context blockDim.x == 32 && gridDim.x == 2;
  context_everywhere count != NULL && \pointer_length(count) == 1;
  kernel_invariant Perm(count[0], write) ** count[0] >= 0;
@*/
__global__ void k(/*@unique<1>*/ int* count) {
  int old = atomicAdd(count, 1);
  //@ assert old >= 0;
}
"""

  vercors should fail withCode "notMaintained:false" using silicon in "atomicSub that breaks the kernel invariant, with extract_body" cuda
"""
#include <cuda_runtime.h>

/*@
  extract_body
  kernel_dim 1;
  context blockDim.x == 32 && gridDim.x == 1;
  context_everywhere count != NULL && \pointer_length(count) == 1;
  kernel_invariant Perm(count[0], write) ** count[0] >= 0;
@*/
__global__ void k(int* count) {
  atomicSub(count, 1);
}
"""

  // CUDA runtime calls may fail by default: a program checks them, or states
  // cuda_assume_...() in its contract
  vercors should fail withCode "preFailed:false" using silicon in "A cudaMalloc whose status is not checked may have failed" cuda
"""
// vercors-only: nvcc needs helper_cuda.h from cuda-samples/Common; on a GPU the calls succeed
#include <helper_cuda.h>

/*@
  kernel_dim 1;
  context_everywhere a != NULL && \pointer_length(a) == 32;
  context blockDim.x == 32 && gridDim.x == 1;
  context Perm({:a[\gtid]:}, write);
  ensures {:a[\gtid]:} == 1;
@*/
__global__ void k(int* a) { a[threadIdx.x] = 1; }

//@ requires cuda_assume_launch_succeeds();
//@ exits \exit_status == 1;
int main() {
  int h[32];
  int* d;
  cudaMalloc(&d, 32 * sizeof(int));
  k<<<1, 32>>>(d);
  checkCudaErrors(cudaMemcpy(h, d, 32 * sizeof(int), cudaMemcpyDeviceToHost));
  //@ assert h[0] == 1;
  cudaFree(d);
  return 0;
}
"""

  // On a GPU, cudaMemcpy returns cudaSuccess after a launch that failed: only
  // cudaGetLastError reports it
  vercors should fail withCode "assertFailed:false" using silicon in "A checked cudaMemcpy does not check the launch before it" cuda
"""
// vercors-only: nvcc needs helper_cuda.h from cuda-samples/Common; on a GPU the launch succeeds
#include <helper_cuda.h>

/*@
  kernel_dim 1;
  context_everywhere a != NULL && \pointer_length(a) == 32;
  context blockDim.x == 32 && gridDim.x == 1;
  context Perm({:a[\gtid]:}, write);
  ensures {:a[\gtid]:} == 1;
@*/
__global__ void k(int* a) { a[threadIdx.x] = 1; }

//@ exits \exit_status == 1;
int main() {
  int h[32];
  int* d;
  checkCudaErrors(cudaMalloc(&d, 32 * sizeof(int)));
  k<<<1, 32>>>(d);
  checkCudaErrors(cudaMemcpy(h, d, 32 * sizeof(int), cudaMemcpyDeviceToHost));
  //@ assert h[0] == 1;
  cudaFree(d);
  return 0;
}
"""

  vercors should verify using silicon in "After checked cudaMalloc, launch and cudaMemcpy, all of them succeeded" cuda
"""
// vercors-only: nvcc needs helper_cuda.h from cuda-samples/Common
#include <helper_cuda.h>

/*@
  kernel_dim 1;
  context_everywhere a != NULL && \pointer_length(a) == 32;
  context blockDim.x == 32 && gridDim.x == 1;
  context Perm({:a[\gtid]:}, write);
  ensures {:a[\gtid]:} == 1;
@*/
__global__ void k(int* a) { a[threadIdx.x] = 1; }

//@ exits \exit_status == 1;
int main() {
  int h[32];
  int* d;
  checkCudaErrors(cudaMalloc(&d, 32 * sizeof(int)));
  k<<<1, 32>>>(d);
  getLastCudaError("k");
  checkCudaErrors(cudaMemcpy(h, d, 32 * sizeof(int), cudaMemcpyDeviceToHost));
  //@ assert h[0] == 1;
  cudaFree(d);
  return 0;
}
"""

  vercors should verify using silicon in "cudaMalloc under cuda_assume_alloc_succeeds" cuda
"""
// vercors-only: nvcc needs helper_cuda.h from cuda-samples/Common
#include <helper_cuda.h>

/*@
  kernel_dim 1;
  context_everywhere a != NULL && \pointer_length(a) == 32;
  context blockDim.x == 32 && gridDim.x == 1;
  context Perm({:a[\gtid]:}, write);
  ensures {:a[\gtid]:} == 1;
@*/
__global__ void k(int* a) { a[threadIdx.x] = 1; }

//@ requires cuda_assume_alloc_succeeds();
//@ exits \exit_status == 1;
int main() {
  int h[32];
  int* d;
  cudaMalloc(&d, 32 * sizeof(int));
  k<<<1, 32>>>(d);
  getLastCudaError("launch");
  checkCudaErrors(cudaMemcpy(h, d, 32 * sizeof(int), cudaMemcpyDeviceToHost));
  //@ assert h[0] == 1;
  cudaFree(d);
  return 0;
}
"""

  vercors should fail withCode "assertFailed:false" using silicon in "A launch and a copy whose status is not checked may have failed" cuda
"""
// vercors-only: nvcc needs helper_cuda.h from cuda-samples/Common; on a GPU the calls succeed
#include <helper_cuda.h>

/*@
  kernel_dim 1;
  context_everywhere a != NULL && \pointer_length(a) == 32;
  context blockDim.x == 32 && gridDim.x == 1;
  context Perm({:a[\gtid]:}, write);
  ensures {:a[\gtid]:} == 1;
@*/
__global__ void k(int* a) { a[threadIdx.x] = 1; }

//@ exits \exit_status == 1;
int main() {
  int h[32];
  int* d;
  checkCudaErrors(cudaMalloc(&d, 32 * sizeof(int)));
  k<<<1, 32>>>(d);
  cudaMemcpy(h, d, 32 * sizeof(int), cudaMemcpyDeviceToHost);
  //@ assert h[0] == 1;
  cudaFree(d);
  return 0;
}
"""

  vercors should fail withCode "assertFailed:false" using silicon in "getLastCudaError checks the launch but not the copy after it" cuda
"""
// vercors-only: nvcc needs helper_cuda.h from cuda-samples/Common; on a GPU the calls succeed
#include <helper_cuda.h>

/*@
  kernel_dim 1;
  context_everywhere a != NULL && \pointer_length(a) == 32;
  context blockDim.x == 32 && gridDim.x == 1;
  context Perm({:a[\gtid]:}, write);
  ensures {:a[\gtid]:} == 1;
@*/
__global__ void k(int* a) { a[threadIdx.x] = 1; }

//@ exits \exit_status == 1;
int main() {
  int h[32];
  int* d;
  checkCudaErrors(cudaMalloc(&d, 32 * sizeof(int)));
  k<<<1, 32>>>(d);
  getLastCudaError("k");
  cudaMemcpy(h, d, 32 * sizeof(int), cudaMemcpyDeviceToHost);
  //@ assert h[0] == 1;
  cudaFree(d);
  return 0;
}
"""

  vercors should verify using silicon in "Launch and copy under cuda_assume_launch_succeeds and cuda_assume_copies_succeed" cuda
"""
// vercors-only: nvcc needs helper_cuda.h from cuda-samples/Common
#include <helper_cuda.h>

/*@
  kernel_dim 1;
  context_everywhere a != NULL && \pointer_length(a) == 32;
  context blockDim.x == 32 && gridDim.x == 1;
  context Perm({:a[\gtid]:}, write);
  ensures {:a[\gtid]:} == 1;
@*/
__global__ void k(int* a) { a[threadIdx.x] = 1; }

//@ requires cuda_assume_launch_succeeds() && cuda_assume_copies_succeed();
//@ exits \exit_status == 1;
int main() {
  int h[32];
  int* d;
  checkCudaErrors(cudaMalloc(&d, 32 * sizeof(int)));
  k<<<1, 32>>>(d);
  cudaMemcpy(h, d, 32 * sizeof(int), cudaMemcpyDeviceToHost);
  //@ assert h[0] == 1;
  cudaFree(d);
  return 0;
}
"""

  vercors should fail withCode "assertFailed:false" using silicon in "There may be no GPU" cuda
"""
// vercors-only: on a machine with a GPU this runs fine
#include <cuda_runtime.h>

int main() {
  int n;
  cudaGetDeviceCount(&n);
  //@ assert n >= 1;
  return 0;
}
"""

  vercors should verify using silicon in "There is a GPU under cuda_assume_gpu_present" cuda
"""
#include <cuda_runtime.h>

//@ requires cuda_assume_gpu_present();
int main() {
  int n;
  cudaGetDeviceCount(&n);
  //@ assert n >= 1;
  return 0;
}
"""

  vercors should error withCode "divergentBarrier" in "Barrier in a branch on the thread" cuda
"""
// vercors-only: nvcc accepts a divergent barrier (it hangs or misbehaves at run time)
#include <cuda_runtime.h>
/*@
  kernel_dim 1;
  context blockDim.x == 32 && gridDim.x == 1;
@*/
__global__ void k() {
  if (threadIdx.x < 16) {
    __syncthreads();
  }
}
"""

  vercors should error withCode "divergentBarrier" in "Barrier in a loop whose bound depends on the thread" cuda
"""
// vercors-only: nvcc accepts a divergent barrier (it hangs or misbehaves at run time)
#include <cuda_runtime.h>
/*@
  kernel_dim 1;
  context blockDim.x == 32 && gridDim.x == 1;
@*/
__global__ void k() {
  int t = threadIdx.x;
  int m = t % 2;
  while (m < 4) {
    __syncthreads();
    m = m + 1;
  }
}
"""

  vercors should error withCode "divergentBarrier" in "Barrier after a return that only some threads take" cuda
"""
// vercors-only: nvcc accepts a divergent barrier (it hangs or misbehaves at run time)
#include <cuda_runtime.h>
/*@
  kernel_dim 1;
  context blockDim.x == 32 && gridDim.x == 1;
@*/
__global__ void k() {
  if (threadIdx.x >= 16) {
    return;
  }
  __syncthreads();
}
"""

  vercors should error withCode "divergentBarrier" in "Barrier in a loop that some threads leave early" cuda
"""
// vercors-only: nvcc accepts a divergent barrier (it hangs or misbehaves at run time)
#include <cuda_runtime.h>
/*@
  kernel_dim 1;
  context blockDim.x == 32 && gridDim.x == 1;
@*/
__global__ void k() {
  //@ loop_invariant 0 <= i && i <= 4;
  for (int i = 0; i < 4; i++) {
    if (threadIdx.x == 3) {
      break;
    }
    __syncthreads();
  }
}
"""

  vercors should verify using silicon in "Barrier under a condition on memory that no thread writes" cuda
"""
#include <cuda_runtime.h>
/*@
  kernel_dim 1;
  context blockDim.x == 32 && gridDim.x == 1;
  context_everywhere n != NULL && \pointer_length(n) == 1;
  context Perm(n[0], 1\(2 * blockDim.x));
@*/
__global__ void k(int* n) {
  if (n[0] > 0) {
    __syncthreads();
  }
}
"""

  vercors should fail withCode "barrierConditionWritable" using silicon in "Barrier under a condition on memory that a thread may write" cuda
"""
// vercors-only: nvcc accepts it
#include <cuda_runtime.h>
/*@
  kernel_dim 1;
  context blockDim.x == 32 && gridDim.x == 1;
  context_everywhere n != NULL && \pointer_length(n) == 32;
  context Perm(n[threadIdx.x], write);
@*/
__global__ void k(int* n) {
  if (n[0] > 0) {
    __syncthreads();
  }
}
"""

  vercors should error withCode "divergentBarrier" in "Barrier under a condition on memory at an index that depends on the thread" cuda
"""
// vercors-only: nvcc accepts a divergent barrier (it hangs or misbehaves at run time)
#include <cuda_runtime.h>
/*@
  kernel_dim 1;
  context blockDim.x == 32 && gridDim.x == 1;
  context_everywhere n != NULL && \pointer_length(n) == 32;
  context Perm(n[threadIdx.x], write);
@*/
__global__ void k(int* n) {
  if (n[threadIdx.x] > 0) {
    __syncthreads();
  }
}
"""

  vercors should verify using silicon in "Barriers under conditions that are the same for all threads of a block" cuda
"""
#include <cuda_runtime.h>
/*@
  kernel_dim 1;
  context blockDim.x == 32 && gridDim.x == 2;
@*/
__global__ void k(int n) {
  int half = blockDim.x / 2;
  if (blockIdx.x == 0 && n > half) {
    __syncthreads();
  }
  for (int s = half; s > 0; s = s / 2) {
    __syncthreads();
  }
}
"""

  // Launch limits (from the compute capability), warp vote masks and the
  // device memory of cudaMalloc
  vercors should error withCode "launchLimitExceeded" in "More threads per block than any GPU allows" cuda
"""
// vercors-only: nvcc accepts it; the launch fails at run time
#include <cuda_runtime.h>
/*@
  kernel_dim 1;
  context blockDim.x == 2048 && gridDim.x == 2;
  context_everywhere a != NULL && \pointer_length(a) == 4096;
  context Perm({:a[\gtid]:}, write);
@*/
__global__ void k(int* a) {
  a[blockIdx.x * blockDim.x + threadIdx.x] = 1;
}
int main() {
  int* d;
  cudaMalloc(&d, 4096 * sizeof(int));
  k<<<2, 2048>>>(d); // 2048 threads per block: more than the maximum of 1024
  cudaFree(d);
  return 0;
}
"""

  vercors should error withCode "launchLimitExceeded" in "More static shared memory than any GPU allows" cuda
"""
// vercors-only: the compiler rejects it only for some devices
#include <cuda_runtime.h>
/*@
  kernel_dim 1;
  context blockDim.x == 32 && gridDim.x == 1;
  requires Perm({:s[threadIdx.x]:}, write);
@*/
__global__ void k() {
  __shared__ float s[1000000];
  s[threadIdx.x] = 1;
}
"""

  vercors should verify using silicon in "A launch within the limits" cuda
"""
// vercors-only: nvcc needs helper_cuda.h from cuda-samples/Common
#include <helper_cuda.h>
/*@
  kernel_dim 1;
  context blockDim.x == 1024 && gridDim.x == 4;
  context_everywhere a != NULL && \pointer_length(a) == 4096;
  context Perm({:a[\gtid]:}, write);
  requires Perm({:s[threadIdx.x]:}, write);
@*/
__global__ void k(int* a) {
  __shared__ float s[1024];
  s[threadIdx.x] = 1;
  a[blockIdx.x * blockDim.x + threadIdx.x] = 1;
}
//@ requires cuda_assume_launch_succeeds();
//@ exits \exit_status == 1;
int main() {
  int* d;
  checkCudaErrors(cudaMalloc(&d, 4096 * sizeof(int)));
  k<<<4, 1024>>>(d);
  cudaFree(d);
  return 0;
}
"""

  vercors should fail withCode "preFailed:false" using silicon in "A launch with more dynamic shared memory than allowed without an opt-in" cuda
"""
// vercors-only: nvcc accepts it; the launch fails at run time
#include <cuda_runtime.h>
/*@
  kernel_dim 1;
  context blockDim.x == 32 && gridDim.x == 1;
  context \shared_mem_size(s) == n;
  requires n > 0;
@*/
__global__ void k(int n) {
  extern __shared__ float s[];
}
//@ requires cuda_assume_launch_succeeds();
int main() {
  // 64 KB of dynamic shared memory: more than 48 KB without an opt-in
  k<<<1, 32, 16384 * sizeof(float)>>>(16384);
  return 0;
}
"""

  vercors should fail withCode "preFailed:false" using silicon in "A launch with more dynamic shared memory than allowed without an opt-in, for int" cuda
"""
// vercors-only: nvcc accepts it; the launch fails at run time
#include <cuda_runtime.h>
/*@
  kernel_dim 1;
  context blockDim.x == 32 && gridDim.x == 1;
  context \shared_mem_size(s) == n;
  requires n > 0;
@*/
__global__ void k(int n) {
  extern __shared__ int s[];
}
//@ requires cuda_assume_launch_succeeds();
int main() {
  // 64 KB of dynamic shared memory: more than 48 KB without an opt-in
  k<<<1, 32, 16384 * sizeof(int)>>>(16384);
  return 0;
}
"""

  vercors should error withCode "launchLimitExceeded" in "More static shared memory than any GPU allows, for int" cuda
"""
// vercors-only: the compiler rejects it only for some devices
#include <cuda_runtime.h>
/*@
  kernel_dim 1;
  context blockDim.x == 32 && gridDim.x == 1;
  requires Perm({:s[threadIdx.x]:}, write);
@*/
__global__ void k() {
  __shared__ int s[1000000];
  s[threadIdx.x] = 1;
}
"""

  // This crashed
  vercors should fail withCode "preFailed:false" using silicon in "A launch with a negative amount of shared memory" cuda
"""
// vercors-only: nvcc accepts it; the launch fails at run time
#include <cuda_runtime.h>
/*@
  kernel_dim 1;
  requires blockDim.x == 32 && gridDim.x == 1;
@*/
__global__ void k(int n) {
  extern __shared__ int s[];
}
//@ requires cuda_assume_launch_succeeds();
int main() {
  k<<<1, 32, -4 * sizeof(int)>>>(1);
  return 0;
}
"""

  vercors should fail withCode "preFailed:false" using silicon in "A warp vote by a thread that is not in the mask" cuda
"""
// vercors-only: nvcc accepts it (undefined behaviour)
#include <cuda_runtime.h>
/*@
  kernel_dim 1;
  context blockDim.x == 32 && gridDim.x == 1;
@*/
__global__ void k() {
  // lanes 16..31 call the vote with a mask of lanes 0..15
  unsigned int r = __any_sync(0x0000ffff, 1);
}
"""

  vercors should error withCode "divergentBarrier" in "A warp vote with the full mask that only some threads reach" cuda
"""
// vercors-only: nvcc accepts a divergent warp vote (undefined behaviour)
#include <cuda_runtime.h>
/*@
  kernel_dim 1;
  context blockDim.x == 32 && gridDim.x == 1;
@*/
__global__ void k() {
  if (threadIdx.x < 16) {
    unsigned int r = __all_sync(0xffffffff, 1);
  }
}
"""

  vercors should verify using silicon in "A warp vote with a partial mask in a branch" cuda
"""
#include <cuda_runtime.h>
/*@
  kernel_dim 1;
  context blockDim.x == 32 && gridDim.x == 1;
@*/
__global__ void k() {
  if (threadIdx.x < 16) {
    unsigned int r = __any_sync(0x0000ffff, 1);
  }
  unsigned int all = __all_sync(0xffffffff, 1);
}
"""

  vercors should verify using silicon in "Allocations from cuda_device_memory, all freed again" cuda
"""
// vercors-only: given {reserved = true} is VerCors ghost code only
#include <cuda_runtime.h>
//@ requires cuda_device_memory(1024);
//@ ensures cuda_device_memory(1024);
int main() {
  int* d;
  int* e;
  //@ ghost cuda_device_memory_split(512, 512);
  cudaMalloc(&d, 128 * sizeof(int)) /*@ given {reserved = true} @*/;
  cudaMalloc(&e, 128 * sizeof(int)) /*@ given {reserved = true} @*/;
  cudaFree(d);
  cudaFree(e);
  //@ ghost cuda_device_memory_merge(512, 512);
  return 0;
}
"""

  vercors should fail withCode "preFailed:perm" using silicon in "Allocations from cuda_device_memory, one not freed" cuda
"""
// vercors-only: the leak is only in the specification
#include <cuda_runtime.h>
//@ requires cuda_device_memory(1024);
//@ ensures cuda_device_memory(1024);
int main() {
  int* d;
  int* e;
  //@ ghost cuda_device_memory_split(512, 512);
  cudaMalloc(&d, 128 * sizeof(int)) /*@ given {reserved = true} @*/;
  cudaMalloc(&e, 128 * sizeof(int)) /*@ given {reserved = true} @*/;
  cudaFree(d);

  //@ ghost cuda_device_memory_merge(512, 512);
  return 0;
}
"""

  vercors should fail withCode "preFailed:perm" using silicon in "An allocation of more than the cuda_device_memory there is" cuda
"""
// vercors-only: the shortage is only in the specification
#include <cuda_runtime.h>
//@ requires cuda_device_memory(256);
//@ ensures true;
int main() {
  int* d;
  int* e;

  cudaMalloc(&d, 128 * sizeof(int)) /*@ given {reserved = true} @*/;
  cudaMalloc(&e, 128 * sizeof(int)) /*@ given {reserved = true} @*/;
  cudaFree(d);
  cudaFree(e);

  return 0;
}
"""

  vercors should error withCode "wrongMemoryKind" in "cudaMemcpy with the wrong kind in a variable" cuda
"""
// vercors-only: nvcc accepts it; the copy fails at run time
#include <cuda_runtime.h>
#include <stdlib.h>
int main() {
  int* h = (int*) malloc(32 * sizeof(int));
  //@ assume h != NULL;
  int* d;
  cudaMalloc(&d, 32 * sizeof(int));
  int kind = cudaMemcpyDeviceToHost; // wrong direction, through a variable
  cudaMemcpy(d, h, 32 * sizeof(int), kind);

  cudaFree(d);
  free(h);
  return 0;
}
"""

  vercors should error withCode "deviceMemoryOnHost" in "Host code writes device memory that a function returned" cuda
"""
// vercors-only: nvcc accepts it; the write crashes at run time
#include <cuda_runtime.h>
//@ ensures \result != NULL ** \pointer_length(\result) == 32 ** (\forall* int i; 0 <= i && i < 32; Perm(\result[i], write));
int* alloc() {
  int* d;
  cudaMalloc(&d, 32 * sizeof(int));
  return d;
}
int main() {
  int* p = alloc();
  p[0] = 1; // host writes device memory
  return 0;
}
"""

  vercors should verify using silicon in "Device memory allocated in one function and freed in another" cuda
"""
// vercors-only: given {reserved = true} is VerCors ghost code only
#include <cuda_runtime.h>
//@ requires cuda_device_memory(512);
//@ ensures \result != NULL ** \pointer_block_length(\result) == 128 ** \pointer_block_offset(\result) == 0;
//@ ensures (\forall* int i; 0 <= i && i < 128; Perm(\result[i], write));
int* alloc() {
  int* d;
  cudaMalloc(&d, 128 * sizeof(int)) /*@ given {reserved = true} @*/;
  return d;
}
//@ requires p != NULL ** \pointer_block_length(p) == 128 ** \pointer_block_offset(p) == 0;
//@ requires (\forall* int i; 0 <= i && i < 128; Perm(p[i], write));
//@ ensures cuda_device_memory(512);
void release(/*@ device @*/ int* p) {
  cudaFree(p);
}
//@ requires cuda_device_memory(512);
//@ ensures cuda_device_memory(512);
int main() {
  int* d = alloc();
  release(d);
  return 0;
}
"""

  vercors should fail withCode "postFailed:perm" using silicon in "Device memory allocated in a function and never freed" cuda
"""
// vercors-only: the leak is only in the specification
#include <cuda_runtime.h>
//@ requires cuda_device_memory(512);
//@ ensures \result != NULL ** \pointer_block_length(\result) == 128 ** \pointer_block_offset(\result) == 0;
//@ ensures (\forall* int i; 0 <= i && i < 128; Perm(\result[i], write));
int* alloc() {
  int* d;
  cudaMalloc(&d, 128 * sizeof(int)) /*@ given {reserved = true} @*/;
  return d;
}
//@ requires p != NULL ** \pointer_block_length(p) == 128 ** \pointer_block_offset(p) == 0;
//@ requires (\forall* int i; 0 <= i && i < 128; Perm(p[i], write));
//@ ensures cuda_device_memory(512);
void release(/*@ device @*/ int* p) {
  cudaFree(p);
}
//@ requires cuda_device_memory(512);
//@ ensures cuda_device_memory(512);
int main() {
  int* d = alloc();

  return 0;
}
"""

  // Relaxed atomics need fences; launches are asynchronous
  vercors should error withCode "atomicNeedsFence" in "An atomic that hands other memory between threads without a fence" cuda
"""
// vercors-only: nvcc accepts it; the data may not be visible yet
#include <cuda_runtime.h>
// Thread 0 of every block writes data and then raises a flag with an atomic;
// the flag in the kernel invariant hands the permission to data along.
/*@
  kernel_dim 1;
  context blockDim.x == 32 && gridDim.x == 2;
  context_everywhere flag != NULL && \pointer_length(flag) == 1;
  context_everywhere data != NULL && \pointer_length(data) == 1;
  kernel_invariant Perm(flag[0], write) ** Perm(data[0], 1\2);
@*/
__global__ void k(int* flag, int* data) {
  if (threadIdx.x == 0) {
    atomicAdd(flag, 1);
  }
}
"""

  vercors should verify using silicon in "An atomic that hands other memory between threads with fences around it" cuda
"""
#include <cuda_runtime.h>
// Thread 0 of every block writes data and then raises a flag with an atomic;
// the flag in the kernel invariant hands the permission to data along.
/*@
  kernel_dim 1;
  context blockDim.x == 32 && gridDim.x == 2;
  context_everywhere flag != NULL && \pointer_length(flag) == 1;
  context_everywhere data != NULL && \pointer_length(data) == 1;
  kernel_invariant Perm(flag[0], write) ** Perm(data[0], 1\2);
@*/
__global__ void k(int* flag, int* data) {
  if (threadIdx.x == 0) {
    __threadfence();
    atomicAdd(flag, 1);
    __threadfence();
  }
}
"""

  vercors should fail withCode "ptrPerm" using silicon in "The host reads mapped memory before the kernel has finished" cuda
"""
// vercors-only: nvcc accepts it; the kernel may not have run yet
#include <cuda_runtime.h>
/*@
  kernel_dim 1;
  context_everywhere a != NULL && \pointer_length(a) == 32;
  context blockDim.x == 32 && gridDim.x == 1;
  context Perm({:a[\gtid]:}, write);
  ensures {:a[\gtid]:} == 1;
@*/
__global__ void k(int* a) { a[threadIdx.x] = 1; }
//@ requires cuda_assume_alloc_succeeds() && cuda_assume_mapped_memory() && cuda_assume_launch_succeeds();
int main() {
  int* h;
  int* d;
  cudaSetDeviceFlags(cudaDeviceMapHost);
  cudaHostAlloc((void**)&h, 32 * sizeof(int), cudaHostAllocMapped);
  cudaHostGetDevicePointer((void**)&d, (void*)h, 0);
  k<<<1, 32>>>(d);
  // no cudaDeviceSynchronize: on a GPU the kernel may not have run yet
  //@ assert h[0] == 1;
  cudaFreeHost(h);
  return 0;
}
"""

  vercors should verify using silicon in "The host reads mapped memory after cudaDeviceSynchronize" cuda
"""
#include <cuda_runtime.h>
/*@
  kernel_dim 1;
  context_everywhere a != NULL && \pointer_length(a) == 32;
  context blockDim.x == 32 && gridDim.x == 1;
  context Perm({:a[\gtid]:}, write);
  ensures {:a[\gtid]:} == 1;
@*/
__global__ void k(int* a) { a[threadIdx.x] = 1; }
//@ requires cuda_assume_alloc_succeeds() && cuda_assume_mapped_memory() && cuda_assume_launch_succeeds() && cuda_assume_streams_succeed();
int main() {
  int* h;
  int* d;
  cudaSetDeviceFlags(cudaDeviceMapHost);
  cudaHostAlloc((void**)&h, 32 * sizeof(int), cudaHostAllocMapped);
  cudaHostGetDevicePointer((void**)&d, (void*)h, 0);
  k<<<1, 32>>>(d);
  cudaDeviceSynchronize();
  //@ assert h[0] == 1;
  cudaFreeHost(h);
  return 0;
}
"""

  // The arguments of printf must match its format
  vercors should error withCode "printfFormat" in "printf with a missing argument" cuda
"""
// vercors-only: nvcc only warns
#include <cuda_runtime.h>
#include <stdio.h>
int main() {
  int x = 3;
  printf("%d %d\n", x);
  return 0;
}
"""

  vercors should error withCode "printfFormat" in "printf with too few arguments for a string conversion" cuda
"""
// vercors-only: nvcc only warns
#include <cuda_runtime.h>
#include <stdio.h>
int main() {
  int x = 3;
  printf("%s %d\n", x); // wrong format and missing argument
  return 0;
}
"""

  vercors should verify using silicon in "printf and fprintf whose arguments match the format" cuda
"""
#include <cuda_runtime.h>
#include <stdio.h>
int main() {
  int x = 3;
  float f = 1.5;
  const char* s = "hi";
  printf("%d %5.2f %s %% %x\n", x, f, s, x);
  fprintf(stderr, "%u\n", x);
  /*@unique<1>*/ float g[2];
  g[1] = 2.5;
  printf("%f\n", g[1]);
  return 0;
}
"""

  vercors should error withCode "gpuAtomicOutsideKernel" in "Atomic outside a kernel" cuda
"""
// vercors-only: nvcc accepts an atomic in a device function
#include <cuda_runtime.h>

//@ context p != NULL ** Perm(p[0], write);
__device__ void inc(int* p) {
  atomicAdd(p, 1);
}
"""

  // cuda-samples (cpp/0_Introduction), with annotations
  vercors should verify using silicon example "concepts/cuda-samples/vectorAdd_kernel.cu"
  vercors should verify using silicon flags("--no-infer-heap-context-into-frame", "--no-dead-code-check") example "concepts/cuda-samples/vectorAdd_nvrtc.cu"
  vercors should verify using silicon flags("--no-infer-heap-context-into-frame", "--no-dead-code-check") example "concepts/cuda-samples/vectorAddDrv.cu"
  vercors should verify using silicon flags("--no-infer-heap-context-into-frame", "--no-dead-code-check") example "concepts/cuda-samples/simpleDrvRuntime.cu"
  vercors should verify using silicon example "concepts/cuda-samples/simplePrintf.cu"
  vercors should verify using silicon example "concepts/cuda-samples/vectorAdd.cu"
  vercors should verify using silicon example "concepts/cuda-samples/simpleVoteIntrinsics.cu"
  // The non-atomic kernels race, as the sample intends (and so does the
  // first, non-atomic read in cas_atomic)
  vercors should fail withCode "ptrPerm" using silicon example "concepts/cuda-samples/simpleAtomicIntrinsics.cu"
  vercors should verify using silicon example "concepts/cuda-samples/asyncAPI.cu"
  vercors should verify using silicon example "concepts/cuda-samples/simpleZeroCopy.cu"
  vercors should verify using silicon example "concepts/cuda-samples/simpleMPI.cu"
  vercors should verify using silicon example "concepts/cuda-samples/clock.cu"
  vercors should verify using silicon example "concepts/cuda-samples/simpleStreams.cu"
  vercors should verify using silicon flags("--no-infer-heap-context-into-frame", "--no-dead-code-check") example "concepts/cuda-samples/simpleStreams_multi.cu"
  vercors should verify using silicon flags("--opaque-bitwise-operators", "--no-dead-code-check") example "concepts/cuda-samples/systemWideAtomics.cu"
  vercors should verify using silicon example "concepts/cuda-samples/streamOrderedAllocation.cu"
  vercors should verify using silicon flags("--no-infer-heap-context-into-frame", "--no-dead-code-check") example "concepts/cuda-samples/StreamPriorities.cu"
  vercors should fail withCode "preFailed:perm" using silicon flags("--no-infer-heap-context-into-frame", "--no-dead-code-check") example "concepts/cuda-samples/StreamPriorities_race.cu"
  vercors should verify using silicon example "concepts/cuda-samples/BlackScholes_kernel.cu"
  vercors should verify using silicon flags("--no-infer-heap-context-into-frame", "--no-dead-code-check") example "concepts/cuda-samples/BlackScholes.cu"
  vercors should verify using silicon flags("--no-infer-heap-context-into-frame", "--no-dead-code-check") example "concepts/cuda-samples/binomialOptions.cu"
  vercors should verify using silicon example "concepts/cuda-samples/transpose_kernels.cu"
  vercors should verify using silicon flags("--no-infer-heap-context-into-frame", "--no-dead-code-check") example "concepts/cuda-samples/transpose_diagonal.cu"
  vercors should verify using silicon flags("--no-infer-heap-context-into-frame", "--no-dead-code-check") example "concepts/cuda-samples/transpose.cu"
  vercors should verify using silicon flags("--opaque-bitwise-operators", "--no-infer-heap-context-into-frame", "--no-dead-code-check") example "concepts/cuda-samples/fastWalshTransform_shared.cu"
  vercors should verify using silicon flags("--opaque-bitwise-operators", "--no-infer-heap-context-into-frame", "--no-dead-code-check") example "concepts/cuda-samples/fastWalshTransform_global.cu"
  vercors should verify using silicon flags("--opaque-bitwise-operators", "--no-infer-heap-context-into-frame", "--no-dead-code-check") example "concepts/cuda-samples/fastWalshTransform.cu"
  vercors should verify using silicon flags("--opaque-bitwise-operators") example "concepts/cuda-samples/sortingNetworks_bitonicSortShared.cu"
  vercors should verify using silicon flags("--opaque-bitwise-operators") example "concepts/cuda-samples/sortingNetworks_bitonicSortShared1.cu"
  vercors should verify using silicon flags("--opaque-bitwise-operators") example "concepts/cuda-samples/sortingNetworks_bitonicMergeShared.cu"
  vercors should verify using silicon flags("--opaque-bitwise-operators") example "concepts/cuda-samples/sortingNetworks_bitonicMergeGlobal.cu"
  vercors should verify using silicon flags("--opaque-bitwise-operators") example "concepts/cuda-samples/sortingNetworks_oddEvenMergeGlobal.cu"
  vercors should verify using silicon flags("--opaque-bitwise-operators", "--no-infer-heap-context-into-frame", "--no-dead-code-check", "--backend-option", "--checkTimeout=100") example "concepts/cuda-samples/sortingNetworks_oddEvenMergeSortShared.cu"
  vercors should verify using silicon flags("--opaque-bitwise-operators", "--no-infer-heap-context-into-frame", "--no-dead-code-check") example "concepts/cuda-samples/sortingNetworks.cu"
  vercors should verify using silicon flags("--opaque-bitwise-operators", "--no-infer-heap-context-into-frame", "--no-dead-code-check") example "concepts/cuda-samples/simpleAttributes.cu"
  vercors should fail withCode "ptrPerm" using silicon flags("--opaque-bitwise-operators") example "concepts/cuda-samples/simpleAttributes_race.cu"
  vercors should verify using silicon example "concepts/cuda-samples/dxtc_colorSums.cu"
  vercors should verify using silicon flags("--no-infer-heap-context-into-frame", "--no-dead-code-check") example "concepts/cuda-samples/eigenvalues_host.cu"
  vercors should verify using silicon flags("--no-infer-heap-context-into-frame", "--no-dead-code-check") example "concepts/cuda-samples/threadFenceReduction_multipass.cu"
  vercors should fail withCode "ptrBlock" using silicon flags("--no-infer-heap-context-into-frame", "--no-dead-code-check") example "concepts/cuda-samples/threadFenceReduction_shared.cu"
  vercors should fail withCode "assignFieldFailed" using silicon flags("--no-infer-heap-context-into-frame", "--no-dead-code-check") example "concepts/cuda-samples/threadFenceReduction_inplace.cu"
  vercors should verify using silicon flags("--opaque-bitwise-operators", "--no-infer-heap-context-into-frame", "--no-dead-code-check") example "concepts/cuda-samples/dxtc_errors.cu"
  vercors should verify using silicon flags("--opaque-bitwise-operators", "--no-infer-heap-context-into-frame", "--no-dead-code-check") example "concepts/cuda-samples/dxtc_load.cu"
  vercors should fail withCode "perm" using silicon example "concepts/cuda-samples/dxtc_colorSums_race.cu"
  vercors should verify using silicon flags("--no-infer-heap-context-into-frame", "--no-dead-code-check") example "concepts/cuda-samples/dxtc_host.cu"
  // The memory is too small for an image whose width is not a multiple of 4
  vercors should fail withCode "preFailed:false" using silicon flags("--no-infer-heap-context-into-frame", "--no-dead-code-check") example "concepts/cuda-samples/dxtc_host_size.cu"
  vercors should verify using silicon flags("--no-infer-heap-context-into-frame") example "concepts/cuda-samples/interval_kernel.cu"
  vercors should verify using silicon flags("--no-infer-heap-context-into-frame", "--no-dead-code-check") example "concepts/cuda-samples/interval.cu"
  vercors should verify using silicon flags("--no-infer-heap-context-into-frame", "--no-dead-code-check") example "concepts/cuda-samples/fp16ScalarProduct_intrinsics.cu"
  vercors should verify using silicon flags("--no-infer-heap-context-into-frame", "--no-dead-code-check") example "concepts/cuda-samples/fp16ScalarProduct_native.cu"
  vercors should verify using silicon flags("--no-infer-heap-context-into-frame", "--no-dead-code-check") example "concepts/cuda-samples/fp16ScalarProduct.cu"
  vercors should verify using silicon flags("--no-infer-heap-context-into-frame", "--no-dead-code-check") example "concepts/cuda-samples/globalToShmem_fixed.cu"
  vercors should verify using silicon flags("--no-infer-heap-context-into-frame", "--no-dead-code-check") example "concepts/cuda-samples/globalToShmemAsyncCopy.cu"
  vercors should fail withCode "ptrBlock" using silicon flags("--no-infer-heap-context-into-frame", "--no-dead-code-check") example "concepts/cuda-samples/globalToShmem_index.cu"
  vercors should fail withCode "preFailed:perm" using silicon flags("--no-infer-heap-context-into-frame", "--no-dead-code-check") example "concepts/cuda-samples/globalToShmem_pipeline_original.cu"
  vercors should fail withCode "preFailed:perm" using silicon flags("--no-infer-heap-context-into-frame", "--no-dead-code-check") example "concepts/cuda-samples/globalToShmem_pipeline_four.cu"
  vercors should verify using silicon flags("--no-infer-heap-context-into-frame", "--no-dead-code-check", "--backend-option", "--checkTimeout=100") example "concepts/cuda-samples/globalToShmem_pipeline.cu"
  vercors should verify using silicon flags("--opaque-bitwise-operators", "--no-infer-heap-context-into-frame", "--no-dead-code-check", "--backend-option", "--moreJoins=1") example "concepts/cuda-samples/dwtHaar1D_kernels.cu"
  vercors should verify using silicon flags("--no-infer-heap-context-into-frame", "--no-dead-code-check", "--opaque-bitwise-operators") example "concepts/cuda-samples/dwtHaar1D.cu"
  vercors should verify using silicon example "concepts/cuda-samples/SobolQRNG_kernel.cu"
  vercors should verify using silicon flags("--opaque-bitwise-operators", "--no-infer-heap-context-into-frame", "--no-dead-code-check") example "concepts/cuda-samples/SobolQRNG_directions.cu"
  vercors should verify using silicon flags("--no-infer-heap-context-into-frame", "--no-dead-code-check") example "concepts/cuda-samples/SobolQRNG.cu"
  vercors should verify using silicon flags("--no-dead-code-check", "--no-infer-heap-context-into-frame") example "concepts/cuda-samples/FDTD3d_kernel.cu"
  vercors should verify using silicon flags("--no-infer-heap-context-into-frame", "--no-dead-code-check") example "concepts/cuda-samples/FDTD3d.cu"
  vercors should verify using silicon flags("--no-infer-heap-context-into-frame", "--no-dead-code-check") example "concepts/cuda-samples/convolutionSeparable.cu"
  vercors should verify using silicon flags("--no-infer-heap-context-into-frame", "--no-dead-code-check") example "concepts/cuda-samples/UnifiedMemoryPerf.cu"
  vercors should verify using silicon example "concepts/cuda-samples/LargeKernelParameter.cu"
  vercors should verify using silicon flags("--no-infer-heap-context-into-frame", "--no-dead-code-check") example "concepts/cuda-samples/scalarProd.cu"
  vercors should verify using silicon example "concepts/cuda-samples/scan_kernels.cu"
  vercors should verify using silicon flags("--no-infer-heap-context-into-frame", "--no-dead-code-check", "--opaque-bitwise-operators") example "concepts/cuda-samples/scan.cu"
  vercors should verify using silicon example "concepts/cuda-samples/mergeHistogram_kernels.cu"
  vercors should verify using silicon flags("--no-infer-heap-context-into-frame", "--no-dead-code-check") example "concepts/cuda-samples/histogram.cu"
  vercors should verify using silicon flags("--no-dead-code-check", "--backend-option", "--moreJoins=1") example "concepts/cuda-samples/simpleMultiCopy.cu"
  // The host uses the buffers before it waits for the event
  vercors should fail withCode "preFailed:perm" using silicon flags("--no-dead-code-check", "--backend-option", "--moreJoins=1") example "concepts/cuda-samples/simpleMultiCopy_race.cu"
  vercors should verify using silicon flags("--no-infer-heap-context-into-frame", "--no-dead-code-check", "--backend-option", "--moreJoins=1", "--backend-option", "--checkTimeout=100") example "concepts/cuda-samples/simpleMultiCopy_cycle.cu"
  vercors should fail withCode "preFailed:perm" using silicon flags("--no-infer-heap-context-into-frame", "--no-dead-code-check") example "concepts/cuda-samples/simpleMultiCopy_cycle_race.cu"
  vercors should verify using silicon flags("--no-infer-heap-context-into-frame", "--no-dead-code-check", "--backend-option", "--checkTimeout=100") example "concepts/cuda-samples/simpleMultiCopy_streams.cu"
  vercors should verify using silicon example "concepts/cuda-samples/saxpy_kernels.cu"
  vercors should verify using silicon flags("--no-infer-heap-context-into-frame", "--no-dead-code-check") example "concepts/cuda-samples/cudaCompressibleMemory.cu"
  vercors should verify using silicon example "concepts/cuda-samples/alignedTypes_kernel.cu"
  vercors should verify using silicon flags("--opaque-bitwise-operators", "--no-infer-heap-context-into-frame", "--no-dead-code-check") example "concepts/cuda-samples/alignedTypes.cu"
  vercors should verify using silicon flags("--no-infer-heap-context-into-frame", "--no-dead-code-check") example "concepts/cuda-samples/quasirandomGenerator.cu"
  // The errors of copies and synchronisations are assumed not to happen
  vercors should verify using silicon flags("--no-dead-code-check") example "concepts/cuda-samples/sharedCtx.cu"
  vercors should verify using silicon flags("--no-dead-code-check") example "concepts/cuda-samples/simpleCallback.cu"
  // findCudaDevice never returns -1
  vercors should verify using silicon flags("--no-dead-code-check") example "concepts/cuda-samples/inlinePTX.cu"

  // Typedefs, reference parameters, (void), >>=, and &= on booleans
  vercors should verify using silicon in "C++ features of the CUDA samples" cuda
"""
// vercors-only: the function unnamed is not defined
#include <cuda_runtime.h>
typedef unsigned int uint;
typedef struct { int a; int b; } pair_t;
using real = float;
//@ context Perm(x, write) ** Perm(y, write);
//@ ensures x == \old(y) && y == \old(x);
__host__ __device__ inline void swap(int &x, int &y) { int t = x; x = y; y = t; }
int count(void) { return 3; }
//@ requires Perm(p.a, write);
int first(pair_t p) { return p.a; }
int unnamed(int, float);
int main() {
  int a = 1, b = 2;
  swap(a, b);
  //@ assert a == 2 && b == 1;
  volatile uint u = 5;
  u >>= 1;
  real r = 1.0f;
  bool ok = true;
  ok &= (a == 2);
  //@ assert ok;
  pair_t p;
  p.a = 7;
  unnamed(a, r);
  return first(p);
}
"""

  vercors should verify using silicon in "Unsigned without int in C++" cuda
"""
#include <cuda_runtime.h>
//@ requires b != 0;
//@ ensures \result == a / b;
unsigned div(unsigned a, unsigned b) { unsigned q = a / b; return q; }
"""

  vercors should verify using silicon in "Bitwise complement in C++" cuda
"""
#include <cuda_runtime.h>
//@ ensures \result == 4;
int masked() { int x = 6; return x & ~3; }
"""

  vercors should fail withCode "postFailed:false" using silicon in "Bitwise complement in C++ (wrong)" cuda
"""
#include <cuda_runtime.h>
//@ ensures \result == 6;
int masked() { int x = 6; return x & ~3; }
"""

  vercors should fail withCode "postFailed:false" using silicon in "A reference parameter changes the argument" cuda
"""
#include <cuda_runtime.h>
//@ context Perm(x, write);
//@ ensures x == \old(x);
void inc(int &x) { x = x + 1; }
"""

  vercors should verify using silicon in "Constant memory that the host copies to" cuda
"""
#include <cuda_runtime.h>
#include <assert.h>
__constant__ int c[4];
/*@
  extract_body
  kernel_dim 1;
  context blockDim.x == 32;
  context_everywhere out != NULL && \pointer_length(out) == 32 * gridDim.x;
  context (\forall* int k; 0 <= k && k < 4; Perm({:c[k]:}, read));
  context Perm({:out[\gtid]:}, write);
  ensures {:out[\gtid]:} == c[3];
@*/
__global__ void use(/*@unique<1>*/ int *out) {
  out[blockIdx.x * blockDim.x + threadIdx.x] = c[3];
}
//@ requires cuda_assume_launch_succeeds() && cuda_assume_alloc_succeeds() && cuda_assume_copies_succeed() && cuda_assume_streams_succeed();
int main() {
  /*@unique<1>*/ int *d;
  int h[4];
  int r[320];
  cudaMalloc(&d, 320 * sizeof(int));
  h[3] = 5;
  cudaMemcpyToSymbol(c, h, 4 * sizeof(int));
  use<<<10, 32>>>(d);
  cudaMemcpy(r, d, 320 * sizeof(int), cudaMemcpyDeviceToHost);
  assert(r[7] == 5);
  return 0;
}
"""

  vercors should verify using silicon in "Constant memory is 0 at the start" cuda
"""
#include <cuda_runtime.h>
#include <assert.h>
__constant__ int c[4];
/*@
  extract_body
  kernel_dim 1;
  context blockDim.x == 32;
  context_everywhere out != NULL && \pointer_length(out) == 32 * gridDim.x;
  context (\forall* int k; 0 <= k && k < 4; Perm({:c[k]:}, read));
  context Perm({:out[\gtid]:}, write);
  ensures {:out[\gtid]:} == c[3];
@*/
__global__ void use(/*@unique<1>*/ int *out) {
  out[blockIdx.x * blockDim.x + threadIdx.x] = c[3];
}
//@ requires cuda_assume_launch_succeeds() && cuda_assume_alloc_succeeds() && cuda_assume_copies_succeed() && cuda_assume_streams_succeed();
int main() {
  /*@unique<1>*/ int *d;
  int h[4];
  int r[320];
  cudaMalloc(&d, 320 * sizeof(int));
  h[3] = 5;
  use<<<10, 32>>>(d);
  cudaMemcpy(r, d, 320 * sizeof(int), cudaMemcpyDeviceToHost);
  assert(r[7] == 0);
  return 0;
}
"""

  vercors should fail withCode "preFailed:false" using silicon in "Constant memory without the copy" cuda
"""
#include <cuda_runtime.h>
#include <assert.h>
__constant__ int c[4];
/*@
  extract_body
  kernel_dim 1;
  context blockDim.x == 32;
  context_everywhere out != NULL && \pointer_length(out) == 32 * gridDim.x;
  context (\forall* int k; 0 <= k && k < 4; Perm({:c[k]:}, read));
  context Perm({:out[\gtid]:}, write);
  ensures {:out[\gtid]:} == c[3];
@*/
__global__ void use(/*@unique<1>*/ int *out) {
  out[blockIdx.x * blockDim.x + threadIdx.x] = c[3];
}
//@ requires cuda_assume_launch_succeeds() && cuda_assume_alloc_succeeds() && cuda_assume_copies_succeed() && cuda_assume_streams_succeed();
int main() {
  /*@unique<1>*/ int *d;
  int h[4];
  int r[320];
  cudaMalloc(&d, 320 * sizeof(int));
  h[3] = 5;
  use<<<10, 32>>>(d);
  cudaMemcpy(r, d, 320 * sizeof(int), cudaMemcpyDeviceToHost);
  assert(r[7] == 5);
  return 0;
}
"""

  vercors should fail withCode "ptrPerm" using silicon in "Constant memory needs read permission" cuda
"""
#include <cuda_runtime.h>
#include <assert.h>
__constant__ int c[4];
/*@
  extract_body
  kernel_dim 1;
  context blockDim.x == 32;
  context_everywhere out != NULL && \pointer_length(out) == 32 * gridDim.x;
  
  context Perm({:out[\gtid]:}, write);
  ensures {:out[\gtid]:} == c[3];
@*/
__global__ void use(/*@unique<1>*/ int *out) {
  out[blockIdx.x * blockDim.x + threadIdx.x] = c[3];
}
"""

  vercors should fail withCode "preFailed:false" using silicon in "A copy that is longer than the constant memory" cuda
"""
#include <cuda_runtime.h>
#include <assert.h>
__constant__ int c[4];
/*@
  extract_body
  kernel_dim 1;
  context blockDim.x == 32;
  context_everywhere out != NULL && \pointer_length(out) == 32 * gridDim.x;
  context (\forall* int k; 0 <= k && k < 4; Perm({:c[k]:}, read));
  context Perm({:out[\gtid]:}, write);
  ensures {:out[\gtid]:} == c[3];
@*/
__global__ void use(/*@unique<1>*/ int *out) {
  out[blockIdx.x * blockDim.x + threadIdx.x] = c[3];
}
//@ requires cuda_assume_launch_succeeds() && cuda_assume_alloc_succeeds() && cuda_assume_copies_succeed() && cuda_assume_streams_succeed();
int main() {
  /*@unique<1>*/ int *d;
  int h[4];
  int r[320];
  cudaMalloc(&d, 320 * sizeof(int));
  h[3] = 5;
  int big[8];
  cudaMemcpyToSymbol(c, big, 8 * sizeof(int));
  return 0;
}
"""

  vercors should verify using silicon in "A number in constant memory" cuda
"""
#include <cuda_runtime.h>
#include <assert.h>
__constant__ int c;
/*@
  extract_body
  kernel_dim 1;
  context blockDim.x == 32;
  context_everywhere out != NULL && \pointer_length(out) == 32 * gridDim.x;
  context Perm(c, read);
  context Perm({:out[\gtid]:}, write);
  ensures {:out[\gtid]:} == c;
@*/
__global__ void use(/*@unique<1>*/ int *out) {
  out[blockIdx.x * blockDim.x + threadIdx.x] = c;
}
//@ requires cuda_assume_launch_succeeds() && cuda_assume_alloc_succeeds() && cuda_assume_copies_succeed() && cuda_assume_streams_succeed();
int main() {
  /*@unique<1>*/ int *d;
  int h[4];
  int r[320];
  cudaMalloc(&d, 320 * sizeof(int));
  h[3] = 5;
  int x = 5;
  cudaMemcpyToSymbol(c, &x, sizeof(int));
  use<<<10, 32>>>(d);
  cudaMemcpy(r, d, 320 * sizeof(int), cudaMemcpyDeviceToHost);
  assert(r[7] == 5);
  return 0;
}
"""

  vercors should verify using silicon in "A table in constant memory needs no permission" cuda
"""
#include <cuda_runtime.h>
#include <assert.h>
__constant__ int c[4] = {9, 0, 6, 5};
static __constant__ const int n = 3;
/*@
  extract_body
  kernel_dim 1;
  context blockDim.x == 32;
  context_everywhere out != NULL && \pointer_length(out) == 32 * gridDim.x;
  
  context Perm({:out[\gtid]:}, write);
  ensures {:out[\gtid]:} == 5;
@*/
__global__ void use(/*@unique<1>*/ int *out) {
  out[blockIdx.x * blockDim.x + threadIdx.x] = c[n];
}
//@ requires cuda_assume_launch_succeeds() && cuda_assume_alloc_succeeds() && cuda_assume_copies_succeed() && cuda_assume_streams_succeed();
int main() {
  /*@unique<1>*/ int *d;
  int h[4];
  int r[320];
  cudaMalloc(&d, 320 * sizeof(int));
  h[3] = 5;
  use<<<10, 32>>>(d);
  cudaMemcpy(r, d, 320 * sizeof(int), cudaMemcpyDeviceToHost);
  assert(r[7] == 5);
  return 0;
}
"""

  vercors should fail withCode "ptrBlock" using silicon in "An index outside a table in constant memory" cuda
"""
#include <cuda_runtime.h>
#include <assert.h>
__constant__ int c[4] = {9, 0, 6, 5};
/*@
  extract_body
  kernel_dim 1;
  context blockDim.x == 32;
  context_everywhere out != NULL && \pointer_length(out) == 32 * gridDim.x;
  
  context Perm({:out[\gtid]:}, write);
  ensures {:out[\gtid]:} == 5;
@*/
__global__ void use(/*@unique<1>*/ int *out) {
  out[blockIdx.x * blockDim.x + threadIdx.x] = c[threadIdx.x];
}
"""

  vercors should error withCode "constantMemoryAssigned" in "A kernel that writes constant memory" cuda
"""
// vercors-only: nvcc only gives a warning
#include <cuda_runtime.h>
#include <assert.h>
__constant__ int c[4];
/*@
  extract_body
  kernel_dim 1;
  context blockDim.x == 32;
  context_everywhere out != NULL && \pointer_length(out) == 32 * gridDim.x;
  context (\forall* int k; 0 <= k && k < 4; Perm({:c[k]:}, read));
  context Perm({:out[\gtid]:}, write);
  ensures {:out[\gtid]:} == c[3];
@*/
__global__ void use(/*@unique<1>*/ int *out) {
  c[0] = 1; out[blockIdx.x * blockDim.x + threadIdx.x] = c[3];
}
"""

  vercors should error withCode "deviceMemoryOnHost" in "The host reads constant memory" cuda
"""
// vercors-only: nvcc only gives a warning
#include <cuda_runtime.h>
#include <assert.h>
__constant__ int c[4];
/*@
  extract_body
  kernel_dim 1;
  context blockDim.x == 32;
  context_everywhere out != NULL && \pointer_length(out) == 32 * gridDim.x;
  context (\forall* int k; 0 <= k && k < 4; Perm({:c[k]:}, read));
  context Perm({:out[\gtid]:}, write);
  ensures {:out[\gtid]:} == c[3];
@*/
__global__ void use(/*@unique<1>*/ int *out) {
  out[blockIdx.x * blockDim.x + threadIdx.x] = c[3];
}
//@ requires cuda_assume_launch_succeeds() && cuda_assume_alloc_succeeds() && cuda_assume_copies_succeed() && cuda_assume_streams_succeed();
int main() {
  /*@unique<1>*/ int *d;
  int h[4];
  int r[320];
  cudaMalloc(&d, 320 * sizeof(int));
  h[3] = 5;
  int x = c[1];
  return 0;
}
"""

  vercors should verify using silicon in "An array of structs is copied to a kernel and back" cuda
"""
#include <cuda_runtime.h>
#include <assert.h>
struct particle { float pos; int id; };
/*@
  extract_body
  kernel_dim 1;
  context blockDim.x == 32;
  context_everywhere d != NULL && \pointer_length(d) == 32 * gridDim.x;
  context Perm({:d[\gtid].pos:}, write) ** Perm({:d[\gtid].id:}, 1\2);
  ensures {:d[\gtid].pos:} == d[\gtid].id;
@*/
__global__ void move(particle *d) {
  int i = blockIdx.x * blockDim.x + threadIdx.x;
  d[i].pos = d[i].id;
}
//@ requires cuda_assume_launch_succeeds();
int main() {
  particle *d;
  particle h[64];
  h[5].id = 7;
  if (cudaMalloc(&d, 64 * sizeof(particle)) != cudaSuccess) return 1;
  if (cudaMemcpy(d, h, 64 * sizeof(particle), cudaMemcpyHostToDevice) != cudaSuccess) return 1;
  move<<<2, 32>>>(d);
  if (cudaMemcpy(h, d, 64 * sizeof(particle), cudaMemcpyDeviceToHost) != cudaSuccess) return 1;
  assert(h[5].pos == 7);
  assert(h[5].id == 7);
  cudaFree(d);
  return 0;
}
"""

  vercors should fail withCode "preFailed:false" using silicon flags("--no-dead-code-check") in "A copy of an array of structs keeps the other field" cuda
"""
#include <cuda_runtime.h>
#include <assert.h>
struct particle { float pos; int id; };
/*@
  extract_body
  kernel_dim 1;
  context blockDim.x == 32;
  context_everywhere d != NULL && \pointer_length(d) == 32 * gridDim.x;
  context Perm({:d[\gtid].pos:}, write) ** Perm({:d[\gtid].id:}, 1\2);
  ensures {:d[\gtid].pos:} == d[\gtid].id;
@*/
__global__ void move(particle *d) {
  int i = blockIdx.x * blockDim.x + threadIdx.x;
  d[i].pos = d[i].id;
}
//@ requires cuda_assume_launch_succeeds();
int main() {
  particle *d;
  particle h[64];
  h[5].id = 7;
  if (cudaMalloc(&d, 64 * sizeof(particle)) != cudaSuccess) return 1;
  if (cudaMemcpy(d, h, 64 * sizeof(particle), cudaMemcpyHostToDevice) != cudaSuccess) return 1;
  move<<<2, 32>>>(d);
  if (cudaMemcpy(h, d, 64 * sizeof(particle), cudaMemcpyDeviceToHost) != cudaSuccess) return 1;
  assert(h[5].pos == 7);
  assert(h[5].id == 8);
  cudaFree(d);
  return 0;
}
"""

  vercors should fail withCode "perm" using silicon in "A kernel reads a field of a struct without permission" cuda
"""
#include <cuda_runtime.h>
#include <assert.h>
struct particle { float pos; int id; };
/*@
  extract_body
  kernel_dim 1;
  context blockDim.x == 32;
  context_everywhere d != NULL && \pointer_length(d) == 32 * gridDim.x;
  context Perm({:d[\gtid].pos:}, write);
  ensures {:d[\gtid].pos:} == d[\gtid].id;
@*/
__global__ void move(particle *d) {
  int i = blockIdx.x * blockDim.x + threadIdx.x;
  d[i].pos = d[i].id;
}
//@ requires cuda_assume_launch_succeeds();
int main() {
  particle *d;
  particle h[64];
  h[5].id = 7;
  if (cudaMalloc(&d, 64 * sizeof(particle)) != cudaSuccess) return 1;
  if (cudaMemcpy(d, h, 64 * sizeof(particle), cudaMemcpyHostToDevice) != cudaSuccess) return 1;
  move<<<2, 32>>>(d);
  if (cudaMemcpy(h, d, 64 * sizeof(particle), cudaMemcpyDeviceToHost) != cudaSuccess) return 1;
  assert(h[5].pos == 7);
  assert(h[5].id == 7);
  cudaFree(d);
  return 0;
}
"""

  vercors should verify using silicon in "An array of nested structs, with unique numbers" cuda
"""
#include <cuda_runtime.h>
#include <assert.h>
struct vec { float x; float y; };
struct body { vec pos; vec vel; float mass; };
/*@
  extract_body
  kernel_dim 1;
  context blockDim.x == 32;
  context_everywhere d != NULL && \pointer_length(d) == 32 * gridDim.x;
  context Perm({:d[\gtid].pos.x:}, write) ** Perm({:d[\gtid].vel.x:}, 1\2);
  ensures {:d[\gtid].pos.x:} == \old(d[\gtid].pos.x) + d[\gtid].vel.x;
@*/
__global__ void step(/*@unique<1>*/ body *d) {
  int i = blockIdx.x * blockDim.x + threadIdx.x;
  d[i].pos.x += d[i].vel.x;
}
//@ requires cuda_assume_launch_succeeds();
int main() {
  /*@unique<1>*/ body *d;
  /*@unique<2>*/ body h[64];
  h[5].pos.x = 1; h[5].vel.x = 2; h[5].mass = 9;
  if (cudaMalloc(&d, 64 * sizeof(body)) != cudaSuccess) return 1;
  if (cudaMemcpy(d, h, 64 * sizeof(body), cudaMemcpyHostToDevice) != cudaSuccess) return 1;
  step<<<2, 32>>>(d);
  if (cudaMemcpy(h, d, 64 * sizeof(body), cudaMemcpyDeviceToHost) != cudaSuccess) return 1;
  assert(h[5].pos.x == 3);
  assert(h[5].mass == 9);
  return 0;
}
"""

  vercors should verify using silicon in "Permission for whole structs with a trigger" cuda
"""
#include <cuda_runtime.h>

/*@
  kernel_dim 1;
  context blockDim.x == 32;
  context_everywhere d != NULL && \pointer_length(d) == 32 * gridDim.x;
  context Perm({:d[\gtid]:}, write);
  ensures {:d[\gtid]:}.x == 1;
@*/
__global__ void k(float2 *d) {
  int i = blockIdx.x * blockDim.x + threadIdx.x;
  d[i].x = 1; d[i].y = 2;
}
"""

  vercors should verify using silicon in "Structs in constant memory" cuda
"""
#include <cuda_runtime.h>
#include <assert.h>
struct option { float price; int years; };
__constant__ option c_opt[8];
__constant__ float3 metric = {1.0f, 2.0f, 5.0f};
/*@
  extract_body
  kernel_dim 1;
  context blockDim.x == 32;
  context_everywhere out != NULL && \pointer_length(out) == 32 * gridDim.x;
  context (\forall* int k; 0 <= k && k < 8; Perm({:c_opt[k].price:}, read) ** Perm({:c_opt[k].years:}, read));
  context Perm(metric.z, read);
  context Perm({:out[\gtid]:}, write);
  ensures {:out[\gtid]:} == c_opt[3].price + metric.z;
@*/
__global__ void use(/*@unique<1>*/ float *out) {
  out[blockIdx.x * blockDim.x + threadIdx.x] = c_opt[3].price + metric.z;
}
//@ requires cuda_assume_launch_succeeds();
int main() {
  /*@unique<1>*/ float *d;
  option h[8];
  float r[64];
  h[3].price = 4;
  if (cudaMalloc(&d, 64 * sizeof(float)) != cudaSuccess) return 1;
  if (cudaMemcpyToSymbol(c_opt, h, 8 * sizeof(option)) != cudaSuccess) return 1;
  use<<<2, 32>>>(d);
  if (cudaMemcpy(r, d, 64 * sizeof(float), cudaMemcpyDeviceToHost) != cudaSuccess) return 1;
  assert(r[9] == 9);
  return 0;
}
"""

  vercors should verify using silicon in "A global array in the memory of the device" cuda
"""
#include <cuda_runtime.h>
#include <assert.h>
__device__ int total[64];
/*@
  extract_body
  kernel_dim 1;
  context blockDim.x == 32 && gridDim.x == 2;
  context Perm({:total[\gtid]:}, write);
  ensures {:total[\gtid]:} == \old(total[\gtid]) + \gtid;
@*/
__global__ void add() {
  total[blockIdx.x * blockDim.x + threadIdx.x] += blockIdx.x * blockDim.x + threadIdx.x;
}
//@ requires cuda_assume_launch_succeeds();
int main() {
  int r[64];
  add<<<2, 32>>>();
  add<<<2, 32>>>();
  if (cudaMemcpyFromSymbol(r, total, 64 * sizeof(int)) != cudaSuccess) return 1;
  assert(r[9] == 18);
  return 0;
}
"""

  vercors should verify using silicon in "Shifts and masks of an unsigned number in C++" cuda
"""
#include <cuda_runtime.h>
//@ requires 0 <= x && x < 4294967296;
//@ ensures \result == 0 || \result == 1;
unsigned int last(unsigned int x) { return x & 1; }
//@ ensures \result == 2147483647;
unsigned int half() { unsigned int x = 4294967295U; x >>= 1; return x; }
//@ ensures \result == -1;
int halfSigned() { int x = -2; x >>= 1; return x; }
"""

  vercors should fail withCode "structLocalPerm" using silicon in "A loop that reads a local struct needs its permission" cuda
"""
#include <cuda_runtime.h>
//@ context x != NULL && \pointer_length(x) == 4 ** (\forall* int j; 0 <= j && j < 4; Perm({:x[j]:}, write));
void f(float2 *x) {
  const float2 v = make_float2(1, 2);
  /*@ loop_invariant 0 <= i && i <= 4 && x != NULL && \pointer_length(x) == 4;
      loop_invariant (\forall* int j; 0 <= j && j < 4; Perm({:x[j]:}, write)); @*/
  for (int i = 0; i < 4; i++) x[i] = v;
}
"""

  vercors should verify using silicon in "memcpy on the host" cuda
"""
#include <cuda_runtime.h>
#include <string.h>
#include <assert.h>
int main() {
  int a[8]; int b[8];
  a[3] = 5;
  memcpy(b, a, 8 * sizeof(int));
  assert(b[3] == 5);
  return 0;
}
"""

  vercors should error withCode "wrongMemoryKind" in "memcpy from the device" cuda
"""
// vercors-only: this crashes when it runs
#include <cuda_runtime.h>
#include <string.h>
int main() {
  int a[8]; int *d;
  if (cudaMalloc(&d, 8 * sizeof(int)) != cudaSuccess) return 1;
  memcpy(a, d, 8 * sizeof(int));
  return 0;
}
"""

  vercors should verify using silicon in "A device function with a barrier" cuda
"""
#include <cuda_runtime.h>
__device__ int index() { return blockIdx.x * blockDim.x + threadIdx.x; }
__device__ int swap(int *s, int x) {
  s[threadIdx.x] = x;
  /*@ requires Perm(s[threadIdx.x], write) ** s[threadIdx.x] == threadIdx.x;
      ensures Perm(s[31 - threadIdx.x], write) ** s[31 - threadIdx.x] == 31 - threadIdx.x; @*/
  __syncthreads();
  return s[31 - threadIdx.x];
}
/*@
  extract_body
  kernel_dim 1;
  context blockDim.x == 32;
  context_everywhere a != NULL && \pointer_length(a) == 32 * gridDim.x;
  context Perm({:a[\gtid]:}, write);
  requires Perm(tmp[threadIdx.x], write);
  ensures {:a[\gtid]:} == 31 - threadIdx.x;
@*/
__global__ void reverse(int *a) {
  __shared__ int tmp[32];
  int i = index();
  a[i] = swap(tmp, threadIdx.x);
}
"""

  vercors should fail withCode "ptrPerm" using silicon in "A device function that lacks its barrier" cuda
"""
#include <cuda_runtime.h>
__device__ int index() { return blockIdx.x * blockDim.x + threadIdx.x; }
__device__ int swap(int *s, int x) {
  s[threadIdx.x] = x;
  return s[31 - threadIdx.x];
}
/*@
  extract_body
  kernel_dim 1;
  context blockDim.x == 32;
  context_everywhere a != NULL && \pointer_length(a) == 32 * gridDim.x;
  context Perm({:a[\gtid]:}, write);
  requires Perm(tmp[threadIdx.x], write);
  ensures {:a[\gtid]:} == 31 - threadIdx.x;
@*/
__global__ void reverse(int *a) {
  __shared__ int tmp[32];
  int i = index();
  a[i] = swap(tmp, threadIdx.x);
}
"""

  vercors should error withCode "gpuFunctionReturn" in "An early return in a device function with a barrier" cuda
"""
// vercors-only: not supported
#include <cuda_runtime.h>
__device__ int index() { return blockIdx.x * blockDim.x + threadIdx.x; }
__device__ int swap(int *s, int x) {
  if (x < 0) return 0;
  s[threadIdx.x] = x;
  /*@ requires Perm(s[threadIdx.x], write) ** s[threadIdx.x] == threadIdx.x;
      ensures Perm(s[31 - threadIdx.x], write) ** s[31 - threadIdx.x] == 31 - threadIdx.x; @*/
  __syncthreads();
  return s[31 - threadIdx.x];
}
/*@
  extract_body
  kernel_dim 1;
  context blockDim.x == 32;
  context_everywhere a != NULL && \pointer_length(a) == 32 * gridDim.x;
  context Perm({:a[\gtid]:}, write);
  requires Perm(tmp[threadIdx.x], write);
  ensures {:a[\gtid]:} == 31 - threadIdx.x;
@*/
__global__ void reverse(int *a) {
  __shared__ int tmp[32];
  int i = index();
  a[i] = swap(tmp, threadIdx.x);
}
"""

  vercors should error withCode "gpuFunctionRecursive" in "A recursive device function with a barrier" cuda
"""
// vercors-only: not supported
#include <cuda_runtime.h>
__device__ int f(int n) {
  __syncthreads();
  int r = f(n - 1);
  return r;
}
/*@ kernel_dim 1; context blockDim.x == 32; @*/
__global__ void k() { int x = f(3); }
"""

  vercors should error withCode "gpuFunctionCall" in "A device function with a barrier in a condition" cuda
"""
// vercors-only: not supported
#include <cuda_runtime.h>
__device__ int index() { return blockIdx.x * blockDim.x + threadIdx.x; }
__device__ int swap(int *s, int x) {
  s[threadIdx.x] = x;
  /*@ requires Perm(s[threadIdx.x], write) ** s[threadIdx.x] == threadIdx.x;
      ensures Perm(s[31 - threadIdx.x], write) ** s[31 - threadIdx.x] == 31 - threadIdx.x; @*/
  __syncthreads();
  return s[31 - threadIdx.x];
}
/*@
  extract_body
  kernel_dim 1;
  context blockDim.x == 32;
  context_everywhere a != NULL && \pointer_length(a) == 32 * gridDim.x;
  context Perm({:a[\gtid]:}, write);
  requires Perm(tmp[threadIdx.x], write);
  ensures {:a[\gtid]:} == 31 - threadIdx.x;
@*/
__global__ void reverse(int *a) {
  __shared__ int tmp[32];
  int i = index();
  if (swap(tmp, threadIdx.x) > 3) a[i] = 1;
}
"""

  vercors should verify using silicon in "A device function that gets and returns a struct" cuda
"""
#include <cuda_runtime.h>
__device__ int2 both(int2 v) {
  v.x += threadIdx.x;
  return v;
}
/*@
  extract_body
  kernel_dim 1;
  context blockDim.x == 32;
  context_everywhere a != NULL && \pointer_length(a) == 32 * gridDim.x;
  context Perm({:a[\gtid]:}, write);
  ensures {:a[\gtid]:} == threadIdx.x + 12;
@*/
__global__ void k(int *a) {
  int2 v;
  v.x = 5;
  v.y = 2;
  int2 w = both(v);
  a[blockIdx.x * blockDim.x + threadIdx.x] = v.x + w.x + w.y;
}
"""

  // The place of p.a[k] depends on another field, which used to crash
  vercors should verify using silicon in "A struct with an array as kernel parameter" cuda
"""
#include <cuda_runtime.h>
struct S { int a[8]; };
/*@
  extract_body
  kernel_dim 1;
  context blockDim.x == 1 && gridDim.x == 1;
  context Perm(p.a, 1\2) ** p.a != NULL ** \pointer_length(p.a) == 8;
  context (\forall* int k; 0 <= k && k < 8; Perm({:p.a[k]:}, 1\2));
  context result != NULL && \pointer_length(result) == 1 ** Perm(result[0], write);
@*/
__global__ void k(S p, /*@unique<1>*/ int *result) { result[0] = p.a[3]; }
"""

  vercors should verify using silicon in "The barrier of a cooperative group" cuda
"""
#include <cooperative_groups.h>
namespace cg = cooperative_groups;
/*@
  kernel_dim 1;
  context blockDim.x == 32;
  context_everywhere a != NULL && \pointer_length(a) == 32 * gridDim.x;
  requires Perm(s[threadIdx.x], write);
  context Perm({:a[\gtid]:}, write);
  ensures {:a[\gtid]:} == 31 - threadIdx.x;
@*/
__global__ void reverse(int* a) {
  cg::thread_block block = cg::this_thread_block();
  __shared__ int s[32];
  s[threadIdx.x] = threadIdx.x;
  /*@ requires Perm(s[threadIdx.x], write) ** s[threadIdx.x] == threadIdx.x;
      ensures Perm(s[31 - threadIdx.x], write) ** s[31 - threadIdx.x] == 31 - threadIdx.x; @*/
  cg::sync(block);
  a[blockIdx.x * blockDim.x + threadIdx.x] = s[31 - threadIdx.x];
}
"""

  vercors should fail withCode "ptrPerm" using silicon in "A cooperative group without its barrier" cuda
"""
#include <cooperative_groups.h>
namespace cg = cooperative_groups;
/*@
  kernel_dim 1;
  context blockDim.x == 32;
  context_everywhere a != NULL && \pointer_length(a) == 32 * gridDim.x;
  requires Perm(s[threadIdx.x], write);
  context Perm({:a[\gtid]:}, write);
@*/
__global__ void reverse(int* a) {
  cg::thread_block block = cg::this_thread_block();
  __shared__ int s[32];
  s[threadIdx.x] = threadIdx.x;
  a[blockIdx.x * blockDim.x + threadIdx.x] = s[31 - threadIdx.x];
}
"""

  // See CudaStreamsSpec for work on streams
  vercors should verify using silicon in "Stream calls" cuda
"""
#include <cuda_runtime.h>

int main() {
  cudaStream_t s;
  if (cudaStreamCreateWithFlags(&s, cudaStreamNonBlocking) != cudaSuccess)
    return 1;
  cudaStreamSynchronize(s);
  cudaStreamDestroy(s);
  return 0;
}
"""

  // Mapped host memory: the device pointer is the host pointer (one heap),
  // and a kernel may use it
  vercors should verify using silicon in "Kernel on mapped host memory" cuda
"""
#include <cuda_runtime.h>

/*@
  kernel_dim 1;
  context blockDim.x == 32 && gridDim.x == 1;
  context_everywhere a != NULL && \pointer_length(a) == 32;
  context Perm({:a[threadIdx.x]:}, write);
  ensures {:a[threadIdx.x]:} == 1;
@*/
__global__ void one(int *a) {
  a[threadIdx.x] = 1;
}

// The CUDA calls are not checked
//@ requires cuda_assume_alloc_succeeds() && cuda_assume_copies_succeed() && cuda_assume_launch_succeeds() && cuda_assume_mapped_memory() && cuda_assume_streams_succeed();
int main() {
  int *h;
  int *d;
  cudaHostAlloc((void **)&h, 32 * sizeof(int), cudaHostAllocMapped);
  cudaHostGetDevicePointer((void **)&d, (void *)h, 0);
  one<<<1, 32>>>(d);
  cudaDeviceSynchronize();
  //@ assert h[5] == 1;
  cudaFreeHost(h);
  return 0;
}
"""
  // The NULL check after checkCudaErrors(cudaMallocHost(...)) is dead
  // The launches of matrixMul are checked against the limits of compute
  // capability 8.6
  vercors should verify using silicon flags("--no-infer-heap-context-into-frame", "--no-dead-code-check", "--cuda-compute-capability", "8.6", "--backend-option", "--moreJoins=1") example "concepts/cuda-samples/matrixMul.cu"

  // Pinned host memory, with the size in a variable
  vercors should verify using silicon in "cudaMallocHost with the size in a variable" cuda
"""
#include <cuda_runtime.h>

// The CUDA calls are not checked
//@ requires cuda_assume_alloc_succeeds() && cuda_assume_copies_succeed() && cuda_assume_launch_succeeds() && cuda_assume_mapped_memory();
int main() {
  unsigned int n = 16;
  unsigned int bytes = sizeof(float) * n;
  float *h;
  cudaMallocHost(&h, bytes);
  //@ assert h != NULL && \pointer_length(h) == 16;
  h[15] = 1.0f;
  cudaFreeHost(h);
  return 0;
}
"""

  // A kernel template, launched with its argument (MatrixMulCUDA<32><<<...>>>)
  vercors should verify using silicon in "Kernel template" cuda
"""
#include <cuda_runtime.h>

template <int BLOCK>
/*@
  kernel_dim 1;
  context blockDim.x == BLOCK && gridDim.x == 1;
  context_everywhere a != NULL && \pointer_length(a) == BLOCK;
  context Perm({:a[threadIdx.x]:}, write);
  ensures {:a[threadIdx.x]:} == BLOCK;
@*/
__global__ void fill(int *a) {
  a[threadIdx.x] = BLOCK;
}

// The CUDA calls are not checked
//@ requires cuda_assume_alloc_succeeds() && cuda_assume_copies_succeed() && cuda_assume_launch_succeeds() && cuda_assume_mapped_memory();
int main() {
  int *d;
  cudaMalloc((void **)&d, 16 * sizeof(int));
  fill<16><<<1, 16>>>(d);
  cudaFree(d);
  return 0;
}
"""

  // A kernel with the name of a runtime function (max), a size in a const
  // local, and events
  vercors should verify using silicon in "Kernel named max, const size and events" cuda
"""
#include <cuda_runtime.h>

/*@
  kernel_dim 1;
  context blockDim.x == 10 && gridDim.x == 1;
  context_everywhere g != NULL && \pointer_length(g) == 10;
  context Perm({:g[threadIdx.x]:}, write);
@*/
__global__ void max(int *g) {
  g[threadIdx.x] = 0;
}

// The CUDA calls are not checked
//@ requires cuda_assume_alloc_succeeds() && cuda_assume_copies_succeed() && cuda_assume_launch_succeeds() && cuda_assume_mapped_memory();
int main() {
  const int BYTES = 10 * sizeof(int);
  int *d;
  cudaMalloc((void **)&d, BYTES);
  cudaEvent_t start, stop;
  cudaEventCreate(&start);
  cudaEventCreate(&stop);
  cudaEventRecord(start);
  max<<<1, 10>>>(d);
  cudaEventRecord(stop);
  cudaEventSynchronize(stop);
  float ms;
  cudaEventElapsedTime(&ms, start, stop);
  cudaEventDestroy(start);
  cudaEventDestroy(stop);
  cudaFree(d);
  return 0;
}
"""

  // Warp votes: VerCors knows the vote for the thread's own predicate only
  vercors should verify using silicon in "Warp votes" cuda
"""
#include <cuda_runtime.h>

/*@
  kernel_dim 1;
  context blockDim.x == 32 && gridDim.x == 1;
  context_everywhere r != NULL && \pointer_length(r) == 32;
  context Perm({:r[threadIdx.x]:}, write);
  ensures {:r[threadIdx.x]:} != 0;
@*/
__global__ void votes(unsigned int *r) {
  unsigned int any = __any_sync(0xffffffff, 1);
  unsigned int all = __all_sync(0xffffffff, 0);
  //@ assert all == 0;
  r[threadIdx.x] = any;
}
"""

  vercors should verify using silicon in "Device properties" cuda
"""
#include <cuda_runtime.h>

int main() {
  cudaDeviceProp prop;
  cudaGetDeviceProperties(&prop, 0);
  int n = prop.multiProcessorCount;
  return 0;
}
"""
  // The sample makes the assert in the kernel fail on purpose
  vercors should fail withCode "preFailed:false" using silicon example "concepts/cuda-samples/simpleAssert.cu"

  // A kernel file without #include: nvcc includes cuda_runtime.h implicitly
  vercors should verify using silicon in "Kernel without includes, extern C and its contract before it" cuda
"""
/*@
  kernel_dim 1;
  context blockDim.x == 32 && gridDim.x == 1;
  context_everywhere a != NULL && \pointer_length(a) == 32;
  context Perm({:a[threadIdx.x]:}, write);
  ensures {:a[threadIdx.x]:} == 1;
@*/
extern "C" __global__ void one(int* a) {
  a[threadIdx.x] = 1;
}
"""

  // Without labeled triggers Silicon cannot exhale these quantified
  // permissions. The smoke checks exhale the precondition they just inhaled,
  // and used to crash ("Exhaling just inhaled precondition should not fail").
  vercors should fail withCode "ptrPerm" using silicon in "Kernel whose permissions share one trigger" cuda
"""
/*@
  kernel_dim 1;
  context blockDim.x == 256 && gridDim.x == 196;
  context_everywhere N == 50000;
  context_everywhere A != NULL && \pointer_length(A) == N;
  context_everywhere B != NULL && \pointer_length(B) == N;
  context_everywhere C != NULL && \pointer_length(C) == N;
  context \gtid < N ==> Perm({:A[\gtid]:}, 1\2) ** Perm({:B[\gtid]:}, 1\2);
  context \gtid < N ==> Perm({:C[\gtid]:}, write);
  ensures \gtid < N ==> {:C[\gtid]:} == A[\gtid] + B[\gtid];
@*/
__global__ void add(const float *A, const float *B, float *C, int N) {
  int i = blockDim.x * blockIdx.x + threadIdx.x;
  if (i < N)
    C[i] = A[i] + B[i];
}
"""

  // vercors should verify using silicon example "concepts/gpgpu/GPGPU-Example.cu"
  // vercors should verify using silicon example "concepts/gpgpu/opencl.c"
  // vercors should verify using silicon example "concepts/gpgpu/opencl_incr.c"
  // vercors should verify using silicon example "concepts/gpgpu/simple-ltid.cu"

  // A return ends the thread, which must then satisfy its postcondition
  vercors should fail withCode "postFailed:perm" using silicon in "A return in a kernel does not skip the postcondition" cuda
"""
#include <cuda_runtime.h>
/*@
  kernel_dim 1;
  context blockDim.x == 2 && gridDim.x == 1;
  context_everywhere a != NULL && \pointer_length(a) == 2;
  requires Perm(a[threadIdx.x], write) ** a[threadIdx.x] == 1;
  ensures Perm(a[0], 1\2) ** Perm(a[1], 1\2) ** (a[0] == 1 || a[1] == 1);
@*/
__global__ void k(int* a) { a[threadIdx.x] = 0; return; }
"""

  vercors should verify using silicon in "Early returns in a kernel" cuda
"""
#include <cuda_runtime.h>
/*@
  extract_body
  kernel_dim 1;
  context blockDim.x == 32 && gridDim.x == 1;
  context_everywhere a != NULL && \pointer_length(a) == 32;
  context Perm({:a[\gtid]:}, write);
  ensures \gtid < n ==> {:a[\gtid]:} == 5;
@*/
__global__ void k(int* a, int n) {
  if (threadIdx.x >= n) return;
  /*@
    loop_invariant 0 <= i && i <= 10;
    loop_invariant Perm(a[\gtid], write);
    loop_invariant a[\gtid] == (i == 0 ? 0 : 5) || i == 0;
  @*/
  for (int i = 0; i < 10; i++) {
    a[threadIdx.x] = 5;
    if (i == 7) return;
  }
}
"""

  // The contract of a barrier is checked for all threads at once. A local that
  // differs between threads would have the value of one thread for all of them
  vercors should error withCode "barrierContractUsesLocal" in "A barrier contract with a local that differs between threads" cuda
"""
// vercors-only: nvcc does not check this
#include <cuda_runtime.h>
/*@
  kernel_dim 1;
  context blockDim.x == 2 && gridDim.x == 1;
  context_everywhere a != NULL && \pointer_length(a) == 2;
  requires Perm(a[threadIdx.x], write);
@*/
__global__ void k(int* a, int n) {
  int x = threadIdx.x;
  x = x + 0;
  /*@
    requires threadIdx.x == 0 ==> Perm(a[0], write);
    ensures threadIdx.x == x ==> Perm(a[0], write);
  @*/
  __syncthreads();
}
"""

  vercors should fail withCode "kernelNotInjective" using silicon in "A barrier contract that gives all threads the same permission through a local" cuda
"""
#include <cuda_runtime.h>
/*@
  kernel_dim 1;
  context blockDim.x == 2 && gridDim.x == 1;
  context_everywhere a != NULL && \pointer_length(a) == 1;
  requires threadIdx.x == 0 ==> Perm(a[0], write);
@*/
__global__ void k(int* a) {
  int x = threadIdx.x;
  /*@
    requires threadIdx.x == 0 ==> Perm(a[0], write);
    ensures threadIdx.x == x ==> Perm(a[0], write);
  @*/
  __syncthreads();
  a[0] = x;
}
"""

  // A local that is assigned once is replaced by its value
  vercors should verify using silicon in "A barrier contract with locals that are the index of the thread" cuda
"""
#include <cuda_runtime.h>
/*@
  kernel_dim 1;
  context blockDim.x == 2 && gridDim.x == 1;
  context_everywhere a != NULL && \pointer_length(a) == 2;
  requires Perm(a[threadIdx.x], write);
@*/
__global__ void k(int* a, int n) {
  int tid = threadIdx.x;
  int other = 1 - tid;
  /*@
    requires Perm(a[tid], write);
    ensures Perm(a[other], write);
  @*/
  __syncthreads();
  a[other] = 2;
}
"""

  vercors should verify using silicon in "A barrier that keeps what a thread knows with its locals" cuda
"""
#include <cuda_runtime.h>
/*@
  kernel_dim 1;
  context blockDim.x == 2 && gridDim.x == 1;
  context_everywhere a != NULL && \pointer_length(a) == 2;
  requires Perm(a[threadIdx.x], write);
@*/
__global__ void k(int* a, int n) {
  int old = a[threadIdx.x];
  /*@
    context Perm(a[threadIdx.x], write);
    context a[threadIdx.x] == old;
  @*/
  __syncthreads();
  //@ assert a[threadIdx.x] == old;
}
"""

  vercors should fail withCode "inconsistent:false" using silicon in "What a thread knows with its locals does not hold for the other threads" cuda
"""
#include <cuda_runtime.h>
/*@
  kernel_dim 1;
  context blockDim.x == 2 && gridDim.x == 1;
  context_everywhere a != NULL && \pointer_length(a) == 2;
  requires Perm(a[threadIdx.x], write);
@*/
__global__ void k(int* a, int n) {
  int old = a[threadIdx.x];
  /*@
    context Perm(a[threadIdx.x], write);
    context a[threadIdx.x] == old;
    ensures a[0] == a[1];
  @*/
  __syncthreads();
}
"""

  // Other ways in which not all threads reach a barrier
  vercors should error withCode "divergentBarrier" in "Barrier after a loop that threads leave at different moments" cuda
"""
// vercors-only: nvcc does not check this
#include <cuda_runtime.h>
/*@
  kernel_dim 1;
  context blockDim.x == 2 && gridDim.x == 1;
  context_everywhere a != NULL && \pointer_length(a) == 2;
  requires Perm(a[threadIdx.x], write);
@*/
__global__ void k(int* a) {
  a[threadIdx.x] = 1;
  int i;
  //@ loop_invariant 0 <= i && i <= 5 && i <= threadIdx.x;
  for (i = 0; i < 5; i++) { if (i == threadIdx.x) break; }
  if (i == 1) {
  /*@
    requires Perm(a[threadIdx.x], write);
    ensures Perm(a[1 - threadIdx.x], write);
  @*/
  __syncthreads();
    a[1 - threadIdx.x] = 2;
  }
}
"""

  vercors should error withCode "divergentBarrier" in "Barrier under a local that is changed through a pointer" cuda
"""
// vercors-only: nvcc does not check this
#include <cuda_runtime.h>
/*@
  kernel_dim 1;
  context blockDim.x == 2 && gridDim.x == 1;
  context_everywhere a != NULL && \pointer_length(a) == 2;
  requires Perm(a[threadIdx.x], write);
@*/
__global__ void k(int* a) {
  a[threadIdx.x] = 1;
  int x = 0;
  int* p = &x;
  *p = threadIdx.x;
  if (x == 1) {
  /*@
    requires Perm(a[threadIdx.x], write);
    ensures Perm(a[1 - threadIdx.x], write);
  @*/
  __syncthreads();
    a[1 - threadIdx.x] = 2;
  }
}
"""

  vercors should error withCode "divergentBarrier" in "Barrier in a loop that some threads leave with a return after it" cuda
"""
// vercors-only: nvcc does not check this
#include <cuda_runtime.h>
/*@
  kernel_dim 1;
  context blockDim.x == 2 && gridDim.x == 1;
  context_everywhere a != NULL && \pointer_length(a) == 2;
  requires Perm(a[threadIdx.x], write);
@*/
__global__ void k(int* a, int n) {
  /*@
    loop_invariant 0 <= i && i <= 3;
    loop_invariant Perm(a[(threadIdx.x + i) % 2], write);
  @*/
  for (int i = 0; i < 3; i++) {
    /*@
      requires Perm(a[(threadIdx.x + i) % 2], write);
      ensures Perm(a[(threadIdx.x + i + 1) % 2], write);
    @*/
    __syncthreads();
    if (threadIdx.x == 0) return;
  }
}
"""

  vercors should error withCode "divergentBarrier" in "Barrier in a switch that some threads leave early" cuda
"""
// vercors-only: nvcc does not check this
#include <cuda_runtime.h>
/*@
  kernel_dim 1;
  context blockDim.x == 2 && gridDim.x == 1;
  context_everywhere a != NULL && \pointer_length(a) == 2;
  requires Perm(a[threadIdx.x], write);
@*/
__global__ void k(int* a, int n) {
  switch (n) {
    case 0:
      if (threadIdx.x == 0) break;
  /*@
    requires Perm(a[threadIdx.x], write);
    ensures Perm(a[1 - threadIdx.x], write);
  @*/
  __syncthreads();
      break;
  }
}
"""

  vercors should error withCode "divergentBarrier" in "Barrier under a local that is assigned in a conditional expression" cuda
"""
// vercors-only: nvcc does not check this
#include <cuda_runtime.h>
/*@
  kernel_dim 1;
  context blockDim.x == 2 && gridDim.x == 1;
  context_everywhere a != NULL && \pointer_length(a) == 2;
  requires Perm(a[threadIdx.x], write);
@*/
__global__ void k(int* a, int n) {
  int x = 0;
  int y = threadIdx.x == 0 ? (x = 1) : 0;
  if (x == 1) {
  /*@
    requires Perm(a[threadIdx.x], write);
    ensures Perm(a[1 - threadIdx.x], write);
  @*/
  __syncthreads();
  }
}
"""

  vercors should error withCode "divergentBarrier" in "Barrier under the number of iterations of a loop" cuda
"""
// vercors-only: nvcc does not check this
#include <cuda_runtime.h>
/*@
  kernel_dim 1;
  context blockDim.x == 2 && gridDim.x == 1;
  context_everywhere a != NULL && \pointer_length(a) == 2;
  requires Perm(a[threadIdx.x], write);
@*/
__global__ void k(int* a, int n) {
  int i = 0;
  //@ loop_invariant 0 <= i && i <= threadIdx.x + 1;
  while (i++ < threadIdx.x) { }
  if (i == 1) {
  /*@
    requires Perm(a[threadIdx.x], write);
    ensures Perm(a[1 - threadIdx.x], write);
  @*/
  __syncthreads();
  }
}
"""

  vercors should verify using silicon in "Barrier in a loop that all threads leave at the same moment" cuda
"""
#include <cuda_runtime.h>
/*@
  kernel_dim 1;
  context blockDim.x == 2 && gridDim.x == 1;
  context_everywhere a != NULL && \pointer_length(a) == 2;
  requires n >= 0;
  requires Perm(a[threadIdx.x], write);
@*/
__global__ void k(int* a, int n) {
  /*@
    loop_invariant 0 <= i && i <= n;
    loop_invariant Perm(a[threadIdx.x], write);
  @*/
  for (int i = 0; i < n; i++) {
    if (n == 7) break;
    /*@
      context 0 <= i && i < n;
      context Perm(a[threadIdx.x], write);
    @*/
    __syncthreads();
  }
}
"""

  // The same checks for parallel blocks in PVL
  vercors should fail withCode "parNotInjective" using silicon in "Barrier contract with a local in a parallel block" pvl
"""
class C {
  int f;
  requires Perm(f, write);
  void m() {
    par b1 (int t = 0 .. 2)
      requires t == 0 ==> Perm(f, write);
    {
      int x = t;
      barrier(b1) {
        requires t == 0 ==> Perm(f, write);
        ensures t == x ==> Perm(f, write);
      }
      f = x;
    }
  }
}
"""

  vercors should error withCode "divergentBarrier" in "Barrier that not all threads of a parallel block reach" pvl
"""
class C {
  int f;
  requires Perm(f, write);
  void m() {
    par b1 (int t = 0 .. 2)
      requires t == 0 ==> Perm(f, write);
    {
      if (t == 1) {
        barrier(b1) {
          requires t == 0 ==> Perm(f, write);
          ensures t == 1 ==> Perm(f, write);
        }
        f = 3;
      }
    }
  }
}
"""

  // For a .cu file on the command line, this target is the default

  vercors should verify using silicon flags("--check-integer-bounds", "--target", "x86_64-linux-unknown") in "Overflow check: value of an array element is bounded by the contract" cuda
"""
#include <cuda_runtime.h>
/*@
  kernel_dim 1;
  context blockDim.x == 32 && gridDim.x == 4;
  context_everywhere a != NULL && \pointer_length(a) == 128;
  context Perm({:a[\gtid]:}, write);
  requires {:a[\gtid]:} < 1000;
@*/
__global__ void k(int *a, int n) {
  int i = blockIdx.x * blockDim.x + threadIdx.x;
  a[i] = a[i] + 1;
}
"""

  vercors should fail withCode "overflow" using silicon flags("--check-integer-bounds", "--target", "x86_64-linux-unknown") in "Overflow check: value of an array element can be the largest int" cuda
"""
#include <cuda_runtime.h>
/*@
  kernel_dim 1;
  context blockDim.x == 32 && gridDim.x == 4;
  context_everywhere a != NULL && \pointer_length(a) == 128;
  context Perm({:a[\gtid]:}, write);
@*/
__global__ void k(int *a, int n) {
  int i = blockIdx.x * blockDim.x + threadIdx.x;
  a[i] = a[i] + 1;
}
"""

  vercors should fail withCode "overflow" using silicon flags("--check-integer-bounds", "--target", "x86_64-linux-unknown") in "Overflow check: array with a unique qualifier" cuda
"""
#include <cuda_runtime.h>
/*@
  kernel_dim 1;
  context blockDim.x == 32 && gridDim.x == 4;
  context_everywhere a != NULL && \pointer_length(a) == 128;
  context Perm({:a[\gtid]:}, write);
@*/
__global__ void k(/*@unique<1>*/ int *a, int n) {
  int i = blockIdx.x * blockDim.x + threadIdx.x;
  a[i] = a[i] + 1;
}
"""

  vercors should fail withCode "underflow" using silicon flags("--check-integer-bounds", "--target", "x86_64-linux-unknown") in "Overflow check: value of an array element can be the smallest int" cuda
"""
#include <cuda_runtime.h>
/*@
  kernel_dim 1;
  context blockDim.x == 32 && gridDim.x == 4;
  context_everywhere a != NULL && \pointer_length(a) == 128;
  context Perm({:a[\gtid]:}, write);
@*/
__global__ void k(int *a, int n) {
  int i = blockIdx.x * blockDim.x + threadIdx.x;
  a[i] = a[i] - 1;
}
"""

  vercors should fail withCode "overflow" using silicon flags("--check-integer-bounds", "--target", "x86_64-linux-unknown") in "Overflow check: minus the smallest int" cuda
"""
#include <cuda_runtime.h>
/*@
  kernel_dim 1;
  context blockDim.x == 32 && gridDim.x == 4;
  context_everywhere a != NULL && \pointer_length(a) == 128;
  context Perm({:a[\gtid]:}, write);
@*/
__global__ void k(int *a, int n) {
  int i = blockIdx.x * blockDim.x + threadIdx.x;
  a[i] = -a[i];
}
"""

  vercors should verify using silicon in "GPU chosen before it is used" cuda
"""
#include <cuda_runtime.h>
int main() {
  int *a;
  cudaSetDevice(1);
  cudaMalloc(&a, 128 * sizeof(int));
  return 0;
}
"""

  vercors should error withCode "cudaSeveralDevices" in "GPU chosen after a GPU is used" cuda
"""
// vercors-only
#include <cuda_runtime.h>
int main() {
  int *a;
  cudaMalloc(&a, 128 * sizeof(int));
  cudaSetDevice(1);
  return 0;
}
"""

  vercors should error withCode "cudaSeveralDevices" in "Two GPUs chosen" cuda
"""
// vercors-only
#include <cuda_runtime.h>
int main() {
  int *a;
  cudaSetDevice(0);
  cudaSetDevice(1);
  return 0;
}
"""

  vercors should verify using silicon in "Kernel that assigns its parameter" cuda
"""
#include <cuda_runtime.h>
/*@
  extract_body
  kernel_dim 1;
  context blockDim.x == 64 && gridDim.x == 4;
  context_everywhere a != NULL && \pointer_length(a) == 64 * gridDim.x + 8;
  context Perm({:a[threadIdx.x + 64 * blockIdx.x + 8]:}, write);
  ensures a[threadIdx.x + 64 * blockIdx.x + 8] == 5;
@*/
__global__ void kernel(/*@unique<1>*/ int *a) {
  a = a + 8;
  int i = blockIdx.x * blockDim.x + threadIdx.x;
  a[i] = 5;
}
"""

  vercors should fail withCode "assertFailed:false" using silicon in "Kernel that assigns its parameter, wrong value" cuda
"""
#include <cuda_runtime.h>
/*@
  extract_body
  kernel_dim 1;
  context blockDim.x == 64 && gridDim.x == 4;
  context_everywhere a != NULL && \pointer_length(a) == 64 * gridDim.x + 8;
  context Perm({:a[threadIdx.x + 64 * blockIdx.x + 8]:}, write);
@*/
__global__ void kernel(/*@unique<1>*/ int *a) {
  a = a + 8;
  int i = blockIdx.x * blockDim.x + threadIdx.x;
  a[i] = 5;
  //@ assert a[i] == 6;
}
"""

  vercors should verify using silicon in "Lowest set bit" cuda
"""
#include <cuda_runtime.h>
__device__ void f() {
  int r = __ffs(1024);
  //@ assert r == 11;
}
"""

  vercors should fail withCode "assertFailed:false" using silicon in "Lowest set bit counts from one" cuda
"""
#include <cuda_runtime.h>
__device__ void f() {
  int r = __ffs(1024);
  //@ assert r == 10;
}
"""

  vercors should verify using silicon in "Kernel quantifier that says which thread has an element" cuda
"""
#include <cuda_runtime.h>
/*@
  extract_body
  kernel_dim 1;
  context blockDim.x == 64;
  context_everywhere a != NULL && \pointer_length(a) == 128 * gridDim.x;
  context (\forall* int k; 0 <= k && k < 128 * gridDim.x && threadIdx.x == k % 128 / 2 && blockIdx.x == k / 128; Perm({:a[k]:}, write));
@*/
__global__ void kernel(/*@unique<1>*/ int *a) {
  int i = blockIdx.x * 128 + 2 * threadIdx.x;
  a[i] = 1;
  a[i + 1] = 2;
}
"""

  vercors should fail withCode "assignFieldFailed" using silicon in "Kernel quantifier that says that another thread has the element" cuda
"""
#include <cuda_runtime.h>
/*@
  extract_body
  kernel_dim 1;
  context blockDim.x == 64;
  context_everywhere a != NULL && \pointer_length(a) == 128 * gridDim.x;
  context (\forall* int k; 0 <= k && k < 128 * gridDim.x && threadIdx.x == k % 64 && blockIdx.x == k / 128; Perm({:a[k]:}, write));
@*/
__global__ void kernel(/*@unique<1>*/ int *a) {
  int i = blockIdx.x * 128 + 2 * threadIdx.x;
  a[i] = 1;
  a[i + 1] = 2;
}
"""

  vercors should verify using silicon flag "--opaque-bitwise-operators" in "Bit operations as arithmetic of powers of two" cuda
"""
#include <cuda_runtime.h>
/*@ requires 0 <= x && x < 1048576 && (s == 4 || s == 16); @*/
void f(int x, int s) {
  int a = x & (s - 1);
  int b = x << 2;
  int c = x >> 2;
  //@ assert a == x % s && b == 4 * x && c == x / 4;
}
"""

  vercors should fail withCode "assertFailed:false" using silicon flag "--opaque-bitwise-operators" in "Bit operations as arithmetic of powers of two, wrong value" cuda
"""
#include <cuda_runtime.h>
/*@ requires 0 <= x && x < 1048576 && (s == 4 || s == 16); @*/
void f(int x, int s) {
  int a = x & (s - 1);
  int b = x << 2;
  int c = x >> 2;
  //@ assert a == x % s && b == 4 * x && c == x / 2;
}
"""

  vercors should verify using silicon flag "--opaque-bitwise-operators" in "Boolean operand of a bitwise operation is a number" cuda
"""
#include <cuda_runtime.h>
typedef unsigned int uint;
//@ requires 0 <= x && x < 512 && (dir == 0 || dir == 1);
void f(uint x, uint dir) {
  uint d = dir ^ ((x & 32) != 0);
  //@ assert 0 <= d && d <= 2;
  uint one = (x == x) & 1;
  //@ assert one == 1;
}
"""

  vercors should verify using silicon in "Reference parameters to elements of different unique pointers" cuda
"""
#include <cuda_runtime.h>
//@ context Perm(a, write) ** Perm(b, write);
__host__ __device__ void set(/*@unique<1>*/ int &a, /*@unique<2>*/ int &b) { a = b; }
/*@
  context k != NULL && v != NULL && \pointer_length(k) == 2 && \pointer_length(v) == 2;
  context Perm(k[1], write) ** Perm(v[1], write);
@*/
void f(/*@unique<1>*/ int *k, /*@unique<2>*/ int *v) { set(k[1], v[1]); }
"""

  vercors should verify using silicon in "Atomic operations on shared memory in the kernel invariant" cuda
"""
#include <cuda_runtime.h>
/*@
  extract_body
  kernel_dim 1;
  context blockDim.x == 32;
  kernel_invariant Perm(count[0], write);
@*/
__global__ void kernel() {
  __shared__ int count[1];
  atomicAdd(&count[0], 1);
}
"""

  vercors should fail withCode "ptrPerm" using silicon in "Access that is not atomic to shared memory in the kernel invariant" cuda
"""
#include <cuda_runtime.h>
/*@
  extract_body
  kernel_dim 1;
  context blockDim.x == 32;
  kernel_invariant Perm(count[0], write);
@*/
__global__ void kernel() {
  __shared__ int count[1];
  int c = count[0];
}
"""

  vercors should verify using silicon flag "--opaque-bitwise-operators" in "Shift of an unsigned typedef" cuda
"""
#include <cuda_runtime.h>
#include <cstdint>
//@ requires 0 <= x && x < 4294967296;
void f(uint32_t x) {
  x ^= x << 13;
  x ^= x >> 17;
}
"""

  vercors should verify using silicon in "Host functions in a stream" cuda
"""
#include <cuda_runtime.h>
/*@
  context r != NULL && \pointer_length(r) == 256;
  context (\forall* int i; 0 <= i && i < 256; Perm({:r[i]:}, write));
  ensures (\forall int i; 0 <= i && i < 256; {:r[i]:} == \old(r[i]) + 1);
  decreases;
@*/
void addOne(int *r) {
  /*@
    loop_invariant 0 <= i && i <= 256;
    loop_invariant (\forall* int i; 0 <= i && i < 256; Perm({:r[i]:}, write));
    loop_invariant (\forall int j; 0 <= j && j < 256; {:r[j]:} == \old(r[j]) + (j < i ? 1 : 0));
    decreases 256 - i;
  @*/
  for (int i = 0; i < 256; i++) r[i] = r[i] + 1;
}
int main() {
  int *h;
  cudaStream_t s;
  if (cudaMallocHost((void**)&h, 256 * sizeof(int)) != cudaSuccess) return 1;
  if (cudaStreamCreate(&s) != cudaSuccess) return 1;
  /*@
    loop_invariant 0 <= i && i <= 256;
    loop_invariant (\forall* int j; 0 <= j && j < 256; Perm({:h[j]:}, write));
    loop_invariant (\forall int j; 0 <= j && j < i; {:h[j]:} == j);
  @*/
  for (int i = 0; i < 256; i++) h[i] = i;
  if (cudaLaunchHostFunc(s, (cudaHostFn_t) addOne, h) != cudaSuccess) return 1;
  if (cudaLaunchHostFunc(s, (cudaHostFn_t) addOne, h) != cudaSuccess) return 1;
  if (cudaStreamSynchronize(s) != cudaSuccess) return 1;
  //@ assert h[5] == 7;
  return 0;
}
"""

  vercors should fail withCode "ptrPerm" using silicon flag "--no-dead-code-check" in "Memory of a host function in a stream used without waiting" cuda
"""
#include <cuda_runtime.h>
/*@
  context r != NULL && \pointer_length(r) == 256;
  context (\forall* int i; 0 <= i && i < 256; Perm({:r[i]:}, write));
  ensures (\forall int i; 0 <= i && i < 256; {:r[i]:} == \old(r[i]) + 1);
  decreases;
@*/
void addOne(int *r) {
  /*@
    loop_invariant 0 <= i && i <= 256;
    loop_invariant (\forall* int i; 0 <= i && i < 256; Perm({:r[i]:}, write));
    loop_invariant (\forall int j; 0 <= j && j < 256; {:r[j]:} == \old(r[j]) + (j < i ? 1 : 0));
    decreases 256 - i;
  @*/
  for (int i = 0; i < 256; i++) r[i] = r[i] + 1;
}
int main() {
  int *h;
  cudaStream_t s;
  if (cudaMallocHost((void**)&h, 256 * sizeof(int)) != cudaSuccess) return 1;
  if (cudaStreamCreate(&s) != cudaSuccess) return 1;
  /*@
    loop_invariant 0 <= i && i <= 256;
    loop_invariant (\forall* int j; 0 <= j && j < 256; Perm({:h[j]:}, write));
    loop_invariant (\forall int j; 0 <= j && j < i; {:h[j]:} == j);
  @*/
  for (int i = 0; i < 256; i++) h[i] = i;
  if (cudaLaunchHostFunc(s, (cudaHostFn_t) addOne, h) != cudaSuccess) return 1;
  if (cudaLaunchHostFunc(s, (cudaHostFn_t) addOne, h) != cudaSuccess) return 1;

  int x = h[5];
  return 0;
}
"""

  vercors should error withCode "cudaInHostFunction" in "Host function in a stream that uses CUDA" cuda
"""
// vercors-only
#include <cuda_runtime.h>
//@ decreases;
void f(int *x) { cudaDeviceSynchronize(); }
int main() {
  cudaStream_t s;
  cudaStreamCreate(&s);
  cudaLaunchHostFunc(s, (cudaHostFn_t) f, NULL);
  return 0;
}
"""

  vercors should error withCode "cudaNotAHostFunction" in "Launch of a function that is not a host function" cuda
"""
// vercors-only
#include <cuda_runtime.h>
int main() {
  cudaStream_t s;
  int f;
  cudaStreamCreate(&s);
  cudaLaunchHostFunc(s, f, NULL);
  return 0;
}
"""

  vercors should verify using silicon in "Assignment of a struct evaluates its target once" cuda
"""
#include <cuda_runtime.h>
struct pair_t { int a; int b; };
//@ context Perm(p.a, write) ** Perm(p.b, write);
//@ ensures Perm(\result.a, write) ** Perm(\result.b, write);
//@ ensures \result.a == \old(p.b) && \result.b == \old(p.a);
pair_t flip(pair_t p);
/*@
  requires x != NULL && \pointer_length(x) == 4;
  requires (\forall* int k; 0 <= k && k < 4; Perm(x[k].a, write) ** Perm(x[k].b, write));
  requires x[3].a == 1 && x[3].b == 2;
@*/
void f(pair_t *x) {
  int i = 0;
  x[i++] = x[3];
  x[i++] = flip(x[0]);
  //@ assert i == 2 && x[0].a == 1 && x[1].a == 2 && x[1].b == 1;
}
"""

  vercors should fail withCode "assertFailed:false" using silicon in "Assignment of a struct evaluates its target once, wrong value" cuda
"""
#include <cuda_runtime.h>
struct pair_t { int a; int b; };
//@ context Perm(p.a, write) ** Perm(p.b, write);
//@ ensures Perm(\result.a, write) ** Perm(\result.b, write);
//@ ensures \result.a == \old(p.b) && \result.b == \old(p.a);
pair_t flip(pair_t p);
/*@
  requires x != NULL && \pointer_length(x) == 4;
  requires (\forall* int k; 0 <= k && k < 4; Perm(x[k].a, write) ** Perm(x[k].b, write));
  requires x[3].a == 1 && x[3].b == 2;
@*/
void f(pair_t *x) {
  int i = 0;
  x[i++] = x[3];
  x[i++] = flip(x[0]);
  //@ assert i == 4;
}
"""

  vercors should verify using silicon in "Launch of a kernel that is only declared" cuda
"""
// vercors-only: the kernel has no body
#include <cuda_runtime.h>
#include <assert.h>
/*@
  kernel_dim 1;
  context blockDim.x == 32;
  context_everywhere d != NULL && \pointer_length(d) == 32 * gridDim.x;
  context Perm({:d[\gtid]:}, write);
  ensures {:d[\gtid]:} == 5;
@*/
__global__ void five(/*@unique<1>*/ int *d);
//@ requires cuda_assume_launch_succeeds() && cuda_assume_alloc_succeeds() && cuda_assume_copies_succeed() && cuda_assume_streams_succeed();
int main() {
  /*@unique<1>*/ int *d;
  int r[320];
  cudaMalloc(&d, 320 * sizeof(int));
  five<<<10, 32>>>(d);
  cudaMemcpy(r, d, 320 * sizeof(int), cudaMemcpyDeviceToHost);
  assert(r[7] == 5);
  return 0;
}
"""

  vercors should fail withCode "preFailed:false" using silicon in "Launch of a kernel that is only declared, wrong value" cuda
"""
// vercors-only: the kernel has no body
#include <cuda_runtime.h>
#include <assert.h>
/*@
  kernel_dim 1;
  context blockDim.x == 32;
  context_everywhere d != NULL && \pointer_length(d) == 32 * gridDim.x;
  context Perm({:d[\gtid]:}, write);
  ensures {:d[\gtid]:} == 5;
@*/
__global__ void five(/*@unique<1>*/ int *d);
//@ requires cuda_assume_launch_succeeds() && cuda_assume_alloc_succeeds() && cuda_assume_copies_succeed() && cuda_assume_streams_succeed();
int main() {
  /*@unique<1>*/ int *d;
  int r[320];
  cudaMalloc(&d, 320 * sizeof(int));
  five<<<10, 32>>>(d);
  cudaMemcpy(r, d, 320 * sizeof(int), cudaMemcpyDeviceToHost);
  assert(r[7] == 6);
  return 0;
}
"""

  vercors should verify using silicon in "Cast of an element of a unique pointer" cuda
"""
#include <cuda_runtime.h>
//@ requires p != NULL && \pointer_length(p) == 1;
//@ requires Perm(p[0], 1\2);
//@ requires q != NULL && \pointer_length(q) == 1;
//@ requires Perm(q[0], 1\2);
float f(/*@unique<1>*/ float *p, /*@unique<2>*/ int *q) {
  float y = (float) q[0];
  double x = (double) p[0];
  return (float) x;
}
"""

  vercors should verify using silicon in "Copy of a struct has its own array" cuda
    """struct S { int a[4]; };
void f() {
    struct S s;
    struct S t;
    s.a[0] = 0;
    t = s;
    t.a[0] = 1;
    //@ assert s.a[0] == 0 && t.a[1] == s.a[1];
}
"""

  vercors should fail withCode "assertFailed:false" using silicon in "Copy of a struct does not share its array" cuda
    """struct S { int a[4]; };
void f() {
    struct S s;
    struct S t;
    s.a[0] = 0;
    t = s;
    t.a[0] = 1;
    //@ assert s.a[0] == 1;
}
"""

  vercors should verify using silicon flags "--no-infer-heap-context-into-frame" in "Kernel invariant between two barriers" cuda
    """#include <cuda_runtime.h>
/*@
  extract_body
  kernel_dim 1;
  context blockDim.x == 32 && gridDim.x == 2;
  context_everywhere out != NULL && \pointer_length(out) == 64;
  context Perm({:out[\gtid]:}, write);
  requires Perm({:s[threadIdx.x]:}, write);
@*/
__global__ void k(/*@unique<1>*/ int *out) {
  __shared__ int s[32];
  s[threadIdx.x] = 0;
  /*@
    requires Perm({:s[threadIdx.x]:}, write);
    requires {:s[threadIdx.x]:} == 0;
    kernel_invariant (\forall* int i; 0 <= i && i < 32; Perm({:s[i]:}, write));
    kernel_invariant (\forall int i; 0 <= i && i < 32; {:s[i]:} >= 0);
  @*/
  __syncthreads();
  atomicAdd(&s[threadIdx.x / 2], 1);
  /*@
    ensures Perm({:s[threadIdx.x]:}, write) ** {:s[threadIdx.x]:} >= 0;
  @*/
  __syncthreads();
  //@ assert s[threadIdx.x] >= 0;
  out[blockIdx.x * 32 + threadIdx.x] = s[threadIdx.x];
}
"""

  vercors should fail withCode "ptrPerm" using silicon flags "--no-infer-heap-context-into-frame" in "Plain read while the kernel invariant of a barrier holds" cuda
    """#include <cuda_runtime.h>
/*@
  extract_body
  kernel_dim 1;
  context blockDim.x == 32 && gridDim.x == 2;
  context_everywhere out != NULL && \pointer_length(out) == 64;
  context Perm({:out[\gtid]:}, write);
  requires Perm({:s[threadIdx.x]:}, write);
@*/
__global__ void k(/*@unique<1>*/ int *out) {
  __shared__ int s[32];
  s[threadIdx.x] = 0;
  /*@
    requires Perm({:s[threadIdx.x]:}, write);
    requires {:s[threadIdx.x]:} == 0;
    kernel_invariant (\forall* int i; 0 <= i && i < 32; Perm({:s[i]:}, write));
    kernel_invariant (\forall int i; 0 <= i && i < 32; {:s[i]:} >= 0);
  @*/
  __syncthreads();
  atomicAdd(&s[threadIdx.x / 2], 1);
  int t = s[threadIdx.x];
  /*@
    ensures Perm({:s[threadIdx.x]:}, write) ** {:s[threadIdx.x]:} >= 0;
  @*/
  __syncthreads();
  //@ assert s[threadIdx.x] >= 0;
  out[blockIdx.x * 32 + threadIdx.x] = s[threadIdx.x];
}
"""

  vercors should fail withCode "ptrPerm" using silicon flags "--no-infer-heap-context-into-frame" in "Atomic after the kernel invariant of a barrier ended" cuda
    """#include <cuda_runtime.h>
/*@
  extract_body
  kernel_dim 1;
  context blockDim.x == 32 && gridDim.x == 2;
  context_everywhere out != NULL && \pointer_length(out) == 64;
  context Perm({:out[\gtid]:}, write);
  requires Perm({:s[threadIdx.x]:}, write);
@*/
__global__ void k(/*@unique<1>*/ int *out) {
  __shared__ int s[32];
  s[threadIdx.x] = 0;
  /*@
    requires Perm({:s[threadIdx.x]:}, write);
    requires {:s[threadIdx.x]:} == 0;
    kernel_invariant (\forall* int i; 0 <= i && i < 32; Perm({:s[i]:}, write));
    kernel_invariant (\forall int i; 0 <= i && i < 32; {:s[i]:} >= 0);
  @*/
  __syncthreads();
  atomicAdd(&s[threadIdx.x / 2], 1);
  /*@
    ensures Perm({:s[threadIdx.x]:}, write) ** {:s[threadIdx.x]:} >= 0;
  @*/
  __syncthreads();
  atomicAdd(&s[threadIdx.x / 2], 1);
  out[blockIdx.x * 32 + threadIdx.x] = s[threadIdx.x];
}
"""

  vercors should fail withCode "notMaintained:false" using silicon flags "--no-infer-heap-context-into-frame" in "Atomic that breaks the kernel invariant of a barrier" cuda
    """#include <cuda_runtime.h>
/*@
  extract_body
  kernel_dim 1;
  context blockDim.x == 32 && gridDim.x == 2;
  context_everywhere out != NULL && \pointer_length(out) == 64;
  context Perm({:out[\gtid]:}, write);
  requires Perm({:s[threadIdx.x]:}, write);
@*/
__global__ void k(/*@unique<1>*/ int *out) {
  __shared__ int s[32];
  s[threadIdx.x] = 0;
  /*@
    requires Perm({:s[threadIdx.x]:}, write);
    requires {:s[threadIdx.x]:} == 0;
    kernel_invariant (\forall* int i; 0 <= i && i < 32; Perm({:s[i]:}, write));
    kernel_invariant (\forall int i; 0 <= i && i < 32; {:s[i]:} >= 0);
  @*/
  __syncthreads();
  atomicAdd(&s[threadIdx.x / 2], -1);
  /*@
    ensures Perm({:s[threadIdx.x]:}, write) ** {:s[threadIdx.x]:} >= 0;
  @*/
  __syncthreads();
  //@ assert s[threadIdx.x] >= 0;
  out[blockIdx.x * 32 + threadIdx.x] = s[threadIdx.x];
}
"""

  vercors should fail withCode "barrierInvariant:false" using silicon flags "--no-infer-heap-context-into-frame" in "Kernel invariant of a barrier that does not hold yet" cuda
    """#include <cuda_runtime.h>
/*@
  extract_body
  kernel_dim 1;
  context blockDim.x == 32 && gridDim.x == 2;
  context_everywhere out != NULL && \pointer_length(out) == 64;
  context Perm({:out[\gtid]:}, write);
  requires Perm(s[threadIdx.x], write);
@*/
__global__ void k(/*@unique<1>*/ int *out) {
  __shared__ int s[32];
  s[threadIdx.x] = 0;
  /*@
    requires Perm(s[threadIdx.x], write);
    
    kernel_invariant (\forall* int i; 0 <= i && i < 32; Perm({:s[i]:}, write));
    kernel_invariant (\forall int i; 0 <= i && i < 32; {:s[i]:} >= 0);
  @*/
  __syncthreads();
  atomicAdd(&s[threadIdx.x / 2], 1);
  /*@
    ensures Perm(s[threadIdx.x], write) ** s[threadIdx.x] >= 0;
  @*/
  __syncthreads();
  //@ assert s[threadIdx.x] >= 0;
  out[blockIdx.x * 32 + threadIdx.x] = s[threadIdx.x];
}
"""

  vercors should error withCode "wrongBarrierInvariant" in "Kernel invariant of a barrier about one thread" cuda
    """// vercors-only: the mistake is only in the specification
#include <cuda_runtime.h>
/*@
  extract_body
  kernel_dim 1;
  context blockDim.x == 32 && gridDim.x == 2;
  context_everywhere out != NULL && \pointer_length(out) == 64;
  context Perm({:out[\gtid]:}, write);
  requires Perm(s[threadIdx.x], write);
@*/
__global__ void k(/*@unique<1>*/ int *out) {
  __shared__ int s[32];
  s[threadIdx.x] = 0;
  /*@
    requires Perm(s[threadIdx.x], write);
    requires s[threadIdx.x] == 0;
    kernel_invariant (\forall* int i; 0 <= i && i < 32; Perm({:s[i]:}, write));
    kernel_invariant threadIdx.x >= 0;
    kernel_invariant (\forall int i; 0 <= i && i < 32; {:s[i]:} >= 0);
  @*/
  __syncthreads();
  atomicAdd(&s[threadIdx.x / 2], 1);
  /*@
    ensures Perm(s[threadIdx.x], write) ** s[threadIdx.x] >= 0;
  @*/
  __syncthreads();
  //@ assert s[threadIdx.x] >= 0;
  out[blockIdx.x * 32 + threadIdx.x] = s[threadIdx.x];
}
"""

  // From the sample eigenvalues, where all threads set the flag to 1
  vercors should verify using silicon flags "--no-infer-heap-context-into-frame" in "Single variable in shared memory" cuda
    """#include <cooperative_groups.h>
#include <cuda_runtime.h>

namespace cg = cooperative_groups;

#define MAX_THREADS_BLOCK_SMALL_MATRIX 512

/*@
  extract_body
  kernel_dim 1;
  context blockDim.x == 512 && gridDim.x == 1;
  context left != NULL && \pointer_length(left) == 512 && right != NULL && \pointer_length(right) == 512;
  context converged != NULL && \pointer_length(converged) == 512;
  context Perm({:left[\gtid]:}, 1\2) ** Perm({:right[\gtid]:}, 1\2) ** Perm({:converged[\gtid]:}, write);
  requires threadIdx.x == 0 ==> Perm(all_threads_converged, write);
@*/
__global__ void bisectKernel(/*@unique<1>*/ const float *left, /*@unique<2>*/ const float *right, /*@unique<3>*/ int *converged)
{
    cg::thread_block cta = cg::this_thread_block();
    __shared__ unsigned int all_threads_converged;

    if (threadIdx.x == 0) all_threads_converged = 1;
    /*@
      requires threadIdx.x == 0 ==> Perm(all_threads_converged, write);
      kernel_invariant Perm(all_threads_converged, write);
    @*/
    cg::sync(cta);

    // from subdivideActiveInterval
    if (left[threadIdx.x] != right[threadIdx.x]) {
        atomicExch(&all_threads_converged, 0);
    }

    /*@
      ensures Perm(all_threads_converged, 1\512);
    @*/
    cg::sync(cta);

    // check if done
    if (1 == all_threads_converged) {
        converged[threadIdx.x] = 1;
    }
}
"""

  vercors should fail withCode "assignFieldFailed" using silicon flags "--no-infer-heap-context-into-frame" in "All threads write a single variable in shared memory" cuda
    """#include <cooperative_groups.h>
#include <cuda_runtime.h>

namespace cg = cooperative_groups;

#define MAX_THREADS_BLOCK_SMALL_MATRIX 512

/*@
  extract_body
  kernel_dim 1;
  context blockDim.x == 512 && gridDim.x == 1;
  context left != NULL && \pointer_length(left) == 512 && right != NULL && \pointer_length(right) == 512;
  context converged != NULL && \pointer_length(converged) == 512;
  context Perm({:left[\gtid]:}, 1\2) ** Perm({:right[\gtid]:}, 1\2) ** Perm({:converged[\gtid]:}, write);
  requires threadIdx.x == 0 ==> Perm(all_threads_converged, write);
@*/
__global__ void bisectKernel(/*@unique<1>*/ const float *left, /*@unique<2>*/ const float *right, /*@unique<3>*/ int *converged)
{
    cg::thread_block cta = cg::this_thread_block();
    __shared__ unsigned int all_threads_converged;

    all_threads_converged = 1;
    /*@
      requires threadIdx.x == 0 ==> Perm(all_threads_converged, write);
      kernel_invariant Perm(all_threads_converged, write);
    @*/
    cg::sync(cta);

    // from subdivideActiveInterval
    if (left[threadIdx.x] != right[threadIdx.x]) {
        atomicExch(&all_threads_converged, 0);
    }

    /*@
      ensures Perm(all_threads_converged, 1\512);
    @*/
    cg::sync(cta);

    // check if done
    if (1 == all_threads_converged) {
        converged[threadIdx.x] = 1;
    }
}
"""

  vercors should fail withCode "kernelPreFailed:perm" using silicon in "Every thread asks for the same shared memory" cuda
    """#include <cuda_runtime.h>
/*@
  extract_body
  kernel_dim 1;
  context blockDim.x == 32 && gridDim.x == 1;
  requires Perm(s[0], write);
@*/
__global__ void k() {
  __shared__ int s[1];
  s[0] = 1;
}
"""

  vercors should verify using silicon in "the number of a thread in its block, thread_rank" cuda
    """#include <cooperative_groups.h>
namespace cg = cooperative_groups;
/*@
  extract_body
  kernel_dim 2;
  context blockDim.x == 4 && blockDim.y == 2 && gridDim.x == 1 && gridDim.y == 1;
  context_everywhere a != NULL && \pointer_length(a) == 8;
  context threadIdx.x == 0 && threadIdx.y == 0 ==> Perm(a[0], write);
@*/
__global__ void k(int *a) {
  cg::thread_block cta = cg::this_thread_block();
  int r = cta.thread_rank();
  //@ assert r == threadIdx.x + 4 * threadIdx.y;
  if (cta.thread_rank() == 0) a[0] = 1;
}
"""

  vercors should fail withCode "assertFailed:false" using silicon in "thread_rank with the dimensions swapped" cuda
    """#include <cooperative_groups.h>
namespace cg = cooperative_groups;
/*@
  extract_body
  kernel_dim 2;
  context blockDim.x == 4 && blockDim.y == 2 && gridDim.x == 1 && gridDim.y == 1;
  context_everywhere a != NULL && \pointer_length(a) == 8;
  context threadIdx.x == 0 && threadIdx.y == 0 ==> Perm(a[0], write);
@*/
__global__ void k(int *a) {
  cg::thread_block cta = cg::this_thread_block();
  int r = cta.thread_rank();
  //@ assert r == threadIdx.y + 2 * threadIdx.x;
  if (cta.thread_rank() == 0) a[0] = 1;
}
"""

  // Without a trigger, the permissions of all threads cannot be found back.
  // That is an error in the contract of the kernel, and not a crash.
  vercors should fail withCode "kernelPreFailed:perm" using silicon in "a kernel with a quantified permission without a trigger" cuda
    """#include <cuda_runtime.h>
/*@
  kernel_dim 1;
  context blockDim.x == 32 && gridDim.x == 2;
  context_everywhere a != NULL && \pointer_length(a) == 128;
  requires (\forall* int j; 0 <= j && j < 2; Perm(a[\gtid + 64 * j], write));
@*/
__global__ void k(int* a) {
  a[blockIdx.x * blockDim.x + threadIdx.x] = 1;
}
"""

  vercors should verify using silicon in "a kernel with a quantified permission with a trigger" cuda
    """#include <cuda_runtime.h>
/*@
  kernel_dim 1;
  context blockDim.x == 32 && gridDim.x == 2;
  context_everywhere a != NULL && \pointer_length(a) == 128;
  context (\forall* int j; 0 <= j && j < 2; Perm({:a[\gtid + 64 * j]:}, write));
@*/
__global__ void k(int* a) {
  //@ assert perm(a[\gtid + 64 * 0]) == write;
  a[blockIdx.x * blockDim.x + threadIdx.x] = 1;
}
"""

  // Members of structs have a heap of their own, unless a pointer to them can
  // come from a cast. Memory from malloc is new, so its cast does not matter.
  vercors should verify using silicon in "an array of structs from malloc next to an array of int" cuda
    """#include <cuda_runtime.h>
#include <stdlib.h>
struct S { int x; int y; };

//@ exits \exit_status == 1;
void f() {
  S *s = (S*) malloc(4 * sizeof(S));
  int *q = (int*) malloc(4 * sizeof(int));
  if (s == NULL || q == NULL) exit(1);
  s[1].x = 1;
  s[2].y = 2;
  q[1] = 3;
  //@ assert s[1].x == 1 && s[2].y == 2 && q[1] == 3;
  free(q);
  free(s);
}
"""

  vercors should fail withCode "assertFailed:false" using silicon in "a pointer to the first member of a struct from malloc" cuda
    """#include <cuda_runtime.h>
#include <stdlib.h>
struct S { int x; int y; };

//@ exits \exit_status == 1;
void f() {
  S *s = (S*) malloc(1 * sizeof(S));
  if (s == NULL) exit(1);
  s[0].x = 1;
  int *q = (int*) s;
  *q = 3;
  //@ assert s[0].x == 1;
}
"""

  vercors should fail withCode "assertFailed:false" using silicon in "memory of malloc that is cast twice" cuda
    """#include <cuda_runtime.h>
#include <stdlib.h>
struct S { int x; int y; };

//@ exits \exit_status == 1;
void f() {
  int *q = (int*) (S*) malloc(1 * sizeof(S));
  if (q == NULL) exit(1);
  S *s = (S*) q;
  s->x = 1;
  *q = 3;
  //@ assert s->x == 1;
}
"""

  vercors should verify using silicon in "bit operation on an unsigned and a signed number, and abs of doubles" cuda
    """#include <cuda_runtime.h>
//@ requires 0 <= t && t < 128;
void f(unsigned int t) {
  const int VEC = 32;
  int vid = t & (VEC - 1);
  //@ assert vid == t % 32;
}
void g(double d, float e) {
  double a = abs(d);
  float b = abs(e);
  int c = abs(-3);
  //@ assert a >= 0 && b >= 0 && c == 3;
}
"""

  // C converts the negative number to a large one, which is not modelled here
  vercors should fail withCode "bitIntBounds" using silicon in "bit operation on an unsigned and a negative number" cuda
    """#include <cuda_runtime.h>
void neg() {
  unsigned int x = 12;
  int m = -8;
  unsigned int y = x | m;
  //@ assert y == -4;
}
"""

  // A synchronisation gives back what a predicate says that the stream has
  vercors should verify using silicon in "predicate with a view of a stream and a unique pointer" cuda
    """#include <cuda_runtime.h>
/*@
  resource in_stream(int s, unique<1> int* d, int n) =
    d != NULL ** \pointer_length(d) == n **
    (\forall* int i; 0 <= i && i < n; Perm({:\stream_view(s, d)[i]:}, write)) **
    (\forall int i; 0 <= i && i < n; {:\stream_view(s, d)[i]:} == 0);
@*/

/*@
  requires cuda_assume_streams_succeed() && cuda_assume_copies_succeed() && cuda_assume_launch_succeeds();
  context s > 0;
  context cuda_stream(s);
  requires n > 0 && d != NULL && \pointer_length(d) == n;
  requires (\forall* int i; 0 <= i && i < n; Perm({:d[i]:}, write));
  ensures in_stream(s, d, n);
@*/
void start(/*@ device @*/ /*@unique<1>*/ int* d, int n, cudaStream_t s) {
  cudaMemsetAsync(d, 0, n * sizeof(int), s);
  //@ fold in_stream(s, d, n);
}

/*@
  requires cuda_assume_streams_succeed() && cuda_assume_copies_succeed() && cuda_assume_launch_succeeds();
  context s > 0;
  context cuda_stream(s);
  context n > 0;
  requires in_stream(s, d, n);
  ensures d != NULL && \pointer_length(d) == n;
  ensures (\forall* int i; 0 <= i && i < n; Perm({:d[i]:}, write));
  ensures d[0] == 0;
@*/
void wait(/*@ device @*/ /*@unique<1>*/ int* d, int n, cudaStream_t s) {
  //@ unfold in_stream(s, d, n);
  cudaStreamSynchronize(s);
}
"""

  vercors should fail withCode "postFailed:false" using silicon in "predicate with a view of a stream and a unique pointer, wrong value" cuda
    """#include <cuda_runtime.h>
/*@
  resource in_stream(int s, unique<1> int* d, int n) =
    d != NULL ** \pointer_length(d) == n **
    (\forall* int i; 0 <= i && i < n; Perm({:\stream_view(s, d)[i]:}, write)) **
    (\forall int i; 0 <= i && i < n; {:\stream_view(s, d)[i]:} == 0);
@*/

/*@
  requires cuda_assume_streams_succeed() && cuda_assume_copies_succeed() && cuda_assume_launch_succeeds();
  context s > 0;
  context cuda_stream(s);
  requires n > 0 && d != NULL && \pointer_length(d) == n;
  requires (\forall* int i; 0 <= i && i < n; Perm({:d[i]:}, write));
  ensures in_stream(s, d, n);
@*/
void start(/*@ device @*/ /*@unique<1>*/ int* d, int n, cudaStream_t s) {
  cudaMemsetAsync(d, 0, n * sizeof(int), s);
  //@ fold in_stream(s, d, n);
}

/*@
  requires cuda_assume_streams_succeed() && cuda_assume_copies_succeed() && cuda_assume_launch_succeeds();
  context s > 0;
  context cuda_stream(s);
  context n > 0;
  requires in_stream(s, d, n);
  ensures d != NULL && \pointer_length(d) == n;
  ensures (\forall* int i; 0 <= i && i < n; Perm({:d[i]:}, write));
  ensures d[0] == 1;
@*/
void wait(/*@ device @*/ /*@unique<1>*/ int* d, int n, cudaStream_t s) {
  //@ unfold in_stream(s, d, n);
  cudaStreamSynchronize(s);
}
"""

  // The analysis of where permissions come from sees that a predicate can hold those of a stream
  vercors should verify using silicon in "predicate in a loop invariant with a view of a stream, and work" cuda
    """#include <cuda_runtime.h>
/*@
  resource data(bool launched, int s, unique<1> int* d, int n) =
    d != NULL ** \pointer_length(d) == n **
    (!launched ==> (\forall* int i; 0 <= i && i < n; Perm({:d[i]:}, write))) **
    (launched ==> (\forall* int i; 0 <= i && i < n; Perm({:\stream_view(s, d)[i]:}, write)));
@*/

/*@
  requires cuda_assume_streams_succeed() && cuda_assume_copies_succeed() && cuda_assume_launch_succeeds();
  context s > 0 && t > 0 && s != t;
  context cuda_stream(s) ** cuda_stream(t);
  requires data(false, s, d, 128);
  ensures data(true, s, d, 128);
@*/
void repeat(/*@ device @*/ /*@unique<1>*/ int* d, cudaStream_t s, cudaStream_t t) {
  /*@
    loop_invariant 0 <= j && j <= 10;
    loop_invariant cuda_stream(s) ** cuda_stream(t);
    loop_invariant data(j > 0, s, d, 128);
  @*/
  for (int j = 0; j < 10; j++) {
    //@ unfold data(j > 0, s, d, 128);
    cudaMemsetAsync(d, 0, 128 * sizeof(int), s);
    //@ fold data(true, s, d, 128);
  }
}
"""

  vercors should fail withCode "preFailed:perm" using silicon in "predicate in a loop invariant with a view of a stream, and work on another stream" cuda
    """#include <cuda_runtime.h>
/*@
  resource data(bool launched, int s, unique<1> int* d, int n) =
    d != NULL ** \pointer_length(d) == n **
    (!launched ==> (\forall* int i; 0 <= i && i < n; Perm({:d[i]:}, write))) **
    (launched ==> (\forall* int i; 0 <= i && i < n; Perm({:\stream_view(s, d)[i]:}, write)));
@*/

/*@
  requires cuda_assume_streams_succeed() && cuda_assume_copies_succeed() && cuda_assume_launch_succeeds();
  context s > 0 && t > 0 && s != t;
  context cuda_stream(s) ** cuda_stream(t);
  requires data(true, s, d, 128);
  ensures data(true, s, d, 128);
@*/
void repeat(/*@ device @*/ /*@unique<1>*/ int* d, cudaStream_t s, cudaStream_t t) {
  /*@
    loop_invariant 0 <= j && j <= 10;
    loop_invariant cuda_stream(s) ** cuda_stream(t);
    loop_invariant data(true, s, d, 128);
  @*/
  for (int j = 0; j < 10; j++) {
    //@ unfold data(true, s, d, 128);
    cudaMemsetAsync(d, 0, 128 * sizeof(int), t);
    //@ fold data(true, s, d, 128);
  }
}
"""

  // An event that the host waited for, and one that is recorded on an empty stream, hold nothing
  vercors should verify using silicon in "work after events that hold nothing" cuda
    """#include <cuda_runtime.h>
/*@
  requires cuda_assume_streams_succeed() && cuda_assume_copies_succeed() && cuda_assume_launch_succeeds();
  context s > 0;
  context cuda_stream(s);
  context d != NULL && \pointer_length(d) == 128;
  context (\forall* int i; 0 <= i && i < 128; Perm({:d[i]:}, write));
  ensures d[0] == 0;
@*/
void timed(/*@ device @*/ /*@unique<1>*/ int* d, cudaStream_t s) {
  cudaEvent_t start, stop;
  cudaEventCreate(&start);
  cudaEventCreate(&stop);
  cudaMemsetAsync(d, 0, 128 * sizeof(int), s);
  cudaStreamSynchronize(s);
  cudaEventRecord(start, s);
  cudaMemsetAsync(d, 0, 128 * sizeof(int), s);
  cudaEventRecord(stop, s);
  cudaEventSynchronize(stop);
  //@ assert d[0] == 0;
  float ms = 0.0f;
  cudaEventElapsedTime(&ms, start, stop);
  cudaMemsetAsync(d, 0, 128 * sizeof(int), s);
  cudaStreamSynchronize(s);
  cudaEventDestroy(start);
  cudaEventDestroy(stop);
}
"""

  vercors should fail withCode "ptrPerm" using silicon in "work after events that hold nothing, host does not wait" cuda
    """#include <cuda_runtime.h>
/*@
  requires cuda_assume_streams_succeed() && cuda_assume_copies_succeed() && cuda_assume_launch_succeeds();
  context s > 0;
  context cuda_stream(s);
  context d != NULL && \pointer_length(d) == 128;
  context (\forall* int i; 0 <= i && i < 128; Perm({:d[i]:}, write));
  ensures d[0] == 0;
@*/
void timed(/*@ device @*/ /*@unique<1>*/ int* d, cudaStream_t s) {
  cudaEvent_t start, stop;
  cudaEventCreate(&start);
  cudaEventCreate(&stop);
  cudaMemsetAsync(d, 0, 128 * sizeof(int), s);
  cudaStreamSynchronize(s);
  cudaEventRecord(start, s);
  cudaMemsetAsync(d, 0, 128 * sizeof(int), s);
  cudaEventRecord(stop, s);
  //@ assert d[0] == 0;
  float ms = 0.0f;
  cudaEventElapsedTime(&ms, start, stop);
  cudaMemsetAsync(d, 0, 128 * sizeof(int), s);
  cudaStreamSynchronize(s);
  cudaEventDestroy(start);
  cudaEventDestroy(stop);
}
"""

  vercors should verify using silicon in "a free of the null pointer, which does nothing" cuda
    """#include <cuda_runtime.h>
//@ context d != NULL && \pointer_length(d) == 128;
//@ context (\forall* int i; 0 <= i && i < 128; Perm({:d[i]:}, write));
//@ ensures (\forall int i; 0 <= i && i < 128; {:d[i]:} == \old(d[i]));
void freeNull(/*@ device @*/ /*@unique<1>*/ int* d) {
  cudaFree(0);
  cudaFree(NULL);
}
"""

  vercors should error withCode "unsupportedCudaRuntimeCall" in "a free of an integer that is not the null pointer" cuda
    """#include <cuda_runtime.h>
void freeInteger() {
  int n = 0;
  cudaFree(n);
}
"""

  vercors should fail withCode "ptrFreePerm" using silicon in "a free of a device array without permission" cuda
    """#include <cuda_runtime.h>
//@ requires d != NULL && \pointer_length(d) == 128 && \pointer_block_offset(d) == 0;
void freeOther(/*@ device @*/ /*@unique<1>*/ int* d) {
  cudaFree(0);
  cudaFree(d);
}
"""

  vercors should verify using silicon flag "--opaque-bitwise-operators" in "the negation of an unsigned number" cuda
    """#include <cuda_runtime.h>
//@ requires 0 <= g && g < 4294967296 && 0 <= h && h < 4294967296;
void negate(unsigned int g, unsigned int h) {
  unsigned int one = 1;
  unsigned int m = -one;
  //@ assert m == 4294967295;
  unsigned int zero = 0;
  unsigned int n = -zero;
  //@ assert n == 0;
  unsigned int k = -(g & 1);
  //@ assert k == 0 || k == 4294967295;
  h ^= k;
  //@ assert 0 <= h && h < 4294967296;
  unsigned int c = -1U;
  //@ assert c == 4294967295;
  // In a specification, numbers have no bounds
  //@ assert -one < 0;
  int i = 1;
  int j = -i;
  //@ assert j == -1;
}
"""

  vercors should fail withCode "assertFailed:false" using silicon in "the negation of an unsigned number, which is not negative" cuda
    """#include <cuda_runtime.h>
void negate() {
  unsigned int one = 1;
  unsigned int m = -one;
  //@ assert m == -1;
}
"""

  vercors should verify using silicon flag "--opaque-bitwise-operators" in "a mask that rounds down to a multiple of a power of two" cuda
    """#include <cuda_runtime.h>
//@ requires 0 <= x && x <= 50000000 && 0 <= y && y < 4294967296;
void roundDown(int x, unsigned int y) {
  int a = x & 0xffffff00;
  //@ assert a == x - x % 256;
  int b = x & ~3;
  //@ assert b == x - x % 4;
  unsigned int c = y & ~15U;
  //@ assert c == y - y % 16;
}
"""

  vercors should fail withCode "assertFailed:false" using silicon flag "--opaque-bitwise-operators" in "a mask that rounds down to a multiple of a power of two, wrong power" cuda
    """#include <cuda_runtime.h>
//@ requires 0 <= x && x <= 50000000;
void roundDown(int x) {
  int a = x & 0xffffff00;
  //@ assert a == x - x % 512;
}
"""

  vercors should verify using silicon in "the literal 0 as a null pointer in a cast" cuda
    """#include <cuda_runtime.h>
void nullPointer() {
  int *p = (int *)0;
  //@ assert p == NULL;
}
"""

  vercors should fail withCode "ptrNull" using silicon in "a read of the null pointer from a cast" cuda
    """#include <cuda_runtime.h>
int nullPointer() {
  int *p = (int *)0;
  return p[0];
}
"""

  vercors should verify using silicon flag "--no-dead-code-check" in "a local struct for a function, in a program with streams" cuda
    """#include <cuda_runtime.h>
struct Work { int id; int done; };
//@ context w != NULL ** Perm(w->id, 1\2) ** Perm(w->done, write);
//@ ensures w->done == 1;
void fill(Work *w) { w->done = 1; }
int main() {
  Work w;
  w.id = 42;
  w.done = 0;
  cudaStream_t stream;
  if (cudaStreamCreate(&stream) != cudaSuccess) return 1;
  fill(&w);
  //@ assert w.done == 1;
  if (cudaStreamSynchronize(stream) != cudaSuccess) return 1;
  cudaStreamDestroy(stream);
  return 0;
}
"""

  vercors should error withCode "streamUnsupportedContract" in "a struct with a pointer for a host function on a stream" cuda
    """// vercors-only: a limit of VerCors
#include <cuda_runtime.h>
#include <stdlib.h>
struct Work { int id; int *h; bool success; };
/*@
  context w != NULL;
  context Perm(w->id, 1\2) ** Perm(w->h, 1\2) ** Perm(w->success, write);
  context w->h != NULL && \pointer_length(w->h) == 100;
  context (\forall* int i; 0 <= i && i < 100; Perm({:w->h[i]:}, 1\2));
  ensures w->success;
  decreases;
@*/
void CUDART_CB post(Work *w) { w->success = true; }
int main() {
  Work w;
  w.id = 42;
  w.success = false;
  if (cudaMallocHost((void **)&w.h, 100 * sizeof(int)) != cudaSuccess) return 1;
  cudaStream_t stream;
  if (cudaStreamCreate(&stream) != cudaSuccess) return 1;
  if (cudaLaunchHostFunc(stream, (cudaHostFn_t)post, &w) != cudaSuccess) return 1;
  if (cudaStreamSynchronize(stream) != cudaSuccess) return 1;
  //@ assert w.success;
  cudaStreamDestroy(stream);
  cudaFreeHost(w.h);
  return 0;
}
"""

  vercors should fail withCode "streamUsesLocal" using silicon flag "--no-dead-code-check" in "a stream that uses an array in a struct after its scope" cuda
    """#include <cuda_runtime.h>
struct Work { int id; int a[8]; };
//@ context w != NULL ** Perm(w->id, write);
void fill(Work *w) { w->id = 1; }
int main() {
  /*@unique<1>*/ int *d;
  if (cudaMalloc((void **)&d, 8 * sizeof(int)) != cudaSuccess) return 1;
  cudaStream_t stream;
  if (cudaStreamCreate(&stream) != cudaSuccess) return 1;
  {
    Work w;
    w.id = 1;
    if (cudaMemcpyAsync(d, w.a, 8 * sizeof(int), cudaMemcpyHostToDevice, stream) != cudaSuccess) return 1;
    //SYNC
  }
  if (cudaStreamSynchronize(stream) != cudaSuccess) return 1;
  return 0;
}
"""

  vercors should verify using silicon flag "--no-dead-code-check" in "a stream that uses an array in a struct within its scope" cuda
    """// vercors-only: helper_cuda.h
#include <cuda_runtime.h>
#include <helper_cuda.h>
struct Work { int id; int a[8]; };
//@ context w != NULL ** Perm(w->id, write);
void fill(Work *w) { w->id = 1; }
//@ exits \exit_status == 1;
int main() {
  /*@unique<1>*/ int *d;
  if (cudaMalloc((void **)&d, 8 * sizeof(int)) != cudaSuccess) return 1;
  cudaStream_t stream;
  if (cudaStreamCreate(&stream) != cudaSuccess) return 1;
  {
    Work w;
    fill(&w);
    checkCudaErrors(cudaMemcpyAsync(d, w.a, 8 * sizeof(int), cudaMemcpyHostToDevice, stream));
    checkCudaErrors(cudaStreamSynchronize(stream));
  }
  if (cudaStreamSynchronize(stream) != cudaSuccess) return 1;
  return 0;
}
"""

  vercors should error withCode "streamUsesLocal" in "a stream that uses an array in a struct that is a parameter" cuda
    """// vercors-only: nvcc does not see that the copy may read w too late
#include <cuda_runtime.h>
struct Work { int id; int a[8]; };
/*@
  requires cuda_stream(stream) ** d != NULL ** \pointer_length(d) == 8;
  requires stream > 0;
  requires (\forall* int i; 0 <= i && i < 8; Perm({:d[i]:}, write));
  requires Perm(w.a, 1\2);
  requires w.a != NULL ** \pointer_length(w.a) == 8;
  requires (\forall* int i; 0 <= i && i < 8; Perm({:w.a[i]:}, write));
@*/
void start(/*@ device @*/ /*@unique<1>*/ int *d, Work w, cudaStream_t stream) {
  cudaMemcpyAsync(d, w.a, 8 * sizeof(int), cudaMemcpyHostToDevice, stream);
}
"""

  vercors should fail withCode "streamUsesLocal" using silicon flag "--no-dead-code-check" in "a stream that uses one of two local arrays after their scope" cuda
    """#include <cuda_runtime.h>
/*@
  requires cuda_stream(stream) ** d != NULL ** \pointer_length(d) == 8;
  requires stream > 0;
  requires (\forall* int i; 0 <= i && i < 8; Perm({:d[i]:}, write));
@*/
void start(/*@ device @*/ /*@unique<1>*/ int *d, cudaStream_t stream, bool c) {
  int x[8];
  int y[8];
  cudaMemcpyAsync(d, c ? x : y, 8 * sizeof(int), cudaMemcpyHostToDevice, stream);
}
"""

  vercors should error withCode "streamUsesLocal" in "a stream that uses one of two arrays in a parameter" cuda
    """// vercors-only: nvcc does not see that the copy may read w too late
#include <cuda_runtime.h>
struct Work { int a[8]; int b[8]; };
/*@
  requires cuda_stream(stream) ** d != NULL ** \pointer_length(d) == 8;
  requires stream > 0;
  requires (\forall* int i; 0 <= i && i < 8; Perm({:d[i]:}, write));
  requires Perm(w.a, 1\2) ** Perm(w.b, 1\2);
  requires w.a != NULL ** \pointer_length(w.a) == 8;
  requires w.b != NULL ** \pointer_length(w.b) == 8;
  requires (\forall* int i; 0 <= i && i < 8; Perm({:w.a[i]:}, write));
  requires (\forall* int i; 0 <= i && i < 8; Perm({:w.b[i]:}, write));
@*/
void start(/*@ device @*/ /*@unique<1>*/ int *d, cudaStream_t stream, bool c, Work w) {
  cudaMemcpyAsync(d, c ? w.a : w.b, 8 * sizeof(int), cudaMemcpyHostToDevice, stream);
}
"""

  vercors should fail withCode "streamUsesLocal" using silicon flag "--no-dead-code-check" in "a stream that uses a local array of a loop after a break" cuda
    """#include <cuda_runtime.h>
/*@
  requires cuda_stream(stream) ** d != NULL ** \pointer_length(d) == 8;
  requires stream > 0;
  requires (\forall* int i; 0 <= i && i < 8; Perm({:d[i]:}, write));
@*/
void start(/*@ device @*/ /*@unique<1>*/ int *d, cudaStream_t stream, bool c) {
  /*@
    loop_invariant i == 0;
    loop_invariant cuda_stream(stream);
    loop_invariant (\forall* int i; 0 <= i && i < 8; Perm({:d[i]:}, write));
  @*/
  for (int i = 0; i < 1; i++) {
    int x[8];
    cudaMemcpyAsync(d, x, 8 * sizeof(int), cudaMemcpyHostToDevice, stream);
    break;
  }
}
"""

  vercors should verify using silicon flag "--no-dead-code-check" in "a break after a stream is done with a local array of the loop" cuda
    """#include <cuda_runtime.h>
#include <stdlib.h>
/*@
  requires cuda_stream(stream) ** d != NULL ** \pointer_length(d) == 8;
  requires stream > 0;
  requires (\forall* int i; 0 <= i && i < 8; Perm({:d[i]:}, write));
@*/
//@ exits \exit_status == 1;
void start(/*@ device @*/ /*@unique<1>*/ int *d, cudaStream_t stream, bool c) {
  /*@
    loop_invariant i == 0;
    loop_invariant cuda_stream(stream);
    loop_invariant (\forall* int i; 0 <= i && i < 8; Perm({:d[i]:}, write));
  @*/
  for (int i = 0; i < 1; i++) {
    int x[8];
    cudaMemcpyAsync(d, x, 8 * sizeof(int), cudaMemcpyHostToDevice, stream);
    if (cudaStreamSynchronize(stream) != cudaSuccess) exit(1);
    break;
  }
}
"""

  vercors should error withCode "unsupportedExit" in "A kernel cannot have an exits clause" cuda
"""
#include <cuda_runtime.h>
#include <stdlib.h>
/*@ kernel_dim 1; requires Perm(p[\gtid], write); exits true; @*/
__global__ void k(int *p) { exit(1); }
"""

  vercors should verify using silicon in "A CUDA call that fails stops the program with status 1" cuda
"""
#include <cuda_runtime.h>
#include <stdlib.h>
//@ ensures status == 0;
//@ exits \exit_status == 1;
void check(cudaError_t status) { if (status != cudaSuccess) exit(1); }
//@ ensures \result == 0;
//@ exits \exit_status == 1;
int main() {
  int *h = (int*) malloc(100 * sizeof(int));
  if (h == NULL) exit(EXIT_FAILURE);
  int *d;
  check(cudaMalloc((void**) &d, 100 * sizeof(int)));
  check(cudaMemset(d, 0, 100 * sizeof(int)));
  check(cudaMemcpy(h, d, 100 * sizeof(int), cudaMemcpyDeviceToHost));
  return 0;
}
"""

  vercors should fail withCode "exitsFailed:false" using silicon in "A CUDA call that fails does not stop the program with status 0" cuda
"""
#include <cuda_runtime.h>
#include <stdlib.h>
//@ ensures status == 0;
//@ exits \exit_status == 1;
void check(cudaError_t status) { if (status != cudaSuccess) exit(1); }
//@ ensures \result == 0;
//@ exits \exit_status == 0;
int main() {
  int *h = (int*) malloc(100 * sizeof(int));
  if (h == NULL) exit(EXIT_FAILURE);
  int *d;
  check(cudaMalloc((void**) &d, 100 * sizeof(int)));
  check(cudaMemset(d, 0, 100 * sizeof(int)));
  check(cudaMemcpy(h, d, 100 * sizeof(int), cudaMemcpyDeviceToHost));
  return 0;
}
"""

  vercors should fail withCode "assertFailed:false" using silicon flags("--check-integer-bounds", "--target", "x86_64-linux-unknown") in "A negative int compared with threadIdx.x becomes a large number" cuda
"""
#include <cuda_runtime.h>
//@ extract_body kernel_dim 1;
__global__ void k() { int x = -1; bool b = x < threadIdx.x; /*@ assert b; @*/ }
"""

  vercors should verify using silicon flags("--check-integer-bounds", "--target", "x86_64-linux-unknown") in "A negative int compared with threadIdx.x as an int" cuda
"""
#include <cuda_runtime.h>
//@ extract_body kernel_dim 1;
__global__ void k() { int x = -1; bool b = x < (int) threadIdx.x; /*@ assert b; @*/ }
"""

  vercors should fail withCode "assignFieldFailed" using silicon in "a local array of a kernel that is used after its block" cuda
"""
#include <cuda.h>
/*@
  extract_body
  kernel_dim 1;
@*/
__global__ void k() {
  int *q;
  { int t[3]; q = t; }
  q[0] = 1;
}
"""
}
