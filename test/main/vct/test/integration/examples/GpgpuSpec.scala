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

  vercors should verify using silicon example "concepts/gpgpu/dynamic_shared_cuda.cu"
  vercors should verify using silicon example "concepts/gpgpu/dynamic_shared_opencl.cl"
  vercors should verify using silicon example "concepts/gpgpu/static_shared_cuda.cu"
  vercors should verify using silicon example "concepts/gpgpu/static_shared_opencl.cl"

  vercors should verify using silicon example "concepts/gpgpu/global_fence_opencl.cl"

  vercors should verify using silicon flags("--prover-config:smt.arith.solver=6") example "concepts/gpgpu/prefixsum-drf.pvl"
  vercors should verify using silicon flags("--prover-config:smt.arith.solver=6") example "concepts/gpgpu/summation-kernel-1.pvl"

  vercors should fail withCode "preFailed:perm" using silicon example "concepts/gpgpu/atomic_fail-1.cu"
  vercors should fail withCode "ptrPerm" using silicon example "concepts/gpgpu/atomic_fail-2.cu"

  vercors should verify using silicon example "concepts/gpgpu/xswap.cl"
  vercors should verify using silicon example "concepts/gpgpu/xtrsv.cl"

  vercors should error withCode "wrongGPUDimension" in "Wrong gpu dimension" c """
#include <opencl.h>


/*@
  context get_local_size(4) == 32;
@*/
__kernel void addArrays(__global int* a) {
    return;
}
    """

  vercors should fail withCode "postExtractedKernelFailed:false" using silicon in "Extract false post" c
    """
 #include <opencl.h>

/*@ extract_body
  context get_work_dim() == 1 && get_local_size(0) == 1 && get_num_groups(0) == 1;
  context a != NULL && \pointer_length(a) >= 1;
  context Perm({:a[0]:}, write);
  requires a[0] == 0;
  ensures a[0] == 1; @*/
__kernel void addArrays(__global int* a, int size) {
    int tid = get_global_id(0);
    a[tid] += 2;
}
      """

  vercors should fail withCode "postExtractedKernelFailed:false,postExtractedKernelUnsatisfiable" using silicon in "Extracted kernel with an unsatisfiable postcondition" c
    """
#include <opencl.h>

/*@ extract_body
  context get_local_size(0) == 32 && get_local_size(1) == 1 && get_local_size(2) == 1;
  context get_num_groups(0) == 10 && get_num_groups(1) == 1 && get_num_groups(2) == 1;
  context a != NULL && \pointer_length(a) >= get_local_size(0)*get_num_groups(0);
  context Perm({:a[\gtid]:}, write);
  ensures {:a[\gtid]:} > 0 && {:a[\gtid]:} < 0;
@*/
__kernel void f(__global int* a) {
    int tid = get_global_id(0);
    a[tid] = tid;
}
      """


  vercors should fail withCode "callDecreasesFailed" using silicon in "Nondecreasing kernel with extracted body" c
    """
#include <opencl.h>
#include <stdlib.h>

//@ extract_body
/*@
  context get_local_size(0) == 1 && get_num_groups(0) == 1;
  context get_local_size(1) == 1 && get_num_groups(1) == 1;
  context get_local_size(2) == 1 && get_num_groups(2) == 1;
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
  // https://github.com/utwente-fmt/vercors/issues/852
  // vercors should verify using silicon example "concepts/gpgpu/GPGPU-Example-updates.cu"
  // https://github.com/utwente-fmt/vercors/issues/856
  // vercors should verify using silicon example "concepts/gpgpu/GPGPU-Example.cu"
  // vercors should verify using silicon example "concepts/gpgpu/opencl.c"
  // vercors should verify using silicon example "concepts/gpgpu/opencl_incr.c"
  // vercors should verify using silicon example "concepts/gpgpu/simple-ltid.cu"

  // The contract of a barrier is checked for all threads at once. A local that
  // differs between threads would have the value of one thread for all of them
  vercors should error withCode "barrierContractUsesLocal" in "A barrier contract with a local that differs between threads" c
"""
#include <cuda.h>
/*@
  context blockDim.x == 2 && blockDim.y == 1 && blockDim.z == 1;
  context gridDim.x == 1 && gridDim.y == 1 && gridDim.z == 1;
  context a != NULL && \pointer_length(a) == 2;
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

  vercors should fail withCode "kernelNotInjective" using silicon in "A barrier contract that gives all threads the same permission through a local" c
"""
#include <cuda.h>
/*@
  context blockDim.x == 2 && blockDim.y == 1 && blockDim.z == 1;
  context gridDim.x == 1 && gridDim.y == 1 && gridDim.z == 1;
  context a != NULL && \pointer_length(a) == 1;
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
  vercors should verify using silicon in "A barrier contract with locals that are the index of the thread" c
"""
#include <cuda.h>
/*@
  context blockDim.x == 2 && blockDim.y == 1 && blockDim.z == 1;
  context gridDim.x == 1 && gridDim.y == 1 && gridDim.z == 1;
  context a != NULL && \pointer_length(a) == 2;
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

  vercors should verify using silicon in "A barrier that keeps what a thread knows with its locals" c
"""
#include <cuda.h>
/*@
  context blockDim.x == 2 && blockDim.y == 1 && blockDim.z == 1;
  context gridDim.x == 1 && gridDim.y == 1 && gridDim.z == 1;
  context a != NULL && \pointer_length(a) == 2;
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

  vercors should fail withCode "inconsistent:false" using silicon in "What a thread knows with its locals does not hold for the other threads" c
"""
#include <cuda.h>
/*@
  context blockDim.x == 2 && blockDim.y == 1 && blockDim.z == 1;
  context gridDim.x == 1 && gridDim.y == 1 && gridDim.z == 1;
  context a != NULL && \pointer_length(a) == 2;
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

  // Not all threads reach the barrier
  vercors should error withCode "divergentBarrier" in "Barrier after a loop that threads leave at different moments" c
"""
#include <cuda.h>
/*@
  context blockDim.x == 2 && blockDim.y == 1 && blockDim.z == 1;
  context gridDim.x == 1 && gridDim.y == 1 && gridDim.z == 1;
  context a != NULL && \pointer_length(a) == 2;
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

  vercors should error withCode "divergentBarrier" in "Barrier under a local that is changed through a pointer" c
"""
#include <cuda.h>
/*@
  context blockDim.x == 2 && blockDim.y == 1 && blockDim.z == 1;
  context gridDim.x == 1 && gridDim.y == 1 && gridDim.z == 1;
  context a != NULL && \pointer_length(a) == 2;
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

  vercors should error withCode "divergentBarrier" in "Barrier in a loop that some threads leave with a return after it" c
"""
#include <cuda.h>
/*@
  context blockDim.x == 2 && blockDim.y == 1 && blockDim.z == 1;
  context gridDim.x == 1 && gridDim.y == 1 && gridDim.z == 1;
  context a != NULL && \pointer_length(a) == 2;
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

  vercors should error withCode "divergentBarrier" in "Barrier under a local that is assigned in a conditional expression" c
"""
#include <cuda.h>
/*@
  context blockDim.x == 2 && blockDim.y == 1 && blockDim.z == 1;
  context gridDim.x == 1 && gridDim.y == 1 && gridDim.z == 1;
  context a != NULL && \pointer_length(a) == 2;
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

  vercors should error withCode "divergentBarrier" in "Barrier under the number of iterations of a loop" c
"""
#include <cuda.h>
/*@
  context blockDim.x == 2 && blockDim.y == 1 && blockDim.z == 1;
  context gridDim.x == 1 && gridDim.y == 1 && gridDim.z == 1;
  context a != NULL && \pointer_length(a) == 2;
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

  vercors should verify using silicon in "Barrier in a loop that all threads leave at the same moment" c
"""
#include <cuda.h>
/*@
  context blockDim.x == 2 && blockDim.y == 1 && blockDim.z == 1;
  context gridDim.x == 1 && gridDim.y == 1 && gridDim.z == 1;
  context a != NULL && \pointer_length(a) == 2;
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

  // A return ends the thread, which must then satisfy its postcondition
  vercors should fail withCode "postFailed:perm" using silicon in "A return in a kernel does not skip the postcondition" c
"""
#include <cuda.h>
/*@
  context blockDim.x == 2 && blockDim.y == 1 && blockDim.z == 1;
  context gridDim.x == 1 && gridDim.y == 1 && gridDim.z == 1;
  context a != NULL && \pointer_length(a) == 2;
  requires Perm(a[threadIdx.x], write) ** a[threadIdx.x] == 1;
  ensures Perm(a[0], 1\2) ** Perm(a[1], 1\2) ** (a[0] == 1 || a[1] == 1);
@*/
__global__ void k(int* a) { a[threadIdx.x] = 0; return; }
"""

  vercors should verify using silicon in "Early returns in a kernel" c
"""
#include <cuda.h>
/*@
  extract_body
  context blockDim.x == 32 && blockDim.y == 1 && blockDim.z == 1;
  context gridDim.x == 1 && gridDim.y == 1 && gridDim.z == 1;
  context a != NULL && \pointer_length(a) == 32;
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
}
