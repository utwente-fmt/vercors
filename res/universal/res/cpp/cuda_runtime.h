#ifndef CUDA_RUNTIME_H
#define CUDA_RUNTIME_H

// CUDA runtime API for the C++ frontend of VerCors.
// Host and device memory are modelled as one heap.

#include <stddef.h>
#include <stdio.h>
#include <vector_types.h>
#include <vector_functions.h>

// Kernel syntax
#define __global__ __cuda_kernel__
#define __shared__ __vercors_local_memory__
// Functions for the device or the host. Host and device share one heap in
// VerCors; host code may not access device memory, see `device`.
#define __device__ __vercors_device_function__
#define __host__ __vercors_host_function__
#define __forceinline__
#define __noinline__
#define __restrict__

#define __syncthreads() __vercors_barrier__(__vercors_local_mem_fence__ | __vercors_global_mem_fence__)

// Atomic operations: atomically update tgt[0] and return its old value. They
// can only be used in a kernel, and the memory they update must be in the
// kernel invariant. In the second argument of __vercors_atomic_update__,
// (tgt)[0] is the old value. Ghost code in a `then` on val runs inside the
// atomic; for atomicMin, atomicMax and atomicCAS, val (or cmp) may be
// evaluated twice.
#define atomicAdd(tgt, val) __vercors_atomic_update__((tgt)[0], (tgt)[0] + (val))
#define atomicSub(tgt, val) __vercors_atomic_update__((tgt)[0], (tgt)[0] - (val))
#define atomicExch(tgt, val) __vercors_atomic_update__((tgt)[0], (val))
#define atomicMin(tgt, val) __vercors_atomic_update__((tgt)[0], (tgt)[0] < (val) ? (tgt)[0] : (val))
#define atomicMax(tgt, val) __vercors_atomic_update__((tgt)[0], (tgt)[0] > (val) ? (tgt)[0] : (val))
#define atomicCAS(tgt, cmp, val) __vercors_atomic_update__((tgt)[0], (tgt)[0] == (cmp) ? (val) : (tgt)[0])
#define atomicAnd(tgt, val) __vercors_atomic_update__((tgt)[0], (tgt)[0] & (val))
#define atomicOr(tgt, val) __vercors_atomic_update__((tgt)[0], (tgt)[0] | (val))
#define atomicXor(tgt, val) __vercors_atomic_update__((tgt)[0], (tgt)[0] ^ (val))

#define cudaError_t int
#define cudaSuccess 0

#define cudaMemcpyKind int
#define cudaMemcpyHostToHost 0
#define cudaMemcpyHostToDevice 1
#define cudaMemcpyDeviceToHost 2
#define cudaMemcpyDeviceToDevice 3
#define cudaMemcpyDefault 4

// cudaMalloc(&p, n * sizeof(T)) allocates n elements of T in p; it does not fail.
cudaError_t cudaMalloc(void** devPtr, size_t size);

// cudaFree(p) frees p, like free.
cudaError_t cudaFree(void* devPtr);

// cudaMemcpy(dst, src, n * sizeof(T), kind) copies n elements of T, see __vercors_cuda_memcpy.
cudaError_t cudaMemcpy(void* dst, void* src, size_t count, int kind);

// Kernel launches are synchronous in VerCors, so this does nothing. The
// status of the calls of the runtime is unknown: VerCors does not model
// errors of the device, so that the usual checks of errors are reachable.
cudaError_t cudaDeviceSynchronize();

cudaError_t cudaGetLastError();

cudaError_t cudaPeekAtLastError();

// The message of an error; VerCors does not model its contents.
const char* cudaGetErrorString(cudaError_t error);

// cudaMemset(p, value, n * sizeof(T)) sets the bytes of n elements of T to
// value; with value 0, every element is 0.
cudaError_t cudaMemset(void* devPtr, int value, size_t count);

// Device functions of CUDA's math library
//@ ensures \result == (a < b ? a : b);
int min(int a, int b);
//@ ensures \result == (a > b ? a : b);
int max(int a, int b);
//@ ensures \result == (a < b ? a : b);
float min(float a, float b);
//@ ensures \result == (a > b ? a : b);
float max(float a, float b);
//@ ensures \result == (a < b ? a : b);
float fminf(float a, float b);
//@ ensures \result == (a > b ? a : b);
float fmaxf(float a, float b);
//@ ensures \result == (a < 0 ? -a : a);
int abs(int a);
//@ ensures \result == (a < 0 ? -a : a);
float fabsf(float a);

/*@
  requires n >= 0;
  requires 0 <= kind && kind <= 4;
  context n > 0 ==> dst != NULL ** src != NULL;
  context n > 0 ==> \pointer_length(dst) >= n ** \pointer_length(src) >= n;
  context (\forall* int i; 0 <= i && i < n; Perm({:dst[i]:}, write));
  context (\forall* int i; 0 <= i && i < n; Perm({:src[i]:}, 1\2));
  ensures (\forall int i; 0 <= i && i < n; {:dst[i]:} == src[i]);
@*/
void __vercors_cuda_memcpy(int* dst, int* src, int n, int kind);

/*@
  requires n >= 0;
  requires 0 <= kind && kind <= 4;
  context n > 0 ==> dst != NULL ** src != NULL;
  context n > 0 ==> \pointer_length(dst) >= n ** \pointer_length(src) >= n;
  context (\forall* int i; 0 <= i && i < n; Perm({:dst[i]:}, write));
  context (\forall* int i; 0 <= i && i < n; Perm({:src[i]:}, 1\2));
  ensures (\forall int i; 0 <= i && i < n; {:dst[i]:} == src[i]);
@*/
void __vercors_cuda_memcpy(unsigned int* dst, unsigned int* src, int n, int kind);

/*@
  requires n >= 0;
  requires 0 <= kind && kind <= 4;
  context n > 0 ==> dst != NULL ** src != NULL;
  context n > 0 ==> \pointer_length(dst) >= n ** \pointer_length(src) >= n;
  context (\forall* int i; 0 <= i && i < n; Perm({:dst[i]:}, write));
  context (\forall* int i; 0 <= i && i < n; Perm({:src[i]:}, 1\2));
  ensures (\forall int i; 0 <= i && i < n; {:dst[i]:} == src[i]);
@*/
void __vercors_cuda_memcpy(float* dst, float* src, int n, int kind);

/*@
  requires n >= 0;
  requires 0 <= kind && kind <= 4;
  context n > 0 ==> dst != NULL ** src != NULL;
  context n > 0 ==> \pointer_length(dst) >= n ** \pointer_length(src) >= n;
  context (\forall* int i; 0 <= i && i < n; Perm({:dst[i]:}, write));
  context (\forall* int i; 0 <= i && i < n; Perm({:src[i]:}, 1\2));
  ensures (\forall int i; 0 <= i && i < n; {:dst[i]:} == src[i]);
@*/
void __vercors_cuda_memcpy(double* dst, double* src, int n, int kind);

/*@
  requires n >= 0;
  requires 0 <= kind && kind <= 4;
  context n > 0 ==> dst != NULL ** src != NULL;
  context n > 0 ==> \pointer_length(dst) >= n ** \pointer_length(src) >= n;
  context (\forall* int i; 0 <= i && i < n; Perm({:dst[i]:}, write));
  context (\forall* int i; 0 <= i && i < n; Perm({:src[i]:}, 1\2));
  ensures (\forall int i; 0 <= i && i < n; {:dst[i]:} == src[i]);
@*/
void __vercors_cuda_memcpy(char* dst, char* src, int n, int kind);

/*@
  requires n >= 0;
  requires 0 <= kind && kind <= 4;
  context n > 0 ==> dst != NULL ** src != NULL;
  context n > 0 ==> \pointer_length(dst) >= n ** \pointer_length(src) >= n;
  context (\forall* int i; 0 <= i && i < n; Perm({:dst[i]:}, write));
  context (\forall* int i; 0 <= i && i < n; Perm({:src[i]:}, 1\2));
  ensures (\forall int i; 0 <= i && i < n; {:dst[i]:} == src[i]);
@*/
void __vercors_cuda_memcpy(long* dst, long* src, int n, int kind);

#endif
