#ifndef CUDA_RUNTIME_H
#define CUDA_RUNTIME_H

// CUDA runtime API for the C++ frontend of VerCors.
// Host and device memory are modelled as one heap.

// The real cuda_runtime.h also makes these available
#include <stddef.h>
#include <stdio.h>
#include <stdlib.h>
#include <math.h>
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

// The version of the CUDA runtime that VerCors models (12.4)
#define CUDART_VERSION 12040

#define cudaError_t int
#define cudaSuccess 0
// Some error codes, with their values in CUDA. VerCors does not model when
// they occur: a status is an unknown value.
#define cudaErrorInvalidValue 1
#define cudaErrorMemoryAllocation 2
#define cudaErrorNotReady 600
#define cudaErrorAssert 710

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

// Pinned host memory: cudaMallocHost(&p, n * sizeof(T)) allocates n elements
// of T in p, as cudaMalloc; the flags do not matter for verification.
#define cudaHostAllocDefault 0
#define cudaHostAllocPortable 1
#define cudaHostAllocMapped 2
cudaError_t cudaMallocHost(void** ptr, size_t size, unsigned int flags = 0);
cudaError_t cudaHostAlloc(void** ptr, size_t size, unsigned int flags);
cudaError_t cudaFreeHost(void* ptr);

// Mapped (zero-copy) host memory: there is one heap in VerCors, so the device
// pointer of host memory is the host pointer itself.
#define cudaDeviceMapHost 8
#define cudaHostRegisterDefault 0
#define cudaHostRegisterMapped 2
cudaError_t cudaSetDeviceFlags(unsigned int flags);
cudaError_t cudaHostGetDevicePointer(void** pDevice, void* pHost, unsigned int flags);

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

// Devices. VerCors models one device whose properties are unknown: a query
// gives an unknown value (and status).
cudaError_t cudaSetDevice(int dev);

//@ context dev != NULL ** \pointer_length(dev) >= 1 ** Perm(dev[0], write);
cudaError_t cudaGetDevice(int* dev);

//@ context count != NULL ** \pointer_length(count) >= 1 ** Perm(count[0], write);
//@ ensures count[0] >= 1;
cudaError_t cudaGetDeviceCount(int* count);

// The properties of the device; their values are unknown.
struct cudaDeviceProp {
  // The name is only printed; its characters are not modelled
  char *name;
  int major;
  int minor;
  int multiProcessorCount;
  int warpSize;
  int maxThreadsPerBlock;
  int canMapHostMemory;
  int concurrentKernels;
  int computeMode;
};

//@ context prop != NULL ** Perm(prop->name, write);
//@ context Perm(prop->major, write) ** Perm(prop->minor, write);
//@ context Perm(prop->multiProcessorCount, write) ** Perm(prop->warpSize, write);
//@ context Perm(prop->maxThreadsPerBlock, write) ** Perm(prop->canMapHostMemory, write);
//@ context Perm(prop->concurrentKernels, write) ** Perm(prop->computeMode, write);
cudaError_t cudaGetDeviceProperties(cudaDeviceProp* prop, int dev);

// Events only measure time, which VerCors does not model: recording and
// waiting do nothing, and the elapsed time is unknown.
// Streams: VerCors does not model streams; a program that uses them must be
// changed to synchronous calls (cudaMemcpyAsync to cudaMemcpy, launches
// without a stream). Creating, waiting for and destroying a stream do
// nothing. The default stream is 0.
#define cudaStream_t int
#define cudaStreamDefault 0
#define cudaStreamNonBlocking 1
//@ context stream != NULL ** \pointer_length(stream) >= 1 ** Perm(stream[0], write);
cudaError_t cudaStreamCreate(cudaStream_t* stream);
//@ context stream != NULL ** \pointer_length(stream) >= 1 ** Perm(stream[0], write);
cudaError_t cudaStreamCreateWithFlags(cudaStream_t* stream, unsigned int flags);
cudaError_t cudaStreamSynchronize(cudaStream_t stream);
cudaError_t cudaStreamDestroy(cudaStream_t stream);
#define cudaEvent_t int
//@ context event != NULL ** \pointer_length(event) >= 1 ** Perm(event[0], write);
cudaError_t cudaEventCreate(cudaEvent_t* event);
//@ context event != NULL ** \pointer_length(event) >= 1 ** Perm(event[0], write);
cudaError_t cudaEventCreateWithFlags(cudaEvent_t* event, unsigned int flags);
cudaError_t cudaEventRecord(cudaEvent_t event, cudaStream_t stream = 0);
cudaError_t cudaEventSynchronize(cudaEvent_t event);
cudaError_t cudaEventQuery(cudaEvent_t event);
cudaError_t cudaEventDestroy(cudaEvent_t event);
//@ context ms != NULL ** \pointer_length(ms) >= 1 ** Perm(ms[0], write);
cudaError_t cudaEventElapsedTime(float* ms, cudaEvent_t start, cudaEvent_t end);
#define cudaEventDefault 0
#define cudaEventBlockingSync 1
#define cudaEventDisableTiming 2

#define cudaDeviceAttr int
#define cudaDevAttrMaxThreadsPerBlock 1
#define cudaDevAttrMultiProcessorCount 16
#define cudaDevAttrComputeMode 20
#define cudaDevAttrConcurrentManagedAccess 89
#define cudaDevAttrComputeCapabilityMajor 75
#define cudaDevAttrComputeCapabilityMinor 76

//@ context value != NULL ** \pointer_length(value) >= 1 ** Perm(value[0], write);
cudaError_t cudaDeviceGetAttribute(int* value, cudaDeviceAttr attr, int dev);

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
void __vercors_cuda_memcpy(bool* dst, bool* src, int n, int kind);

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

// Warp votes. VerCors does not model the other threads of the warp, so the
// result is only partly known: __any_sync is non-zero when the predicate of
// this thread holds, __all_sync is zero when it does not.
//@ ensures predicate != 0 ==> \result != 0;
unsigned int __any_sync(unsigned int mask, int predicate);
//@ ensures predicate == 0 ==> \result == 0;
unsigned int __all_sync(unsigned int mask, int predicate);

#endif
