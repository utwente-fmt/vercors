#ifndef CUDA_RUNTIME_H
#define CUDA_RUNTIME_H

// CUDA runtime API for the C++ frontend of VerCors.
// Host and device memory are modelled as one heap.

// The real cuda_runtime.h also makes these available
#include <stddef.h>
#include <stdio.h>
#include <stdlib.h>
#include <stdint.h>
#include <string.h>
#include <math.h>
#include <time.h>
#include <vector_types.h>
#include <vector_functions.h>

// Kernel syntax
#define __global__ __cuda_kernel__
#define __shared__ __vercors_local_memory__
#define __constant__ __vercors_constant_memory__
// Functions for the device or the host. Host and device share one heap in
// VerCors; host code may not access device memory, see `device`.
#define __device__ __vercors_device_function__
#define __host__ __vercors_host_function__
#define __forceinline__
#define __noinline__
#define __restrict__
#define __restrict
// The largest number of threads in a block of this kernel. A launch with more
// threads fails, which is one of the reasons why a launch can fail.
#define __launch_bounds__(...)
#define __align__(n)
#define __grid_constant__

#define __syncthreads() __vercors_barrier__(__vercors_local_mem_fence__ | __vercors_global_mem_fence__)
// The clock of the GPU (or the CPU). Its value is unknown.
__host__ __device__ clock_t clock();
// A memory fence: the memory accesses of a thread before it are seen by
// other threads before those after it. VerCors requires it around atomics
// that hand other memory between threads (see the kernel_invariant).
void __threadfence();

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
#define atomicInc(tgt, val) __vercors_atomic_update__((tgt)[0], (tgt)[0] >= (val) ? 0 : (tgt)[0] + 1)
#define atomicDec(tgt, val) __vercors_atomic_update__((tgt)[0], ((tgt)[0] == 0 || (tgt)[0] > (val)) ? (val) : (tgt)[0] - 1)
#define atomicAnd(tgt, val) __vercors_atomic_update__((tgt)[0], (tgt)[0] & (val))
#define atomicOr(tgt, val) __vercors_atomic_update__((tgt)[0], (tgt)[0] | (val))
#define atomicXor(tgt, val) __vercors_atomic_update__((tgt)[0], (tgt)[0] ^ (val))
// _system: also atomic with respect to the host and other GPUs. _block: only
// atomic with respect to the threads of the block, so it is not supported.
#define atomicAdd_system(tgt, val) atomicAdd(tgt, val)
#define atomicSub_system(tgt, val) atomicSub(tgt, val)
#define atomicExch_system(tgt, val) atomicExch(tgt, val)
#define atomicMin_system(tgt, val) atomicMin(tgt, val)
#define atomicMax_system(tgt, val) atomicMax(tgt, val)
#define atomicCAS_system(tgt, cmp, val) atomicCAS(tgt, cmp, val)
#define atomicInc_system(tgt, val) atomicInc(tgt, val)
#define atomicDec_system(tgt, val) atomicDec(tgt, val)
#define atomicAnd_system(tgt, val) atomicAnd(tgt, val)
#define atomicOr_system(tgt, val) atomicOr(tgt, val)
#define atomicXor_system(tgt, val) atomicXor(tgt, val)

// The version of the CUDA runtime that VerCors models (12.4)
#define CUDART_VERSION 12040

#define cudaError_t int
#define cudaSuccess 0
// The error codes, with their values in CUDA 12.4. VerCors does not model which
// error occurs: a failing call returns an unknown non-zero status.
#define cudaErrorInvalidValue 1
#define cudaErrorMemoryAllocation 2
#define cudaErrorInitializationError 3
#define cudaErrorCudartUnloading 4
#define cudaErrorProfilerDisabled 5
#define cudaErrorProfilerNotInitialized 6
#define cudaErrorProfilerAlreadyStarted 7
#define cudaErrorProfilerAlreadyStopped 8
#define cudaErrorInvalidConfiguration 9
#define cudaErrorInvalidPitchValue 12
#define cudaErrorInvalidSymbol 13
#define cudaErrorInvalidHostPointer 16
#define cudaErrorInvalidDevicePointer 17
#define cudaErrorInvalidTexture 18
#define cudaErrorInvalidTextureBinding 19
#define cudaErrorInvalidChannelDescriptor 20
#define cudaErrorInvalidMemcpyDirection 21
#define cudaErrorAddressOfConstant 22
#define cudaErrorTextureFetchFailed 23
#define cudaErrorTextureNotBound 24
#define cudaErrorSynchronizationError 25
#define cudaErrorInvalidFilterSetting 26
#define cudaErrorInvalidNormSetting 27
#define cudaErrorMixedDeviceExecution 28
#define cudaErrorNotYetImplemented 31
#define cudaErrorMemoryValueTooLarge 32
#define cudaErrorStubLibrary 34
#define cudaErrorInsufficientDriver 35
#define cudaErrorCallRequiresNewerDriver 36
#define cudaErrorInvalidSurface 37
#define cudaErrorDuplicateVariableName 43
#define cudaErrorDuplicateTextureName 44
#define cudaErrorDuplicateSurfaceName 45
#define cudaErrorDevicesUnavailable 46
#define cudaErrorIncompatibleDriverContext 49
#define cudaErrorMissingConfiguration 52
#define cudaErrorPriorLaunchFailure 53
#define cudaErrorLaunchMaxDepthExceeded 65
#define cudaErrorLaunchFileScopedTex 66
#define cudaErrorLaunchFileScopedSurf 67
#define cudaErrorSyncDepthExceeded 68
#define cudaErrorLaunchPendingCountExceeded 69
#define cudaErrorInvalidDeviceFunction 98
#define cudaErrorNoDevice 100
#define cudaErrorInvalidDevice 101
#define cudaErrorDeviceNotLicensed 102
#define cudaErrorSoftwareValidityNotEstablished 103
#define cudaErrorStartupFailure 127
#define cudaErrorInvalidKernelImage 200
#define cudaErrorDeviceUninitialized 201
#define cudaErrorMapBufferObjectFailed 205
#define cudaErrorUnmapBufferObjectFailed 206
#define cudaErrorArrayIsMapped 207
#define cudaErrorAlreadyMapped 208
#define cudaErrorNoKernelImageForDevice 209
#define cudaErrorAlreadyAcquired 210
#define cudaErrorNotMapped 211
#define cudaErrorNotMappedAsArray 212
#define cudaErrorNotMappedAsPointer 213
#define cudaErrorECCUncorrectable 214
#define cudaErrorUnsupportedLimit 215
#define cudaErrorDeviceAlreadyInUse 216
#define cudaErrorPeerAccessUnsupported 217
#define cudaErrorInvalidPtx 218
#define cudaErrorInvalidGraphicsContext 219
#define cudaErrorNvlinkUncorrectable 220
#define cudaErrorJitCompilerNotFound 221
#define cudaErrorUnsupportedPtxVersion 222
#define cudaErrorJitCompilationDisabled 223
#define cudaErrorUnsupportedExecAffinity 224
#define cudaErrorUnsupportedDevSideSync 225
#define cudaErrorInvalidSource 300
#define cudaErrorFileNotFound 301
#define cudaErrorSharedObjectSymbolNotFound 302
#define cudaErrorSharedObjectInitFailed 303
#define cudaErrorOperatingSystem 304
#define cudaErrorInvalidResourceHandle 400
#define cudaErrorIllegalState 401
#define cudaErrorLossyQuery 402
#define cudaErrorSymbolNotFound 500
#define cudaErrorNotReady 600
#define cudaErrorIllegalAddress 700
#define cudaErrorLaunchOutOfResources 701
#define cudaErrorLaunchTimeout 702
#define cudaErrorLaunchIncompatibleTexturing 703
#define cudaErrorPeerAccessAlreadyEnabled 704
#define cudaErrorPeerAccessNotEnabled 705
#define cudaErrorSetOnActiveProcess 708
#define cudaErrorContextIsDestroyed 709
#define cudaErrorAssert 710
#define cudaErrorTooManyPeers 711
#define cudaErrorHostMemoryAlreadyRegistered 712
#define cudaErrorHostMemoryNotRegistered 713
#define cudaErrorHardwareStackError 714
#define cudaErrorIllegalInstruction 715
#define cudaErrorMisalignedAddress 716
#define cudaErrorInvalidAddressSpace 717
#define cudaErrorInvalidPc 718
#define cudaErrorLaunchFailure 719
#define cudaErrorCooperativeLaunchTooLarge 720
#define cudaErrorNotPermitted 800
#define cudaErrorNotSupported 801
#define cudaErrorSystemNotReady 802
#define cudaErrorSystemDriverMismatch 803
#define cudaErrorCompatNotSupportedOnDevice 804
#define cudaErrorMpsConnectionFailed 805
#define cudaErrorMpsRpcFailure 806
#define cudaErrorMpsServerNotReady 807
#define cudaErrorMpsMaxClientsReached 808
#define cudaErrorMpsMaxConnectionsReached 809
#define cudaErrorMpsClientTerminated 810
#define cudaErrorCdpNotSupported 811
#define cudaErrorCdpVersionMismatch 812
#define cudaErrorStreamCaptureUnsupported 900
#define cudaErrorStreamCaptureInvalidated 901
#define cudaErrorStreamCaptureMerge 902
#define cudaErrorStreamCaptureUnmatched 903
#define cudaErrorStreamCaptureUnjoined 904
#define cudaErrorStreamCaptureIsolation 905
#define cudaErrorStreamCaptureImplicit 906
#define cudaErrorCapturedEvent 907
#define cudaErrorStreamCaptureWrongThread 908
#define cudaErrorTimeout 909
#define cudaErrorGraphExecUpdateFailure 910
#define cudaErrorExternalDevice 911
#define cudaErrorInvalidClusterSize 912
#define cudaErrorUnknown 999

#define cudaMemcpyKind int
#define cudaMemcpyHostToHost 0
#define cudaMemcpyHostToDevice 1
#define cudaMemcpyDeviceToHost 2
#define cudaMemcpyDeviceToDevice 3
#define cudaMemcpyDefault 4

// Calls of the runtime may fail, as on a real system: a call that fails
// returns a non-zero status and has no effect, so a program must check the
// status (e.g. with checkCudaErrors) before it relies on the effect. A copy or
// memset may fail halfway: then the values of the destination are unknown.
// A program
// can instead state, in the contract of main, the assumptions under which it
// is verified:
//   //@ requires cuda_assume_alloc_succeeds() && cuda_assume_gpu_present();
//   int main(...)
// Each of these is unknown unless a contract requires it.
/*@
  // Allocations succeed: cudaMalloc, cudaMallocHost, cudaHostAlloc
  pure bool cuda_assume_alloc_succeeds();
  // Copies and sets of memory succeed: cudaMemcpy, cudaMemset
  pure bool cuda_assume_copies_succeed();
  // There is a GPU: cudaGetDeviceCount succeeds with at least one device
  pure bool cuda_assume_gpu_present();
  // Mapped host memory works: cudaHostGetDevicePointer succeeds
  pure bool cuda_assume_mapped_memory();
  // Kernel launches succeed: the kernel always runs
  pure bool cuda_assume_launch_succeeds();
@*/

// The status of a call of the runtime that may fail; under the assumption it
// is cudaSuccess (0). (Macros are not expanded in specifications.)
//@ ensures cuda_assume_alloc_succeeds() ==> \result == 0;
cudaError_t __vercors_cuda_alloc_status();
//@ ensures cuda_assume_copies_succeed() ==> \result == 0;
cudaError_t __vercors_cuda_copy_status();
//@ ensures cuda_assume_mapped_memory() ==> \result == 0;
cudaError_t __vercors_cuda_mapped_status();
//@ ensures cuda_assume_launch_succeeds() ==> \result == 0;
cudaError_t __vercors_cuda_launch_status();

// Device memory: cuda_device_memory(n) is the right to allocate n bytes of
// device memory. A program that owns it (e.g. from the contract of main) can
// allocate without failing: cudaMalloc(&p, bytes) /*@ given {reserved = true} @*/
// takes cuda_device_memory(bytes) and always succeeds. cudaFree gives the
// bytes of the freed block back (its \pointer_block_length times the size
// of an element), so a contract can also say that all device memory is freed
// again (e.g. `ensures cuda_device_memory(n)` on main).
//@ resource cuda_device_memory(int n);

// Lemmas, used as `//@ ghost cuda_device_memory_split(a, b);`
//@ requires a >= 0 && b >= 0;
//@ requires cuda_device_memory(a + b);
//@ ensures cuda_device_memory(a) ** cuda_device_memory(b);
void cuda_device_memory_split(int a, int b);

//@ requires a >= 0 && b >= 0;
//@ requires cuda_device_memory(a) ** cuda_device_memory(b);
//@ ensures cuda_device_memory(a + b);
void cuda_device_memory_merge(int a, int b);
//@ requires bytes >= 0 ** cuda_device_memory(bytes);
void __vercors_cuda_reserve(int bytes);
//@ requires bytes >= 0;
//@ ensures cuda_device_memory(bytes);
void __vercors_cuda_release(int bytes);

// cudaMalloc(&p, n * sizeof(T)) allocates n elements of T in p when it
// returns cudaSuccess; otherwise p is unchanged.
//@ given bool reserved;
cudaError_t cudaMalloc(void** devPtr, size_t size);

// cudaFree(p) frees p, like free. cudaFree(0) does nothing: in C++, the literal
// 0 is a null pointer (VerCors gives an error for another integer).
cudaError_t cudaFree(void* devPtr);
cudaError_t cudaFree(int zero);

// Pinned host memory: cudaMallocHost(&p, n * sizeof(T)) allocates n elements
// of T in p, as cudaMalloc (it may fail in the same way); the flags do not
// matter for verification.
#define cudaHostAllocDefault 0
#define cudaHostAllocPortable 1
#define cudaHostAllocMapped 2
cudaError_t cudaMallocHost(void** ptr, size_t size, unsigned int flags = 0);
cudaError_t cudaHostAlloc(void** ptr, size_t size, unsigned int flags);
cudaError_t cudaFreeHost(void* ptr);

// Managed (unified) memory, that the host and the device both access. In a
// program that uses it, a launch without a stream is work of the default
// stream: the host can only access the memory of the kernel again after a
// synchronisation, as for other streams (see Streams).
#define cudaMemAttachGlobal 1
#define cudaMemAttachHost 2
cudaError_t cudaMallocManaged(void** devPtr, size_t size, unsigned int flags = 1);

// Mapped (zero-copy) host memory: there is one heap in VerCors, so the device
// pointer of host memory is the host pointer itself. cudaHostGetDevicePointer
// sets it only when it returns cudaSuccess.
#define cudaDeviceMapHost 8
#define cudaHostRegisterDefault 0
#define cudaHostRegisterMapped 2
cudaError_t cudaSetDeviceFlags(unsigned int flags);
cudaError_t cudaHostGetDevicePointer(void** pDevice, void* pHost, unsigned int flags);

// cudaMemcpy(dst, src, n * sizeof(T), kind) copies n elements of T (see
// __vercors_cuda_memcpy) when it returns cudaSuccess; otherwise the
// values of these elements of dst are unknown.
cudaError_t cudaMemcpy(void* dst, void* src, size_t count, int kind);

// A launch may fail, e.g. because the GPU cannot run that many threads: then the
// kernel does not run, and it leaves an error behind. Only cudaGetLastError
// (which also resets the error) and cudaPeekAtLastError report that error. In
// particular, cudaDeviceSynchronize and cudaMemcpy still return cudaSuccess. So
// a program must call cudaGetLastError after a launch (as getLastCudaError
// does), or assume that launches succeed.
cudaError_t cudaDeviceSynchronize();

cudaError_t cudaGetLastError();

cudaError_t cudaPeekAtLastError();

// The message of an error; VerCors does not model its contents.
const char* cudaGetErrorString(cudaError_t error);

// Devices. VerCors models one device whose properties are unknown: a query
// gives an unknown value (and status). Programs that use several GPUs are not
// supported: cudaSetDevice can be called once, before the GPU is used.
cudaError_t cudaSetDevice(int dev);

//@ context dev != NULL ** \pointer_length(dev) >= 1 ** Perm(dev[0], write);
//@ ensures \result == 0 ==> \initialized(dev[0]);
cudaError_t cudaGetDevice(int* dev);

// Without a GPU, cudaGetDeviceCount fails (cudaErrorNoDevice) with count 0.
//@ context count != NULL ** \pointer_length(count) >= 1 ** Perm(count[0], write);
// After another error, count is unknown.
//@ ensures \result == 0 ==> count[0] >= 1;
//@ ensures \result == 0 ==> \initialized(count[0]);
//@ ensures cuda_assume_gpu_present() ==> \result == 0;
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
  int managedMemory;
  int pageableMemoryAccess;
  int asyncEngineCount;
  // Sizes in bytes
  int l2CacheSize;
  int persistingL2CacheMaxSize;
};

//@ context prop != NULL ** Perm(prop->name, write);
//@ context Perm(prop->major, write) ** Perm(prop->minor, write);
//@ context Perm(prop->multiProcessorCount, write) ** Perm(prop->warpSize, write);
//@ context Perm(prop->maxThreadsPerBlock, write) ** Perm(prop->canMapHostMemory, write);
//@ context Perm(prop->concurrentKernels, write) ** Perm(prop->computeMode, write);
//@ context Perm(prop->managedMemory, write) ** Perm(prop->pageableMemoryAccess, write) ** Perm(prop->asyncEngineCount, write);
//@ context Perm(prop->l2CacheSize, write) ** Perm(prop->persistingL2CacheMaxSize, write);
//@ ensures \result == 0 ==> \initialized(prop->l2CacheSize) && \initialized(prop->persistingL2CacheMaxSize);
//@ ensures \result == 0 ==> prop->l2CacheSize >= 0 && prop->persistingL2CacheMaxSize >= 0;
//@ ensures \result == 0 ==> \initialized(prop->managedMemory) && \initialized(prop->pageableMemoryAccess) && \initialized(prop->asyncEngineCount);
// (a compute capability such as 8.6)
//@ ensures \result == 0 ==> 0 <= prop->major && prop->major < 100 && 0 <= prop->minor && prop->minor < 100;
//@ ensures \result == 0 ==> \initialized(prop->name) && \initialized(prop->major) && \initialized(prop->minor);
//@ ensures \result == 0 ==> \initialized(prop->multiProcessorCount) && \initialized(prop->warpSize);
//@ ensures \result == 0 ==> prop->multiProcessorCount > 0;
//@ ensures \result == 0 ==> \initialized(prop->maxThreadsPerBlock) && \initialized(prop->canMapHostMemory);
//@ ensures \result == 0 ==> \initialized(prop->concurrentKernels) && \initialized(prop->computeMode);
cudaError_t cudaGetDeviceProperties(cudaDeviceProp* prop, int dev);


// Streams. Work that is given to a stream (cudaMemcpyAsync, cudaMemsetAsync,
// and kernels launched with a stream) is done in order, but asynchronously
// from the host and from other streams. The permissions that the work requires
// go to the stream, and only come back when the host synchronises with it
// (cudaStreamSynchronize, cudaDeviceSynchronize). Later work on the same stream
// can use them without synchronisation, with the values that the earlier work
// left behind.
//
// In specifications, \stream_view(s, p) is the memory at p as stream s has
// it: e.g. in a loop invariant,
//   Perm(\stream_view(s, p)[i], write) ** \stream_view(s, p)[i] == 0
// says that s holds the permission to p[i], and that p[i] is 0 when all work
// given to s until now is done.
//
// A stream is a cuda_stream(s) from its creation until cudaStreamDestroy. The
// default stream is 0, and always exists. In a program that uses streams, the
// default stream is asynchronous too; in other programs a launch is taken to be
// synchronous. When all streams of the program are blocking, a launch without a
// stream and a cudaMemcpy to the host wait for the earlier work of the other
// streams on memory of the device, as in CUDA. Otherwise, streams are
// independent, also of the default stream.
//
// The host continues after a launch, and already uses the postcondition of the
// kernel. A kernel that is launched must therefore terminate: a loop in it needs
// a clause such as `decreases n - i;`, and an extracted part in it needs
// `extract(decreases)`. The same holds for the functions that it calls. With
// `decreases assume;`, termination is assumed.
//
// Work for a stream needs the permissions of its precondition. For each pointer
// that is an argument, VerCors finds out whether these come from the host, from
// earlier work of the stream, or from an event that the stream recorded or waits
// for. The program can also say it, just before the work, which can be faster:
//   //@ ghost cuda_from_event(a);
//   //@ ghost cuda_from_host(b);
//   inc<<<4, 32, 0, s>>>(a, b);
// When the permissions are not there, the precondition of the work fails.
#define cudaStream_t int
#define cudaStreamDefault 0
#define cudaStreamNonBlocking 1
/*@
  ensures \result != NULL && \pointer_length(\result) >= 1;
  pure bool* cuda_stream_token(int stream);
  // (A permission, so that two streams that exist are different)
  inline resource cuda_stream(int stream) = Perm(cuda_stream_token(stream)[0], write);
@*/

//@ context s != 0 ==> cuda_stream(s);
void __vercors_cuda_stream_use(cudaStream_t s);

// Creating and synchronising streams succeeds
//@ pure bool cuda_assume_streams_succeed();
//@ ensures cuda_assume_streams_succeed() ==> \result == 0;
cudaError_t __vercors_cuda_stream_status();

//@ context stream != NULL ** \pointer_length(stream) >= 1 ** Perm(stream[0], write);
//@ ensures \result == 0 ==> stream[0] > 0 ** cuda_stream(stream[0]);
//@ ensures \result != 0 ==> stream[0] == \old(stream[0]);
//@ ensures cuda_assume_streams_succeed() ==> \result == 0;
cudaError_t cudaStreamCreate(cudaStream_t* stream);
//@ context stream != NULL ** \pointer_length(stream) >= 1 ** Perm(stream[0], write);
//@ ensures \result == 0 ==> stream[0] > 0 ** cuda_stream(stream[0]);
//@ ensures \result != 0 ==> stream[0] == \old(stream[0]);
//@ ensures cuda_assume_streams_succeed() ==> \result == 0;
cudaError_t cudaStreamCreateWithFlags(cudaStream_t* stream, unsigned int flags);
// A priority is only a hint for the scheduler. A stream with a priority is an
// ordinary stream.
#define cudaStreamCreateWithPriority(stream, flags, priority) cudaStreamCreateWithFlags(stream, flags)
//@ context leastPriority != NULL ** \pointer_length(leastPriority) >= 1 ** Perm(leastPriority[0], write);
//@ context greatestPriority != NULL ** \pointer_length(greatestPriority) >= 1 ** Perm(greatestPriority[0], write);
cudaError_t cudaDeviceGetStreamPriorityRange(int* leastPriority, int* greatestPriority);
cudaError_t cudaStreamSynchronize(cudaStream_t stream);
// Returns cudaSuccess when all work of the stream is done: then it is as
// cudaStreamSynchronize.
cudaError_t cudaStreamQuery(cudaStream_t stream);
// The work of the stream is still done, but the host cannot wait for it any
// more: it does not get back the permissions that the stream holds.
//@ requires cuda_stream(stream);
cudaError_t cudaStreamDestroy(cudaStream_t stream);

// As cudaMemcpy and cudaMemset, on a stream. When they return cudaSuccess, the
// work may still fail later; then cudaStreamSynchronize returns the error.
// cudaLaunchHostFunc(stream, f, arg): the host calls f(arg) as work of the
// stream, so after the work that the stream got before, and before later work.
// The contract of f says what it does, as that of a kernel. It must terminate,
// and cannot use CUDA. Its parameter can have the type of the argument, instead
// of void*: write (cudaHostFn_t) f.
#define CUDART_CB
typedef void* cudaHostFn_t;
cudaError_t cudaMemcpyAsync(void* dst, void* src, size_t count, int kind, cudaStream_t stream = 0);
cudaError_t cudaMemsetAsync(void* devPtr, int value, size_t count, cudaStream_t stream = 0);

// Stream ordered allocation: the memory exists after the earlier work of the
// stream, and until its later cudaFreeAsync. Another stream, or the host, can
// only use the memory when it waited for the allocation, and the memory can
// only be freed when all work that uses it is done before that.
cudaError_t cudaMallocAsync(void** devPtr, size_t size, cudaStream_t stream);
cudaError_t cudaFreeAsync(void* devPtr, cudaStream_t stream);

// The lowest 32 bits of the product of the lowest 24 bits: the product of the
// numbers, when these and the product fit
//@ requires -8388608 <= x && x < 8388608 && -8388608 <= y && y < 8388608;
//@ ensures -2147483648 <= x * y && x * y <= 2147483647 ==> \result == x * y;
int __mul24(int x, int y);
//@ requires 0 <= x && x < 16777216 && 0 <= y && y < 16777216;
//@ ensures x * y <= 4294967295 ==> \result == x * y;
unsigned int __umul24(unsigned int x, unsigned int y);
// The position of the lowest bit that is set, from 1; 0 when there is none
//@ ensures 0 <= \result && \result <= 32 && (\result == 0) == (x == 0);
//@ ensures (\result == 1) == (x % 1 == 0 && x % 2 != 0);
//@ ensures (\result == 2) == (x % 2 == 0 && x % 4 != 0);
//@ ensures (\result == 3) == (x % 4 == 0 && x % 8 != 0);
//@ ensures (\result == 4) == (x % 8 == 0 && x % 16 != 0);
//@ ensures (\result == 5) == (x % 16 == 0 && x % 32 != 0);
//@ ensures (\result == 6) == (x % 32 == 0 && x % 64 != 0);
//@ ensures (\result == 7) == (x % 64 == 0 && x % 128 != 0);
//@ ensures (\result == 8) == (x % 128 == 0 && x % 256 != 0);
//@ ensures (\result == 9) == (x % 256 == 0 && x % 512 != 0);
//@ ensures (\result == 10) == (x % 512 == 0 && x % 1024 != 0);
//@ ensures (\result == 11) == (x % 1024 == 0 && x % 2048 != 0);
//@ ensures (\result == 12) == (x % 2048 == 0 && x % 4096 != 0);
//@ ensures (\result == 13) == (x % 4096 == 0 && x % 8192 != 0);
//@ ensures (\result == 14) == (x % 8192 == 0 && x % 16384 != 0);
//@ ensures (\result == 15) == (x % 16384 == 0 && x % 32768 != 0);
//@ ensures (\result == 16) == (x % 32768 == 0 && x % 65536 != 0);
//@ ensures (\result == 17) == (x % 65536 == 0 && x % 131072 != 0);
//@ ensures (\result == 18) == (x % 131072 == 0 && x % 262144 != 0);
//@ ensures (\result == 19) == (x % 262144 == 0 && x % 524288 != 0);
//@ ensures (\result == 20) == (x % 524288 == 0 && x % 1048576 != 0);
//@ ensures (\result == 21) == (x % 1048576 == 0 && x % 2097152 != 0);
//@ ensures (\result == 22) == (x % 2097152 == 0 && x % 4194304 != 0);
//@ ensures (\result == 23) == (x % 4194304 == 0 && x % 8388608 != 0);
//@ ensures (\result == 24) == (x % 8388608 == 0 && x % 16777216 != 0);
//@ ensures (\result == 25) == (x % 16777216 == 0 && x % 33554432 != 0);
//@ ensures (\result == 26) == (x % 33554432 == 0 && x % 67108864 != 0);
//@ ensures (\result == 27) == (x % 67108864 == 0 && x % 134217728 != 0);
//@ ensures (\result == 28) == (x % 134217728 == 0 && x % 268435456 != 0);
//@ ensures (\result == 29) == (x % 268435456 == 0 && x % 536870912 != 0);
//@ ensures (\result == 30) == (x % 536870912 == 0 && x % 1073741824 != 0);
//@ ensures (\result == 31) == (x % 1073741824 == 0 && x % 2147483648 != 0);
//@ ensures (\result == 32) == (x % 2147483648 == 0 && x % 4294967296 != 0);
int __ffs(int x);

// Memory pools. The attributes of a pool have no influence on verification.
typedef long cudaMemPool_t;
#define cudaMemPoolAttrReleaseThreshold 4
#define cudaDevAttrMemoryPoolsSupported 119
//@ context memPool != NULL ** \pointer_length(memPool) >= 1 ** Perm(memPool[0], write);
//@ ensures \result == 0 ==> \initialized(memPool[0]);
cudaError_t cudaDeviceGetDefaultMemPool(cudaMemPool_t* memPool, int device);
cudaError_t cudaMemPoolSetAttribute(cudaMemPool_t memPool, int attr, void* value);

// The policy of the L2 cache. It does not influence the values that a program
// computes, so these functions do nothing.
#define cudaAccessPropertyNormal 0
#define cudaAccessPropertyStreaming 1
#define cudaAccessPropertyPersisting 2
struct cudaAccessPolicyWindow {
  void* base_ptr;
  size_t num_bytes;
  float hitRatio;
  int hitProp;
  int missProp;
};
typedef int cudaStreamAttrID;
#define cudaStreamAttributeAccessPolicyWindow 1
// (A union in CUDA)
struct cudaStreamAttrValue {
  cudaAccessPolicyWindow accessPolicyWindow;
};
#define cudaLimitPersistingL2CacheSize 5
cudaError_t cudaDeviceSetLimit(int limit, size_t value);
cudaError_t cudaStreamSetAttribute(cudaStream_t stream, cudaStreamAttrID attr, const cudaStreamAttrValue* value);
cudaError_t cudaCtxResetPersistingL2Cache();

//@ decreases;
void cuda_from_host(void* p);
//@ decreases;
void cuda_from_stream(void* p);
//@ decreases;
void cuda_from_event(void* p);


// Events. Recording an event on a stream marks the work given to the stream
// until then; waiting for the event waits for that work. (The time between
// events is unknown.) In a program that uses streams, a recorded event holds
// the permissions that the stream had:
//  - cudaEventSynchronize gives them back to the host. So do cudaEventQuery and
//    cudaEventElapsedTime when they return cudaSuccess, and waiting for the
//    stream or the device.
//  - Later work of a stream that waits for the event (cudaStreamWaitEvent) can
//    take what it needs. Several streams can wait for one event.
//  - Later work on the stream itself can take back what it needs.
// In other programs, recording and waiting do nothing.
//
// Every record of an event is a new point in a stream, with its own number. An
// event e exists as long as there is permission to cuda_event_record(e)[0], the
// number of its last record, or -1 before that. In specifications,
// \stream_view(cuda_event(e), p) is the memory at p as the last record of e
// holds it, and cuda_record_stream(cuda_event(e)) is the stream of that record.
#define cudaEvent_t int
/*@
  ensures \result != NULL && \pointer_length(\result) >= 1;
  pure int* cuda_event_record(int event);

  // (These do not change: each record has a new number, which is negative, so it
  // is not the number of a stream.)
  ensures record >= -1 ==> \result == -1;
  pure int cuda_record_stream(int record);
  pure int cuda_record_event(int record);

  inline pure int cuda_event(int event) = cuda_event_record(event)[0];
@*/

//@ context Perm(cuda_event_record(event)[0], write);
//@ ensures cuda_event_record(event)[0] == \old(cuda_event_record(event)[0]);
void __vercors_cuda_event_use(cudaEvent_t event);
//@ context Perm(cuda_event_record(event)[0], write);
//@ ensures cuda_event_record(event)[0] < -1 && cuda_event_record(event)[0] < \old(cuda_event_record(event)[0]);
//@ ensures cuda_record_stream(cuda_event_record(event)[0]) == s;
//@ ensures cuda_record_event(cuda_event_record(event)[0]) == event;
void __vercors_cuda_event_record(cudaEvent_t event, cudaStream_t s);

//@ context event != NULL ** \pointer_length(event) >= 1 ** Perm(event[0], write);
//@ ensures \result == 0 ==> event[0] > 0 ** Perm(cuda_event_record(event[0])[0], write) ** cuda_event_record(event[0])[0] == -1;
//@ ensures \result != 0 ==> event[0] == \old(event[0]);
//@ ensures cuda_assume_streams_succeed() ==> \result == 0;
cudaError_t cudaEventCreate(cudaEvent_t* event);
//@ context event != NULL ** \pointer_length(event) >= 1 ** Perm(event[0], write);
//@ ensures \result == 0 ==> event[0] > 0 ** Perm(cuda_event_record(event[0])[0], write) ** cuda_event_record(event[0])[0] == -1;
//@ ensures \result != 0 ==> event[0] == \old(event[0]);
//@ ensures cuda_assume_streams_succeed() ==> \result == 0;
cudaError_t cudaEventCreateWithFlags(cudaEvent_t* event, unsigned int flags);
cudaError_t cudaEventRecord(cudaEvent_t event, cudaStream_t stream = 0);
cudaError_t cudaEventSynchronize(cudaEvent_t event);
cudaError_t cudaEventQuery(cudaEvent_t event);
cudaError_t cudaStreamWaitEvent(cudaStream_t stream, cudaEvent_t event, unsigned int flags = 0);
//@ requires Perm(cuda_event_record(event)[0], write);
void __vercors_cuda_event_destroy(cudaEvent_t event);
cudaError_t cudaEventDestroy(cudaEvent_t event);
//@ context ms != NULL ** \pointer_length(ms) >= 1 ** Perm(ms[0], write);
//@ ensures \result == 0 ==> \initialized(ms[0]);
cudaError_t cudaEventElapsedTime(float* ms, cudaEvent_t start, cudaEvent_t end);
#define cudaEventDefault 0
#define cudaEventBlockingSync 1
#define cudaEventDisableTiming 2

#define cudaDeviceAttr int
#define cudaDevAttrMaxThreadsPerBlock 1
#define cudaDevAttrMultiProcessorCount 16
#define cudaDevAttrComputeMode 20
#define cudaComputeModeDefault 0
#define cudaComputeModeProhibited 2
#define cudaComputeModeExclusiveProcess 3
#define cudaDevAttrConcurrentManagedAccess 89
#define cudaDevAttrComputeCapabilityMajor 75
#define cudaDevAttrComputeCapabilityMinor 76

//@ context value != NULL ** \pointer_length(value) >= 1 ** Perm(value[0], write);
//@ ensures \result == 0 ==> \initialized(value[0]);
cudaError_t cudaDeviceGetAttribute(int* value, cudaDeviceAttr attr, int dev);

// cudaMemset(p, value, n * sizeof(T)) sets the bytes of n elements of T to
// value (with value 0, every element is 0) when it returns cudaSuccess;
// otherwise the values of these elements are unknown.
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
float abs(float a);
//@ ensures \result == (a < 0 ? -a : a);
double abs(double a);
//@ ensures \result == (a < 0 ? -a : a);
float fabsf(float a);

/*@
  requires n >= 0;
  requires 0 <= kind && kind <= 4;
  context n > 0 ==> dst != NULL ** src != NULL;
  context n > 0 ==> \pointer_length(dst) >= n ** \pointer_length(src) >= n;
  context (\forall* int i; 0 <= i && i < n; Perm({:dst[i]:}, write));
  context (\forall* int i; 0 <= i && i < n; Perm({:src[i]:}, 1\2));
  ensures (\forall int i; 0 <= i && i < n && succeeds; {:dst[i]:} == src[i]);
@*/
void __vercors_cuda_memcpy(int* dst, int* src, int n, int kind, bool succeeds);

/*@
  requires n >= 0;
  requires 0 <= kind && kind <= 4;
  context n > 0 ==> dst != NULL ** src != NULL;
  context n > 0 ==> \pointer_length(dst) >= n ** \pointer_length(src) >= n;
  context (\forall* int i; 0 <= i && i < n; Perm({:dst[i]:}, write));
  context (\forall* int i; 0 <= i && i < n; Perm({:src[i]:}, 1\2));
  ensures (\forall int i; 0 <= i && i < n && succeeds; {:dst[i]:} == src[i]);
@*/
void __vercors_cuda_memcpy(unsigned int* dst, unsigned int* src, int n, int kind, bool succeeds);

/*@
  requires n >= 0;
  requires 0 <= kind && kind <= 4;
  context n > 0 ==> dst != NULL ** src != NULL;
  context n > 0 ==> \pointer_length(dst) >= n ** \pointer_length(src) >= n;
  context (\forall* int i; 0 <= i && i < n; Perm({:dst[i]:}, write));
  context (\forall* int i; 0 <= i && i < n; Perm({:src[i]:}, 1\2));
  ensures (\forall int i; 0 <= i && i < n && succeeds; {:dst[i]:} == src[i]);
@*/
void __vercors_cuda_memcpy(float* dst, float* src, int n, int kind, bool succeeds);

/*@
  requires n >= 0;
  requires 0 <= kind && kind <= 4;
  context n > 0 ==> dst != NULL ** src != NULL;
  context n > 0 ==> \pointer_length(dst) >= n ** \pointer_length(src) >= n;
  context (\forall* int i; 0 <= i && i < n; Perm({:dst[i]:}, write));
  context (\forall* int i; 0 <= i && i < n; Perm({:src[i]:}, 1\2));
  ensures (\forall int i; 0 <= i && i < n && succeeds; {:dst[i]:} == src[i]);
@*/
void __vercors_cuda_memcpy(double* dst, double* src, int n, int kind, bool succeeds);

/*@
  requires n >= 0;
  requires 0 <= kind && kind <= 4;
  context n > 0 ==> dst != NULL ** src != NULL;
  context n > 0 ==> \pointer_length(dst) >= n ** \pointer_length(src) >= n;
  context (\forall* int i; 0 <= i && i < n; Perm({:dst[i]:}, write));
  context (\forall* int i; 0 <= i && i < n; Perm({:src[i]:}, 1\2));
  ensures (\forall int i; 0 <= i && i < n && succeeds; {:dst[i]:} == src[i]);
@*/
void __vercors_cuda_memcpy(char* dst, char* src, int n, int kind, bool succeeds);

/*@
  requires n >= 0;
  requires 0 <= kind && kind <= 4;
  context n > 0 ==> dst != NULL ** src != NULL;
  context n > 0 ==> \pointer_length(dst) >= n ** \pointer_length(src) >= n;
  context (\forall* int i; 0 <= i && i < n; Perm({:dst[i]:}, write));
  context (\forall* int i; 0 <= i && i < n; Perm({:src[i]:}, 1\2));
  ensures (\forall int i; 0 <= i && i < n && succeeds; {:dst[i]:} == src[i]);
@*/
void __vercors_cuda_memcpy(bool* dst, bool* src, int n, int kind, bool succeeds);

/*@
  requires n >= 0;
  requires 0 <= kind && kind <= 4;
  context n > 0 ==> dst != NULL ** src != NULL;
  context n > 0 ==> \pointer_length(dst) >= n ** \pointer_length(src) >= n;
  context (\forall* int i; 0 <= i && i < n; Perm({:dst[i]:}, write));
  context (\forall* int i; 0 <= i && i < n; Perm({:src[i]:}, 1\2));
  ensures (\forall int i; 0 <= i && i < n && succeeds; {:dst[i]:} == src[i]);
@*/
void __vercors_cuda_memcpy(long* dst, long* src, int n, int kind, bool succeeds);

// Warp votes. VerCors does not model the other threads of the warp, so the
// result is only partly known: __any_sync is non-zero when the predicate of
// this thread holds, __all_sync is zero when it does not.
// The calling thread must be in the mask. Its lane is threadIdx.x % 32, which
// is the lane for one-dimensional blocks, and for blocks whose x size is a
// multiple of 32. With the full mask 0xffffffff, all threads of the
// block must reach the vote (as for __syncthreads); for other masks, VerCors
// does not check that the other threads in the mask reach it.
#define __vercors_lane_id ((unsigned int) (threadIdx.x % 32))
#define __any_sync(mask, predicate) __vercors_any_sync((mask), (predicate), __vercors_lane_id)
#define __all_sync(mask, predicate) __vercors_all_sync((mask), (predicate), __vercors_lane_id)
//@ requires 0 <= lane && lane < 32 && 0 <= mask && mask <= 4294967295 && ((mask >> lane) & ((unsigned int) 1)) == 1;
//@ ensures predicate != 0 ==> \result != 0;
unsigned int __vercors_any_sync(unsigned int mask, int predicate, unsigned int lane);
//@ requires 0 <= lane && lane < 32 && 0 <= mask && mask <= 4294967295 && ((mask >> lane) & ((unsigned int) 1)) == 1;
//@ ensures predicate == 0 ==> \result == 0;
unsigned int __vercors_all_sync(unsigned int mask, int predicate, unsigned int lane);

#endif
