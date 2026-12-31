/* Copyright (c) 2022, NVIDIA CORPORATION. All rights reserved.
 *
 * Redistribution and use in source and binary forms, with or without
 * modification, are permitted provided that the following conditions
 * are met:
 *  * Redistributions of source code must retain the above copyright
 *    notice, this list of conditions and the following disclaimer.
 *  * Redistributions in binary form must reproduce the above copyright
 *    notice, this list of conditions and the following disclaimer in the
 *    documentation and/or other materials provided with the distribution.
 *  * Neither the name of NVIDIA CORPORATION nor the names of its
 *    contributors may be used to endorse or promote products derived
 *    from this software without specific prior written permission.
 *
 * THIS SOFTWARE IS PROVIDED BY THE COPYRIGHT HOLDERS ``AS IS'' AND ANY
 * EXPRESS OR IMPLIED WARRANTIES, INCLUDING, BUT NOT LIMITED TO, THE
 * IMPLIED WARRANTIES OF MERCHANTABILITY AND FITNESS FOR A PARTICULAR
 * PURPOSE ARE DISCLAIMED.  IN NO EVENT SHALL THE COPYRIGHT OWNER OR
 * CONTRIBUTORS BE LIABLE FOR ANY DIRECT, INDIRECT, INCIDENTAL, SPECIAL,
 * EXEMPLARY, OR CONSEQUENTIAL DAMAGES (INCLUDING, BUT NOT LIMITED TO,
 * PROCUREMENT OF SUBSTITUTE GOODS OR SERVICES; LOSS OF USE, DATA, OR
 * PROFITS; OR BUSINESS INTERRUPTION) HOWEVER CAUSED AND ON ANY THEORY
 * OF LIABILITY, WHETHER IN CONTRACT, STRICT LIABILITY, OR TORT
 * (INCLUDING NEGLIGENCE OR OTHERWISE) ARISING IN ANY WAY OUT OF THE USE
 * OF THIS SOFTWARE, EVEN IF ADVISED OF THE POSSIBILITY OF SUCH DAMAGE.
 */

//:: cases CudaSamplesStreamOrderedAllocation
//:: tool silicon
//:: verdict Pass
// vercors-only: nvcc needs helper_cuda.h from cuda-samples/Common

/* From NVIDIA/cuda-samples, cpp/2_Concepts_and_Techniques/streamOrderedAllocation,
 * with VerCors annotations. Changes: the number of blocks is computed with
 * integers instead of ceil on floats, and the loop of
 * streamOrderedAllocationPostSync is a function with a contract. cudaSetDevice(dev)
 * is removed: findCudaDevice already does that. The host checks that malloc succeeds.
 *
 * Verified: memory safety and race freedom of the kernel and the host code, for
 * vectors of any size that is a multiple of 256, and that c is the sum of a and
 * b: the memory of the device is only used by the stream between its allocation
 * and its release. The sample does not check the launches, so these are assumed
 * to succeed.
 */

/*
 * This sample demonstrates stream ordered memory allocation on a GPU using
 * cudaMallocAsync and cudaMemPool family of APIs.
 *
 * basicStreamOrderedAllocation(): demonstrates stream ordered allocation using
 * cudaMallocAsync/cudaFreeAsync APIs with default settings.
 *
 * streamOrderedAllocationPostSync(): demonstrates if there's a synchronization
 * in between allocations, then setting the release threshold on the pool will
 * make sure the synchronize will not free memory back to the OS.
 */

// System includes
#include <assert.h>
#include <climits>
#include <stdio.h>

// CUDA runtime
#include <cuda_runtime.h>

// helper functions and utilities to work with CUDA
#include <helper_cuda.h>
#include <helper_functions.h>

#define MAX_ITER 20

/* Add two vectors on the GPU */
/*@
  extract_body
  kernel_dim 1;
  context blockDim.x == 256;
  context_everywhere N == 256 * gridDim.x;
  context_everywhere a != NULL && \pointer_length(a) == N;
  context_everywhere b != NULL && \pointer_length(b) == N;
  context_everywhere c != NULL && \pointer_length(c) == N;
  context Perm({:a[\gtid]:}, 1\2) ** Perm({:2:b[\gtid]:}, 1\2) ** Perm({:3:c[\gtid]:}, write);
  ensures {:3:c[\gtid]:} == a[\gtid] + b[\gtid];
@*/
__global__ void vectorAddGPU(/*@unique<1>*/ const float *a, /*@unique<2>*/ const float *b, /*@unique<3>*/ float *c, int N)
{
    int idx = blockIdx.x * blockDim.x + threadIdx.x;

    if (idx < N) {
        c[idx] = a[idx] + b[idx];
    }
}

/*@
  requires dev >= 0 && cuda_assume_launch_succeeds();
  requires 0 < nelem && nelem <= 2147483392 && nelem % 256 == 0;
  context a != NULL && \pointer_length(a) == nelem;
  context b != NULL && \pointer_length(b) == nelem;
  context c != NULL && \pointer_length(c) == nelem;
  context (\forall* int i; 0 <= i && i < nelem; Perm({:a[i]:}, write));
  context (\forall* int i; 0 <= i && i < nelem; Perm({:b[i]:}, write));
  context (\forall* int i; 0 <= i && i < nelem; Perm({:c[i]:}, write));
  ensures (\forall int i; 0 <= i && i < nelem; {:c[i]:} == a[i] + b[i]);
@*/
//@ exits \exit_status == 1;
int basicStreamOrderedAllocation(const int dev, const int nelem, /*@unique<4>*/ const float *a, /*@unique<5>*/ const float *b, /*@unique<6>*/ float *c)
{
    /*@unique<1>*/ float *d_a; // Device buffers
    /*@unique<2>*/ float *d_b;
    /*@unique<3>*/ float *d_c;
    float  errorNorm, refNorm, ref, diff;
    size_t bytes = nelem * sizeof(float);

    cudaStream_t stream;
    printf("Starting basicStreamOrderedAllocation()\n");
    checkCudaErrors(cudaStreamCreateWithFlags(&stream, cudaStreamNonBlocking));

    checkCudaErrors(cudaMallocAsync(&d_a, bytes, stream));
    checkCudaErrors(cudaMallocAsync(&d_b, bytes, stream));
    checkCudaErrors(cudaMallocAsync(&d_c, bytes, stream));
    checkCudaErrors(cudaMemcpyAsync(d_a, a, bytes, cudaMemcpyHostToDevice, stream));
    checkCudaErrors(cudaMemcpyAsync(d_b, b, bytes, cudaMemcpyHostToDevice, stream));

    dim3 block(256);
    dim3 grid((nelem + 255) / 256);
    vectorAddGPU<<<grid, block, 0, stream>>>(d_a, d_b, d_c, nelem);

    checkCudaErrors(cudaFreeAsync(d_a, stream));
    checkCudaErrors(cudaFreeAsync(d_b, stream));
    checkCudaErrors(cudaMemcpyAsync(c, d_c, bytes, cudaMemcpyDeviceToHost, stream));
    checkCudaErrors(cudaFreeAsync(d_c, stream));
    checkCudaErrors(cudaStreamSynchronize(stream));

    /* Compare the results */
    printf("> Checking the results from vectorAddGPU() ...\n");
    errorNorm = 0.f;
    refNorm   = 0.f;

    /*@
      loop_invariant 0 <= n && n <= nelem;
      loop_invariant a != NULL && \pointer_length(a) == nelem;
      loop_invariant b != NULL && \pointer_length(b) == nelem;
      loop_invariant c != NULL && \pointer_length(c) == nelem;
      loop_invariant (\forall* int i; 0 <= i && i < nelem; Perm({:a[i]:}, write));
      loop_invariant (\forall* int i; 0 <= i && i < nelem; Perm({:b[i]:}, write));
      loop_invariant (\forall* int i; 0 <= i && i < nelem; Perm({:c[i]:}, write));
      loop_invariant (\forall int i; 0 <= i && i < nelem; {:c[i]:} == a[i] + b[i]);
    @*/
    for (int n = 0; n < nelem; n++) {
        ref  = a[n] + b[n];
        diff = c[n] - ref;
        errorNorm += diff * diff;
        refNorm += ref * ref;
    }

    errorNorm = (float)sqrt((double)errorNorm);
    refNorm   = (float)sqrt((double)refNorm);
    if (errorNorm / refNorm < 1.e-6f)
        printf("basicStreamOrderedAllocation PASSED\n");

    checkCudaErrors(cudaStreamDestroy(stream));

    return errorNorm / refNorm < 1.e-6f ? EXIT_SUCCESS : EXIT_FAILURE;
}

// The loop of streamOrderedAllocationPostSync
/*@
  requires cuda_assume_launch_succeeds();
  context cuda_stream(stream);
  requires 0 < nelem && nelem <= 2147483392 && nelem % 256 == 0;
  context a != NULL && \pointer_length(a) == nelem;
  context b != NULL && \pointer_length(b) == nelem;
  context c != NULL && \pointer_length(c) == nelem;
  context (\forall* int i; 0 <= i && i < nelem; Perm({:a[i]:}, write));
  context (\forall* int i; 0 <= i && i < nelem; Perm({:b[i]:}, write));
  context (\forall* int i; 0 <= i && i < nelem; Perm({:c[i]:}, write));
  ensures (\forall int i; 0 <= i && i < nelem; {:c[i]:} == a[i] + b[i]);
@*/
//@ exits \exit_status == 1;
void iterations(const int nelem, /*@unique<4>*/ const float *a, /*@unique<5>*/ const float *b, /*@unique<6>*/ float *c, cudaStream_t stream)
{
    /*@unique<1>*/ float *d_a; // Device buffers
    /*@unique<2>*/ float *d_b;
    /*@unique<3>*/ float *d_c;
    size_t bytes = nelem * sizeof(float);

    /*@
      loop_invariant 0 <= i && i <= 20 && cuda_assume_launch_succeeds();
      loop_invariant 0 < nelem && nelem <= 2147483392 && nelem % 256 == 0 && bytes == nelem * 4;
      loop_invariant cuda_stream(stream);
      loop_invariant a != NULL && \pointer_length(a) == nelem;
      loop_invariant b != NULL && \pointer_length(b) == nelem;
      loop_invariant c != NULL && \pointer_length(c) == nelem;
      loop_invariant (\forall* int i; 0 <= i && i < nelem; Perm({:a[i]:}, write));
      loop_invariant (\forall* int i; 0 <= i && i < nelem; Perm({:b[i]:}, write));
      loop_invariant (\forall* int i; 0 <= i && i < nelem; Perm({:c[i]:}, write));
      loop_invariant i > 0 ==> (\forall int k; 0 <= k && k < nelem; {:c[k]:} == a[k] + b[k]);
    @*/
    for (int i = 0; i < MAX_ITER; i++) {
        checkCudaErrors(cudaMallocAsync(&d_a, bytes, stream));
        checkCudaErrors(cudaMallocAsync(&d_b, bytes, stream));
        checkCudaErrors(cudaMallocAsync(&d_c, bytes, stream));
        checkCudaErrors(cudaMemcpyAsync(d_a, a, bytes, cudaMemcpyHostToDevice, stream));
        checkCudaErrors(cudaMemcpyAsync(d_b, b, bytes, cudaMemcpyHostToDevice, stream));

        dim3 block(256);
        dim3 grid((nelem + 255) / 256);
        vectorAddGPU<<<grid, block, 0, stream>>>(d_a, d_b, d_c, nelem);

        checkCudaErrors(cudaFreeAsync(d_a, stream));
        checkCudaErrors(cudaFreeAsync(d_b, stream));
        checkCudaErrors(cudaMemcpyAsync(c, d_c, bytes, cudaMemcpyDeviceToHost, stream));
        checkCudaErrors(cudaFreeAsync(d_c, stream));
        checkCudaErrors(cudaStreamSynchronize(stream));
    }
}

// streamOrderedAllocationPostSync(): demonstrates If the application wants the
// memory to persist in the pool beyond synchronization, then it sets the
// release threshold on the pool. This way, when the application reaches the
// "steady state", it is no longer allocating/freeing memory from the OS.
/*@
  requires dev >= 0 && cuda_assume_launch_succeeds();
  requires 0 < nelem && nelem <= 2147483392 && nelem % 256 == 0;
  context a != NULL && \pointer_length(a) == nelem;
  context b != NULL && \pointer_length(b) == nelem;
  context c != NULL && \pointer_length(c) == nelem;
  context (\forall* int i; 0 <= i && i < nelem; Perm({:a[i]:}, write));
  context (\forall* int i; 0 <= i && i < nelem; Perm({:b[i]:}, write));
  context (\forall* int i; 0 <= i && i < nelem; Perm({:c[i]:}, write));
  ensures (\forall int i; 0 <= i && i < nelem; {:c[i]:} == a[i] + b[i]);
@*/
//@ exits \exit_status == 1;
int streamOrderedAllocationPostSync(const int dev, const int nelem, /*@unique<4>*/ const float *a, /*@unique<5>*/ const float *b, /*@unique<6>*/ float *c)
{
    float  errorNorm, refNorm, ref, diff;
    size_t bytes = nelem * sizeof(float);

    cudaStream_t  stream;
    cudaMemPool_t memPool;
    cudaEvent_t   start, end;
    printf("Starting streamOrderedAllocationPostSync()\n");
    checkCudaErrors(cudaStreamCreateWithFlags(&stream, cudaStreamNonBlocking));
    checkCudaErrors(cudaEventCreate(&start));
    checkCudaErrors(cudaEventCreate(&end));

    checkCudaErrors(cudaDeviceGetDefaultMemPool(&memPool, dev));
    uint64_t thresholdVal = ULONG_MAX;
    // set high release threshold on the default pool so that cudaFreeAsync will
    // not actually release memory to the system. By default, the release
    // threshold for a memory pool is set to zero. This implies that the CUDA
    // driver is allowed to release a memory chunk back to the system as long as
    // it does not contain any active suballocations.
    checkCudaErrors(cudaMemPoolSetAttribute(memPool, cudaMemPoolAttrReleaseThreshold, (void *)&thresholdVal));

    // Record the start event
    checkCudaErrors(cudaEventRecord(start, stream));
    iterations(nelem, a, b, c, stream);
    checkCudaErrors(cudaEventRecord(end, stream));
    // Wait for the end event to complete
    checkCudaErrors(cudaEventSynchronize(end));

    float msecTotal = 0.0f;
    checkCudaErrors(cudaEventElapsedTime(&msecTotal, start, end));
    printf("Total elapsed time = %f ms over %d iterations\n", msecTotal, MAX_ITER);

    /* Compare the results */
    printf("> Checking the results from vectorAddGPU() ...\n");
    errorNorm = 0.f;
    refNorm   = 0.f;

    /*@
      loop_invariant 0 <= n && n <= nelem;
      loop_invariant a != NULL && \pointer_length(a) == nelem;
      loop_invariant b != NULL && \pointer_length(b) == nelem;
      loop_invariant c != NULL && \pointer_length(c) == nelem;
      loop_invariant (\forall* int i; 0 <= i && i < nelem; Perm({:a[i]:}, write));
      loop_invariant (\forall* int i; 0 <= i && i < nelem; Perm({:b[i]:}, write));
      loop_invariant (\forall* int i; 0 <= i && i < nelem; Perm({:c[i]:}, write));
      loop_invariant (\forall int i; 0 <= i && i < nelem; {:c[i]:} == a[i] + b[i]);
    @*/
    for (int n = 0; n < nelem; n++) {
        ref  = a[n] + b[n];
        diff = c[n] - ref;
        errorNorm += diff * diff;
        refNorm += ref * ref;
    }

    errorNorm = (float)sqrt((double)errorNorm);
    refNorm   = (float)sqrt((double)refNorm);
    if (errorNorm / refNorm < 1.e-6f)
        printf("streamOrderedAllocationPostSync PASSED\n");

    checkCudaErrors(cudaStreamDestroy(stream));

    return errorNorm / refNorm < 1.e-6f ? EXIT_SUCCESS : EXIT_FAILURE;
}

//@ requires argc >= 1 && argv != NULL && \pointer_length(argv) == argc;
//@ requires (\forall* int i; 0 <= i && i < argc; Perm(argv[i], 1\2));
//@ requires cuda_assume_launch_succeeds();
//@ exits \exit_status == 1 || \exit_status == 2;
int main(int argc, char **argv)
{
    int    nelem;
    int    dev = 0; // use default device 0
    size_t bytes;
    /*@unique<4>*/ float *a; // Host
    /*@unique<5>*/ float *b;
    /*@unique<6>*/ float *c;

    if (checkCmdLineFlag(argc, (const char **)argv, "help")) {
        printf("Usage:  streamOrderedAllocation [OPTION]\n\n");
        printf("Options:\n");
        printf("  --device=[device #]  Specify the device to be used\n");
        return EXIT_SUCCESS;
    }

    dev = findCudaDevice(argc, (const char **)argv);

    int isMemPoolSupported = 0;
    checkCudaErrors(cudaDeviceGetAttribute(&isMemPoolSupported, cudaDevAttrMemoryPoolsSupported, dev));
    if (!isMemPoolSupported) {
        printf("Waiving execution as device does not support Memory Pools\n");
        exit(EXIT_WAIVED);
    }

    // Allocate CPU memory.
    nelem = 1048576;
    bytes = nelem * sizeof(float);

    a = (/*@unique<4>*/ float *)malloc(bytes);
    b = (/*@unique<5>*/ float *)malloc(bytes);
    c = (/*@unique<6>*/ float *)malloc(bytes);
    if (a == NULL || b == NULL || c == NULL) {
        exit(EXIT_FAILURE); // Added: malloc may fail
    }
    /* Initialize the vectors. */
    /*@
      loop_invariant 0 <= n && n <= nelem && nelem == 1048576;
      loop_invariant a != NULL && \pointer_length(a) == nelem;
      loop_invariant b != NULL && \pointer_length(b) == nelem;
      loop_invariant (\forall* int i; 0 <= i && i < nelem; Perm({:a[i]:}, write));
      loop_invariant (\forall* int i; 0 <= i && i < nelem; Perm({:b[i]:}, write));
    @*/
    for (int n = 0; n < nelem; n++) {
        a[n] = rand() / (float)RAND_MAX;
        b[n] = rand() / (float)RAND_MAX;
    }

    int ret1 = basicStreamOrderedAllocation(dev, nelem, a, b, c);
    int ret2 = streamOrderedAllocationPostSync(dev, nelem, a, b, c);

    /* Memory clean up */
    free(a);
    free(b);
    free(c);

    return ((ret1 == EXIT_SUCCESS && ret2 == EXIT_SUCCESS) ? EXIT_SUCCESS : EXIT_FAILURE);
}
