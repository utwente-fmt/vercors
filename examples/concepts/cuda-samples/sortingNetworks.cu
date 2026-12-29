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

//:: cases CudaSamplesSortingNetworks
//:: tool silicon
//:: verdict Pass
// vercors-only: the kernels have no body

/* From NVIDIA/cuda-samples, cpp/2_Concepts_and_Techniques/sortingNetworks, with VerCors annotations: the whole program.
 *
 * The main program with the bitonic sort. (The sample has a second function, oddEvenMergeSort,
 * that the main program does not use. Its kernels are verified in sortingNetworks_oddEven*.cu.)
 * The kernels have a contract but no body here. They are verified with these contracts in
 * sortingNetworks_bitonic*.cu.
 *
 * Changes:
 * - factorRadix2 has (*log2L)++ instead of *log2L++. The latter moves the pointer, so it reads
 *   outside the variable. The result is not used.
 * - The program stops when malloc fails, which the sample does not check.
 * - The checks of the result on the CPU (validateSortedKeys and validateValues) have a contract
 *   but no body.
 *
 * Verified: memory safety and race freedom of the host, for all array lengths of the sample. Not
 * verified: that the result is sorted.
 *
 * Use --opaque-bitwise-operators and --no-infer-heap-context-into-frame and --no-dead-code-check, which save time.
 */

#include <assert.h>
#include <cooperative_groups.h>
#include <cuda_runtime.h>
#include <helper_cuda.h>
#include <helper_functions.h>
#include <stdio.h>
#include <stdlib.h>

typedef unsigned int uint;

#define SHARED_SIZE_LIMIT 1024U

/*@
  // The strides
  pure bool isStride(int s) = s == 1 || s == 2 || s == 4 || s == 8 || s == 16 || s == 32 || s == 64 || s == 128 || s == 256 || s == 512 || s == 1024 || s == 2048 || s == 4096 || s == 8192 || s == 16384 || s == 32768 || s == 65536 || s == 131072 || s == 262144 || s == 524288;

  // The thread that compares element k with another one in a stage with stride s
  requires 0 <= k && k < 1048576 && isStride(s);
  ensures 0 <= \result && \result < 524288;
  pure int owner(int k, int s) = s == 524288 ? k / 1048576 * 524288 + k % 524288 : s == 262144 ? k / 524288 * 262144 + k % 262144 : s == 131072 ? k / 262144 * 131072 + k % 131072 : s == 65536 ? k / 131072 * 65536 + k % 65536 : s == 32768 ? k / 65536 * 32768 + k % 32768 : s == 16384 ? k / 32768 * 16384 + k % 16384 : s == 8192 ? k / 16384 * 8192 + k % 8192 : s == 4096 ? k / 8192 * 4096 + k % 4096 : s == 2048 ? k / 4096 * 2048 + k % 2048 : s == 1024 ? k / 2048 * 1024 + k % 1024 : s == 512 ? k / 1024 * 512 + k % 512 : s == 256 ? k / 512 * 256 + k % 256 : s == 128 ? k / 256 * 128 + k % 128 : s == 64 ? k / 128 * 64 + k % 64 : s == 32 ? k / 64 * 32 + k % 32 : s == 16 ? k / 32 * 16 + k % 16 : s == 8 ? k / 16 * 8 + k % 8 : s == 4 ? k / 8 * 4 + k % 4 : s == 2 ? k / 4 * 2 + k % 2 : k / 2 * 1 + k % 1;
@*/

// The kernels, with the contracts that are verified in sortingNetworks_*.cu
/*@
  kernel_dim 1;
  context blockDim.x == 512;
  context_everywhere d_DstKey != NULL && \pointer_length(d_DstKey) == 1024 * gridDim.x;
  context_everywhere d_SrcKey != NULL && \pointer_length(d_SrcKey) == 1024 * gridDim.x;
  context_everywhere d_DstVal != NULL && \pointer_length(d_DstVal) == 1024 * gridDim.x;
  context_everywhere d_SrcVal != NULL && \pointer_length(d_SrcVal) == 1024 * gridDim.x;
  context_everywhere 1024 * gridDim.x <= 2147483647;
  requires arrayLength == 1024 || arrayLength == 2 || arrayLength == 4 || arrayLength == 8 || arrayLength == 16 || arrayLength == 32 || arrayLength == 64 || arrayLength == 128 || arrayLength == 256 || arrayLength == 512;
  requires dir == 0 || dir == 1;
  context (\forall* int i; 0 <= i && i < 2; Perm({:d_DstKey[threadIdx.x + 512 * i + 1024 * blockIdx.x]:}, write));
  context (\forall* int i; 0 <= i && i < 2; Perm({:d_DstVal[threadIdx.x + 512 * i + 1024 * blockIdx.x]:}, write));
  context (\forall* int i; 0 <= i && i < 2; Perm({:d_SrcKey[threadIdx.x + 512 * i + 1024 * blockIdx.x]:}, 1\2));
  context (\forall* int i; 0 <= i && i < 2; Perm({:d_SrcVal[threadIdx.x + 512 * i + 1024 * blockIdx.x]:}, 1\2));
@*/
__global__ void
bitonicSortShared(/*@unique<1>*/ uint *d_DstKey, /*@unique<2>*/ uint *d_DstVal, /*@unique<3>*/ uint *d_SrcKey, /*@unique<4>*/ uint *d_SrcVal, uint arrayLength, uint dir);

/*@
  kernel_dim 1;
  context blockDim.x == 512;
  context_everywhere d_DstKey != NULL && \pointer_length(d_DstKey) == 1024 * gridDim.x;
  context_everywhere d_SrcKey != NULL && \pointer_length(d_SrcKey) == 1024 * gridDim.x;
  context_everywhere d_DstVal != NULL && \pointer_length(d_DstVal) == 1024 * gridDim.x;
  context_everywhere d_SrcVal != NULL && \pointer_length(d_SrcVal) == 1024 * gridDim.x;
  context_everywhere 1024 * gridDim.x <= 2147483647;
  context (\forall* int i; 0 <= i && i < 2; Perm({:d_DstKey[threadIdx.x + 512 * i + 1024 * blockIdx.x]:}, write));
  context (\forall* int i; 0 <= i && i < 2; Perm({:d_DstVal[threadIdx.x + 512 * i + 1024 * blockIdx.x]:}, write));
  context (\forall* int i; 0 <= i && i < 2; Perm({:d_SrcKey[threadIdx.x + 512 * i + 1024 * blockIdx.x]:}, 1\2));
  context (\forall* int i; 0 <= i && i < 2; Perm({:d_SrcVal[threadIdx.x + 512 * i + 1024 * blockIdx.x]:}, 1\2));
@*/
__global__ void bitonicSortShared1(/*@unique<1>*/ uint *d_DstKey, /*@unique<2>*/ uint *d_DstVal, /*@unique<3>*/ uint *d_SrcKey, /*@unique<4>*/ uint *d_SrcVal);

/*@
  kernel_dim 1;
  context blockDim.x == 512;
  context_everywhere d_DstKey != NULL && \pointer_length(d_DstKey) == 1024 * gridDim.x && d_SrcKey == d_DstKey;
  context_everywhere d_DstVal != NULL && \pointer_length(d_DstVal) == 1024 * gridDim.x && d_SrcVal == d_DstVal;
  context_everywhere 1024 * gridDim.x <= 2147483647;
  requires 2 <= arrayLength && arrayLength <= 2147483648 && 0 <= size && size <= 2147483648;
  requires dir == 0 || dir == 1;
  context (\forall* int i; 0 <= i && i < 2; Perm({:d_DstKey[threadIdx.x + 512 * i + 1024 * blockIdx.x]:}, write));
  context (\forall* int i; 0 <= i && i < 2; Perm({:d_DstVal[threadIdx.x + 512 * i + 1024 * blockIdx.x]:}, write));
@*/
__global__ void bitonicMergeShared(/*@unique<1>*/ uint *d_DstKey,
                                   /*@unique<2>*/ uint *d_DstVal,
                                   /*@unique<1>*/ uint *d_SrcKey,
                                   /*@unique<2>*/ uint *d_SrcVal,
                                   uint  arrayLength,
                                   uint  size,
                                   uint  dir);

/*@
  kernel_dim 1;
  // The host always sorts 1048576 elements
  context blockDim.x == 256 && gridDim.x == 2048;
  context_everywhere d_DstKey != NULL && \pointer_length(d_DstKey) == 1048576 && d_SrcKey == d_DstKey;
  context_everywhere d_DstVal != NULL && \pointer_length(d_DstVal) == 1048576 && d_SrcVal == d_DstVal;
  requires isStride(stride);
  requires 2 <= arrayLength && arrayLength <= 1048576 && 2 <= size && size <= 1048576;
  requires dir == 0 || dir == 1;
  context (\forall* int k; 0 <= k && k < 1048576 && threadIdx.x == owner(k, stride) % 256 && blockIdx.x == owner(k, stride) / 256; Perm({:d_DstKey[k]:}, write));
  context (\forall* int k; 0 <= k && k < 1048576 && threadIdx.x == owner(k, stride) % 256 && blockIdx.x == owner(k, stride) / 256; Perm({:d_DstVal[k]:}, write));
@*/
__global__ void bitonicMergeGlobal(/*@unique<1>*/ uint *d_DstKey,
                                   /*@unique<2>*/ uint *d_DstVal,
                                   /*@unique<1>*/ uint *d_SrcKey,
                                   /*@unique<2>*/ uint *d_SrcVal,
                                   uint  arrayLength,
                                   uint  size,
                                   uint  stride,
                                   uint  dir);

/*@
  context log2L != NULL && \pointer_length(log2L) >= 1;
  context Perm(log2L[0], write);
  requires L == 1 || L == 2 || L == 4 || L == 8 || L == 16 || L == 32 || L == 64 || L == 128 || L == 256 || L == 512 || L == 1024 || L == 2048 || L == 4096 || L == 8192 || L == 16384 || L == 32768 || L == 65536 || L == 131072 || L == 262144 || L == 524288 || L == 1048576;
  ensures \result == 1;
@*/
uint factorRadix2(uint *log2L, uint L)
{
    if (!L) {
        *log2L = 0;
        return 0;
    }
    else {
        /*@
          loop_invariant Perm(log2L[0], write);
          loop_invariant L == 1 || L == 2 || L == 4 || L == 8 || L == 16 || L == 32 || L == 64 || L == 128 || L == 256 || L == 512 || L == 1024 || L == 2048 || L == 4096 || L == 8192 || L == 16384 || L == 32768 || L == 65536 || L == 131072 || L == 262144 || L == 524288 || L == 1048576;
        @*/
        for (*log2L = 0; (L & 1) == 0; L >>= 1, (*log2L)++)
            ;

        return L;
    }
}

/*@
  requires batchSize * arrayLength == 1048576 && 0 < batchSize;
  requires arrayLength == 64 || arrayLength == 128 || arrayLength == 256 || arrayLength == 512 || arrayLength == 1024 || arrayLength == 2048 || arrayLength == 4096 || arrayLength == 8192 || arrayLength == 16384 || arrayLength == 32768 || arrayLength == 65536 || arrayLength == 131072 || arrayLength == 262144 || arrayLength == 524288 || arrayLength == 1048576;
  requires dir == 0 || dir == 1;
  context d_DstKey != NULL && \pointer_length(d_DstKey) == 1048576;
  context d_DstVal != NULL && \pointer_length(d_DstVal) == 1048576;
  context d_SrcKey != NULL && \pointer_length(d_SrcKey) == 1048576;
  context d_SrcVal != NULL && \pointer_length(d_SrcVal) == 1048576;
  context (\forall* int k; 0 <= k && k < 1048576; Perm({:d_DstKey[k]:}, write));
  context (\forall* int k; 0 <= k && k < 1048576; Perm({:d_DstVal[k]:}, write));
  context (\forall* int k; 0 <= k && k < 1048576; Perm({:d_SrcKey[k]:}, 1\2));
  context (\forall* int k; 0 <= k && k < 1048576; Perm({:d_SrcVal[k]:}, 1\2));
@*/
uint bitonicSort(/*@ device @*/ /*@unique<1>*/ uint *d_DstKey, /*@ device @*/ /*@unique<2>*/ uint *d_DstVal, /*@ device @*/ /*@unique<3>*/ uint *d_SrcKey, /*@ device @*/ /*@unique<4>*/ uint *d_SrcVal, uint batchSize, uint arrayLength, uint dir)
{
    // Nothing to sort
    if (arrayLength < 2)
        return 0;

    // Only power-of-two array lengths are supported by this implementation
    uint log2L;
    uint factorizationRemainder = factorRadix2(&log2L, arrayLength);
    assert(factorizationRemainder == 1);

    dir = (dir != 0);

    uint blockCount  = batchSize * arrayLength / SHARED_SIZE_LIMIT;
    uint threadCount = SHARED_SIZE_LIMIT / 2;

    if (arrayLength <= SHARED_SIZE_LIMIT) {
        assert((batchSize * arrayLength) % SHARED_SIZE_LIMIT == 0);
        bitonicSortShared<<<blockCount, threadCount>>>(d_DstKey, d_DstVal, d_SrcKey, d_SrcVal, arrayLength, dir);
    }
    else {
        bitonicSortShared1<<<blockCount, threadCount>>>(d_DstKey, d_DstVal, d_SrcKey, d_SrcVal);

        /*@
          loop_invariant size == 2048 || size == 4096 || size == 8192 || size == 16384 || size == 32768 || size == 65536 || size == 131072 || size == 262144 || size == 524288 || size == 1048576 || size == 2097152;
          loop_invariant size <= 2 * arrayLength;
          loop_invariant (\forall* int k; 0 <= k && k < 1048576; Perm({:d_DstKey[k]:}, write));
          loop_invariant (\forall* int k; 0 <= k && k < 1048576; Perm({:d_DstVal[k]:}, write));
        @*/
        for (uint size = 2 * SHARED_SIZE_LIMIT; size <= arrayLength; size <<= 1) {
            /*@
              loop_invariant stride == 0 || isStride(stride);
              loop_invariant (\forall* int k; 0 <= k && k < 1048576; Perm({:d_DstKey[k]:}, write));
              loop_invariant (\forall* int k; 0 <= k && k < 1048576; Perm({:d_DstVal[k]:}, write));
            @*/
            for (unsigned stride = size / 2; stride > 0; stride >>= 1)
                if (stride >= SHARED_SIZE_LIMIT) {
                    bitonicMergeGlobal<<<(batchSize * arrayLength) / 512, 256>>>(
                        d_DstKey, d_DstVal, d_DstKey, d_DstVal, arrayLength, size, stride, dir);
                }
                else {
                    bitonicMergeShared<<<blockCount, threadCount>>>(
                        d_DstKey, d_DstVal, d_DstKey, d_DstVal, arrayLength, size, dir);
                    break;
                }
        }
    }

    return threadCount;
}

// The checks of the result on the CPU
/*@
  requires batchSize * arrayLength == 1048576;
  context resKey != NULL && \pointer_length(resKey) == 1048576 && srcKey != NULL && \pointer_length(srcKey) == 1048576;
  context (\forall* int k; 0 <= k && k < 1048576; Perm({:resKey[k]:}, 1\4));
  context (\forall* int k; 0 <= k && k < 1048576; Perm({:srcKey[k]:}, 1\4));
@*/
int validateSortedKeys(/*@unique<5>*/ uint *resKey, /*@unique<5>*/ uint *srcKey, uint batchSize, uint arrayLength, uint numValues, uint dir);

/*@
  requires batchSize * arrayLength == 1048576;
  context resKey != NULL && \pointer_length(resKey) == 1048576 && resVal != NULL && \pointer_length(resVal) == 1048576 && srcKey != NULL && \pointer_length(srcKey) == 1048576;
  context (\forall* int k; 0 <= k && k < 1048576; Perm({:resKey[k]:}, 1\4));
  context (\forall* int k; 0 <= k && k < 1048576; Perm({:resVal[k]:}, 1\4));
  context (\forall* int k; 0 <= k && k < 1048576; Perm({:srcKey[k]:}, 1\4));
@*/
int validateValues(/*@unique<5>*/ uint *resKey, /*@unique<5>*/ uint *resVal, /*@unique<5>*/ uint *srcKey, uint batchSize, uint arrayLength);

//@ requires argc >= 1 && argv != NULL && \pointer_length(argv) == argc;
//@ requires (\forall* int i; 0 <= i && i < argc; Perm(argv[i], 1\2));
int main(int argc, char **argv)
{
    cudaError_t error;
    printf("%s Starting...\n\n", argv[0]);

    printf("Starting up CUDA context...\n");
    int dev = findCudaDevice(argc, (const char **)argv);

    /*@unique<5>*/ uint *h_InputKey;
    /*@unique<5>*/ uint *h_InputVal;
    /*@unique<5>*/ uint *h_OutputKeyGPU;
    /*@unique<5>*/ uint *h_OutputValGPU;
    /*@unique<3>*/ uint *d_InputKey;
    /*@unique<4>*/ uint *d_InputVal;
    /*@unique<1>*/ uint *d_OutputKey;
    /*@unique<2>*/ uint *d_OutputVal;
    StopWatchInterface *hTimer = NULL;

    const uint N             = 1048576;
    const uint DIR           = 0;
    const uint numValues     = 65536;
    const uint numIterations = 1;

    printf("Allocating and initializing host arrays...\n\n");
    sdkCreateTimer(&hTimer);
    h_InputKey     = (/*@unique<5>*/ uint *)malloc(N * sizeof(uint));
    h_InputVal     = (/*@unique<5>*/ uint *)malloc(N * sizeof(uint));
    h_OutputKeyGPU = (/*@unique<5>*/ uint *)malloc(N * sizeof(uint));
    h_OutputValGPU = (/*@unique<5>*/ uint *)malloc(N * sizeof(uint));
    // Added: the sample does not check this
    if (h_InputKey == NULL || h_InputVal == NULL || h_OutputKeyGPU == NULL || h_OutputValGPU == NULL) {
        exit(EXIT_FAILURE);
    }
    srand(2001);

    /*@
      loop_invariant 0 <= i && i <= 1048576;
      loop_invariant h_InputKey != NULL && \pointer_length(h_InputKey) == 1048576;
      loop_invariant (\forall* int k; 0 <= k && k < 1048576; Perm({:h_InputKey[k]:}, write));
      loop_invariant h_InputVal != NULL && \pointer_length(h_InputVal) == 1048576;
      loop_invariant (\forall* int k; 0 <= k && k < 1048576; Perm({:h_InputVal[k]:}, write));
    @*/
    for (uint i = 0; i < N; i++) {
        h_InputKey[i] = rand() % numValues;
        h_InputVal[i] = i;
    }

    printf("Allocating and initializing CUDA arrays...\n\n");
    error = cudaMalloc((void **)&d_InputKey, N * sizeof(uint));
    checkCudaErrors(error);
    error = cudaMalloc((void **)&d_InputVal, N * sizeof(uint));
    checkCudaErrors(error);
    error = cudaMalloc((void **)&d_OutputKey, N * sizeof(uint));
    checkCudaErrors(error);
    error = cudaMalloc((void **)&d_OutputVal, N * sizeof(uint));
    checkCudaErrors(error);
    error = cudaMemcpy(d_InputKey, h_InputKey, N * sizeof(uint), cudaMemcpyHostToDevice);
    checkCudaErrors(error);
    error = cudaMemcpy(d_InputVal, h_InputVal, N * sizeof(uint), cudaMemcpyHostToDevice);
    checkCudaErrors(error);

    int flag = 1;
    printf("Running GPU bitonic sort (%u identical iterations)...\n\n", numIterations);

    /*@
      loop_invariant arrayLength == 64 || arrayLength == 128 || arrayLength == 256 || arrayLength == 512 || arrayLength == 1024 || arrayLength == 2048 || arrayLength == 4096 || arrayLength == 8192 || arrayLength == 16384 || arrayLength == 32768 || arrayLength == 65536 || arrayLength == 131072 || arrayLength == 262144 || arrayLength == 524288 || arrayLength == 1048576 || arrayLength == 2097152;
      loop_invariant h_InputKey != NULL && \pointer_length(h_InputKey) == 1048576;
      loop_invariant (\forall* int k; 0 <= k && k < 1048576; Perm({:h_InputKey[k]:}, write));
      loop_invariant h_InputVal != NULL && \pointer_length(h_InputVal) == 1048576;
      loop_invariant (\forall* int k; 0 <= k && k < 1048576; Perm({:h_InputVal[k]:}, write));
      loop_invariant h_OutputKeyGPU != NULL && \pointer_length(h_OutputKeyGPU) == 1048576;
      loop_invariant (\forall* int k; 0 <= k && k < 1048576; Perm({:h_OutputKeyGPU[k]:}, write));
      loop_invariant h_OutputValGPU != NULL && \pointer_length(h_OutputValGPU) == 1048576;
      loop_invariant (\forall* int k; 0 <= k && k < 1048576; Perm({:h_OutputValGPU[k]:}, write));
      loop_invariant d_InputKey != NULL && \pointer_length(d_InputKey) == 1048576;
      loop_invariant (\forall* int k; 0 <= k && k < 1048576; Perm({:d_InputKey[k]:}, write));
      loop_invariant d_InputVal != NULL && \pointer_length(d_InputVal) == 1048576;
      loop_invariant (\forall* int k; 0 <= k && k < 1048576; Perm({:d_InputVal[k]:}, write));
      loop_invariant d_OutputKey != NULL && \pointer_length(d_OutputKey) == 1048576;
      loop_invariant (\forall* int k; 0 <= k && k < 1048576; Perm({:d_OutputKey[k]:}, write));
      loop_invariant d_OutputVal != NULL && \pointer_length(d_OutputVal) == 1048576;
      loop_invariant (\forall* int k; 0 <= k && k < 1048576; Perm({:d_OutputVal[k]:}, write));
    @*/
    for (uint arrayLength = 64; arrayLength <= N; arrayLength *= 2) {
        /*@ ghost
        if (arrayLength == 64) { assert 1048576 / arrayLength * arrayLength == 1048576; }
        else if (arrayLength == 128) { assert 1048576 / arrayLength * arrayLength == 1048576; }
        else if (arrayLength == 256) { assert 1048576 / arrayLength * arrayLength == 1048576; }
        else if (arrayLength == 512) { assert 1048576 / arrayLength * arrayLength == 1048576; }
        else if (arrayLength == 1024) { assert 1048576 / arrayLength * arrayLength == 1048576; }
        else if (arrayLength == 2048) { assert 1048576 / arrayLength * arrayLength == 1048576; }
        else if (arrayLength == 4096) { assert 1048576 / arrayLength * arrayLength == 1048576; }
        else if (arrayLength == 8192) { assert 1048576 / arrayLength * arrayLength == 1048576; }
        else if (arrayLength == 16384) { assert 1048576 / arrayLength * arrayLength == 1048576; }
        else if (arrayLength == 32768) { assert 1048576 / arrayLength * arrayLength == 1048576; }
        else if (arrayLength == 65536) { assert 1048576 / arrayLength * arrayLength == 1048576; }
        else if (arrayLength == 131072) { assert 1048576 / arrayLength * arrayLength == 1048576; }
        else if (arrayLength == 262144) { assert 1048576 / arrayLength * arrayLength == 1048576; }
        else if (arrayLength == 524288) { assert 1048576 / arrayLength * arrayLength == 1048576; }
        else { assert 1048576 / arrayLength * arrayLength == 1048576; }
        @*/
        printf("Testing array length %u (%u arrays per batch)...\n", arrayLength, N / arrayLength);
        error = cudaDeviceSynchronize();
        checkCudaErrors(error);

        sdkResetTimer(&hTimer);
        sdkStartTimer(&hTimer);
        uint threadCount = 0;

        /*@
          loop_invariant 0 <= i && i <= 1;
          loop_invariant d_InputKey != NULL && \pointer_length(d_InputKey) == 1048576;
          loop_invariant (\forall* int k; 0 <= k && k < 1048576; Perm({:d_InputKey[k]:}, write));
          loop_invariant d_InputVal != NULL && \pointer_length(d_InputVal) == 1048576;
          loop_invariant (\forall* int k; 0 <= k && k < 1048576; Perm({:d_InputVal[k]:}, write));
          loop_invariant d_OutputKey != NULL && \pointer_length(d_OutputKey) == 1048576;
          loop_invariant (\forall* int k; 0 <= k && k < 1048576; Perm({:d_OutputKey[k]:}, write));
          loop_invariant d_OutputVal != NULL && \pointer_length(d_OutputVal) == 1048576;
          loop_invariant (\forall* int k; 0 <= k && k < 1048576; Perm({:d_OutputVal[k]:}, write));
        @*/
        for (uint i = 0; i < numIterations; i++)
            threadCount =
                bitonicSort(d_OutputKey, d_OutputVal, d_InputKey, d_InputVal, N / arrayLength, arrayLength, DIR);

        error = cudaDeviceSynchronize();
        checkCudaErrors(error);

        sdkStopTimer(&hTimer);
        printf("Average time: %f ms\n\n", sdkGetTimerValue(&hTimer) / numIterations);

        if (arrayLength == N) {
            double dTimeSecs = 1.0e-3 * sdkGetTimerValue(&hTimer) / numIterations;
            printf("sortingNetworks-bitonic, Throughput = %.4f MElements/s, Time = %.5f "
                   "s, Size = %u elements, NumDevsUsed = %u, Workgroup = %u\n",
                   (1.0e-6 * (double)arrayLength / dTimeSecs),
                   dTimeSecs,
                   arrayLength,
                   1,
                   threadCount);
        }

        printf("\nValidating the results...\n");
        printf("...reading back GPU results\n");
        error = cudaMemcpy(h_OutputKeyGPU, d_OutputKey, N * sizeof(uint), cudaMemcpyDeviceToHost);
        checkCudaErrors(error);
        error = cudaMemcpy(h_OutputValGPU, d_OutputVal, N * sizeof(uint), cudaMemcpyDeviceToHost);
        checkCudaErrors(error);

        int keysFlag   = validateSortedKeys(h_OutputKeyGPU, h_InputKey, N / arrayLength, arrayLength, numValues, DIR);
        int valuesFlag = validateValues(h_OutputKeyGPU, h_OutputValGPU, h_InputKey, N / arrayLength, arrayLength);
        flag           = flag && keysFlag && valuesFlag;

        printf("\n");
    }

    printf("Shutting down...\n");
    sdkDeleteTimer(&hTimer);
    cudaFree(d_OutputVal);
    cudaFree(d_OutputKey);
    cudaFree(d_InputVal);
    cudaFree(d_InputKey);
    free(h_OutputValGPU);
    free(h_OutputKeyGPU);
    free(h_InputVal);
    free(h_InputKey);

    exit(flag ? EXIT_SUCCESS : EXIT_FAILURE);
}
