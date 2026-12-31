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

//:: cases CudaSamplesHistogram
//:: tool silicon
//:: verdict Pass
// vercors-only: nvcc needs helper_cuda.h from cuda-samples/Common

/* From NVIDIA/cuda-samples, cpp/2_Concepts_and_Techniques/histogram, with VerCors annotations: the whole program.
 *
 * The half with 256 bins: both kernels and the host. The kernel that merges 64 bins is in
 * mergeHistogram_kernels.cu.
 *
 * Changes:
 * - Left out: the kernel histogram64Kernel, which uses one array of shared memory both as bytes
 *   and as words, with its host code, and the option for the size.
 * - The random data are words instead of bytes, so that no pointer to bytes is cast to a pointer
 *   to words.
 * - The static pointer to the partial histograms is a parameter.
 * - Added: checks that malloc succeeds.
 * - The reference on the CPU counts a byte with a function that has a contract.
 *
 * The counting kernel first clears the shared memory, and then all threads count in it with
 * atomics, until the next barrier. The kernel_invariant of the barrier in between describes the
 * second part.
 *
 * Assumed (twice): a value of type uint is between 0 and 2^32 - 1.
 *
 * Verified: memory safety and race freedom. The counts are not specified.
 *
 * Use --no-infer-heap-context-into-frame and --no-dead-code-check, which save time.
 */

#include <cooperative_groups.h>
#include <cuda_runtime.h>
#include <helper_cuda.h>
#include <helper_functions.h>
#include <stdio.h>
#include <stdlib.h>
#include <assert.h>
#include <helper_timer.h>

namespace cg = cooperative_groups;

#define HISTOGRAM256_BIN_COUNT 256
#define UINT_BITS              32
typedef unsigned int  uint;
#define LOG2_WARP_SIZE 5U
#define WARP_SIZE      (1U << LOG2_WARP_SIZE)
#define WARP_COUNT 6
#define HISTOGRAM256_THREADBLOCK_SIZE 192
#define HISTOGRAM256_THREADBLOCK_MEMORY 1536
#define UMUL(a, b)    ((a) * (b))
#define UMAD(a, b, c) (UMUL((a), (b)) + (c))
#define MERGE_THREADBLOCK_SIZE 256
#define TAG_MASK 0xFFFFFFFFU

/*@
  requires 0 <= data && data < 256;
@*/
inline __device__ void addByte(uint *s_WarpHist, uint data, uint threadTag) { atomicAdd(s_WarpHist + data, 1); }

inline __device__ void addWord(uint *s_WarpHist, uint data, uint tag)
{
    addByte(s_WarpHist, (data >> 0) & 0xFFU, tag);
    addByte(s_WarpHist, (data >> 8) & 0xFFU, tag);
    addByte(s_WarpHist, (data >> 16) & 0xFFU, tag);
    addByte(s_WarpHist, (data >> 24) & 0xFFU, tag);
}

/*@
  extract_body
  kernel_dim 1;
  context blockDim.x == 192 && gridDim.x == 240;
  context_everywhere dataCount == 16777216;
  context_everywhere d_PartialHistograms != NULL && \pointer_length(d_PartialHistograms) == 61440;
  context_everywhere d_Data != NULL && \pointer_length(d_Data) == dataCount;
  context (\forall* int k; 0 <= k && k < 16777216; Perm({:d_Data[k]:}, 1\92160));
  context (\forall* int b; 0 <= b && b < 256 && b % 192 == threadIdx.x; Perm({:d_PartialHistograms[blockIdx.x * 256 + b]:}, write));
  requires (\forall* int i; 0 <= i && i < 8; Perm({:s_Hist[threadIdx.x + i * 192]:}, write));
@*/
__global__ void histogram256Kernel(/*@unique<1>*/ uint *d_PartialHistograms, /*@unique<2>*/ uint *d_Data, uint dataCount)
{
    // Handle to thread block group
    cg::thread_block cta = cg::this_thread_block();
    // Per-warp subhistogram storage
    __shared__ /*@unique<3>*/ uint s_Hist[HISTOGRAM256_THREADBLOCK_MEMORY];
    /*@unique<3>*/ uint           *s_WarpHist = s_Hist + (threadIdx.x >> LOG2_WARP_SIZE) * HISTOGRAM256_BIN_COUNT;
    //@ assert 0 <= (threadIdx.x >> 5) && (threadIdx.x >> 5) < 6;

    // Clear shared memory storage for current threadblock before processing
    /*@
      loop_invariant 0 <= i && i <= 8;
      loop_invariant (\forall* int i; 0 <= i && i < 8; Perm({:s_Hist[threadIdx.x + i * 192]:}, write));
      decreases 8 - i;
    @*/
    for (uint i = 0; i < (HISTOGRAM256_THREADBLOCK_MEMORY / HISTOGRAM256_THREADBLOCK_SIZE); i++) {
        s_Hist[threadIdx.x + i * HISTOGRAM256_THREADBLOCK_SIZE] = 0;
    }

    // Cycle through the entire data set, update subhistograms for each warp
    const uint tag = threadIdx.x << (UINT_BITS - LOG2_WARP_SIZE);

    // until the next barrier, the subhistograms are only used by atomics
    /*@
      requires (\forall* int i; 0 <= i && i < 8; Perm({:s_Hist[threadIdx.x + i * 192]:}, write));
      kernel_invariant (\forall* int k; 0 <= k && k < 1536; Perm({:s_Hist[k]:}, write));
    @*/
    cg::sync(cta);

    /*@
      loop_invariant blockIdx.x * 192 + threadIdx.x <= pos;
      loop_invariant (\forall* int k; 0 <= k && k < 16777216; Perm({:d_Data[k]:}, 1\92160));
      decreases dataCount + 46080 - pos;
    @*/
    for (uint pos = UMAD(blockIdx.x, blockDim.x, threadIdx.x); pos < dataCount; pos += UMUL(blockDim.x, gridDim.x)) {
        uint data = d_Data[pos];
        addWord(s_WarpHist, data, tag);
    }

    // Merge per-warp histograms into per-block and write to global memory
    /*@
      ensures (\forall* int b, int i; 0 <= b && b < 256 && b % 192 == threadIdx.x && 0 <= i && i < 6; Perm({:s_Hist[b + i * 256]:}, write));
    @*/
    cg::sync(cta);

    /*@
      loop_invariant threadIdx.x <= bin && bin % 192 == threadIdx.x;
      loop_invariant (\forall* int b; 0 <= b && b < 256 && b % 192 == threadIdx.x; Perm({:d_PartialHistograms[blockIdx.x * 256 + b]:}, write));
      loop_invariant (\forall* int b, int i; 0 <= b && b < 256 && b % 192 == threadIdx.x && 0 <= i && i < 6; Perm({:s_Hist[b + i * 256]:}, write));
      decreases 448 - bin;
    @*/
    for (uint bin = threadIdx.x; bin < HISTOGRAM256_BIN_COUNT; bin += HISTOGRAM256_THREADBLOCK_SIZE) {
        uint sum = 0;

        /*@
          loop_invariant 0 <= i && i <= 6 && bin < 256;
          loop_invariant (\forall* int b, int i; 0 <= b && b < 256 && b % 192 == threadIdx.x && 0 <= i && i < 6; Perm({:s_Hist[b + i * 256]:}, write));
          decreases 6 - i;
        @*/
        for (uint i = 0; i < WARP_COUNT; i++) {
            // a uint is always between these, but VerCors does not know that
            //@ assume 0 <= s_Hist[bin + i * 256] && s_Hist[bin + i * 256] <= 4294967295;
            sum += s_Hist[bin + i * HISTOGRAM256_BIN_COUNT] & TAG_MASK;
        }

        d_PartialHistograms[blockIdx.x * HISTOGRAM256_BIN_COUNT + bin] = sum;
    }
}

/*@
  extract_body
  kernel_dim 1;
  context blockDim.x == 256 && gridDim.x == 256;
  context_everywhere histogramCount == 240;
  context_everywhere d_Histogram != NULL && \pointer_length(d_Histogram) == 256;
  context_everywhere d_PartialHistograms != NULL && \pointer_length(d_PartialHistograms) == 61440;
  context threadIdx.x == 0 ==> Perm({:d_Histogram[blockIdx.x]:}, write);
  context threadIdx.x < 240 ==> Perm({:d_PartialHistograms[blockIdx.x + 256 * threadIdx.x]:}, 1\2);
  requires Perm({:data[threadIdx.x]:}, write);
@*/
__global__ void mergeHistogram256Kernel(/*@unique<4>*/ uint *d_Histogram, /*@unique<1>*/ uint *d_PartialHistograms, uint histogramCount)
{
    // Handle to thread block group
    cg::thread_block cta = cg::this_thread_block();

    uint sum = 0;

    /*@
      loop_invariant i == threadIdx.x || i == threadIdx.x + 256;
      loop_invariant threadIdx.x < 240 ==> Perm(d_PartialHistograms[blockIdx.x + 256 * threadIdx.x], 1\2);
      decreases 512 - i;
    @*/
    for (uint i = threadIdx.x; i < histogramCount; i += MERGE_THREADBLOCK_SIZE) {
        sum += d_PartialHistograms[blockIdx.x + i * HISTOGRAM256_BIN_COUNT];
    }

    __shared__ uint data[MERGE_THREADBLOCK_SIZE];
    data[threadIdx.x] = sum;

    /*@
      loop_invariant stride == 128 || stride == 64 || stride == 32 || stride == 16 || stride == 8 || stride == 4 || stride == 2 || stride == 1 || stride == 0;
      loop_invariant threadIdx.x == 0 || threadIdx.x < 2 * stride ==> Perm(data[threadIdx.x], write);
      decreases stride;
    @*/
    for (uint stride = MERGE_THREADBLOCK_SIZE / 2; stride > 0; stride >>= 1) {
        // the threads below stride get the elements that they add
        /*@
          requires threadIdx.x < 2 * stride ==> Perm({:data[threadIdx.x]:}, write);
          ensures threadIdx.x < stride ==> Perm({:data[threadIdx.x]:}, write);
          ensures threadIdx.x < stride ==> Perm({:data[threadIdx.x + stride]:}, write);
        @*/
        cg::sync(cta);

        if (threadIdx.x < stride) {
            data[threadIdx.x] += data[threadIdx.x + stride];
        }
    }

    if (threadIdx.x == 0) {
        d_Histogram[blockIdx.x] = data[0];
    }
}

static const uint PARTIAL_HISTOGRAM256_COUNT = 240;

/*@
  context byteCount == 67108864;
  context d_Histogram != NULL && \pointer_length(d_Histogram) == 256;
  context (\forall* int k; 0 <= k && k < 256; Perm({:d_Histogram[k]:}, write));
  context d_Data != NULL && \pointer_length(d_Data) == 16777216;
  context (\forall* int k; 0 <= k && k < 16777216; Perm({:d_Data[k]:}, write));
  context d_PartialHistograms != NULL && \pointer_length(d_PartialHistograms) == 61440;
  context (\forall* int k; 0 <= k && k < 61440; Perm({:d_PartialHistograms[k]:}, write));
@*/
//@ exits \exit_status == 1;
void histogram256(/*@ device @*/ /*@unique<4>*/ uint *d_Histogram, /*@ device @*/ /*@unique<2>*/ uint *d_Data, uint byteCount, /*@ device @*/ /*@unique<1>*/ uint *d_PartialHistograms)
{
    assert(byteCount % sizeof(uint) == 0);
    histogram256Kernel<<<PARTIAL_HISTOGRAM256_COUNT, HISTOGRAM256_THREADBLOCK_SIZE>>>(
        d_PartialHistograms, d_Data, byteCount / sizeof(uint));
    getLastCudaError("histogram256Kernel() execution failed\n");

    mergeHistogram256Kernel<<<HISTOGRAM256_BIN_COUNT, MERGE_THREADBLOCK_SIZE>>>(
        d_Histogram, d_PartialHistograms, PARTIAL_HISTOGRAM256_COUNT);
    getLastCudaError("mergeHistogram256Kernel() execution failed\n");
}

/*@
  requires 0 <= data && data < 256;
  context h_Histogram != NULL && \pointer_length(h_Histogram) == 256;
  context (\forall* int k; 0 <= k && k < 256; Perm({:h_Histogram[k]:}, write));
@*/
void countByte(/*@unique<6>*/ uint *h_Histogram, uint data)
{
    h_Histogram[data]++;
}

// From histogram_gold.cpp
/*@
  context byteCount == 67108864;
  context h_Histogram != NULL && \pointer_length(h_Histogram) == 256;
  context (\forall* int k; 0 <= k && k < 256; Perm({:h_Histogram[k]:}, write));
  context h_Data != NULL && \pointer_length(h_Data) == 16777216;
  context (\forall* int k; 0 <= k && k < 16777216; Perm({:h_Data[k]:}, 1\2));
@*/
void histogram256CPU(/*@unique<6>*/ uint *h_Histogram, /*@unique<5>*/ uint *h_Data, uint byteCount)
{
    /*@
      loop_invariant 0 <= i && i <= 256;
      loop_invariant (\forall* int k; 0 <= k && k < 256; Perm({:h_Histogram[k]:}, write));
    @*/
    for (uint i = 0; i < HISTOGRAM256_BIN_COUNT; i++)
        h_Histogram[i] = 0;

    assert(byteCount % sizeof(uint) == 0);

    /*@
      loop_invariant 0 <= i && i <= 16777216;
      loop_invariant (\forall* int k; 0 <= k && k < 256; Perm({:h_Histogram[k]:}, write));
      loop_invariant (\forall* int k; 0 <= k && k < 16777216; Perm({:h_Data[k]:}, 1\2));
    @*/
    for (uint i = 0; i < (byteCount / 4); i++) {
        uint data = h_Data[i];
        // a uint is always between these, but VerCors does not know that
        //@ assume 0 <= data && data <= 4294967295;
        countByte(h_Histogram, (data >> 0) & 0xFFU);
        countByte(h_Histogram, (data >> 8) & 0xFFU);
        countByte(h_Histogram, (data >> 16) & 0xFFU);
        countByte(h_Histogram, (data >> 24) & 0xFFU);
    }
}

const int numRuns = 16;

/*@
  requires argc >= 0;
  requires argv != NULL && \pointer_length(argv) == argc;
  requires (\forall* int i; 0 <= i && i < argc; Perm({:argv[i]:}, 1\2));
@*/
//@ exits \exit_status == 0 || \exit_status == 1;
int main(int argc, char **argv)
{
    /*@unique<5>*/ uint *h_Data;
    /*@unique<6>*/ uint *h_HistogramCPU;
    /*@unique<7>*/ uint *h_HistogramGPU;
    /*@unique<2>*/ uint *d_Data;
    /*@unique<4>*/ uint *d_Histogram;
    /*@unique<1>*/ uint *d_PartialHistograms;
    StopWatchInterface *hTimer       = NULL;
    int                 PassFailFlag = 1;
    uint                byteCount    = 64 * 1048576;

    printf("[histogram] - Starting...\n");

    sdkCreateTimer(&hTimer);

    printf("Initializing data...\n");
    printf("...allocating CPU memory.\n");
    h_Data         = (/*@unique<5>*/ uint *)malloc(byteCount);
    h_HistogramCPU = (/*@unique<6>*/ uint *)malloc(HISTOGRAM256_BIN_COUNT * sizeof(uint));
    h_HistogramGPU = (/*@unique<7>*/ uint *)malloc(HISTOGRAM256_BIN_COUNT * sizeof(uint));
    if (h_Data == NULL) {
        exit(EXIT_FAILURE);
    }
    if (h_HistogramCPU == NULL) {
        exit(EXIT_FAILURE);
    }
    if (h_HistogramGPU == NULL) {
        exit(EXIT_FAILURE);
    }

    printf("...generating input data\n");
    srand(2009);

    /*@
      loop_invariant 0 <= i && i <= 16777216;
      loop_invariant (\forall* int k; 0 <= k && k < 16777216; Perm({:h_Data[k]:}, write));
    @*/
    for (uint i = 0; i < byteCount / sizeof(uint); i++) {
        h_Data[i] = rand();
    }

    printf("...allocating GPU memory and copying input data\n\n");
    checkCudaErrors(cudaMalloc((void **)&d_Data, byteCount));
    checkCudaErrors(cudaMalloc((void **)&d_Histogram, HISTOGRAM256_BIN_COUNT * sizeof(uint)));
    checkCudaErrors(cudaMemcpy(d_Data, h_Data, byteCount, cudaMemcpyHostToDevice));

    {
        printf("Initializing 256-bin histogram...\n");
        checkCudaErrors(
            cudaMalloc((void **)&d_PartialHistograms, PARTIAL_HISTOGRAM256_COUNT * HISTOGRAM256_BIN_COUNT * sizeof(uint)));

        printf("Running 256-bin GPU histogram for %u bytes (%u runs)...\n\n", byteCount, numRuns);

        /*@
          loop_invariant -1 <= iter && iter <= 16;
          loop_invariant d_Histogram != NULL && \pointer_length(d_Histogram) == 256;
          loop_invariant (\forall* int k; 0 <= k && k < 256; Perm({:d_Histogram[k]:}, write));
          loop_invariant d_Data != NULL && \pointer_length(d_Data) == 16777216;
          loop_invariant (\forall* int k; 0 <= k && k < 16777216; Perm({:d_Data[k]:}, write));
          loop_invariant d_PartialHistograms != NULL && \pointer_length(d_PartialHistograms) == 61440;
          loop_invariant (\forall* int k; 0 <= k && k < 61440; Perm({:d_PartialHistograms[k]:}, write));
        @*/
        for (int iter = -1; iter < numRuns; iter++) {
            // iter == -1 -- warmup iteration
            if (iter == 0) {
                checkCudaErrors(cudaDeviceSynchronize());
                sdkResetTimer(&hTimer);
                sdkStartTimer(&hTimer);
            }

            histogram256(d_Histogram, d_Data, byteCount, d_PartialHistograms);
        }

        cudaDeviceSynchronize();
        sdkStopTimer(&hTimer);
        printf("histogram256() time (average) : %.5f ms\n\n", sdkGetTimerValue(&hTimer) / numRuns);

        printf("\nValidating GPU results...\n");
        printf(" ...reading back GPU results\n");
        checkCudaErrors(
            cudaMemcpy(h_HistogramGPU, d_Histogram, HISTOGRAM256_BIN_COUNT * sizeof(uint), cudaMemcpyDeviceToHost));

        printf(" ...histogram256CPU()\n");
        histogram256CPU(h_HistogramCPU, h_Data, byteCount);

        printf(" ...comparing the results\n");

        /*@
          loop_invariant 0 <= i && i <= 256;
          loop_invariant (\forall* int k; 0 <= k && k < 256; Perm({:h_HistogramGPU[k]:}, write));
          loop_invariant (\forall* int k; 0 <= k && k < 256; Perm({:h_HistogramCPU[k]:}, write));
        @*/
        for (uint i = 0; i < HISTOGRAM256_BIN_COUNT; i++)
            if (h_HistogramGPU[i] != h_HistogramCPU[i]) {
                PassFailFlag = 0;
            }

        printf("Shutting down 256-bin histogram...\n\n\n");
        checkCudaErrors(cudaFree(d_PartialHistograms));
    }

    printf("Shutting down...\n");
    sdkDeleteTimer(&hTimer);
    checkCudaErrors(cudaFree(d_Histogram));
    checkCudaErrors(cudaFree(d_Data));
    free(h_HistogramGPU);
    free(h_HistogramCPU);
    free(h_Data);

    if (!PassFailFlag) {
        printf("Test failed!\n");
        exit(EXIT_FAILURE);
    }

    printf("Test passed\n");
    exit(EXIT_SUCCESS);
}
