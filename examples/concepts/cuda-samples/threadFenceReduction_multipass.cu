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

//:: cases CudaSamplesThreadFenceReductionMultipass
//:: tool silicon
//:: verdict Pass
// vercors-only: nvcc needs helper_cuda.h from cuda-samples/Common

/* From NVIDIA/cuda-samples, cpp/2_Concepts_and_Techniques/threadFenceReduction, with VerCors annotations:
 * the option --multipass, with the default sizes: 1048576 elements, 64 blocks of 128 threads, and then
 * one block of 32 threads for the 64 partial sums.
 *
 * NOT covered: the default of the sample, the kernel reduceSinglePass. It needs __threadfence().
 *
 * Changes:
 * - reduceBlock and reduceBlocks are written out in the kernel, and the template arguments are filled in.
 * - The barriers of a tile of 32 threads (cg::sync(tile32)) are barriers of the whole block, since
 *   VerCors does not support tiles. So the proof does not cover that weaker synchronisation.
 * - VEC is unsigned, as the thread number it is combined with.
 * - The kernel is there twice, once for each pass. In the second pass the input is also the output, and
 *   so reduce is there twice as well.
 * - The other options of the command line are left out (--shmoo, --cpufinal, and the sizes).
 * - The sum on the CPU is not a template, and abs of a double is fabs.
 * - Added: a check that malloc succeeds.
 *
 * Verified: memory safety and race freedom of both passes and of the host. Not that the sum is right.
 *
 * With other sizes the option has two mistakes, see threadFenceReduction_shared.cu and
 * threadFenceReduction_inplace.cu.
 */

#include <cooperative_groups.h>
#include <math.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <helper_cuda.h>
#include <helper_functions.h>
namespace cg = cooperative_groups;

/*@
  extract_body
  kernel_dim 1;
  context blockDim.x == 128 && gridDim.x == 64;
  context_everywhere n == 1048576;
  context_everywhere g_idata != NULL && \pointer_length(g_idata) == 1048576;
  context_everywhere g_odata != NULL && \pointer_length(g_odata) == 64;
  context \shared_mem_size(sdata) == 128;
  context (\forall* int m, int j; 0 <= m && m < 64 && 0 <= j && j < 2; Perm({:g_idata[threadIdx.x + 128 * j + 256 * blockIdx.x + 16384 * m]:}, 1\2));
  context threadIdx.x == 0 ==> Perm({:g_odata[blockIdx.x]:}, write);
  requires Perm({:sdata[threadIdx.x]:}, write);
@*/
__global__ void reduceMultiPass_128(/*@unique<1>*/ const float *g_idata, /*@unique<2>*/ float *g_odata, unsigned int n)
{
    // Handle to thread block group
    cg::thread_block cta = cg::this_thread_block();
    extern __shared__ float sdata[];

    // perform first level of reduction,
    // reading from global memory, writing to shared memory
    unsigned int tid      = threadIdx.x;
    unsigned int i0       = blockIdx.x * (128 * 2) + threadIdx.x;
    unsigned int gridSize = 128 * 2 * gridDim.x;
    float        mySum    = 0;

    //@ ghost int m = 0;
    /*@
      loop_invariant 0 <= m && m <= 64 && gridSize == 16384 && i0 == threadIdx.x + 256 * blockIdx.x + 16384 * m;
      loop_invariant (\forall* int m, int j; 0 <= m && m < 64 && 0 <= j && j < 2; Perm({:g_idata[threadIdx.x + 128 * j + 256 * blockIdx.x + 16384 * m]:}, 1\2));
      decreases 64 - m;
    @*/
    while (i0 < n) {
        //@ assert {:g_idata[threadIdx.x + 128 * 0 + 256 * blockIdx.x + 16384 * m]:} == g_idata[i0];
        mySum += g_idata[i0];
        //@ assert {:g_idata[threadIdx.x + 128 * 1 + 256 * blockIdx.x + 16384 * m]:} == g_idata[i0 + 128];
        mySum += g_idata[i0 + 128];
        i0 += gridSize;
        //@ ghost m = m + 1;
    }

    // do reduction in shared mem
    sdata[tid] = mySum;
    /*@
      requires Perm({:sdata[threadIdx.x]:}, write);
      ensures threadIdx.x % 32 < 16 ==> Perm({:sdata[threadIdx.x]:}, write);
      ensures threadIdx.x % 32 < 16 ==> Perm({:sdata[threadIdx.x + 16]:}, write);
    @*/
    cg::sync(cta);

    const unsigned int VEC = 32;
    const int vid = tid & (VEC - 1);
    //@ assert vid == threadIdx.x % 32;

    float beta = mySum;
    float temp;

    /*@
      loop_invariant i == 16 || i == 8 || i == 4 || i == 2 || i == 1 || i == 0;
      loop_invariant threadIdx.x % 32 < i ==> Perm(sdata[threadIdx.x], write);
      loop_invariant threadIdx.x % 32 < i ==> Perm(sdata[threadIdx.x + i], write);
      loop_invariant i == 0 && threadIdx.x % 32 == 0 ==> Perm(sdata[threadIdx.x], write);
      decreases i;
    @*/
    for (int i = VEC / 2; i > 0; i >>= 1) {
        if (vid < i) {
            temp = sdata[tid + i];
            beta += temp;
            sdata[tid] = beta;
        }
        /*@
          requires i == 16 || i == 8 || i == 4 || i == 2 || i == 1;
          requires threadIdx.x % 32 < i ==> Perm({:sdata[threadIdx.x]:}, write);
          ensures threadIdx.x % 32 < i / 2 ==> Perm({:sdata[threadIdx.x]:}, write);
          ensures threadIdx.x % 32 < i / 2 ==> Perm({:sdata[threadIdx.x + i / 2]:}, write);
          ensures i == 1 && threadIdx.x % 32 == 0 ==> Perm({:sdata[threadIdx.x]:}, write);
        @*/
        cg::sync(cta);
    }
    /*@
      requires threadIdx.x % 32 == 0 ==> Perm({:sdata[threadIdx.x]:}, write);
      ensures threadIdx.x == 0 ==> (\forall* int k; 0 <= k && k < 4; Perm({:sdata[32 * k]:}, write));
    @*/
    cg::sync(cta);

    if (cta.thread_rank() == 0) {
        beta = 0;
        //@ ghost int k = 0;
        /*@
          loop_invariant 0 <= k && k <= 4 && i == 32 * k;
          loop_invariant (\forall* int k; 0 <= k && k < 4; Perm({:sdata[32 * k]:}, write));
          decreases 4 - k;
        @*/
        for (int i = 0; i < blockDim.x; i += VEC) {
            beta += sdata[i];
            //@ ghost k = k + 1;
        }
        //@ assert perm(sdata[32 * 0]) == write;
        sdata[0] = beta;
    }
    /*@
      context threadIdx.x == 0 ==> Perm(sdata[0], write);
    @*/
    cg::sync(cta);

    // write result for this block to global mem
    if (tid == 0)
        g_odata[blockIdx.x] = sdata[0];
}

/*@
  extract_body
  kernel_dim 1;
  context blockDim.x == 32 && gridDim.x == 1;
  context_everywhere n == 64;
  context_everywhere g_idata != NULL && \pointer_length(g_idata) == 64;
  context_everywhere g_odata != NULL && \pointer_length(g_odata) == 64;
  context_everywhere g_idata == g_odata;
  context \shared_mem_size(sdata) == 64;
  context (\forall* int j; 0 <= j && j < 2; Perm({:g_idata[threadIdx.x + 32 * j + 64 * blockIdx.x]:}, write));
  requires Perm({:sdata[threadIdx.x]:}, write);
@*/
__global__ void reduceMultiPass_32(/*@unique<2>*/ const float *g_idata, /*@unique<2>*/ float *g_odata, unsigned int n)
{
    // Handle to thread block group
    cg::thread_block cta = cg::this_thread_block();
    extern __shared__ float sdata[];

    // perform first level of reduction,
    // reading from global memory, writing to shared memory
    unsigned int tid      = threadIdx.x;
    unsigned int i0       = blockIdx.x * (32 * 2) + threadIdx.x;
    unsigned int gridSize = 32 * 2 * gridDim.x;
    float        mySum    = 0;

    //@ ghost int m = 0;
    /*@
      loop_invariant 0 <= m && m <= 1 && gridSize == 64 && i0 == threadIdx.x + 64 * blockIdx.x + 64 * m;
      loop_invariant (\forall* int j; 0 <= j && j < 2; Perm({:g_idata[threadIdx.x + 32 * j + 64 * blockIdx.x]:}, write));
      decreases 1 - m;
    @*/
    while (i0 < n) {
        //@ assert {:g_idata[threadIdx.x + 32 * 0 + 64 * blockIdx.x]:} == g_idata[i0];
        mySum += g_idata[i0];
        //@ assert {:g_idata[threadIdx.x + 32 * 1 + 64 * blockIdx.x]:} == g_idata[i0 + 32];
        mySum += g_idata[i0 + 32];
        i0 += gridSize;
        //@ ghost m = m + 1;
    }

    // do reduction in shared mem
    sdata[tid] = mySum;
    /*@
      requires Perm({:sdata[threadIdx.x]:}, write);
      ensures threadIdx.x % 32 < 16 ==> Perm({:sdata[threadIdx.x]:}, write);
      ensures threadIdx.x % 32 < 16 ==> Perm({:sdata[threadIdx.x + 16]:}, write);
    @*/
    cg::sync(cta);

    const unsigned int VEC = 32;
    const int vid = tid & (VEC - 1);
    //@ assert vid == threadIdx.x % 32;

    float beta = mySum;
    float temp;

    /*@
      loop_invariant i == 16 || i == 8 || i == 4 || i == 2 || i == 1 || i == 0;
      loop_invariant threadIdx.x % 32 < i ==> Perm(sdata[threadIdx.x], write);
      loop_invariant threadIdx.x % 32 < i ==> Perm(sdata[threadIdx.x + i], write);
      loop_invariant i == 0 && threadIdx.x % 32 == 0 ==> Perm(sdata[threadIdx.x], write);
      decreases i;
    @*/
    for (int i = VEC / 2; i > 0; i >>= 1) {
        if (vid < i) {
            temp = sdata[tid + i];
            beta += temp;
            sdata[tid] = beta;
        }
        /*@
          requires i == 16 || i == 8 || i == 4 || i == 2 || i == 1;
          requires threadIdx.x % 32 < i ==> Perm({:sdata[threadIdx.x]:}, write);
          ensures threadIdx.x % 32 < i / 2 ==> Perm({:sdata[threadIdx.x]:}, write);
          ensures threadIdx.x % 32 < i / 2 ==> Perm({:sdata[threadIdx.x + i / 2]:}, write);
          ensures i == 1 && threadIdx.x % 32 == 0 ==> Perm({:sdata[threadIdx.x]:}, write);
        @*/
        cg::sync(cta);
    }
    /*@
      requires threadIdx.x % 32 == 0 ==> Perm({:sdata[threadIdx.x]:}, write);
      ensures threadIdx.x == 0 ==> (\forall* int k; 0 <= k && k < 1; Perm({:sdata[32 * k]:}, write));
    @*/
    cg::sync(cta);

    if (cta.thread_rank() == 0) {
        beta = 0;
        //@ ghost int k = 0;
        /*@
          loop_invariant 0 <= k && k <= 1 && i == 32 * k;
          loop_invariant (\forall* int k; 0 <= k && k < 1; Perm({:sdata[32 * k]:}, write));
          decreases 1 - k;
        @*/
        for (int i = 0; i < blockDim.x; i += VEC) {
            beta += sdata[i];
            //@ ghost k = k + 1;
        }
        //@ assert perm(sdata[32 * 0]) == write;
        sdata[0] = beta;
    }
    /*@
      context threadIdx.x == 0 ==> Perm(sdata[0], write);
    @*/
    cg::sync(cta);

    // write result for this block to global mem
    //@ assert tid == 0 ==> perm(g_idata[threadIdx.x + 32 * 0 + 64 * blockIdx.x]) == write;
    if (tid == 0)
        g_odata[blockIdx.x] = sdata[0];
}

/*@
  requires x == 32;
  ensures \result == 32;
@*/
unsigned int nextPow2(unsigned int x)
{
    --x;
    x |= x >> 1;
    x |= x >> 2;
    x |= x >> 4;
    x |= x >> 8;
    x |= x >> 16;
    return ++x;
}

////////////////////////////////////////////////////////////////////////////////
// Compute the number of threads and blocks to use for the reduction
// We set threads / block to the minimum of maxThreads and n/2.
////////////////////////////////////////////////////////////////////////////////
/*@
  requires (n == 1048576 || n == 64) && maxBlocks == 64 && maxThreads == 128;
  context Perm(blocks, write) ** Perm(threads, write);
  ensures n == 1048576 ==> blocks == 64 && threads == 128;
  ensures n == 64 ==> blocks == 1 && threads == 32;
@*/
void getNumBlocksAndThreads(int n, int maxBlocks, int maxThreads, int &blocks, int &threads)
{
    if (n == 1) {
        threads = 1;
        blocks  = 1;
    }
    else {
        threads = (n < maxThreads * 2) ? nextPow2(n / 2) : maxThreads;
        blocks  = max(1, n / (threads * 2));
    }

    blocks = min(maxBlocks, blocks);
}

////////////////////////////////////////////////////////////////////////////////
// Wrapper function for kernel launch
////////////////////////////////////////////////////////////////////////////////
/*@
  requires size == 1048576 && threads == 128 && blocks == 64;
  context d_idata != NULL && \pointer_length(d_idata) == 1048576;
  context d_odata != NULL && \pointer_length(d_odata) == 64;
  context (\forall* int k; 0 <= k && k < 1048576; Perm({:d_idata[k]:}, write));
  context (\forall* int k; 0 <= k && k < 64; Perm({:d_odata[k]:}, write));
@*/
void reduce(int size, int threads, int blocks, /*@ device @*/ /*@unique<1>*/ float *d_idata, /*@ device @*/ /*@unique<2>*/ float *d_odata)
{
    dim3 dimBlock(threads, 1, 1);
    dim3 dimGrid(blocks, 1, 1);
    int  smemSize = (threads <= 32) ? 2 * threads * sizeof(float) : threads * sizeof(float);

    reduceMultiPass_128<<<dimGrid, dimBlock, smemSize>>>(d_idata, d_odata, size);
}

// The same function, for the partial sums: input and output are the same array
/*@
  requires size == 64 && threads == 32 && blocks == 1;
  context d_odata != NULL && \pointer_length(d_odata) == 64;
  context (\forall* int k; 0 <= k && k < 64; Perm({:d_odata[k]:}, write));
@*/
void reduceInPlace(int size, int threads, int blocks, /*@ device @*/ /*@unique<2>*/ float *d_odata)
{
    dim3 dimBlock(threads, 1, 1);
    dim3 dimGrid(blocks, 1, 1);
    int  smemSize = (threads <= 32) ? 2 * threads * sizeof(float) : threads * sizeof(float);

    reduceMultiPass_32<<<dimGrid, dimBlock, smemSize>>>(d_odata, d_odata, size);
}

////////////////////////////////////////////////////////////////////////////////
// This function performs a reduction of the input data multiple times and
// measures the average reduction time.
////////////////////////////////////////////////////////////////////////////////
/*@
  requires n == 1048576 && numThreads == 128 && numBlocks == 64 && maxThreads == 128 && maxBlocks == 64 && cpuFinalThreshold == 1;
  context d_idata != NULL && \pointer_length(d_idata) == 1048576;
  context d_odata != NULL && \pointer_length(d_odata) == 64;
  context (\forall* int k; 0 <= k && k < 1048576; Perm({:d_idata[k]:}, write));
  context (\forall* int k; 0 <= k && k < 64; Perm({:d_odata[k]:}, write));
@*/
float benchmarkReduce(int                 n,
                      int                 numThreads,
                      int                 numBlocks,
                      int                 maxThreads,
                      int                 maxBlocks,
                      int                 testIterations,
                      int                 cpuFinalThreshold,
                      StopWatchInterface *timer,
                      /*@ device @*/ /*@unique<1>*/ float *d_idata,
                      /*@ device @*/ /*@unique<2>*/ float *d_odata)
{
    float       gpu_result    = 0;
    cudaError_t error;

    /*@
      loop_invariant d_idata != NULL && \pointer_length(d_idata) == 1048576;
      loop_invariant d_odata != NULL && \pointer_length(d_odata) == 64;
      loop_invariant (\forall* int k; 0 <= k && k < 1048576; Perm({:d_idata[k]:}, write));
      loop_invariant (\forall* int k; 0 <= k && k < 64; Perm({:d_odata[k]:}, write));
    @*/
    for (int i = 0; i < testIterations; ++i) {
        cudaDeviceSynchronize();
        sdkStartTimer(&timer);

        // execute the kernel
        reduce(n, numThreads, numBlocks, d_idata, d_odata);

        // check if kernel execution generated an error
        getLastCudaError("Kernel execution failed");

        // sum partial block sums on GPU
        int s = numBlocks;

        /*@
          loop_invariant s == 64 || s == 1;
          loop_invariant d_odata != NULL && \pointer_length(d_odata) == 64;
          loop_invariant (\forall* int k; 0 <= k && k < 64; Perm({:d_odata[k]:}, write));
        @*/
        while (s > cpuFinalThreshold) {
            int threads = 0, blocks = 0;
            getNumBlocksAndThreads(s, maxBlocks, maxThreads, blocks, threads);

            reduceInPlace(s, threads, blocks, d_odata);

            s = s / (threads * 2);
        }

        cudaDeviceSynchronize();
        sdkStopTimer(&timer);
    }

    // copy final sum from device to host
    error = cudaMemcpy(&gpu_result, d_odata, sizeof(float), cudaMemcpyDeviceToHost);
    checkCudaErrors(error);

    return gpu_result;
}

////////////////////////////////////////////////////////////////////////////////
//! Compute sum reduction on CPU
//! We use Kahan summation for an accurate sum of large arrays.
////////////////////////////////////////////////////////////////////////////////
/*@
  requires size == 1048576;
  context data != NULL && \pointer_length(data) == 1048576;
  context (\forall* int k; 0 <= k && k < 1048576; Perm({:data[k]:}, write));
@*/
float reduceCPU(/*@unique<3>*/ float *data, int size)
{
    float sum = data[0];
    float c   = (float)0.0;

    /*@
      loop_invariant 1 <= i && i <= size;
      loop_invariant (\forall* int k; 0 <= k && k < 1048576; Perm({:data[k]:}, write));
    @*/
    for (int i = 1; i < size; i++) {
        float y = data[i] - c;
        float t = sum + y;
        c       = (t - sum) - y;
        sum     = t;
    }

    return sum;
}

////////////////////////////////////////////////////////////////////////////////
// The main function which runs the reduction test.
////////////////////////////////////////////////////////////////////////////////
bool runTest()
{
    int  size              = 1 << 20; // number of elements to reduce
    int  maxThreads        = 128;     // number of threads per block
    int  maxBlocks         = 64;
    int  cpuFinalThreshold = 1;
    bool bTestResult       = false;
    //@ assert size == 1048576;

    // create random input data on CPU
    unsigned int bytes = size * sizeof(float);

    /*@unique<3>*/ float *h_idata = (/*@unique<3>*/ float *)malloc(bytes);
    // Added: the sample does not check this
    if (h_idata == NULL) {
        exit(EXIT_FAILURE);
    }

    /*@
      loop_invariant 0 <= i && i <= size;
      loop_invariant (\forall* int k; 0 <= k && k < 1048576; Perm({:h_idata[k]:}, write));
    @*/
    for (int i = 0; i < size; i++) {
        // Keep the numbers small so we don't get truncation error in the sum
        h_idata[i] = (rand() & 0xFF) / (float)RAND_MAX;
    }

    int numBlocks  = 0;
    int numThreads = 0;
    getNumBlocksAndThreads(size, maxBlocks, maxThreads, numBlocks, numThreads);

    if (numBlocks == 1) {
        cpuFinalThreshold = 1;
    }

    // allocate device memory and data
    /*@unique<1>*/ float *d_idata = NULL;
    /*@unique<2>*/ float *d_odata = NULL;

    checkCudaErrors(cudaMalloc((void **)&d_idata, bytes));
    checkCudaErrors(cudaMalloc((void **)&d_odata, numBlocks * sizeof(float)));

    // copy data directly to device memory
    checkCudaErrors(cudaMemcpy(d_idata, h_idata, bytes, cudaMemcpyHostToDevice));
    checkCudaErrors(cudaMemcpy(d_odata, h_idata, numBlocks * sizeof(float), cudaMemcpyHostToDevice));

    // warm-up
    reduce(size, numThreads, numBlocks, d_idata, d_odata);
    int testIterations = 100;

    StopWatchInterface *timer = 0;
    sdkCreateTimer(&timer);

    float gpu_result = 0;

    gpu_result = benchmarkReduce(size,
                                 numThreads,
                                 numBlocks,
                                 maxThreads,
                                 maxBlocks,
                                 testIterations,
                                 cpuFinalThreshold,
                                 timer,
                                 d_idata,
                                 d_odata);

    float reduceTime = sdkGetAverageTimerValue(&timer);
    printf("Average time: %f ms\n", reduceTime);

    // compute reference solution
    float cpu_result = reduceCPU(h_idata, size);

    printf("GPU result = %0.12f\n", gpu_result);
    printf("CPU result = %0.12f\n", cpu_result);

    double threshold = 1e-8 * size;
    double diff      = fabs((double)gpu_result - (double)cpu_result);
    bTestResult      = (diff < threshold);

    // cleanup
    sdkDeleteTimer(&timer);

    free(h_idata);
    cudaFree(d_idata);
    cudaFree(d_odata);

    return bTestResult;
}
