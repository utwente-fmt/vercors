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

//:: cases CudaSamplesUnifiedMemoryPerf
//:: tool silicon
//:: verdict Pass
// vercors-only: nvcc needs helper_cuda.h from cuda-samples/Common

/* From NVIDIA/cuda-samples, cpp/6_Performance/UnifiedMemoryPerf, with VerCors annotations: the whole program.
 *
 * The main part: the kernel that multiplies matrices, and the host for the four kinds of memory
 * with explicit copies (pageable or page-locked host memory, with cudaMemcpy or cudaMemcpyAsync),
 * for matrices of 128 x 128.
 *
 * Changes:
 * - Left out: managed memory and zero-copy memory, with the kernel that waits for the host in a
 *   loop (VerCors requires that a launched kernel terminates), the options of the command line,
 *   the other sizes, and the tables with the results.
 * - runMatrixMultiplyKernel exists twice, for pageable and for page-locked host memory, because a
 *   pointer cannot come from both malloc and cudaMallocHost. Its first part and its loop are
 *   functions with a contract.
 * - cudaStreamSynchronize(0) instead of cudaStreamSynchronize(NULL).
 * - The global variables numKernelRuns and verboseResults are macros.
 *
 * The condition i & 0x1 == 0 in the loop means i & (0x1 == 0), which is always false. So the
 * sample always multiplies the matrices in the same order. The results are still compared to the
 * right product.
 *
 * Assumed: copies, launches, and creating and synchronising streams succeed.
 *
 * Verified: memory safety and race freedom. The values are not specified.
 *
 * Use --no-infer-heap-context-into-frame and --no-dead-code-check, which save time.
 */

#include <cuda_runtime.h>
#include <helper_cuda.h>
#include <helper_timer.h>
#include <helper_functions.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

// From commonDefs.hpp: the kinds of memory
#define USE_HOST_PAGEABLE_AND_DEVICE_MEMORY 4
#define USE_HOST_PAGEABLE_AND_DEVICE_MEMORY_ASYNC 5
#define USE_HOST_PAGELOCKED_AND_DEVICE_MEMORY 6
#define USE_HOST_PAGELOCKED_AND_DEVICE_MEMORY_ASYNC 7
#define MEMALLOC_TYPE_END 7

#define NUM_KERNEL_RUNS 20
#define VERBOSE_RESULTS 0

static float RandFloat(float low, float high)
{
    float t = (float)rand() / (float)RAND_MAX;
    return (1.0f - t) * low + t * high;
}

/*@
  context matrixDim == 128;
  context matrix != NULL && \pointer_length(matrix) == N();
  context (\forall* int k; 0 <= k && k < N(); Perm({:matrix[k]:}, write));
@*/
void fillMatrixWithRandomValues(/*@unique<4>*/ float *matrix, unsigned int matrixDim)
{
    unsigned int i, j;
    /*@
      loop_invariant 0 <= i && i <= 128;
      loop_invariant (\forall* int k; 0 <= k && k < N(); Perm({:matrix[k]:}, write));
    @*/
    for (i = 0; i < matrixDim; ++i) {
        /*@
          loop_invariant 0 <= j && j <= 128;
          loop_invariant (\forall* int k; 0 <= k && k < N(); Perm({:matrix[k]:}, write));
        @*/
        for (j = 0; j < matrixDim; ++j) {
            matrix[j + i * matrixDim] = RandFloat(0.0f, 10.0f);
        }
    }
}

/*@
  context matrixDim == 128;
  context dstMatrix != NULL && \pointer_length(dstMatrix) == N();
  context (\forall* int k; 0 <= k && k < N(); Perm({:dstMatrix[k]:}, write));
  context srcMatrix != NULL && \pointer_length(srcMatrix) == N();
  context (\forall* int k; 0 <= k && k < N(); Perm({:srcMatrix[k]:}, 1\2));
@*/
void copyMatrix(/*@unique<3>*/ float *dstMatrix, /*@unique<4>*/ float *srcMatrix, unsigned int matrixDim)
{
    size_t size = matrixDim * matrixDim * sizeof(float);
    memcpy(dstMatrix, srcMatrix, size);
}

/*@
  context matrixDim == 128;
  context expectedData != NULL && \pointer_length(expectedData) == N();
  context (\forall* int k; 0 <= k && k < N(); Perm({:expectedData[k]:}, 1\2));
  context observedData != NULL && \pointer_length(observedData) == N();
  context (\forall* int k; 0 <= k && k < N(); Perm({:observedData[k]:}, 1\2));
@*/
//@ exits \exit_status == 1;
void verifyMatrixData(/*@unique<6>*/ float *expectedData, /*@unique<5>*/ float *observedData, unsigned int matrixDim)
{
    unsigned int i, j, numErrors = 0;
    /*@
      loop_invariant 0 <= i && i <= 128;
      loop_invariant (\forall* int k; 0 <= k && k < N(); Perm({:expectedData[k]:}, 1\2));
      loop_invariant (\forall* int k; 0 <= k && k < N(); Perm({:observedData[k]:}, 1\2));
    @*/
    for (i = 0; i < matrixDim; ++i) {
        /*@
          loop_invariant 0 <= j && j <= 128;
          loop_invariant (\forall* int k; 0 <= k && k < N(); Perm({:expectedData[k]:}, 1\2));
          loop_invariant (\forall* int k; 0 <= k && k < N(); Perm({:observedData[k]:}, 1\2));
        @*/
        for (j = 0; j < matrixDim; ++j) {
            if (expectedData[j + i * matrixDim] != observedData[j + i * matrixDim]) {
                ++numErrors;
                if (VERBOSE_RESULTS) {
                    printf("At [%u, %u]: Expected %f, Found %f\n",
                           i,
                           j,
                           expectedData[j + i * matrixDim],
                           observedData[j + i * matrixDim]);
                }
            }
        }
    }
    if (numErrors != 0) {
        printf("%d value mismatches occured\n", numErrors);
        fflush(stdout);
        exit(EXIT_FAILURE); // exit since value mismatches occured
    }
}

#define BLOCK_SIZE 32
//@ inline pure int WA() = 128;
//@ inline pure int WB() = 128;
//@ inline pure int HA() = 128;
//@ inline pure int N() = 16384;
//@ inline pure int THREADS() = 16384;

/*@
  extract_body
  kernel_dim 2;
  context blockDim.x == 32 && blockDim.y == 32;
  context gridDim.x == WB() / 32 && gridDim.y == HA() / 32;
  context_everywhere matrixDim == 128;
  context_everywhere A != NULL && \pointer_length(A) == WA() * HA();
  context_everywhere B != NULL && \pointer_length(B) == WB() * WA();
  context_everywhere C != NULL && \pointer_length(C) == WB() * HA();
  context (\forall* int i; 0 <= i && i < WA() * HA(); Perm({:A[i]:}, 1\THREADS()));
  context (\forall* int i; 0 <= i && i < WB() * WA(); Perm({:B[i]:}, 1\THREADS()));
  context Perm({:C[(blockIdx.y * 32 + threadIdx.y) * WB() + blockIdx.x * 32 + threadIdx.x]:}, write);
  requires Perm({:As[threadIdx.y][threadIdx.x]:}, write) ** Perm({:2:Bs[threadIdx.y][threadIdx.x]:}, write);
@*/
__global__ void matrixMultiplyKernel(/*@unique<1>*/ float *C, /*@unique<2>*/ float *A, /*@unique<2>*/ float *B, unsigned int matrixDim)
{
    // Block index
    int bx = blockIdx.x;
    int by = blockIdx.y;

    // Thread index
    int tx = threadIdx.x;
    int ty = threadIdx.y;

    unsigned int wA = matrixDim;
    unsigned int wB = matrixDim;

    // Index of the first sub-matrix of A processed by the block
    int aBegin = matrixDim * BLOCK_SIZE * by;

    // Index of the last sub-matrix of A processed by the block
    int aEnd = aBegin + wA - 1;

    // Step size used to iterate through the sub-matrices of A
    int aStep = BLOCK_SIZE;

    // Index of the first sub-matrix of B processed by the block
    int bBegin = BLOCK_SIZE * bx;

    // Step size used to iterate through the sub-matrices of B
    int bStep = BLOCK_SIZE * wB;

    // Csub is used to store the element of the block sub-matrix
    // that is computed by the thread
    float Csub = 0;

    // Loop over all the sub-matrices of A and B
    // required to compute the block sub-matrix
    /*@
      loop_invariant bx == blockIdx.x && by == blockIdx.y && tx == threadIdx.x && ty == threadIdx.y;
      loop_invariant aBegin == WA() * 32 * by && aEnd == aBegin + WA() - 1;
      loop_invariant aStep == 32 && bBegin == 32 * bx && bStep == 32 * WB();
      loop_invariant aBegin <= a && a <= aBegin + WA() && (a - aBegin) % 32 == 0;
      loop_invariant b == bBegin + (a - aBegin) * WB();
      loop_invariant (\forall* int i; 0 <= i && i < WA() * HA(); Perm({:A[i]:}, 1\THREADS()));
      loop_invariant (\forall* int i; 0 <= i && i < WB() * WA(); Perm({:B[i]:}, 1\THREADS()));
      loop_invariant Perm({:C[(by * 32 + ty) * WB() + bx * 32 + tx]:}, write);
      loop_invariant Perm({:As[ty][tx]:}, write) ** Perm({:2:Bs[ty][tx]:}, write);
      decreases aBegin + WA() - a;
    @*/
    for (int a = aBegin, b = bBegin; a <= aEnd; a += aStep, b += bStep) {
        // Declaration of the shared memory array As used to
        // store the sub-matrix of A
        __shared__ float As[BLOCK_SIZE][BLOCK_SIZE];

        // Declaration of the shared memory array Bs used to
        // store the sub-matrix of B
        __shared__ float Bs[BLOCK_SIZE][BLOCK_SIZE];

        // Load the matrices from device memory
        // to shared memory; each thread loads
        // one element of each matrix
        As[ty][tx] = A[a + wA * ty + tx];
        Bs[ty][tx] = B[b + wB * ty + tx];

        // Synchronize to make sure the matrices are loaded
        /*@
          requires Perm({:As[threadIdx.y][threadIdx.x]:}, write) ** Perm({:2:Bs[threadIdx.y][threadIdx.x]:}, write);
          ensures (\forall* int k; 0 <= k && k < 32; Perm({:As[threadIdx.y][k]:}, 1\32));
          ensures (\forall* int k; 0 <= k && k < 32; Perm({:2:Bs[k][threadIdx.x]:}, 1\32));
        @*/
        __syncthreads();

        // Multiply the two matrices together;
        // each thread computes one element
        // of the block sub-matrix
#pragma unroll

        /*@
          loop_invariant 0 <= k && k <= 32;
          loop_invariant tx == threadIdx.x && ty == threadIdx.y;
          loop_invariant (\forall* int j; 0 <= j && j < 32; Perm({:As[ty][j]:}, 1\32));
          loop_invariant (\forall* int j; 0 <= j && j < 32; Perm({:2:Bs[j][tx]:}, 1\32));
          decreases 32 - k;
        @*/
        for (int k = 0; k < BLOCK_SIZE; ++k) {
            Csub += As[ty][k] * Bs[k][tx];
        }

        // Synchronize to make sure that the preceding
        // computation is done before loading two new
        // sub-matrices of A and B in the next iteration
        /*@
          requires (\forall* int k; 0 <= k && k < 32; Perm({:As[threadIdx.y][k]:}, 1\32));
          requires (\forall* int k; 0 <= k && k < 32; Perm({:2:Bs[k][threadIdx.x]:}, 1\32));
          ensures Perm({:As[threadIdx.y][threadIdx.x]:}, write) ** Perm({:2:Bs[threadIdx.y][threadIdx.x]:}, write);
        @*/
        __syncthreads();
    }

    // Write the block sub-matrix to device memory;
    // each thread writes one element
    int c               = wB * BLOCK_SIZE * by + BLOCK_SIZE * bx;
    C[c + wB * ty + tx] = Csub;
}

// The second product of the first part, with the copy of the result
/*@
  requires cuda_assume_copies_succeed() && cuda_assume_launch_succeeds() && cuda_assume_streams_succeed();
  context matrixDim == 128;
  context A != NULL && B != NULL && \pointer_block(A) != \pointer_block(B);
  context A != NULL && \pointer_length(A) == N();
  context (\forall* int k; 0 <= k && k < N(); Perm({:A[k]:}, write));
  context B != NULL && \pointer_length(B) == N();
  context (\forall* int k; 0 <= k && k < N(); Perm({:B[k]:}, write));
  context C != NULL && \pointer_length(C) == N();
  context (\forall* int k; 0 <= k && k < N(); Perm({:C[k]:}, write));
  context result != NULL && \pointer_length(result) == N();
  context (\forall* int k; 0 <= k && k < N(); Perm({:result[k]:}, write));
@*/
//@ exits \exit_status == 1;
void computeProduct(unsigned int matrixDim, /*@unique<6>*/ float *result, /*@ device @*/ /*@unique<1>*/ float *C, /*@ device @*/ /*@unique<2>*/ float *A, /*@ device @*/ /*@unique<2>*/ float *B)
{
    size_t size = matrixDim * matrixDim * sizeof(float);
    dim3   threads(32, 32);
    dim3   grid(matrixDim / threads.x, matrixDim / threads.y);

    matrixMultiplyKernel<<<grid, threads>>>(C, A, B, matrixDim);
    checkCudaErrors(cudaMemcpyAsync(result, C, size, cudaMemcpyDeviceToHost));
    checkCudaErrors(cudaStreamSynchronize(0));
}

// The first part of runMatrixMultiplyKernel: the expected results
/*@
  requires cuda_assume_copies_succeed() && cuda_assume_launch_succeeds() && cuda_assume_streams_succeed();
  context matrixDim == 128;
  context randValuesX != NULL && \pointer_length(randValuesX) == N();
  context (\forall* int k; 0 <= k && k < N(); Perm({:randValuesX[k]:}, write));
  context randValuesY != NULL && \pointer_length(randValuesY) == N();
  context (\forall* int k; 0 <= k && k < N(); Perm({:randValuesY[k]:}, write));
  context randValuesVerifyXmulY != NULL && \pointer_length(randValuesVerifyXmulY) == N();
  context (\forall* int k; 0 <= k && k < N(); Perm({:randValuesVerifyXmulY[k]:}, write));
  context randValuesVerifyYmulX != NULL && \pointer_length(randValuesVerifyYmulX) == N();
  context (\forall* int k; 0 <= k && k < N(); Perm({:randValuesVerifyYmulX[k]:}, write));
  context dptrA != NULL && dptrB != NULL && \pointer_block(dptrA) != \pointer_block(dptrB);
  context dptrA != NULL && \pointer_length(dptrA) == N();
  context (\forall* int k; 0 <= k && k < N(); Perm({:dptrA[k]:}, write));
  context dptrB != NULL && \pointer_length(dptrB) == N();
  context (\forall* int k; 0 <= k && k < N(); Perm({:dptrB[k]:}, write));
  context dptrC != NULL && \pointer_length(dptrC) == N();
  context (\forall* int k; 0 <= k && k < N(); Perm({:dptrC[k]:}, write));
@*/
//@ exits \exit_status == 1;
void computeExpectedResults(unsigned int matrixDim, /*@unique<4>*/ float *randValuesX, /*@unique<4>*/ float *randValuesY,
                            /*@unique<6>*/ float *randValuesVerifyXmulY, /*@unique<6>*/ float *randValuesVerifyYmulX,
                            /*@ device @*/ /*@unique<2>*/ float *dptrA, /*@ device @*/ /*@unique<2>*/ float *dptrB, /*@ device @*/ /*@unique<1>*/ float *dptrC)
{
    size_t size = matrixDim * matrixDim * sizeof(float);
    dim3   threads(32, 32);
    dim3   grid(matrixDim / threads.x, matrixDim / threads.y);

    checkCudaErrors(cudaMemcpyAsync(dptrA, randValuesX, size, cudaMemcpyHostToDevice));
    checkCudaErrors(cudaMemcpyAsync(dptrB, randValuesY, size, cudaMemcpyHostToDevice));
    matrixMultiplyKernel<<<grid, threads>>>(dptrC, dptrA, dptrB, matrixDim);
    checkCudaErrors(cudaMemcpyAsync(randValuesVerifyXmulY, dptrC, size, cudaMemcpyDeviceToHost));
    checkCudaErrors(cudaStreamSynchronize(0));
    computeProduct(matrixDim, randValuesVerifyYmulX, dptrC, dptrB, dptrA);
}

// The loop of runMatrixMultiplyKernel
/*@
  context matrixDim == 128 && numLoops <= 1000000 && copyRequired;
  requires cuda_assume_copies_succeed() && cuda_assume_launch_succeeds() && cuda_assume_streams_succeed();
  context streamToRunOn > 0 ** cuda_stream(streamToRunOn);
  context dptrA != NULL && dptrB != NULL && \pointer_block(dptrA) != \pointer_block(dptrB);
  context dptrA != NULL && \pointer_length(dptrA) == N();
  context (\forall* int k; 0 <= k && k < N(); Perm({:dptrA[k]:}, write));
  context dptrB != NULL && \pointer_length(dptrB) == N();
  context (\forall* int k; 0 <= k && k < N(); Perm({:dptrB[k]:}, write));
  context dptrC != NULL && \pointer_length(dptrC) == N();
  context (\forall* int k; 0 <= k && k < N(); Perm({:dptrC[k]:}, write));
  context hptrA != NULL && \pointer_length(hptrA) == N();
  context (\forall* int k; 0 <= k && k < N(); Perm({:hptrA[k]:}, write));
  context hptrB != NULL && \pointer_length(hptrB) == N();
  context (\forall* int k; 0 <= k && k < N(); Perm({:hptrB[k]:}, write));
  context hptrC != NULL && \pointer_length(hptrC) == N();
  context (\forall* int k; 0 <= k && k < N(); Perm({:hptrC[k]:}, write));
  context randValuesX != NULL && \pointer_length(randValuesX) == N();
  context (\forall* int k; 0 <= k && k < N(); Perm({:randValuesX[k]:}, write));
  context randValuesY != NULL && \pointer_length(randValuesY) == N();
  context (\forall* int k; 0 <= k && k < N(); Perm({:randValuesY[k]:}, write));
  context randValuesVerifyXmulY != NULL && \pointer_length(randValuesVerifyXmulY) == N();
  context (\forall* int k; 0 <= k && k < N(); Perm({:randValuesVerifyXmulY[k]:}, write));
  context randValuesVerifyYmulX != NULL && \pointer_length(randValuesVerifyYmulX) == N();
  context (\forall* int k; 0 <= k && k < N(); Perm({:randValuesVerifyYmulX[k]:}, write));
  context gpuLaunchCallsTimes != NULL && \pointer_length(gpuLaunchCallsTimes) == numLoops;
  context (\forall* int k; 0 <= k && k < numLoops; Perm({:gpuLaunchCallsTimes[k]:}, write));
  context gpuTransferToCallsTimes != NULL && \pointer_length(gpuTransferToCallsTimes) == numLoops;
  context (\forall* int k; 0 <= k && k < numLoops; Perm({:gpuTransferToCallsTimes[k]:}, write));
  context gpuTransferFromCallsTimes != NULL && \pointer_length(gpuTransferFromCallsTimes) == numLoops;
  context (\forall* int k; 0 <= k && k < numLoops; Perm({:gpuTransferFromCallsTimes[k]:}, write));
  context gpuLaunchAndTransferCallsTimes != NULL && \pointer_length(gpuLaunchAndTransferCallsTimes) == numLoops;
  context (\forall* int k; 0 <= k && k < numLoops; Perm({:gpuLaunchAndTransferCallsTimes[k]:}, write));
  context gpuLaunchTransferSyncTimes != NULL && \pointer_length(gpuLaunchTransferSyncTimes) == numLoops;
  context (\forall* int k; 0 <= k && k < numLoops; Perm({:gpuLaunchTransferSyncTimes[k]:}, write));
  context cpuAccessTimes != NULL && \pointer_length(cpuAccessTimes) == numLoops;
  context (\forall* int k; 0 <= k && k < numLoops; Perm({:cpuAccessTimes[k]:}, write));
  context overallTimes != NULL && \pointer_length(overallTimes) == numLoops;
  context (\forall* int k; 0 <= k && k < numLoops; Perm({:overallTimes[k]:}, write));
@*/
//@ exits \exit_status == 1;
void runLoops(unsigned int matrixDim, unsigned int numLoops, bool isAsync, bool copyRequired, cudaStream_t streamToRunOn,
              /*@ device @*/ /*@unique<2>*/ float *dptrA,
              /*@ device @*/ /*@unique<2>*/ float *dptrB,
              /*@ device @*/ /*@unique<1>*/ float *dptrC,
              /*@unique<3>*/ float *hptrA,
              /*@unique<3>*/ float *hptrB,
              /*@unique<5>*/ float *hptrC,
              /*@unique<4>*/ float *randValuesX,
              /*@unique<4>*/ float *randValuesY,
              /*@unique<6>*/ float *randValuesVerifyXmulY,
              /*@unique<6>*/ float *randValuesVerifyYmulX,
              /*@unique<7>*/ double *gpuLaunchCallsTimes,
              /*@unique<8>*/ double *gpuTransferToCallsTimes,
              /*@unique<9>*/ double *gpuTransferFromCallsTimes,
              /*@unique<10>*/ double *gpuLaunchAndTransferCallsTimes,
              /*@unique<11>*/ double *gpuLaunchTransferSyncTimes,
              /*@unique<12>*/ double *cpuAccessTimes,
              /*@unique<13>*/ double *overallTimes)
{
    bool   someTransferOpRequired;
    size_t size = matrixDim * matrixDim * sizeof(float);
    dim3   threads(32, 32);
    dim3   grid(matrixDim / threads.x, matrixDim / threads.y);
    StopWatchInterface *gpuLaunchCallsTimer = 0, *gpuTransferCallsTimer = 0;
    StopWatchInterface *gpuSyncTimer = 0, *cpuAccessTimer = 0;
    sdkCreateTimer(&gpuLaunchCallsTimer);
    sdkCreateTimer(&gpuTransferCallsTimer);
    sdkCreateTimer(&gpuSyncTimer);
    sdkCreateTimer(&cpuAccessTimer);
    unsigned int i;

    someTransferOpRequired = copyRequired;

    // fill buffers with 0 to avoid any first access page-fault overheads.
    memset(hptrA, 0, size);
    memset(hptrB, 0, size);
    memset(hptrC, 0, size);

    /*@
      loop_invariant 0 <= i && i <= numLoops;
      loop_invariant cuda_stream(streamToRunOn);
      loop_invariant size == 65536 && someTransferOpRequired;
      loop_invariant Perm(grid.x, write) ** Perm(grid.y, write) ** Perm(grid.z, write) ** grid.x == 4 ** grid.y == 4 ** grid.z == 1;
      loop_invariant Perm(threads.x, write) ** Perm(threads.y, write) ** Perm(threads.z, write) ** threads.x == 32 ** threads.y == 32 ** threads.z == 1;
      loop_invariant (\forall* int k; 0 <= k && k < N(); Perm({:hptrA[k]:}, write));
      loop_invariant (\forall* int k; 0 <= k && k < N(); Perm({:hptrB[k]:}, write));
      loop_invariant (\forall* int k; 0 <= k && k < N(); Perm({:hptrC[k]:}, write));
      loop_invariant (\forall* int k; 0 <= k && k < N(); Perm({:dptrA[k]:}, write));
      loop_invariant (\forall* int k; 0 <= k && k < N(); Perm({:dptrB[k]:}, write));
      loop_invariant (\forall* int k; 0 <= k && k < N(); Perm({:dptrC[k]:}, write));
      loop_invariant (\forall* int k; 0 <= k && k < N(); Perm({:randValuesX[k]:}, write));
      loop_invariant (\forall* int k; 0 <= k && k < N(); Perm({:randValuesY[k]:}, write));
      loop_invariant (\forall* int k; 0 <= k && k < N(); Perm({:randValuesVerifyXmulY[k]:}, write));
      loop_invariant (\forall* int k; 0 <= k && k < N(); Perm({:randValuesVerifyYmulX[k]:}, write));
      loop_invariant (\forall* int k; 0 <= k && k < numLoops; Perm({:gpuLaunchCallsTimes[k]:}, write));
      loop_invariant (\forall* int k; 0 <= k && k < numLoops; Perm({:gpuTransferToCallsTimes[k]:}, write));
      loop_invariant (\forall* int k; 0 <= k && k < numLoops; Perm({:gpuTransferFromCallsTimes[k]:}, write));
      loop_invariant (\forall* int k; 0 <= k && k < numLoops; Perm({:gpuLaunchAndTransferCallsTimes[k]:}, write));
      loop_invariant (\forall* int k; 0 <= k && k < numLoops; Perm({:gpuLaunchTransferSyncTimes[k]:}, write));
      loop_invariant (\forall* int k; 0 <= k && k < numLoops; Perm({:cpuAccessTimes[k]:}, write));
      loop_invariant (\forall* int k; 0 <= k && k < numLoops; Perm({:overallTimes[k]:}, write));
    @*/
    for (i = 0; i < numLoops; i++) {
        cpuAccessTimes[i]            = 0.0;
        gpuLaunchCallsTimes[i]       = 0.0;
        gpuTransferToCallsTimes[i]   = 0.0;
        gpuTransferFromCallsTimes[i] = 0.0;

        //@ assert !(i & 0x1 == 0); // the same as i & (0x1 == 0)

        sdkStartTimer(&cpuAccessTimer);
        {
            copyMatrix(hptrA, (i & 0x1 == 0) ? randValuesX : randValuesY, matrixDim);
            copyMatrix(hptrB, (i & 0x1 == 0) ? randValuesY : randValuesX, matrixDim);
        }
        sdkStopTimer(&cpuAccessTimer);
        cpuAccessTimes[i] += sdkGetAverageTimerValue(&cpuAccessTimer);
        sdkResetTimer(&cpuAccessTimer);

        if (someTransferOpRequired) {
            sdkStartTimer(&gpuTransferCallsTimer);
            if (copyRequired) {
                if (isAsync) {
                    checkCudaErrors(cudaMemcpyAsync(dptrA, hptrA, size, cudaMemcpyHostToDevice, streamToRunOn));
                    checkCudaErrors(cudaMemcpyAsync(dptrB, hptrB, size, cudaMemcpyHostToDevice, streamToRunOn));
                }
                else {
                    checkCudaErrors(cudaMemcpy(dptrA, hptrA, size, cudaMemcpyHostToDevice));
                    checkCudaErrors(cudaMemcpy(dptrB, hptrB, size, cudaMemcpyHostToDevice));
                }
            }
            sdkStopTimer(&gpuTransferCallsTimer);
            gpuTransferToCallsTimes[i] += sdkGetAverageTimerValue(&gpuTransferCallsTimer);
            sdkResetTimer(&gpuTransferCallsTimer);
        }

        sdkStartTimer(&gpuLaunchCallsTimer);
        {
            matrixMultiplyKernel<<<grid, threads, 0, streamToRunOn>>>(dptrC, dptrA, dptrB, matrixDim);
            if (!isAsync) {
                checkCudaErrors(cudaStreamSynchronize(streamToRunOn));
            }
        }
        sdkStopTimer(&gpuLaunchCallsTimer);

        gpuLaunchCallsTimes[i] += sdkGetAverageTimerValue(&gpuLaunchCallsTimer);
        sdkResetTimer(&gpuLaunchCallsTimer);

        if (someTransferOpRequired) {
            sdkStartTimer(&gpuTransferCallsTimer);
            if (copyRequired) {
                if (isAsync) {
                    checkCudaErrors(cudaMemcpyAsync(hptrC, dptrC, size, cudaMemcpyDeviceToHost, streamToRunOn));
                }
                else {
                    checkCudaErrors(cudaMemcpy(hptrC, dptrC, size, cudaMemcpyDeviceToHost));
                }
            }
            sdkStopTimer(&gpuTransferCallsTimer);
            gpuTransferFromCallsTimes[i] += sdkGetAverageTimerValue(&gpuTransferCallsTimer);
            sdkResetTimer(&gpuTransferCallsTimer);
        }
        gpuLaunchAndTransferCallsTimes[i] =
            gpuLaunchCallsTimes[i] + gpuTransferToCallsTimes[i] + gpuTransferFromCallsTimes[i];
        gpuLaunchTransferSyncTimes[i] = gpuLaunchAndTransferCallsTimes[i];
        if (isAsync) {
            sdkStartTimer(&gpuSyncTimer);
            {
                checkCudaErrors(cudaStreamSynchronize(streamToRunOn));
            }
            sdkStopTimer(&gpuSyncTimer);
            gpuLaunchTransferSyncTimes[i] += sdkGetAverageTimerValue(&gpuSyncTimer);
            sdkResetTimer(&gpuSyncTimer);
        }

        sdkStartTimer(&cpuAccessTimer);
        {
            verifyMatrixData((i & 0x1 == 0) ? randValuesVerifyXmulY : randValuesVerifyYmulX, hptrC, matrixDim);
        }
        sdkStopTimer(&cpuAccessTimer);
        cpuAccessTimes[i] += sdkGetAverageTimerValue(&cpuAccessTimer);
        sdkResetTimer(&cpuAccessTimer);
        overallTimes[i] = cpuAccessTimes[i] + gpuLaunchTransferSyncTimes[i];
    }

    sdkDeleteTimer(&gpuLaunchCallsTimer);
    sdkDeleteTimer(&gpuTransferCallsTimer);
    sdkDeleteTimer(&gpuSyncTimer);
    sdkDeleteTimer(&cpuAccessTimer);
}

/*@
  requires cuda_assume_copies_succeed() && cuda_assume_launch_succeeds() && cuda_assume_streams_succeed();
  requires allocType == 4 || allocType == 5;
  context matrixDim == 128 && 0 < numLoops && numLoops <= 1000000;
  context gpuLaunchCallsTimes != NULL && \pointer_length(gpuLaunchCallsTimes) == numLoops;
  context (\forall* int k; 0 <= k && k < numLoops; Perm({:gpuLaunchCallsTimes[k]:}, write));
  context gpuTransferToCallsTimes != NULL && \pointer_length(gpuTransferToCallsTimes) == numLoops;
  context (\forall* int k; 0 <= k && k < numLoops; Perm({:gpuTransferToCallsTimes[k]:}, write));
  context gpuTransferFromCallsTimes != NULL && \pointer_length(gpuTransferFromCallsTimes) == numLoops;
  context (\forall* int k; 0 <= k && k < numLoops; Perm({:gpuTransferFromCallsTimes[k]:}, write));
  context gpuLaunchAndTransferCallsTimes != NULL && \pointer_length(gpuLaunchAndTransferCallsTimes) == numLoops;
  context (\forall* int k; 0 <= k && k < numLoops; Perm({:gpuLaunchAndTransferCallsTimes[k]:}, write));
  context gpuLaunchTransferSyncTimes != NULL && \pointer_length(gpuLaunchTransferSyncTimes) == numLoops;
  context (\forall* int k; 0 <= k && k < numLoops; Perm({:gpuLaunchTransferSyncTimes[k]:}, write));
  context cpuAccessTimes != NULL && \pointer_length(cpuAccessTimes) == numLoops;
  context (\forall* int k; 0 <= k && k < numLoops; Perm({:cpuAccessTimes[k]:}, write));
  context overallTimes != NULL && \pointer_length(overallTimes) == numLoops;
  context (\forall* int k; 0 <= k && k < numLoops; Perm({:overallTimes[k]:}, write));
@*/
//@ exits \exit_status == 1;
void runMatrixMultiplyKernelPageable(unsigned int matrixDim,
                             int          allocType,
                             unsigned int numLoops,
                             /*@unique<7>*/ double      *gpuLaunchCallsTimes,
                             /*@unique<8>*/ double      *gpuTransferToCallsTimes,
                             /*@unique<9>*/ double      *gpuTransferFromCallsTimes,
                             /*@unique<10>*/ double      *gpuLaunchAndTransferCallsTimes,
                             /*@unique<11>*/ double      *gpuLaunchTransferSyncTimes,
                             /*@unique<12>*/ double      *cpuAccessTimes,
                             /*@unique<13>*/ double      *overallTimes,
                             int          device_id)
{
    /*@unique<2>*/ float *dptrA = NULL;
    /*@unique<3>*/ float *hptrA = NULL;
    /*@unique<2>*/ float *dptrB = NULL;
    /*@unique<3>*/ float *hptrB = NULL;
    /*@unique<1>*/ float *dptrC = NULL;
    /*@unique<5>*/ float *hptrC = NULL;
    /*@unique<4>*/ float *randValuesX = NULL;
    /*@unique<4>*/ float *randValuesY = NULL;
    /*@unique<6>*/ float *randValuesVerifyXmulY = NULL;
    /*@unique<6>*/ float *randValuesVerifyYmulX = NULL;
    bool                copyRequired = false;
    bool                isAsync = false;
    cudaStream_t        streamToRunOn;
    unsigned int       *latch;
    size_t              size = matrixDim * matrixDim * sizeof(float);

    cudaDeviceProp deviceProp;
    checkCudaErrors(cudaGetDeviceProperties(&deviceProp, device_id));
    checkCudaErrors(cudaStreamCreate(&streamToRunOn));

    randValuesX = (/*@unique<4>*/ float *)malloc(size);
    if (!randValuesX) {
        exit(EXIT_FAILURE); // exit since memory allocation error
    }
    randValuesY = (/*@unique<4>*/ float *)malloc(size);
    if (!randValuesY) {
        exit(EXIT_FAILURE); // exit since memory allocation error
    }
    randValuesVerifyXmulY = (/*@unique<6>*/ float *)malloc(size);
    if (!randValuesVerifyXmulY) {
        exit(EXIT_FAILURE); // exit since memory allocation error
    }
    randValuesVerifyYmulX = (/*@unique<6>*/ float *)malloc(size);
    if (!randValuesVerifyYmulX) {
        exit(EXIT_FAILURE); // exit since memory allocation error
    }
    checkCudaErrors(cudaMalloc(&dptrA, size));
    checkCudaErrors(cudaMalloc(&dptrB, size));
    checkCudaErrors(cudaMalloc(&dptrC, size));
    //@ assert perm(dptrA[0]) == write && perm(dptrB[0]) == write;
    //@ assert dptrA != dptrB;
    //@ assert \pointer_block(dptrA) != \pointer_block(dptrB);

    fillMatrixWithRandomValues(randValuesX, matrixDim);
    fillMatrixWithRandomValues(randValuesY, matrixDim);

    computeExpectedResults(matrixDim, randValuesX, randValuesY, randValuesVerifyXmulY, randValuesVerifyYmulX, dptrA, dptrB, dptrC);
    checkCudaErrors(cudaFree(dptrA));
    checkCudaErrors(cudaFree(dptrB));
    checkCudaErrors(cudaFree(dptrC));

    checkCudaErrors(cudaMallocHost(&latch, sizeof(unsigned int)));

    switch (allocType) {
    case USE_HOST_PAGEABLE_AND_DEVICE_MEMORY:
    case USE_HOST_PAGEABLE_AND_DEVICE_MEMORY_ASYNC:
        hptrA = (/*@unique<3>*/ float *)malloc(size);
        if (!hptrA) {
            exit(EXIT_FAILURE); // exit since memory allocation error
        }
        hptrB = (/*@unique<3>*/ float *)malloc(size);
        if (!hptrB) {
            exit(EXIT_FAILURE); // exit since memory allocation error
        }
        hptrC = (/*@unique<5>*/ float *)malloc(size);
        if (!hptrC) {
            exit(EXIT_FAILURE); // exit since memory allocation error
        }
        checkCudaErrors(cudaMalloc(&dptrA, size));
        checkCudaErrors(cudaMalloc(&dptrB, size));
        checkCudaErrors(cudaMalloc(&dptrC, size));
        //@ assert perm(dptrA[0]) == write && perm(dptrB[0]) == write;
        //@ assert dptrA != dptrB;
        //@ assert \pointer_block(dptrA) != \pointer_block(dptrB);
        copyRequired = true;
        break;

    default:
        exit(EXIT_FAILURE); // exit with error
    }

    if (allocType == USE_HOST_PAGEABLE_AND_DEVICE_MEMORY_ASYNC) {
        isAsync = true;
    }

    runLoops(matrixDim, numLoops, isAsync, copyRequired, streamToRunOn, dptrA, dptrB, dptrC, hptrA, hptrB, hptrC, randValuesX, randValuesY, randValuesVerifyXmulY, randValuesVerifyYmulX, gpuLaunchCallsTimes, gpuTransferToCallsTimes, gpuTransferFromCallsTimes, gpuLaunchAndTransferCallsTimes, gpuLaunchTransferSyncTimes, cpuAccessTimes, overallTimes);

    switch (allocType) {
    case USE_HOST_PAGEABLE_AND_DEVICE_MEMORY:
    case USE_HOST_PAGEABLE_AND_DEVICE_MEMORY_ASYNC:
        free(hptrA);
        free(hptrB);
        free(hptrC);
        checkCudaErrors(cudaFree(dptrA));
        checkCudaErrors(cudaFree(dptrB));
        checkCudaErrors(cudaFree(dptrC));
        break;

    default:
        exit(EXIT_FAILURE); // exit due to error
    }

    checkCudaErrors(cudaStreamDestroy(streamToRunOn));
    checkCudaErrors(cudaFreeHost(latch));
    free(randValuesX);
    free(randValuesY);
    free(randValuesVerifyXmulY);
    free(randValuesVerifyYmulX);
}

/*@
  requires cuda_assume_copies_succeed() && cuda_assume_launch_succeeds() && cuda_assume_streams_succeed();
  requires allocType == 6 || allocType == 7;
  context matrixDim == 128 && 0 < numLoops && numLoops <= 1000000;
  context gpuLaunchCallsTimes != NULL && \pointer_length(gpuLaunchCallsTimes) == numLoops;
  context (\forall* int k; 0 <= k && k < numLoops; Perm({:gpuLaunchCallsTimes[k]:}, write));
  context gpuTransferToCallsTimes != NULL && \pointer_length(gpuTransferToCallsTimes) == numLoops;
  context (\forall* int k; 0 <= k && k < numLoops; Perm({:gpuTransferToCallsTimes[k]:}, write));
  context gpuTransferFromCallsTimes != NULL && \pointer_length(gpuTransferFromCallsTimes) == numLoops;
  context (\forall* int k; 0 <= k && k < numLoops; Perm({:gpuTransferFromCallsTimes[k]:}, write));
  context gpuLaunchAndTransferCallsTimes != NULL && \pointer_length(gpuLaunchAndTransferCallsTimes) == numLoops;
  context (\forall* int k; 0 <= k && k < numLoops; Perm({:gpuLaunchAndTransferCallsTimes[k]:}, write));
  context gpuLaunchTransferSyncTimes != NULL && \pointer_length(gpuLaunchTransferSyncTimes) == numLoops;
  context (\forall* int k; 0 <= k && k < numLoops; Perm({:gpuLaunchTransferSyncTimes[k]:}, write));
  context cpuAccessTimes != NULL && \pointer_length(cpuAccessTimes) == numLoops;
  context (\forall* int k; 0 <= k && k < numLoops; Perm({:cpuAccessTimes[k]:}, write));
  context overallTimes != NULL && \pointer_length(overallTimes) == numLoops;
  context (\forall* int k; 0 <= k && k < numLoops; Perm({:overallTimes[k]:}, write));
@*/
//@ exits \exit_status == 1;
void runMatrixMultiplyKernelPagelocked(unsigned int matrixDim,
                             int          allocType,
                             unsigned int numLoops,
                             /*@unique<7>*/ double      *gpuLaunchCallsTimes,
                             /*@unique<8>*/ double      *gpuTransferToCallsTimes,
                             /*@unique<9>*/ double      *gpuTransferFromCallsTimes,
                             /*@unique<10>*/ double      *gpuLaunchAndTransferCallsTimes,
                             /*@unique<11>*/ double      *gpuLaunchTransferSyncTimes,
                             /*@unique<12>*/ double      *cpuAccessTimes,
                             /*@unique<13>*/ double      *overallTimes,
                             int          device_id)
{
    /*@unique<2>*/ float *dptrA = NULL;
    /*@unique<3>*/ float *hptrA = NULL;
    /*@unique<2>*/ float *dptrB = NULL;
    /*@unique<3>*/ float *hptrB = NULL;
    /*@unique<1>*/ float *dptrC = NULL;
    /*@unique<5>*/ float *hptrC = NULL;
    /*@unique<4>*/ float *randValuesX = NULL;
    /*@unique<4>*/ float *randValuesY = NULL;
    /*@unique<6>*/ float *randValuesVerifyXmulY = NULL;
    /*@unique<6>*/ float *randValuesVerifyYmulX = NULL;
    bool                copyRequired = false;
    bool                isAsync = false;
    cudaStream_t        streamToRunOn;
    unsigned int       *latch;
    size_t              size = matrixDim * matrixDim * sizeof(float);

    cudaDeviceProp deviceProp;
    checkCudaErrors(cudaGetDeviceProperties(&deviceProp, device_id));
    checkCudaErrors(cudaStreamCreate(&streamToRunOn));

    randValuesX = (/*@unique<4>*/ float *)malloc(size);
    if (!randValuesX) {
        exit(EXIT_FAILURE); // exit since memory allocation error
    }
    randValuesY = (/*@unique<4>*/ float *)malloc(size);
    if (!randValuesY) {
        exit(EXIT_FAILURE); // exit since memory allocation error
    }
    randValuesVerifyXmulY = (/*@unique<6>*/ float *)malloc(size);
    if (!randValuesVerifyXmulY) {
        exit(EXIT_FAILURE); // exit since memory allocation error
    }
    randValuesVerifyYmulX = (/*@unique<6>*/ float *)malloc(size);
    if (!randValuesVerifyYmulX) {
        exit(EXIT_FAILURE); // exit since memory allocation error
    }
    checkCudaErrors(cudaMalloc(&dptrA, size));
    checkCudaErrors(cudaMalloc(&dptrB, size));
    checkCudaErrors(cudaMalloc(&dptrC, size));
    //@ assert perm(dptrA[0]) == write && perm(dptrB[0]) == write;
    //@ assert dptrA != dptrB;
    //@ assert \pointer_block(dptrA) != \pointer_block(dptrB);

    fillMatrixWithRandomValues(randValuesX, matrixDim);
    fillMatrixWithRandomValues(randValuesY, matrixDim);

    computeExpectedResults(matrixDim, randValuesX, randValuesY, randValuesVerifyXmulY, randValuesVerifyYmulX, dptrA, dptrB, dptrC);
    checkCudaErrors(cudaFree(dptrA));
    checkCudaErrors(cudaFree(dptrB));
    checkCudaErrors(cudaFree(dptrC));

    checkCudaErrors(cudaMallocHost(&latch, sizeof(unsigned int)));

    switch (allocType) {
    case USE_HOST_PAGELOCKED_AND_DEVICE_MEMORY:
    case USE_HOST_PAGELOCKED_AND_DEVICE_MEMORY_ASYNC:
        checkCudaErrors(cudaMallocHost(&hptrA, size));
        checkCudaErrors(cudaMallocHost(&hptrB, size));
        checkCudaErrors(cudaMallocHost(&hptrC, size));
        checkCudaErrors(cudaMalloc(&dptrA, size));
        checkCudaErrors(cudaMalloc(&dptrB, size));
        checkCudaErrors(cudaMalloc(&dptrC, size));
        //@ assert perm(dptrA[0]) == write && perm(dptrB[0]) == write;
        //@ assert dptrA != dptrB;
        //@ assert \pointer_block(dptrA) != \pointer_block(dptrB);
        copyRequired = true;
        break;

    default:
        exit(EXIT_FAILURE); // exit with error
    }

    if (allocType == USE_HOST_PAGELOCKED_AND_DEVICE_MEMORY_ASYNC) {
        isAsync = true;
    }

    runLoops(matrixDim, numLoops, isAsync, copyRequired, streamToRunOn, dptrA, dptrB, dptrC, hptrA, hptrB, hptrC, randValuesX, randValuesY, randValuesVerifyXmulY, randValuesVerifyYmulX, gpuLaunchCallsTimes, gpuTransferToCallsTimes, gpuTransferFromCallsTimes, gpuLaunchAndTransferCallsTimes, gpuLaunchTransferSyncTimes, cpuAccessTimes, overallTimes);

    switch (allocType) {
    case USE_HOST_PAGELOCKED_AND_DEVICE_MEMORY:
    case USE_HOST_PAGELOCKED_AND_DEVICE_MEMORY_ASYNC:
        checkCudaErrors(cudaFreeHost(hptrA));
        checkCudaErrors(cudaFreeHost(hptrB));
        checkCudaErrors(cudaFreeHost(hptrC));
        checkCudaErrors(cudaFree(dptrA));
        checkCudaErrors(cudaFree(dptrB));
        checkCudaErrors(cudaFree(dptrC));
        break;

    default:
        exit(EXIT_FAILURE); // exit due to error
    }

    checkCudaErrors(cudaStreamDestroy(streamToRunOn));
    checkCudaErrors(cudaFreeHost(latch));
    free(randValuesX);
    free(randValuesY);
    free(randValuesVerifyXmulY);
    free(randValuesVerifyYmulX);
}

//@ requires cuda_assume_copies_succeed() && cuda_assume_launch_succeeds() && cuda_assume_streams_succeed();
//@ requires argc >= 1 && argv != NULL && \pointer_length(argv) == argc;
//@ requires (\forall* int i; 0 <= i && i < argc; Perm(argv[i], 1\2));
//@ exits \exit_status == 0 || \exit_status == 1;
int main(int argc, char **argv)
{
    // set device
    cudaDeviceProp device_prop;
    int            device_id = findCudaDevice(argc, (const char **)argv);
    checkCudaErrors(cudaGetDeviceProperties(&device_prop, device_id));

    /*@unique<7>*/ double *gpuLaunchCallsTimes = (/*@unique<7>*/ double *)malloc(NUM_KERNEL_RUNS * sizeof(double));
    if (!gpuLaunchCallsTimes) {
        exit(EXIT_FAILURE); // exit since memory allocation error
    }
    /*@unique<8>*/ double *gpuTransferToCallsTimes = (/*@unique<8>*/ double *)malloc(NUM_KERNEL_RUNS * sizeof(double));
    if (!gpuTransferToCallsTimes) {
        exit(EXIT_FAILURE); // exit since memory allocation error
    }
    /*@unique<9>*/ double *gpuTransferFromCallsTimes = (/*@unique<9>*/ double *)malloc(NUM_KERNEL_RUNS * sizeof(double));
    if (!gpuTransferFromCallsTimes) {
        exit(EXIT_FAILURE); // exit since memory allocation error
    }
    /*@unique<10>*/ double *gpuLaunchAndTransferCallsTimes = (/*@unique<10>*/ double *)malloc(NUM_KERNEL_RUNS * sizeof(double));
    if (!gpuLaunchAndTransferCallsTimes) {
        exit(EXIT_FAILURE); // exit since memory allocation error
    }
    /*@unique<11>*/ double *gpuLaunchTransferSyncTimes = (/*@unique<11>*/ double *)malloc(NUM_KERNEL_RUNS * sizeof(double));
    if (!gpuLaunchTransferSyncTimes) {
        exit(EXIT_FAILURE); // exit since memory allocation error
    }
    /*@unique<12>*/ double *cpuAccessTimes = (/*@unique<12>*/ double *)malloc(NUM_KERNEL_RUNS * sizeof(double));
    if (!cpuAccessTimes) {
        exit(EXIT_FAILURE); // exit since memory allocation error
    }
    /*@unique<13>*/ double *overallTimes = (/*@unique<13>*/ double *)malloc(NUM_KERNEL_RUNS * sizeof(double));
    if (!overallTimes) {
        exit(EXIT_FAILURE); // exit since memory allocation error
    }

    printf("Running ");
    /*@
      loop_invariant 4 <= i && i <= 8;
      loop_invariant (\forall* int k; 0 <= k && k < 20; Perm({:gpuLaunchCallsTimes[k]:}, write));
      loop_invariant (\forall* int k; 0 <= k && k < 20; Perm({:gpuTransferToCallsTimes[k]:}, write));
      loop_invariant (\forall* int k; 0 <= k && k < 20; Perm({:gpuTransferFromCallsTimes[k]:}, write));
      loop_invariant (\forall* int k; 0 <= k && k < 20; Perm({:gpuLaunchAndTransferCallsTimes[k]:}, write));
      loop_invariant (\forall* int k; 0 <= k && k < 20; Perm({:gpuLaunchTransferSyncTimes[k]:}, write));
      loop_invariant (\forall* int k; 0 <= k && k < 20; Perm({:cpuAccessTimes[k]:}, write));
      loop_invariant (\forall* int k; 0 <= k && k < 20; Perm({:overallTimes[k]:}, write));
    @*/
    for (int i = USE_HOST_PAGEABLE_AND_DEVICE_MEMORY; i <= MEMALLOC_TYPE_END; i++) {
        printf(".");
        fflush(stdout);
        if (i <= USE_HOST_PAGEABLE_AND_DEVICE_MEMORY_ASYNC) {
            runMatrixMultiplyKernelPageable(128, i, NUM_KERNEL_RUNS, gpuLaunchCallsTimes, gpuTransferToCallsTimes, gpuTransferFromCallsTimes, gpuLaunchAndTransferCallsTimes, gpuLaunchTransferSyncTimes, cpuAccessTimes, overallTimes, device_id);
        }
        else {
            runMatrixMultiplyKernelPagelocked(128, i, NUM_KERNEL_RUNS, gpuLaunchCallsTimes, gpuTransferToCallsTimes, gpuTransferFromCallsTimes, gpuLaunchAndTransferCallsTimes, gpuLaunchTransferSyncTimes, cpuAccessTimes, overallTimes, device_id);
        }
    }
    printf("\n");
    free(gpuLaunchCallsTimes);
    free(gpuTransferToCallsTimes);
    free(gpuTransferFromCallsTimes);
    free(gpuLaunchAndTransferCallsTimes);
    free(gpuLaunchTransferSyncTimes);
    free(cpuAccessTimes);
    free(overallTimes);

    printf("\nNOTE: The CUDA Samples are not meant for performance measurements. "
           "Results may vary when GPU Boost is enabled.\n");
    exit(EXIT_SUCCESS);
}
