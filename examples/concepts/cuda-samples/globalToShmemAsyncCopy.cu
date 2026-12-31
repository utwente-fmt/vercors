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

//:: cases CudaSamplesGlobalToShmemAsyncCopy
//:: tool silicon
//:: verdict Pass
// vercors-only: the kernel has no body

/* From NVIDIA/cuda-samples, cpp/3_CUDA_Features/globalToShmemAsyncCopy, with VerCors annotations: the whole program.
 *
 * The host with one of the eight kernels, AsyncCopyMultiStage. The kernel has a contract but no
 * body here. It is verified with this contract in globalToShmem_pipeline.cu, after a repair: the
 * kernel of the sample computes wrong products. (See globalToShmem_pipeline_original.cu, and
 * globalToShmem_index.cu for a second mistake in other kernels.)
 *
 * Changes:
 * - The sizes are the default ones, and the choice of the kernel on the command line is left out.
 * - The loop with 100 launches, with the measurement of its time, is a function with a contract,
 *   and so are copying the result to the host and checking it. This also makes it faster to verify,
 *   since each wait for the stream in main is about all arrays that main has.
 *
 * Verified: memory safety and race freedom of the host, with its non-blocking stream. The sample
 * does not check whether the launches succeed, so that is assumed.
 *
 * Use --no-infer-heap-context-into-frame and --no-dead-code-check, which save time.
 */

#include <cuda_runtime.h>
#include <helper_cuda.h>
#include <math.h>
#include <stdio.h>
#include <stdlib.h>

#define blockSize 16

// The kernel, with the contract that is verified in globalToShmem_pipeline.cu
/*@
  kernel_dim 2;
  context blockDim.x == 16 && blockDim.y == 16;
  context gridDim.x == 80 && gridDim.y == 80;
  // A and B are 1280 wide and high
  context_everywhere wA == 1280 && wB == 1280;
  context_everywhere A != NULL && \pointer_length(A) == 1638400;
  context_everywhere B != NULL && \pointer_length(B) == 1638400;
  context_everywhere C != NULL && \pointer_length(C) == 1638400;
  context (\forall* int k; 0 <= k && k < 1638400; Perm({:A[k]:}, 1\3276800));
  context (\forall* int k; 0 <= k && k < 1638400; Perm({:B[k]:}, 1\3276800));
  context Perm({:C[(blockIdx.y * 16 + threadIdx.y) * 1280 + blockIdx.x * 16 + threadIdx.x]:}, write);
@*/
__global__ void MatrixMulAsyncCopyMultiStage(/*@unique<1>*/ float *C, /*@unique<2>*/ float *A, /*@unique<3>*/ float *B, int wA, int wB);

/*@
  requires size == 1638400;
  context data != NULL && \pointer_length(data) == size;
  context (\forall* int k; 0 <= k && k < size; Perm({:data[k]:}, write));
@*/
void ConstantInit(/*@unique<4>*/ float *data, int size, float val)
{
    /*@
      loop_invariant 0 <= i && i <= size;
      loop_invariant (\forall* int k; 0 <= k && k < size; Perm({:data[k]:}, write));
    @*/
    for (int i = 0; i < size; ++i) {
        data[i] = val;
    }
}

// Runs the kernel a number of times, and measures the time
/*@
  requires cuda_assume_launch_succeeds();
  requires nIter >= 0 && stream > 0;
  context cuda_stream(stream);
  context d_C != NULL && \pointer_length(d_C) == 1638400;
  context d_A != NULL && \pointer_length(d_A) == 1638400;
  context d_B != NULL && \pointer_length(d_B) == 1638400;
  context (\forall* int k; 0 <= k && k < 1638400; Perm({:d_C[k]:}, write));
  context (\forall* int k; 0 <= k && k < 1638400; Perm({:d_A[k]:}, 1\2));
  context (\forall* int k; 0 <= k && k < 1638400; Perm({:d_B[k]:}, 1\2));
@*/
//@ exits \exit_status == 1;
void runKernels(/*@ device @*/ /*@unique<1>*/ float *d_C, /*@ device @*/ /*@unique<2>*/ float *d_A, /*@ device @*/ /*@unique<3>*/ float *d_B, cudaStream_t stream, int nIter)
{
    // Setup execution parameters
    dim3 threads(blockSize, blockSize);
    dim3 grid(1280 / threads.x, 1280 / threads.y);

    // Allocate CUDA events that we'll use for timing
    cudaEvent_t start, stop;
    checkCudaErrors(cudaEventCreate(&start));
    checkCudaErrors(cudaEventCreate(&stop));

    // Record the start event
    checkCudaErrors(cudaEventRecord(start, stream));

    /*@
      loop_invariant Perm(threads, write) ** threads.x == 16 ** threads.y == 16 ** threads.z == 1;
      loop_invariant Perm(grid, write) ** grid.x == 80 ** grid.y == 80 ** grid.z == 1;
      loop_invariant 0 <= j && j <= nIter;
      loop_invariant cuda_stream(stream);
      loop_invariant j == 0 ==> (\forall* int k; 0 <= k && k < 1638400; Perm({:d_C[k]:}, write));
      loop_invariant j == 0 ==> (\forall* int k; 0 <= k && k < 1638400; Perm({:d_A[k]:}, 1\2));
      loop_invariant j == 0 ==> (\forall* int k; 0 <= k && k < 1638400; Perm({:d_B[k]:}, 1\2));
      loop_invariant j > 0 ==> (\forall* int k; 0 <= k && k < 1638400; Perm({:\stream_view(stream, d_C)[k]:}, write));
      loop_invariant j > 0 ==> (\forall* int k; 0 <= k && k < 1638400; Perm({:\stream_view(stream, d_A)[k]:}, 1\2));
      loop_invariant j > 0 ==> (\forall* int k; 0 <= k && k < 1638400; Perm({:\stream_view(stream, d_B)[k]:}, 1\2));
    @*/
    for (int j = 0; j < nIter; j++) {
        MatrixMulAsyncCopyMultiStage<<<grid, threads, 0, stream>>>(d_C, d_A, d_B, 1280, 1280);
    }

    // Record the stop event
    checkCudaErrors(cudaEventRecord(stop, stream));

    // Wait for the stop event to complete
    checkCudaErrors(cudaEventSynchronize(stop));

    float msecTotal = 0.0f;
    checkCudaErrors(cudaEventElapsedTime(&msecTotal, start, stop));

    // Compute and print the performance
    float  msecPerMatrixMul  = msecTotal / nIter;
    double flopsPerMatrixMul = 2.0 * 1280 * 1280 * 1280;
    double gigaFlops         = (flopsPerMatrixMul * 1.0e-9f) / (msecPerMatrixMul / 1000.0f);
    printf("Performance= %.2f GFlop/s, Time= %.3f msec, Size= %.0f Ops,"
           " WorkgroupSize= %u threads/block\n",
           gigaFlops,
           msecPerMatrixMul,
           flopsPerMatrixMul,
           threads.x * threads.y);

    checkCudaErrors(cudaEventDestroy(start));
    checkCudaErrors(cudaEventDestroy(stop));
}

// Copies the result from the device to the host, and waits for it
/*@
  requires size == 1638400 && stream > 0;
  context cuda_stream(stream);
  context h_C != NULL && \pointer_length(h_C) == size;
  context d_C != NULL && \pointer_length(d_C) == size;
  context (\forall* int k; 0 <= k && k < size; Perm({:h_C[k]:}, write));
  context (\forall* int k; 0 <= k && k < size; Perm({:d_C[k]:}, write));
@*/
//@ exits \exit_status == 1;
void copyResult(/*@unique<4>*/ float *h_C, /*@ device @*/ /*@unique<1>*/ float *d_C, unsigned int size, cudaStream_t stream)
{
    checkCudaErrors(cudaMemcpyAsync(h_C, d_C, size * sizeof(float), cudaMemcpyDeviceToHost, stream));
    checkCudaErrors(cudaStreamSynchronize(stream));
}

// Compares the result with the expected value
/*@
  context h_C != NULL && \pointer_length(h_C) == 1638400;
  context (\forall* int k; 0 <= k && k < 1638400; Perm({:h_C[k]:}, write));
@*/
bool checkResult(/*@unique<4>*/ float *h_C, float valB)
{
    bool correct = true;

    // test relative error by the formula
    // |<x, y>_cpu - <x,y>_gpu|/<|x|, |y|>  < eps
    double eps = 1.e-6; // machine zero

    /*@
      loop_invariant 0 <= i && i <= 1638400;
      loop_invariant h_C != NULL && \pointer_length(h_C) == 1638400;
      loop_invariant (\forall* int k; 0 <= k && k < 1638400; Perm({:h_C[k]:}, write));
    @*/
    for (int i = 0; i < 1280 * 1280; i++) {
        double abs_err    = fabs(h_C[i] - (1280 * valB));
        double dot_length = 1280;
        double abs_val    = fabs(h_C[i]);
        double rel_err    = abs_err / abs_val / dot_length;

        if (rel_err > eps) {
            printf("Error! Matrix[%05d]=%.8f, ref=%.8f error term is > %E\n", i, h_C[i], 1280 * valB, eps);
            correct = false;
        }
    }

    return correct;
}

/**
 * Run matrix multiplication using CUDA
 */
//@ requires cuda_assume_launch_succeeds();
//@ exits \exit_status == 1;
int main()
{
    // Allocate host memory for matrices A and B
    unsigned int size_A = 1280 * 1280;
    /*@unique<4>*/ float *h_A;
    checkCudaErrors(cudaMallocHost(&h_A, size_A * sizeof(float)));
    unsigned int size_B = 1280 * 1280;
    /*@unique<4>*/ float *h_B;
    checkCudaErrors(cudaMallocHost(&h_B, size_B * sizeof(float)));
    cudaStream_t stream;

    // Initialize host memory
    const float valB = 2.10f;
    ConstantInit(h_A, size_A, 1.0f);
    ConstantInit(h_B, size_B, valB);

    // Allocate device memory
    /*@unique<2>*/ float *d_A;
    /*@unique<3>*/ float *d_B;
    /*@unique<1>*/ float *d_C;

    // Allocate host matrix C
    unsigned int size_C = 1280 * 1280;
    /*@unique<4>*/ float *h_C;
    checkCudaErrors(cudaMallocHost(&h_C, size_C * sizeof(float)));

    checkCudaErrors(cudaMalloc(&d_A, size_A * sizeof(float)));
    checkCudaErrors(cudaMalloc(&d_B, size_B * sizeof(float)));
    checkCudaErrors(cudaMalloc(&d_C, size_C * sizeof(float)));

    checkCudaErrors(cudaStreamCreateWithFlags(&stream, cudaStreamNonBlocking));

    // copy host memory to device
    checkCudaErrors(cudaMemcpyAsync(d_A, h_A, size_A * sizeof(float), cudaMemcpyHostToDevice, stream));
    checkCudaErrors(cudaMemcpyAsync(d_B, h_B, size_B * sizeof(float), cudaMemcpyHostToDevice, stream));
    checkCudaErrors(cudaMemsetAsync(d_C, 0, size_C * sizeof(float), stream));

    // Setup execution parameters
    dim3 threads(blockSize, blockSize);
    dim3 grid(1280 / threads.x, 1280 / threads.y);

    // Performs warmup operation using matrixMul CUDA kernel
    MatrixMulAsyncCopyMultiStage<<<grid, threads, 0, stream>>>(d_C, d_A, d_B, 1280, 1280);

    printf("done\n");
    checkCudaErrors(cudaStreamSynchronize(stream));

    // Execute the kernel
    int nIter = 100;
    runKernels(d_C, d_A, d_B, stream, nIter);

    // Copy result from device to host
    copyResult(h_C, d_C, size_C, stream);

    printf("Checking computed result for correctness: ");
    bool correct = checkResult(h_C, valB);

    printf("%s\n", correct ? "Result = PASS" : "Result = FAIL");

    // Clean up memory
    checkCudaErrors(cudaFreeHost(h_A));
    checkCudaErrors(cudaFreeHost(h_B));
    checkCudaErrors(cudaFreeHost(h_C));
    checkCudaErrors(cudaFree(d_A));
    checkCudaErrors(cudaFree(d_B));
    checkCudaErrors(cudaFree(d_C));

    return correct ? EXIT_SUCCESS : EXIT_FAILURE;
}
