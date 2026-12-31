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

//:: cases CudaSamplesMatrixMul
//:: tool silicon
//:: verdict Pass
// vercors-only: nvcc needs helper_cuda.h from cuda-samples/Common

/* From NVIDIA/cuda-samples, cpp/0_Introduction/matrixMul/matrixMul.cu, with
 * VerCors annotations.
 *
 * Changed:
 * - The launches with the measurement of their time are in a function with a contract, runKernels.
 * - The sizes are concrete: the default sizes of the sample. A size given on
 *   the command line is assumed to be the default.
 *
 * Verified: memory safety and race freedom of the kernel (both instances of
 * the template, block size 16 and 32) and of the host code, with its
 * non-blocking stream. The sample does not check whether the launches succeed,
 * so that is assumed.
 *
 * Found: the check `if (h_C == NULL)` after checkCudaErrors(cudaMallocHost(
 * &h_C, ...)) can never be true, since checkCudaErrors stops the program
 * when the allocation fails. The test runs with --no-dead-code-check for it.
 *
 * Also use --no-infer-heap-context-into-frame and --backend-option --moreJoins=1, which save time.
 */

/**
 * Matrix multiplication: C = A * B.
 * Host code.
 *
 * This sample implements matrix multiplication which makes use of shared memory
 * to ensure data reuse, the matrix multiplication is done using tiling approach.
 * It has been written for clarity of exposition to illustrate various CUDA programming
 * principles, not with the goal of providing the most performant generic kernel for matrix multiplication.
 * See also:
 * V. Volkov and J. Demmel, "Benchmarking GPUs to tune dense linear algebra,"
 * in Proc. 2008 ACM/IEEE Conf. on Supercomputing (SC '08),
 * Piscataway, NJ: IEEE Press, 2008, pp. Art. 31:1-11.
 */

// System includes
#include <assert.h>
#include <stdio.h>

// CUDA runtime
#include <cuda_runtime.h>
// The CUDA Safe runtime does not ship the profiler API; gate it on header availability.
#if defined(__has_include) && __has_include(<cuda_profiler_api.h>)
#include <cuda_profiler_api.h>
#define HAVE_CUDA_PROFILER_API 1
#endif

// Helper functions and utilities to work with CUDA
#include <helper_cuda.h>
#include <helper_functions.h>

/**
 * Matrix multiplication (CUDA Kernel) on the device: C = A * B
 * wA is A's width and wB is B's width
 */
// The sizes of the sample (block size 16 or 32): A is 320 x 320 (wA x hA),
// B is 640 x 320 (wB x wA), C is 640 x 320.
//@ inline pure int WA() = 320;
//@ inline pure int HA() = 320;
//@ inline pure int WB() = 640;
// Every element of A and B is read by all WB() * HA() threads
//@ inline pure int THREADS() = 204800;

template <int BLOCK_SIZE>
/*@
  extract_body
  kernel_dim 2;
  context blockDim.x == BLOCK_SIZE && blockDim.y == BLOCK_SIZE;
  context gridDim.x == WB() / BLOCK_SIZE && gridDim.y == HA() / BLOCK_SIZE;
  context_everywhere wA == WA() && wB == WB();
  context_everywhere A != NULL && \pointer_length(A) == WA() * HA();
  context_everywhere B != NULL && \pointer_length(B) == WB() * WA();
  context_everywhere C != NULL && \pointer_length(C) == WB() * HA();
  context (\forall* int i; 0 <= i && i < WA() * HA(); Perm({:A[i]:}, 1\THREADS()));
  context (\forall* int i; 0 <= i && i < WB() * WA(); Perm({:B[i]:}, 1\THREADS()));
  context Perm({:C[(blockIdx.y * BLOCK_SIZE + threadIdx.y) * WB() + blockIdx.x * BLOCK_SIZE + threadIdx.x]:}, write);
  requires Perm({:As[threadIdx.y][threadIdx.x]:}, write) ** Perm({:2:Bs[threadIdx.y][threadIdx.x]:}, write);
@*/
__global__ void MatrixMulCUDA(/*@unique<1>*/ float *C, /*@unique<2>*/ float *A, /*@unique<3>*/ float *B, int wA, int wB)
{
    // Block index
    int bx = blockIdx.x;
    int by = blockIdx.y;

    // Thread index
    int tx = threadIdx.x;
    int ty = threadIdx.y;

    // Index of the first sub-matrix of A processed by the block
    int aBegin = wA * BLOCK_SIZE * by;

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
      loop_invariant aBegin == WA() * BLOCK_SIZE * by && aEnd == aBegin + WA() - 1;
      loop_invariant aStep == BLOCK_SIZE && bBegin == BLOCK_SIZE * bx && bStep == BLOCK_SIZE * WB();
      loop_invariant aBegin <= a && a <= aBegin + WA() && (a - aBegin) % BLOCK_SIZE == 0;
      loop_invariant b == bBegin + (a - aBegin) * WB();
      loop_invariant (\forall* int i; 0 <= i && i < WA() * HA(); Perm({:A[i]:}, 1\THREADS()));
      loop_invariant (\forall* int i; 0 <= i && i < WB() * WA(); Perm({:B[i]:}, 1\THREADS()));
      loop_invariant Perm({:C[(by * BLOCK_SIZE + ty) * WB() + bx * BLOCK_SIZE + tx]:}, write);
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
          ensures (\forall* int k; 0 <= k && k < BLOCK_SIZE; Perm({:As[threadIdx.y][k]:}, 1\BLOCK_SIZE));
          ensures (\forall* int k; 0 <= k && k < BLOCK_SIZE; Perm({:2:Bs[k][threadIdx.x]:}, 1\BLOCK_SIZE));
        @*/
        __syncthreads();

        // Multiply the two matrices together;
        // each thread computes one element
        // of the block sub-matrix
#pragma unroll

        /*@
          loop_invariant 0 <= k && k <= BLOCK_SIZE;
          loop_invariant tx == threadIdx.x && ty == threadIdx.y;
          loop_invariant (\forall* int j; 0 <= j && j < BLOCK_SIZE; Perm({:As[ty][j]:}, 1\BLOCK_SIZE));
          loop_invariant (\forall* int j; 0 <= j && j < BLOCK_SIZE; Perm({:2:Bs[j][tx]:}, 1\BLOCK_SIZE));
          decreases BLOCK_SIZE - k;
        @*/
        for (int k = 0; k < BLOCK_SIZE; ++k) {
            Csub += As[ty][k] * Bs[k][tx];
        }

        // Synchronize to make sure that the preceding
        // computation is done before loading two new
        // sub-matrices of A and B in the next iteration
        /*@
          requires (\forall* int k; 0 <= k && k < BLOCK_SIZE; Perm({:As[threadIdx.y][k]:}, 1\BLOCK_SIZE));
          requires (\forall* int k; 0 <= k && k < BLOCK_SIZE; Perm({:2:Bs[k][threadIdx.x]:}, 1\BLOCK_SIZE));
          ensures Perm({:As[threadIdx.y][threadIdx.x]:}, write) ** Perm({:2:Bs[threadIdx.y][threadIdx.x]:}, write);
        @*/
        __syncthreads();
    }

    // Write the block sub-matrix to device memory;
    // each thread writes one element
    int c               = wB * BLOCK_SIZE * by + BLOCK_SIZE * bx;
    C[c + wB * ty + tx] = Csub;
}

/*@
  context size >= 0 && data != NULL && \pointer_length(data) >= size;
  context (\forall* int i; 0 <= i && i < size; Perm(data[i], write));
@*/
void ConstantInit(float *data, int size, float val)
{
    /*@
      loop_invariant 0 <= i && i <= size;
      loop_invariant data != NULL && \pointer_length(data) >= size;
      loop_invariant (\forall* int j; 0 <= j && j < size; Perm(data[j], write));
    @*/
    for (int i = 0; i < size; ++i) {
        data[i] = val;
    }
}

// Runs the kernel a number of times, and measures the time
/*@
  requires cuda_assume_launch_succeeds();
  requires block_size == 16 || block_size == 32;
  requires stream > 0;
  context cuda_stream(stream);
  context Perm(dimsA.x, 1\4) ** Perm(dimsA.y, 1\4) ** Perm(dimsA.z, 1\4);
  context Perm(dimsB.x, 1\4) ** Perm(dimsB.y, 1\4) ** Perm(dimsB.z, 1\4);
  requires dimsA.x == WA() && dimsA.y == HA() && dimsB.x == WB() && dimsB.y == WA();
  context d_A != NULL && \pointer_length(d_A) == WA() * HA();
  context d_B != NULL && \pointer_length(d_B) == WB() * WA();
  context d_C != NULL && \pointer_length(d_C) == WB() * HA();
  context (\forall* int i; 0 <= i && i < WA() * HA(); Perm({:d_A[i]:}, write));
  context (\forall* int i; 0 <= i && i < WB() * WA(); Perm({:d_B[i]:}, write));
  context (\forall* int i; 0 <= i && i < WB() * HA(); Perm({:d_C[i]:}, write));
@*/
//@ exits \exit_status == 1;
void runKernels(/*@ device @*/ /*@unique<1>*/ float *d_C, /*@ device @*/ /*@unique<2>*/ float *d_A, /*@ device @*/ /*@unique<3>*/ float *d_B, cudaStream_t stream, int block_size, const dim3 &dimsA, const dim3 &dimsB)
{
    // Setup execution parameters
    dim3 threads(block_size, block_size);
    dim3 grid(dimsB.x / threads.x, dimsA.y / threads.y);

    // Allocate CUDA events that we'll use for timing
    cudaEvent_t start, stop;
    checkCudaErrors(cudaEventCreate(&start));
    checkCudaErrors(cudaEventCreate(&stop));

    // Record the start event
    checkCudaErrors(cudaEventRecord(start, stream));

    // Execute the kernel
    int nIter = 300;

    /*@
      loop_invariant 0 <= j && j <= nIter;
      loop_invariant cuda_stream(stream);
      loop_invariant block_size == 16 || block_size == 32;
      loop_invariant Perm(threads.x, write) ** Perm(threads.y, write) ** Perm(threads.z, write);
      loop_invariant Perm(grid.x, write) ** Perm(grid.y, write) ** Perm(grid.z, write);
      loop_invariant Perm(dimsA.x, 1\8) ** Perm(dimsA.y, 1\8) ** Perm(dimsA.z, 1\8);
      loop_invariant Perm(dimsB.x, 1\8) ** Perm(dimsB.y, 1\8) ** Perm(dimsB.z, 1\8);
      loop_invariant threads.x == block_size && threads.y == block_size && threads.z == 1;
      loop_invariant grid.x == WB() / block_size && grid.y == HA() / block_size && grid.z == 1;
      loop_invariant dimsA.x == WA() && dimsB.x == WB();
      loop_invariant d_A != NULL && \pointer_length(d_A) == WA() * HA();
      loop_invariant d_B != NULL && \pointer_length(d_B) == WB() * WA();
      loop_invariant d_C != NULL && \pointer_length(d_C) == WB() * HA();
      loop_invariant j == 0 ==> (\forall* int i; 0 <= i && i < WA() * HA(); Perm(d_A[i], write));
      loop_invariant j > 0 ==> (\forall* int i; 0 <= i && i < WA() * HA(); Perm(\stream_view(stream, d_A)[i], write));
      loop_invariant j == 0 ==> (\forall* int i; 0 <= i && i < WB() * WA(); Perm(d_B[i], write));
      loop_invariant j > 0 ==> (\forall* int i; 0 <= i && i < WB() * WA(); Perm(\stream_view(stream, d_B)[i], write));
      loop_invariant j == 0 ==> (\forall* int i; 0 <= i && i < WB() * HA(); Perm(d_C[i], write));
      loop_invariant j > 0 ==> (\forall* int i; 0 <= i && i < WB() * HA(); Perm(\stream_view(stream, d_C)[i], write));
    @*/
    for (int j = 0; j < nIter; j++) {
        if (block_size == 16) {
            MatrixMulCUDA<16><<<grid, threads, 0, stream>>>(d_C, d_A, d_B, dimsA.x, dimsB.x);
        }
        else {
            MatrixMulCUDA<32><<<grid, threads, 0, stream>>>(d_C, d_A, d_B, dimsA.x, dimsB.x);
        }
    }

    // Record the stop event
    checkCudaErrors(cudaEventRecord(stop, stream));

    // Wait for the stop event to complete
    checkCudaErrors(cudaEventSynchronize(stop));

    float msecTotal = 0.0f;
    checkCudaErrors(cudaEventElapsedTime(&msecTotal, start, stop));

    // Compute and print the performance
    float  msecPerMatrixMul = msecTotal / nIter;
    double flopsPerMatrixMul =
        2.0 * static_cast<double>(dimsA.x) * static_cast<double>(dimsA.y) * static_cast<double>(dimsB.x);
    double gigaFlops = (flopsPerMatrixMul * 1.0e-9f) / (msecPerMatrixMul / 1000.0f);
    printf("Performance= %.2f GFlop/s, Time= %.3f msec, Size= %.0f Ops,"
           " WorkgroupSize= %u threads/block\n",
           gigaFlops,
           msecPerMatrixMul,
           flopsPerMatrixMul,
           threads.x * threads.y);

    checkCudaErrors(cudaEventDestroy(start));
    checkCudaErrors(cudaEventDestroy(stop));
}

/**
 * Run a simple test of matrix multiplication using CUDA
 */
//@ requires block_size == 16 || block_size == 32;
//@ context Perm(dimsA.x, 1\2) ** Perm(dimsA.y, 1\2) ** Perm(dimsA.z, 1\2);
//@ context Perm(dimsB.x, 1\2) ** Perm(dimsB.y, 1\2) ** Perm(dimsB.z, 1\2);
//@ requires cuda_assume_launch_succeeds();
//@ requires dimsA.x == WA() && dimsA.y == HA() && dimsB.x == WB() && dimsB.y == WA();
//@ ensures \result == 0 || \result == 1;
//@ exits \exit_status == 1;
int MatrixMultiply(int argc, char **argv, int block_size, const dim3 &dimsA, const dim3 &dimsB)
{
    // Allocate host memory for matrices A and B
    unsigned int size_A     = dimsA.x * dimsA.y;
    unsigned int mem_size_A = sizeof(float) * size_A;
    /*@unique<4>*/ float       *h_A;
    checkCudaErrors(cudaMallocHost(&h_A, mem_size_A, 0));
    unsigned int size_B     = dimsB.x * dimsB.y;
    unsigned int mem_size_B = sizeof(float) * size_B;
    /*@unique<5>*/ float       *h_B;
    checkCudaErrors(cudaMallocHost(&h_B, mem_size_B, 0));
    cudaStream_t stream;

    // Initialize host memory
    const float valB = 0.01f;
    ConstantInit(h_A, size_A, 1.0f);
    ConstantInit(h_B, size_B, valB);

    // Allocate device memory
    /*@unique<2>*/ float *d_A;
    /*@unique<3>*/ float *d_B;
    /*@unique<1>*/ float *d_C;

    // Allocate host matrix C
    dim3         dimsC(dimsB.x, dimsA.y, 1);
    unsigned int mem_size_C = dimsC.x * dimsC.y * sizeof(float);
    /*@unique<6>*/ float       *h_C;
    checkCudaErrors(cudaMallocHost(&h_C, mem_size_C, 0));

    if (h_C == NULL) {
        fprintf(stderr, "Failed to allocate host matrix C!\n");
        exit(EXIT_FAILURE);
    }

    checkCudaErrors(cudaMalloc(reinterpret_cast<void **>(&d_A), mem_size_A));
    checkCudaErrors(cudaMalloc(reinterpret_cast<void **>(&d_B), mem_size_B));
    checkCudaErrors(cudaMalloc(reinterpret_cast<void **>(&d_C), mem_size_C));

    // copy host memory to device
    checkCudaErrors(cudaStreamCreateWithFlags(&stream, cudaStreamNonBlocking));
    checkCudaErrors(cudaMemcpyAsync(d_A, h_A, mem_size_A, cudaMemcpyHostToDevice, stream));
    checkCudaErrors(cudaMemcpyAsync(d_B, h_B, mem_size_B, cudaMemcpyHostToDevice, stream));

    // Setup execution parameters
    dim3 threads(block_size, block_size);
    dim3 grid(dimsB.x / threads.x, dimsA.y / threads.y);

    // Create and start timer
    printf("Computing result using CUDA Kernel...\n");

    // Performs warmup operation using matrixMul CUDA kernel
    if (block_size == 16) {
        MatrixMulCUDA<16><<<grid, threads, 0, stream>>>(d_C, d_A, d_B, dimsA.x, dimsB.x);
    }
    else {
        MatrixMulCUDA<32><<<grid, threads, 0, stream>>>(d_C, d_A, d_B, dimsA.x, dimsB.x);
    }

    printf("done\n");

    checkCudaErrors(cudaStreamSynchronize(stream));

    // Execute the kernel
    runKernels(d_C, d_A, d_B, stream, block_size, dimsA, dimsB);

    // Copy result from device to host
    checkCudaErrors(cudaMemcpyAsync(h_C, d_C, mem_size_C, cudaMemcpyDeviceToHost, stream));
    checkCudaErrors(cudaStreamSynchronize(stream));

    printf("Checking computed result for correctness: ");
    bool correct = true;

    // test relative error by the formula
    //     |<x, y>_cpu - <x,y>_gpu|/<|x|, |y|>  < eps
    double eps = 1.e-6; // machine zero

    /*@
      loop_invariant 0 <= i && i <= WB() * HA();
      loop_invariant Perm(dimsC.x, write) ** Perm(dimsC.y, write) ** Perm(dimsC.z, write);
      loop_invariant Perm(dimsA.x, 1\4) ** Perm(dimsA.y, 1\4) ** Perm(dimsA.z, 1\4);
      loop_invariant dimsA.x == WA();
      loop_invariant dimsC.x == WB() && dimsC.y == HA();
      loop_invariant h_C != NULL && \pointer_length(h_C) == WB() * HA();
      loop_invariant (\forall* int j; 0 <= j && j < WB() * HA(); Perm(h_C[j], write));
    @*/
    for (int i = 0; i < static_cast<int>(dimsC.x * dimsC.y); i++) {
        double abs_err    = fabs(h_C[i] - (dimsA.x * valB));
        double dot_length = dimsA.x;
        double abs_val    = fabs(h_C[i]);
        double rel_err    = abs_err / abs_val / dot_length;

        if (rel_err > eps) {
            printf("Error! Matrix[%05d]=%.8f, ref=%.8f error term is > %E\n", i, h_C[i], dimsA.x * valB, eps);
            correct = false;
        }
    }

    printf("%s\n", correct ? "Result = PASS" : "Result = FAIL");

    // Clean up memory
    checkCudaErrors(cudaFreeHost(h_A));
    checkCudaErrors(cudaFreeHost(h_B));
    checkCudaErrors(cudaFreeHost(h_C));
    checkCudaErrors(cudaFree(d_A));
    checkCudaErrors(cudaFree(d_B));
    checkCudaErrors(cudaFree(d_C));
    printf("\nNOTE: The CUDA Samples are not meant for performance "
           "measurements. Results may vary when GPU Boost is enabled.\n");

    if (correct) {
        return EXIT_SUCCESS;
    }
    else {
        return EXIT_FAILURE;
    }
}


/**
 * Program main
 */
// argv holds argc arguments
//@ requires cuda_assume_launch_succeeds();
//@ requires argc >= 1 && argv != NULL && \pointer_length(argv) == argc;
//@ requires (\forall* int i; 0 <= i && i < argc; Perm(argv[i], 1\2));
//@ exits \exit_status == 0 || \exit_status == 1;
int main(int argc, char **argv)
{
    printf("[Matrix Multiply Using CUDA] - Starting...\n");

    if (checkCmdLineFlag(argc, (const char **)argv, "help") || checkCmdLineFlag(argc, (const char **)argv, "?")) {
        printf("Usage -device=n (n >= 0 for deviceID)\n");
        printf("      -wA=WidthA -hA=HeightA (Width x Height of Matrix A)\n");
        printf("      -wB=WidthB -hB=HeightB (Width x Height of Matrix B)\n");
        printf("  Note: Outer matrix dimensions of A & B matrices"
               " must be equal.\n");

        exit(EXIT_SUCCESS);
    }

    // This will pick the best possible CUDA capable device, otherwise
    // override the device ID based on input provided at the command line
    int dev = findCudaDevice(argc, (const char **)argv);

    int block_size = 32;

    dim3 dimsA(5 * 2 * block_size, 5 * 2 * block_size, 1);
    dim3 dimsB(5 * 4 * block_size, 5 * 2 * block_size, 1);

    // width of Matrix A
    if (checkCmdLineFlag(argc, (const char **)argv, "wA")) {
        dimsA.x = getCmdLineArgumentInt(argc, (const char **)argv, "wA");
    }

    // height of Matrix A
    if (checkCmdLineFlag(argc, (const char **)argv, "hA")) {
        dimsA.y = getCmdLineArgumentInt(argc, (const char **)argv, "hA");
    }

    // width of Matrix B
    if (checkCmdLineFlag(argc, (const char **)argv, "wB")) {
        dimsB.x = getCmdLineArgumentInt(argc, (const char **)argv, "wB");
    }

    // height of Matrix B
    if (checkCmdLineFlag(argc, (const char **)argv, "hB")) {
        dimsB.y = getCmdLineArgumentInt(argc, (const char **)argv, "hB");
    }

    if (dimsA.x != dimsB.y) {
        printf("Error: outer matrix dimensions must be equal. (%d != %d)\n", dimsA.x, dimsB.y);
        exit(EXIT_FAILURE);
    }

    // Changed: the sizes are concrete, the defaults of the sample
    //@ assume dimsA.x == WA() && dimsA.y == HA() && dimsB.x == WB() && dimsB.y == WA();

    printf("MatrixA(%d,%d), MatrixB(%d,%d)\n", dimsA.x, dimsA.y, dimsB.x, dimsB.y);

#ifdef HAVE_CUDA_PROFILER_API
    checkCudaErrors(cudaProfilerStart());
#endif
    int matrix_result = MatrixMultiply(argc, argv, block_size, dimsA, dimsB);
#ifdef HAVE_CUDA_PROFILER_API
    checkCudaErrors(cudaProfilerStop());
#endif

    exit(matrix_result);
}
