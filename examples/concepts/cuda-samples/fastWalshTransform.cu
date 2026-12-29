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

//:: cases CudaSamplesFastWalshTransform
//:: tool silicon
//:: verdict Pass
// vercors-only: the kernels have no body

/* From NVIDIA/cuda-samples, cpp/5_Domain_Specific/fastWalshTransform, with VerCors annotations: the whole program.
 *
 * The kernels have a contract but no body here. They are verified with these contracts in
 * fastWalshTransform_shared.cu and fastWalshTransform_global.cu. (The first one also needs 2048
 * elements of shared memory, which the launch gives.)
 *
 * Changes:
 * - The sizes are macros instead of constants that are computed from each other.
 * - The program stops when malloc fails, which the sample does not check.
 * - The reference on the CPU, dyadicConvolutionCPU, has a contract but no body.
 *
 * Verified: memory safety and race freedom of the host, for the sizes of the sample. What the
 * kernels compute is not specified.
 *
 * Use --opaque-bitwise-operators and --no-infer-heap-context-into-frame and --no-dead-code-check, which save time.
 */

#include <cuda_runtime.h>
#include <helper_cuda.h>
#include <helper_functions.h>
#include <math.h>
#include <stdio.h>
#include <stdlib.h>

// The kernels, with the contracts that are verified in fastWalshTransform_shared.cu (the first) and
// fastWalshTransform_global.cu (the others)
/*@
  kernel_dim 1;
  context blockDim.x == 512;
  // for vectors of 2048 elements, with which the host ends for its data
  context_everywhere log2N == 11;
  context_everywhere d_Output != NULL && d_Output == d_Input && \pointer_length(d_Output) == 2048 * gridDim.x && 2048 * gridDim.x <= 2147483647;
  context (\forall* int i; 0 <= i && i < 4; Perm({:d_Output[threadIdx.x + 512 * i + 2048 * blockIdx.x]:}, write));
@*/
__global__ void fwtBatch1Kernel(/*@unique<1>*/ float *d_Output, /*@unique<1>*/ float *d_Input, int log2N);

/*@
  kernel_dim 2;
  context blockDim.x == 256 && blockDim.y == 1 && gridDim.x == 8192;
  context_everywhere d_Output != NULL && d_Output == d_Input && \pointer_length(d_Output) == 8388608 * gridDim.y;
  // the strides that the host uses
  requires stride == 2097152 || stride == 524288 || stride == 131072 || stride == 32768 || stride == 8192 || stride == 2048;
  // the elements of a thread, for each stride
  context (\forall* int k; stride == 2097152 && 0 <= k && k < 8388608 && threadIdx.x == (k / 8388608 * 2097152 + k % 2097152) % 256 && blockIdx.x == (k / 8388608 * 2097152 + k % 2097152) / 256; Perm({:d_Output[k + 8388608 * blockIdx.y]:}, write));
  context (\forall* int k; stride == 524288 && 0 <= k && k < 8388608 && threadIdx.x == (k / 2097152 * 524288 + k % 524288) % 256 && blockIdx.x == (k / 2097152 * 524288 + k % 524288) / 256; Perm({:d_Output[k + 8388608 * blockIdx.y]:}, write));
  context (\forall* int k; stride == 131072 && 0 <= k && k < 8388608 && threadIdx.x == (k / 524288 * 131072 + k % 131072) % 256 && blockIdx.x == (k / 524288 * 131072 + k % 131072) / 256; Perm({:d_Output[k + 8388608 * blockIdx.y]:}, write));
  context (\forall* int k; stride == 32768 && 0 <= k && k < 8388608 && threadIdx.x == (k / 131072 * 32768 + k % 32768) % 256 && blockIdx.x == (k / 131072 * 32768 + k % 32768) / 256; Perm({:d_Output[k + 8388608 * blockIdx.y]:}, write));
  context (\forall* int k; stride == 8192 && 0 <= k && k < 8388608 && threadIdx.x == (k / 32768 * 8192 + k % 8192) % 256 && blockIdx.x == (k / 32768 * 8192 + k % 8192) / 256; Perm({:d_Output[k + 8388608 * blockIdx.y]:}, write));
  context (\forall* int k; stride == 2048 && 0 <= k && k < 8388608 && threadIdx.x == (k / 8192 * 2048 + k % 2048) % 256 && blockIdx.x == (k / 8192 * 2048 + k % 2048) / 256; Perm({:d_Output[k + 8388608 * blockIdx.y]:}, write));
@*/
__global__ void fwtBatch2Kernel(/*@unique<1>*/ float *d_Output, /*@unique<1>*/ float *d_Input, int stride);

/*@
  kernel_dim 1;
  context blockDim.x == 256 && gridDim.x == 128;
  context_everywhere d_A != NULL && d_B != NULL && N > 0 && N <= 1073741824 && \pointer_length(d_A) == N && \pointer_length(d_B) == N;
  context (\forall* int k; 0 <= k && k < 32768 && threadIdx.x + 256 * blockIdx.x + 32768 * k < N; Perm({:d_A[threadIdx.x + 256 * blockIdx.x + 32768 * k]:}, write));
  context (\forall* int k; 0 <= k && k < N; Perm({:d_B[k]:}, 1\65536));
@*/
__global__ void modulateKernel(/*@unique<1>*/ float *d_A, /*@unique<1>*/ float *d_B, int N);

#define ELEMENTARY_LOG2SIZE 11

// Put everything together: batched Fast Walsh Transform CPU front-end
/*@
  requires M == 1 && log2N == 23;
  context d_Data != NULL && \pointer_length(d_Data) == 8388608;
  context (\forall* int k; 0 <= k && k < 8388608; Perm({:d_Data[k]:}, write));
@*/
void fwtBatchGPU(/*@ device @*/ /*@unique<1>*/ float *d_Data, int M, int log2N)
{
    const int THREAD_N = 256;

    int  N = 1 << log2N;
    dim3 grid((1 << log2N) / (4 * THREAD_N), M, 1);

    /*@
      loop_invariant (log2N == 23 && N == 8388608 && M == 1) || (log2N == 21 && N == 2097152 && M == 4) || (log2N == 19 && N == 524288 && M == 16) || (log2N == 17 && N == 131072 && M == 64) || (log2N == 15 && N == 32768 && M == 256) || (log2N == 13 && N == 8192 && M == 1024) || (log2N == 11 && N == 2048 && M == 4096);
      loop_invariant Perm(grid, write) ** grid.x == 8192 ** grid.y == 1 ** grid.z == 1;
      loop_invariant (\forall* int k; 0 <= k && k < 8388608; Perm({:d_Data[k]:}, write));
    @*/
    for (; log2N > ELEMENTARY_LOG2SIZE; log2N -= 2, N >>= 2, M <<= 2) {
        fwtBatch2Kernel<<<grid, THREAD_N>>>(d_Data, d_Data, N / 4);
        getLastCudaError("fwtBatch2Kernel() execution failed\n");
    }

    fwtBatch1Kernel<<<M, N / 4, N * sizeof(float)>>>(d_Data, d_Data, log2N);
    getLastCudaError("fwtBatch1Kernel() execution failed\n");
}

/*@
  requires N == 8388608;
  context d_A != NULL && \pointer_length(d_A) == N && d_B != NULL && \pointer_length(d_B) == N;
  context (\forall* int k; 0 <= k && k < 8388608; Perm({:d_A[k]:}, write));
  context (\forall* int k; 0 <= k && k < 8388608; Perm({:d_B[k]:}, 1\2));
@*/
void modulateGPU(/*@ device @*/ /*@unique<1>*/ float *d_A, /*@ device @*/ /*@unique<1>*/ float *d_B, int N) { modulateKernel<<<128, 256>>>(d_A, d_B, N); }

#define log2Kernel 7
#define log2Data 23
#define dataN 8388608
#define kernelN 128
#define DATA_SIZE (dataN * sizeof(float))
#define KERNEL_SIZE (kernelN * sizeof(float))
#define NOPS (3.0 * (double)dataN * (double)log2Data / 2.0)

// Reference CPU dyadic convolution
/*@
  requires log2dataN == 23 && log2kernelN == 7;
  context h_Result != NULL && \pointer_length(h_Result) == 8388608 && h_Data != NULL && \pointer_length(h_Data) == 8388608 && h_Kernel != NULL && \pointer_length(h_Kernel) == 128;
  context (\forall* int k; 0 <= k && k < 8388608; Perm({:h_Result[k]:}, write));
  context (\forall* int k; 0 <= k && k < 8388608; Perm({:h_Data[k]:}, 1\2));
  context (\forall* int k; 0 <= k && k < 128; Perm({:h_Kernel[k]:}, 1\2));
@*/
void dyadicConvolutionCPU(/*@unique<4>*/ float *h_Result, /*@unique<4>*/ float *h_Data, /*@unique<4>*/ float *h_Kernel, int log2dataN, int log2kernelN);

//@ requires argc >= 1 && argv != NULL && \pointer_length(argv) == argc;
//@ requires (\forall* int i; 0 <= i && i < argc; Perm(argv[i], 1\2));
int main(int argc, char *argv[])
{
    /*@unique<4>*/ float *h_Data;
    /*@unique<4>*/ float *h_Kernel;
    /*@unique<4>*/ float *h_ResultCPU;
    /*@unique<4>*/ float *h_ResultGPU;

    /*@unique<1>*/ float *d_Data;
    /*@unique<1>*/ float *d_Kernel;

    double delta, ref, sum_delta2, sum_ref2, L2norm, gpuTime;

    StopWatchInterface *hTimer = NULL;
    int                 i;

    printf("%s Starting...\n\n", argv[0]);

    // use command-line specified CUDA device, otherwise use device with highest
    // Gflops/s
    findCudaDevice(argc, (const char **)argv);

    sdkCreateTimer(&hTimer);

    printf("Initializing data...\n");
    printf("...allocating CPU memory\n");
    h_Kernel    = (/*@unique<4>*/ float *)malloc(KERNEL_SIZE);
    h_Data      = (/*@unique<4>*/ float *)malloc(DATA_SIZE);
    h_ResultCPU = (/*@unique<4>*/ float *)malloc(DATA_SIZE);
    h_ResultGPU = (/*@unique<4>*/ float *)malloc(DATA_SIZE);
    // Added: the sample does not check this
    if (h_Kernel == NULL || h_Data == NULL || h_ResultCPU == NULL || h_ResultGPU == NULL) {
        exit(EXIT_FAILURE);
    }
    printf("...allocating GPU memory\n");
    checkCudaErrors(cudaMalloc((void **)&d_Kernel, DATA_SIZE));
    checkCudaErrors(cudaMalloc((void **)&d_Data, DATA_SIZE));

    printf("...generating data\n");
    printf("Data length: %i; kernel length: %i\n", dataN, kernelN);
    srand(2007);

    /*@
      loop_invariant 0 <= i && i <= 128;
      loop_invariant h_Kernel != NULL && \pointer_length(h_Kernel) == 128;
      loop_invariant (\forall* int k; 0 <= k && k < 128; Perm({:h_Kernel[k]:}, write));
    @*/
    for (i = 0; i < kernelN; i++) {
        h_Kernel[i] = (float)rand() / (float)RAND_MAX;
    }

    /*@
      loop_invariant 0 <= i && i <= 8388608;
      loop_invariant h_Data != NULL && \pointer_length(h_Data) == 8388608;
      loop_invariant (\forall* int k; 0 <= k && k < 8388608; Perm({:h_Data[k]:}, write));
    @*/
    for (i = 0; i < dataN; i++) {
        h_Data[i] = (float)rand() / (float)RAND_MAX;
    }

    checkCudaErrors(cudaMemset(d_Kernel, 0, DATA_SIZE));
    checkCudaErrors(cudaMemcpy(d_Kernel, h_Kernel, KERNEL_SIZE, cudaMemcpyHostToDevice));
    checkCudaErrors(cudaMemcpy(d_Data, h_Data, DATA_SIZE, cudaMemcpyHostToDevice));

    printf("Running GPU dyadic convolution using Fast Walsh Transform...\n");
    checkCudaErrors(cudaDeviceSynchronize());
    sdkResetTimer(&hTimer);
    sdkStartTimer(&hTimer);
    fwtBatchGPU(d_Data, 1, log2Data);
    fwtBatchGPU(d_Kernel, 1, log2Data);
    modulateGPU(d_Data, d_Kernel, dataN);
    fwtBatchGPU(d_Data, 1, log2Data);
    checkCudaErrors(cudaDeviceSynchronize());
    sdkStopTimer(&hTimer);
    gpuTime = sdkGetTimerValue(&hTimer);
    printf("GPU time: %f ms; GOP/s: %f\n", gpuTime, NOPS / (gpuTime * 0.001 * 1E+9));

    printf("Reading back GPU results...\n");
    checkCudaErrors(cudaMemcpy(h_ResultGPU, d_Data, DATA_SIZE, cudaMemcpyDeviceToHost));

    printf("Running straightforward CPU dyadic convolution...\n");
    dyadicConvolutionCPU(h_ResultCPU, h_Data, h_Kernel, log2Data, log2Kernel);

    printf("Comparing the results...\n");
    sum_delta2 = 0;
    sum_ref2   = 0;

    /*@
      loop_invariant 0 <= i && i <= 8388608;
      loop_invariant h_ResultCPU != NULL && \pointer_length(h_ResultCPU) == 8388608;
      loop_invariant (\forall* int k; 0 <= k && k < 8388608; Perm({:h_ResultCPU[k]:}, write));
      loop_invariant h_ResultGPU != NULL && \pointer_length(h_ResultGPU) == 8388608;
      loop_invariant (\forall* int k; 0 <= k && k < 8388608; Perm({:h_ResultGPU[k]:}, write));
    @*/
    for (i = 0; i < dataN; i++) {
        delta = h_ResultCPU[i] - h_ResultGPU[i];
        ref   = h_ResultCPU[i];
        sum_delta2 += delta * delta;
        sum_ref2 += ref * ref;
    }

    L2norm = sqrt(sum_delta2 / sum_ref2);

    printf("Shutting down...\n");
    sdkDeleteTimer(&hTimer);
    checkCudaErrors(cudaFree(d_Data));
    checkCudaErrors(cudaFree(d_Kernel));
    free(h_ResultGPU);
    free(h_ResultCPU);
    free(h_Data);
    free(h_Kernel);

    printf("L2 norm: %E\n", L2norm);
    printf(L2norm < 1e-6 ? "Test passed\n" : "Test failed!\n");
}
