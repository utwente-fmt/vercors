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

//:: cases CudaSamplesBlackScholes
//:: tool silicon
//:: verdict Pass
// vercors-only: nvcc needs helper_cuda.h from cuda-samples/Common

/* From NVIDIA/cuda-samples, cpp/5_Domain_Specific/BlackScholes, with VerCors annotations: the whole program.
 *
 * Changes:
 * - The kernel has arrays of float instead of float2, because VerCors does not support the casts
 *   from float * to float2 * at the launch. Element x of pair i is element 2 * i, and y is 2 * i +
 *   1. The kernel with float2 is verified in BlackScholes_kernel.cu.
 * - The reference on the CPU is in the same file, and the sizes are macros instead of constants
 *   that are computed from each other.
 * - The program stops when malloc fails, which the sample does not check.
 *
 * Verified: memory safety and race freedom of the kernel, the host and the reference on the CPU,
 * for the sizes of the sample, and that no option has a strike price of 0, by which the program
 * divides. The computed prices are not specified.
 *
 * Use --no-infer-heap-context-into-frame and --no-dead-code-check, which save time.
 */

#include <cuda_runtime.h>
#include <helper_cuda.h>
#include <helper_functions.h>
#include <math.h>
#include <stdio.h>
#include <stdlib.h>

////////////////////////////////////////////////////////////////////////////////
// Polynomial approximation of cumulative normal distribution function
////////////////////////////////////////////////////////////////////////////////
__device__ inline float cndGPU(float d)
{
    const float A1       = 0.31938153f;
    const float A2       = -0.356563782f;
    const float A3       = 1.781477937f;
    const float A4       = -1.821255978f;
    const float A5       = 1.330274429f;
    const float RSQRT2PI = 0.39894228040143267793994605993438f;

    float K = __fdividef(1.0f, (1.0f + 0.2316419f * fabsf(d)));

    float cnd = RSQRT2PI * __expf(-0.5f * d * d) * (K * (A1 + K * (A2 + K * (A3 + K * (A4 + K * A5)))));

    if (d > 0)
        cnd = 1.0f - cnd;

    return cnd;
}

////////////////////////////////////////////////////////////////////////////////
// Black-Scholes formula for both call and put
////////////////////////////////////////////////////////////////////////////////
/*@
  requires X != 0;
  context Perm(CallResult, write) ** Perm(PutResult, write);
@*/
__device__ inline void BlackScholesBodyGPU(float &CallResult,
                                           float &PutResult,
                                           float  S, // Stock price
                                           float  X, // Option strike
                                           float  T, // Option years
                                           float  R, // Riskless rate
                                           float  V  // Volatility rate
)
{
    float sqrtT, expRT;
    float d1, d2, CNDD1, CNDD2;

    sqrtT = __fdividef(1.0F, rsqrtf(T));
    d1    = __fdividef(__logf(S / X) + (R + 0.5f * V * V) * T, V * sqrtT);
    d2    = d1 - V * sqrtT;

    CNDD1 = cndGPU(d1);
    CNDD2 = cndGPU(d2);

    // Calculate Call and Put simultaneously
    expRT      = __expf(-R * T);
    CallResult = S * CNDD1 - X * expRT * CNDD2;
    PutResult  = X * expRT * (1.0f - CNDD2) - S * (1.0f - CNDD1);
}

////////////////////////////////////////////////////////////////////////////////
// Process an array of optN options on GPU
////////////////////////////////////////////////////////////////////////////////
/*@
  extract_body
  kernel_dim 1;
  context blockDim.x == 128 && gridDim.x == 15625;
  context_everywhere optN == 4000000;
  context_everywhere d_CallResult != NULL && \pointer_length(d_CallResult) == 4000000;
  context_everywhere d_PutResult != NULL && \pointer_length(d_PutResult) == 4000000;
  context_everywhere d_StockPrice != NULL && \pointer_length(d_StockPrice) == 4000000;
  context_everywhere d_OptionStrike != NULL && \pointer_length(d_OptionStrike) == 4000000;
  context_everywhere d_OptionYears != NULL && \pointer_length(d_OptionYears) == 4000000;
  context (\forall* int q; 0 <= q && q < 2; Perm({:d_CallResult[2 * \gtid + q]:}, write));
  context (\forall* int q; 0 <= q && q < 2; Perm({:d_PutResult[2 * \gtid + q]:}, write));
  context (\forall* int q; 0 <= q && q < 2; Perm({:d_StockPrice[2 * \gtid + q]:}, 1\2));
  context (\forall* int q; 0 <= q && q < 2; Perm({:d_OptionStrike[2 * \gtid + q]:}, 1\2));
  context (\forall* int q; 0 <= q && q < 2; Perm({:d_OptionYears[2 * \gtid + q]:}, 1\2));
  requires (\forall int q; 0 <= q && q < 2; {:d_OptionStrike[2 * \gtid + q]:} > 0);
@*/
__launch_bounds__(128) __global__ void BlackScholesGPU(/*@unique<1>*/ float *__restrict d_CallResult,
                                                       /*@unique<2>*/ float *__restrict d_PutResult,
                                                       /*@unique<3>*/ float *__restrict d_StockPrice,
                                                       /*@unique<4>*/ float *__restrict d_OptionStrike,
                                                       /*@unique<5>*/ float *__restrict d_OptionYears,
                                                       float Riskfree,
                                                       float Volatility,
                                                       int   optN)
{
    ////Thread index
    // const int      tid = blockDim.x * blockIdx.x + threadIdx.x;
    ////Total number of threads in execution grid
    // const int THREAD_N = blockDim.x * gridDim.x;

    const int opt = blockDim.x * blockIdx.x + threadIdx.x;

    // Calculating 2 options per thread to increase ILP (instruction level
    // parallelism)
    if (opt < (optN / 2)) {
        float callResult1, callResult2;
        float putResult1, putResult2;
        BlackScholesBodyGPU(callResult1,
                            putResult1,
                            d_StockPrice[2 * opt],
                            d_OptionStrike[2 * opt],
                            d_OptionYears[2 * opt],
                            Riskfree,
                            Volatility);
        BlackScholesBodyGPU(callResult2,
                            putResult2,
                            d_StockPrice[2 * opt + 1],
                            d_OptionStrike[2 * opt + 1],
                            d_OptionYears[2 * opt + 1],
                            Riskfree,
                            Volatility);
        d_CallResult[2 * opt] = callResult1;
        d_CallResult[2 * opt + 1] = callResult2;
        d_PutResult[2 * opt] = putResult1;
        d_PutResult[2 * opt + 1] = putResult2;
    }
}


////////////////////////////////////////////////////////////////////////////////
// Polynomial approximation of cumulative normal distribution function
////////////////////////////////////////////////////////////////////////////////
static double CND(double d)
{
    const double A1       = 0.31938153;
    const double A2       = -0.356563782;
    const double A3       = 1.781477937;
    const double A4       = -1.821255978;
    const double A5       = 1.330274429;
    const double RSQRT2PI = 0.39894228040143267793994605993438;

    double K = 1.0 / (1.0 + 0.2316419 * fabs(d));

    double cnd = RSQRT2PI * exp(-0.5 * d * d) * (K * (A1 + K * (A2 + K * (A3 + K * (A4 + K * A5)))));

    if (d > 0)
        cnd = 1.0 - cnd;

    return cnd;
}

////////////////////////////////////////////////////////////////////////////////
// Black-Scholes formula for both call and put
////////////////////////////////////////////////////////////////////////////////
/*@
  requires Xf != 0 && Tf > 0 && Vf > 0;
  context Perm(callResult, write) ** Perm(putResult, write);
@*/
static void BlackScholesBodyCPU(/*@unique<6>*/ float &callResult,
                                /*@unique<7>*/ float &putResult,
                                float  Sf, // Stock price
                                float  Xf, // Option strike
                                float  Tf, // Option years
                                float  Rf, // Riskless rate
                                float  Vf  // Volatility rate
)
{
    double S = Sf, X = Xf, T = Tf, R = Rf, V = Vf;

    double sqrtT = sqrt(T);
    double d1    = (log(S / X) + (R + 0.5 * V * V) * T) / (V * sqrtT);
    double d2    = d1 - V * sqrtT;
    double CNDD1 = CND(d1);
    double CNDD2 = CND(d2);

    // Calculate Call and Put simultaneously
    double expRT = exp(-R * T);
    callResult   = (float)(S * CNDD1 - X * expRT * CNDD2);
    putResult    = (float)(X * expRT * (1.0 - CNDD2) - S * (1.0 - CNDD1));
}

////////////////////////////////////////////////////////////////////////////////
// Process an array of optN options
////////////////////////////////////////////////////////////////////////////////
/*@
  context optN == 4000000 && Volatility > 0;
  context h_CallResult != NULL && \pointer_length(h_CallResult) == 4000000;
  context h_PutResult != NULL && \pointer_length(h_PutResult) == 4000000;
  context h_StockPrice != NULL && \pointer_length(h_StockPrice) == 4000000;
  context h_OptionStrike != NULL && \pointer_length(h_OptionStrike) == 4000000;
  context h_OptionYears != NULL && \pointer_length(h_OptionYears) == 4000000;
  context (\forall* int k; 0 <= k && k < 4000000; Perm({:h_CallResult[k]:}, write));
  context (\forall* int k; 0 <= k && k < 4000000; Perm({:h_PutResult[k]:}, write));
  context (\forall* int k; 0 <= k && k < 4000000; Perm({:h_StockPrice[k]:}, 1\2));
  context (\forall* int k; 0 <= k && k < 4000000; Perm({:h_OptionStrike[k]:}, 1\2));
  context (\forall* int k; 0 <= k && k < 4000000; Perm({:h_OptionYears[k]:}, 1\2));
  requires (\forall int k; 0 <= k && k < 4000000; {:h_OptionStrike[k]:} > 0);
  requires (\forall int k; 0 <= k && k < 4000000; {:h_OptionYears[k]:} > 0);
@*/
extern "C" void BlackScholesCPU(/*@unique<6>*/ float *h_CallResult,
                                /*@unique<7>*/ float *h_PutResult,
                                /*@unique<10>*/ float *h_StockPrice,
                                /*@unique<11>*/ float *h_OptionStrike,
                                /*@unique<12>*/ float *h_OptionYears,
                                float  Riskfree,
                                float  Volatility,
                                int    optN)
{
    /*@
      loop_invariant 0 <= opt && opt <= 4000000;
      loop_invariant (\forall* int k; 0 <= k && k < 4000000; Perm({:h_CallResult[k]:}, write));
      loop_invariant (\forall* int k; 0 <= k && k < 4000000; Perm({:h_PutResult[k]:}, write));
      loop_invariant (\forall* int k; 0 <= k && k < 4000000; Perm({:h_StockPrice[k]:}, 1\2));
      loop_invariant (\forall* int k; 0 <= k && k < 4000000; Perm({:h_OptionStrike[k]:}, 1\2));
      loop_invariant (\forall* int k; 0 <= k && k < 4000000; Perm({:h_OptionYears[k]:}, 1\2));
      loop_invariant (\forall int k; 0 <= k && k < 4000000; {:h_OptionStrike[k]:} > 0);
      loop_invariant (\forall int k; 0 <= k && k < 4000000; {:h_OptionYears[k]:} > 0);
    @*/
    for (int opt = 0; opt < optN; opt++)
        BlackScholesBodyCPU(h_CallResult[opt],
                            h_PutResult[opt],
                            h_StockPrice[opt],
                            h_OptionStrike[opt],
                            h_OptionYears[opt],
                            Riskfree,
                            Volatility);
}

#define OPT_N 4000000
#define NUM_ITERATIONS 512

#define OPT_SZ (OPT_N * sizeof(float))
#define RISKFREE 0.02f
#define VOLATILITY 0.30f

#define DIV_UP(a, b) (((a) + (b) - 1) / (b))

/*@
  requires 0 < low && low < high;
  ensures \result > 0;
@*/
float RandFloat(float low, float high)
{
    float t = (float)rand() / (float)RAND_MAX;
    return (1.0f - t) * low + t * high;
}

//@ requires argc >= 1 && argv != NULL && \pointer_length(argv) == argc;
//@ requires (\forall* int i; 0 <= i && i < argc; Perm(argv[i], 1\2));
//@ exits \exit_status == 0 || \exit_status == 1;
int main(int argc, char **argv)
{
    // Start logs
    printf("[%s] - Starting...\n", argv[0]);

    //'h_' prefix - CPU (host) memory space
    /*@unique<6>*/ float *h_CallResultCPU;
    /*@unique<7>*/ float *h_PutResultCPU;
    /*@unique<8>*/ float *h_CallResultGPU;
    /*@unique<9>*/ float *h_PutResultGPU;
    /*@unique<10>*/ float *h_StockPrice;
    /*@unique<11>*/ float *h_OptionStrike;
    /*@unique<12>*/ float *h_OptionYears;
    //'d_' prefix - GPU (device) memory space
    /*@unique<1>*/ float *d_CallResult;
    /*@unique<2>*/ float *d_PutResult;
    /*@unique<3>*/ float *d_StockPrice;
    /*@unique<4>*/ float *d_OptionStrike;
    /*@unique<5>*/ float *d_OptionYears;

    double delta, ref, sum_delta, sum_ref, max_delta, L1norm, gpuTime;

    StopWatchInterface *hTimer = NULL;
    int                 i;

    findCudaDevice(argc, (const char **)argv);

    sdkCreateTimer(&hTimer);

    printf("Initializing data...\n");
    printf("...allocating CPU memory for options.\n");
    h_CallResultCPU = (/*@unique<6>*/ float *)malloc(OPT_SZ);
    h_PutResultCPU  = (/*@unique<7>*/ float *)malloc(OPT_SZ);
    h_CallResultGPU = (/*@unique<8>*/ float *)malloc(OPT_SZ);
    h_PutResultGPU  = (/*@unique<9>*/ float *)malloc(OPT_SZ);
    h_StockPrice    = (/*@unique<10>*/ float *)malloc(OPT_SZ);
    h_OptionStrike  = (/*@unique<11>*/ float *)malloc(OPT_SZ);
    h_OptionYears   = (/*@unique<12>*/ float *)malloc(OPT_SZ);
    // Added: the sample does not check this
    if (h_CallResultCPU == NULL || h_PutResultCPU == NULL || h_CallResultGPU == NULL || h_PutResultGPU == NULL || h_StockPrice == NULL || h_OptionStrike == NULL || h_OptionYears == NULL) {
        exit(EXIT_FAILURE);
    }

    printf("...allocating GPU memory for options.\n");
    checkCudaErrors(cudaMalloc((void **)&d_CallResult, OPT_SZ));
    checkCudaErrors(cudaMalloc((void **)&d_PutResult, OPT_SZ));
    checkCudaErrors(cudaMalloc((void **)&d_StockPrice, OPT_SZ));
    checkCudaErrors(cudaMalloc((void **)&d_OptionStrike, OPT_SZ));
    checkCudaErrors(cudaMalloc((void **)&d_OptionYears, OPT_SZ));

    printf("...generating input data in CPU mem.\n");
    srand(5347);

    // Generate options set
    /*@
      loop_invariant 0 <= i && i <= 4000000;
      loop_invariant h_CallResultCPU != NULL && \pointer_length(h_CallResultCPU) == 4000000;
      loop_invariant (\forall* int k; 0 <= k && k < 4000000; Perm({:h_CallResultCPU[k]:}, write));
      loop_invariant h_PutResultCPU != NULL && \pointer_length(h_PutResultCPU) == 4000000;
      loop_invariant (\forall* int k; 0 <= k && k < 4000000; Perm({:h_PutResultCPU[k]:}, write));
      loop_invariant h_StockPrice != NULL && \pointer_length(h_StockPrice) == 4000000;
      loop_invariant (\forall* int k; 0 <= k && k < 4000000; Perm({:h_StockPrice[k]:}, write));
      loop_invariant h_OptionStrike != NULL && \pointer_length(h_OptionStrike) == 4000000;
      loop_invariant (\forall* int k; 0 <= k && k < 4000000; Perm({:h_OptionStrike[k]:}, write));
      loop_invariant h_OptionYears != NULL && \pointer_length(h_OptionYears) == 4000000;
      loop_invariant (\forall* int k; 0 <= k && k < 4000000; Perm({:h_OptionYears[k]:}, write));
      loop_invariant (\forall int k; 0 <= k && k < i; {:h_OptionStrike[k]:} > 0);
      loop_invariant (\forall int k; 0 <= k && k < i; {:h_OptionYears[k]:} > 0);
    @*/
    for (i = 0; i < OPT_N; i++) {
        h_CallResultCPU[i] = 0.0f;
        h_PutResultCPU[i]  = -1.0f;
        h_StockPrice[i]    = RandFloat(5.0f, 30.0f);
        h_OptionStrike[i]  = RandFloat(1.0f, 100.0f);
        h_OptionYears[i]   = RandFloat(0.25f, 10.0f);
    }

    printf("...copying input data to GPU mem.\n");
    // Copy options data to GPU memory for further processing
    checkCudaErrors(cudaMemcpy(d_StockPrice, h_StockPrice, OPT_SZ, cudaMemcpyHostToDevice));
    checkCudaErrors(cudaMemcpy(d_OptionStrike, h_OptionStrike, OPT_SZ, cudaMemcpyHostToDevice));
    checkCudaErrors(cudaMemcpy(d_OptionYears, h_OptionYears, OPT_SZ, cudaMemcpyHostToDevice));
    printf("Data init done.\n\n");

    printf("Executing Black-Scholes GPU kernel (%i iterations)...\n", NUM_ITERATIONS);
    checkCudaErrors(cudaDeviceSynchronize());
    sdkResetTimer(&hTimer);
    sdkStartTimer(&hTimer);

    /*@
      loop_invariant 0 <= i && i <= 512;
      loop_invariant d_CallResult != NULL && \pointer_length(d_CallResult) == 4000000;
      loop_invariant (\forall* int k; 0 <= k && k < 4000000; Perm({:d_CallResult[k]:}, write));
      loop_invariant d_PutResult != NULL && \pointer_length(d_PutResult) == 4000000;
      loop_invariant (\forall* int k; 0 <= k && k < 4000000; Perm({:d_PutResult[k]:}, write));
      loop_invariant d_StockPrice != NULL && \pointer_length(d_StockPrice) == 4000000;
      loop_invariant (\forall* int k; 0 <= k && k < 4000000; Perm({:d_StockPrice[k]:}, write));
      loop_invariant d_OptionStrike != NULL && \pointer_length(d_OptionStrike) == 4000000;
      loop_invariant (\forall* int k; 0 <= k && k < 4000000; Perm({:d_OptionStrike[k]:}, write));
      loop_invariant d_OptionYears != NULL && \pointer_length(d_OptionYears) == 4000000;
      loop_invariant (\forall* int k; 0 <= k && k < 4000000; Perm({:d_OptionYears[k]:}, write));
      loop_invariant (\forall int k; 0 <= k && k < 4000000; {:d_OptionStrike[k]:} > 0);
    @*/
    for (i = 0; i < NUM_ITERATIONS; i++) {
        BlackScholesGPU<<<DIV_UP((OPT_N / 2), 128), 128 /*480, 128*/>>>(d_CallResult,
                                                                        d_PutResult,
                                                                        d_StockPrice,
                                                                        d_OptionStrike,
                                                                        d_OptionYears,
                                                                        RISKFREE,
                                                                        VOLATILITY,
                                                                        OPT_N);
        getLastCudaError("BlackScholesGPU() execution failed\n");
    }

    checkCudaErrors(cudaDeviceSynchronize());
    sdkStopTimer(&hTimer);
    gpuTime = sdkGetTimerValue(&hTimer) / NUM_ITERATIONS;

    // Both call and put is calculated
    printf("Options count             : %i     \n", 2 * OPT_N);
    printf("BlackScholesGPU() time    : %f msec\n", gpuTime);
    printf("Effective memory bandwidth: %f GB/s\n", ((double)(5 * OPT_N * sizeof(float)) * 1E-9) / (gpuTime * 1E-3));
    printf("Gigaoptions per second    : %f     \n\n", ((double)(2 * OPT_N) * 1E-9) / (gpuTime * 1E-3));

    printf("BlackScholes, Throughput = %.4f GOptions/s, Time = %.5f s, Size = %u "
           "options, NumDevsUsed = %u, Workgroup = %u\n",
           (((double)(2.0 * OPT_N) * 1.0E-9) / (gpuTime * 1.0E-3)),
           gpuTime * 1e-3,
           (2 * OPT_N),
           1,
           128);

    printf("\nReading back GPU results...\n");
    // Read back GPU results to compare them to CPU results
    checkCudaErrors(cudaMemcpy(h_CallResultGPU, d_CallResult, OPT_SZ, cudaMemcpyDeviceToHost));
    checkCudaErrors(cudaMemcpy(h_PutResultGPU, d_PutResult, OPT_SZ, cudaMemcpyDeviceToHost));

    printf("Checking the results...\n");
    printf("...running CPU calculations.\n\n");
    // Calculate options values on CPU
    BlackScholesCPU(
        h_CallResultCPU, h_PutResultCPU, h_StockPrice, h_OptionStrike, h_OptionYears, RISKFREE, VOLATILITY, OPT_N);

    printf("Comparing the results...\n");
    // Calculate max absolute difference and L1 distance
    // between CPU and GPU results
    sum_delta = 0;
    sum_ref   = 0;
    max_delta = 0;

    /*@
      loop_invariant 0 <= i && i <= 4000000;
      loop_invariant h_CallResultCPU != NULL && \pointer_length(h_CallResultCPU) == 4000000;
      loop_invariant (\forall* int k; 0 <= k && k < 4000000; Perm({:h_CallResultCPU[k]:}, write));
      loop_invariant h_CallResultGPU != NULL && \pointer_length(h_CallResultGPU) == 4000000;
      loop_invariant (\forall* int k; 0 <= k && k < 4000000; Perm({:h_CallResultGPU[k]:}, write));
    @*/
    for (i = 0; i < OPT_N; i++) {
        ref   = h_CallResultCPU[i];
        delta = fabs(h_CallResultCPU[i] - h_CallResultGPU[i]);

        if (delta > max_delta) {
            max_delta = delta;
        }

        sum_delta += delta;
        sum_ref += fabs(ref);
    }

    L1norm = sum_delta / sum_ref;
    printf("L1 norm: %E\n", L1norm);
    printf("Max absolute error: %E\n\n", max_delta);

    printf("Shutting down...\n");
    printf("...releasing GPU memory.\n");
    checkCudaErrors(cudaFree(d_OptionYears));
    checkCudaErrors(cudaFree(d_OptionStrike));
    checkCudaErrors(cudaFree(d_StockPrice));
    checkCudaErrors(cudaFree(d_PutResult));
    checkCudaErrors(cudaFree(d_CallResult));

    printf("...releasing CPU memory.\n");
    free(h_OptionYears);
    free(h_OptionStrike);
    free(h_StockPrice);
    free(h_PutResultGPU);
    free(h_CallResultGPU);
    free(h_PutResultCPU);
    free(h_CallResultCPU);
    sdkDeleteTimer(&hTimer);
    printf("Shutdown done.\n");

    printf("\n[BlackScholes] - Test Summary\n");

    if (L1norm > 1e-6) {
        printf("Test failed!\n");
        exit(EXIT_FAILURE);
    }

    printf("\nNOTE: The CUDA Samples are not meant for performance measurements. "
           "Results may vary when GPU Boost is enabled.\n\n");
    printf("Test passed\n");
    exit(EXIT_SUCCESS);
}
