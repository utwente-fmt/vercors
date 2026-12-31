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

//:: cases CudaSamplesBinomialOptions
//:: tool silicon
//:: verdict Pass
// vercors-only: nvcc needs helper_cuda.h from cuda-samples/Common

/* From NVIDIA/cuda-samples, cpp/5_Domain_Specific/binomialOptions, with VerCors annotations: the whole program.
 *
 * Changes:
 * - errorVal is initialised. In the sample it is not set when the sum of the reference values is
 *   very small, and then the comparison at the end uses it.
 * - The references on the CPU (BlackScholesCall and binomialOptionsCPU) have a contract but no
 *   body.
 *
 * Verified: memory safety and race freedom of the kernel and the host, for the sizes of the
 * sample.
 *
 * Use --no-infer-heap-context-into-frame and --no-dead-code-check, which save time.
 */

#include <cooperative_groups.h>
#include <cuda_runtime.h>
#include <helper_cuda.h>
#include <helper_functions.h>
#include <math.h>
#include <stdio.h>
#include <stdlib.h>

namespace cg = cooperative_groups;

typedef float real;
#define NUM_STEPS 2048
#define MAX_OPTIONS 1024

// Preprocessed input option data
typedef struct
{
    real S;
    real X;
    real vDt;
    real puByDf;
    real pdByDf;
} __TOptionData;
static __constant__ __TOptionData d_OptionData[MAX_OPTIONS];
static __device__ real            d_CallValue[MAX_OPTIONS];

////////////////////////////////////////////////////////////////////////////////
// Overloaded shortcut functions for different precision modes
////////////////////////////////////////////////////////////////////////////////
__device__ inline float expiryCallValue(float S, float X, float vDt, int i)
{
    float d = S * __expf(vDt * (2.0f * i - NUM_STEPS)) - X;
    return (d > 0.0F) ? d : 0.0F;
}

////////////////////////////////////////////////////////////////////////////////
// GPU kernel
////////////////////////////////////////////////////////////////////////////////
#define THREADBLOCK_SIZE 128
#define ELEMS_PER_THREAD (NUM_STEPS / THREADBLOCK_SIZE)
#if NUM_STEPS % THREADBLOCK_SIZE
#error Bad constants
#endif

/*@
  extract_body
  kernel_dim 1;
  context blockDim.x == 128 && gridDim.x <= 1024;
  context Perm({:d_OptionData[blockIdx.x]:}.S, 1\256);
  context Perm({:d_OptionData[blockIdx.x]:}.X, 1\256);
  context Perm({:d_OptionData[blockIdx.x]:}.vDt, 1\256);
  context Perm({:d_OptionData[blockIdx.x]:}.puByDf, 1\256);
  context Perm({:d_OptionData[blockIdx.x]:}.pdByDf, 1\256);
  context threadIdx.x == 0 ==> Perm({:d_CallValue[blockIdx.x]:}, write);
  requires Perm({:call_exchange[threadIdx.x]:}, write);
  requires threadIdx.x == 0 ==> Perm(call_exchange[128], write);
@*/
__global__ void binomialOptionsKernel()
{
    // Handle to thread block group
    cg::thread_block cta = cg::this_thread_block();
    __shared__ real  call_exchange[THREADBLOCK_SIZE + 1];

    const int  tid    = threadIdx.x;
    const real S      = d_OptionData[blockIdx.x].S;
    const real X      = d_OptionData[blockIdx.x].X;
    const real vDt    = d_OptionData[blockIdx.x].vDt;
    const real puByDf = d_OptionData[blockIdx.x].puByDf;
    const real pdByDf = d_OptionData[blockIdx.x].pdByDf;

    real call[ELEMS_PER_THREAD + 1];
#pragma unroll
    /*@
      loop_invariant 0 <= i && i <= 16;
      loop_invariant call != NULL && \pointer_length(call) == 17;
      loop_invariant (\forall* int k; 0 <= k && k < 17; Perm({:call[k]:}, write));
      decreases 16 - i;
    @*/
    for (int i = 0; i < ELEMS_PER_THREAD; ++i)
        call[i] = expiryCallValue(S, X, vDt, tid * ELEMS_PER_THREAD + i);

    if (tid == 0)
        call_exchange[THREADBLOCK_SIZE] = expiryCallValue(S, X, vDt, NUM_STEPS);

    int final_it = max(0, tid * ELEMS_PER_THREAD - 1);

#pragma unroll 16
    /*@
      loop_invariant 0 <= i && i <= 2048;
      loop_invariant call != NULL && \pointer_length(call) == 17;
      loop_invariant (\forall* int k; 0 <= k && k < 17; Perm({:call[k]:}, write));
      loop_invariant Perm(call_exchange[tid], write);
      loop_invariant tid == 0 ==> Perm(call_exchange[128], write);
      decreases i;
    @*/
    for (int i = NUM_STEPS; i > 0; --i) {
        call_exchange[tid] = call[0];
        // every thread gets the element of the next thread
        /*@
          requires Perm({:call_exchange[threadIdx.x]:}, write);
          requires threadIdx.x == 0 ==> Perm(call_exchange[128], write);
          ensures Perm({:call_exchange[threadIdx.x + 1]:}, write);
          ensures threadIdx.x == 0 ==> Perm(call_exchange[0], write);
        @*/
        cg::sync(cta);
        call[ELEMS_PER_THREAD] = call_exchange[tid + 1];
        // and gives it back
        /*@
          requires Perm({:call_exchange[threadIdx.x + 1]:}, write);
          requires threadIdx.x == 0 ==> Perm(call_exchange[0], write);
          ensures Perm({:call_exchange[threadIdx.x]:}, write);
          ensures threadIdx.x == 0 ==> Perm(call_exchange[128], write);
        @*/
        cg::sync(cta);

        if (i > final_it) {
#pragma unroll
            /*@
              loop_invariant 0 <= j && j <= 16;
              loop_invariant call != NULL && \pointer_length(call) == 17;
              loop_invariant (\forall* int k; 0 <= k && k < 17; Perm({:call[k]:}, write));
              decreases 16 - j;
            @*/
            for (int j = 0; j < ELEMS_PER_THREAD; ++j)
                call[j] = puByDf * call[j + 1] + pdByDf * call[j];
        }
    }

    if (tid == 0) {
        d_CallValue[blockIdx.x] = call[0];
    }
}

// Input option data
typedef struct
{
    real S;
    real X;
    real T;
    real R;
    real V;
} TOptionData;

/*@
  requires optN == 1024;
  context callValue != NULL && \pointer_length(callValue) == 1024;
  context optionData != NULL && \pointer_length(optionData) == 1024;
  context (\forall* int k; 0 <= k && k < 1024; Perm({:callValue[k]:}, write));
  context (\forall* int k; 0 <= k && k < 1024; Perm({:optionData[k].S:}, write) ** Perm({:optionData[k].X:}, write) ** Perm({:optionData[k].T:}, write) ** Perm({:optionData[k].R:}, write) ** Perm({:optionData[k].V:}, write));
  context (\forall* int k; 0 <= k && k < 1024; Perm({:d_OptionData[k].S:}, write) ** Perm({:d_OptionData[k].X:}, write) ** Perm({:d_OptionData[k].vDt:}, write) ** Perm({:d_OptionData[k].puByDf:}, write) ** Perm({:d_OptionData[k].pdByDf:}, write));
  context (\forall* int k; 0 <= k && k < 1024; Perm({:d_CallValue[k]:}, write));
@*/
//@ exits \exit_status == 1;
void binomialOptionsGPU(/*@unique<3>*/ real *callValue, TOptionData *optionData, int optN)
{
    __TOptionData h_OptionData[MAX_OPTIONS];

    /*@
      loop_invariant 0 <= i && i <= 1024;
      loop_invariant (\forall* int k; 0 <= k && k < 1024; Perm({:optionData[k].S:}, write) ** Perm({:optionData[k].X:}, write) ** Perm({:optionData[k].T:}, write) ** Perm({:optionData[k].R:}, write) ** Perm({:optionData[k].V:}, write));
      loop_invariant (\forall* int k; 0 <= k && k < 1024; Perm({:h_OptionData[k].S:}, write) ** Perm({:h_OptionData[k].X:}, write) ** Perm({:h_OptionData[k].vDt:}, write) ** Perm({:h_OptionData[k].puByDf:}, write) ** Perm({:h_OptionData[k].pdByDf:}, write));
    @*/
    for (int i = 0; i < optN; i++) {
        const real T = optionData[i].T;
        const real R = optionData[i].R;
        const real V = optionData[i].V;

        const real dt  = T / (real)NUM_STEPS;
        const real vDt = V * sqrt(dt);
        const real rDt = R * dt;
        // Per-step interest and discount factors
        const real If = exp(rDt);
        const real Df = exp(-rDt);
        // Values and pseudoprobabilities of upward and downward moves
        const real u      = exp(vDt);
        const real d      = exp(-vDt);
        const real pu     = (If - d) / (u - d);
        const real pd     = (real)1.0 - pu;
        const real puByDf = pu * Df;
        const real pdByDf = pd * Df;

        h_OptionData[i].S      = (real)optionData[i].S;
        h_OptionData[i].X      = (real)optionData[i].X;
        h_OptionData[i].vDt    = (real)vDt;
        h_OptionData[i].puByDf = (real)puByDf;
        h_OptionData[i].pdByDf = (real)pdByDf;
    }

    checkCudaErrors(cudaMemcpyToSymbol(d_OptionData, h_OptionData, optN * sizeof(__TOptionData)));
    binomialOptionsKernel<<<optN, THREADBLOCK_SIZE>>>();
    getLastCudaError("binomialOptionsKernel() execution failed.\n");
    checkCudaErrors(cudaMemcpyFromSymbol(callValue, d_CallValue, optN * sizeof(real)));
}

real randData(real low, real high)
{
    real t = (real)rand() / (real)RAND_MAX;
    return ((real)1.0 - t) * low + t * high;
}

// The references on the CPU
//@ context Perm(callResult, write);
//@ context Perm(optionData.S, write) ** Perm(optionData.X, write) ** Perm(optionData.T, write) ** Perm(optionData.R, write) ** Perm(optionData.V, write);
void BlackScholesCall(/*@unique<3>*/ real &callResult, TOptionData optionData);
//@ context Perm(callResult, write);
//@ context Perm(optionData.S, write) ** Perm(optionData.X, write) ** Perm(optionData.T, write) ** Perm(optionData.R, write) ** Perm(optionData.V, write);
void binomialOptionsCPU(/*@unique<3>*/ real &callResult, TOptionData optionData);

//@ requires argc >= 1 && argv != NULL && \pointer_length(argv) == argc;
//@ requires (\forall* int i; 0 <= i && i < argc; Perm(argv[i], 1\2));
//@ exits \exit_status == 0 || \exit_status == 1;
int main(int argc, char **argv)
{
    printf("[%s] - Starting...\n", argv[0]);

    int devID = findCudaDevice(argc, (const char **)argv);


    TOptionData optionData[MAX_OPTIONS];
    /*@unique<3>*/ real callValueBS[MAX_OPTIONS];
    /*@unique<3>*/ real callValueGPU[MAX_OPTIONS];
    /*@unique<3>*/ real callValueCPU[MAX_OPTIONS];

    real sumDelta, sumRef, gpuTime, errorVal = 0;

    StopWatchInterface *hTimer = NULL;
    int                 i;

    sdkCreateTimer(&hTimer);

    printf("Generating input data...\n");
    // Generate options set
    srand(123);

    /*@
      loop_invariant 0 <= i && i <= 1024;
      loop_invariant (\forall* int k; 0 <= k && k < 1024; Perm({:optionData[k].S:}, write) ** Perm({:optionData[k].X:}, write) ** Perm({:optionData[k].T:}, write) ** Perm({:optionData[k].R:}, write) ** Perm({:optionData[k].V:}, write));
      loop_invariant (\forall* int k; 0 <= k && k < 1024; Perm({:callValueBS[k]:}, write));
    @*/
    for (i = 0; i < MAX_OPTIONS; i++) {
        optionData[i].S = randData(5.0f, 30.0f);
        optionData[i].X = randData(1.0f, 100.0f);
        optionData[i].T = randData(0.25f, 10.0f);
        optionData[i].R = 0.06f;
        optionData[i].V = 0.10f;
        BlackScholesCall(callValueBS[i], optionData[i]);
    }

    printf("Running GPU binomial tree...\n");
    checkCudaErrors(cudaDeviceSynchronize());
    sdkResetTimer(&hTimer);
    sdkStartTimer(&hTimer);

    binomialOptionsGPU(callValueGPU, optionData, MAX_OPTIONS);

    checkCudaErrors(cudaDeviceSynchronize());
    sdkStopTimer(&hTimer);
    gpuTime = sdkGetTimerValue(&hTimer);
    printf("Options count            : %i     \n", MAX_OPTIONS);
    printf("Time steps               : %i     \n", NUM_STEPS);
    printf("binomialOptionsGPU() time: %f msec\n", gpuTime);
    printf("Options per second       : %f     \n", MAX_OPTIONS / (gpuTime * 0.001));

    printf("Running CPU binomial tree...\n");

    /*@
      loop_invariant 0 <= i && i <= 1024;
      loop_invariant (\forall* int k; 0 <= k && k < 1024; Perm({:optionData[k].S:}, write) ** Perm({:optionData[k].X:}, write) ** Perm({:optionData[k].T:}, write) ** Perm({:optionData[k].R:}, write) ** Perm({:optionData[k].V:}, write));
      loop_invariant (\forall* int k; 0 <= k && k < 1024; Perm({:callValueCPU[k]:}, write));
    @*/
    for (i = 0; i < MAX_OPTIONS; i++) {
        binomialOptionsCPU(callValueCPU[i], optionData[i]);
    }

    printf("Comparing the results...\n");
    sumDelta = 0;
    sumRef   = 0;
    printf("GPU binomial vs. Black-Scholes\n");

    /*@
      loop_invariant 0 <= i && i <= 1024;
      loop_invariant (\forall* int k; 0 <= k && k < 1024; Perm({:callValueBS[k]:}, write));
      loop_invariant (\forall* int k; 0 <= k && k < 1024; Perm({:callValueGPU[k]:}, write));
    @*/
    for (i = 0; i < MAX_OPTIONS; i++) {
        sumDelta += fabs(callValueBS[i] - callValueGPU[i]);
        sumRef += fabs(callValueBS[i]);
    }

    if (sumRef > 1E-5) {
        printf("L1 norm: %E\n", (double)(sumDelta / sumRef));
    }
    else {
        printf("Avg. diff: %E\n", (double)(sumDelta / (real)MAX_OPTIONS));
    }

    printf("CPU binomial vs. Black-Scholes\n");
    sumDelta = 0;
    sumRef   = 0;

    /*@
      loop_invariant 0 <= i && i <= 1024;
      loop_invariant (\forall* int k; 0 <= k && k < 1024; Perm({:callValueBS[k]:}, write));
      loop_invariant (\forall* int k; 0 <= k && k < 1024; Perm({:callValueCPU[k]:}, write));
    @*/
    for (i = 0; i < MAX_OPTIONS; i++) {
        sumDelta += fabs(callValueBS[i] - callValueCPU[i]);
        sumRef += fabs(callValueBS[i]);
    }

    if (sumRef > 1E-5) {
        printf("L1 norm: %E\n", sumDelta / sumRef);
    }
    else {
        printf("Avg. diff: %E\n", (double)(sumDelta / (real)MAX_OPTIONS));
    }

    printf("CPU binomial vs. GPU binomial\n");
    sumDelta = 0;
    sumRef   = 0;

    /*@
      loop_invariant 0 <= i && i <= 1024;
      loop_invariant (\forall* int k; 0 <= k && k < 1024; Perm({:callValueGPU[k]:}, write));
      loop_invariant (\forall* int k; 0 <= k && k < 1024; Perm({:callValueCPU[k]:}, write));
    @*/
    for (i = 0; i < MAX_OPTIONS; i++) {
        sumDelta += fabs(callValueGPU[i] - callValueCPU[i]);
        sumRef += callValueCPU[i];
    }

    if (sumRef > 1E-5) {
        errorVal = sumDelta / sumRef;
        printf("L1 norm: %E\n", errorVal);
    }
    else {
        printf("Avg. diff: %E\n", (double)(sumDelta / (real)MAX_OPTIONS));
    }

    printf("Shutting down...\n");

    sdkDeleteTimer(&hTimer);

    printf("\nNOTE: The CUDA Samples are not meant for performance measurements. "
           "Results may vary when GPU Boost is enabled.\n\n");

    if (errorVal > 5e-4) {
        printf("Test failed!\n");
        exit(EXIT_FAILURE);
    }

    printf("Test passed\n");
    exit(EXIT_SUCCESS);
}
