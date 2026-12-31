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

//:: cases CudaSamplesQuasirandomGenerator
//:: tool silicon
//:: verdict Pass
// vercors-only: nvcc needs helper_cuda.h from cuda-samples/Common

/* From NVIDIA/cuda-samples, cpp/5_Domain_Specific/quasirandomGenerator, with VerCors annotations: the whole program.
 *
 * Changes:
 * - The table has one dimension instead of two, also in constant memory, where VerCors does not
 *   support more.
 * - (unsigned int)-1 is written as 0xFFFFFFFFU, since VerCors does not model that unsigned numbers
 *   wrap.
 * - The program stops when malloc fails, which the sample does not check.
 * - Functions that compute one number (MoroInvCNDgpu and the reference on the CPU) and the
 *   initialisation of the table have a contract but no body.
 *
 * Verified: memory safety and race freedom of both kernels and the host, for the sizes of the
 * sample. The values are not specified.
 *
 * Use --no-infer-heap-context-into-frame and --no-dead-code-check, which save time.
 */

#include <cuda_runtime.h>
#include <helper_cuda.h>
#include <helper_functions.h>
#include <math.h>
#include <stdio.h>
#include <stdlib.h>

#define QRNG_DIMENSIONS 3
#define QRNG_RESOLUTION 31
#define INT_SCALE       (1.0f / (float)0x80000001U)

// Fast integer multiplication
#define MUL(a, b) __umul24(a, b)

////////////////////////////////////////////////////////////////////////////////
// Niederreiter quasirandom number generation kernel
////////////////////////////////////////////////////////////////////////////////
static __constant__ unsigned int c_Table[QRNG_DIMENSIONS * QRNG_RESOLUTION];

/*@
  extract_body
  kernel_dim 2;
  context blockDim.x == 128 && blockDim.y == 3 && gridDim.x == 128 && gridDim.y == 1;
  context_everywhere N == 1048576;
  // integers have no bound in VerCors, so the numbers have to fit in 32 bits
  context_everywhere 0 <= seed && seed + N < 4294967296;
  context_everywhere d_Output != NULL && \pointer_length(d_Output) == 3145728;
  context (\forall* int k; 0 <= k && k < 64 && 0 <= threadIdx.x + blockIdx.x * 128 + 16384 * k + 1048576 * threadIdx.y && threadIdx.x + blockIdx.x * 128 + 16384 * k + 1048576 * threadIdx.y < 3145728; Perm({:d_Output[threadIdx.x + blockIdx.x * 128 + 16384 * k + 1048576 * threadIdx.y]:}, write));
  context (\forall* int k; 0 <= k && k < 93; Perm({:c_Table[k]:}, 1\49152));
  context (\forall int k; 0 <= k && k < 93; 0 <= {:c_Table[k]:} && c_Table[k] < 4294967296);
@*/
static __global__ void quasirandomGeneratorKernel(/*@unique<1>*/ float *d_Output, unsigned int seed, unsigned int N)
{
    unsigned int *dimBase = &c_Table[threadIdx.y * QRNG_RESOLUTION];
    unsigned int  tid     = MUL(blockDim.x, blockIdx.x) + threadIdx.x;
    unsigned int  threadN = MUL(blockDim.x, gridDim.x);

    /*@
      loop_invariant tid <= pos && (pos - tid) % 16384 == 0;
      loop_invariant (\forall* int k; 0 <= k && k < 64 && 0 <= threadIdx.x + blockIdx.x * 128 + 16384 * k + 1048576 * threadIdx.y && threadIdx.x + blockIdx.x * 128 + 16384 * k + 1048576 * threadIdx.y < 3145728; Perm({:d_Output[threadIdx.x + blockIdx.x * 128 + 16384 * k + 1048576 * threadIdx.y]:}, write));
      loop_invariant (\forall* int k; 0 <= k && k < 93; Perm({:c_Table[k]:}, 1\49152));
      loop_invariant (\forall int k; 0 <= k && k < 93; 0 <= {:c_Table[k]:} && c_Table[k] < 4294967296);
      decreases N + 16384 - pos;
    @*/
    for (unsigned int pos = tid; pos < N; pos += threadN) {
        unsigned int result = 0;
        unsigned int data   = seed + pos;

        /*@
          loop_invariant 0 <= bit && bit <= 31;
          loop_invariant 0 <= data && data < 4294967296 && 0 <= result && result < 4294967296;
          loop_invariant (\forall* int k; 0 <= k && k < 93; Perm({:c_Table[k]:}, 1\49152));
          loop_invariant (\forall int k; 0 <= k && k < 93; 0 <= {:c_Table[k]:} && c_Table[k] < 4294967296);
          decreases 31 - bit;
        @*/
        for (int bit = 0; bit < QRNG_RESOLUTION; bit++, data >>= 1)
            if (data & 1) {
                result ^= dimBase[bit];
            }

        d_Output[MUL(threadIdx.y, N) + pos] = (float)(result + 1) * INT_SCALE;
    }
}

// Moro's Inverse Cumulative Normal Distribution function approximation
//@ requires 0 <= x && x < 4294967296;
//@ decreases;
__device__ float MoroInvCNDgpu(unsigned int x);

////////////////////////////////////////////////////////////////////////////////
// Main kernel. Choose between transforming
// input sequence and uniform ascending (0, 1) sequence
////////////////////////////////////////////////////////////////////////////////
/*@
  extract_body
  kernel_dim 1;
  context blockDim.x == 128 && gridDim.x == 128;
  context_everywhere pathN == 3145728;
  context_everywhere d_Output != NULL && \pointer_length(d_Output) == 3145728;
  context_everywhere d_Input != NULL ==> \pointer_length(d_Input) == 3145728;
  context (\forall* int k; 0 <= k && k < 192; Perm({:d_Output[threadIdx.x + 128 * blockIdx.x + 16384 * k]:}, write));
  context (\forall* int k; d_Input != NULL && 0 <= k && k < 3145728; Perm({:d_Input[k]:}, 1\32768));
  requires (\forall int k; d_Input != NULL && 0 <= k && k < 3145728; 0 <= {:d_Input[k]:} && d_Input[k] < 4294967296);
@*/
static __global__ void inverseCNDKernel(/*@unique<1>*/ float *d_Output, /*@unique<2>*/ unsigned int *d_Input, unsigned int pathN)
{
    unsigned int distance = 0xFFFFFFFFU / (pathN + 1);
    unsigned int tid      = MUL(blockDim.x, blockIdx.x) + threadIdx.x;
    unsigned int threadN  = MUL(blockDim.x, gridDim.x);

    // Transform input number sequence if it's supplied
    if (d_Input) {
        //@ ghost int m = 0;
        /*@
          loop_invariant 0 <= m && m <= 192 && pos == tid + 16384 * m;
          loop_invariant (\forall* int k; 0 <= k && k < 192; Perm({:d_Output[threadIdx.x + 128 * blockIdx.x + 16384 * k]:}, write));
          loop_invariant (\forall* int k; d_Input != NULL && 0 <= k && k < 3145728; Perm({:d_Input[k]:}, 1\32768));
          loop_invariant (\forall int k; d_Input != NULL && 0 <= k && k < 3145728; 0 <= {:d_Input[k]:} && d_Input[k] < 4294967296);
          decreases 192 - m;
        @*/
        for (unsigned int pos = tid; pos < pathN; pos += threadN) {
            //@ assert perm(d_Output[threadIdx.x + 128 * blockIdx.x + 16384 * m]) == write;
            unsigned int d = d_Input[pos];
            d_Output[pos]  = (float)MoroInvCNDgpu(d);
            //@ ghost m = m + 1;
        }
    }
    // Else generate input uniformly placed samples on the fly
    // and write to destination
    else {
        //@ ghost int m = 0;
        /*@
          loop_invariant 0 <= m && m <= 192 && pos == tid + 16384 * m;
          loop_invariant (\forall* int k; 0 <= k && k < 192; Perm({:d_Output[threadIdx.x + 128 * blockIdx.x + 16384 * k]:}, write));
          decreases 192 - m;
        @*/
        for (unsigned int pos = tid; pos < pathN; pos += threadN) {
            //@ assert perm(d_Output[threadIdx.x + 128 * blockIdx.x + 16384 * m]) == write;
            unsigned int d = (pos + 1) * distance;
            d_Output[pos]  = (float)MoroInvCNDgpu(d);
            //@ ghost m = m + 1;
        }
    }
}

/*@
  context tableCPU != NULL && \pointer_length(tableCPU) == 93;
  context (\forall* int k; 0 <= k && k < 93; Perm({:tableCPU[k]:}, write));
  requires (\forall int k; 0 <= k && k < 93; 0 <= {:tableCPU[k]:} && tableCPU[k] < 4294967296);
  context (\forall* int k; 0 <= k && k < 93; Perm({:c_Table[k]:}, write));
  ensures (\forall int k; 0 <= k && k < 93; 0 <= {:c_Table[k]:} && c_Table[k] < 4294967296);
@*/
//@ exits \exit_status == 1;
void initTableGPU(unsigned int *tableCPU)
{
    checkCudaErrors(cudaMemcpyToSymbol(c_Table, tableCPU, QRNG_DIMENSIONS * QRNG_RESOLUTION * sizeof(unsigned int)));
}

// Host-side interface
/*@
  requires seed == 0 && N == 1048576;
  context d_Output != NULL && \pointer_length(d_Output) == 3145728;
  context (\forall* int k; 0 <= k && k < 3145728; Perm({:d_Output[k]:}, write));
  context (\forall* int k; 0 <= k && k < 93; Perm({:c_Table[k]:}, write));
  context (\forall int k; 0 <= k && k < 93; 0 <= {:c_Table[k]:} && c_Table[k] < 4294967296);
@*/
//@ exits \exit_status == 1;
void quasirandomGeneratorGPU(/*@ device @*/ /*@unique<1>*/ float *d_Output, unsigned int seed, unsigned int N)
{
    dim3 threads(128, QRNG_DIMENSIONS);
    quasirandomGeneratorKernel<<<128, threads>>>(d_Output, seed, N);
    getLastCudaError("quasirandomGeneratorKernel() execution failed.\n");
}

/*@
  requires d_Input == NULL && N == 3145728;
  context d_Output != NULL && \pointer_length(d_Output) == 3145728;
  context (\forall* int k; 0 <= k && k < 3145728; Perm({:d_Output[k]:}, write));
@*/
//@ exits \exit_status == 1;
void inverseCNDgpu(/*@ device @*/ /*@unique<1>*/ float *d_Output, /*@ device @*/ /*@unique<2>*/ unsigned int *d_Input, unsigned int N)
{
    inverseCNDKernel<<<128, 128>>>(d_Output, d_Input, N);
    getLastCudaError("inverseCNDKernel() execution failed.\n");
}

// The reference on the CPU
double getQuasirandomValue63(long i, int dim);
double MoroInvCNDcpu(unsigned int x);
/*@
  context table != NULL && \pointer_length(table) == 93;
  context (\forall* int k; 0 <= k && k < 93; Perm({:table[k]:}, write));
  ensures (\forall int k; 0 <= k && k < 93; 0 <= {:table[k]:} && table[k] < 4294967296);
@*/
void initQuasirandomGenerator(unsigned int *table);

#define N 1048576

//@ requires argc >= 1 && argv != NULL && \pointer_length(argv) == argc;
//@ requires (\forall* int i; 0 <= i && i < argc; Perm(argv[i], 1\2));
//@ exits \exit_status == 0 || \exit_status == 1;
int main(int argc, char **argv)
{
    // Start logs
    printf("%s Starting...\n\n", argv[0]);

    unsigned int tableCPU[QRNG_DIMENSIONS * QRNG_RESOLUTION];

    /*@unique<3>*/ float *h_OutputGPU;
    /*@unique<1>*/ float *d_Output;

    int    dim, pos;
    double delta, ref, sumDelta, sumRef, L1norm, gpuTime;

    StopWatchInterface *hTimer = NULL;

    sdkCreateTimer(&hTimer);

    printf("Allocating GPU memory...\n");
    checkCudaErrors(cudaMalloc((void **)&d_Output, QRNG_DIMENSIONS * N * sizeof(float)));

    printf("Allocating CPU memory...\n");
    h_OutputGPU = (/*@unique<3>*/ float *)malloc(QRNG_DIMENSIONS * N * sizeof(float));
    // Added: the sample does not check this
    if (h_OutputGPU == NULL) {
        exit(EXIT_FAILURE);
    }

    printf("Initializing QRNG tables...\n\n");
    initQuasirandomGenerator(tableCPU);

    initTableGPU(tableCPU);

    printf("Testing QRNG...\n\n");
    checkCudaErrors(cudaMemset(d_Output, 0, QRNG_DIMENSIONS * N * sizeof(float)));
    int numIterations = 20;

    /*@
      loop_invariant -1 <= i && i <= 20;
      loop_invariant d_Output != NULL && \pointer_length(d_Output) == 3145728;
      loop_invariant (\forall* int k; 0 <= k && k < 3145728; Perm({:d_Output[k]:}, write));
      loop_invariant (\forall* int k; 0 <= k && k < 93; Perm({:c_Table[k]:}, write));
      loop_invariant (\forall int k; 0 <= k && k < 93; 0 <= {:c_Table[k]:} && c_Table[k] < 4294967296);
    @*/
    for (int i = -1; i < numIterations; i++) {
        if (i == 0) {
            checkCudaErrors(cudaDeviceSynchronize());
            sdkResetTimer(&hTimer);
            sdkStartTimer(&hTimer);
        }

        quasirandomGeneratorGPU(d_Output, 0, N);
    }

    checkCudaErrors(cudaDeviceSynchronize());
    sdkStopTimer(&hTimer);
    gpuTime = sdkGetTimerValue(&hTimer) / (double)numIterations * 1e-3;
    printf("quasirandomGenerator, Throughput = %.4f GNumbers/s, Time = %.5f s, Size "
           "= %u Numbers, NumDevsUsed = %u, Workgroup = %u\n",
           (double)QRNG_DIMENSIONS * (double)N * 1.0E-9 / gpuTime,
           gpuTime,
           QRNG_DIMENSIONS * N,
           1,
           128 * QRNG_DIMENSIONS);

    printf("\nReading GPU results...\n");
    checkCudaErrors(cudaMemcpy(h_OutputGPU, d_Output, QRNG_DIMENSIONS * N * sizeof(float), cudaMemcpyDeviceToHost));

    printf("Comparing to the CPU results...\n\n");
    sumDelta = 0;
    sumRef   = 0;

    /*@
      loop_invariant 0 <= dim && dim <= 3;
      loop_invariant h_OutputGPU != NULL && \pointer_length(h_OutputGPU) == 3145728;
      loop_invariant (\forall* int k; 0 <= k && k < 3145728; Perm({:h_OutputGPU[k]:}, write));
    @*/
    for (dim = 0; dim < QRNG_DIMENSIONS; dim++) {
        /*@
          loop_invariant 0 <= pos && pos <= 1048576;
      loop_invariant h_OutputGPU != NULL && \pointer_length(h_OutputGPU) == 3145728;
      loop_invariant (\forall* int k; 0 <= k && k < 3145728; Perm({:h_OutputGPU[k]:}, write));
        @*/
        for (pos = 0; pos < N; pos++) {
            ref   = getQuasirandomValue63(pos, dim);
            delta = (double)h_OutputGPU[dim * N + pos] - ref;
            sumDelta += fabs(delta);
            sumRef += fabs(ref);
        }
    }

    printf("L1 norm: %E\n", sumDelta / sumRef);

    printf("\nTesting inverseCNDgpu()...\n\n");
    checkCudaErrors(cudaMemset(d_Output, 0, QRNG_DIMENSIONS * N * sizeof(float)));

    /*@
      loop_invariant -1 <= i && i <= 20;
      loop_invariant d_Output != NULL && \pointer_length(d_Output) == 3145728;
      loop_invariant (\forall* int k; 0 <= k && k < 3145728; Perm({:d_Output[k]:}, write));
      loop_invariant (\forall* int k; 0 <= k && k < 93; Perm({:c_Table[k]:}, write));
      loop_invariant (\forall int k; 0 <= k && k < 93; 0 <= {:c_Table[k]:} && c_Table[k] < 4294967296);
    @*/
    for (int i = -1; i < numIterations; i++) {
        if (i == 0) {
            checkCudaErrors(cudaDeviceSynchronize());
            sdkResetTimer(&hTimer);
            sdkStartTimer(&hTimer);
        }

        inverseCNDgpu(d_Output, NULL, QRNG_DIMENSIONS * N);
    }

    checkCudaErrors(cudaDeviceSynchronize());
    sdkStopTimer(&hTimer);
    gpuTime = sdkGetTimerValue(&hTimer) / (double)numIterations * 1e-3;
    printf("quasirandomGenerator-inverse, Throughput = %.4f GNumbers/s, Time = %.5f "
           "s, Size = %u Numbers, NumDevsUsed = %u, Workgroup = %u\n",
           (double)QRNG_DIMENSIONS * (double)N * 1E-9 / gpuTime,
           gpuTime,
           QRNG_DIMENSIONS * N,
           1,
           128);

    printf("Reading GPU results...\n");
    checkCudaErrors(cudaMemcpy(h_OutputGPU, d_Output, QRNG_DIMENSIONS * N * sizeof(float), cudaMemcpyDeviceToHost));

    printf("\nComparing to the CPU results...\n");
    sumDelta              = 0;
    sumRef                = 0;
    unsigned int distance = 0xFFFFFFFFU / (QRNG_DIMENSIONS * N + 1);

    /*@
      loop_invariant 0 <= pos && pos <= 3145728 && distance == 1365;
      loop_invariant h_OutputGPU != NULL && \pointer_length(h_OutputGPU) == 3145728;
      loop_invariant (\forall* int k; 0 <= k && k < 3145728; Perm({:h_OutputGPU[k]:}, write));
    @*/
    for (pos = 0; pos < QRNG_DIMENSIONS * N; pos++) {
        unsigned int d = (pos + 1) * distance;
        ref            = MoroInvCNDcpu(d);
        delta          = (double)h_OutputGPU[pos] - ref;
        sumDelta += fabs(delta);
        sumRef += fabs(ref);
    }

    L1norm = sumDelta / sumRef;
    printf("L1 norm: %E\n\n", L1norm);

    printf("Shutting down...\n");
    sdkDeleteTimer(&hTimer);
    free(h_OutputGPU);
    checkCudaErrors(cudaFree(d_Output));

    exit(L1norm < 1e-6 ? EXIT_SUCCESS : EXIT_FAILURE);
}
