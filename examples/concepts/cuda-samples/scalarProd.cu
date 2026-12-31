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

//:: cases CudaSamplesScalarProd
//:: tool silicon
//:: verdict Pass
// vercors-only: nvcc needs helper_cuda.h from cuda-samples/Common

/* From NVIDIA/cuda-samples, cpp/2_Concepts_and_Techniques/scalarProd, with VerCors annotations: the whole program.
 *
 * Changes:
 * - The sizes are macros instead of constants that are computed from each other.
 * - The program stops when malloc fails, which the sample does not check.
 *
 * Verified: memory safety and race freedom of the kernel, the host and the reference on the CPU,
 * for the sizes of the sample. What the kernel computes is not specified.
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

#define IMUL(a, b) __mul24(a, b)

///////////////////////////////////////////////////////////////////////////////
// Calculate scalar products of VectorN vectors of ElementN elements on GPU
// Parameters restrictions:
// 1) ElementN is strongly preferred to be a multiple of warp size to
//    meet alignment constraints of memory coalescing.
// 2) ACCUM_N must be a power of two.
///////////////////////////////////////////////////////////////////////////////
#define ACCUM_N 1024
/*@
  extract_body
  kernel_dim 1;
  context blockDim.x == 256 && gridDim.x == 128;
  context_everywhere vectorN == 256 && elementN == 4096;
  context_everywhere d_C != NULL && \pointer_length(d_C) == 256;
  context_everywhere d_A != NULL && \pointer_length(d_A) == 1048576;
  context_everywhere d_B != NULL && \pointer_length(d_B) == 1048576;
  context threadIdx.x == 0 ==> (\forall* int q; 0 <= q && q < 2; Perm({:d_C[blockIdx.x + 128 * q]:}, write));
  context (\forall* int q, int m; 0 <= q && q < 2 && 0 <= m && m < 16; Perm({:d_A[threadIdx.x + 256 * m + 4096 * blockIdx.x + 524288 * q]:}, 1\2));
  context (\forall* int q, int m; 0 <= q && q < 2 && 0 <= m && m < 16; Perm({:d_B[threadIdx.x + 256 * m + 4096 * blockIdx.x + 524288 * q]:}, 1\2));
  requires (\forall* int k; 0 <= k && k < 4; Perm({:accumResult[threadIdx.x + 256 * k]:}, write));
@*/
__global__ void scalarProdGPU(/*@unique<1>*/ float *d_C, /*@unique<2>*/ float *d_A, /*@unique<3>*/ float *d_B, int vectorN, int elementN)
{
    // Handle to thread block group
    cg::thread_block cta = cg::this_thread_block();
    // Accumulators cache
    __shared__ float accumResult[ACCUM_N];

    ////////////////////////////////////////////////////////////////////////////
    // Cycle through every pair of vectors,
    // taking into account that vector counts can be different
    // from total number of thread blocks
    ////////////////////////////////////////////////////////////////////////////
    /*@
      loop_invariant vec == blockIdx.x || vec == blockIdx.x + 128 || vec == blockIdx.x + 256;
      loop_invariant threadIdx.x == 0 ==> (\forall* int q; 0 <= q && q < 2; Perm({:d_C[blockIdx.x + 128 * q]:}, write));
      loop_invariant (\forall* int q, int m; 0 <= q && q < 2 && 0 <= m && m < 16; Perm({:d_A[threadIdx.x + 256 * m + 4096 * blockIdx.x + 524288 * q]:}, 1\2));
      loop_invariant (\forall* int q, int m; 0 <= q && q < 2 && 0 <= m && m < 16; Perm({:d_B[threadIdx.x + 256 * m + 4096 * blockIdx.x + 524288 * q]:}, 1\2));
      loop_invariant (\forall* int k; 0 <= k && k < 4; Perm({:accumResult[threadIdx.x + 256 * k]:}, write));
      decreases 512 - vec;
    @*/
    for (int vec = blockIdx.x; vec < vectorN; vec += gridDim.x) {
        int vectorBase = IMUL(elementN, vec);
        int vectorEnd  = vectorBase + elementN;

        ////////////////////////////////////////////////////////////////////////
        // Each accumulator cycles through vectors with
        // stride equal to number of total number of accumulators ACCUM_N
        // At this stage ACCUM_N is only preferred be a multiple of warp size
        // to meet memory coalescing alignment constraints.
        ////////////////////////////////////////////////////////////////////////
        /*@
          loop_invariant iAccum == threadIdx.x || iAccum == threadIdx.x + 256 || iAccum == threadIdx.x + 512 || iAccum == threadIdx.x + 768 || iAccum == threadIdx.x + 1024;
          loop_invariant threadIdx.x == 0 ==> (\forall* int q; 0 <= q && q < 2; Perm({:d_C[blockIdx.x + 128 * q]:}, write));
          loop_invariant (\forall* int q, int m; 0 <= q && q < 2 && 0 <= m && m < 16; Perm({:d_A[threadIdx.x + 256 * m + 4096 * blockIdx.x + 524288 * q]:}, 1\2));
          loop_invariant (\forall* int q, int m; 0 <= q && q < 2 && 0 <= m && m < 16; Perm({:d_B[threadIdx.x + 256 * m + 4096 * blockIdx.x + 524288 * q]:}, 1\2));
          loop_invariant (\forall* int k; 0 <= k && k < 4; Perm({:accumResult[threadIdx.x + 256 * k]:}, write));
          decreases 1280 - iAccum;
        @*/
        for (int iAccum = threadIdx.x; iAccum < ACCUM_N; iAccum += blockDim.x) {
            float sum = 0;

            /*@
              loop_invariant pos == vectorBase + iAccum || pos == vectorBase + iAccum + 1024 || pos == vectorBase + iAccum + 2048 || pos == vectorBase + iAccum + 3072 || pos == vectorBase + iAccum + 4096;
              loop_invariant threadIdx.x == 0 ==> (\forall* int q; 0 <= q && q < 2; Perm({:d_C[blockIdx.x + 128 * q]:}, write));
              loop_invariant (\forall* int q, int m; 0 <= q && q < 2 && 0 <= m && m < 16; Perm({:d_A[threadIdx.x + 256 * m + 4096 * blockIdx.x + 524288 * q]:}, 1\2));
              loop_invariant (\forall* int q, int m; 0 <= q && q < 2 && 0 <= m && m < 16; Perm({:d_B[threadIdx.x + 256 * m + 4096 * blockIdx.x + 524288 * q]:}, 1\2));
              decreases vectorEnd + 1024 - pos;
            @*/
            for (int pos = vectorBase + iAccum; pos < vectorEnd; pos += ACCUM_N)
                sum += d_A[pos] * d_B[pos];

            accumResult[iAccum] = sum;
        }

        ////////////////////////////////////////////////////////////////////////
        // Perform tree-like reduction of accumulators' results.
        // ACCUM_N has to be power of two at this stage
        ////////////////////////////////////////////////////////////////////////
        /*@
            loop_invariant stride == 512 || stride == 256 || stride == 128 || stride == 64 || stride == 32 || stride == 16 || stride == 8 || stride == 4 || stride == 2 || stride == 1 || stride == 0;
            loop_invariant (\forall* int k; 1 <= k && k < 4; Perm({:accumResult[threadIdx.x + 256 * k]:}, write));
            // with fewer elements than threads, a thread gives its element to the thread that adds it, and gets it back at the next barrier
            loop_invariant stride > 0 ==> (threadIdx.x < 2 * stride || threadIdx.x >= 4 * stride ==> Perm(accumResult[threadIdx.x], write));
            loop_invariant stride > 0 ==> (threadIdx.x < 2 * stride && 2 * stride < 256 ==> Perm(accumResult[threadIdx.x + 2 * stride], write));
            loop_invariant stride == 0 ==> (threadIdx.x != 1 ==> Perm(accumResult[threadIdx.x], write));
            loop_invariant stride == 0 ==> (threadIdx.x == 0 ==> Perm(accumResult[1], write));
            loop_invariant threadIdx.x == 0 ==> (\forall* int q; 0 <= q && q < 2; Perm({:d_C[blockIdx.x + 128 * q]:}, write));
            loop_invariant (\forall* int q, int m; 0 <= q && q < 2 && 0 <= m && m < 16; Perm({:d_A[threadIdx.x + 256 * m + 4096 * blockIdx.x + 524288 * q]:}, 1\2));
            loop_invariant (\forall* int q, int m; 0 <= q && q < 2 && 0 <= m && m < 16; Perm({:d_B[threadIdx.x + 256 * m + 4096 * blockIdx.x + 524288 * q]:}, 1\2));
            decreases stride;
        @*/
        for (int stride = ACCUM_N / 2; stride > 0; stride >>= 1) {
            /*@
              requires threadIdx.x < 2 * stride || threadIdx.x >= 4 * stride ==> Perm({:accumResult[threadIdx.x]:}, write);
              requires threadIdx.x < 2 * stride && 2 * stride < 256 ==> Perm({:accumResult[threadIdx.x + 2 * stride]:}, write);
              ensures threadIdx.x < stride || threadIdx.x >= 2 * stride ==> Perm({:accumResult[threadIdx.x]:}, write);
              ensures threadIdx.x < stride && stride < 256 ==> Perm({:accumResult[threadIdx.x + stride]:}, write);
            @*/
            cg::sync(cta);

            /*@
              loop_invariant iAccum == threadIdx.x || iAccum == threadIdx.x + 256 || iAccum == threadIdx.x + 512;
              loop_invariant (\forall* int k; 1 <= k && k < 4; Perm({:accumResult[threadIdx.x + 256 * k]:}, write));
              loop_invariant threadIdx.x < stride || threadIdx.x >= 2 * stride ==> Perm(accumResult[threadIdx.x], write);
              loop_invariant threadIdx.x < stride && stride < 256 ==> Perm(accumResult[threadIdx.x + stride], write);
              loop_invariant threadIdx.x == 0 ==> (\forall* int q; 0 <= q && q < 2; Perm({:d_C[blockIdx.x + 128 * q]:}, write));
              loop_invariant (\forall* int q, int m; 0 <= q && q < 2 && 0 <= m && m < 16; Perm({:d_A[threadIdx.x + 256 * m + 4096 * blockIdx.x + 524288 * q]:}, 1\2));
              loop_invariant (\forall* int q, int m; 0 <= q && q < 2 && 0 <= m && m < 16; Perm({:d_B[threadIdx.x + 256 * m + 4096 * blockIdx.x + 524288 * q]:}, 1\2));
              decreases 768 - iAccum;
            @*/
            for (int iAccum = threadIdx.x; iAccum < stride; iAccum += blockDim.x)
                accumResult[iAccum] += accumResult[stride + iAccum];
        }

        /*@
          requires threadIdx.x != 1 ==> Perm({:accumResult[threadIdx.x]:}, write);
          requires threadIdx.x == 0 ==> Perm(accumResult[1], write);
          ensures Perm({:accumResult[threadIdx.x]:}, write);
        @*/
        cg::sync(cta);

        if (threadIdx.x == 0)
            d_C[vec] = accumResult[0];
    }
}

#define VECTOR_N 256
#define ELEMENT_N 4096
#define DATA_N (VECTOR_N * ELEMENT_N)
#define DATA_SZ (DATA_N * sizeof(float))
#define RESULT_SZ (VECTOR_N * sizeof(float))

float RandFloat(float low, float high)
{
    float t = (float)rand() / (float)RAND_MAX;
    return (1.0f - t) * low + t * high;
}

// Calculate scalar products of VectorN vectors of ElementN elements on CPU.
// Straight accumulation in double precision.
/*@
  context vectorN == 256 && elementN == 4096;
  context h_C != NULL && \pointer_length(h_C) == 256;
  context h_A != NULL && \pointer_length(h_A) == 1048576;
  context h_B != NULL && \pointer_length(h_B) == 1048576;
  context (\forall* int k; 0 <= k && k < 256; Perm({:h_C[k]:}, write));
  context (\forall* int k; 0 <= k && k < 1048576; Perm({:h_A[k]:}, 1\2));
  context (\forall* int k; 0 <= k && k < 1048576; Perm({:h_B[k]:}, 1\2));
@*/
void scalarProdCPU(/*@unique<6>*/ float *h_C, /*@unique<4>*/ float *h_A, /*@unique<5>*/ float *h_B, int vectorN, int elementN)
{
    /*@
      loop_invariant 0 <= vec && vec <= 256;
      loop_invariant (\forall* int k; 0 <= k && k < 256; Perm({:h_C[k]:}, write));
      loop_invariant (\forall* int k; 0 <= k && k < 1048576; Perm({:h_A[k]:}, 1\2));
      loop_invariant (\forall* int k; 0 <= k && k < 1048576; Perm({:h_B[k]:}, 1\2));
    @*/
    for (int vec = 0; vec < vectorN; vec++) {
        int vectorBase = elementN * vec;
        int vectorEnd  = vectorBase + elementN;

        double sum = 0;

        /*@
          loop_invariant vectorBase <= pos && pos <= vectorEnd;
          loop_invariant (\forall* int k; 0 <= k && k < 1048576; Perm({:h_A[k]:}, 1\2));
          loop_invariant (\forall* int k; 0 <= k && k < 1048576; Perm({:h_B[k]:}, 1\2));
        @*/
        for (int pos = vectorBase; pos < vectorEnd; pos++)
            sum += h_A[pos] * h_B[pos];

        h_C[vec] = (float)sum;
    }
}

//@ requires argc >= 1 && argv != NULL && \pointer_length(argv) == argc;
//@ requires (\forall* int i; 0 <= i && i < argc; Perm(argv[i], 1\2));
//@ exits \exit_status == 0 || \exit_status == 1;
int main(int argc, char **argv)
{
    /*@unique<4>*/ float *h_A;
    /*@unique<5>*/ float *h_B;
    /*@unique<6>*/ float *h_C_CPU;
    /*@unique<7>*/ float *h_C_GPU;
    /*@unique<2>*/ float *d_A;
    /*@unique<3>*/ float *d_B;
    /*@unique<1>*/ float *d_C;
    double              delta, ref, sum_delta, sum_ref, L1norm;
    StopWatchInterface *hTimer = NULL;
    int                 i;

    printf("%s Starting...\n\n", argv[0]);

    // use command-line specified CUDA device, otherwise use device with highest
    // Gflops/s
    findCudaDevice(argc, (const char **)argv);

    sdkCreateTimer(&hTimer);

    printf("Initializing data...\n");
    printf("...allocating CPU memory.\n");
    h_A     = (/*@unique<4>*/ float *)malloc(DATA_SZ);
    h_B     = (/*@unique<5>*/ float *)malloc(DATA_SZ);
    h_C_CPU = (/*@unique<6>*/ float *)malloc(RESULT_SZ);
    h_C_GPU = (/*@unique<7>*/ float *)malloc(RESULT_SZ);
    // Added: the sample does not check this
    if (h_A == NULL || h_B == NULL || h_C_CPU == NULL || h_C_GPU == NULL) {
        exit(EXIT_FAILURE);
    }

    printf("...allocating GPU memory.\n");
    checkCudaErrors(cudaMalloc((void **)&d_A, DATA_SZ));
    checkCudaErrors(cudaMalloc((void **)&d_B, DATA_SZ));
    checkCudaErrors(cudaMalloc((void **)&d_C, RESULT_SZ));

    printf("...generating input data in CPU mem.\n");
    srand(123);

    // Generating input data on CPU
    /*@
      loop_invariant 0 <= i && i <= 1048576;
      loop_invariant h_A != NULL && \pointer_length(h_A) == 1048576;
      loop_invariant (\forall* int k; 0 <= k && k < 1048576; Perm({:h_A[k]:}, write));
      loop_invariant h_B != NULL && \pointer_length(h_B) == 1048576;
      loop_invariant (\forall* int k; 0 <= k && k < 1048576; Perm({:h_B[k]:}, write));
    @*/
    for (i = 0; i < DATA_N; i++) {
        h_A[i] = RandFloat(0.0f, 1.0f);
        h_B[i] = RandFloat(0.0f, 1.0f);
    }

    printf("...copying input data to GPU mem.\n");
    // Copy options data to GPU memory for further processing
    checkCudaErrors(cudaMemcpy(d_A, h_A, DATA_SZ, cudaMemcpyHostToDevice));
    checkCudaErrors(cudaMemcpy(d_B, h_B, DATA_SZ, cudaMemcpyHostToDevice));
    printf("Data init done.\n");

    printf("Executing GPU kernel...\n");
    checkCudaErrors(cudaDeviceSynchronize());
    sdkResetTimer(&hTimer);
    sdkStartTimer(&hTimer);
    scalarProdGPU<<<128, 256>>>(d_C, d_A, d_B, VECTOR_N, ELEMENT_N);
    getLastCudaError("scalarProdGPU() execution failed\n");
    checkCudaErrors(cudaDeviceSynchronize());
    sdkStopTimer(&hTimer);
    printf("GPU time: %f msecs.\n", sdkGetTimerValue(&hTimer));

    printf("Reading back GPU result...\n");
    // Read back GPU results to compare them to CPU results
    checkCudaErrors(cudaMemcpy(h_C_GPU, d_C, RESULT_SZ, cudaMemcpyDeviceToHost));

    printf("Checking GPU results...\n");
    printf("..running CPU scalar product calculation\n");
    scalarProdCPU(h_C_CPU, h_A, h_B, VECTOR_N, ELEMENT_N);

    printf("...comparing the results\n");
    // Calculate max absolute difference and L1 distance
    // between CPU and GPU results
    sum_delta = 0;
    sum_ref   = 0;

    /*@
      loop_invariant 0 <= i && i <= 256;
      loop_invariant h_C_GPU != NULL && \pointer_length(h_C_GPU) == 256;
      loop_invariant (\forall* int k; 0 <= k && k < 256; Perm({:h_C_GPU[k]:}, write));
      loop_invariant h_C_CPU != NULL && \pointer_length(h_C_CPU) == 256;
      loop_invariant (\forall* int k; 0 <= k && k < 256; Perm({:h_C_CPU[k]:}, write));
    @*/
    for (i = 0; i < VECTOR_N; i++) {
        delta = fabs(h_C_GPU[i] - h_C_CPU[i]);
        ref   = h_C_CPU[i];
        sum_delta += delta;
        sum_ref += ref;
    }

    L1norm = sum_delta / sum_ref;

    printf("Shutting down...\n");
    checkCudaErrors(cudaFree(d_C));
    checkCudaErrors(cudaFree(d_B));
    checkCudaErrors(cudaFree(d_A));
    free(h_C_GPU);
    free(h_C_CPU);
    free(h_B);
    free(h_A);
    sdkDeleteTimer(&hTimer);

    printf("L1 error: %E\n", L1norm);
    printf((L1norm < 1e-6) ? "Test passed\n" : "Test failed!\n");
    exit(L1norm < 1e-6 ? EXIT_SUCCESS : EXIT_FAILURE);
}
