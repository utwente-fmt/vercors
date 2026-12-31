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

/*
 * Portions Copyright (c) 2009 Mike Giles, Oxford University.  All rights
 * reserved.
 * Portions Copyright (c) 2008 Frances Y. Kuo and Stephen Joe.  All rights
 * reserved.
 *
 * Sobol Quasi-random Number Generator example
 *
 * Based on CUDA code submitted by Mike Giles, Oxford University, United Kingdom
 * http://people.maths.ox.ac.uk/~gilesm/
 *
 * and C code developed by Stephen Joe, University of Waikato, New Zealand
 * and Frances Kuo, University of New South Wales, Australia
 * http://web.maths.unsw.edu.au/~fkuo/sobol/
 *
 * For theoretical background see:
 *
 * P. Bratley and B.L. Fox.
 * Implementing Sobol's quasirandom sequence generator
 * http://portal.acm.org/citation.cfm?id=42288
 * ACM Trans. on Math. Software, 14(1):88-100, 1988
 *
 * S. Joe and F. Kuo.
 * Remark on algorithm 659: implementing Sobol's quasirandom sequence generator.
 * http://portal.acm.org/citation.cfm?id=641879
 * ACM Trans. on Math. Software, 29(1):49-57, 2003
 *
 */

//:: cases CudaSamplesSobolQRNG
//:: tool silicon
//:: verdict Pass
// vercors-only: a function without body

/* From NVIDIA/cuda-samples, cpp/5_Domain_Specific/SobolQRNG, with VerCors annotations: the whole program.
 *
 * The main part: the kernel, the function sobolGPU, the reference on the CPU and the main program,
 * for the default of 100000 vectors and 100 dimensions.
 *
 * Changes:
 * - The options of the command line are left out.
 * - malloc and free instead of new and delete, checks instead of exceptions, and printf instead of
 *   std::cout. (The sample frees arrays from new[] with delete, which should be delete[].)
 * - initSobolDirectionVectors, which computes the direction numbers from a table, has a contract
 *   but no body here. It is verified in SobolQRNG_directions.cu.
 * - The reference on the CPU computes the pointer v from the index of the dimension, because
 *   VerCors does not allow a pointer to the end of an array.
 * - The host checks that the norm of the reference is not 0 before it divides by it, and stops if it is.
 *
 * Assumed: the GPU has at most 25 multiprocessors, so that there is one block per dimension.
 * SobolQRNG_kernel.cu has the kernel for 16 blocks per dimension.
 *
 * Verified: memory safety and race freedom. The values are not specified.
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
#include <string.h>
#include <strings.h>

namespace cg = cooperative_groups;

#define L1ERROR_TOLERANCE (1e-6)
#define n_directions 32

#define k_2powneg32 2.3283064E-10F

/*@
  extract_body
  kernel_dim 2;
  context blockDim.x == 64 && blockDim.y == 1 && gridDim.x == 1 && gridDim.y == 100;
  context_everywhere n_vectors == 100000 && n_dimensions == 100;
  context_everywhere d_directions != NULL && \pointer_length(d_directions) == 3200;
  context_everywhere d_output != NULL && \pointer_length(d_output) == 10000000;
  context (\forall* int k; 0 <= k && k < 3200; Perm({:d_directions[k]:}, 1\12800));
  // integers have no bound in VerCors, so that these fit in 32 bits is a condition
  requires (\forall int k; 0 <= k && k < 3200; 0 <= {:d_directions[k]:} && d_directions[k] < 4294967296);
  context (\forall* int k; 0 <= k && k < 1563 && threadIdx.x + 64 * k < 100000; Perm({:d_output[threadIdx.x + 64 * k + 100000 * blockIdx.y]:}, write));
  requires threadIdx.x < 32 ==> Perm({:v[threadIdx.x]:}, write);
@*/
__global__ void sobolGPU_kernel(unsigned n_vectors, unsigned n_dimensions, /*@unique<1>*/ unsigned *d_directions, /*@unique<2>*/ float *d_output)
{
    // Handle to thread block group
    cg::thread_block        cta = cg::this_thread_block();
    __shared__ unsigned int v[n_directions];

    // Offset into the correct dimension as specified by the
    // block y coordinate
    d_directions = d_directions + n_directions * blockIdx.y;
    d_output     = d_output + n_vectors * blockIdx.y;

    // Copy the direction numbers for this dimension into shared
    // memory - there are only 32 direction numbers so only the
    // first 32 (n_directions) threads need participate.
    if (threadIdx.x < n_directions) {
        v[threadIdx.x] = d_directions[threadIdx.x];
    }

    /*@
      requires threadIdx.x < 32 ==> Perm({:v[threadIdx.x]:}, write);
      requires threadIdx.x < 32 ==> 0 <= {:v[threadIdx.x]:} && v[threadIdx.x] < 4294967296;
      ensures (\forall* int k; 0 <= k && k < 32; Perm({:v[k]:}, 1\64));
      ensures (\forall int k; 0 <= k && k < 32; 0 <= {:v[k]:} && v[k] < 4294967296);
    @*/
    cg::sync(cta);

    // Set initial index (i.e. which vector this thread is
    // computing first) and stride (i.e. step to the next vector
    // for this thread)
    int i0     = threadIdx.x + blockIdx.x * blockDim.x;
    int stride = gridDim.x * blockDim.x;

    // Get the gray code of the index
    // c.f. Numerical Recipes in C, chapter 20
    // http://www.nrbook.com/a/bookcpdf/c20-2.pdf
    unsigned int g = i0 ^ (i0 >> 1);
    //@ assert 0 <= g && g < 4294967296;

    // Initialisation for first point x[i0]
    // In the Bratley and Fox paper this is equation (*), where
    // we are computing the value for x[n] without knowing the
    // value of x[n-1].
    unsigned int X = 0;
    unsigned int mask;

    /*@
      loop_invariant 0 <= k && k <= 6 && stride == 64;
      loop_invariant 0 <= X && X < 4294967296 && 0 <= g && g < 4294967296;
      loop_invariant (\forall* int k; 0 <= k && k < 32; Perm({:v[k]:}, 1\64));
      loop_invariant (\forall int k; 0 <= k && k < 32; 0 <= {:v[k]:} && v[k] < 4294967296);
      decreases 6 - k;
    @*/
    for (unsigned int k = 0; k < __ffs(stride) - 1; k++) {
        // We want X ^= g_k * v[k], where g_k is one or zero.
        // We do this by setting a mask with all bits equal to
        // g_k. In reality we keep shifting g so that g_k is the
        // LSB of g. This way we avoid multiplication.
        mask = -(g & 1);
        X ^= mask & v[k];
        g = g >> 1;
    }

    if (i0 < n_vectors) {
        d_output[i0] = (float)X * k_2powneg32;
    }

    // Now do rest of points, using the stride
    // Here we want to generate x[i] from x[i-stride] where we
    // don't have any of the x in between, therefore we have to
    // revisit the equation (**), this is easiest with an example
    // so assume stride is 16.
    // From x[n] to x[n+16] there will be:
    //   8 changes in the first bit
    //   4 changes in the second bit
    //   2 changes in the third bit
    //   1 change in the fourth
    //   1 change in one of the remaining bits
    //
    // What this means is that in the equation:
    //   x[n+1] = x[n] ^ v[p]
    //   x[n+2] = x[n+1] ^ v[q] = x[n] ^ v[p] ^ v[q]
    //   ...
    // We will apply xor with v[1] eight times, v[2] four times,
    // v[3] twice, v[4] once and one other direction number once.
    // Since two xors cancel out, we can skip even applications
    // and just apply xor with v[4] (i.e. log2(16)) and with
    // the current applicable direction number.
    // Note that all these indices count from 1, so we need to
    // subtract 1 from them all to account for C arrays counting
    // from zero.
    unsigned int v_log2stridem1 = v[__ffs(stride) - 2];
    unsigned int v_stridemask   = stride - 1;
    //@ ghost int m = 0;

    /*@
      loop_invariant 0 <= m && i == i0 + 64 * (m + 1) && stride == 64 && v_stridemask == 63;
      loop_invariant 0 <= X && X < 4294967296 && 0 <= v_log2stridem1 && v_log2stridem1 < 4294967296;
      loop_invariant (\forall* int k; 0 <= k && k < 32; Perm({:v[k]:}, 1\64));
      loop_invariant (\forall int k; 0 <= k && k < 32; 0 <= {:v[k]:} && v[k] < 4294967296);
      loop_invariant (\forall* int k; 0 <= k && k < 1563 && i0 + 64 * k < 100000; Perm({:d_output[i0 + 64 * k]:}, write));
      decreases 100128 - i;
    @*/
    for (unsigned int i = i0 + stride; i < n_vectors; i += stride) {
        // x[i] = x[i-stride] ^ v[b] ^ v[c]
        //  where b is log2(stride) minus 1 for C array indexing
        //  where c is the index of the rightmost zero bit in i,
        //  not including the bottom log2(stride) bits, minus 1
        //  for C array indexing
        // In the Bratley and Fox paper this is equation (**)
        //@ assert perm(d_output[i0 + 64 * (m + 1)]) == write;
        //@ assert 0 <= m + 1 && m + 1 < 1563;
        //@ assert {:d_output[i0 + 64 * (m + 1)]:} == d_output[i];
        X ^= v_log2stridem1 ^ v[__ffs(~((i - stride) | v_stridemask)) - 1];
        //@ assert perm(d_output[i]) == write;
        d_output[i] = (float)X * k_2powneg32;
        //@ ghost m = m + 1;
    }
}

/*@
  context n_vectors == 100000 && n_dimensions == 100;
  context d_directions != NULL && \pointer_length(d_directions) == 3200;
  context (\forall* int k; 0 <= k && k < 3200; Perm({:d_directions[k]:}, 1\2));
  context d_output != NULL && \pointer_length(d_output) == 10000000;
  context (\forall* int k; 0 <= k && k < 10000000; Perm({:d_output[k]:}, write));
  requires (\forall int k; 0 <= k && k < 3200; 0 <= {:d_directions[k]:} && d_directions[k] < 4294967296);
@*/
//@ exits \exit_status == 1;
extern "C" void sobolGPU(int n_vectors, int n_dimensions, /*@ device @*/ /*@unique<1>*/ unsigned int *d_directions, /*@ device @*/ /*@unique<2>*/ float *d_output)
{
    const int threadsperblock = 64;

    // Set up the execution configuration
    dim3 dimGrid;
    dim3 dimBlock;

    int            device;
    cudaDeviceProp prop;
    checkCudaErrors(cudaGetDevice(&device));
    checkCudaErrors(cudaGetDeviceProperties(&prop, device));

    //@ assume prop.multiProcessorCount <= 25; // so there is one block per dimension

    // This implementation of the generator outputs all the draws for
    // one dimension in a contiguous region of memory, followed by the
    // next dimension and so on.
    // Therefore all threads within a block will be processing different
    // vectors from the same dimension. As a result we want the total
    // number of blocks to be a multiple of the number of dimensions.
    dimGrid.y = n_dimensions;

    // If the number of dimensions is large then we will set the number
    // of blocks to equal the number of dimensions (i.e. dimGrid.x = 1)
    // but if the number of dimensions is small (e.g. less than four per
    // multiprocessor) then we'll partition the vectors across blocks
    // (as well as threads).
    if (n_dimensions < (4 * prop.multiProcessorCount)) {
        dimGrid.x = 4 * prop.multiProcessorCount;
    }
    else {
        dimGrid.x = 1;
    }

    // Cap the dimGrid.x if the number of vectors is small
    if (dimGrid.x > (unsigned int)(n_vectors / threadsperblock)) {
        dimGrid.x = (n_vectors + threadsperblock - 1) / threadsperblock;
    }

    // Round up to a power of two, required for the algorithm so that
    // stride is a power of two.
    unsigned int targetDimGridX = dimGrid.x;

    /*@
      loop_invariant Perm(dimGrid.x, write) ** dimGrid.x == 1;
    @*/
    for (dimGrid.x = 1; dimGrid.x < targetDimGridX; dimGrid.x *= 2)
        ;

    // Fix the number of threads
    dimBlock.x = threadsperblock;

    // Execute GPU kernel
    sobolGPU_kernel<<<dimGrid, dimBlock>>>(n_vectors, n_dimensions, d_directions, d_output);
}

// Create the direction numbers, based on the primitive polynomials. Only the contract: see SobolQRNG_directions.cu.
/*@
  requires n_dimensions == 100;
  context directions != NULL && \pointer_length(directions) == 3200;
  context (\forall* int k; 0 <= k && k < 3200; Perm({:directions[k]:}, write));
  ensures (\forall int k; 0 <= k && k < 3200; 0 <= {:directions[k]:} && directions[k] < 4294967296);
@*/
void initSobolDirectionVectors(int n_dimensions, /*@unique<3>*/ unsigned int *directions);

// Reference model for generating Sobol numbers on the host
/*@
  context n_vectors == 100000 && n_dimensions == 100;
  context directions != NULL && \pointer_length(directions) == 3200;
  context (\forall* int k; 0 <= k && k < 3200; Perm({:directions[k]:}, 1\2));
  context output != NULL && \pointer_length(output) == 10000000;
  context (\forall* int k; 0 <= k && k < 10000000; Perm({:output[k]:}, write));
  requires (\forall int k; 0 <= k && k < 3200; 0 <= {:directions[k]:} && directions[k] < 4294967296);
@*/
void sobolCPU(int n_vectors, int n_dimensions, /*@unique<3>*/ unsigned int *directions, /*@unique<4>*/ float *output)
{
    /*@
      loop_invariant 0 <= d && d <= 100;
      loop_invariant (\forall* int k; 0 <= k && k < 3200; Perm({:directions[k]:}, 1\2));
      loop_invariant (\forall* int k; 0 <= k && k < 10000000; Perm({:output[k]:}, write));
      loop_invariant (\forall int k; 0 <= k && k < 3200; 0 <= {:directions[k]:} && directions[k] < 4294967296);
    @*/
    for (int d = 0; d < n_dimensions; d++) {
        /*@unique<3>*/ unsigned int *v = directions + n_directions * d;
        unsigned int X = 0;
        // x[0] is zero (in all dimensions)
        output[n_vectors * d] = 0.0;

        /*@
          loop_invariant 1 <= i && i <= 100000 && 0 <= X && X < 4294967296;
          loop_invariant (\forall* int k; 0 <= k && k < 3200; Perm({:directions[k]:}, 1\2));
          loop_invariant (\forall* int k; 0 <= k && k < 10000000; Perm({:output[k]:}, write));
          loop_invariant (\forall int k; 0 <= k && k < 3200; 0 <= {:directions[k]:} && directions[k] < 4294967296);
        @*/
        for (int i = 1; i < n_vectors; i++) {
            // x[i] = x[i-1] ^ v[c]
            //  where c is the index of the rightmost zero bit in i
            //  minus 1 (since C arrays count from zero)
            // In the Bratley and Fox paper this is equation (**)
            //@ assert {:directions[32 * d + ffs(~(i - 1)) - 1]:} == v[ffs(~(i - 1)) - 1];
            X ^= v[ffs(~(i - 1)) - 1];
            output[i + n_vectors * d] = (float)X * k_2powneg32;
        }
    }
}

//@ requires argc >= 1 && argv != NULL && \pointer_length(argv) == argc;
//@ requires (\forall* int i; 0 <= i && i < argc; Perm(argv[i], 1\2));
//@ exits \exit_status == 0 || \exit_status == 1;
int main(int argc, char *argv[])
{
    // We will generate n_vectors vectors of n_dimensions numbers
    int n_vectors    = 100000;
    int n_dimensions = 100;

    // Use command-line specified CUDA device, otherwise use device with highest
    // Gflops/s
    findCudaDevice(argc, (const char **)argv);

    // Create a timer to measure performance
    StopWatchInterface *hTimer = NULL;
    double              time;
    sdkCreateTimer(&hTimer);

    // Allocate memory for the arrays
    printf("Allocating CPU memory...\n");
    /*@unique<3>*/ unsigned int *h_directions = 0;
    /*@unique<4>*/ float *h_outputCPU  = 0;
    /*@unique<5>*/ float *h_outputGPU  = 0;

    h_directions = (/*@unique<3>*/ unsigned int *)malloc(n_dimensions * n_directions * sizeof(unsigned int));
    h_outputCPU  = (/*@unique<4>*/ float *)malloc(n_vectors * n_dimensions * sizeof(float));
    h_outputGPU  = (/*@unique<5>*/ float *)malloc(n_vectors * n_dimensions * sizeof(float));
    if (h_directions == NULL || h_outputCPU == NULL || h_outputGPU == NULL) {
        exit(EXIT_FAILURE);
    }

    /*@unique<1>*/ unsigned int *d_directions;
    /*@unique<2>*/ float *d_output;

    checkCudaErrors(cudaMalloc((void **)&d_directions, n_dimensions * n_directions * sizeof(unsigned int)));
    checkCudaErrors(cudaMalloc((void **)&d_output, n_vectors * n_dimensions * sizeof(float)));

    // Initialize the direction numbers (done on the host)
    printf("Initializing direction numbers...\n");
    initSobolDirectionVectors(n_dimensions, h_directions);

    // Copy the direction numbers to the device
    printf("Copying direction numbers to device...\n");
    checkCudaErrors(cudaMemcpy(
        d_directions, h_directions, n_dimensions * n_directions * sizeof(unsigned int), cudaMemcpyHostToDevice));
    checkCudaErrors(cudaDeviceSynchronize());

    // Execute the QRNG on the device
    printf("Executing QRNG on GPU...\n");
    sdkResetTimer(&hTimer);
    sdkStartTimer(&hTimer);
    sobolGPU(n_vectors, n_dimensions, d_directions, d_output);
    checkCudaErrors(cudaDeviceSynchronize());
    sdkStopTimer(&hTimer);
    time = sdkGetTimerValue(&hTimer);

    if (time < 1e-6) {
        printf("Gsamples/s: problem size too small to measure, try increasing number of vectors or dimensions\n");
    }
    else {
        printf("Gsamples/s: %f\n", (double)n_vectors * (double)n_dimensions * 1E-9 / (time * 1E-3));
    }

    printf("Reading results from GPU...\n");
    checkCudaErrors(
        cudaMemcpy(h_outputGPU, d_output, n_vectors * n_dimensions * sizeof(float), cudaMemcpyDeviceToHost));

    printf("\n");
    // Execute the QRNG on the host
    printf("Executing QRNG on CPU...\n");
    sdkResetTimer(&hTimer);
    sdkStartTimer(&hTimer);
    sobolCPU(n_vectors, n_dimensions, h_directions, h_outputCPU);
    sdkStopTimer(&hTimer);
    time = sdkGetTimerValue(&hTimer);

    if (time < 1e-6) {
        printf("Gsamples/s: problem size too small to measure, try increasing number of vectors or dimensions\n");
    }
    else {
        printf("Gsamples/s: %f\n", (double)n_vectors * (double)n_dimensions * 1E-9 / (time * 1E-3));
    }

    // Check the results
    printf("Checking results...\n");
    float l1norm_diff = 0.0F;
    float l1norm_ref  = 0.0F;
    float l1error;

    // Special case if n_vectors is 1, when the vector should be exactly 0
    if (n_vectors == 1) {
        /*@
          loop_invariant 0 <= d && d <= 100 && n_vectors == 1;
          loop_invariant h_outputCPU != NULL && \pointer_length(h_outputCPU) == 10000000;
          loop_invariant (\forall* int k; 0 <= k && k < 10000000; Perm({:h_outputCPU[k]:}, write));
          loop_invariant h_outputGPU != NULL && \pointer_length(h_outputGPU) == 10000000;
          loop_invariant (\forall* int k; 0 <= k && k < 10000000; Perm({:h_outputGPU[k]:}, write));
        @*/
        for (int d = 0, v = 0; d < n_dimensions; d++) {
            float ref = h_outputCPU[d * n_vectors + v];
            l1norm_diff += fabs(h_outputGPU[d * n_vectors + v] - ref);
            l1norm_ref += fabs(ref);
        }

        // Output the L1-Error
        l1error = l1norm_diff;

        if (l1norm_ref != 0) {
            printf("Error: L1-Norm of the reference is not zero (for single vector), golden generator appears broken\n");
        }
        else {
            printf("L1-Error: %f\n", l1error);
        }
    }
    else {
        /*@
          loop_invariant 0 <= d && d <= 100;
          loop_invariant h_outputCPU != NULL && \pointer_length(h_outputCPU) == 10000000;
          loop_invariant (\forall* int k; 0 <= k && k < 10000000; Perm({:h_outputCPU[k]:}, write));
          loop_invariant h_outputGPU != NULL && \pointer_length(h_outputGPU) == 10000000;
          loop_invariant (\forall* int k; 0 <= k && k < 10000000; Perm({:h_outputGPU[k]:}, write));
        @*/
        for (int d = 0; d < n_dimensions; d++) {
            /*@
              loop_invariant 0 <= v && v <= 100000;
              loop_invariant h_outputCPU != NULL && \pointer_length(h_outputCPU) == 10000000;
              loop_invariant (\forall* int k; 0 <= k && k < 10000000; Perm({:h_outputCPU[k]:}, write));
              loop_invariant h_outputGPU != NULL && \pointer_length(h_outputGPU) == 10000000;
              loop_invariant (\forall* int k; 0 <= k && k < 10000000; Perm({:h_outputGPU[k]:}, write));
            @*/
            for (int v = 0; v < n_vectors; v++) {
                float ref = h_outputCPU[d * n_vectors + v];
                l1norm_diff += fabs(h_outputGPU[d * n_vectors + v] - ref);
                l1norm_ref += fabs(ref);
            }
        }

        // Output the L1-Error
        if (l1norm_ref == 0) {
            printf("Error: L1-Norm of the reference is zero, golden generator appears broken\n");
            exit(EXIT_FAILURE);
        }
        else {
            l1error = l1norm_diff / l1norm_ref;
            printf("L1-Error: %f\n", l1error);
        }
    }

    // Cleanup and terminate
    printf("Shutting down...\n");
    sdkDeleteTimer(&hTimer);
    free(h_directions);
    free(h_outputCPU);
    free(h_outputGPU);
    checkCudaErrors(cudaFree(d_directions));
    checkCudaErrors(cudaFree(d_output));

    // Check pass/fail using L1 error
    exit(l1error < L1ERROR_TOLERANCE ? EXIT_SUCCESS : EXIT_FAILURE);
}
