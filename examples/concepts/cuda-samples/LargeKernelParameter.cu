/* Copyright (c) 2023, NVIDIA CORPORATION. All rights reserved.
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

//:: cases CudaSamplesLargeKernelParameter
//:: tool silicon
//:: verdict Pass
// vercors-only: nvcc needs helper_cuda.h from cuda-samples/Common

/* From NVIDIA/cuda-samples, cpp/6_Performance/LargeKernelParameter, with VerCors annotations: the whole program.
 *
 * The two kernels, unchanged, and the host.
 *
 * Changes:
 * - The first call, cudaFree(0), is left out.
 * - assert(copied_params) is a test that ends the program, because assert has to be proved.
 * - goto Exit is replaced by the code after that label.
 * - helper_timer.h and printf instead of std::chrono and std::cout.
 *
 * Verified: memory safety. (Each kernel has one thread, so there are no races.) The sums are not
 * specified.
 */

#include <cuda_runtime.h>
#include <stdio.h>
#include <stdlib.h>

#include <helper_cuda.h>
#include <helper_timer.h>

#define TEST_ITERATIONS     (1000)
#define TOTAL_PARAMS        (8000) // ints
#define KERNEL_PARAM_LIMIT  (1024) // ints
#define CONST_COPIED_PARAMS (TOTAL_PARAMS - KERNEL_PARAM_LIMIT)

__constant__ int excess_params[CONST_COPIED_PARAMS];

typedef struct
{
    int param[KERNEL_PARAM_LIMIT];
} param_t;

typedef struct
{
    int param[TOTAL_PARAMS];
} param_large_t;

// Kernel with 4KB kernel parameter limit
/*@
  extract_body
  kernel_dim 1;
  context blockDim.x == 1 && gridDim.x == 1;
  context result != NULL && \pointer_length(result) == 1 ** Perm(result[0], write);
  // the array is a part of the parameter
  context Perm(p.param, 1\2) ** p.param != NULL ** \pointer_length(p.param) == 1024;
  context (\forall* int k; 0 <= k && k < 1024; Perm({:p.param[k]:}, 1\2));
  context (\forall* int k; 0 <= k && k < 6976; Perm({:excess_params[k]:}, 1\2));
@*/
__global__ void kernelDefault(__grid_constant__ const param_t p, /*@unique<1>*/ int *result)
{
    int tmp = 0;

    // accumulate kernel parameters
    /*@
      loop_invariant 0 <= i && i <= 1024;
      loop_invariant Perm(p.param, 1\2) ** p.param != NULL ** \pointer_length(p.param) == 1024;
      loop_invariant (\forall* int k; 0 <= k && k < 1024; Perm({:p.param[k]:}, 1\2));
      decreases 1024 - i;
    @*/
    for (int i = 0; i < KERNEL_PARAM_LIMIT; ++i) {
        tmp += p.param[i];
    }

    // accumulate excess values passed via const memory
    /*@
      loop_invariant 0 <= i && i <= 6976;
      loop_invariant (\forall* int k; 0 <= k && k < 6976; Perm({:excess_params[k]:}, 1\2));
      decreases 6976 - i;
    @*/
    for (int i = 0; i < CONST_COPIED_PARAMS; ++i) {
        tmp += excess_params[i];
    }

    *result = tmp;
}

// Kernel with 32,764 byte kernel parameter limit
/*@
  extract_body
  kernel_dim 1;
  context blockDim.x == 1 && gridDim.x == 1;
  context result != NULL && \pointer_length(result) == 1 ** Perm(result[0], write);
  // the array is a part of the parameter
  context Perm(p.param, 1\2) ** p.param != NULL ** \pointer_length(p.param) == 8000;
  context (\forall* int k; 0 <= k && k < 8000; Perm({:p.param[k]:}, 1\2));
@*/
__global__ void kernelLargeParam(__grid_constant__ const param_large_t p, /*@unique<1>*/ int *result)
{
    int tmp = 0;

    // accumulate kernel parameters
    /*@
      loop_invariant 0 <= i && i <= 8000;
      loop_invariant Perm(p.param, 1\2) ** p.param != NULL ** \pointer_length(p.param) == 8000;
      loop_invariant (\forall* int k; 0 <= k && k < 8000; Perm({:p.param[k]:}, 1\2));
      decreases 8000 - i;
    @*/
    for (int i = 0; i < TOTAL_PARAMS; ++i) {
        tmp += p.param[i];
    }

    *result = tmp;
}

int main()
{
    int rc;
    StopWatchInterface *timer = NULL;
    sdkCreateTimer(&timer);

    param_t       p;
    param_large_t p_large;

    // pageable host memory that holds excess constants passed via constant memory
    /*@unique<2>*/ int *copied_params = (/*@unique<2>*/ int *)malloc(CONST_COPIED_PARAMS * sizeof(int));
    if (!copied_params) {
        return -1;
    }

    // storage for computed result
    /*@unique<1>*/ int *d_result;
    int  h_result;
    checkCudaErrors(cudaMalloc(&d_result, sizeof(int)));

    int expected_result = 0;

    // fill in data for validation
    /*@
      loop_invariant 0 <= i && i <= 1024;
      loop_invariant Perm(p.param, write) ** p.param != NULL ** \pointer_length(p.param) == 1024 ** (\forall* int k; 0 <= k && k < 1024; Perm({:p.param[k]:}, write));
    @*/
    for (int i = 0; i < KERNEL_PARAM_LIMIT; ++i) {
        p.param[i] = (i & 0xFF);
    }
    /*@
      loop_invariant 1024 <= i && i <= 8000;
      loop_invariant copied_params != NULL && \pointer_length(copied_params) == 6976 ** (\forall* int k; 0 <= k && k < 6976; Perm({:copied_params[k]:}, write));
    @*/
    for (int i = KERNEL_PARAM_LIMIT; i < TOTAL_PARAMS; ++i) {
        copied_params[i - KERNEL_PARAM_LIMIT] = (i & 0xFF);
    }
    /*@
      loop_invariant 0 <= i && i <= 8000;
      loop_invariant Perm(p_large.param, write) ** p_large.param != NULL ** \pointer_length(p_large.param) == 8000 ** (\forall* int k; 0 <= k && k < 8000; Perm({:p_large.param[k]:}, write));
    @*/
    for (int i = 0; i < TOTAL_PARAMS; ++i) {
        p_large.param[i] = (i & 0xFF);
        expected_result += (i & 0xFF);
    }

    // warmup, verify correctness
    checkCudaErrors(
        cudaMemcpyToSymbol(excess_params, copied_params, CONST_COPIED_PARAMS * sizeof(int), 0, cudaMemcpyHostToDevice));
    kernelDefault<<<1, 1>>>(p, d_result);
    checkCudaErrors(cudaMemcpy(&h_result, d_result, sizeof(int), cudaMemcpyDeviceToHost));
    checkCudaErrors(cudaDeviceSynchronize());
    if (h_result != expected_result) {
        printf("Test failed\n");
        rc = -1;
        cudaFree(d_result);
        free(copied_params);
        return rc;
    }

    kernelLargeParam<<<1, 1>>>(p_large, d_result);
    checkCudaErrors(cudaMemcpy(&h_result, d_result, sizeof(int), cudaMemcpyDeviceToHost));
    checkCudaErrors(cudaDeviceSynchronize());
    if (h_result != expected_result) {
        printf("Test failed\n");
        rc = -1;
        cudaFree(d_result);
        free(copied_params);
        return rc;
    }

    // benchmark default kernel parameter limit
    {
        sdkStartTimer(&timer);
        /*@
          loop_invariant 0 <= i && i <= 1000;
          loop_invariant d_result != NULL ** \pointer_length(d_result) == 1 ** Perm(d_result[0], write);
          loop_invariant copied_params != NULL && \pointer_length(copied_params) == 6976 ** (\forall* int k; 0 <= k && k < 6976; Perm({:copied_params[k]:}, write));
          loop_invariant (\forall* int k; 0 <= k && k < 6976; Perm({:excess_params[k]:}, write));
          loop_invariant Perm(p.param, write) ** p.param != NULL ** \pointer_length(p.param) == 1024 ** (\forall* int k; 0 <= k && k < 1024; Perm({:p.param[k]:}, write));
        @*/
        for (int i = 0; i < TEST_ITERATIONS; ++i) {
            checkCudaErrors(cudaMemcpyToSymbol(
                excess_params, copied_params, CONST_COPIED_PARAMS * sizeof(int), 0, cudaMemcpyHostToDevice));
            kernelDefault<<<1, 1>>>(p, d_result);
        }
        checkCudaErrors(cudaDeviceSynchronize());
        sdkStopTimer(&timer);
        printf("Kernel 4KB parameter limit - time (us):%f\n", 1000.0f * sdkGetTimerValue(&timer) / TEST_ITERATIONS);

        // benchmark large kernel parameter limit
        sdkResetTimer(&timer);
        sdkStartTimer(&timer);
        /*@
          loop_invariant 0 <= i && i <= 1000;
          loop_invariant d_result != NULL ** \pointer_length(d_result) == 1 ** Perm(d_result[0], write);
          loop_invariant Perm(p_large.param, write) ** p_large.param != NULL ** \pointer_length(p_large.param) == 8000 ** (\forall* int k; 0 <= k && k < 8000; Perm({:p_large.param[k]:}, write));
        @*/
        for (int i = 0; i < TEST_ITERATIONS; ++i) {
            kernelLargeParam<<<1, 1>>>(p_large, d_result);
        }
        checkCudaErrors(cudaDeviceSynchronize());
        sdkStopTimer(&timer);
        printf("Kernel 32,764 byte parameter limit - time (us):%f\n", 1000.0f * sdkGetTimerValue(&timer) / TEST_ITERATIONS);
    }
    printf("Test passed!\n");
    rc = 0;
    // cleanup
    cudaFree(d_result);
    free(copied_params);
    return rc;
}
