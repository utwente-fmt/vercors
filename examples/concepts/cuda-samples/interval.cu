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

//:: cases CudaSamplesInterval
//:: tool silicon
//:: verdict Pass
// vercors-only: the kernel has no body

/* From NVIDIA/cuda-samples, cpp/2_Concepts_and_Techniques/interval, with VerCors annotations: the whole program.
 *
 * The main part: the host program with the implementation that the sample uses by default, until
 * it has printed the results. The kernel has a contract but no body here. It is verified with this
 * contract in interval_kernel.cu.
 *
 * Changes:
 * - VerCors does not support class templates, so interval_gpu is a struct of two doubles, and the
 *   kernel gets the two bounds of the first interval as separate parameters.
 * - The options of the command line, the settings for the cache and the size of the stack, and the
 *   comparison with the CPU (with the library Boost) are left out.
 * - malloc and free instead of new and delete, and printf instead of std::cout.
 * - The program stops when malloc fails.
 * - The loop that prints the results has the condition i < h_nresults[0] instead of i !=
 *   h_nresults[0].
 *
 * Verified: memory safety and race freedom. The kernel finds at most 128 intervals for each
 * thread, so the loop that prints them stays within the array. (For this, the kernel stops when a
 * stack is full, see interval_kernel.cu.) The intervals are not specified.
 *
 * Use --no-infer-heap-context-into-frame and --no-dead-code-check, which save time.
 */

#include <cuda_runtime.h>
#include <helper_cuda.h>
#include <stdio.h>
#include <stdlib.h>

#define sSDKsample "Interval Computing"

#define NUM_RUNS (100)

#define BLOCK_SIZE   64
#define GRID_SIZE    1024
#define THREADS      65536
#define DEPTH_RESULT 128

#define CHECKED_CALL(func)                                                  \
    {                                                                       \
        cudaError_t err = (func);                                           \
        if (err != cudaSuccess) {                                           \
            printf("ERROR: %s (err#%d)\n", cudaGetErrorString(err), err);   \
            exit(EXIT_FAILURE);                                             \
        }                                                                   \
    }

struct interval_gpu
{
    double low;
    double up;
};

/*@
  kernel_dim 1;
  context blockDim.x == 64 && gridDim.x == 1024;
  context_everywhere buffer != NULL && \pointer_length(buffer) == 8388608;
  context_everywhere nresults != NULL && \pointer_length(nresults) == 65536;
  // The stack with the results of each thread, interleaved in global memory
  context (\forall* int k; 0 <= k && k < 128; Perm({:buffer[\gtid + 65536 * k].low:}, write) ** Perm({:buffer[\gtid + 65536 * k].up:}, write));
  context Perm({:nresults[\gtid]:}, write);
  ensures {:nresults[\gtid]:} >= 0;
  ensures {:nresults[\gtid]:} <= 128;
@*/
__global__ void test_interval_newton(/*@unique<1>*/ interval_gpu *buffer, /*@unique<2>*/ int *nresults, double low, double up);

//@ requires argc >= 1 && argv != NULL && \pointer_length(argv) == argc;
//@ requires (\forall* int i; 0 <= i && i < argc; Perm(argv[i], 1\2));
//@ exits \exit_status == 0 || \exit_status == 1;
int main(int argc, char *argv[])
{
    printf("[%s]  starting ...\n\n", sSDKsample);

    // Pick the best GPU available, or if the developer selects one at the command
    // line
    int            devID = findCudaDevice(argc, (const char **)argv);
    cudaDeviceProp deviceProp;
    CHECKED_CALL(cudaGetDeviceProperties(&deviceProp, devID));
    printf("> GPU Device has Compute Capabilities SM %d.%d\n\n", deviceProp.major, deviceProp.minor);

    printf("GPU naive implementation\n");

    /*@unique<1>*/ interval_gpu *d_result;
    /*@unique<2>*/ int *d_nresults;
    /*@unique<4>*/ int *h_nresults = (/*@unique<4>*/ int *)malloc(THREADS * sizeof(int));
    if (h_nresults == NULL) {
        exit(EXIT_FAILURE);
    }
    cudaEvent_t      start, stop;

    CHECKED_CALL(cudaSetDevice(devID));
    CHECKED_CALL(cudaMalloc((void **)&d_result, THREADS * DEPTH_RESULT * sizeof(interval_gpu)));
    CHECKED_CALL(cudaMalloc((void **)&d_nresults, THREADS * sizeof(int)));
    CHECKED_CALL(cudaEventCreate(&start));
    CHECKED_CALL(cudaEventCreate(&stop));

    printf("Searching for roots in [%f, %f]...\n", 0.01f, 4.0f);

    CHECKED_CALL(cudaEventRecord(start, 0));

    /*@
      loop_invariant 0 <= it && it <= 100;
      loop_invariant d_result != NULL && \pointer_length(d_result) == 8388608;
      loop_invariant d_nresults != NULL && \pointer_length(d_nresults) == 65536;
      loop_invariant (\forall* int k; 0 <= k && k < 8388608; Perm({:d_result[k].low:}, write) ** Perm({:d_result[k].up:}, write));
      loop_invariant (\forall* int k; 0 <= k && k < 65536; Perm({:d_nresults[k]:}, write));
      loop_invariant it > 0 ==> (\forall int k; 0 <= k && k < 65536; 0 <= {:d_nresults[k]:} && d_nresults[k] <= 128);
    @*/
    for (int it = 0; it < NUM_RUNS; ++it) {
        test_interval_newton<<<GRID_SIZE, BLOCK_SIZE>>>(d_result, d_nresults, 0.01f, 4.0f);
        CHECKED_CALL(cudaGetLastError());
    }

    CHECKED_CALL(cudaEventRecord(stop, 0));
    CHECKED_CALL(cudaDeviceSynchronize());

    /*@unique<3>*/ interval_gpu *h_result = (/*@unique<3>*/ interval_gpu *)malloc(THREADS * DEPTH_RESULT * sizeof(interval_gpu));
    if (h_result == NULL) {
        exit(EXIT_FAILURE);
    }
    CHECKED_CALL(cudaMemcpy(h_result, d_result, THREADS * DEPTH_RESULT * sizeof(interval_gpu), cudaMemcpyDeviceToHost));
    CHECKED_CALL(cudaMemcpy(h_nresults, d_nresults, THREADS * sizeof(int), cudaMemcpyDeviceToHost));

    printf("Found %d intervals that may contain the root(s)\n", h_nresults[0]);

    /*@
      loop_invariant 0 <= i && i <= 128;
      loop_invariant Perm(h_nresults[0], 1\2) ** h_nresults[0] <= 128;
      loop_invariant (\forall* int k; 0 <= k && k < 8388608; Perm({:h_result[k].low:}, 1\2) ** Perm({:h_result[k].up:}, 1\2));
    @*/
    for (int i = 0; i < h_nresults[0]; ++i) {
        printf(" i[%d] = [%f, %f]\n", i, h_result[THREADS * i + 0].low, h_result[THREADS * i + 0].up);
    }

    float time;
    CHECKED_CALL(cudaEventElapsedTime(&time, start, stop));
    printf("Number of equations solved: %d\n", THREADS);
    printf("Time per equation: %f us\n", 1000000.0f * (time / (float)(THREADS)) / NUM_RUNS);

    CHECKED_CALL(cudaEventDestroy(start));
    CHECKED_CALL(cudaEventDestroy(stop));
    CHECKED_CALL(cudaFree(d_result));
    CHECKED_CALL(cudaFree(d_nresults));

    free(h_result);
    free(h_nresults);

    exit(EXIT_SUCCESS);
}
