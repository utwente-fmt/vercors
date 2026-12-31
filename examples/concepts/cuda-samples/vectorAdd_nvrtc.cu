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

//:: cases CudaSamplesVectorAdd_nvrtc
//:: tool silicon
//:: verdict Pass
// vercors-only: nvcc needs helper_cuda.h from cuda-samples/Common

/* From NVIDIA/cuda-samples, cpp/0_Introduction/vectorAdd_nvrtc, with VerCors annotations: the whole program.
 *
 * The kernel and the host.
 *
 * Changes:
 * - The sample compiles the kernel while it runs, and then uses the driver API; VerCors supports
 *   neither. Here the kernel is in the same file, and every other call is replaced by the one of
 *   the runtime API that does the same: cudaMalloc for cuMemAlloc, cudaMemcpy for cuMemcpyHtoD and
 *   cuMemcpyDtoH, cudaFree for cuMemFree, <<<...>>> for cuLaunchKernel, and cudaDeviceSynchronize
 *   for cuCtxSynchronize.
 * - The first and the last loop are functions of their own.
 * - Errors are printed with printf.
 *
 * Verified: memory safety, race freedom, and that after the copy to the host the array h_C is the
 * sum of h_A and h_B.
 *
 * Use --no-infer-heap-context-into-frame and --no-dead-code-check, which save time.
 */

#include <cuda_runtime.h>
#include <helper_cuda.h>
#include <helper_functions.h>
#include <math.h>
#include <stdio.h>
#include <stdlib.h>

// Device code
/*@
  extract_body
  kernel_dim 1;
  context blockDim.x == 256 && gridDim.x == 196;
  context_everywhere numElements == 50000;
  context_everywhere A != NULL && \pointer_length(A) == numElements;
  context_everywhere B != NULL && \pointer_length(B) == numElements;
  context_everywhere C != NULL && \pointer_length(C) == numElements;
  // A, B and C are indexed the same way, so each gets its own (labeled) trigger
  context \gtid < numElements ==> Perm({:A[\gtid]:}, 1\2) ** Perm({:2:B[\gtid]:}, 1\2);
  context \gtid < numElements ==> Perm({:3:C[\gtid]:}, write);
  ensures \gtid < numElements ==> {:3:C[\gtid]:} == A[\gtid] + B[\gtid];
@*/
__global__ void vectorAdd(/*@unique<1>*/ const float *A, /*@unique<2>*/ const float *B, /*@unique<3>*/ float *C, int numElements)
{
    int i = blockDim.x * blockIdx.x + threadIdx.x;

    if (i < numElements)
        C[i] = A[i] + B[i];
}

/*@
  requires numElements == 50000;
  context h_A != NULL && \pointer_length(h_A) == 50000;
  context (\forall* int k; 0 <= k && k < 50000; Perm({:h_A[k]:}, write));
  context h_B != NULL && \pointer_length(h_B) == 50000;
  context (\forall* int k; 0 <= k && k < 50000; Perm({:h_B[k]:}, write));
@*/
void initVectors(/*@unique<4>*/ float *h_A, /*@unique<5>*/ float *h_B, int numElements)
{
    // Initialize the host input vectors
    /*@
      loop_invariant 0 <= i && i <= 50000;
      loop_invariant (\forall* int k; 0 <= k && k < 50000; Perm({:h_A[k]:}, write));
      loop_invariant (\forall* int k; 0 <= k && k < 50000; Perm({:h_B[k]:}, write));
    @*/
    for (int i = 0; i < numElements; ++i) {
        h_A[i] = rand() / static_cast<float>(RAND_MAX);
        h_B[i] = rand() / static_cast<float>(RAND_MAX);
    }
}

/*@
  requires numElements == 50000;
  context h_A != NULL && \pointer_length(h_A) == 50000;
  context (\forall* int k; 0 <= k && k < 50000; Perm({:h_A[k]:}, write));
  context h_B != NULL && \pointer_length(h_B) == 50000;
  context (\forall* int k; 0 <= k && k < 50000; Perm({:h_B[k]:}, write));
  context h_C != NULL && \pointer_length(h_C) == 50000;
  context (\forall* int k; 0 <= k && k < 50000; Perm({:h_C[k]:}, write));
@*/
//@ exits \exit_status == 1;
void checkResult(/*@unique<4>*/ float *h_A, /*@unique<5>*/ float *h_B, /*@unique<6>*/ float *h_C, int numElements)
{
    // Verify that the result vector is correct
    /*@
      loop_invariant 0 <= i && i <= 50000;
      loop_invariant (\forall* int k; 0 <= k && k < 50000; Perm({:h_A[k]:}, write));
      loop_invariant (\forall* int k; 0 <= k && k < 50000; Perm({:h_B[k]:}, write));
      loop_invariant (\forall* int k; 0 <= k && k < 50000; Perm({:h_C[k]:}, write));
    @*/
    for (int i = 0; i < numElements; ++i) {
        if (fabs(h_A[i] + h_B[i] - h_C[i]) > 1e-5) {
            printf("Result verification failed at element %d!\n", i);
            exit(EXIT_FAILURE);
        }
    }
}

/**
 * Host main routine
 */
//@ exits \exit_status == 1;
int main(int argc, char **argv)
{
    // Print the vector length to be used, and compute its size
    int    numElements = 50000;
    size_t size        = numElements * sizeof(float);
    printf("[Vector addition of %d elements]\n", numElements);

    // Allocate the host input vector A
    /*@unique<4>*/ float *h_A = (/*@unique<4>*/ float *)malloc(size);

    // Allocate the host input vector B
    /*@unique<5>*/ float *h_B = (/*@unique<5>*/ float *)malloc(size);

    // Allocate the host output vector C
    /*@unique<6>*/ float *h_C = (/*@unique<6>*/ float *)malloc(size);

    // Verify that allocations succeeded
    if (h_A == NULL || h_B == NULL || h_C == NULL) {
        printf("Failed to allocate host vectors!\n");
        exit(EXIT_FAILURE);
    }

    initVectors(h_A, h_B, numElements);

    // Allocate the device input vector A
    /*@unique<1>*/ float *d_A;
    checkCudaErrors(cudaMalloc((void **)&d_A, size));

    // Allocate the device input vector B
    /*@unique<2>*/ float *d_B;
    checkCudaErrors(cudaMalloc((void **)&d_B, size));

    // Allocate the device output vector C
    /*@unique<3>*/ float *d_C;
    checkCudaErrors(cudaMalloc((void **)&d_C, size));

    // Copy the host input vectors A and B in host memory to the device input
    // vectors in device memory
    printf("Copy input data from the host memory to the CUDA device\n");
    checkCudaErrors(cudaMemcpy(d_A, h_A, size, cudaMemcpyHostToDevice));
    checkCudaErrors(cudaMemcpy(d_B, h_B, size, cudaMemcpyHostToDevice));

    // Launch the Vector Add CUDA Kernel
    int threadsPerBlock = 256;
    int blocksPerGrid   = (numElements + threadsPerBlock - 1) / threadsPerBlock;
    printf("CUDA kernel launch with %d blocks of %d threads\n", blocksPerGrid, threadsPerBlock);
    vectorAdd<<<blocksPerGrid, threadsPerBlock>>>(d_A, d_B, d_C, numElements);
    getLastCudaError("vectorAdd");
    checkCudaErrors(cudaDeviceSynchronize());

    // Copy the device result vector in device memory to the host result vector
    // in host memory.
    printf("Copy output data from the CUDA device to the host memory\n");
    checkCudaErrors(cudaMemcpy(h_C, d_C, size, cudaMemcpyDeviceToHost));
    //@ assert (\forall int k; 0 <= k && k < 50000; {:h_C[k]:} == h_A[k] + h_B[k]);

    // Verify that the result vector is correct
    checkResult(h_A, h_B, h_C, numElements);

    printf("Test PASSED\n");

    // Free device global memory
    checkCudaErrors(cudaFree(d_A));
    checkCudaErrors(cudaFree(d_B));
    checkCudaErrors(cudaFree(d_C));

    // Free host memory
    free(h_A);
    free(h_B);
    free(h_C);

    printf("Done\n");

    return 0;
}
