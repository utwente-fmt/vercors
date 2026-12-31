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

//:: cases CudaSamplesInlinePTX
//:: tool silicon
//:: verdict Pass
// vercors-only: nvcc needs helper_cuda.h from cuda-samples/Common

/* From NVIDIA/cuda-samples, cpp/2_Concepts_and_Techniques/inlinePTX, with VerCors annotations.
 * Change: the assembly instruction is in a function with a contract, as VerCors
 * does not know its meaning. Threads are assigned to warps in order.
 *
 * Verified: memory safety and race freedom of the kernel and the host code, and
 * that each element has the number of the thread in its warp.
 */

/*
 * Demonstration of inline PTX (assembly language) usage in CUDA kernels
 */

// System includes
#include <assert.h>
#include <stdio.h>

// CUDA runtime
#include <cuda_runtime.h>

// helper functions and utilities to work with CUDA
#include <helper_cuda.h>
#include <helper_functions.h>

// This command gets the lane ID within the current warp
//   asm("mov.u32 %0, %%laneid;" : "=r"(laneid));
//@ requires thread >= 0;
//@ ensures \result == thread % 32;
unsigned int laneID(int thread);

/*@
  extract_body
  kernel_dim 1;
  context blockDim.x == 256;
  context_everywhere length >= 0 && length <= 256 * gridDim.x;
  context_everywhere d_ptr != NULL && \pointer_length(d_ptr) == length;
  context \gtid < length ==> Perm({:d_ptr[\gtid]:}, write);
  ensures \gtid < length ==> {:d_ptr[\gtid]:} == \gtid % 32;
@*/
__global__ void sequence_gpu(/*@unique<1>*/ int *d_ptr, int length)
{
    int elemID = blockIdx.x * blockDim.x + threadIdx.x;

    if (elemID < length) {
        unsigned int laneid;
        laneid = laneID(threadIdx.x);
        d_ptr[elemID] = laneid;
    }
}


/*@
  context length >= 0 && h_ptr != NULL && \pointer_length(h_ptr) == length;
  context (\forall* int i; 0 <= i && i < length; Perm({:h_ptr[i]:}, write));
  ensures (\forall int i; 0 <= i && i < length; {:h_ptr[i]:} == i % 32);
@*/
void sequence_cpu(/*@unique<2>*/ int *h_ptr, int length)
{
    /*@
      loop_invariant 0 <= elemID && elemID <= length;
      loop_invariant (\forall* int i; 0 <= i && i < length; Perm({:h_ptr[i]:}, write));
      loop_invariant (\forall int i; 0 <= i && i < elemID; {:h_ptr[i]:} == i % 32);
    @*/
    for (int elemID = 0; elemID < length; elemID++) {
        h_ptr[elemID] = elemID % 32;
    }
}

//@ requires argc >= 1 && argv != NULL && \pointer_length(argv) == argc;
//@ requires (\forall* int i; 0 <= i && i < argc; Perm(argv[i], 1\2));
//@ exits \exit_status == 1;
int main(int argc, char **argv)
{
    printf("CUDA inline PTX assembler sample\n");

    const int N = 1000;

    int dev = findCudaDevice(argc, (const char **)argv);

    if (dev == -1) {
        return EXIT_FAILURE;
    }

    /*@unique<1>*/ int *d_ptr;
    checkCudaErrors(cudaMalloc(&d_ptr, N * sizeof(int)));

    /*@unique<2>*/ int *h_ptr;
    checkCudaErrors(cudaMallocHost(&h_ptr, N * sizeof(int)));

    dim3 cudaBlockSize(256, 1, 1);
    dim3 cudaGridSize((N + cudaBlockSize.x - 1) / cudaBlockSize.x, 1, 1);
    sequence_gpu<<<cudaGridSize, cudaBlockSize>>>(d_ptr, N);
    checkCudaErrors(cudaGetLastError());
    checkCudaErrors(cudaDeviceSynchronize());

    sequence_cpu(h_ptr, N);

    /*@unique<3>*/ int *h_d_ptr;
    checkCudaErrors(cudaMallocHost(&h_d_ptr, N * sizeof(int)));
    checkCudaErrors(cudaMemcpy(h_d_ptr, d_ptr, N * sizeof(int), cudaMemcpyDeviceToHost));

    bool bValid = true;

    /*@
      loop_invariant 0 <= i && i <= 1000;
      loop_invariant (\forall* int j; 0 <= j && j < 1000; Perm({:h_ptr[j]:}, write));
      loop_invariant (\forall* int j; 0 <= j && j < 1000; Perm({:h_d_ptr[j]:}, write));
      loop_invariant (\forall int j; 0 <= j && j < 1000; {:h_ptr[j]:} == j % 32);
      loop_invariant (\forall int j; 0 <= j && j < 1000; {:h_d_ptr[j]:} == j % 32);
      loop_invariant bValid;
    @*/
    for (int i = 0; i < N && bValid; i++) {
        if (h_ptr[i] != h_d_ptr[i]) {
            bValid = false;
        }
    }

    //@ assert bValid;
    printf("Test %s.\n", bValid ? "Successful" : "Failed");

    checkCudaErrors(cudaFree(d_ptr));
    checkCudaErrors(cudaFreeHost(h_ptr));
    checkCudaErrors(cudaFreeHost(h_d_ptr));

    return bValid ? EXIT_SUCCESS : EXIT_FAILURE;
}
