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

//:: cases CudaSamplesSimpleMPI
//:: tool silicon
//:: verdict Pass

/* From NVIDIA/cuda-samples, cpp/0_Introduction/simpleMPI/simpleMPI.cu, with VerCors annotations.
 * This is the part for the GPU. The main program uses MPI and is not verified.
 * Changes: the errors are printed with printf instead of cerr, and the launch is
 * checked. Without this check, the results are unknown when the launch fails.
 *
 * Verified: memory safety and race freedom of the kernel and the host code, for
 * blocks of 256 threads and any number of blocks.
 */

/* Simple example demonstrating how to use MPI with CUDA
 *
 *  Generate some random numbers on one node.
 *  Dispatch them to all nodes.
 *  Compute their square root on each node's GPU.
 *  Compute the average of the results using MPI.
 *
 *  simpleMPI.cu: GPU part, compiled with nvcc
 */

#include <cuda_runtime.h>
#include <stdio.h>
#include <stdlib.h>

// Shut down MPI cleanly if something goes wrong
/*@
  ensures false;
  exits \exit_status == err;
@*/
void my_abort(int err);

// Error handling macro
#define CUDA_CHECK(call)                                                     \
    if ((call) != cudaSuccess) {                                             \
        cudaError_t err = cudaGetLastError();                                \
        printf("CUDA error, code is %d\n", err);                             \
        my_abort(err);                                                       \
    }

// Device code
// Very simple GPU Kernel that computes square roots of input numbers
/*@
  extract_body
  kernel_dim 1;
  context blockDim.x == 256;
  context_everywhere input != NULL && \pointer_length(input) == 256 * gridDim.x;
  context_everywhere output != NULL && \pointer_length(output) == 256 * gridDim.x;
  context Perm({:input[\gtid]:}, 1\2);
  context Perm({:output[\gtid]:}, write);
@*/
__global__ void simpleMPIKernel(/*@unique<1>*/ float *input, /*@unique<2>*/ float *output)
{
    int tid     = blockIdx.x * blockDim.x + threadIdx.x;
    output[tid] = sqrt(input[tid]);
}

// Initialize an array with random data (between 0 and 1)
/*@
  context dataSize >= 0 && data != NULL && \pointer_length(data) == dataSize;
  context (\forall* int i; 0 <= i && i < dataSize; Perm({:data[i]:}, write));
@*/
void initData(float *data, int dataSize)
{
    /*@
      loop_invariant 0 <= i && i <= dataSize;
      loop_invariant (\forall* int j; 0 <= j && j < dataSize; Perm({:data[j]:}, write));
    @*/
    for (int i = 0; i < dataSize; i++) {
        data[i] = (float)rand() / RAND_MAX;
    }
}

// CUDA computation on each node
// No MPI here, only CUDA
/*@
  requires blockSize == 256 && gridSize > 0 && gridSize <= 2147483647;
  context hostData != NULL && \pointer_length(hostData) == 256 * gridSize;
  context (\forall* int i; 0 <= i && i < 256 * gridSize; Perm({:hostData[i]:}, write));
  // The status is the error code
  exits true;
@*/
void computeGPU(float *hostData, int blockSize, int gridSize)
{
    int dataSize = blockSize * gridSize;

    // Allocate data on GPU memory
    /*@unique<1>*/ float *deviceInputData = NULL;
    CUDA_CHECK(cudaMalloc((void **)&deviceInputData, dataSize * sizeof(float)));

    /*@unique<2>*/ float *deviceOutputData = NULL;
    CUDA_CHECK(cudaMalloc((void **)&deviceOutputData, dataSize * sizeof(float)));

    // Copy to GPU memory
    CUDA_CHECK(cudaMemcpy(deviceInputData, hostData, dataSize * sizeof(float), cudaMemcpyHostToDevice));

    // Run kernel
    simpleMPIKernel<<<gridSize, blockSize>>>(deviceInputData, deviceOutputData);
    CUDA_CHECK(cudaGetLastError());

    // Copy data back to CPU memory
    CUDA_CHECK(cudaMemcpy(hostData, deviceOutputData, dataSize * sizeof(float), cudaMemcpyDeviceToHost));

    // Free GPU memory
    CUDA_CHECK(cudaFree(deviceInputData));
    CUDA_CHECK(cudaFree(deviceOutputData));
}

/*@
  context size >= 0 && data != NULL && \pointer_length(data) == size;
  context (\forall* int i; 0 <= i && i < size; Perm({:data[i]:}, 1\2));
@*/
float sum(float *data, int size)
{
    float accum = 0.f;

    /*@
      loop_invariant 0 <= i && i <= size;
      loop_invariant (\forall* int j; 0 <= j && j < size; Perm({:data[j]:}, 1\2));
    @*/
    for (int i = 0; i < size; i++) {
        accum += data[i];
    }

    return accum;
}
