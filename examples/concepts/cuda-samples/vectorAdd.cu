/* Copyright (c) 2026, NVIDIA CORPORATION. All rights reserved.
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

//:: cases CudaSamplesVectorAdd
//:: tool silicon
//:: verdict Pass
// vercors-only: <cuda/cmath> (cuda::ceil_div) needs a newer CUDA than 12.4

/* From NVIDIA/cuda-samples, cpp/0_Introduction/vectorAdd/vectorAdd.cu, with
 * VerCors annotations.
 *
 * Changed: the sample uses unified memory (cudaMallocManaged). VerCors does
 * not support that, so main uses host arrays (malloc) and device arrays
 * (cudaMalloc) with cudaMemcpy instead. The kernel and the other functions
 * are unchanged.
 *
 * Verified: memory safety of the host code; memory safety, race freedom and
 * C[i] == A[i] + B[i] for the kernel. The sizes are concrete: main is verified for
 * vectorLength = 1024, the default; a length given as an argument is assumed
 * to be 1024 too.
 */

#include <cuda_runtime_api.h>
#include <memory.h>
#include <cstdlib>
#include <ctime>
#include <stdio.h>
#include <cuda/cmath>
/**
 * CUDA Kernel Device code
 *
 * Computes the vector addition of A and B into C. The 3 vectors have the same
 * number of elements. This exmple shows Vector addition using Unified memory.
 */

/*@
  extract_body
  kernel_dim 1;
  context blockDim.x == 256 && gridDim.x == 4;
  context_everywhere vectorLength == 1024;
  context_everywhere A != NULL && \pointer_length(A) == vectorLength;
  context_everywhere B != NULL && \pointer_length(B) == vectorLength;
  context_everywhere C != NULL && \pointer_length(C) == vectorLength;
  context \gtid < vectorLength ==> Perm({:A[\gtid]:}, 1\2) ** Perm({:2:B[\gtid]:}, 1\2);
  context \gtid < vectorLength ==> Perm({:C[\gtid]:}, write);
  ensures \gtid < vectorLength ==> {:C[\gtid]:} == A[\gtid] + B[\gtid];
@*/
__global__ void vecAdd(/*@unique<1>*/ float* A, /*@unique<2>*/ float* B, /*@unique<3>*/ float* C, int vectorLength)
{
    int workIndex = threadIdx.x + blockIdx.x*blockDim.x;
    if(workIndex < vectorLength)
    {
        C[workIndex] = A[workIndex] + B[workIndex];
    }
}

/*@
  context A != NULL && \pointer_length(A) == length;
  context (\forall* int i; 0 <= i && i < length; Perm({:A[i]:}, write));
@*/
void initArray(float* A, int length)
{
     std::srand(std::time({}));
    /*@
      loop_invariant 0 <= i && i <= length;
      loop_invariant A != NULL && \pointer_length(A) == length;
      loop_invariant (\forall* int j; 0 <= j && j < length; Perm({:A[j]:}, write));
    @*/
    for(int i=0; i<length; i++)
    {
        A[i] = rand() / (float)RAND_MAX;
    }
}

/*@
  context A != NULL && \pointer_length(A) == length;
  context B != NULL && \pointer_length(B) == length;
  context C != NULL && \pointer_length(C) == length;
  context (\forall* int i; 0 <= i && i < length; Perm({:A[i]:}, 1\2) ** Perm({:2:B[i]:}, 1\2));
  context (\forall* int i; 0 <= i && i < length; Perm({:3:C[i]:}, write));
@*/
void serialVecAdd(/*@unique<4>*/ float* A, /*@unique<5>*/ float* B, /*@unique<7>*/ float* C,  int length)
{
    /*@
      loop_invariant 0 <= i && i <= length;
      loop_invariant A != NULL && \pointer_length(A) == length;
      loop_invariant B != NULL && \pointer_length(B) == length;
      loop_invariant C != NULL && \pointer_length(C) == length;
      loop_invariant (\forall* int j; 0 <= j && j < length; Perm({:A[j]:}, 1\2) ** Perm({:2:B[j]:}, 1\2));
      loop_invariant (\forall* int j; 0 <= j && j < length; Perm({:3:C[j]:}, write));
    @*/
    for(int i=0; i<length; i++)
    {
        C[i] = A[i] + B[i];
    }
}

/*@
  context A != NULL && \pointer_length(A) == length;
  context B != NULL && \pointer_length(B) == length;
  context (\forall* int i; 0 <= i && i < length; Perm({:A[i]:}, 1\2) ** Perm({:2:B[i]:}, 1\2));
@*/
bool vectorApproximatelyEqual(/*@unique<6>*/ float* A, /*@unique<7>*/ float* B, int length, float epsilon=0.00001)
{
    /*@
      loop_invariant 0 <= i && i <= length;
      loop_invariant A != NULL && \pointer_length(A) == length;
      loop_invariant B != NULL && \pointer_length(B) == length;
      loop_invariant (\forall* int j; 0 <= j && j < length; Perm({:A[j]:}, 1\2) ** Perm({:2:B[j]:}, 1\2));
    @*/
    for(int i=0; i<length; i++)
    {
        if(fabs(A[i] -B[i]) > epsilon)
        {
            printf("Index %d mismatch: %f != %f", i, A[i], B[i]);
            return false;
        }
    }
    return true;
}

// The CUDA calls are not checked: main is verified assuming that they succeed
//@ requires cuda_assume_alloc_succeeds() && cuda_assume_copies_succeed() && cuda_assume_launch_succeeds();
// argv holds argc arguments
//@ requires argc >= 1 && argv != NULL && \pointer_length(argv) == argc;
//@ requires (\forall* int i; 0 <= i && i < argc; Perm({:argv[i]:}, 1\2));
int main(int argc, char** argv)
{
    int vectorLength = 1024;
    if(argc >=2)
    {
        vectorLength = std::atoi(argv[1]);
        // The kernel is verified for vectorLength = 1024 (concrete sizes)
        //@ assume vectorLength == 1024;
    }
    // Changed: host arrays and device arrays instead of unified memory
    /*@unique<4>*/ float* A = (/*@unique<4>*/ float*)malloc(vectorLength*sizeof(float));
    /*@unique<5>*/ float* B = (/*@unique<5>*/ float*)malloc(vectorLength*sizeof(float));
    /*@unique<6>*/ float* C = (/*@unique<6>*/ float*)malloc(vectorLength*sizeof(float));
    /*@unique<7>*/ float* comparisonResult = (/*@unique<7>*/ float*)malloc(vectorLength*sizeof(float));
    if (A == NULL || B == NULL || C == NULL || comparisonResult == NULL)
    {
        return 1;
    }
    /*@unique<1>*/ float* d_A = nullptr;
    /*@unique<2>*/ float* d_B = nullptr;
    /*@unique<3>*/ float* d_C = nullptr;
    cudaMalloc(&d_A, vectorLength*sizeof(float));
    cudaMalloc(&d_B, vectorLength*sizeof(float));
    cudaMalloc(&d_C, vectorLength*sizeof(float));

    initArray(A, vectorLength);
    initArray(B, vectorLength);
    cudaMemcpy(d_A, A, vectorLength*sizeof(float), cudaMemcpyHostToDevice);
    cudaMemcpy(d_B, B, vectorLength*sizeof(float), cudaMemcpyHostToDevice);

    int threads = 256;
    int blocks = cuda::ceil_div(vectorLength, threads);
    vecAdd<<<blocks, threads>>>(d_A, d_B, d_C, vectorLength);
    cudaDeviceSynchronize();
    cudaMemcpy(C, d_C, vectorLength*sizeof(float), cudaMemcpyDeviceToHost);

    serialVecAdd(A, B, comparisonResult, vectorLength);
    if(vectorApproximatelyEqual(C, comparisonResult, vectorLength))
    {
        printf("Unified Memory: CPU and GPU answers match\n");
    }
    else
    {
        printf("Unified Memory: Error - CPU and GPU answers do not match\n");
    }
    cudaFree(d_A);
    cudaFree(d_B);
    cudaFree(d_C);
    free(A);
    free(B);
    free(C);
    free(comparisonResult);
    return 0;
}
