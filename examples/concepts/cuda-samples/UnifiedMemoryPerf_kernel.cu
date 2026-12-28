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

//:: cases CudaSamplesUnifiedMemoryPerfKernel
//:: tool silicon
//:: verdict Pass

/* From NVIDIA/cuda-samples, cpp/6_Performance/UnifiedMemoryPerf/matrixMultiplyPerf.cu, with
 * VerCors annotations. The kernel that multiplies two matrices, with unchanged code. The host
 * code, which measures the time for all kinds of memory, is left out, as is the kernel that
 * waits for the host in a loop: VerCors requires that a launched kernel terminates.
 *
 * Verified: memory safety and race freedom, for matrices of 128 x 128.
 */

#include <cuda_runtime.h>

#define BLOCK_SIZE 32
//@ inline pure int WA() = 128;
//@ inline pure int WB() = 128;
//@ inline pure int HA() = 128;
//@ inline pure int THREADS() = 16384;

/*@
  extract_body
  kernel_dim 2;
  context blockDim.x == 32 && blockDim.y == 32;
  context gridDim.x == WB() / 32 && gridDim.y == HA() / 32;
  context_everywhere matrixDim == 128;
  context_everywhere A != NULL && \pointer_length(A) == WA() * HA();
  context_everywhere B != NULL && \pointer_length(B) == WB() * WA();
  context_everywhere C != NULL && \pointer_length(C) == WB() * HA();
  context (\forall* int i; 0 <= i && i < WA() * HA(); Perm({:A[i]:}, 1\THREADS()));
  context (\forall* int i; 0 <= i && i < WB() * WA(); Perm({:B[i]:}, 1\THREADS()));
  context Perm({:C[(blockIdx.y * 32 + threadIdx.y) * WB() + blockIdx.x * 32 + threadIdx.x]:}, write);
  requires Perm({:As[threadIdx.y][threadIdx.x]:}, write) ** Perm({:2:Bs[threadIdx.y][threadIdx.x]:}, write);
@*/
__global__ void matrixMultiplyKernel(/*@unique<1>*/ float *C, /*@unique<2>*/ float *A, /*@unique<3>*/ float *B, unsigned int matrixDim)
{
    // Block index
    int bx = blockIdx.x;
    int by = blockIdx.y;

    // Thread index
    int tx = threadIdx.x;
    int ty = threadIdx.y;

    unsigned int wA = matrixDim;
    unsigned int wB = matrixDim;

    // Index of the first sub-matrix of A processed by the block
    int aBegin = matrixDim * BLOCK_SIZE * by;

    // Index of the last sub-matrix of A processed by the block
    int aEnd = aBegin + wA - 1;

    // Step size used to iterate through the sub-matrices of A
    int aStep = BLOCK_SIZE;

    // Index of the first sub-matrix of B processed by the block
    int bBegin = BLOCK_SIZE * bx;

    // Step size used to iterate through the sub-matrices of B
    int bStep = BLOCK_SIZE * wB;

    // Csub is used to store the element of the block sub-matrix
    // that is computed by the thread
    float Csub = 0;

    // Loop over all the sub-matrices of A and B
    // required to compute the block sub-matrix
    /*@
      loop_invariant bx == blockIdx.x && by == blockIdx.y && tx == threadIdx.x && ty == threadIdx.y;
      loop_invariant aBegin == WA() * 32 * by && aEnd == aBegin + WA() - 1;
      loop_invariant aStep == 32 && bBegin == 32 * bx && bStep == 32 * WB();
      loop_invariant aBegin <= a && a <= aBegin + WA() && (a - aBegin) % 32 == 0;
      loop_invariant b == bBegin + (a - aBegin) * WB();
      loop_invariant (\forall* int i; 0 <= i && i < WA() * HA(); Perm({:A[i]:}, 1\THREADS()));
      loop_invariant (\forall* int i; 0 <= i && i < WB() * WA(); Perm({:B[i]:}, 1\THREADS()));
      loop_invariant Perm({:C[(by * 32 + ty) * WB() + bx * 32 + tx]:}, write);
      loop_invariant Perm({:As[ty][tx]:}, write) ** Perm({:2:Bs[ty][tx]:}, write);
      decreases aBegin + WA() - a;
    @*/
    for (int a = aBegin, b = bBegin; a <= aEnd; a += aStep, b += bStep) {
        // Declaration of the shared memory array As used to
        // store the sub-matrix of A
        __shared__ float As[BLOCK_SIZE][BLOCK_SIZE];

        // Declaration of the shared memory array Bs used to
        // store the sub-matrix of B
        __shared__ float Bs[BLOCK_SIZE][BLOCK_SIZE];

        // Load the matrices from device memory
        // to shared memory; each thread loads
        // one element of each matrix
        As[ty][tx] = A[a + wA * ty + tx];
        Bs[ty][tx] = B[b + wB * ty + tx];

        // Synchronize to make sure the matrices are loaded
        /*@
          requires Perm({:As[threadIdx.y][threadIdx.x]:}, write) ** Perm({:2:Bs[threadIdx.y][threadIdx.x]:}, write);
          ensures (\forall* int k; 0 <= k && k < 32; Perm({:As[threadIdx.y][k]:}, 1\32));
          ensures (\forall* int k; 0 <= k && k < 32; Perm({:2:Bs[k][threadIdx.x]:}, 1\32));
        @*/
        __syncthreads();

        // Multiply the two matrices together;
        // each thread computes one element
        // of the block sub-matrix
#pragma unroll

        /*@
          loop_invariant 0 <= k && k <= 32;
          loop_invariant tx == threadIdx.x && ty == threadIdx.y;
          loop_invariant (\forall* int j; 0 <= j && j < 32; Perm({:As[ty][j]:}, 1\32));
          loop_invariant (\forall* int j; 0 <= j && j < 32; Perm({:2:Bs[j][tx]:}, 1\32));
          decreases 32 - k;
        @*/
        for (int k = 0; k < BLOCK_SIZE; ++k) {
            Csub += As[ty][k] * Bs[k][tx];
        }

        // Synchronize to make sure that the preceding
        // computation is done before loading two new
        // sub-matrices of A and B in the next iteration
        /*@
          requires (\forall* int k; 0 <= k && k < 32; Perm({:As[threadIdx.y][k]:}, 1\32));
          requires (\forall* int k; 0 <= k && k < 32; Perm({:2:Bs[k][threadIdx.x]:}, 1\32));
          ensures Perm({:As[threadIdx.y][threadIdx.x]:}, write) ** Perm({:2:Bs[threadIdx.y][threadIdx.x]:}, write);
        @*/
        __syncthreads();
    }

    // Write the block sub-matrix to device memory;
    // each thread writes one element
    int c               = wB * BLOCK_SIZE * by + BLOCK_SIZE * bx;
    C[c + wB * ty + tx] = Csub;
}
