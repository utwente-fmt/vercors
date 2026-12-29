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

//:: cases CudaSamplesGlobalToShmemIndex
//:: tool silicon
//:: verdict Fail

/* From NVIDIA/cuda-samples, cpp/3_CUDA_Features/globalToShmemAsyncCopy/globalToShmemAsyncCopy.cu,
 * with VerCors annotations. The kernel MatrixMulNaiveLargeChunk, without the host code.
 *
 * Changes: the block size is a constant instead of a template parameter, and four elements are
 * copied one by one instead of as a float4. The sizes of the matrices are an example of sizes that can be
 * given on the command line (-wA=64 -hA=128 -wB=32 -hB=64).
 *
 * The kernel loads the elements of B with the index of A. So it computes a wrong product. The host
 * of the sample does not notice, since all elements of a matrix are the same there. For these sizes,
 * the index is also outside B, which VerCors reports. See globalToShmem_fixed.cu.
 */

#include <cuda_runtime.h>

#define BLOCK_SIZE 16

/*@
  extract_body
  kernel_dim 2;
  context blockDim.x == 16 && blockDim.y == 16;
  context gridDim.x == 2 && gridDim.y == 8;
  // A is 64 wide and 128 high, and B is 32 wide and 64 high
  context_everywhere wA == 64 && wB == 32;
  context_everywhere A != NULL && \pointer_length(A) == 8192;
  context_everywhere B != NULL && \pointer_length(B) == 2048;
  context_everywhere C != NULL && \pointer_length(C) == 4096;
  context (\forall* int i; 0 <= i && i < 8192; Perm({:A[i]:}, 1\8192));
  context (\forall* int i; 0 <= i && i < 2048; Perm({:B[i]:}, 1\8192));
  context Perm({:C[(blockIdx.y * 16 + threadIdx.y) * 32 + blockIdx.x * 16 + threadIdx.x]:}, write);
  requires (\forall* int j; 0 <= j && j < 16 && threadIdx.x == j / 4; Perm({:As[threadIdx.y][j]:}, write));
  requires (\forall* int j; 0 <= j && j < 16 && threadIdx.x == j / 4; Perm({:Bs[threadIdx.y][j]:}, write));
@*/
__global__ void MatrixMulNaiveLargeChunk(/*@unique<1>*/ float *C, /*@unique<2>*/ float *A, /*@unique<3>*/ float *B, int wA, int wB)
{
    // Declaration of the shared memory array As used to
    // store the sub-matrix of A
    __shared__ float As[BLOCK_SIZE][BLOCK_SIZE];

    // Declaration of the shared memory array Bs used to
    // store the sub-matrix of B
    __shared__ float Bs[BLOCK_SIZE][BLOCK_SIZE];

    int t4x = threadIdx.x * 4;

    // Index of the first sub-matrix of A processed by the block
    int aBegin = wA * BLOCK_SIZE * blockIdx.y;

    // Index of the last sub-matrix of A processed by the block
    int aEnd = aBegin + wA - 1;

    // Step size used to iterate through the sub-matrices of A
    int aStep = BLOCK_SIZE;

    // Index of the first sub-matrix of B processed by the block
    int bBegin = BLOCK_SIZE * blockIdx.x;

    // Step size used to iterate through the sub-matrices of B
    int bStep = BLOCK_SIZE * wB;

    // Csub is used to store the element of the block sub-matrix
    // that is computed by the thread
    float Csub = 0;

    // Loop over all the sub-matrices of A and B
    // required to compute the block sub-matrix
    /*@
      loop_invariant aBegin == 1024 * blockIdx.y && aEnd == aBegin + 63 && aStep == 16;
      loop_invariant bBegin == 16 * blockIdx.x && bStep == 512 && t4x == 4 * threadIdx.x;
      loop_invariant aBegin <= a && a <= aBegin + 64 && (a - aBegin) % 16 == 0;
      loop_invariant b == bBegin + (a - aBegin) * 32;
      loop_invariant (\forall* int i; 0 <= i && i < 8192; Perm({:A[i]:}, 1\8192));
      loop_invariant (\forall* int i; 0 <= i && i < 2048; Perm({:B[i]:}, 1\8192));
      loop_invariant Perm({:C[(blockIdx.y * 16 + threadIdx.y) * 32 + blockIdx.x * 16 + threadIdx.x]:}, write);
      loop_invariant (\forall* int j; 0 <= j && j < 16 && threadIdx.x == j / 4; Perm({:As[threadIdx.y][j]:}, write));
      loop_invariant (\forall* int j; 0 <= j && j < 16 && threadIdx.x == j / 4; Perm({:Bs[threadIdx.y][j]:}, write));
      decreases aBegin + 64 - a;
    @*/
    for (int a = aBegin, b = bBegin; a <= aEnd; a += aStep, b += bStep) {
        // Load the matrices from device memory
        // to shared memory;

        // One fourth of the threads load four elements of each matrix
        if (t4x < BLOCK_SIZE) {
            //@ assert perm(As[threadIdx.y][t4x + 0]) == write;
            //@ assert perm(As[threadIdx.y][t4x + 1]) == write;
            //@ assert perm(As[threadIdx.y][t4x + 2]) == write;
            //@ assert perm(As[threadIdx.y][t4x + 3]) == write;
            //@ assert perm(Bs[threadIdx.y][t4x + 0]) == write;
            //@ assert perm(Bs[threadIdx.y][t4x + 1]) == write;
            //@ assert perm(Bs[threadIdx.y][t4x + 2]) == write;
            //@ assert perm(Bs[threadIdx.y][t4x + 3]) == write;
            As[threadIdx.y][t4x + 0] = A[a + wA * threadIdx.y + t4x + 0];
            As[threadIdx.y][t4x + 1] = A[a + wA * threadIdx.y + t4x + 1];
            As[threadIdx.y][t4x + 2] = A[a + wA * threadIdx.y + t4x + 2];
            As[threadIdx.y][t4x + 3] = A[a + wA * threadIdx.y + t4x + 3];
            Bs[threadIdx.y][t4x + 0] = B[a + wA * threadIdx.y + t4x + 0];
            Bs[threadIdx.y][t4x + 1] = B[a + wA * threadIdx.y + t4x + 1];
            Bs[threadIdx.y][t4x + 2] = B[a + wA * threadIdx.y + t4x + 2];
            Bs[threadIdx.y][t4x + 3] = B[a + wA * threadIdx.y + t4x + 3];
        }

        // Synchronize to make sure the matrices are loaded
        /*@
          requires (\forall* int j; 0 <= j && j < 16 && threadIdx.x == j / 4; Perm({:As[threadIdx.y][j]:}, write));
          requires (\forall* int j; 0 <= j && j < 16 && threadIdx.x == j / 4; Perm({:Bs[threadIdx.y][j]:}, write));
          ensures (\forall* int k; 0 <= k && k < 16; Perm({:As[threadIdx.y][k]:}, 1\16));
          ensures (\forall* int k; 0 <= k && k < 16; Perm({:Bs[k][threadIdx.x]:}, 1\16));
        @*/
        __syncthreads();

        // Multiply the two matrices together;
        // each thread computes one element
        // of the block sub-matrix
        /*@
          loop_invariant 0 <= k && k <= 16;
          loop_invariant (\forall* int k; 0 <= k && k < 16; Perm({:As[threadIdx.y][k]:}, 1\16));
          loop_invariant (\forall* int k; 0 <= k && k < 16; Perm({:Bs[k][threadIdx.x]:}, 1\16));
          decreases 16 - k;
        @*/
        for (int k = 0; k < BLOCK_SIZE; ++k) {
            Csub += As[threadIdx.y][k] * Bs[k][threadIdx.x];
        }

        // Synchronize to make sure that the preceding
        // computation is done before loading two new
        // sub-matrices of A and B in the next iteration
        /*@
          requires (\forall* int k; 0 <= k && k < 16; Perm({:As[threadIdx.y][k]:}, 1\16));
          requires (\forall* int k; 0 <= k && k < 16; Perm({:Bs[k][threadIdx.x]:}, 1\16));
          ensures (\forall* int j; 0 <= j && j < 16 && threadIdx.x == j / 4; Perm({:As[threadIdx.y][j]:}, write));
          ensures (\forall* int j; 0 <= j && j < 16 && threadIdx.x == j / 4; Perm({:Bs[threadIdx.y][j]:}, write));
        @*/
        __syncthreads();
    }

    // Write the block sub-matrix to device memory;
    // each thread writes one element
    int c                                 = wB * BLOCK_SIZE * blockIdx.y + BLOCK_SIZE * blockIdx.x;
    C[c + wB * threadIdx.y + threadIdx.x] = Csub;
}
