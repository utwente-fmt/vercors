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

//:: cases CudaSamplesGlobalToShmemPipelineFour
//:: tool silicon
//:: verdict Fail
// vercors-only: the functions of the pipeline have no body

/* From NVIDIA/cuda-samples, cpp/3_CUDA_Features/globalToShmemAsyncCopy/globalToShmemAsyncCopy.cu,
 * with VerCors annotations. The kernel MatrixMulAsyncCopyMultiStage, without the host code. It
 * loads parts (stages) of the matrices ahead, asynchronously, into 4 buffers in shared memory.
 *
 * Changes: the class cuda::pipeline is replaced by two numbers, and by functions with contracts for
 * cuda::memcpy_async and consumer_wait. The block size is a constant instead of a template
 * parameter, and variables of the outer loop are declared before it.
 *
 * Also changed: the condition of the inner loop has < instead of <=. The sample loads 5 stages into
 * 4 buffers (see globalToShmem_pipeline_original.cu), and here it is 4. That is still wrong: the
 * next iteration loads into the buffer of this one, which other threads may still read, since there
 * is no barrier in between. VerCors reports that. On a GPU, some elements of the product are wrong,
 * and other ones in every run. See globalToShmem_pipeline.cu.
 *
 * Use --no-infer-heap-context-into-frame and --no-dead-code-check, which save time.
 */

#include <cuda_runtime.h>

#define BLOCK_SIZE 16
#define maxPipelineStages 4

/*@
  // The given stage of the pipeline of this thread copies to dst
  resource copying(int stage, float* dst);

  // The stage from i on that uses buffer j
  requires 0 <= j && j < 4 && 0 <= i;
  ensures i <= \result && \result < i + 4 && \result % 4 == j;
  pure int stageIn(int j, int i) = i + (j - i % 4 + 4) % 4;
@*/

// cuda::pipeline<cuda::thread_scope_thread>. pipe[0] is the number of stages that the thread
// committed, and pipe[1] the number that it released.
//
// cuda::memcpy_async(dst, src, sizeof(float), pipe): the copy can happen at any time until the
// thread waited for its stage. So until then, the thread cannot use dst.
/*@
  context pipe != NULL && \pointer_length(pipe) == 2;
  context Perm(pipe[0], 1\2);
  context src != NULL && \pointer_length(src) >= 1;
  context Perm(src[0], 1\2048);
  requires dst != NULL && \pointer_length(dst) >= 1;
  requires Perm(dst[0], write);
  ensures pipe[0] == \old(pipe[0]);
  ensures copying(pipe[0], dst);
@*/
__device__ void memcpy_async(float *dst, /*@unique<4>*/ float *src, int *pipe);

// pipe.consumer_wait(): waits for the oldest stage that is not released. Then its copies are done.
/*@
  given float* dstA;
  given float* dstB;
  context pipe != NULL && \pointer_length(pipe) == 2;
  context Perm(pipe[0], 1\2) ** Perm(pipe[1], 1\2);
  requires pipe[1] < pipe[0];
  requires dstA != NULL && dstB != NULL && \pointer_length(dstA) >= 1 && \pointer_length(dstB) >= 1;
  requires copying(pipe[1], dstA) ** copying(pipe[1], dstB);
  ensures pipe[0] == \old(pipe[0]) && pipe[1] == \old(pipe[1]);
  ensures Perm(dstA[0], write) ** Perm(dstB[0], write);
@*/
__device__ void consumer_wait(int *pipe);

/*@
  extract_body
  kernel_dim 2;
  context blockDim.x == 16 && blockDim.y == 16;
  context gridDim.x == 2 && gridDim.y == 2;
  // A is 128 wide and 32 high, and B is 32 wide and 128 high
  context_everywhere wA == 128 && wB == 32;
  context_everywhere A != NULL && \pointer_length(A) == 4096;
  context_everywhere B != NULL && \pointer_length(B) == 4096;
  context_everywhere C != NULL && \pointer_length(C) == 1024;
  context (\forall* int k; 0 <= k && k < 4096; Perm({:A[k]:}, 1\2048));
  context (\forall* int k; 0 <= k && k < 4096; Perm({:B[k]:}, 1\2048));
  context Perm({:C[(blockIdx.y * 16 + threadIdx.y) * 32 + blockIdx.x * 16 + threadIdx.x]:}, write);
  requires Perm({:As[0][threadIdx.y][threadIdx.x]:}, write) ** Perm({:2:Bs[0][threadIdx.y][threadIdx.x]:}, write);
  requires Perm({:As[1][threadIdx.y][threadIdx.x]:}, write) ** Perm({:2:Bs[1][threadIdx.y][threadIdx.x]:}, write);
  requires Perm({:As[2][threadIdx.y][threadIdx.x]:}, write) ** Perm({:2:Bs[2][threadIdx.y][threadIdx.x]:}, write);
  requires Perm({:As[3][threadIdx.y][threadIdx.x]:}, write) ** Perm({:2:Bs[3][threadIdx.y][threadIdx.x]:}, write);
@*/
__global__ void MatrixMulAsyncCopyMultiStage(/*@unique<1>*/ float *C, /*@unique<2>*/ float *A, /*@unique<3>*/ float *B, int wA, int wB)
{
    // Declaration of the shared memory array As used to
    // store the sub-matrix of A for each stage
    __shared__ float As[maxPipelineStages][BLOCK_SIZE][BLOCK_SIZE];

    // Declaration of the shared memory array Bs used to
    // store the sub-matrix of B for each stage
    __shared__ float Bs[maxPipelineStages][BLOCK_SIZE][BLOCK_SIZE];

    float Csub = 0.0;

    // Index of the first sub-matrix of A processed by the block
    const int aBegin = wA * BLOCK_SIZE * blockIdx.y;

    // Index of the last sub-matrix of A processed by the block
    const int aEnd = aBegin + wA - 1;

    // Step size used to iterate through the sub-matrices of A
    int aStep = BLOCK_SIZE;

    // Index of the first sub-matrix of B processed by the block
    const int bBegin = BLOCK_SIZE * blockIdx.x;

    // Step size used to iterate through the sub-matrices of B
    int bStep = BLOCK_SIZE * wB;

    int pipe[2];
    pipe[0] = 0;
    pipe[1] = 0;

    int aStage = aBegin;
    int bStage = bBegin;
    int iStage = 0;
    int i = 0;

    // Loop over all the sub-matrices of A and B
    // required to compute the block sub-matrix
    /*@
      loop_invariant 0 <= i && i <= 8 && aStep == 16 && bStep == 512;
      loop_invariant aBegin == 2048 * blockIdx.y && aEnd == aBegin + 127 && bBegin == 16 * blockIdx.x;
      loop_invariant a == aBegin + 16 * i && b == bBegin + 512 * i;
      loop_invariant i <= iStage && iStage <= 8 && iStage <= i + 3;
      loop_invariant aStage == aBegin + 16 * iStage && bStage == bBegin + 512 * iStage;
      loop_invariant Perm(pipe[0], write) ** Perm(pipe[1], write);
      loop_invariant pipe[0] == iStage && pipe[1] == i;
      loop_invariant (\forall* int k; 0 <= k && k < 4096; Perm({:A[k]:}, 1\2048));
      loop_invariant (\forall* int k; 0 <= k && k < 4096; Perm({:B[k]:}, 1\2048));
      loop_invariant Perm({:C[(blockIdx.y * 16 + threadIdx.y) * 32 + blockIdx.x * 16 + threadIdx.x]:}, write);
      loop_invariant stageIn(0, i) < iStage ==> copying(stageIn(0, i), &As[0][threadIdx.y][threadIdx.x]) ** copying(stageIn(0, i), &Bs[0][threadIdx.y][threadIdx.x]);
      loop_invariant stageIn(0, i) >= iStage && !(i > 0 && stageIn(0, i) == i + 3) ==> Perm({:As[0][threadIdx.y][threadIdx.x]:}, write) ** Perm({:2:Bs[0][threadIdx.y][threadIdx.x]:}, write);
      loop_invariant i > 0 && stageIn(0, i) == i + 3 ==> (\forall* int k; 0 <= k && k < 16; Perm({:As[0][threadIdx.y][k]:}, 1\16));
      loop_invariant i > 0 && stageIn(0, i) == i + 3 ==> (\forall* int k; 0 <= k && k < 16; Perm({:Bs[0][k][threadIdx.x]:}, 1\16));
      loop_invariant stageIn(1, i) < iStage ==> copying(stageIn(1, i), &As[1][threadIdx.y][threadIdx.x]) ** copying(stageIn(1, i), &Bs[1][threadIdx.y][threadIdx.x]);
      loop_invariant stageIn(1, i) >= iStage && !(i > 0 && stageIn(1, i) == i + 3) ==> Perm({:As[1][threadIdx.y][threadIdx.x]:}, write) ** Perm({:2:Bs[1][threadIdx.y][threadIdx.x]:}, write);
      loop_invariant i > 0 && stageIn(1, i) == i + 3 ==> (\forall* int k; 0 <= k && k < 16; Perm({:As[1][threadIdx.y][k]:}, 1\16));
      loop_invariant i > 0 && stageIn(1, i) == i + 3 ==> (\forall* int k; 0 <= k && k < 16; Perm({:Bs[1][k][threadIdx.x]:}, 1\16));
      loop_invariant stageIn(2, i) < iStage ==> copying(stageIn(2, i), &As[2][threadIdx.y][threadIdx.x]) ** copying(stageIn(2, i), &Bs[2][threadIdx.y][threadIdx.x]);
      loop_invariant stageIn(2, i) >= iStage && !(i > 0 && stageIn(2, i) == i + 3) ==> Perm({:As[2][threadIdx.y][threadIdx.x]:}, write) ** Perm({:2:Bs[2][threadIdx.y][threadIdx.x]:}, write);
      loop_invariant i > 0 && stageIn(2, i) == i + 3 ==> (\forall* int k; 0 <= k && k < 16; Perm({:As[2][threadIdx.y][k]:}, 1\16));
      loop_invariant i > 0 && stageIn(2, i) == i + 3 ==> (\forall* int k; 0 <= k && k < 16; Perm({:Bs[2][k][threadIdx.x]:}, 1\16));
      loop_invariant stageIn(3, i) < iStage ==> copying(stageIn(3, i), &As[3][threadIdx.y][threadIdx.x]) ** copying(stageIn(3, i), &Bs[3][threadIdx.y][threadIdx.x]);
      loop_invariant stageIn(3, i) >= iStage && !(i > 0 && stageIn(3, i) == i + 3) ==> Perm({:As[3][threadIdx.y][threadIdx.x]:}, write) ** Perm({:2:Bs[3][threadIdx.y][threadIdx.x]:}, write);
      loop_invariant i > 0 && stageIn(3, i) == i + 3 ==> (\forall* int k; 0 <= k && k < 16; Perm({:As[3][threadIdx.y][k]:}, 1\16));
      loop_invariant i > 0 && stageIn(3, i) == i + 3 ==> (\forall* int k; 0 <= k && k < 16; Perm({:Bs[3][k][threadIdx.x]:}, 1\16));
      decreases 8 - i;
    @*/
    for (int a = aBegin, b = bBegin; a <= aEnd; a += aStep, b += bStep) {
        // Load the matrices from device memory to shared memory; each thread loads
        // one element of each matrix
        /*@
          loop_invariant i <= iStage && iStage <= 8 && iStage <= i + 4;
          loop_invariant aStage == aBegin + 16 * iStage && bStage == bBegin + 512 * iStage;
          loop_invariant Perm(pipe[0], write) ** Perm(pipe[1], write);
          loop_invariant pipe[0] == iStage && pipe[1] == i;
          loop_invariant (\forall* int k; 0 <= k && k < 4096; Perm({:A[k]:}, 1\2048));
          loop_invariant (\forall* int k; 0 <= k && k < 4096; Perm({:B[k]:}, 1\2048));
          loop_invariant stageIn(0, i) < iStage ==> copying(stageIn(0, i), &As[0][threadIdx.y][threadIdx.x]) ** copying(stageIn(0, i), &Bs[0][threadIdx.y][threadIdx.x]);
          loop_invariant stageIn(0, i) >= iStage && !(i > 0 && stageIn(0, i) == i + 3) ==> Perm({:As[0][threadIdx.y][threadIdx.x]:}, write) ** Perm({:2:Bs[0][threadIdx.y][threadIdx.x]:}, write);
          loop_invariant i > 0 && stageIn(0, i) == i + 3 ==> (\forall* int k; 0 <= k && k < 16; Perm({:As[0][threadIdx.y][k]:}, 1\16));
          loop_invariant i > 0 && stageIn(0, i) == i + 3 ==> (\forall* int k; 0 <= k && k < 16; Perm({:Bs[0][k][threadIdx.x]:}, 1\16));
          loop_invariant stageIn(1, i) < iStage ==> copying(stageIn(1, i), &As[1][threadIdx.y][threadIdx.x]) ** copying(stageIn(1, i), &Bs[1][threadIdx.y][threadIdx.x]);
          loop_invariant stageIn(1, i) >= iStage && !(i > 0 && stageIn(1, i) == i + 3) ==> Perm({:As[1][threadIdx.y][threadIdx.x]:}, write) ** Perm({:2:Bs[1][threadIdx.y][threadIdx.x]:}, write);
          loop_invariant i > 0 && stageIn(1, i) == i + 3 ==> (\forall* int k; 0 <= k && k < 16; Perm({:As[1][threadIdx.y][k]:}, 1\16));
          loop_invariant i > 0 && stageIn(1, i) == i + 3 ==> (\forall* int k; 0 <= k && k < 16; Perm({:Bs[1][k][threadIdx.x]:}, 1\16));
          loop_invariant stageIn(2, i) < iStage ==> copying(stageIn(2, i), &As[2][threadIdx.y][threadIdx.x]) ** copying(stageIn(2, i), &Bs[2][threadIdx.y][threadIdx.x]);
          loop_invariant stageIn(2, i) >= iStage && !(i > 0 && stageIn(2, i) == i + 3) ==> Perm({:As[2][threadIdx.y][threadIdx.x]:}, write) ** Perm({:2:Bs[2][threadIdx.y][threadIdx.x]:}, write);
          loop_invariant i > 0 && stageIn(2, i) == i + 3 ==> (\forall* int k; 0 <= k && k < 16; Perm({:As[2][threadIdx.y][k]:}, 1\16));
          loop_invariant i > 0 && stageIn(2, i) == i + 3 ==> (\forall* int k; 0 <= k && k < 16; Perm({:Bs[2][k][threadIdx.x]:}, 1\16));
          loop_invariant stageIn(3, i) < iStage ==> copying(stageIn(3, i), &As[3][threadIdx.y][threadIdx.x]) ** copying(stageIn(3, i), &Bs[3][threadIdx.y][threadIdx.x]);
          loop_invariant stageIn(3, i) >= iStage && !(i > 0 && stageIn(3, i) == i + 3) ==> Perm({:As[3][threadIdx.y][threadIdx.x]:}, write) ** Perm({:2:Bs[3][threadIdx.y][threadIdx.x]:}, write);
          loop_invariant i > 0 && stageIn(3, i) == i + 3 ==> (\forall* int k; 0 <= k && k < 16; Perm({:As[3][threadIdx.y][k]:}, 1\16));
          loop_invariant i > 0 && stageIn(3, i) == i + 3 ==> (\forall* int k; 0 <= k && k < 16; Perm({:Bs[3][k][threadIdx.x]:}, 1\16));
          decreases 8 - iStage;
        @*/
        for (; aStage <= aEnd && aStage < a + aStep * maxPipelineStages; aStage += aStep, bStage += bStep) {
            // Rotating buffer
            const int j = iStage % maxPipelineStages;
            //@ assert j == 0 || j == 1 || j == 2 || j == 3;
            //@ assert stageIn(j, i) == (iStage < i + 4 ? iStage : iStage - 4);

            memcpy_async(&As[j][threadIdx.y][threadIdx.x], &A[aStage + wA * threadIdx.y + threadIdx.x], pipe);
            memcpy_async(&Bs[j][threadIdx.y][threadIdx.x], &B[bStage + wB * threadIdx.y + threadIdx.x], pipe);

            pipe[0]++; // pipe.producer_commit();
            iStage++;
        }

        const int j = i % maxPipelineStages;
        //@ assert stageIn(j, i) == i && (j == 0 || j == 1 || j == 2 || j == 3);
        consumer_wait(pipe) /*@ given {dstA = &As[j][threadIdx.y][threadIdx.x], dstB = &Bs[j][threadIdx.y][threadIdx.x]} @*/;

        // The buffer that was used in the iteration before
        //@ ghost int last = (i + 3) % 4;

        // Synchronize to make sure the matrices are loaded
        /*@
          requires 0 <= i && j == i % 4 && last == (i + 3) % 4;
          requires Perm({:As[j][threadIdx.y][threadIdx.x]:}, write) ** Perm({:2:Bs[j][threadIdx.y][threadIdx.x]:}, write);
          requires i > 0 ==> (\forall* int k; 0 <= k && k < 16; Perm({:As[last][threadIdx.y][k]:}, 1\16));
          requires i > 0 ==> (\forall* int k; 0 <= k && k < 16; Perm({:Bs[last][k][threadIdx.x]:}, 1\16));
          ensures (\forall* int k; 0 <= k && k < 16; Perm({:As[j][threadIdx.y][k]:}, 1\16));
          ensures (\forall* int k; 0 <= k && k < 16; Perm({:Bs[j][k][threadIdx.x]:}, 1\16));
          ensures i > 0 ==> Perm({:As[last][threadIdx.y][threadIdx.x]:}, write) ** Perm({:2:Bs[last][threadIdx.y][threadIdx.x]:}, write);
        @*/
        __syncthreads();

        // Multiply the two matrices together;
        // each thread computes one element
        // of the block sub-matrix
        /*@
          loop_invariant 0 <= k && k <= 16;
          loop_invariant (\forall* int k; 0 <= k && k < 16; Perm({:As[j][threadIdx.y][k]:}, 1\16));
          loop_invariant (\forall* int k; 0 <= k && k < 16; Perm({:Bs[j][k][threadIdx.x]:}, 1\16));
          decreases 16 - k;
        @*/
        for (int k = 0; k < BLOCK_SIZE; ++k) {
            Csub += As[j][threadIdx.y][k] * Bs[j][k][threadIdx.x];
        }

        pipe[1]++; // pipe.consumer_release();
        i++;
        // The next iteration is loading to a different buffer.
    }

    // Write the block sub-matrix to device memory;
    // each thread writes four element
    int c                                 = wB * BLOCK_SIZE * blockIdx.y + BLOCK_SIZE * blockIdx.x;
    C[c + wB * threadIdx.y + threadIdx.x] = Csub;
}
