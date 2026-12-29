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

//:: cases CudaSamplesSimpleAttributesRace
//:: tool silicon
//:: verdict Fail

/* From NVIDIA/cuda-samples, cpp/0_Introduction/simpleAttributes/simpleAttributes.cu, with VerCors
 * annotations. The kernel, without the host code. Change: the shared variable hit is an array of
 * one element.
 *
 * The threads read and write random elements of the same arrays without atomic operations, which
 * is a data race. The sample only measures the cache, and does not use the result. VerCors reports
 * the first access that races: the read of hit in the condition of the loop, while other threads
 * of the block add to it.
 *
 * Use --opaque-bitwise-operators: the bit operations are then arithmetic on powers of two.
 */

#include <cstdint>
#include <cuda_runtime.h>

/*@
  extract_body
  kernel_dim 2;
  context blockDim.x == 32 && blockDim.y == 32;
  // tID is a number of 32 bits
  requires gridDim.x <= 65535 && gridDim.y == 1;
  context_everywhere data != NULL && dataSize > 0 && \pointer_length(data) == dataSize;
  context_everywhere trash != NULL && bigDataSize > 0 && \pointer_length(trash) == bigDataSize;
  // All threads use all of the memory, so only atomic operations can access it
  kernel_invariant (\forall* int j; 0 <= j && j < dataSize; Perm({:data[j]:}, write));
  kernel_invariant (\forall* int j; 0 <= j && j < bigDataSize; Perm({:trash[j]:}, write));
  kernel_invariant Perm(hit[0], write);
@*/
static __global__ void kernCacheSegmentTest(/*@unique<1>*/ int *data, int dataSize, /*@unique<2>*/ int *trash, int bigDataSize, int hitCount)
{
    __shared__ unsigned int hit[1];
    int                     row    = blockIdx.y * blockDim.y + threadIdx.y;
    int                     col    = blockIdx.x * blockDim.x + threadIdx.x;
    int                     tID    = row * blockDim.y + col;
    uint32_t                psRand = tID;

    atomicExch(&hit[0], 0);
    __syncthreads();
    /*@
      loop_invariant 0 <= psRand && psRand < 4294967296;
    @*/
    while (hit[0] < hitCount) {
        psRand ^= psRand << 13;
        psRand ^= psRand >> 17;
        psRand ^= psRand << 5;

        int idx = tID - psRand;
        if (idx < 0) {
            idx = -idx;
        }

        if ((tID % 2) == 0) {
            data[psRand % dataSize] = data[psRand % dataSize] + data[idx % dataSize];
        }
        else {
            trash[psRand % bigDataSize] = trash[psRand % bigDataSize] + trash[idx % bigDataSize];
        }

        atomicAdd(&hit[0], 1);
    }
}
