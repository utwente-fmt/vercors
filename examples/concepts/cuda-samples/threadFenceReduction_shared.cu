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

//:: cases CudaSamplesThreadFenceReductionShared
//:: tool silicon
//:: verdict Fail

/* From NVIDIA/cuda-samples, cpp/2_Concepts_and_Techniques/threadFenceReduction, with VerCors annotations:
 * the last pass of the option --multipass for 4 partial sums: one block of 2 threads.
 *
 * VerCors rejects this kernel. In reduceBlock a thread reads sdata[tid + i] with i = 16, 8, 4, .., also
 * when the block has fewer than 32 threads. The host gives such a block shared memory for 2 * threads
 * floats, here 4, so the thread reads outside its shared memory. With --multipass --maxblocks=1024 the
 * sample gets there and prints a wrong sum: 0.0659, where the CPU gives 0.0623 (tested on a GPU). With
 * the test "tid + i < blockDim.x" added to the if, the sum is right.
 *
 * Changes:
 * - reduceBlock and reduceBlocks are written out in the kernel, and the template arguments are filled in.
 * - The barriers of a tile of 32 threads (cg::sync(tile32)) are barriers of the whole block, since
 *   VerCors does not support tiles. So the proof does not cover that weaker synchronisation.
 * - VEC is unsigned, as the thread number it is combined with.
 */
#include <cooperative_groups.h>
#include <cuda_runtime.h>
namespace cg = cooperative_groups;

/*@
  extract_body
  kernel_dim 1;
  context blockDim.x == 2 && gridDim.x == 1;
  context_everywhere n == 4;
  context_everywhere g_idata != NULL && \pointer_length(g_idata) == 4;
  context_everywhere g_odata != NULL && \pointer_length(g_odata) == 4;
  context_everywhere g_idata == g_odata;
  context \shared_mem_size(sdata) == 4;
  context (\forall* int j; 0 <= j && j < 2; Perm({:g_idata[threadIdx.x + 2 * j + 4 * blockIdx.x]:}, write));
  requires Perm({:sdata[threadIdx.x]:}, write);
@*/
__global__ void reduceMultiPass(/*@unique<1>*/ const float *g_idata, /*@unique<1>*/ float *g_odata, unsigned int n)
{
    // Handle to thread block group
    cg::thread_block cta = cg::this_thread_block();
    extern __shared__ float sdata[];

    // perform first level of reduction,
    // reading from global memory, writing to shared memory
    unsigned int tid      = threadIdx.x;
    unsigned int i0       = blockIdx.x * (2 * 2) + threadIdx.x;
    unsigned int gridSize = 2 * 2 * gridDim.x;
    float        mySum    = 0;

    //@ ghost int m = 0;
    /*@
      loop_invariant 0 <= m && m <= 1 && gridSize == 4 && i0 == threadIdx.x + 4 * blockIdx.x + 4 * m;
      loop_invariant (\forall* int j; 0 <= j && j < 2; Perm({:g_idata[threadIdx.x + 2 * j + 4 * blockIdx.x]:}, write));
      decreases 1 - m;
    @*/
    while (i0 < n) {
        //@ assert {:g_idata[threadIdx.x + 2 * 0 + 4 * blockIdx.x]:} == g_idata[i0];
        mySum += g_idata[i0];
        //@ assert {:g_idata[threadIdx.x + 2 * 1 + 4 * blockIdx.x]:} == g_idata[i0 + 2];
        mySum += g_idata[i0 + 2];
        i0 += gridSize;
        //@ ghost m = m + 1;
    }

    // do reduction in shared mem
    sdata[tid] = mySum;
    /*@
      requires Perm({:sdata[threadIdx.x]:}, write);
      ensures threadIdx.x % 32 < 16 ==> Perm({:sdata[threadIdx.x]:}, write);
      ensures threadIdx.x % 32 < 16 ==> Perm({:sdata[threadIdx.x + 16]:}, write);
    @*/
    cg::sync(cta);

    const unsigned int VEC = 32;
    const int vid = tid & (VEC - 1);
    //@ assert vid == threadIdx.x % 32;

    float beta = mySum;
    float temp;

    /*@
      loop_invariant i == 16 || i == 8 || i == 4 || i == 2 || i == 1 || i == 0;
      loop_invariant threadIdx.x % 32 < i ==> Perm(sdata[threadIdx.x], write);
      loop_invariant threadIdx.x % 32 < i ==> Perm(sdata[threadIdx.x + i], write);
      loop_invariant i == 0 && threadIdx.x % 32 == 0 ==> Perm(sdata[threadIdx.x], write);
      decreases i;
    @*/
    for (int i = VEC / 2; i > 0; i >>= 1) {
        if (vid < i) {
            temp = sdata[tid + i];
            beta += temp;
            sdata[tid] = beta;
        }
        /*@
          requires i == 16 || i == 8 || i == 4 || i == 2 || i == 1;
          requires threadIdx.x % 32 < i ==> Perm({:sdata[threadIdx.x]:}, write);
          ensures threadIdx.x % 32 < i / 2 ==> Perm({:sdata[threadIdx.x]:}, write);
          ensures threadIdx.x % 32 < i / 2 ==> Perm({:sdata[threadIdx.x + i / 2]:}, write);
          ensures i == 1 && threadIdx.x % 32 == 0 ==> Perm({:sdata[threadIdx.x]:}, write);
        @*/
        cg::sync(cta);
    }
    /*@
      requires threadIdx.x % 32 == 0 ==> Perm({:sdata[threadIdx.x]:}, write);
      ensures threadIdx.x == 0 ==> (\forall* int k; 0 <= k && k < 1; Perm({:sdata[32 * k]:}, write));
    @*/
    cg::sync(cta);

    if (cta.thread_rank() == 0) {
        beta = 0;
        //@ ghost int k = 0;
        /*@
          loop_invariant 0 <= k && k <= 1 && i == 32 * k;
          loop_invariant (\forall* int k; 0 <= k && k < 1; Perm({:sdata[32 * k]:}, write));
          decreases 1 - k;
        @*/
        for (int i = 0; i < blockDim.x; i += VEC) {
            beta += sdata[i];
            //@ ghost k = k + 1;
        }
        //@ assert perm(sdata[32 * 0]) == write;
        sdata[0] = beta;
    }
    /*@
      context threadIdx.x == 0 ==> Perm(sdata[0], write);
    @*/
    cg::sync(cta);

    // write result for this block to global mem
    //@ assert tid == 0 ==> perm(g_idata[threadIdx.x + 2 * 0 + 4 * blockIdx.x]) == write;
    if (tid == 0)
        g_odata[blockIdx.x] = sdata[0];
}
