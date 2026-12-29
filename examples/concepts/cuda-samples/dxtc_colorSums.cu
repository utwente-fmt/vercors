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

//:: cases CudaSamplesDxtcColorSums
//:: tool silicon
//:: verdict Pass

/* From NVIDIA/cuda-samples, cpp/5_Domain_Specific/dxtc/CudaMath.h, with VerCors annotations: the
 * function colorSums, with a small kernel to call it. Changes: the group of 16 threads is a block
 * instead of a tile, and += on float3 is written for each member.
 * Also, a barrier is added between the read of the other element and the write, because the sample
 * has a data race there (see dxtc_colorSums_race.cu).
 *
 * Verified: memory safety and race freedom.
 */

#include <cooperative_groups.h>
#include <cuda_runtime.h>

namespace cg = cooperative_groups;

inline __device__ void colorSums(const float3 *colors, float3 *sums, cg::thread_block tile)
{
    const int idx = threadIdx.x;

    sums[idx] = colors[idx];
    /*@
      requires Perm({:sums[threadIdx.x].x:}, write) ** Perm({:sums[threadIdx.x].y:}, write) ** Perm({:sums[threadIdx.x].z:}, write);
      ensures (\forall* int k; 0 <= k && k < 16; Perm({:sums[k].x:}, 1\16) ** Perm({:sums[k].y:}, 1\16) ** Perm({:sums[k].z:}, 1\16));
    @*/
    cg::sync(tile);
    float x8 = sums[idx ^ 8].x;
    float y8 = sums[idx ^ 8].y;
    float z8 = sums[idx ^ 8].z;
    /*@
      requires (\forall* int k; 0 <= k && k < 16; Perm({:sums[k].x:}, 1\16) ** Perm({:sums[k].y:}, 1\16) ** Perm({:sums[k].z:}, 1\16));
      ensures Perm({:sums[threadIdx.x].x:}, write) ** Perm({:sums[threadIdx.x].y:}, write) ** Perm({:sums[threadIdx.x].z:}, write);
    @*/
    cg::sync(tile);
    sums[idx].x += x8;
    sums[idx].y += y8;
    sums[idx].z += z8;
    /*@
      requires Perm({:sums[threadIdx.x].x:}, write) ** Perm({:sums[threadIdx.x].y:}, write) ** Perm({:sums[threadIdx.x].z:}, write);
      ensures (\forall* int k; 0 <= k && k < 16; Perm({:sums[k].x:}, 1\16) ** Perm({:sums[k].y:}, 1\16) ** Perm({:sums[k].z:}, 1\16));
    @*/
    cg::sync(tile);
    float x4 = sums[idx ^ 4].x;
    float y4 = sums[idx ^ 4].y;
    float z4 = sums[idx ^ 4].z;
    /*@
      requires (\forall* int k; 0 <= k && k < 16; Perm({:sums[k].x:}, 1\16) ** Perm({:sums[k].y:}, 1\16) ** Perm({:sums[k].z:}, 1\16));
      ensures Perm({:sums[threadIdx.x].x:}, write) ** Perm({:sums[threadIdx.x].y:}, write) ** Perm({:sums[threadIdx.x].z:}, write);
    @*/
    cg::sync(tile);
    sums[idx].x += x4;
    sums[idx].y += y4;
    sums[idx].z += z4;
    /*@
      requires Perm({:sums[threadIdx.x].x:}, write) ** Perm({:sums[threadIdx.x].y:}, write) ** Perm({:sums[threadIdx.x].z:}, write);
      ensures (\forall* int k; 0 <= k && k < 16; Perm({:sums[k].x:}, 1\16) ** Perm({:sums[k].y:}, 1\16) ** Perm({:sums[k].z:}, 1\16));
    @*/
    cg::sync(tile);
    float x2 = sums[idx ^ 2].x;
    float y2 = sums[idx ^ 2].y;
    float z2 = sums[idx ^ 2].z;
    /*@
      requires (\forall* int k; 0 <= k && k < 16; Perm({:sums[k].x:}, 1\16) ** Perm({:sums[k].y:}, 1\16) ** Perm({:sums[k].z:}, 1\16));
      ensures Perm({:sums[threadIdx.x].x:}, write) ** Perm({:sums[threadIdx.x].y:}, write) ** Perm({:sums[threadIdx.x].z:}, write);
    @*/
    cg::sync(tile);
    sums[idx].x += x2;
    sums[idx].y += y2;
    sums[idx].z += z2;
    /*@
      requires Perm({:sums[threadIdx.x].x:}, write) ** Perm({:sums[threadIdx.x].y:}, write) ** Perm({:sums[threadIdx.x].z:}, write);
      ensures (\forall* int k; 0 <= k && k < 16; Perm({:sums[k].x:}, 1\16) ** Perm({:sums[k].y:}, 1\16) ** Perm({:sums[k].z:}, 1\16));
    @*/
    cg::sync(tile);
    float x1 = sums[idx ^ 1].x;
    float y1 = sums[idx ^ 1].y;
    float z1 = sums[idx ^ 1].z;
    /*@
      requires (\forall* int k; 0 <= k && k < 16; Perm({:sums[k].x:}, 1\16) ** Perm({:sums[k].y:}, 1\16) ** Perm({:sums[k].z:}, 1\16));
      ensures Perm({:sums[threadIdx.x].x:}, write) ** Perm({:sums[threadIdx.x].y:}, write) ** Perm({:sums[threadIdx.x].z:}, write);
    @*/
    cg::sync(tile);
    sums[idx].x += x1;
    sums[idx].y += y1;
    sums[idx].z += z1;
}

/*@
  extract_body
  kernel_dim 1;
  context blockDim.x == 16;
  requires Perm({:colors[threadIdx.x].x:}, write) ** Perm({:colors[threadIdx.x].y:}, write) ** Perm({:colors[threadIdx.x].z:}, write);
  requires Perm({:sums[threadIdx.x].x:}, write) ** Perm({:sums[threadIdx.x].y:}, write) ** Perm({:sums[threadIdx.x].z:}, write);
@*/
__global__ void test()
{
    __shared__ float3 colors[16];
    __shared__ float3 sums[16];

    cg::thread_block tile = cg::this_thread_block();

    colors[threadIdx.x] = make_float3(1.0f, 1.0f, 1.0f);
    colorSums(colors, sums, tile);
}
