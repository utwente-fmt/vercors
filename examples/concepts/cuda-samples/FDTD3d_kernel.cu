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

//:: cases CudaSamplesFDTD3dKernel
//:: tool silicon
//:: verdict Pass

/* From NVIDIA/cuda-samples, cpp/5_Domain_Specific/FDTD3d/inc/FDTD3dGPUKernel.cuh, with VerCors
 * annotations. The kernel, with unchanged code. The host is in FDTD3d.cu.
 *
 * Verified: memory safety and race freedom, for a volume of 384 x 384 x 128 and blocks of
 * 32 x 16 threads. (For these sizes, no thread is outside the volume, so the test runs with
 * --no-dead-code-check for the conditions about that.)
 */

#include <cooperative_groups.h>
#include <cuda_runtime.h>

namespace cg = cooperative_groups;

#define k_blockDimX    32
#define k_blockDimMaxY 16

// Note: If you change the RADIUS, you should also change the unrolling below
#define RADIUS 4

__constant__ float stencil[RADIUS + 1];

/*@
  extract_body
  kernel_dim 2;
  context blockDim.x == 32 && blockDim.y == 16 && gridDim.x == 12 && gridDim.y == 24;
  context_everywhere dimx == 384 && dimy == 384 && dimz == 128;
  context_everywhere output != NULL && \pointer_length(output) == 20898304;
  context_everywhere input != NULL && \pointer_length(input) == 20898304;
  context (\forall* int k; 0 <= k && k < 20898304; Perm({:input[k]:}, 1\1048576));
  context (\forall* int k; 0 <= k && k < 5; Perm({:stencil[k]:}, 1\1048576));
  context (\forall* int z; 0 <= z && z < 128; Perm({:output[616228 + threadIdx.x + 32 * blockIdx.x + 392 * threadIdx.y + 6272 * blockIdx.y + 153664 * z]:}, write));
  requires (\forall* int r, int c; 0 <= r && r < 24 && 0 <= c && c < 40 && ((4 <= r && r < 20) || (4 <= c && c < 36)); Perm({:tile[r][c]:}, 1\512));
@*/
__global__ void
FiniteDifferencesKernel(/*@unique<1>*/ float *output, /*@unique<1>*/ const float *input, const int dimx, const int dimy, const int dimz)
{
    bool      validr = true;
    bool      validw = true;
    const int gtidx  = blockIdx.x * blockDim.x + threadIdx.x;
    const int gtidy  = blockIdx.y * blockDim.y + threadIdx.y;
    const int ltidx  = threadIdx.x;
    const int ltidy  = threadIdx.y;
    const int workx  = blockDim.x;
    const int worky  = blockDim.y;
    // Handle to thread block group
    cg::thread_block cta = cg::this_thread_block();
    __shared__ float tile[k_blockDimMaxY + 2 * RADIUS][k_blockDimX + 2 * RADIUS];

    const int stride_y = dimx + 2 * RADIUS;
    const int stride_z = stride_y * (dimy + 2 * RADIUS);
    //@ assert stride_y == 392 && stride_z == 153664;

    int inputIndex  = 0;
    int outputIndex = 0;

    // Advance inputIndex to start of inner volume
    inputIndex += RADIUS * stride_y + RADIUS;

    // Advance inputIndex to target element
    inputIndex += gtidy * stride_y + gtidx;
    //@ ghost int base = 1572 + 392 * gtidy + gtidx;
    //@ assert inputIndex == base;

    float infront[RADIUS];
    float behind[RADIUS];
    float current;

    const int tx = ltidx + RADIUS;
    const int ty = ltidy + RADIUS;

    // Check in bounds
    if ((gtidx >= dimx + RADIUS) || (gtidy >= dimy + RADIUS))
        validr = false;

    if ((gtidx >= dimx) || (gtidy >= dimy))
        validw = false;

    // Preload the "infront" and "behind" data
    /*@
      loop_invariant -1 <= i && i <= 2 && inputIndex == base + (2 - i) * 153664;
      loop_invariant behind != NULL && \pointer_length(behind) == 4;
      loop_invariant (\forall* int k; 0 <= k && k < 4; Perm({:behind[k]:}, write));
      loop_invariant (\forall* int k; 0 <= k && k < 20898304; Perm({:input[k]:}, 1\1048576));
      decreases i + 1;
    @*/
    for (int i = RADIUS - 2; i >= 0; i--) {
        if (validr)
            behind[i] = input[inputIndex];

        inputIndex += stride_z;
    }

    if (validr)
        current = input[inputIndex];

    outputIndex = inputIndex;
    inputIndex += stride_z;

    /*@
      loop_invariant 0 <= i && i <= 4 && inputIndex == base + (4 + i) * 153664;
      loop_invariant infront != NULL && \pointer_length(infront) == 4;
      loop_invariant (\forall* int k; 0 <= k && k < 4; Perm({:infront[k]:}, write));
      loop_invariant (\forall* int k; 0 <= k && k < 20898304; Perm({:input[k]:}, 1\1048576));
      decreases 4 - i;
    @*/
    for (int i = 0; i < RADIUS; i++) {
        if (validr)
            infront[i] = input[inputIndex];

        inputIndex += stride_z;
    }

// Step through the xy-planes
#pragma unroll 9

    /*@
      loop_invariant 0 <= iz && iz <= 128;
      loop_invariant inputIndex == base + (8 + iz) * 153664 && outputIndex == base + (3 + iz) * 153664;
      loop_invariant infront != NULL && \pointer_length(infront) == 4 && behind != NULL && \pointer_length(behind) == 4;
      loop_invariant (\forall* int k; 0 <= k && k < 4; Perm({:infront[k]:}, write)) ** (\forall* int k; 0 <= k && k < 4; Perm({:behind[k]:}, write));
      loop_invariant (\forall* int k; 0 <= k && k < 20898304; Perm({:input[k]:}, 1\1048576));
      loop_invariant (\forall* int k; 0 <= k && k < 5; Perm({:stencil[k]:}, 1\1048576));
      loop_invariant (\forall* int z; 0 <= z && z < 128; Perm({:output[616228 + threadIdx.x + 32 * blockIdx.x + 392 * threadIdx.y + 6272 * blockIdx.y + 153664 * z]:}, write));
      loop_invariant (\forall* int r, int c; 0 <= r && r < 24 && 0 <= c && c < 40 && ((4 <= r && r < 20) || (4 <= c && c < 36)); Perm({:tile[r][c]:}, 1\512));
      decreases 128 - iz;
    @*/
    for (int iz = 0; iz < dimz; iz++) {
        // Advance the slice (move the thread-front)
        /*@
          loop_invariant 0 <= i && i <= 3;
          loop_invariant behind != NULL && \pointer_length(behind) == 4;
          loop_invariant (\forall* int k; 0 <= k && k < 4; Perm({:behind[k]:}, write));
          decreases i;
        @*/
        for (int i = RADIUS - 1; i > 0; i--)
            behind[i] = behind[i - 1];

        behind[0] = current;
        current   = infront[0];
#pragma unroll 4

        /*@
          loop_invariant 0 <= i && i <= 3;
          loop_invariant infront != NULL && \pointer_length(infront) == 4;
          loop_invariant (\forall* int k; 0 <= k && k < 4; Perm({:infront[k]:}, write));
          decreases 3 - i;
        @*/
        for (int i = 0; i < RADIUS - 1; i++)
            infront[i] = infront[i + 1];

        if (validr)
            infront[RADIUS - 1] = input[inputIndex];

        inputIndex += stride_z;
        outputIndex += stride_z;
        /*@
          requires (\forall* int r, int c; 0 <= r && r < 24 && 0 <= c && c < 40 && ((4 <= r && r < 20) || (4 <= c && c < 36)); Perm({:tile[r][c]:}, 1\512));
          ensures Perm({:tile[threadIdx.y + 4][threadIdx.x + 4]:}, write);
          ensures threadIdx.y < 4 ==> Perm({:tile[threadIdx.y][threadIdx.x + 4]:}, write);
          ensures threadIdx.y < 4 ==> Perm({:tile[threadIdx.y + 20][threadIdx.x + 4]:}, write);
          ensures threadIdx.x < 4 ==> Perm({:tile[threadIdx.y + 4][threadIdx.x]:}, write);
          ensures threadIdx.x < 4 ==> Perm({:tile[threadIdx.y + 4][threadIdx.x + 36]:}, write);
        @*/
        cg::sync(cta);

        // Note that for the work items on the boundary of the problem, the
        // supplied index when reading the halo (below) may wrap to the
        // previous/next row or even the previous/next xy-plane. This is
        // acceptable since a) we disable the output write for these work
        // items and b) there is at least one xy-plane before/after the
        // current plane, so the access will be within bounds.

        // Update the data slice in the local tile
        // Halo above & below
        if (ltidy < RADIUS) {
            tile[ltidy][tx]                  = input[outputIndex - RADIUS * stride_y];
            tile[ltidy + worky + RADIUS][tx] = input[outputIndex + worky * stride_y];
        }

        // Halo left & right
        if (ltidx < RADIUS) {
            tile[ty][ltidx]                  = input[outputIndex - RADIUS];
            tile[ty][ltidx + workx + RADIUS] = input[outputIndex + workx];
        }

        tile[ty][tx] = current;
        /*@
          requires Perm({:tile[threadIdx.y + 4][threadIdx.x + 4]:}, write);
          requires threadIdx.y < 4 ==> Perm({:tile[threadIdx.y][threadIdx.x + 4]:}, write);
          requires threadIdx.y < 4 ==> Perm({:tile[threadIdx.y + 20][threadIdx.x + 4]:}, write);
          requires threadIdx.x < 4 ==> Perm({:tile[threadIdx.y + 4][threadIdx.x]:}, write);
          requires threadIdx.x < 4 ==> Perm({:tile[threadIdx.y + 4][threadIdx.x + 36]:}, write);
          ensures (\forall* int r, int c; 0 <= r && r < 24 && 0 <= c && c < 40 && ((4 <= r && r < 20) || (4 <= c && c < 36)); Perm({:tile[r][c]:}, 1\512));
        @*/
        cg::sync(cta);

        // Compute the output value
        float value = stencil[0] * current;
#pragma unroll 4

        /*@
          loop_invariant 1 <= i && i <= 5;
          loop_invariant infront != NULL && \pointer_length(infront) == 4 && behind != NULL && \pointer_length(behind) == 4;
          loop_invariant (\forall* int k; 0 <= k && k < 4; Perm({:infront[k]:}, write)) ** (\forall* int k; 0 <= k && k < 4; Perm({:behind[k]:}, write));
          loop_invariant (\forall* int k; 0 <= k && k < 5; Perm({:stencil[k]:}, 1\1048576));
          loop_invariant (\forall* int r, int c; 0 <= r && r < 24 && 0 <= c && c < 40 && ((4 <= r && r < 20) || (4 <= c && c < 36)); Perm({:tile[r][c]:}, 1\512));
          decreases 5 - i;
        @*/
        for (int i = 1; i <= RADIUS; i++) {
            value += stencil[i]
                   * (infront[i - 1] + behind[i - 1] + tile[ty - i][tx] + tile[ty + i][tx] + tile[ty][tx - i]
                      + tile[ty][tx + i]);
        }

        // Store the output value
        if (validw)
            output[outputIndex] = value;
    }
}
