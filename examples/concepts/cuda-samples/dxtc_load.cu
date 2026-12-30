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

//:: cases CudaSamplesDxtcLoadKernel
//:: tool silicon
//:: verdict Pass
// vercors-only: some functions have no body

/* From NVIDIA/cuda-samples, cpp/5_Domain_Specific/dxtc/dxtc.cu and CudaMath.h, with VerCors
 * annotations. The first half of the kernel compress: loadColorBlock, with bestFitLine and
 * sortColors, as a kernel of its own. See dxtc_errors.cu for the second half.
 *
 * Changes:
 * - The group of 16 threads is a block instead of a tile, which VerCors does not support.
 * - The functions are in the code of the kernel, and operations on float3 are written for each member.
 * - colorSums is left out, since it has a data race: see dxtc_colorSums_race.cu, and
 *   dxtc_colorSums.cu for a repaired version, which verifies. firstEigenVector, which computes with
 *   floats, has a contract but no body.
 * - The last statement, colors[xrefs[idx]] = tmp, is left out. It has no data race only if
 *   sortColors gives a different rank to every thread, which is not proved.
 *
 * Verified: memory safety and race freedom of the rest, for any number of blocks up to 16384.
 *
 * Use --opaque-bitwise-operators, --no-infer-heap-context-into-frame and --no-dead-code-check.
 */

#include <cooperative_groups.h>
#include <cuda_runtime.h>

namespace cg = cooperative_groups;

typedef unsigned int uint;

/*@
  // In the step of the reduction that adds row t + d to row t of the covariances: the thread that uses
  // element k, or -1
  requires 0 <= k && k < 96 && (d == 8 || d == 4 || d == 2 || d == 1);
  ensures -1 <= \result && \result < d;
  pure int rowOwner(int k, int d) = d == 8 ? k / 6 % 8 : k / 6 < 2 * d ? (d == 4 ? k / 6 % 4 : d == 2 ? k / 6 % 2 : 0) : -1;
@*/

/*@
  context matrix != NULL && \pointer_length(matrix) >= 6;
  context (\forall* int k; 0 <= k && k < 6; Perm({:matrix[k]:}, 1\16));
  ensures Perm(\result.x, write) ** Perm(\result.y, write) ** Perm(\result.z, write);
@*/
__device__ float3 firstEigenVector(float *matrix);

// The first element of sums, that colorSums computes
//@ ensures Perm(\result.x, write) ** Perm(\result.y, write) ** Perm(\result.z, write);
__device__ float3 sumOfColors();

/*@
  extract_body
  kernel_dim 1;
  context blockDim.x == 16 && gridDim.x <= 16384 && 0 <= blockOffset && blockOffset <= 1048576;
  context_everywhere image != NULL && \pointer_length(image) >= 16 * (blockOffset + gridDim.x);
  context (\forall* int k; 0 <= k && k < 16 * (blockOffset + gridDim.x); Perm({:image[k]:}, 1\1048576));
  requires (\forall int k; 0 <= k && k < 16 * (blockOffset + gridDim.x); 0 <= {:image[k]:} && image[k] < 4294967296);
  requires Perm({:colors[threadIdx.x].x:}, write) ** Perm({:colors[threadIdx.x].y:}, write) ** Perm({:colors[threadIdx.x].z:}, write);
  requires (\forall* int j; 0 <= j && j < 6; Perm({:covariance[6 * threadIdx.x + j]:}, write));
  requires Perm({:dps[threadIdx.x]:}, write) ** Perm({:2:xrefs[threadIdx.x]:}, write);
@*/
__global__ void loadColorBlock(/*@unique<1>*/ const uint *image, int blockOffset)
{
    cg::thread_block tile = cg::this_thread_block();

    __shared__ float3 colors[16];
    __shared__ int    xrefs[16];
    __shared__ float  dps[16];

    const int bid = blockIdx.x + blockOffset;
    const int idx = threadIdx.x;

    // Read color and copy to shared mem.
    uint c = image[(bid) * 16 + idx];

    colors[idx].x = ((c >> 0) & 0xFF) * (1.0f / 255.0f);
    colors[idx].y = ((c >> 8) & 0xFF) * (1.0f / 255.0f);
    colors[idx].z = ((c >> 16) & 0xFF) * (1.0f / 255.0f);

    // colorSums
    float3 color_sum = sumOfColors();

    // bestFitLine
    // Compute covariance matrix of the given colors.
    float diffx = colors[idx].x - color_sum.x * (1.0f / 16.0f);
    float diffy = colors[idx].y - color_sum.y * (1.0f / 16.0f);
    float diffz = colors[idx].z - color_sum.z * (1.0f / 16.0f);

    __shared__ float covariance[16 * 6];

    covariance[6 * idx + 0] = diffx * diffx;
    covariance[6 * idx + 1] = diffx * diffy;
    covariance[6 * idx + 2] = diffx * diffz;
    covariance[6 * idx + 3] = diffy * diffy;
    covariance[6 * idx + 4] = diffy * diffz;
    covariance[6 * idx + 5] = diffz * diffz;

    /*@
      requires (\forall* int j; 0 <= j && j < 6; Perm({:covariance[6 * threadIdx.x + j]:}, write));
      ensures (\forall* int k; 0 <= k && k < 96 && threadIdx.x == rowOwner(k, 8); Perm({:covariance[k]:}, write));
    @*/
    cg::sync(tile);

    /*@
      loop_invariant d == 8 || d == 4 || d == 2 || d == 1 || d == 0;
      loop_invariant (\forall* int k; d > 0 && 0 <= k && k < 96 && threadIdx.x == rowOwner(k, d); Perm({:covariance[k]:}, write));
      loop_invariant (\forall* int k; d == 0 && 0 <= k && k < 6; Perm({:covariance[k]:}, 1\16));
      decreases d;
    @*/
    for (int d = 8; d > 0; d >>= 1) {
        if (idx < d) {
            //@ assert rowOwner(6 * idx + 0, d) == idx && rowOwner(6 * (idx + d) + 0, d) == idx;
            //@ assert rowOwner(6 * idx + 1, d) == idx && rowOwner(6 * (idx + d) + 1, d) == idx;
            //@ assert rowOwner(6 * idx + 2, d) == idx && rowOwner(6 * (idx + d) + 2, d) == idx;
            //@ assert rowOwner(6 * idx + 3, d) == idx && rowOwner(6 * (idx + d) + 3, d) == idx;
            //@ assert rowOwner(6 * idx + 4, d) == idx && rowOwner(6 * (idx + d) + 4, d) == idx;
            //@ assert rowOwner(6 * idx + 5, d) == idx && rowOwner(6 * (idx + d) + 5, d) == idx;
            covariance[6 * idx + 0] += covariance[6 * (idx + d) + 0];
            covariance[6 * idx + 1] += covariance[6 * (idx + d) + 1];
            covariance[6 * idx + 2] += covariance[6 * (idx + d) + 2];
            covariance[6 * idx + 3] += covariance[6 * (idx + d) + 3];
            covariance[6 * idx + 4] += covariance[6 * (idx + d) + 4];
            covariance[6 * idx + 5] += covariance[6 * (idx + d) + 5];
        }
        /*@
          requires d == 8 || d == 4 || d == 2 || d == 1;
          requires (\forall* int k; 0 <= k && k < 96 && threadIdx.x == rowOwner(k, d); Perm({:covariance[k]:}, write));
          ensures (\forall* int k; d > 1 && 0 <= k && k < 96 && threadIdx.x == rowOwner(k, d / 2); Perm({:covariance[k]:}, write));
          ensures (\forall* int k; d == 1 && 0 <= k && k < 6; Perm({:covariance[k]:}, 1\16));
        @*/
        cg::sync(tile);
    }

    // Compute first eigen vector.
    float3 axis = firstEigenVector(covariance);

    // dot(colors[idx], axis)
    dps[idx] = colors[idx].x * axis.x + colors[idx].y * axis.y + colors[idx].z * axis.z;

    /*@
      requires Perm({:dps[threadIdx.x]:}, write);
      ensures (\forall* int k; 0 <= k && k < 16; Perm({:dps[k]:}, 1\16));
    @*/
    cg::sync(tile);

    // sortColors
    int rank = 0;

    /*@
      loop_invariant 0 <= i && i <= 16 && 0 <= rank && rank <= i;
      loop_invariant (\forall* int k; 0 <= k && k < 16; Perm({:dps[k]:}, 1\16));
      decreases 16 - i;
    @*/
    for (int i = 0; i < 16; i++) {
        rank += (dps[i] < dps[idx]) ? 1 : 0;
    }

    xrefs[idx] = rank;

    /*@
      requires Perm({:xrefs[threadIdx.x]:}, write);
      ensures threadIdx.x != 0 ==> Perm({:xrefs[threadIdx.x]:}, write);
      ensures (\forall* int k; 0 <= k && k < 16 && k == 0; Perm({:xrefs[k]:}, 1\16));
    @*/
    cg::sync(tile);

    // Resolve elements with the same index.
    /*@
      // The quantifier with one element is easier for the prover: xrefs[idx] and xrefs[i] can be the same
      loop_invariant 0 <= i && i <= 15;
      loop_invariant threadIdx.x != i ==> Perm({:xrefs[threadIdx.x]:}, write);
      loop_invariant (\forall* int k; 0 <= k && k < 16 && k == i; Perm({:xrefs[k]:}, 1\16));
      decreases 15 - i;
    @*/
    for (int i = 0; i < 15; i++) {
        if (idx > i && xrefs[idx] == xrefs[i]) {
            ++xrefs[idx];
        }
        /*@
          requires 0 <= i && i < 15;
          requires threadIdx.x != i ==> Perm({:xrefs[threadIdx.x]:}, write);
          requires (\forall* int k; 0 <= k && k < 16 && k == i; Perm({:xrefs[k]:}, 1\16));
          ensures threadIdx.x != i + 1 ==> Perm({:xrefs[threadIdx.x]:}, write);
          ensures (\forall* int k; 0 <= k && k < 16 && k == i + 1; Perm({:xrefs[k]:}, 1\16));
        @*/
        cg::sync(tile);
    }

    // The sample ends with colors[xrefs[idx]] = colors[idx] (with a barrier between the read and the
    // write). See above.
}
