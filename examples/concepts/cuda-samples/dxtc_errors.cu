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

//:: cases CudaSamplesDxtcErrorsKernel
//:: tool silicon
//:: verdict Pass
// vercors-only: loadColorBlock, evalPermutation4 and evalPermutation3 have no body

/* From NVIDIA/cuda-samples, cpp/5_Domain_Specific/dxtc/dxtc.cu, with VerCors annotations. The
 * second half of the kernel compress: evalAllPermutations, findMinError and saveBlockDXT1.
 *
 * Changes:
 * - The first half (loadColorBlock) has a contract but no body. It uses groups of 16 threads (tiles), which VerCors
 *   does not support. See dxtc_colorSums_race.cu for a data race in it.
 * - The bit operations on permutations are in small functions of their own.
 * - evalAllPermutations is split at its barrier, and findMinError is in the code of the kernel.
 * - evalPermutation4 and evalPermutation3, which compute with floats, have a contract but no body,
 *   and no parameter for the sum of the colors.
 * - bestStart, bestEnd and bestPermutation are initialised. In the sample they are not when no error
 *   is smaller than FLT_MAX.
 * - The operand of end << 16 is converted to uint: the result can be too large for an int.
 *
 * Verified: memory safety and race freedom, for any number of blocks up to 16384. The thread that
 * found the smallest error writes the result, so the permission for it moves at the last barrier.
 *
 * Use --opaque-bitwise-operators: the bit operations are then arithmetic on powers of two. Also
 * use --no-infer-heap-context-into-frame and --no-dead-code-check, which save time.
 */

#include <cfloat>
#include <cooperative_groups.h>
#include <cuda_runtime.h>

namespace cg = cooperative_groups;

typedef unsigned int uint;
typedef unsigned short ushort;

#define NUM_THREADS 64 // Number of threads per block.

//@ context Perm(a, write) ** Perm(b, write);
//@ ensures a == \old(b) && b == \old(a);
__device__ inline void swap(ushort &a, ushort &b)
{
    ushort tmp = a;
    a          = b;
    b          = tmp;
}

/*@
  context colors != NULL && \pointer_length(colors) >= 16;
  context (\forall* int k; 0 <= k && k < 16; Perm({:colors[k].x:}, 1\64) ** Perm({:colors[k].y:}, 1\64) ** Perm({:colors[k].z:}, 1\64));
  requires 0 <= permutation && permutation < 4294967296;
  context start != NULL && \pointer_length(start) >= 1 && end != NULL && \pointer_length(end) >= 1;
  context Perm(start[0], write) ** Perm(end[0], write);
  ensures 0 <= start[0] && start[0] < 65536 && 0 <= end[0] && end[0] < 65536;
@*/
__device__ float evalPermutation4(const float3 *colors, uint permutation, ushort *start, ushort *end);

/*@
  context colors != NULL && \pointer_length(colors) >= 16;
  context (\forall* int k; 0 <= k && k < 16; Perm({:colors[k].x:}, 1\64) ** Perm({:colors[k].y:}, 1\64) ** Perm({:colors[k].z:}, 1\64));
  requires 0 <= permutation && permutation < 4294967296;
  context start != NULL && \pointer_length(start) >= 1 && end != NULL && \pointer_length(end) >= 1;
  context Perm(start[0], write) ** Perm(end[0], write);
  ensures 0 <= start[0] && start[0] < 65536 && 0 <= end[0] && end[0] < 65536;
@*/
__device__ float evalPermutation3(const float3 *colors, uint permutation, ushort *start, ushort *end);

/*@
  context colors != NULL && \pointer_length(colors) == 16 && xrefs != NULL && \pointer_length(xrefs) == 16;
  context 0 <= idx && idx < 16;
  context Perm({:colors[idx].x:}, write) ** Perm({:colors[idx].y:}, write) ** Perm({:colors[idx].z:}, write) ** Perm({:xrefs[idx]:}, write);
  ensures 0 <= xrefs[idx] && xrefs[idx] < 16;
@*/
__device__ void loadColorBlock(float3 *colors, int *xrefs, int idx);

/*@
  requires 0 <= p && p < 4294967296;
  ensures 0 <= \result && \result < 4294967296;
@*/
__device__ inline uint flip4(uint p) { return p ^ 0x55555555; }

/*@
  requires 0 <= p && p < 4294967296;
  ensures 0 <= \result && \result < 4294967296;
@*/
__device__ inline uint flip3(uint p) { return p ^ ((~p >> 1) & 0x55555555); }

/*@
  requires 0 <= p && p < 4294967296 && 0 <= xref && xref < 16 && 0 <= i && i < 16 && 0 <= indices && indices < 4294967296;
  ensures 0 <= \result && \result < 4294967296;
@*/
__device__ inline uint addIndex(uint indices, uint p, int xref, int i) { return indices | (((p >> (2 * xref)) & 3) << (2 * i)); }

/*@
  // The first loop of evalAllPermutations
  context permutations != NULL && \pointer_length(permutations) == 992;
  context s_permutations != NULL && \pointer_length(s_permutations) == 160 && 0 <= idx && idx < 64;
  context colors != NULL && \pointer_length(colors) == 16;
  context Perm(bestStart, write) ** Perm(bestEnd, write) ** Perm(bestPermutation, write) ** Perm(bestError, write);
  context (\forall* int k; 0 <= k && k < 992; Perm({:permutations[k]:}, 1\2097152));
  context (\forall int k; 0 <= k && k < 992; 0 <= {:permutations[k]:} && permutations[k] < 4294967296);
  context (\forall* int k; 0 <= k && k < 16; Perm({:colors[k].x:}, 1\64) ** Perm({:colors[k].y:}, 1\64) ** Perm({:colors[k].z:}, 1\64));
  context Perm({:s_permutations[idx]:}, write);
  context Perm({:s_permutations[idx + 64]:}, write);
  context idx < 32 ==> Perm({:s_permutations[idx + 128]:}, write);
  context 0 <= bestStart && bestStart < 65536 && 0 <= bestEnd && bestEnd < 65536 && 0 <= bestPermutation && bestPermutation < 4294967296;
  ensures 0 <= {:s_permutations[idx]:} && s_permutations[idx] < 4294967296;
  ensures 0 <= {:s_permutations[idx + 64]:} && s_permutations[idx + 64] < 4294967296;
  ensures idx < 32 ==> 0 <= {:s_permutations[idx + 128]:} && s_permutations[idx + 128] < 4294967296;
@*/
__device__ void evalFirst(const float3 *colors, /*@unique<1>*/ const uint *permutations, ushort &bestStart, ushort &bestEnd, uint &bestPermutation, float &bestError, uint *s_permutations, const int idx)
{
    /*@
      loop_invariant Perm(bestStart, write) ** Perm(bestEnd, write) ** Perm(bestPermutation, write) ** Perm(bestError, write);
      loop_invariant 0 <= i && i <= 16 && 0 <= bestStart && bestStart < 65536 && 0 <= bestEnd && bestEnd < 65536 && 0 <= bestPermutation && bestPermutation < 4294967296;
      loop_invariant (\forall* int k; 0 <= k && k < 992; Perm({:permutations[k]:}, 1\2097152));
      loop_invariant (\forall int k; 0 <= k && k < 992; 0 <= {:permutations[k]:} && permutations[k] < 4294967296);
      loop_invariant (\forall* int k; 0 <= k && k < 16; Perm({:colors[k].x:}, 1\64) ** Perm({:colors[k].y:}, 1\64) ** Perm({:colors[k].z:}, 1\64));
      loop_invariant Perm({:s_permutations[idx]:}, write);
      loop_invariant Perm({:s_permutations[idx + 64]:}, write);
      loop_invariant idx < 32 ==> Perm({:s_permutations[idx + 128]:}, write);
      loop_invariant i > 0 ==> 0 <= {:s_permutations[idx]:} && s_permutations[idx] < 4294967296;
      loop_invariant i > 1 ==> 0 <= {:s_permutations[idx + 64]:} && s_permutations[idx + 64] < 4294967296;
      loop_invariant idx < 32 && i > 2 ==> 0 <= {:s_permutations[idx + 128]:} && s_permutations[idx + 128] < 4294967296;
      decreases 16 - i;
    @*/
    for (int i = 0; i < 16; i++) {
        int pidx = idx + NUM_THREADS * i;

        if (pidx >= 992) {
            break;
        }

        ushort start, end;
        uint   permutation = permutations[pidx];

        if (pidx < 160) {
            s_permutations[pidx] = permutation;
        }

        float error = evalPermutation4(colors, permutation, &start, &end);

        if (error < bestError) {
            bestError       = error;
            bestPermutation = permutation;
            bestStart       = start;
            bestEnd         = end;
        }
    }

    if (bestStart < bestEnd) {
        swap(bestEnd, bestStart);
        bestPermutation = flip4(bestPermutation); // Flip indices.
    }
}

/*@
  // The second loop of evalAllPermutations
  context s_permutations != NULL && \pointer_length(s_permutations) == 160 && 0 <= idx && idx < 64;
  context colors != NULL && \pointer_length(colors) == 16;
  context Perm(bestStart, write) ** Perm(bestEnd, write) ** Perm(bestPermutation, write) ** Perm(bestError, write);
  context (\forall* int k; 0 <= k && k < 16; Perm({:colors[k].x:}, 1\64) ** Perm({:colors[k].y:}, 1\64) ** Perm({:colors[k].z:}, 1\64));
  context Perm({:s_permutations[idx]:}, write);
  context Perm({:s_permutations[idx + 64]:}, write);
  context idx < 32 ==> Perm({:s_permutations[idx + 128]:}, write);
  context 0 <= bestStart && bestStart < 65536 && 0 <= bestEnd && bestEnd < 65536 && 0 <= bestPermutation && bestPermutation < 4294967296;
  context 0 <= {:s_permutations[idx]:} && s_permutations[idx] < 4294967296;
  context 0 <= {:s_permutations[idx + 64]:} && s_permutations[idx + 64] < 4294967296;
  context idx < 32 ==> 0 <= {:s_permutations[idx + 128]:} && s_permutations[idx + 128] < 4294967296;
@*/
__device__ void evalSecond(const float3 *colors, ushort &bestStart, ushort &bestEnd, uint &bestPermutation, float &bestError, uint *s_permutations, const int idx)
{
    /*@
      loop_invariant Perm(bestStart, write) ** Perm(bestEnd, write) ** Perm(bestPermutation, write) ** Perm(bestError, write);
      loop_invariant 0 <= i && i <= 3 && 0 <= bestStart && bestStart < 65536 && 0 <= bestEnd && bestEnd < 65536 && 0 <= bestPermutation && bestPermutation < 4294967296;
      loop_invariant (\forall* int k; 0 <= k && k < 16; Perm({:colors[k].x:}, 1\64) ** Perm({:colors[k].y:}, 1\64) ** Perm({:colors[k].z:}, 1\64));
      loop_invariant Perm({:s_permutations[idx]:}, write);
      loop_invariant Perm({:s_permutations[idx + 64]:}, write);
      loop_invariant idx < 32 ==> Perm({:s_permutations[idx + 128]:}, write);
      loop_invariant 0 <= {:s_permutations[idx]:} && s_permutations[idx] < 4294967296;
      loop_invariant 0 <= {:s_permutations[idx + 64]:} && s_permutations[idx + 64] < 4294967296;
      loop_invariant idx < 32 ==> 0 <= {:s_permutations[idx + 128]:} && s_permutations[idx + 128] < 4294967296;
      decreases 3 - i;
    @*/
    for (int i = 0; i < 3; i++) {
        int pidx = idx + NUM_THREADS * i;

        if (pidx >= 160) {
            break;
        }

        ushort start, end;
        uint   permutation = s_permutations[pidx];
        float  error       = evalPermutation3(colors, permutation, &start, &end);

        if (error < bestError) {
            bestError       = error;
            bestPermutation = permutation;
            bestStart       = start;
            bestEnd         = end;

            if (bestStart > bestEnd) {
                swap(bestEnd, bestStart);
                bestPermutation = flip3(bestPermutation); // Flip indices.
            }
        }
    }
}

/*@
  context xrefs != NULL && \pointer_length(xrefs) == 16;
  context result != NULL && 0 <= bid && bid < \pointer_length(result);
  context (\forall* int k; 0 <= k && k < 16; Perm({:xrefs[k]:}, 1\64));
  context (\forall int k; 0 <= k && k < 16; 0 <= {:xrefs[k]:} && xrefs[k] < 16);
  context Perm(result[bid].x, write) ** Perm(result[bid].y, write);
  requires 0 <= start && start < 65536 && 0 <= end && end < 65536 && 0 <= permutation && permutation < 4294967296;
@*/
__device__ void saveBlockDXT1(ushort start, ushort end, uint permutation, int *xrefs, /*@unique<2>*/ uint2 *result, int bid)
{
    if (start == end) {
        permutation = 0;
    }

    // Reorder permutation.
    uint indices2 = 0;

    /*@
      loop_invariant 0 <= i && i <= 16 && 0 <= indices2 && indices2 < 4294967296;
      loop_invariant 0 <= permutation && permutation < 4294967296;
      loop_invariant (\forall* int k; 0 <= k && k < 16; Perm({:xrefs[k]:}, 1\64));
      loop_invariant (\forall int k; 0 <= k && k < 16; 0 <= {:xrefs[k]:} && xrefs[k] < 16);
      decreases 16 - i;
    @*/
    for (int i = 0; i < 16; i++) {
        int ref = xrefs[i];
        indices2 = addIndex(indices2, permutation, ref, i);
    }

    // Write endpoints.
    result[bid].x = ((uint)end << 16) | start;

    // Write palette indices.
    result[bid].y = indices2;
}

/*@
  extract_body
  kernel_dim 1;
  context blockDim.x == 64 && 0 <= blockOffset && gridDim.x <= 16384 && blockOffset <= 1073741824;
  context_everywhere permutations != NULL && \pointer_length(permutations) == 992;
  context_everywhere result != NULL && \pointer_length(result) == blockOffset + gridDim.x;
  context (\forall* int k; 0 <= k && k < 992; Perm({:permutations[k]:}, 1\2097152));
  requires (\forall int k; 0 <= k && k < 992; 0 <= {:permutations[k]:} && permutations[k] < 4294967296);
  requires threadIdx.x == 0 ==> Perm({:result[blockIdx.x + blockOffset].x:}, write);
  requires threadIdx.x == 0 ==> Perm({:result[blockIdx.x + blockOffset].y:}, write);
  requires threadIdx.x < 16 ==> Perm({:colors[threadIdx.x].x:}, write) ** Perm({:colors[threadIdx.x].y:}, write) ** Perm({:colors[threadIdx.x].z:}, write);
  requires threadIdx.x < 16 ==> Perm({:xrefs[threadIdx.x]:}, write);
  requires Perm({:errors[threadIdx.x]:}, write) ** Perm({:2:indices[threadIdx.x]:}, write);
  requires threadIdx.x < 32 ==> Perm({:s_permutations[threadIdx.x + 128]:}, write);
  requires Perm({:s_permutations[threadIdx.x]:}, write) ** Perm({:2:s_permutations[threadIdx.x + 64]:}, write);
@*/
__global__ void compress(/*@unique<1>*/ const uint *permutations, /*@unique<2>*/ uint2 *result, int blockOffset)
{
    // Handle to thread block group
    cg::thread_block cta = cg::this_thread_block();

    const int idx = threadIdx.x;

    __shared__ float3 colors[16];
    __shared__ int    xrefs[16];

    ushort bestStart = 0;
    ushort bestEnd = 0;
    uint   bestPermutation = 0;

    __shared__ float errors[NUM_THREADS];

    if (idx < 16) {
        loadColorBlock(colors, xrefs, idx);
    }

    /*@
      requires threadIdx.x < 16 ==> Perm({:colors[threadIdx.x].x:}, write) ** Perm({:colors[threadIdx.x].y:}, write) ** Perm({:colors[threadIdx.x].z:}, write);
      requires threadIdx.x < 16 ==> Perm({:xrefs[threadIdx.x]:}, write);
      requires threadIdx.x < 16 ==> 0 <= {:xrefs[threadIdx.x]:} && xrefs[threadIdx.x] < 16;
      ensures (\forall* int k; 0 <= k && k < 16; Perm({:colors[k].x:}, 1\64) ** Perm({:colors[k].y:}, 1\64) ** Perm({:colors[k].z:}, 1\64));
      ensures (\forall* int k; 0 <= k && k < 16; Perm({:xrefs[k]:}, 1\64));
      ensures (\forall int k; 0 <= k && k < 16; 0 <= {:xrefs[k]:} && xrefs[k] < 16);
    @*/
    cg::sync(cta);

    // evalAllPermutations
    float bestError = FLT_MAX;

    __shared__ uint s_permutations[160];

    evalFirst(colors, permutations, bestStart, bestEnd, bestPermutation, bestError, s_permutations, idx);

    /*@
      requires Perm({:s_permutations[threadIdx.x]:}, write);
      requires Perm({:s_permutations[threadIdx.x + 64]:}, write);
      requires threadIdx.x < 32 ==> Perm({:s_permutations[threadIdx.x + 128]:}, write);
      requires 0 <= {:s_permutations[threadIdx.x]:} && s_permutations[threadIdx.x] < 4294967296;
      requires 0 <= {:s_permutations[threadIdx.x + 64]:} && s_permutations[threadIdx.x + 64] < 4294967296;
      requires threadIdx.x < 32 ==> 0 <= {:s_permutations[threadIdx.x + 128]:} && s_permutations[threadIdx.x + 128] < 4294967296;
      ensures Perm({:s_permutations[threadIdx.x]:}, write);
      ensures Perm({:s_permutations[threadIdx.x + 64]:}, write);
      ensures threadIdx.x < 32 ==> Perm({:s_permutations[threadIdx.x + 128]:}, write);
      ensures 0 <= {:s_permutations[threadIdx.x]:} && s_permutations[threadIdx.x] < 4294967296;
      ensures 0 <= {:s_permutations[threadIdx.x + 64]:} && s_permutations[threadIdx.x + 64] < 4294967296;
      ensures threadIdx.x < 32 ==> 0 <= {:s_permutations[threadIdx.x + 128]:} && s_permutations[threadIdx.x + 128] < 4294967296;
    @*/
    cg::sync(cta); // Sync here to ensure s_permutations is valid going forward

    evalSecond(colors, bestStart, bestEnd, bestPermutation, bestError, s_permutations, idx);

    errors[idx] = bestError;

    // findMinError
    __shared__ int indices[NUM_THREADS];
    indices[idx] = idx;

    /*@
      requires Perm({:errors[threadIdx.x]:}, write) ** Perm({:2:indices[threadIdx.x]:}, write);
      requires 0 <= {:indices[threadIdx.x]:} && indices[threadIdx.x] < 64;
      ensures (\forall* int k; 0 <= k && k < 64; Perm({:errors[k]:}, 1\64));
      ensures (\forall* int k; 0 <= k && k < 64; Perm({:indices[k]:}, 1\64));
      ensures (\forall int k; 0 <= k && k < 64; 0 <= {:indices[k]:} && indices[k] < 64);
    @*/
    cg::sync(cta);

    /*@
      loop_invariant d == 32 || d == 16 || d == 8 || d == 4 || d == 2 || d == 1 || d == 0;
      loop_invariant (\forall* int k; 0 <= k && k < 64; Perm({:errors[k]:}, 1\64));
      loop_invariant (\forall* int k; 0 <= k && k < 64; Perm({:indices[k]:}, 1\64));
      loop_invariant (\forall int k; 0 <= k && k < 64; 0 <= {:indices[k]:} && indices[k] < 64);
      decreases d;
    @*/
    for (int d = NUM_THREADS / 2; d > 0; d >>= 1) {
        float err0   = errors[idx];
        float err1   = (idx + d) < NUM_THREADS ? errors[idx + d] : FLT_MAX;
        int   index1 = (idx + d) < NUM_THREADS ? indices[idx + d] : 0;

        /*@
          requires (\forall* int k; 0 <= k && k < 64; Perm({:errors[k]:}, 1\64));
          requires (\forall* int k; 0 <= k && k < 64; Perm({:indices[k]:}, 1\64));
          requires (\forall int k; 0 <= k && k < 64; 0 <= {:indices[k]:} && indices[k] < 64);
          ensures Perm({:errors[threadIdx.x]:}, write) ** Perm({:2:indices[threadIdx.x]:}, write);
          ensures 0 <= {:indices[threadIdx.x]:} && indices[threadIdx.x] < 64;
        @*/
        cg::sync(cta);

        if (err1 < err0) {
            errors[idx]  = err1;
            indices[idx] = index1;
        }

        /*@
          requires Perm({:errors[threadIdx.x]:}, write) ** Perm({:2:indices[threadIdx.x]:}, write);
          requires 0 <= {:indices[threadIdx.x]:} && indices[threadIdx.x] < 64;
          ensures (\forall* int k; 0 <= k && k < 64; Perm({:errors[k]:}, 1\64));
          ensures (\forall* int k; 0 <= k && k < 64; Perm({:indices[k]:}, 1\64));
          ensures (\forall int k; 0 <= k && k < 64; 0 <= {:indices[k]:} && indices[k] < 64);
        @*/
        cg::sync(cta);
    }

    const int minIdx = indices[0];

    // The thread that found the smallest error gets the place for the result
    /*@
      // (Not all permission: the thread keeps some, so the value does not change)
      context Perm({:indices[0]:}, 1\128);
      context 0 <= indices[0] && indices[0] < 64;
      requires threadIdx.x == 0 ==> Perm({:result[blockIdx.x + blockOffset].x:}, write);
      requires threadIdx.x == 0 ==> Perm({:result[blockIdx.x + blockOffset].y:}, write);
      ensures threadIdx.x == indices[0] ==> Perm({:result[blockIdx.x + blockOffset].x:}, write);
      ensures threadIdx.x == indices[0] ==> Perm({:result[blockIdx.x + blockOffset].y:}, write);
    @*/
    cg::sync(cta);

    // Only write the result of the winner thread.
    if (idx == minIdx) {
        saveBlockDXT1(bestStart, bestEnd, bestPermutation, xrefs, result, blockIdx.x + blockOffset);
    }
}
