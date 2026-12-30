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

//:: cases CudaSamplesSortingNetworksOddEvenMergeGlobal
//:: tool silicon
//:: verdict Pass

/* From NVIDIA/cuda-samples, cpp/2_Concepts_and_Techniques/sortingNetworks/oddEvenMergeSort.cu, with
 * VerCors annotations. The kernel oddEvenMergeGlobal, without the host code. Changes: none, except for
 * annotations.
 *
 * Verified: memory safety and race freedom, for the 1048576 elements that the host always sorts, and every stride.
 * The function owner says which thread has an element in a stage of the sort. Not verified: that the
 * result is sorted.
 *
 * Use --opaque-bitwise-operators: the bit operations are then arithmetic on powers of two.
 */

#include <cooperative_groups.h>
#include <cuda_runtime.h>

namespace cg = cooperative_groups;

typedef unsigned int uint;

#define SHARED_SIZE_LIMIT 1024U

// Map to single instructions on G8x / G9x / G100
#define UMUL(a, b)    __umul24((a), (b))
#define UMAD(a, b, c) (UMUL((a), (b)) + (c))

/*@
  // The strides
  pure bool isStride(int s) = s == 1 || s == 2 || s == 4 || s == 8 || s == 16 || s == 32 || s == 64 || s == 128 || s == 256 || s == 512 || s == 1024 || s == 2048 || s == 4096 || s == 8192 || s == 16384 || s == 32768 || s == 65536 || s == 131072 || s == 262144 || s == 524288;

  // The thread that compares element k with element k + s or k - s, in the first
  // stage of a merge
  requires 0 <= k && k < 1048576 && isStride(s);
  ensures 0 <= \result && \result < 524288;
  pure int owner(int k, int s) = s == 524288 ? k / 1048576 * 524288 + k % 524288 : s == 262144 ? k / 524288 * 262144 + k % 262144 : s == 131072 ? k / 262144 * 131072 + k % 131072 : s == 65536 ? k / 131072 * 65536 + k % 65536 : s == 32768 ? k / 65536 * 32768 + k % 32768 : s == 16384 ? k / 32768 * 16384 + k % 16384 : s == 8192 ? k / 16384 * 8192 + k % 8192 : s == 4096 ? k / 8192 * 4096 + k % 4096 : s == 2048 ? k / 4096 * 2048 + k % 2048 : s == 1024 ? k / 2048 * 1024 + k % 1024 : s == 512 ? k / 1024 * 512 + k % 512 : s == 256 ? k / 512 * 256 + k % 256 : s == 128 ? k / 256 * 128 + k % 128 : s == 64 ? k / 128 * 64 + k % 64 : s == 32 ? k / 64 * 32 + k % 32 : s == 16 ? k / 32 * 16 + k % 16 : s == 8 ? k / 16 * 8 + k % 8 : s == 4 ? k / 8 * 4 + k % 4 : s == 2 ? k / 4 * 2 + k % 2 : k / 2 * 1 + k % 1;

  // The same for the later stages, that compare the second half of a group with
  // the first half of the next
  requires 0 <= k && k < 1048576 && isStride(s);
  ensures 0 <= \result && \result < 1048576;
  pure int nextOwner(int k, int s) = s == 524288 ? (k + 524288) / 1048576 * 524288 + k % 524288 : s == 262144 ? (k + 262144) / 524288 * 262144 + k % 262144 : s == 131072 ? (k + 131072) / 262144 * 131072 + k % 131072 : s == 65536 ? (k + 65536) / 131072 * 65536 + k % 65536 : s == 32768 ? (k + 32768) / 65536 * 32768 + k % 32768 : s == 16384 ? (k + 16384) / 32768 * 16384 + k % 16384 : s == 8192 ? (k + 8192) / 16384 * 8192 + k % 8192 : s == 4096 ? (k + 4096) / 8192 * 4096 + k % 4096 : s == 2048 ? (k + 2048) / 4096 * 2048 + k % 2048 : s == 1024 ? (k + 1024) / 2048 * 1024 + k % 1024 : s == 512 ? (k + 512) / 1024 * 512 + k % 512 : s == 256 ? (k + 256) / 512 * 256 + k % 256 : s == 128 ? (k + 128) / 256 * 128 + k % 128 : s == 64 ? (k + 64) / 128 * 64 + k % 64 : s == 32 ? (k + 32) / 64 * 32 + k % 32 : s == 16 ? (k + 16) / 32 * 16 + k % 16 : s == 8 ? (k + 8) / 16 * 8 + k % 8 : s == 4 ? (k + 4) / 8 * 4 + k % 4 : s == 2 ? (k + 2) / 4 * 2 + k % 2 : (k + 1) / 2 * 1 + k % 1;

  // One of the elements that thread t compares. The other is s further in the
  // first stage, and s back in the later stages
  requires 0 <= t && t < 524288 && isStride(s);
  ensures 0 <= \result && \result + s < 1048576;
  ensures t >= s ==> \result >= s;
  ensures s == 524288 ==> owner(\result, 524288) == t && owner(\result + 524288, 524288) == t;
  ensures s == 524288 ==> nextOwner(\result, 524288) == t && (t >= 524288 ==> nextOwner(\result - 524288, 524288) == t);
  ensures s == 262144 ==> owner(\result, 262144) == t && owner(\result + 262144, 262144) == t;
  ensures s == 262144 ==> nextOwner(\result, 262144) == t && (t >= 262144 ==> nextOwner(\result - 262144, 262144) == t);
  ensures s == 131072 ==> owner(\result, 131072) == t && owner(\result + 131072, 131072) == t;
  ensures s == 131072 ==> nextOwner(\result, 131072) == t && (t >= 131072 ==> nextOwner(\result - 131072, 131072) == t);
  ensures s == 65536 ==> owner(\result, 65536) == t && owner(\result + 65536, 65536) == t;
  ensures s == 65536 ==> nextOwner(\result, 65536) == t && (t >= 65536 ==> nextOwner(\result - 65536, 65536) == t);
  ensures s == 32768 ==> owner(\result, 32768) == t && owner(\result + 32768, 32768) == t;
  ensures s == 32768 ==> nextOwner(\result, 32768) == t && (t >= 32768 ==> nextOwner(\result - 32768, 32768) == t);
  ensures s == 16384 ==> owner(\result, 16384) == t && owner(\result + 16384, 16384) == t;
  ensures s == 16384 ==> nextOwner(\result, 16384) == t && (t >= 16384 ==> nextOwner(\result - 16384, 16384) == t);
  ensures s == 8192 ==> owner(\result, 8192) == t && owner(\result + 8192, 8192) == t;
  ensures s == 8192 ==> nextOwner(\result, 8192) == t && (t >= 8192 ==> nextOwner(\result - 8192, 8192) == t);
  ensures s == 4096 ==> owner(\result, 4096) == t && owner(\result + 4096, 4096) == t;
  ensures s == 4096 ==> nextOwner(\result, 4096) == t && (t >= 4096 ==> nextOwner(\result - 4096, 4096) == t);
  ensures s == 2048 ==> owner(\result, 2048) == t && owner(\result + 2048, 2048) == t;
  ensures s == 2048 ==> nextOwner(\result, 2048) == t && (t >= 2048 ==> nextOwner(\result - 2048, 2048) == t);
  ensures s == 1024 ==> owner(\result, 1024) == t && owner(\result + 1024, 1024) == t;
  ensures s == 1024 ==> nextOwner(\result, 1024) == t && (t >= 1024 ==> nextOwner(\result - 1024, 1024) == t);
  ensures s == 512 ==> owner(\result, 512) == t && owner(\result + 512, 512) == t;
  ensures s == 512 ==> nextOwner(\result, 512) == t && (t >= 512 ==> nextOwner(\result - 512, 512) == t);
  ensures s == 256 ==> owner(\result, 256) == t && owner(\result + 256, 256) == t;
  ensures s == 256 ==> nextOwner(\result, 256) == t && (t >= 256 ==> nextOwner(\result - 256, 256) == t);
  ensures s == 128 ==> owner(\result, 128) == t && owner(\result + 128, 128) == t;
  ensures s == 128 ==> nextOwner(\result, 128) == t && (t >= 128 ==> nextOwner(\result - 128, 128) == t);
  ensures s == 64 ==> owner(\result, 64) == t && owner(\result + 64, 64) == t;
  ensures s == 64 ==> nextOwner(\result, 64) == t && (t >= 64 ==> nextOwner(\result - 64, 64) == t);
  ensures s == 32 ==> owner(\result, 32) == t && owner(\result + 32, 32) == t;
  ensures s == 32 ==> nextOwner(\result, 32) == t && (t >= 32 ==> nextOwner(\result - 32, 32) == t);
  ensures s == 16 ==> owner(\result, 16) == t && owner(\result + 16, 16) == t;
  ensures s == 16 ==> nextOwner(\result, 16) == t && (t >= 16 ==> nextOwner(\result - 16, 16) == t);
  ensures s == 8 ==> owner(\result, 8) == t && owner(\result + 8, 8) == t;
  ensures s == 8 ==> nextOwner(\result, 8) == t && (t >= 8 ==> nextOwner(\result - 8, 8) == t);
  ensures s == 4 ==> owner(\result, 4) == t && owner(\result + 4, 4) == t;
  ensures s == 4 ==> nextOwner(\result, 4) == t && (t >= 4 ==> nextOwner(\result - 4, 4) == t);
  ensures s == 2 ==> owner(\result, 2) == t && owner(\result + 2, 2) == t;
  ensures s == 2 ==> nextOwner(\result, 2) == t && (t >= 2 ==> nextOwner(\result - 2, 2) == t);
  ensures s == 1 ==> owner(\result, 1) == t && owner(\result + 1, 1) == t;
  ensures s == 1 ==> nextOwner(\result, 1) == t && (t >= 1 ==> nextOwner(\result - 1, 1) == t);
  ensures owner(\result, s) == t && owner(\result + s, s) == t;
  ensures nextOwner(\result, s) == t && (t >= s ==> nextOwner(\result - s, s) == t);
  pure int position(int t, int s) = s == 524288 ? t / 524288 * 1048576 + t % 524288 : s == 262144 ? t / 262144 * 524288 + t % 262144 : s == 131072 ? t / 131072 * 262144 + t % 131072 : s == 65536 ? t / 65536 * 131072 + t % 65536 : s == 32768 ? t / 32768 * 65536 + t % 32768 : s == 16384 ? t / 16384 * 32768 + t % 16384 : s == 8192 ? t / 8192 * 16384 + t % 8192 : s == 4096 ? t / 4096 * 8192 + t % 4096 : s == 2048 ? t / 2048 * 4096 + t % 2048 : s == 1024 ? t / 1024 * 2048 + t % 1024 : s == 512 ? t / 512 * 1024 + t % 512 : s == 256 ? t / 256 * 512 + t % 256 : s == 128 ? t / 128 * 256 + t % 128 : s == 64 ? t / 64 * 128 + t % 64 : s == 32 ? t / 32 * 64 + t % 32 : s == 16 ? t / 16 * 32 + t % 16 : s == 8 ? t / 8 * 16 + t % 8 : s == 4 ? t / 4 * 8 + t % 4 : s == 2 ? t / 2 * 4 + t % 2 : t / 1 * 2 + t % 1;

  // The kernel computes this position with a bit operation
  requires 0 <= t && t < 524288 && isStride(s);
  ensures s == 524288 ==> 2 * t - (t & (s - 1)) == position(t, 524288);
  ensures s == 262144 ==> 2 * t - (t & (s - 1)) == position(t, 262144);
  ensures s == 131072 ==> 2 * t - (t & (s - 1)) == position(t, 131072);
  ensures s == 65536 ==> 2 * t - (t & (s - 1)) == position(t, 65536);
  ensures s == 32768 ==> 2 * t - (t & (s - 1)) == position(t, 32768);
  ensures s == 16384 ==> 2 * t - (t & (s - 1)) == position(t, 16384);
  ensures s == 8192 ==> 2 * t - (t & (s - 1)) == position(t, 8192);
  ensures s == 4096 ==> 2 * t - (t & (s - 1)) == position(t, 4096);
  ensures s == 2048 ==> 2 * t - (t & (s - 1)) == position(t, 2048);
  ensures s == 1024 ==> 2 * t - (t & (s - 1)) == position(t, 1024);
  ensures s == 512 ==> 2 * t - (t & (s - 1)) == position(t, 512);
  ensures s == 256 ==> 2 * t - (t & (s - 1)) == position(t, 256);
  ensures s == 128 ==> 2 * t - (t & (s - 1)) == position(t, 128);
  ensures s == 64 ==> 2 * t - (t & (s - 1)) == position(t, 64);
  ensures s == 32 ==> 2 * t - (t & (s - 1)) == position(t, 32);
  ensures s == 16 ==> 2 * t - (t & (s - 1)) == position(t, 16);
  ensures s == 8 ==> 2 * t - (t & (s - 1)) == position(t, 8);
  ensures s == 4 ==> 2 * t - (t & (s - 1)) == position(t, 4);
  ensures s == 2 ==> 2 * t - (t & (s - 1)) == position(t, 2);
  ensures s == 1 ==> 2 * t - (t & (s - 1)) == position(t, 1);
  ensures 2 * t - (t & (s - 1)) == position(t, s);
  pure bool isPosition(uint t, uint s) = true;
@*/

/*@
  context Perm(keyA, write) ** Perm(valA, write) ** Perm(keyB, write) ** Perm(valB, write);
@*/
__device__ inline void Comparator(/*@unique<1>*/ uint &keyA, /*@unique<2>*/ uint &valA, /*@unique<1>*/ uint &keyB, /*@unique<2>*/ uint &valB, uint dir)
{
    uint t;

    if ((keyA > keyB) == dir) {
        t    = keyA;
        keyA = keyB;
        keyB = t;
        t    = valA;
        valA = valB;
        valB = t;
    }
}


/*@
  extract_body
  kernel_dim 1;
  // The host always sorts 1048576 elements
  context blockDim.x == 256 && gridDim.x == 2048;
  context_everywhere d_DstKey != NULL && \pointer_length(d_DstKey) == 1048576 && d_SrcKey == d_DstKey;
  context_everywhere d_DstVal != NULL && \pointer_length(d_DstVal) == 1048576 && d_SrcVal == d_DstVal;
  requires isStride(stride);
  requires 2 <= arrayLength && arrayLength <= 1048576 && 2 <= size && size <= 1048576;
  requires dir == 0 || dir == 1;
  context (\forall* int k; stride >= size / 2 && 0 <= k && k < 1048576 && threadIdx.x == owner(k, stride) % 256 && blockIdx.x == owner(k, stride) / 256; Perm({:d_DstKey[k]:}, write));
  context (\forall* int k; stride < size / 2 && 0 <= k && k < 1048576 && threadIdx.x == nextOwner(k, stride) % 256 && blockIdx.x == nextOwner(k, stride) / 256; Perm({:d_DstKey[k]:}, write));
  context (\forall* int k; stride >= size / 2 && 0 <= k && k < 1048576 && threadIdx.x == owner(k, stride) % 256 && blockIdx.x == owner(k, stride) / 256; Perm({:d_DstVal[k]:}, write));
  context (\forall* int k; stride < size / 2 && 0 <= k && k < 1048576 && threadIdx.x == nextOwner(k, stride) % 256 && blockIdx.x == nextOwner(k, stride) / 256; Perm({:d_DstVal[k]:}, write));
@*/
__global__ void oddEvenMergeGlobal(/*@unique<1>*/ uint *d_DstKey,
                                   /*@unique<2>*/ uint *d_DstVal,
                                   /*@unique<1>*/ uint *d_SrcKey,
                                   /*@unique<2>*/ uint *d_SrcVal,
                                   uint  arrayLength,
                                   uint  size,
                                   uint  stride,
                                   uint  dir)
{
    uint global_comparatorI = blockIdx.x * blockDim.x + threadIdx.x;

    // Odd-even merge
    uint pos = 2 * global_comparatorI - (global_comparatorI & (stride - 1));
    //@ assert isPosition(global_comparatorI, stride) && pos == position(global_comparatorI, stride);

    if (stride < size / 2) {
        uint offset = global_comparatorI & ((size / 2) - 1);

        if (offset >= stride) {
            uint keyA = d_SrcKey[pos - stride];
            uint valA = d_SrcVal[pos - stride];
            uint keyB = d_SrcKey[pos + 0];
            uint valB = d_SrcVal[pos + 0];

            Comparator(keyA, valA, keyB, valB, dir);

            d_DstKey[pos - stride] = keyA;
            d_DstVal[pos - stride] = valA;
            d_DstKey[pos + 0]      = keyB;
            d_DstVal[pos + 0]      = valB;
        }
    }
    else {
        uint keyA = d_SrcKey[pos + 0];
        uint valA = d_SrcVal[pos + 0];
        uint keyB = d_SrcKey[pos + stride];
        uint valB = d_SrcVal[pos + stride];

        Comparator(keyA, valA, keyB, valB, dir);

        d_DstKey[pos + 0]      = keyA;
        d_DstVal[pos + 0]      = valA;
        d_DstKey[pos + stride] = keyB;
        d_DstVal[pos + stride] = valB;
    }
}
