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

//:: cases CudaSamplesSortingNetworksOddEvenMergeSortShared
//:: tool silicon
//:: verdict Pass

/* From NVIDIA/cuda-samples, cpp/2_Concepts_and_Techniques/sortingNetworks/oddEvenMergeSort.cu, with
 * VerCors annotations. The kernel oddEvenMergeSortShared, without the host code. Changes: none, except for
 * annotations.
 *
 * Verified: memory safety and race freedom, for vectors of 2 up to 1024 elements.
 * The function owner says which thread has an element in a stage of the sort. At every
 * barrier, the threads exchange the elements in shared memory accordingly. Not verified: that the
 * result is sorted.
 *
 * Use --opaque-bitwise-operators: the bit operations are then arithmetic on powers of two. With
 * --no-dead-code-check and --backend-option=--checkTimeout=100, this takes 8 minutes. That is too
 * long for a regression test, so there is none.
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
  pure bool isStride(int s) = s == 1 || s == 2 || s == 4 || s == 8 || s == 16 || s == 32 || s == 64 || s == 128 || s == 256 || s == 512;

  // The thread that compares element k with element k + s or k - s, in the first
  // stage of a merge
  requires 0 <= k && k < 1024 && isStride(s);
  ensures 0 <= \result && \result < 512;
  pure int owner(int k, int s) = s == 512 ? k / 1024 * 512 + k % 512 : s == 256 ? k / 512 * 256 + k % 256 : s == 128 ? k / 256 * 128 + k % 128 : s == 64 ? k / 128 * 64 + k % 64 : s == 32 ? k / 64 * 32 + k % 32 : s == 16 ? k / 32 * 16 + k % 16 : s == 8 ? k / 16 * 8 + k % 8 : s == 4 ? k / 8 * 4 + k % 4 : s == 2 ? k / 4 * 2 + k % 2 : k / 2 * 1 + k % 1;

  // The same for the later stages, that compare the second half of a group with
  // the first half of the next. (Modulo: some thread keeps the elements
  // that are not compared)
  requires 0 <= k && k < 1024 && isStride(s);
  ensures 0 <= \result && \result < 512;
  pure int nextOwner(int k, int s) = s == 512 ? ((k + 512) / 1024 * 512 + k % 512) % 512 : s == 256 ? ((k + 256) / 512 * 256 + k % 256) % 512 : s == 128 ? ((k + 128) / 256 * 128 + k % 128) % 512 : s == 64 ? ((k + 64) / 128 * 64 + k % 64) % 512 : s == 32 ? ((k + 32) / 64 * 32 + k % 32) % 512 : s == 16 ? ((k + 16) / 32 * 16 + k % 16) % 512 : s == 8 ? ((k + 8) / 16 * 8 + k % 8) % 512 : s == 4 ? ((k + 4) / 8 * 4 + k % 4) % 512 : s == 2 ? ((k + 2) / 4 * 2 + k % 2) % 512 : ((k + 1) / 2 * 1 + k % 1) % 512;

  // The one of the two that fits the stage
  requires 0 <= k && k < 1024 && isStride(s);
  ensures 0 <= \result && \result < 512;
  ensures \result == (first ? owner(k, s) : nextOwner(k, s));
  pure int stageOwner(int k, int s, bool first) = first ? owner(k, s) : nextOwner(k, s);

  // One of the elements that thread t compares. The other is s further in the
  // first stage, and s back in the later stages
  requires 0 <= t && t < 512 && isStride(s);
  ensures 0 <= \result && \result + s < 1024;
  ensures t >= s ==> \result >= s;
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
  pure int position(int t, int s) = s == 512 ? t / 512 * 1024 + t % 512 : s == 256 ? t / 256 * 512 + t % 256 : s == 128 ? t / 128 * 256 + t % 128 : s == 64 ? t / 64 * 128 + t % 64 : s == 32 ? t / 32 * 64 + t % 32 : s == 16 ? t / 16 * 32 + t % 16 : s == 8 ? t / 8 * 16 + t % 8 : s == 4 ? t / 4 * 8 + t % 4 : s == 2 ? t / 2 * 4 + t % 2 : t / 1 * 2 + t % 1;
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
  context blockDim.x == 512;
  context_everywhere d_DstKey != NULL && \pointer_length(d_DstKey) == 1024 * gridDim.x;
  context_everywhere d_SrcKey != NULL && \pointer_length(d_SrcKey) == 1024 * gridDim.x;
  context_everywhere d_DstVal != NULL && \pointer_length(d_DstVal) == 1024 * gridDim.x;
  context_everywhere d_SrcVal != NULL && \pointer_length(d_SrcVal) == 1024 * gridDim.x;
  context_everywhere 1024 * gridDim.x <= 2147483647;
  requires arrayLength == 1024 || (arrayLength != 1 && isStride(arrayLength));
  requires dir == 0 || dir == 1;
  context (\forall* int i; 0 <= i && i < 2; Perm({:d_DstKey[threadIdx.x + 512 * i + 1024 * blockIdx.x]:}, write));
  context (\forall* int i; 0 <= i && i < 2; Perm({:d_DstVal[threadIdx.x + 512 * i + 1024 * blockIdx.x]:}, write));
  context (\forall* int i; 0 <= i && i < 2; Perm({:d_SrcKey[threadIdx.x + 512 * i + 1024 * blockIdx.x]:}, read));
  context (\forall* int i; 0 <= i && i < 2; Perm({:d_SrcVal[threadIdx.x + 512 * i + 1024 * blockIdx.x]:}, read));
  requires Perm({:s_key[threadIdx.x]:}, write) ** Perm({:s_key[threadIdx.x + 512]:}, write);
  requires Perm({:s_val[threadIdx.x]:}, write) ** Perm({:s_val[threadIdx.x + 512]:}, write);
@*/
__global__ void
oddEvenMergeSortShared(/*@unique<1>*/ uint *d_DstKey, /*@unique<2>*/ uint *d_DstVal, /*@unique<3>*/ uint *d_SrcKey, /*@unique<4>*/ uint *d_SrcVal, uint arrayLength, uint dir)
{
    // Handle to thread block group
    cg::thread_block cta = cg::this_thread_block();
    // Shared memory storage for one or more small vectors
    __shared__ uint s_key[SHARED_SIZE_LIMIT];
    __shared__ uint s_val[SHARED_SIZE_LIMIT];

    // Offset to the beginning of subbatch and load data
    d_SrcKey += blockIdx.x * SHARED_SIZE_LIMIT + threadIdx.x;
    d_SrcVal += blockIdx.x * SHARED_SIZE_LIMIT + threadIdx.x;
    d_DstKey += blockIdx.x * SHARED_SIZE_LIMIT + threadIdx.x;
    d_DstVal += blockIdx.x * SHARED_SIZE_LIMIT + threadIdx.x;
    s_key[threadIdx.x + 0]                       = d_SrcKey[0];
    s_val[threadIdx.x + 0]                       = d_SrcVal[0];
    s_key[threadIdx.x + (SHARED_SIZE_LIMIT / 2)] = d_SrcKey[(SHARED_SIZE_LIMIT / 2)];
    s_val[threadIdx.x + (SHARED_SIZE_LIMIT / 2)] = d_SrcVal[(SHARED_SIZE_LIMIT / 2)];

    // The last stage: it decides which elements a thread has
    //@ ghost int last = 512;
    //@ ghost bool first = true;
    /*@
      loop_invariant isStride(last) && 2 <= size && (size == 2048 || size == 1024 || isStride(size));
      loop_invariant (\forall* int k; 0 <= k && k < 1024 && threadIdx.x == stageOwner(k, last, first); Perm({:s_key[k]:}, write));
      loop_invariant (\forall* int k; 0 <= k && k < 1024 && threadIdx.x == stageOwner(k, last, first); Perm({:s_val[k]:}, write));
      decreases 2048 - size;
    @*/
    for (uint size = 2; size <= arrayLength; size <<= 1) {
        uint stride = size / 2;
        uint offset = threadIdx.x & (stride - 1);

        {
            /*@
              requires (\forall* int k; 0 <= k && k < 1024 && threadIdx.x == stageOwner(k, last, first); Perm({:s_key[k]:}, write));
              requires (\forall* int k; 0 <= k && k < 1024 && threadIdx.x == stageOwner(k, last, first); Perm({:s_val[k]:}, write));
              requires isStride(last) && isStride(stride);
              ensures (\forall* int k; 0 <= k && k < 1024 && threadIdx.x == stageOwner(k, stride, true); Perm({:s_key[k]:}, write));
              ensures (\forall* int k; 0 <= k && k < 1024 && threadIdx.x == stageOwner(k, stride, true); Perm({:s_val[k]:}, write));
            @*/
            cg::sync(cta);
            //@ ghost last = stride;
            //@ ghost first = true;
            uint pos = 2 * threadIdx.x - (threadIdx.x & (stride - 1));
            /*@ ghost
            if (stride == 512) { assert pos == position(threadIdx.x, 512); }
            else if (stride == 256) { assert pos == position(threadIdx.x, 256); }
            else if (stride == 128) { assert pos == position(threadIdx.x, 128); }
            else if (stride == 64) { assert pos == position(threadIdx.x, 64); }
            else if (stride == 32) { assert pos == position(threadIdx.x, 32); }
            else if (stride == 16) { assert pos == position(threadIdx.x, 16); }
            else if (stride == 8) { assert pos == position(threadIdx.x, 8); }
            else if (stride == 4) { assert pos == position(threadIdx.x, 4); }
            else if (stride == 2) { assert pos == position(threadIdx.x, 2); }
            else { assert pos == position(threadIdx.x, 1); }
            @*/
            Comparator(s_key[pos + 0], s_val[pos + 0], s_key[pos + stride], s_val[pos + stride], dir);
            stride >>= 1;
        }

        /*@
          loop_invariant isStride(last) && (stride == 0 || isStride(stride)) && offset <= threadIdx.x;
          loop_invariant (\forall* int k; 0 <= k && k < 1024 && threadIdx.x == stageOwner(k, last, first); Perm({:s_key[k]:}, write));
          loop_invariant (\forall* int k; 0 <= k && k < 1024 && threadIdx.x == stageOwner(k, last, first); Perm({:s_val[k]:}, write));
          decreases stride;
        @*/
        for (; stride > 0; stride >>= 1) {
            /*@
              requires (\forall* int k; 0 <= k && k < 1024 && threadIdx.x == stageOwner(k, last, first); Perm({:s_key[k]:}, write));
              requires (\forall* int k; 0 <= k && k < 1024 && threadIdx.x == stageOwner(k, last, first); Perm({:s_val[k]:}, write));
              requires isStride(last) && isStride(stride);
              ensures (\forall* int k; 0 <= k && k < 1024 && threadIdx.x == stageOwner(k, stride, false); Perm({:s_key[k]:}, write));
              ensures (\forall* int k; 0 <= k && k < 1024 && threadIdx.x == stageOwner(k, stride, false); Perm({:s_val[k]:}, write));
            @*/
            cg::sync(cta);
            //@ ghost last = stride;
            //@ ghost first = false;
            uint pos = 2 * threadIdx.x - (threadIdx.x & (stride - 1));
            /*@ ghost
            if (stride == 512) { assert pos == position(threadIdx.x, 512); }
            else if (stride == 256) { assert pos == position(threadIdx.x, 256); }
            else if (stride == 128) { assert pos == position(threadIdx.x, 128); }
            else if (stride == 64) { assert pos == position(threadIdx.x, 64); }
            else if (stride == 32) { assert pos == position(threadIdx.x, 32); }
            else if (stride == 16) { assert pos == position(threadIdx.x, 16); }
            else if (stride == 8) { assert pos == position(threadIdx.x, 8); }
            else if (stride == 4) { assert pos == position(threadIdx.x, 4); }
            else if (stride == 2) { assert pos == position(threadIdx.x, 2); }
            else { assert pos == position(threadIdx.x, 1); }
            @*/

            if (offset >= stride)
                Comparator(s_key[pos - stride], s_val[pos - stride], s_key[pos + 0], s_val[pos + 0], dir);
        }
    }

    /*@
      requires (\forall* int k; 0 <= k && k < 1024 && threadIdx.x == stageOwner(k, last, first); Perm({:s_key[k]:}, write));
      requires (\forall* int k; 0 <= k && k < 1024 && threadIdx.x == stageOwner(k, last, first); Perm({:s_val[k]:}, write));
      requires isStride(last);
      ensures Perm({:s_key[threadIdx.x]:}, write) ** Perm({:s_key[threadIdx.x + 512]:}, write);
      ensures Perm({:s_val[threadIdx.x]:}, write) ** Perm({:s_val[threadIdx.x + 512]:}, write);
    @*/
    cg::sync(cta);
    d_DstKey[0]                       = s_key[threadIdx.x + 0];
    d_DstVal[0]                       = s_val[threadIdx.x + 0];
    d_DstKey[(SHARED_SIZE_LIMIT / 2)] = s_key[threadIdx.x + (SHARED_SIZE_LIMIT / 2)];
    d_DstVal[(SHARED_SIZE_LIMIT / 2)] = s_val[threadIdx.x + (SHARED_SIZE_LIMIT / 2)];
}
