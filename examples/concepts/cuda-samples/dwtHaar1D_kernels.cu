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

//:: cases CudaSamplesDwtHaar1DKernels
//:: tool silicon
//:: verdict Pass

/* From NVIDIA/cuda-samples, cpp/5_Domain_Specific/dwtHaar1D/dwtHaar1D_kernel.cuh and constants of
 * dwtHaar1D.cu, with VerCors annotations. The kernels, and the host is in dwtHaar1D.cu. Changes: none,
 * except for annotations.
 *
 * Verified: memory safety and race freedom, for blocks of 512 threads and 10 levels, which is the
 * first step on a signal of any multiple of 1024 elements. (The host uses smaller blocks for
 * shorter signals, and for the last step.) In every level, half of the threads of the level before
 * are used, on elements that are twice as far apart. The function owner says which thread uses an
 * element of the shared memory in a level.
 *
 * Use --opaque-bitwise-operators: the bit operations are then arithmetic on powers of two. Also
 * use --no-infer-heap-context-into-frame and --no-dead-code-check, which save time.
 * --backend-option --moreJoins=1 saves more: the levels then no longer are separate paths.
 */

#include <cooperative_groups.h>
#include <cuda_runtime.h>

namespace cg = cooperative_groups;

#define INV_SQRT_2 0.70710678118654752440f;
const unsigned int LOG_NUM_BANKS = 4;
const unsigned int NUM_BANKS     = 16;

/*@
  extract_body
  kernel_dim 1;
  context blockDim.x == 512;
  context_everywhere od != NULL && \pointer_length(od) >= 512 * gridDim.x;
  context Perm({:od[threadIdx.x + 512 * blockIdx.x]:}, write);
@*/
__global__ void initValue(/*@unique<2>*/ float *od, float value)
{
    // Handle to thread block group
    cg::thread_block cta = cg::this_thread_block();
    // position of write into global memory
    unsigned int index = (blockIdx.x * blockDim.x) + threadIdx.x;

    od[index] = value;

    // sync after each decomposition step
    cg::sync(cta);
}

/*@
  // The approximation coefficients are in shared memory with a hole after every
  // 16 of them: coefficient e is at e + e / 16, so element k has coefficient
  // k - k / 17. In level i (from 1), thread t uses the coefficients t * 2^i and
  // t * 2^i + 2^(i - 1). This is the thread that uses element k, or -1. (Level 0
  // is the first step, in which thread t stores coefficient t.)
  requires 0 <= k && k < 543 && 0 <= i && i <= 10;
  ensures -1 <= \result && \result < 512;
  ensures i == 1 ==> \result < 256;
  ensures i == 2 ==> \result < 128;
  ensures i == 3 ==> \result < 64;
  ensures i == 4 ==> \result < 32;
  ensures i == 5 ==> \result < 16;
  ensures i == 6 ==> \result < 8;
  ensures i == 7 ==> \result < 4;
  ensures i == 8 ==> \result < 2;
  ensures i == 9 ==> \result < 1;
  ensures i == 10 ==> \result < 1;
  pure int owner(int k, int i) = i == 0 ? (k % 17 == 16 ? -1 : (k - k / 17)) : i == 1 ? (k % 17 == 16 ? -1 : (k - k / 17) / 2) : i == 2 ? (k % 17 == 16 || (k - k / 17) % 2 != 0 ? -1 : (k - k / 17) / 4) : i == 3 ? (k % 17 == 16 || (k - k / 17) % 4 != 0 ? -1 : (k - k / 17) / 8) : i == 4 ? (k % 17 == 16 || (k - k / 17) % 8 != 0 ? -1 : (k - k / 17) / 16) : i == 5 ? (k % 17 == 16 || (k - k / 17) % 16 != 0 ? -1 : (k - k / 17) / 32) : i == 6 ? (k % 17 == 16 || (k - k / 17) % 32 != 0 ? -1 : (k - k / 17) / 64) : i == 7 ? (k % 17 == 16 || (k - k / 17) % 64 != 0 ? -1 : (k - k / 17) / 128) : i == 8 ? (k % 17 == 16 || (k - k / 17) % 128 != 0 ? -1 : (k - k / 17) / 256) : i == 9 ? (k % 17 == 16 || (k - k / 17) % 256 != 0 ? -1 : (k - k / 17) / 512) : (k % 17 == 16 || (k - k / 17) % 512 != 0 ? -1 : (k - k / 17) / 1024);

  // An element that is used in the next level is also used in this one
  requires 0 <= k && k < 543 && 0 <= i && i <= 9;
  ensures \result == owner(k, i + 1);
  ensures i == 0 && 0 <= \result ==> 0 <= owner(k, 0);
  ensures i == 1 && 0 <= \result ==> 0 <= owner(k, 1);
  ensures i == 2 && 0 <= \result ==> 0 <= owner(k, 2);
  ensures i == 3 && 0 <= \result ==> 0 <= owner(k, 3);
  ensures i == 4 && 0 <= \result ==> 0 <= owner(k, 4);
  ensures i == 5 && 0 <= \result ==> 0 <= owner(k, 5);
  ensures i == 6 && 0 <= \result ==> 0 <= owner(k, 6);
  ensures i == 7 && 0 <= \result ==> 0 <= owner(k, 7);
  ensures i == 8 && 0 <= \result ==> 0 <= owner(k, 8);
  ensures i == 9 && 0 <= \result ==> 0 <= owner(k, 9);
  pure int nextOwner(int k, int i) = owner(k, i + 1);

  // The first element of thread t in level i, and the second
  requires 1 <= i && i <= 9 && 0 <= t;
  requires i == 1 ==> t < 256;
  requires i == 2 ==> t < 128;
  requires i == 3 ==> t < 64;
  requires i == 4 ==> t < 32;
  requires i == 5 ==> t < 16;
  requires i == 6 ==> t < 8;
  requires i == 7 ==> t < 4;
  requires i == 8 ==> t < 2;
  requires i == 9 ==> t < 1;
  ensures 0 <= \result && \result < 543;
  ensures i == 1 ==> owner(\result, 1) == t;
  ensures i == 2 ==> owner(\result, 2) == t;
  ensures i == 3 ==> owner(\result, 3) == t;
  ensures i == 4 ==> owner(\result, 4) == t;
  ensures i == 5 ==> owner(\result, 5) == t;
  ensures i == 6 ==> owner(\result, 6) == t;
  ensures i == 7 ==> owner(\result, 7) == t;
  ensures i == 8 ==> owner(\result, 8) == t;
  ensures i == 9 ==> owner(\result, 9) == t;
  pure int element0(int t, int i) = i == 1 ? (t * 2 + t * 2 / 16) : i == 2 ? (t * 4 + t * 4 / 16) : i == 3 ? (t * 8 + t * 8 / 16) : i == 4 ? (t * 16 + t * 16 / 16) : i == 5 ? (t * 32 + t * 32 / 16) : i == 6 ? (t * 64 + t * 64 / 16) : i == 7 ? (t * 128 + t * 128 / 16) : i == 8 ? (t * 256 + t * 256 / 16) : (t * 512 + t * 512 / 16);

  requires 1 <= i && i <= 9 && 0 <= t;
  requires i == 1 ==> t < 256;
  requires i == 2 ==> t < 128;
  requires i == 3 ==> t < 64;
  requires i == 4 ==> t < 32;
  requires i == 5 ==> t < 16;
  requires i == 6 ==> t < 8;
  requires i == 7 ==> t < 4;
  requires i == 8 ==> t < 2;
  requires i == 9 ==> t < 1;
  ensures 0 <= \result && \result < 543;
  ensures i == 1 ==> owner(\result, 1) == t;
  ensures i == 2 ==> owner(\result, 2) == t;
  ensures i == 3 ==> owner(\result, 3) == t;
  ensures i == 4 ==> owner(\result, 4) == t;
  ensures i == 5 ==> owner(\result, 5) == t;
  ensures i == 6 ==> owner(\result, 6) == t;
  ensures i == 7 ==> owner(\result, 7) == t;
  ensures i == 8 ==> owner(\result, 8) == t;
  ensures i == 9 ==> owner(\result, 9) == t;
  pure int element1(int t, int i) = i == 1 ? (t * 2 + 1 + (t * 2 + 1) / 16) : i == 2 ? (t * 4 + 2 + (t * 4 + 2) / 16) : i == 3 ? (t * 8 + 4 + (t * 8 + 4) / 16) : i == 4 ? (t * 16 + 8 + (t * 16 + 8) / 16) : i == 5 ? (t * 32 + 16 + (t * 32 + 16) / 16) : i == 6 ? (t * 64 + 32 + (t * 64 + 32) / 16) : i == 7 ? (t * 128 + 64 + (t * 128 + 64) / 16) : i == 8 ? (t * 256 + 128 + (t * 256 + 128) / 16) : (t * 512 + 256 + (t * 512 + 256) / 16);

  // The kernel computes these elements with shifts, and the element of od with a multiplication
  requires 0 <= t && 0 <= b && b < g && 1024 * g <= 2147483647;
  requires (i == 1 && n == 256 && t < 256 && off == 1 && e == t * 2) || (i == 2 && n == 128 && t < 128 && off == 2 && e == t * 4) || (i == 3 && n == 64 && t < 64 && off == 4 && e == t * 8) || (i == 4 && n == 32 && t < 32 && off == 8 && e == t * 16) || (i == 5 && n == 16 && t < 16 && off == 16 && e == t * 32) || (i == 6 && n == 8 && t < 8 && off == 32 && e == t * 64) || (i == 7 && n == 4 && t < 4 && off == 64 && e == t * 128) || (i == 8 && n == 2 && t < 2 && off == 128 && e == t * 256) || (i == 9 && n == 1 && t < 1 && off == 256 && e == t * 512);
  ensures i == 1 ==> e + (e >> 4) == element0(t, 1) && e + off + ((e + off) >> 4) == element1(t, 1) && n * g + b * n + t == 256 * g + 256 * b + t;
  ensures i == 2 ==> e + (e >> 4) == element0(t, 2) && e + off + ((e + off) >> 4) == element1(t, 2) && n * g + b * n + t == 128 * g + 128 * b + t;
  ensures i == 3 ==> e + (e >> 4) == element0(t, 3) && e + off + ((e + off) >> 4) == element1(t, 3) && n * g + b * n + t == 64 * g + 64 * b + t;
  ensures i == 4 ==> e + (e >> 4) == element0(t, 4) && e + off + ((e + off) >> 4) == element1(t, 4) && n * g + b * n + t == 32 * g + 32 * b + t;
  ensures i == 5 ==> e + (e >> 4) == element0(t, 5) && e + off + ((e + off) >> 4) == element1(t, 5) && n * g + b * n + t == 16 * g + 16 * b + t;
  ensures i == 6 ==> e + (e >> 4) == element0(t, 6) && e + off + ((e + off) >> 4) == element1(t, 6) && n * g + b * n + t == 8 * g + 8 * b + t;
  ensures i == 7 ==> e + (e >> 4) == element0(t, 7) && e + off + ((e + off) >> 4) == element1(t, 7) && n * g + b * n + t == 4 * g + 4 * b + t;
  ensures i == 8 ==> e + (e >> 4) == element0(t, 8) && e + off + ((e + off) >> 4) == element1(t, 8) && n * g + b * n + t == 2 * g + 2 * b + t;
  ensures i == 9 ==> e + (e >> 4) == element0(t, 9) && e + off + ((e + off) >> 4) == element1(t, 9) && n * g + b * n + t == 1 * g + 1 * b + t;
  ensures e + (e >> 4) == element0(t, i) && owner(element0(t, i), i) == t;
  ensures e + off + ((e + off) >> 4) == element1(t, i) && owner(element1(t, i), i) == t;
  pure bool isLevel(int i, int t, unsigned int n, unsigned int off, unsigned int e, int g, int b) = true;
@*/

/*@
  extract_body
  kernel_dim 1;
  // The first step on a signal of 1024 * gridDim.x elements
  context blockDim.x == 512;
  context_everywhere bdim == 512 && dlevels == 10 && slength_step_half == 512 * gridDim.x && 1024 * gridDim.x <= 2147483647;
  context_everywhere id != NULL && \pointer_length(id) == 1024 * gridDim.x;
  context_everywhere od != NULL && \pointer_length(od) == 1024 * gridDim.x;
  context_everywhere approx_final != NULL && \pointer_length(approx_final) == 1024 * gridDim.x;
  context \shared_mem_size(shared) == 1088;
  context (\forall* int j; 0 <= j && j < 2; Perm({:id[1024 * blockIdx.x + threadIdx.x + 512 * j]:}, 1\2));
  // The detail coefficients of every level. (The first is a quantifier with one element: the
  // prover then combines the permissions of all levels at the write to od in the loop)
  context (\forall* int j; 0 <= j && j < 1; Perm({:od[512 * gridDim.x + 512 * blockIdx.x + threadIdx.x + 512 * j]:}, write));
  context threadIdx.x < 256 ==> Perm({:od[256 * gridDim.x + 256 * blockIdx.x + threadIdx.x]:}, write);
  context threadIdx.x < 128 ==> Perm({:od[128 * gridDim.x + 128 * blockIdx.x + threadIdx.x]:}, write);
  context threadIdx.x < 64 ==> Perm({:od[64 * gridDim.x + 64 * blockIdx.x + threadIdx.x]:}, write);
  context threadIdx.x < 32 ==> Perm({:od[32 * gridDim.x + 32 * blockIdx.x + threadIdx.x]:}, write);
  context threadIdx.x < 16 ==> Perm({:od[16 * gridDim.x + 16 * blockIdx.x + threadIdx.x]:}, write);
  context threadIdx.x < 8 ==> Perm({:od[8 * gridDim.x + 8 * blockIdx.x + threadIdx.x]:}, write);
  context threadIdx.x < 4 ==> Perm({:od[4 * gridDim.x + 4 * blockIdx.x + threadIdx.x]:}, write);
  context threadIdx.x < 2 ==> Perm({:od[2 * gridDim.x + 2 * blockIdx.x + threadIdx.x]:}, write);
  context threadIdx.x < 1 ==> Perm({:od[1 * gridDim.x + 1 * blockIdx.x + threadIdx.x]:}, write);
  context threadIdx.x == 0 ==> Perm({:approx_final[blockIdx.x]:}, write);
  requires (\forall* int j; 0 <= j && j < 2; Perm({:shared[threadIdx.x + 512 * j]:}, write));
@*/
__global__ void dwtHaar1D(/*@unique<1>*/ float *id,
                          /*@unique<2>*/ float *od,
                          /*@unique<3>*/ float *approx_final,
                          const unsigned int dlevels,
                          const unsigned int slength_step_half,
                          const int          bdim)
{
    // Handle to thread block group
    cg::thread_block cta = cg::this_thread_block();

    // shared memory for part of the signal
    extern __shared__ float shared[];

    // thread runtime environment, 1D parametrization
    const int gdim = gridDim.x;
    // const int bdim = blockDim.x;
    const int bid = blockIdx.x;
    const int tid = threadIdx.x;

    // global thread id (w.r.t. to total data set)
    const int    tid_global = (bid * bdim) + tid;
    unsigned int idata      = (bid * (2 * bdim)) + tid;

    // read data from global memory
    shared[tid]        = id[idata];
    shared[tid + bdim] = id[idata + bdim];
    /*@
      requires (\forall* int j; 0 <= j && j < 2; Perm({:shared[threadIdx.x + 512 * j]:}, write));
      ensures (\forall* int j; 0 <= j && j < 2; Perm({:shared[2 * threadIdx.x + j]:}, write));
    @*/
    cg::sync(cta);
    //@ assert perm(shared[2 * tid + 0]) == write && perm(shared[2 * tid + 1]) == write;

    // this operation has a two way bank conflicts for all threads, this are two
    // additional cycles for each warp -- all alternatives to avoid this bank
    // conflict are more expensive than the one cycle introduced by serialization
    float data0 = shared[2 * tid];
    float data1 = shared[(2 * tid) + 1];
    /*@
      requires (\forall* int j; 0 <= j && j < 2; Perm({:shared[2 * threadIdx.x + j]:}, write));
      ensures (\forall* int k; 0 <= k && k < 543 && threadIdx.x == owner(k, 0); Perm({:shared[k]:}, write));
    @*/
    cg::sync(cta);

    // detail coefficient, not further referenced so directly store in
    // global memory
    od[tid_global + slength_step_half] = (data0 - data1) * INV_SQRT_2;

    // offset to avoid bank conflicts
    // see the scan example for a more detailed description
    unsigned int atid = tid + (tid >> LOG_NUM_BANKS);

    // approximation coefficient
    // store in shared memory for further decomposition steps in this global step
    //@ assert atid == tid + tid / 16 && atid / 17 == tid / 16 && owner(atid, 0) == tid;
    shared[atid] = (data0 + data1) * INV_SQRT_2;

    // all threads have to write approximation coefficient to shared memory before
    // next steps can take place
    /*@
      requires (\forall* int k; 0 <= k && k < 543 && threadIdx.x == owner(k, 0); Perm({:shared[k]:}, write));
      ensures (\forall* int k; 0 <= k && k < 543 && threadIdx.x == nextOwner(k, 0); Perm({:shared[k]:}, write));
    @*/
    cg::sync(cta);

    // early out if possible
    // the compiler removes this part from the source because dlevels is
    // a constant shader input
    // note: syncthreads in bodies of branches can lead to dead-locks unless
    // the condition evaluates the same way for ALL threads of a block, as in
    // this case
    if (dlevels > 1) {
        // offset to second element in shared element which has to be used for the
        // decomposition, effectively 2^(i - 1)
        unsigned int offset_neighbor = 1;
        // number of active threads per decomposition level
        // identical to the offset for the detail coefficients
        unsigned int num_threads = bdim >> 1;

        // index for the first element of the pair to process
        // the representation is still compact (and therefore still tid * 2)
        // because the first step operated on registers and only the result has been
        // written to shared memory
        unsigned int idata0 = tid * 2;

        // offset levels to make the loop more efficient
        /*@
          loop_invariant 1 <= i && i <= 10;
          // A thread that is not used any longer does not change its variables
          loop_invariant tid >= num_threads || (i == 1 && num_threads == 256 && offset_neighbor == 1 && idata0 == tid * 2) || (i == 2 && num_threads == 128 && offset_neighbor == 2 && idata0 == tid * 4) || (i == 3 && num_threads == 64 && offset_neighbor == 4 && idata0 == tid * 8) || (i == 4 && num_threads == 32 && offset_neighbor == 8 && idata0 == tid * 16) || (i == 5 && num_threads == 16 && offset_neighbor == 16 && idata0 == tid * 32) || (i == 6 && num_threads == 8 && offset_neighbor == 32 && idata0 == tid * 64) || (i == 7 && num_threads == 4 && offset_neighbor == 64 && idata0 == tid * 128) || (i == 8 && num_threads == 2 && offset_neighbor == 128 && idata0 == tid * 256) || (i == 9 && num_threads == 1 && offset_neighbor == 256 && idata0 == tid * 512) || (i == 10 && num_threads == 0 && offset_neighbor == 512 && idata0 == tid * 1024);
          loop_invariant tid >= num_threads ==> ((i == 1 && tid >= 256) || (i == 2 && tid >= 128) || (i == 3 && tid >= 64) || (i == 4 && tid >= 32) || (i == 5 && tid >= 16) || (i == 6 && tid >= 8) || (i == 7 && tid >= 4) || (i == 8 && tid >= 2) || (i == 9 && tid >= 1) || (i == 10 && tid >= 0));
          loop_invariant (\forall* int j; 0 <= j && j < 1; Perm({:od[512 * gridDim.x + 512 * blockIdx.x + threadIdx.x + 512 * j]:}, write));
          loop_invariant threadIdx.x < 256 ==> Perm({:od[256 * gridDim.x + 256 * blockIdx.x + threadIdx.x]:}, write);
          loop_invariant threadIdx.x < 128 ==> Perm({:od[128 * gridDim.x + 128 * blockIdx.x + threadIdx.x]:}, write);
          loop_invariant threadIdx.x < 64 ==> Perm({:od[64 * gridDim.x + 64 * blockIdx.x + threadIdx.x]:}, write);
          loop_invariant threadIdx.x < 32 ==> Perm({:od[32 * gridDim.x + 32 * blockIdx.x + threadIdx.x]:}, write);
          loop_invariant threadIdx.x < 16 ==> Perm({:od[16 * gridDim.x + 16 * blockIdx.x + threadIdx.x]:}, write);
          loop_invariant threadIdx.x < 8 ==> Perm({:od[8 * gridDim.x + 8 * blockIdx.x + threadIdx.x]:}, write);
          loop_invariant threadIdx.x < 4 ==> Perm({:od[4 * gridDim.x + 4 * blockIdx.x + threadIdx.x]:}, write);
          loop_invariant threadIdx.x < 2 ==> Perm({:od[2 * gridDim.x + 2 * blockIdx.x + threadIdx.x]:}, write);
          loop_invariant threadIdx.x < 1 ==> Perm({:od[1 * gridDim.x + 1 * blockIdx.x + threadIdx.x]:}, write);
          loop_invariant (\forall* int k; 0 <= k && k < 543 && threadIdx.x == owner(k, i); Perm({:shared[k]:}, write));
          decreases 10 - i;
        @*/
        for (unsigned int i = 1; i < dlevels; ++i) {
            // Non-coalesced writes occur if the number of active threads becomes
            // less than 16 for a block because the start address for the first
            // block is not always aligned with 64 byte which is necessary for
            // coalesced access. However, the problem only occurs at high levels
            // with only a small number of active threads so that the total number of
            // non-coalesced access is rather small and does not justify the
            // computations which are necessary to avoid these uncoalesced writes
            // (this has been tested and verified)
            if (tid < num_threads) {
                // update stride, with each decomposition level the stride grows by a
                // factor of 2
                unsigned int idata1 = idata0 + offset_neighbor;

                // position of write into global memory
                unsigned int g_wpos = (num_threads * gdim) + (bid * num_threads) + tid;

                // compute wavelet decomposition step

                // offset to avoid bank conflicts
                unsigned int c_idata0 = idata0 + (idata0 >> LOG_NUM_BANKS);
                unsigned int c_idata1 = idata1 + (idata1 >> LOG_NUM_BANKS);

                // detail coefficient, not further modified so directly store
                // in global memory
                //@ assert isLevel(i, tid, num_threads, offset_neighbor, idata0, gridDim.x, blockIdx.x);
                //@ assert c_idata0 == element0(tid, i) && c_idata1 == element1(tid, i);
                od[g_wpos] = (shared[c_idata0] - shared[c_idata1]) * INV_SQRT_2;

                // approximation coefficient
                // note that the representation in shared memory becomes rather sparse
                // (with a lot of holes inbetween) but the storing scheme in global
                // memory guarantees that the common representation (approx, detail_0,
                // detail_1, ...)
                // is achieved
                shared[c_idata0] = (shared[c_idata0] + shared[c_idata1]) * INV_SQRT_2;

                // update storage offset for details
                num_threads = num_threads >> 1; // div 2
                offset_neighbor <<= 1;          // mul 2
                idata0 = idata0 << 1;           // mul 2
            }

            // sync after each decomposition step
            /*@
              requires 1 <= i && i <= 9;
              requires (\forall* int k; 0 <= k && k < 543 && threadIdx.x == owner(k, i); Perm({:shared[k]:}, write));
              ensures (\forall* int k; 0 <= k && k < 543 && threadIdx.x == nextOwner(k, i); Perm({:shared[k]:}, write));
            @*/
            cg::sync(cta);
        }

        // write the top most level element for the next decomposition steps
        // which are performed after an interlock synchronization on host side
        if (0 == tid) {
            //@ assert owner(0, 10) == 0;
            approx_final[bid] = shared[0];
        }

    } // end early out if possible
}
