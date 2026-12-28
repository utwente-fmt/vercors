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

//:: cases CudaSamplesBinomialOptionsKernel
//:: tool silicon
//:: verdict Pass

/* From NVIDIA/cuda-samples, cpp/5_Domain_Specific/binomialOptions/binomialOptions_kernel.cu,
 * with VerCors annotations. Only the version with floats. The code of the kernel is
 * unchanged; the host code is left out.
 *
 * Verified: memory safety and race freedom of the kernel, for any number of
 * options up to 1024: the threads of a block exchange elements through shared
 * memory with two barriers per step.
 */

#include <cooperative_groups.h>
#include <cuda_runtime.h>

namespace cg = cooperative_groups;

typedef float real;
#define NUM_STEPS 2048
#define MAX_OPTIONS 1024

// Preprocessed input option data
typedef struct
{
    real S;
    real X;
    real vDt;
    real puByDf;
    real pdByDf;
} __TOptionData;
static __constant__ __TOptionData d_OptionData[MAX_OPTIONS];
static __device__ real            d_CallValue[MAX_OPTIONS];

////////////////////////////////////////////////////////////////////////////////
// Overloaded shortcut functions for different precision modes
////////////////////////////////////////////////////////////////////////////////
__device__ inline float expiryCallValue(float S, float X, float vDt, int i)
{
    float d = S * __expf(vDt * (2.0f * i - NUM_STEPS)) - X;
    return (d > 0.0F) ? d : 0.0F;
}

////////////////////////////////////////////////////////////////////////////////
// GPU kernel
////////////////////////////////////////////////////////////////////////////////
#define THREADBLOCK_SIZE 128
#define ELEMS_PER_THREAD (NUM_STEPS / THREADBLOCK_SIZE)
#if NUM_STEPS % THREADBLOCK_SIZE
#error Bad constants
#endif

/*@
  extract_body
  kernel_dim 1;
  context blockDim.x == 128 && gridDim.x <= 1024;
  context Perm({:d_OptionData[blockIdx.x]:}.S, 1\256);
  context Perm({:d_OptionData[blockIdx.x]:}.X, 1\256);
  context Perm({:d_OptionData[blockIdx.x]:}.vDt, 1\256);
  context Perm({:d_OptionData[blockIdx.x]:}.puByDf, 1\256);
  context Perm({:d_OptionData[blockIdx.x]:}.pdByDf, 1\256);
  context threadIdx.x == 0 ==> Perm({:d_CallValue[blockIdx.x]:}, write);
  requires Perm({:call_exchange[threadIdx.x]:}, write);
  requires threadIdx.x == 0 ==> Perm(call_exchange[128], write);
@*/
__global__ void binomialOptionsKernel()
{
    // Handle to thread block group
    cg::thread_block cta = cg::this_thread_block();
    __shared__ real  call_exchange[THREADBLOCK_SIZE + 1];

    const int  tid    = threadIdx.x;
    const real S      = d_OptionData[blockIdx.x].S;
    const real X      = d_OptionData[blockIdx.x].X;
    const real vDt    = d_OptionData[blockIdx.x].vDt;
    const real puByDf = d_OptionData[blockIdx.x].puByDf;
    const real pdByDf = d_OptionData[blockIdx.x].pdByDf;

    real call[ELEMS_PER_THREAD + 1];
#pragma unroll
    /*@
      loop_invariant 0 <= i && i <= 16;
      loop_invariant call != NULL && \pointer_length(call) == 17;
      loop_invariant (\forall* int k; 0 <= k && k < 17; Perm({:call[k]:}, write));
      decreases 16 - i;
    @*/
    for (int i = 0; i < ELEMS_PER_THREAD; ++i)
        call[i] = expiryCallValue(S, X, vDt, tid * ELEMS_PER_THREAD + i);

    if (tid == 0)
        call_exchange[THREADBLOCK_SIZE] = expiryCallValue(S, X, vDt, NUM_STEPS);

    int final_it = max(0, tid * ELEMS_PER_THREAD - 1);

#pragma unroll 16
    /*@
      loop_invariant 0 <= i && i <= 2048;
      loop_invariant call != NULL && \pointer_length(call) == 17;
      loop_invariant (\forall* int k; 0 <= k && k < 17; Perm({:call[k]:}, write));
      loop_invariant Perm(call_exchange[tid], write);
      loop_invariant tid == 0 ==> Perm(call_exchange[128], write);
      decreases i;
    @*/
    for (int i = NUM_STEPS; i > 0; --i) {
        call_exchange[tid] = call[0];
        // every thread gets the element of the next thread
        /*@
          requires Perm({:call_exchange[threadIdx.x]:}, write);
          requires threadIdx.x == 0 ==> Perm(call_exchange[128], write);
          ensures Perm({:call_exchange[threadIdx.x + 1]:}, write);
          ensures threadIdx.x == 0 ==> Perm(call_exchange[0], write);
        @*/
        cg::sync(cta);
        call[ELEMS_PER_THREAD] = call_exchange[tid + 1];
        // and gives it back
        /*@
          requires Perm({:call_exchange[threadIdx.x + 1]:}, write);
          requires threadIdx.x == 0 ==> Perm(call_exchange[0], write);
          ensures Perm({:call_exchange[threadIdx.x]:}, write);
          ensures threadIdx.x == 0 ==> Perm(call_exchange[128], write);
        @*/
        cg::sync(cta);

        if (i > final_it) {
#pragma unroll
            /*@
              loop_invariant 0 <= j && j <= 16;
              loop_invariant call != NULL && \pointer_length(call) == 17;
              loop_invariant (\forall* int k; 0 <= k && k < 17; Perm({:call[k]:}, write));
              decreases 16 - j;
            @*/
            for (int j = 0; j < ELEMS_PER_THREAD; ++j)
                call[j] = puByDf * call[j + 1] + pdByDf * call[j];
        }
    }

    if (tid == 0) {
        d_CallValue[blockIdx.x] = call[0];
    }
}
