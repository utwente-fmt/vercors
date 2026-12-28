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

//:: cases CudaSamplesScalarProdKernel
//:: tool silicon
//:: verdict Pass

/* From NVIDIA/cuda-samples, cpp/2_Concepts_and_Techniques/scalarProd/scalarProd_kernel.cuh,
 * with VerCors annotations. The code of the kernel is unchanged; the host code is left out.
 *
 * Verified: memory safety and race freedom, for the sizes of the sample (256 pairs of
 * vectors with 4096 elements), 128 blocks and 256 threads per block.
 */

#include <cooperative_groups.h>
#include <cuda_runtime.h>

namespace cg = cooperative_groups;

#define IMUL(a, b) __mul24(a, b)

///////////////////////////////////////////////////////////////////////////////
// Calculate scalar products of VectorN vectors of ElementN elements on GPU
// Parameters restrictions:
// 1) ElementN is strongly preferred to be a multiple of warp size to
//    meet alignment constraints of memory coalescing.
// 2) ACCUM_N must be a power of two.
///////////////////////////////////////////////////////////////////////////////
#define ACCUM_N 1024
/*@
  extract_body
  kernel_dim 1;
  context blockDim.x == 256 && gridDim.x == 128;
  context_everywhere vectorN == 256 && elementN == 4096;
  context_everywhere d_C != NULL && \pointer_length(d_C) == 256;
  context_everywhere d_A != NULL && \pointer_length(d_A) == 1048576;
  context_everywhere d_B != NULL && \pointer_length(d_B) == 1048576;
  context threadIdx.x == 0 ==> (\forall* int q; 0 <= q && q < 2; Perm({:d_C[blockIdx.x + 128 * q]:}, write));
  context (\forall* int q, int m; 0 <= q && q < 2 && 0 <= m && m < 16; Perm({:d_A[threadIdx.x + 256 * m + 4096 * blockIdx.x + 524288 * q]:}, 1\2));
  context (\forall* int q, int m; 0 <= q && q < 2 && 0 <= m && m < 16; Perm({:d_B[threadIdx.x + 256 * m + 4096 * blockIdx.x + 524288 * q]:}, 1\2));
  requires (\forall* int k; 0 <= k && k < 4; Perm({:accumResult[threadIdx.x + 256 * k]:}, write));
@*/
__global__ void scalarProdGPU(/*@unique<1>*/ float *d_C, /*@unique<2>*/ float *d_A, /*@unique<3>*/ float *d_B, int vectorN, int elementN)
{
    // Handle to thread block group
    cg::thread_block cta = cg::this_thread_block();
    // Accumulators cache
    __shared__ float accumResult[ACCUM_N];

    ////////////////////////////////////////////////////////////////////////////
    // Cycle through every pair of vectors,
    // taking into account that vector counts can be different
    // from total number of thread blocks
    ////////////////////////////////////////////////////////////////////////////
    /*@
      loop_invariant vec == blockIdx.x || vec == blockIdx.x + 128 || vec == blockIdx.x + 256;
      loop_invariant threadIdx.x == 0 ==> (\forall* int q; 0 <= q && q < 2; Perm({:d_C[blockIdx.x + 128 * q]:}, write));
      loop_invariant (\forall* int q, int m; 0 <= q && q < 2 && 0 <= m && m < 16; Perm({:d_A[threadIdx.x + 256 * m + 4096 * blockIdx.x + 524288 * q]:}, 1\2));
      loop_invariant (\forall* int q, int m; 0 <= q && q < 2 && 0 <= m && m < 16; Perm({:d_B[threadIdx.x + 256 * m + 4096 * blockIdx.x + 524288 * q]:}, 1\2));
      loop_invariant (\forall* int k; 0 <= k && k < 4; Perm({:accumResult[threadIdx.x + 256 * k]:}, write));
      decreases 512 - vec;
    @*/
    for (int vec = blockIdx.x; vec < vectorN; vec += gridDim.x) {
        int vectorBase = IMUL(elementN, vec);
        int vectorEnd  = vectorBase + elementN;

        ////////////////////////////////////////////////////////////////////////
        // Each accumulator cycles through vectors with
        // stride equal to number of total number of accumulators ACCUM_N
        // At this stage ACCUM_N is only preferred be a multiple of warp size
        // to meet memory coalescing alignment constraints.
        ////////////////////////////////////////////////////////////////////////
        /*@
          loop_invariant iAccum == threadIdx.x || iAccum == threadIdx.x + 256 || iAccum == threadIdx.x + 512 || iAccum == threadIdx.x + 768 || iAccum == threadIdx.x + 1024;
          loop_invariant threadIdx.x == 0 ==> (\forall* int q; 0 <= q && q < 2; Perm({:d_C[blockIdx.x + 128 * q]:}, write));
          loop_invariant (\forall* int q, int m; 0 <= q && q < 2 && 0 <= m && m < 16; Perm({:d_A[threadIdx.x + 256 * m + 4096 * blockIdx.x + 524288 * q]:}, 1\2));
          loop_invariant (\forall* int q, int m; 0 <= q && q < 2 && 0 <= m && m < 16; Perm({:d_B[threadIdx.x + 256 * m + 4096 * blockIdx.x + 524288 * q]:}, 1\2));
          loop_invariant (\forall* int k; 0 <= k && k < 4; Perm({:accumResult[threadIdx.x + 256 * k]:}, write));
          decreases 1280 - iAccum;
        @*/
        for (int iAccum = threadIdx.x; iAccum < ACCUM_N; iAccum += blockDim.x) {
            float sum = 0;

            /*@
              loop_invariant pos == vectorBase + iAccum || pos == vectorBase + iAccum + 1024 || pos == vectorBase + iAccum + 2048 || pos == vectorBase + iAccum + 3072 || pos == vectorBase + iAccum + 4096;
              loop_invariant threadIdx.x == 0 ==> (\forall* int q; 0 <= q && q < 2; Perm({:d_C[blockIdx.x + 128 * q]:}, write));
              loop_invariant (\forall* int q, int m; 0 <= q && q < 2 && 0 <= m && m < 16; Perm({:d_A[threadIdx.x + 256 * m + 4096 * blockIdx.x + 524288 * q]:}, 1\2));
              loop_invariant (\forall* int q, int m; 0 <= q && q < 2 && 0 <= m && m < 16; Perm({:d_B[threadIdx.x + 256 * m + 4096 * blockIdx.x + 524288 * q]:}, 1\2));
              decreases vectorEnd + 1024 - pos;
            @*/
            for (int pos = vectorBase + iAccum; pos < vectorEnd; pos += ACCUM_N)
                sum += d_A[pos] * d_B[pos];

            accumResult[iAccum] = sum;
        }

        ////////////////////////////////////////////////////////////////////////
        // Perform tree-like reduction of accumulators' results.
        // ACCUM_N has to be power of two at this stage
        ////////////////////////////////////////////////////////////////////////
        /*@
            loop_invariant stride == 512 || stride == 256 || stride == 128 || stride == 64 || stride == 32 || stride == 16 || stride == 8 || stride == 4 || stride == 2 || stride == 1 || stride == 0;
            loop_invariant (\forall* int k; 1 <= k && k < 4; Perm({:accumResult[threadIdx.x + 256 * k]:}, write));
            // with fewer elements than threads, a thread gives its element to the thread that adds it, and gets it back at the next barrier
            loop_invariant stride > 0 ==> (threadIdx.x < 2 * stride || threadIdx.x >= 4 * stride ==> Perm(accumResult[threadIdx.x], write));
            loop_invariant stride > 0 ==> (threadIdx.x < 2 * stride && 2 * stride < 256 ==> Perm(accumResult[threadIdx.x + 2 * stride], write));
            loop_invariant stride == 0 ==> (threadIdx.x != 1 ==> Perm(accumResult[threadIdx.x], write));
            loop_invariant stride == 0 ==> (threadIdx.x == 0 ==> Perm(accumResult[1], write));
            loop_invariant threadIdx.x == 0 ==> (\forall* int q; 0 <= q && q < 2; Perm({:d_C[blockIdx.x + 128 * q]:}, write));
            loop_invariant (\forall* int q, int m; 0 <= q && q < 2 && 0 <= m && m < 16; Perm({:d_A[threadIdx.x + 256 * m + 4096 * blockIdx.x + 524288 * q]:}, 1\2));
            loop_invariant (\forall* int q, int m; 0 <= q && q < 2 && 0 <= m && m < 16; Perm({:d_B[threadIdx.x + 256 * m + 4096 * blockIdx.x + 524288 * q]:}, 1\2));
            decreases stride;
        @*/
        for (int stride = ACCUM_N / 2; stride > 0; stride >>= 1) {
            /*@
              requires threadIdx.x < 2 * stride || threadIdx.x >= 4 * stride ==> Perm({:accumResult[threadIdx.x]:}, write);
              requires threadIdx.x < 2 * stride && 2 * stride < 256 ==> Perm({:accumResult[threadIdx.x + 2 * stride]:}, write);
              ensures threadIdx.x < stride || threadIdx.x >= 2 * stride ==> Perm({:accumResult[threadIdx.x]:}, write);
              ensures threadIdx.x < stride && stride < 256 ==> Perm({:accumResult[threadIdx.x + stride]:}, write);
            @*/
            cg::sync(cta);

            /*@
              loop_invariant iAccum == threadIdx.x || iAccum == threadIdx.x + 256 || iAccum == threadIdx.x + 512;
              loop_invariant (\forall* int k; 1 <= k && k < 4; Perm({:accumResult[threadIdx.x + 256 * k]:}, write));
              loop_invariant threadIdx.x < stride || threadIdx.x >= 2 * stride ==> Perm(accumResult[threadIdx.x], write);
              loop_invariant threadIdx.x < stride && stride < 256 ==> Perm(accumResult[threadIdx.x + stride], write);
              loop_invariant threadIdx.x == 0 ==> (\forall* int q; 0 <= q && q < 2; Perm({:d_C[blockIdx.x + 128 * q]:}, write));
              loop_invariant (\forall* int q, int m; 0 <= q && q < 2 && 0 <= m && m < 16; Perm({:d_A[threadIdx.x + 256 * m + 4096 * blockIdx.x + 524288 * q]:}, 1\2));
              loop_invariant (\forall* int q, int m; 0 <= q && q < 2 && 0 <= m && m < 16; Perm({:d_B[threadIdx.x + 256 * m + 4096 * blockIdx.x + 524288 * q]:}, 1\2));
              decreases 768 - iAccum;
            @*/
            for (int iAccum = threadIdx.x; iAccum < stride; iAccum += blockDim.x)
                accumResult[iAccum] += accumResult[stride + iAccum];
        }

        /*@
          requires threadIdx.x != 1 ==> Perm({:accumResult[threadIdx.x]:}, write);
          requires threadIdx.x == 0 ==> Perm(accumResult[1], write);
          ensures Perm({:accumResult[threadIdx.x]:}, write);
        @*/
        cg::sync(cta);

        if (threadIdx.x == 0)
            d_C[vec] = accumResult[0];
    }
}
