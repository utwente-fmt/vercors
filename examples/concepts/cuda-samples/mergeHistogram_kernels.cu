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

//:: cases CudaSamplesMergeHistogramKernels
//:: tool silicon
//:: verdict Pass

/* From NVIDIA/cuda-samples, cpp/2_Concepts_and_Techniques/histogram (histogram64.cu and
 * histogram256.cu), with VerCors annotations. The two kernels that merge partial
 * histograms, with unchanged code. The kernels that compute these are left out: they
 * read bytes as words, and have barriers in device functions.
 *
 * Verified: memory safety and race freedom, for the sizes of the sample. The threads of
 * a block add up the elements of shared memory in a tree, with a barrier for each level.
 */

#include <cooperative_groups.h>
#include <cuda_runtime.h>

namespace cg = cooperative_groups;

typedef unsigned int uint;
#define HISTOGRAM64_BIN_COUNT  64
#define HISTOGRAM256_BIN_COUNT 256
#define MERGE_THREADBLOCK_SIZE 256

/*@
  extract_body
  kernel_dim 1;
  context blockDim.x == 256 && gridDim.x == 64;
  context_everywhere histogramCount == 32768;
  context_everywhere d_Histogram != NULL && \pointer_length(d_Histogram) == 64;
  context_everywhere d_PartialHistograms != NULL && \pointer_length(d_PartialHistograms) == 2097152;
  context threadIdx.x == 0 ==> Perm({:d_Histogram[blockIdx.x]:}, write);
  context (\forall* int k; 0 <= k && k < 128; Perm({:d_PartialHistograms[blockIdx.x + 64 * threadIdx.x + 16384 * k]:}, 1\2));
  requires Perm({:data[threadIdx.x]:}, write);
@*/
__global__ void mergeHistogram64Kernel(uint *d_Histogram, uint *d_PartialHistograms, uint histogramCount)
{
    // Handle to thread block group
    cg::thread_block cta = cg::this_thread_block();
    __shared__ uint  data[MERGE_THREADBLOCK_SIZE];

    uint sum = 0;

    /*@
      loop_invariant threadIdx.x <= i && i <= 32768 + threadIdx.x && (i - threadIdx.x) % 256 == 0;
      loop_invariant (\forall* int k; 0 <= k && k < 128; Perm({:d_PartialHistograms[blockIdx.x + 64 * threadIdx.x + 16384 * k]:}, 1\2));
      decreases 32768 + 256 - i;
    @*/
    for (uint i = threadIdx.x; i < histogramCount; i += MERGE_THREADBLOCK_SIZE) {
        sum += d_PartialHistograms[blockIdx.x + i * HISTOGRAM64_BIN_COUNT];
    }

    data[threadIdx.x] = sum;

    /*@
      loop_invariant stride == 128 || stride == 64 || stride == 32 || stride == 16 || stride == 8 || stride == 4 || stride == 2 || stride == 1 || stride == 0;
      loop_invariant threadIdx.x == 0 || threadIdx.x < 2 * stride ==> Perm(data[threadIdx.x], write);
      decreases stride;
    @*/
    for (uint stride = MERGE_THREADBLOCK_SIZE / 2; stride > 0; stride >>= 1) {
        // the threads below stride get the elements that they add
        /*@
          requires threadIdx.x < 2 * stride ==> Perm({:data[threadIdx.x]:}, write);
          ensures threadIdx.x < stride ==> Perm({:data[threadIdx.x]:}, write);
          ensures threadIdx.x < stride ==> Perm({:data[threadIdx.x + stride]:}, write);
        @*/
        cg::sync(cta);

        if (threadIdx.x < stride) {
            data[threadIdx.x] += data[threadIdx.x + stride];
        }
    }

    if (threadIdx.x == 0) {
        d_Histogram[blockIdx.x] = data[0];
    }
}

/*@
  extract_body
  kernel_dim 1;
  context blockDim.x == 256 && gridDim.x == 256;
  context_everywhere histogramCount == 240;
  context_everywhere d_Histogram != NULL && \pointer_length(d_Histogram) == 256;
  context_everywhere d_PartialHistograms != NULL && \pointer_length(d_PartialHistograms) == 61440;
  context threadIdx.x == 0 ==> Perm({:d_Histogram[blockIdx.x]:}, write);
  context threadIdx.x < 240 ==> Perm({:d_PartialHistograms[blockIdx.x + 256 * threadIdx.x]:}, 1\2);
  requires Perm({:data[threadIdx.x]:}, write);
@*/
__global__ void mergeHistogram256Kernel(uint *d_Histogram, uint *d_PartialHistograms, uint histogramCount)
{
    // Handle to thread block group
    cg::thread_block cta = cg::this_thread_block();

    uint sum = 0;

    /*@
      loop_invariant i == threadIdx.x || i == threadIdx.x + 256;
      loop_invariant threadIdx.x < 240 ==> Perm(d_PartialHistograms[blockIdx.x + 256 * threadIdx.x], 1\2);
      decreases 512 - i;
    @*/
    for (uint i = threadIdx.x; i < histogramCount; i += MERGE_THREADBLOCK_SIZE) {
        sum += d_PartialHistograms[blockIdx.x + i * HISTOGRAM256_BIN_COUNT];
    }

    __shared__ uint data[MERGE_THREADBLOCK_SIZE];
    data[threadIdx.x] = sum;

    /*@
      loop_invariant stride == 128 || stride == 64 || stride == 32 || stride == 16 || stride == 8 || stride == 4 || stride == 2 || stride == 1 || stride == 0;
      loop_invariant threadIdx.x == 0 || threadIdx.x < 2 * stride ==> Perm(data[threadIdx.x], write);
      decreases stride;
    @*/
    for (uint stride = MERGE_THREADBLOCK_SIZE / 2; stride > 0; stride >>= 1) {
        // the threads below stride get the elements that they add
        /*@
          requires threadIdx.x < 2 * stride ==> Perm({:data[threadIdx.x]:}, write);
          ensures threadIdx.x < stride ==> Perm({:data[threadIdx.x]:}, write);
          ensures threadIdx.x < stride ==> Perm({:data[threadIdx.x + stride]:}, write);
        @*/
        cg::sync(cta);

        if (threadIdx.x < stride) {
            data[threadIdx.x] += data[threadIdx.x + stride];
        }
    }

    if (threadIdx.x == 0) {
        d_Histogram[blockIdx.x] = data[0];
    }
}
