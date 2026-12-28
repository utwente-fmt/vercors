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

//:: cases CudaSamplesSaxpyKernels
//:: tool silicon
//:: verdict Pass

/* From NVIDIA/cuda-samples, cpp/3_CUDA_Features/cudaCompressibleMemory/saxpy.cu, with
 * VerCors annotations. The two kernels; the host code uses the driver API. The code of
 * the kernels is unchanged.
 *
 * Verified: memory safety, race freedom, and that saxpy computes z = a * x + y, for the
 * size of the sample. The sample chooses the number of blocks and threads for the
 * GPU at hand; here, these are 64 and 128.
 */

#include <cuda_runtime.h>

/*@
  extract_body
  kernel_dim 1;
  context blockDim.x == 128 && gridDim.x == 64;
  context n == 10485760;
  context_everywhere x != NULL && \pointer_length(x) == 10485760;
  context_everywhere y != NULL && \pointer_length(y) == 10485760;
  context_everywhere z != NULL && \pointer_length(z) == 10485760;
  context (\forall* int k; 0 <= k && k < 1280; Perm({:x[\gtid + 8192 * k]:}, 1\2));
  context (\forall* int k; 0 <= k && k < 1280; Perm({:y[\gtid + 8192 * k]:}, 1\2));
  context (\forall* int k; 0 <= k && k < 1280; Perm({:z[\gtid + 8192 * k]:}, write));
  ensures (\forall int k; 0 <= k && k < 1280; {:z[\gtid + 8192 * k]:}.x == a * x[\gtid + 8192 * k].x + y[\gtid + 8192 * k].x);
  ensures (\forall int k; 0 <= k && k < 1280; {:z[\gtid + 8192 * k]:}.y == a * x[\gtid + 8192 * k].y + y[\gtid + 8192 * k].y);
  ensures (\forall int k; 0 <= k && k < 1280; {:z[\gtid + 8192 * k]:}.z == a * x[\gtid + 8192 * k].z + y[\gtid + 8192 * k].z);
  ensures (\forall int k; 0 <= k && k < 1280; {:z[\gtid + 8192 * k]:}.w == a * x[\gtid + 8192 * k].w + y[\gtid + 8192 * k].w);
@*/
__global__ void saxpy(const float a, const float4 *x, const float4 *y, float4 *z, const size_t n)
{
    /*@
      loop_invariant \gtid <= i && i <= 10485760 + \gtid && (i - \gtid) % 8192 == 0;
      loop_invariant (\forall* int k; 0 <= k && k < 1280; Perm({:x[\gtid + 8192 * k]:}, 1\2));
      loop_invariant (\forall* int k; 0 <= k && k < 1280; Perm({:y[\gtid + 8192 * k]:}, 1\2));
      loop_invariant (\forall* int k; 0 <= k && k < 1280; Perm({:z[\gtid + 8192 * k]:}, write));
      loop_invariant (\forall int k; 0 <= k && k < 1280 && \gtid + 8192 * k < i; {:z[\gtid + 8192 * k]:}.x == a * x[\gtid + 8192 * k].x + y[\gtid + 8192 * k].x);
      loop_invariant (\forall int k; 0 <= k && k < 1280 && \gtid + 8192 * k < i; {:z[\gtid + 8192 * k]:}.y == a * x[\gtid + 8192 * k].y + y[\gtid + 8192 * k].y);
      loop_invariant (\forall int k; 0 <= k && k < 1280 && \gtid + 8192 * k < i; {:z[\gtid + 8192 * k]:}.z == a * x[\gtid + 8192 * k].z + y[\gtid + 8192 * k].z);
      loop_invariant (\forall int k; 0 <= k && k < 1280 && \gtid + 8192 * k < i; {:z[\gtid + 8192 * k]:}.w == a * x[\gtid + 8192 * k].w + y[\gtid + 8192 * k].w);
      decreases 10485760 + 8192 - i;
    @*/
    for (size_t i = blockIdx.x * blockDim.x + threadIdx.x; i < n; i += gridDim.x * blockDim.x) {
        const float4 x4 = x[i];
        const float4 y4 = y[i];
        z[i]            = make_float4(a * x4.x + y4.x, a * x4.y + y4.y, a * x4.z + y4.z, a * x4.w + y4.w);
    }
}

/*@
  extract_body
  kernel_dim 1;
  context blockDim.x == 128 && gridDim.x == 64;
  context n == 10485760;
  context_everywhere x != NULL && \pointer_length(x) == 10485760;
  context_everywhere y != NULL && \pointer_length(y) == 10485760;
  context (\forall* int k; 0 <= k && k < 1280; Perm({:x[\gtid + 8192 * k]:}, write));
  context (\forall* int k; 0 <= k && k < 1280; Perm({:y[\gtid + 8192 * k]:}, write));
@*/
__global__ void init(float4 *x, float4 *y, const float val, const size_t n)
{
    const float4 val4 = make_float4(val, val, val, val);
    /*@
      loop_invariant \gtid <= i && i <= 10485760 + \gtid && (i - \gtid) % 8192 == 0;
      loop_invariant (\forall* int k; 0 <= k && k < 1280; Perm({:x[\gtid + 8192 * k]:}, write));
      loop_invariant (\forall* int k; 0 <= k && k < 1280; Perm({:y[\gtid + 8192 * k]:}, write));
      // val4 is a struct, so it is on the heap
      loop_invariant Perm(val4, write);
      decreases 10485760 + 8192 - i;
    @*/
    for (size_t i = blockIdx.x * blockDim.x + threadIdx.x; i < n; i += gridDim.x * blockDim.x) {
        x[i] = y[i] = val4;
    }
}
