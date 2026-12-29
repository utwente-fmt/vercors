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

//:: cases CudaSamplesFp16ScalarProductNative
//:: tool silicon
//:: verdict Pass

/* From NVIDIA/cuda-samples, cpp/0_Introduction/fp16ScalarProduct/fp16ScalarProduct.cu, with VerCors
 * annotations. The kernel with operators, without the host code. Changes: the operators + and * on half2 and its
 * constructor, which VerCors does not support, are written as the functions __hadd2, __hmul2 and
 * __float2half2_rn.
 *
 * Verified: memory safety and race freedom, for vectors of any size.
 *
 * Use --no-infer-heap-context-into-frame and --no-dead-code-check. It takes 6 to 7 minutes, which is
 * too long for a regression test, so there is none.
 */

#include "cuda_fp16.h"
#include <cuda_runtime.h>

#define NUM_OF_BLOCKS  128
#define NUM_OF_THREADS 128

__forceinline__ __device__ void reduceInShared_native(half2 *const v)
{
    if (threadIdx.x < 64)
        v[threadIdx.x] = __hadd2(v[threadIdx.x], v[threadIdx.x + 64]);
    /*@
      requires threadIdx.x < 64 ==> Perm({:v[threadIdx.x].x:}, write) ** Perm({:v[threadIdx.x].y:}, write);
      requires threadIdx.x < 64 ==> Perm({:v[threadIdx.x + 64].x:}, write) ** Perm({:v[threadIdx.x + 64].y:}, write);
      ensures threadIdx.x < 32 ==> Perm({:v[threadIdx.x].x:}, write) ** Perm({:v[threadIdx.x].y:}, write);
      ensures threadIdx.x < 32 ==> Perm({:v[threadIdx.x + 32].x:}, write) ** Perm({:v[threadIdx.x + 32].y:}, write);
    @*/
    __syncthreads();
    if (threadIdx.x < 32)
        v[threadIdx.x] = __hadd2(v[threadIdx.x], v[threadIdx.x + 32]);
    /*@
      requires threadIdx.x < 32 ==> Perm({:v[threadIdx.x].x:}, write) ** Perm({:v[threadIdx.x].y:}, write);
      requires threadIdx.x < 32 ==> Perm({:v[threadIdx.x + 32].x:}, write) ** Perm({:v[threadIdx.x + 32].y:}, write);
      ensures threadIdx.x < 16 ==> Perm({:v[threadIdx.x].x:}, write) ** Perm({:v[threadIdx.x].y:}, write);
      ensures threadIdx.x < 16 ==> Perm({:v[threadIdx.x + 16].x:}, write) ** Perm({:v[threadIdx.x + 16].y:}, write);
    @*/
    __syncthreads();
    if (threadIdx.x < 16)
        v[threadIdx.x] = __hadd2(v[threadIdx.x], v[threadIdx.x + 16]);
    /*@
      requires threadIdx.x < 16 ==> Perm({:v[threadIdx.x].x:}, write) ** Perm({:v[threadIdx.x].y:}, write);
      requires threadIdx.x < 16 ==> Perm({:v[threadIdx.x + 16].x:}, write) ** Perm({:v[threadIdx.x + 16].y:}, write);
      ensures threadIdx.x < 8 ==> Perm({:v[threadIdx.x].x:}, write) ** Perm({:v[threadIdx.x].y:}, write);
      ensures threadIdx.x < 8 ==> Perm({:v[threadIdx.x + 8].x:}, write) ** Perm({:v[threadIdx.x + 8].y:}, write);
    @*/
    __syncthreads();
    if (threadIdx.x < 8)
        v[threadIdx.x] = __hadd2(v[threadIdx.x], v[threadIdx.x + 8]);
    /*@
      requires threadIdx.x < 8 ==> Perm({:v[threadIdx.x].x:}, write) ** Perm({:v[threadIdx.x].y:}, write);
      requires threadIdx.x < 8 ==> Perm({:v[threadIdx.x + 8].x:}, write) ** Perm({:v[threadIdx.x + 8].y:}, write);
      ensures threadIdx.x < 4 ==> Perm({:v[threadIdx.x].x:}, write) ** Perm({:v[threadIdx.x].y:}, write);
      ensures threadIdx.x < 4 ==> Perm({:v[threadIdx.x + 4].x:}, write) ** Perm({:v[threadIdx.x + 4].y:}, write);
    @*/
    __syncthreads();
    if (threadIdx.x < 4)
        v[threadIdx.x] = __hadd2(v[threadIdx.x], v[threadIdx.x + 4]);
    /*@
      requires threadIdx.x < 4 ==> Perm({:v[threadIdx.x].x:}, write) ** Perm({:v[threadIdx.x].y:}, write);
      requires threadIdx.x < 4 ==> Perm({:v[threadIdx.x + 4].x:}, write) ** Perm({:v[threadIdx.x + 4].y:}, write);
      ensures threadIdx.x < 2 ==> Perm({:v[threadIdx.x].x:}, write) ** Perm({:v[threadIdx.x].y:}, write);
      ensures threadIdx.x < 2 ==> Perm({:v[threadIdx.x + 2].x:}, write) ** Perm({:v[threadIdx.x + 2].y:}, write);
    @*/
    __syncthreads();
    if (threadIdx.x < 2)
        v[threadIdx.x] = __hadd2(v[threadIdx.x], v[threadIdx.x + 2]);
    /*@
      requires threadIdx.x < 2 ==> Perm({:v[threadIdx.x].x:}, write) ** Perm({:v[threadIdx.x].y:}, write);
      requires threadIdx.x < 2 ==> Perm({:v[threadIdx.x + 2].x:}, write) ** Perm({:v[threadIdx.x + 2].y:}, write);
      ensures threadIdx.x < 1 ==> Perm({:v[threadIdx.x].x:}, write) ** Perm({:v[threadIdx.x].y:}, write);
      ensures threadIdx.x < 1 ==> Perm({:v[threadIdx.x + 1].x:}, write) ** Perm({:v[threadIdx.x + 1].y:}, write);
    @*/
    __syncthreads();
    if (threadIdx.x < 1)
        v[threadIdx.x] = __hadd2(v[threadIdx.x], v[threadIdx.x + 1]);
    /*@
      requires threadIdx.x < 1 ==> Perm({:v[threadIdx.x].x:}, write) ** Perm({:v[threadIdx.x].y:}, write);
      requires threadIdx.x < 1 ==> Perm({:v[threadIdx.x + 1].x:}, write) ** Perm({:v[threadIdx.x + 1].y:}, write);
      ensures threadIdx.x == 0 ==> Perm({:v[0].x:}, write) ** Perm({:v[0].y:}, write);
    @*/
    __syncthreads();
}

/*@
  extract_body
  kernel_dim 1;
  context blockDim.x == 128 && gridDim.x == 128;
  requires 0 < size && size <= 1073741824;
  context a != NULL && b != NULL && \pointer_length(a) == size && \pointer_length(b) == size;
  context results != NULL && \pointer_length(results) == gridDim.x;
  context (\forall* int k; 0 <= k && k < size; Perm({:a[k].x:}, 1\32768) ** Perm({:a[k].y:}, 1\32768));
  context (\forall* int k; 0 <= k && k < size; Perm({:b[k].x:}, 1\32768) ** Perm({:b[k].y:}, 1\32768));
  context threadIdx.x == 0 ==> Perm({:results[blockIdx.x]:}, write);
  requires Perm({:shArray[threadIdx.x].x:}, write) ** Perm({:shArray[threadIdx.x].y:}, write);
@*/
__global__ void
scalarProductKernel_native(/*@unique<1>*/ half2 const *const a, /*@unique<2>*/ half2 const *const b, /*@unique<3>*/ float *const results, size_t const size)
{
    const int        stride = gridDim.x * blockDim.x;
    __shared__ half2 shArray[NUM_OF_THREADS];

    half2 value = __float2half2_rn(0.f);
    shArray[threadIdx.x] = value;

    /*@
      loop_invariant 0 <= i && stride == 16384;
      loop_invariant Perm(value.x, write) ** Perm(value.y, write);
      loop_invariant (\forall* int k; 0 <= k && k < size; Perm({:a[k].x:}, 1\32768) ** Perm({:a[k].y:}, 1\32768));
      loop_invariant (\forall* int k; 0 <= k && k < size; Perm({:b[k].x:}, 1\32768) ** Perm({:b[k].y:}, 1\32768));
      decreases size + 16384 - i;
    @*/
    for (int i = threadIdx.x + blockDim.x * blockIdx.x; i < size; i += stride) {
        value = __hadd2(__hmul2(a[i], b[i]), value);
    }

    shArray[threadIdx.x] = value;
    /*@
      requires Perm({:shArray[threadIdx.x].x:}, write) ** Perm({:shArray[threadIdx.x].y:}, write);
      ensures threadIdx.x < 64 ==> Perm({:shArray[threadIdx.x].x:}, write) ** Perm({:shArray[threadIdx.x].y:}, write);
      ensures threadIdx.x < 64 ==> Perm({:shArray[threadIdx.x + 64].x:}, write) ** Perm({:shArray[threadIdx.x + 64].y:}, write);
    @*/
    __syncthreads();
    reduceInShared_native(shArray);

    if (threadIdx.x == 0) {
        half2 result        = shArray[0];
        float f_result      = (float)result.y + (float)result.x;
        results[blockIdx.x] = f_result;
    }
}
