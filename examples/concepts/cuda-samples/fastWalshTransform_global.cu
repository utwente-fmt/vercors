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

//:: cases CudaSamplesFastWalshTransformGlobal
//:: tool silicon
//:: verdict Pass

/* From NVIDIA/cuda-samples, cpp/5_Domain_Specific/fastWalshTransform/
 * fastWalshTransform_kernel.cuh, with VerCors annotations. The kernels fwtBatch2Kernel and
 * modulateKernel; the third is in fastWalshTransform_shared.cu. Changes: none, except for annotations.
 *
 * Verified: memory safety and race freedom, for the vectors of 2^23 elements and the strides that
 * the host uses, and any number of vectors. In the radix-4 stages, the elements that a thread has
 * depend on the stride: element k belongs to thread k / (4 * stride) * stride + k % stride.
 *
 * Use --opaque-bitwise-operators: the bit operations are then arithmetic on powers of two.
 */

#include <cuda_runtime.h>

/*@
  extract_body
  kernel_dim 2;
  context blockDim.x == 256 && blockDim.y == 1 && gridDim.x == 8192;
  context_everywhere d_Output != NULL && d_Output == d_Input && \pointer_length(d_Output) == 8388608 * gridDim.y;
  // the strides that the host uses
  requires stride == 2097152 || stride == 524288 || stride == 131072 || stride == 32768 || stride == 8192 || stride == 2048;
  // the elements of a thread, for each stride
  context (\forall* int k; stride == 2097152 && 0 <= k && k < 8388608 && threadIdx.x == (k / 8388608 * 2097152 + k % 2097152) % 256 && blockIdx.x == (k / 8388608 * 2097152 + k % 2097152) / 256; Perm({:d_Output[k + 8388608 * blockIdx.y]:}, write));
  context (\forall* int k; stride == 524288 && 0 <= k && k < 8388608 && threadIdx.x == (k / 2097152 * 524288 + k % 524288) % 256 && blockIdx.x == (k / 2097152 * 524288 + k % 524288) / 256; Perm({:d_Output[k + 8388608 * blockIdx.y]:}, write));
  context (\forall* int k; stride == 131072 && 0 <= k && k < 8388608 && threadIdx.x == (k / 524288 * 131072 + k % 131072) % 256 && blockIdx.x == (k / 524288 * 131072 + k % 131072) / 256; Perm({:d_Output[k + 8388608 * blockIdx.y]:}, write));
  context (\forall* int k; stride == 32768 && 0 <= k && k < 8388608 && threadIdx.x == (k / 131072 * 32768 + k % 32768) % 256 && blockIdx.x == (k / 131072 * 32768 + k % 32768) / 256; Perm({:d_Output[k + 8388608 * blockIdx.y]:}, write));
  context (\forall* int k; stride == 8192 && 0 <= k && k < 8388608 && threadIdx.x == (k / 32768 * 8192 + k % 8192) % 256 && blockIdx.x == (k / 32768 * 8192 + k % 8192) / 256; Perm({:d_Output[k + 8388608 * blockIdx.y]:}, write));
  context (\forall* int k; stride == 2048 && 0 <= k && k < 8388608 && threadIdx.x == (k / 8192 * 2048 + k % 2048) % 256 && blockIdx.x == (k / 8192 * 2048 + k % 2048) / 256; Perm({:d_Output[k + 8388608 * blockIdx.y]:}, write));
@*/
__global__ void fwtBatch2Kernel(/*@unique<1>*/ float *d_Output, /*@unique<1>*/ float *d_Input, int stride)
{
    const int pos = blockIdx.x * blockDim.x + threadIdx.x;
    const int N   = blockDim.x * gridDim.x * 4;

    /*@unique<1>*/ float *d_Src = d_Input + blockIdx.y * N;
    /*@unique<1>*/ float *d_Dst = d_Output + blockIdx.y * N;

    int lo = pos & (stride - 1);
    int i0 = ((pos - lo) << 2) + lo;
    int i1 = i0 + stride;
    int i2 = i1 + stride;
    int i3 = i2 + stride;

    /*@ ghost
    if (stride == 2097152) {
      assert lo == pos % 2097152;
      assert (i0 / 8388608 * 2097152 + i0 % 2097152 == pos);
      assert (i1 / 8388608 * 2097152 + i1 % 2097152 == pos);
      assert (i2 / 8388608 * 2097152 + i2 % 2097152 == pos);
      assert (i3 / 8388608 * 2097152 + i3 % 2097152 == pos);
    } else if (stride == 524288) {
      assert lo == pos % 524288;
      assert (i0 / 2097152 * 524288 + i0 % 524288 == pos);
      assert (i1 / 2097152 * 524288 + i1 % 524288 == pos);
      assert (i2 / 2097152 * 524288 + i2 % 524288 == pos);
      assert (i3 / 2097152 * 524288 + i3 % 524288 == pos);
    } else if (stride == 131072) {
      assert lo == pos % 131072;
      assert (i0 / 524288 * 131072 + i0 % 131072 == pos);
      assert (i1 / 524288 * 131072 + i1 % 131072 == pos);
      assert (i2 / 524288 * 131072 + i2 % 131072 == pos);
      assert (i3 / 524288 * 131072 + i3 % 131072 == pos);
    } else if (stride == 32768) {
      assert lo == pos % 32768;
      assert (i0 / 131072 * 32768 + i0 % 32768 == pos);
      assert (i1 / 131072 * 32768 + i1 % 32768 == pos);
      assert (i2 / 131072 * 32768 + i2 % 32768 == pos);
      assert (i3 / 131072 * 32768 + i3 % 32768 == pos);
    } else if (stride == 8192) {
      assert lo == pos % 8192;
      assert (i0 / 32768 * 8192 + i0 % 8192 == pos);
      assert (i1 / 32768 * 8192 + i1 % 8192 == pos);
      assert (i2 / 32768 * 8192 + i2 % 8192 == pos);
      assert (i3 / 32768 * 8192 + i3 % 8192 == pos);
    } else if (stride == 2048) {
      assert lo == pos % 2048;
      assert (i0 / 8192 * 2048 + i0 % 2048 == pos);
      assert (i1 / 8192 * 2048 + i1 % 2048 == pos);
      assert (i2 / 8192 * 2048 + i2 % 2048 == pos);
      assert (i3 / 8192 * 2048 + i3 % 2048 == pos);
    }
    @*/

    float D0 = d_Src[i0];
    float D1 = d_Src[i1];
    float D2 = d_Src[i2];
    float D3 = d_Src[i3];

    float T;
    T         = D0;
    D0        = D0 + D2;
    D2        = T - D2;
    T         = D1;
    D1        = D1 + D3;
    D3        = T - D3;
    T         = D0;
    d_Dst[i0] = D0 + D1;
    d_Dst[i1] = T - D1;
    T         = D2;
    d_Dst[i2] = D2 + D3;
    d_Dst[i3] = T - D3;
}

/*@
  extract_body
  kernel_dim 1;
  context blockDim.x == 256 && gridDim.x == 128;
  context_everywhere d_A != NULL && d_B != NULL && N > 0 && N <= 1073741824 && \pointer_length(d_A) == N && \pointer_length(d_B) == N;
  context (\forall* int k; 0 <= k && k < 32768 && threadIdx.x + 256 * blockIdx.x + 32768 * k < N; Perm({:d_A[threadIdx.x + 256 * blockIdx.x + 32768 * k]:}, write));
  context (\forall* int k; 0 <= k && k < N; Perm({:d_B[k]:}, 1\65536));
@*/
__global__ void modulateKernel(/*@unique<1>*/ float *d_A, /*@unique<1>*/ float *d_B, int N)
{
    int   tid        = blockIdx.x * blockDim.x + threadIdx.x;
    int   numThreads = blockDim.x * gridDim.x;
    float rcpN       = 1.0f / (float)N;

    //@ ghost int m = 0;
    /*@
      loop_invariant 0 <= m && pos == tid + 32768 * m && numThreads == 32768;
      loop_invariant (\forall* int k; 0 <= k && k < 32768 && tid + 32768 * k < N; Perm({:d_A[tid + 32768 * k]:}, write));
      loop_invariant (\forall* int k; 0 <= k && k < N; Perm({:d_B[k]:}, 1\65536));
      decreases N + 32768 - pos;
    @*/
    for (int pos = tid; pos < N; pos += numThreads) {
        //@ assert perm(d_A[tid + 32768 * m]) == write;
        d_A[pos] *= d_B[pos] * rcpN;
        //@ ghost m = m + 1;
    }
}
