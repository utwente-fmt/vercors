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

//:: cases CudaSamplesFastWalshTransformShared
//:: tool silicon
//:: verdict Pass

/* From NVIDIA/cuda-samples, cpp/5_Domain_Specific/fastWalshTransform/
 * fastWalshTransform_kernel.cuh, with VerCors annotations. The kernel fwtBatch1Kernel; the
 * other two are in fastWalshTransform_global.cu. Changes: none, except for annotations.
 *
 * Verified: memory safety and race freedom, for vectors of 2048 elements, with
 * which the host ends, and any number of them. In the radix-4 stages, the elements that a thread has
 * depend on the stride: element k belongs to thread k / (4 * stride) * stride + k % stride. At
 * every barrier of fwtBatch1Kernel, the threads exchange the shared memory accordingly.
 *
 * Use --opaque-bitwise-operators: the bit operations are then arithmetic on powers of two.
 */

#include <cooperative_groups.h>
#include <cuda_runtime.h>

namespace cg = cooperative_groups;

/*@
  extract_body
  kernel_dim 1;
  context blockDim.x == 512;
  // for vectors of 2048 elements, with which the host ends for its data
  context_everywhere log2N == 11;
  context_everywhere d_Output != NULL && d_Output == d_Input && \pointer_length(d_Output) == 2048 * gridDim.x && 2048 * gridDim.x <= 2147483647;
  context \shared_mem_size(s_data) == 2048;
  context (\forall* int i; 0 <= i && i < 4; Perm({:d_Output[threadIdx.x + 512 * i + 2048 * blockIdx.x]:}, write));
  requires (\forall* int i; 0 <= i && i < 4; Perm({:s_data[threadIdx.x + 512 * i]:}, write));
@*/
__global__ void fwtBatch1Kernel(/*@unique<1>*/ float *d_Output, /*@unique<1>*/ float *d_Input, int log2N)
{
    // Handle to thread block group
    cg::thread_block cta  = cg::this_thread_block();
    const int        N    = 1 << log2N;
    const int        base = blockIdx.x << log2N;

    //(2 ** 11) * 4 bytes == 8KB -- maximum s_data[] size for G80
    extern __shared__ float s_data[];
    /*@unique<1>*/ float   *d_Src = d_Input + base;
    /*@unique<1>*/ float   *d_Dst = d_Output + base;

    //@ ghost int m = 0;
    /*@
      loop_invariant 0 <= m && m <= 4 && pos == threadIdx.x + 512 * m && N == 2048;
      loop_invariant (\forall* int i; 0 <= i && i < 4; Perm({:d_Output[threadIdx.x + 512 * i + 2048 * blockIdx.x]:}, write));
      loop_invariant (\forall* int i; 0 <= i && i < 4; Perm({:s_data[threadIdx.x + 512 * i]:}, write));
      decreases 4 - m;
    @*/
    for (int pos = threadIdx.x; pos < N; pos += blockDim.x) {
        //@ assert perm(s_data[threadIdx.x + 512 * m]) == write && perm(d_Output[threadIdx.x + 512 * m + 2048 * blockIdx.x]) == write;
        s_data[pos] = d_Src[pos];
        //@ ghost m = m + 1;
    }

    // Main radix-4 stages
    const int pos = threadIdx.x;

    // The stride of the last stage: it decides which elements a thread has
    //@ ghost int last = 512;
    /*@
      loop_invariant (stride == 512 && last == 512) || (stride == 128 && last == 512) || (stride == 32 && last == 128) || (stride == 8 && last == 32) || (stride == 2 && last == 8) || (stride == 0 && last == 2);
      loop_invariant (\forall* int k; last == 512 && 0 <= k && k < 2048 && threadIdx.x == k / 2048 * 512 + k % 512; Perm({:s_data[k]:}, write));
      loop_invariant (\forall* int k; last == 128 && 0 <= k && k < 2048 && threadIdx.x == k / 512 * 128 + k % 128; Perm({:s_data[k]:}, write));
      loop_invariant (\forall* int k; last == 32 && 0 <= k && k < 2048 && threadIdx.x == k / 128 * 32 + k % 32; Perm({:s_data[k]:}, write));
      loop_invariant (\forall* int k; last == 8 && 0 <= k && k < 2048 && threadIdx.x == k / 32 * 8 + k % 8; Perm({:s_data[k]:}, write));
      loop_invariant (\forall* int k; last == 2 && 0 <= k && k < 2048 && threadIdx.x == k / 8 * 2 + k % 2; Perm({:s_data[k]:}, write));
      decreases stride;
    @*/
    for (int stride = N >> 2; stride > 0; stride >>= 2) {
        int lo = pos & (stride - 1);
        int i0 = ((pos - lo) << 2) + lo;
        int i1 = i0 + stride;
        int i2 = i1 + stride;
        int i3 = i2 + stride;

        /*@
          requires (\forall* int k; last == 512 && 0 <= k && k < 2048 && threadIdx.x == k / 2048 * 512 + k % 512; Perm({:s_data[k]:}, write));
          requires (\forall* int k; last == 128 && 0 <= k && k < 2048 && threadIdx.x == k / 512 * 128 + k % 128; Perm({:s_data[k]:}, write));
          requires (\forall* int k; last == 32 && 0 <= k && k < 2048 && threadIdx.x == k / 128 * 32 + k % 32; Perm({:s_data[k]:}, write));
          requires (\forall* int k; last == 8 && 0 <= k && k < 2048 && threadIdx.x == k / 32 * 8 + k % 8; Perm({:s_data[k]:}, write));
          requires (\forall* int k; last == 2 && 0 <= k && k < 2048 && threadIdx.x == k / 8 * 2 + k % 2; Perm({:s_data[k]:}, write));
          requires (stride == 512 && last == 512) || (stride == 128 && last == 512) || (stride == 32 && last == 128) || (stride == 8 && last == 32) || (stride == 2 && last == 8) || (stride == 0 && last == 2);
          requires stride > 0;
          ensures (\forall* int k; stride == 512 && 0 <= k && k < 2048 && threadIdx.x == k / 2048 * 512 + k % 512; Perm({:s_data[k]:}, write));
          ensures (\forall* int k; stride == 128 && 0 <= k && k < 2048 && threadIdx.x == k / 512 * 128 + k % 128; Perm({:s_data[k]:}, write));
          ensures (\forall* int k; stride == 32 && 0 <= k && k < 2048 && threadIdx.x == k / 128 * 32 + k % 32; Perm({:s_data[k]:}, write));
          ensures (\forall* int k; stride == 8 && 0 <= k && k < 2048 && threadIdx.x == k / 32 * 8 + k % 8; Perm({:s_data[k]:}, write));
          ensures (\forall* int k; stride == 2 && 0 <= k && k < 2048 && threadIdx.x == k / 8 * 2 + k % 2; Perm({:s_data[k]:}, write));
        @*/
        cg::sync(cta);
        //@ ghost last = stride;
        /*@ ghost
        if (stride == 512) {
          assert lo == pos % 512;
          assert 0 <= i0 && i0 < 2048 && i0 / 2048 * 512 + i0 % 512 == pos;
          assert 0 <= i1 && i1 < 2048 && i1 / 2048 * 512 + i1 % 512 == pos;
          assert 0 <= i2 && i2 < 2048 && i2 / 2048 * 512 + i2 % 512 == pos;
          assert 0 <= i3 && i3 < 2048 && i3 / 2048 * 512 + i3 % 512 == pos;
        } else if (stride == 128) {
          assert lo == pos % 128;
          assert 0 <= i0 && i0 < 2048 && i0 / 512 * 128 + i0 % 128 == pos;
          assert 0 <= i1 && i1 < 2048 && i1 / 512 * 128 + i1 % 128 == pos;
          assert 0 <= i2 && i2 < 2048 && i2 / 512 * 128 + i2 % 128 == pos;
          assert 0 <= i3 && i3 < 2048 && i3 / 512 * 128 + i3 % 128 == pos;
        } else if (stride == 32) {
          assert lo == pos % 32;
          assert 0 <= i0 && i0 < 2048 && i0 / 128 * 32 + i0 % 32 == pos;
          assert 0 <= i1 && i1 < 2048 && i1 / 128 * 32 + i1 % 32 == pos;
          assert 0 <= i2 && i2 < 2048 && i2 / 128 * 32 + i2 % 32 == pos;
          assert 0 <= i3 && i3 < 2048 && i3 / 128 * 32 + i3 % 32 == pos;
        } else if (stride == 8) {
          assert lo == pos % 8;
          assert 0 <= i0 && i0 < 2048 && i0 / 32 * 8 + i0 % 8 == pos;
          assert 0 <= i1 && i1 < 2048 && i1 / 32 * 8 + i1 % 8 == pos;
          assert 0 <= i2 && i2 < 2048 && i2 / 32 * 8 + i2 % 8 == pos;
          assert 0 <= i3 && i3 < 2048 && i3 / 32 * 8 + i3 % 8 == pos;
        } else {
          assert lo == pos % 2;
          assert 0 <= i0 && i0 < 2048 && i0 / 8 * 2 + i0 % 2 == pos;
          assert 0 <= i1 && i1 < 2048 && i1 / 8 * 2 + i1 % 2 == pos;
          assert 0 <= i2 && i2 < 2048 && i2 / 8 * 2 + i2 % 2 == pos;
          assert 0 <= i3 && i3 < 2048 && i3 / 8 * 2 + i3 % 2 == pos;
        }
        @*/
        float D0 = s_data[i0];
        float D1 = s_data[i1];
        float D2 = s_data[i2];
        float D3 = s_data[i3];

        float T;
        T          = D0;
        D0         = D0 + D2;
        D2         = T - D2;
        T          = D1;
        D1         = D1 + D3;
        D3         = T - D3;
        T          = D0;
        s_data[i0] = D0 + D1;
        s_data[i1] = T - D1;
        T          = D2;
        s_data[i2] = D2 + D3;
        s_data[i3] = T - D3;
        /*@ ghost
        if (stride == 512) {
          assert (\forall* int k; 0 <= k && k < 2048 && threadIdx.x == k / 2048 * 512 + k % 512; Perm({:s_data[k]:}, write));
        } else if (stride == 128) {
          assert (\forall* int k; 0 <= k && k < 2048 && threadIdx.x == k / 512 * 128 + k % 128; Perm({:s_data[k]:}, write));
        } else if (stride == 32) {
          assert (\forall* int k; 0 <= k && k < 2048 && threadIdx.x == k / 128 * 32 + k % 32; Perm({:s_data[k]:}, write));
        } else if (stride == 8) {
          assert (\forall* int k; 0 <= k && k < 2048 && threadIdx.x == k / 32 * 8 + k % 8; Perm({:s_data[k]:}, write));
        } else {
          assert (\forall* int k; 0 <= k && k < 2048 && threadIdx.x == k / 8 * 2 + k % 2; Perm({:s_data[k]:}, write));
        }
        @*/
    }

    // Do single radix-2 stage for odd power of two
    if (log2N & 1) {
        /*@
          requires (\forall* int k; 0 <= k && k < 2048 && threadIdx.x == k / 8 * 2 + k % 2; Perm({:s_data[k]:}, write));
          ensures (\forall* int k; 0 <= k && k < 2048 && threadIdx.x == k / 2 % 512; Perm({:s_data[k]:}, write));
        @*/
        cg::sync(cta);

        //@ ghost int r = 0;
        /*@
          loop_invariant 0 <= r && r <= 2 && pos == threadIdx.x + 512 * r && N == 2048;
          loop_invariant (\forall* int k; 0 <= k && k < 2048 && threadIdx.x == k / 2 % 512; Perm({:s_data[k]:}, write));
          decreases 2 - r;
        @*/
        for (int pos = threadIdx.x; pos < N / 2; pos += blockDim.x) {
            int i0 = pos << 1;
            int i1 = i0 + 1;
            //@ assert i0 == 2 * pos && i0 / 2 % 512 == threadIdx.x && i1 / 2 % 512 == threadIdx.x;

            float D0   = s_data[i0];
            float D1   = s_data[i1];
            s_data[i0] = D0 + D1;
            s_data[i1] = D0 - D1;
            //@ ghost r = r + 1;
        }
    }

    /*@
      requires (\forall* int k; 0 <= k && k < 2048 && threadIdx.x == k / 2 % 512; Perm({:s_data[k]:}, write));
      ensures (\forall* int i; 0 <= i && i < 4; Perm({:s_data[threadIdx.x + 512 * i]:}, write));
    @*/
    cg::sync(cta);

    //@ ghost int n = 0;
    /*@
      loop_invariant 0 <= n && n <= 4 && pos == threadIdx.x + 512 * n && N == 2048;
      loop_invariant (\forall* int i; 0 <= i && i < 4; Perm({:d_Output[threadIdx.x + 512 * i + 2048 * blockIdx.x]:}, write));
      loop_invariant (\forall* int i; 0 <= i && i < 4; Perm({:s_data[threadIdx.x + 512 * i]:}, write));
      decreases 4 - n;
    @*/
    for (int pos = threadIdx.x; pos < N; pos += blockDim.x) {
        //@ assert perm(s_data[threadIdx.x + 512 * n]) == write && perm(d_Output[threadIdx.x + 512 * n + 2048 * blockIdx.x]) == write;
        d_Dst[pos] = s_data[pos];
        //@ ghost n = n + 1;
    }
}

