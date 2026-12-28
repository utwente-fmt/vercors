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

//:: cases CudaSamplesStreamPrioritiesKernel
//:: tool silicon
//:: verdict Pass

/* The kernel of NVIDIA/cuda-samples, cpp/3_CUDA_Features/StreamPriorities, with
 * VerCors annotations. The code is unchanged.
 *
 * Verified: memory safety, race freedom, and that the kernel copies src to dst.
 *
 * The host code is left out: its verification takes too long. VerCors rejects
 * it as it is in the sample: the kernels run in non-blocking streams, and do not
 * wait for the copies from pageable host memory to the device, which may return
 * before the data has arrived.
 */

// CUDA-C includes
#include <cuda_runtime.h>

// copy from source -> destination arrays
// Thread \gtid of the 524288 threads copies the elements \gtid + 524288 * k
/*@
  extract_body
  kernel_dim 1;
  context blockDim.x == 512 && gridDim.x == 1024;
  context n == 134217728;
  context_everywhere dst != NULL && \pointer_length(dst) >= 33554432;
  context_everywhere src != NULL && \pointer_length(src) >= 33554432;
  context (\forall* int k; 0 <= k && k < 64; Perm({:src[\gtid + 524288 * k]:}, 1\2));
  context (\forall* int k; 0 <= k && k < 64; Perm({:dst[\gtid + 524288 * k]:}, write));
  ensures (\forall int k; 0 <= k && k < 64; {:dst[\gtid + 524288 * k]:} == src[\gtid + 524288 * k]);
@*/
__global__ void memcpy_kernel(/*@unique<1>*/ int *dst, /*@unique<2>*/ int *src, size_t n)
{
    int num = gridDim.x * blockDim.x;
    int id  = blockDim.x * blockIdx.x + threadIdx.x;

    /*@
      loop_invariant \gtid <= i && i <= 33554432 + \gtid && (i - \gtid) % 524288 == 0;
      loop_invariant (\forall* int k; 0 <= k && k < 64; Perm({:src[\gtid + 524288 * k]:}, 1\2));
      loop_invariant (\forall* int k; 0 <= k && k < 64; Perm({:dst[\gtid + 524288 * k]:}, write));
      loop_invariant (\forall int k; 0 <= k && k < 64 && \gtid + 524288 * k < i; {:dst[\gtid + 524288 * k]:} == src[\gtid + 524288 * k]);
      decreases n - i;
    @*/
    for (int i = id; i < n / sizeof(int); i += num) {
        dst[i] = src[i];
    }
}
