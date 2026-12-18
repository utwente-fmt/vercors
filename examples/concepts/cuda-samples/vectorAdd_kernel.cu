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

//:: cases CudaSamplesVectorAddKernel
//:: tool silicon
//:: verdict Pass

/* From NVIDIA/cuda-samples, cpp/0_Introduction/vectorAddDrv/vectorAdd_kernel.cu
 * (the same kernel is in vectorAddMMAP, vectorAdd_nvrtc and simpleDrvRuntime),
 * with VerCors annotations. The code is unchanged.
 *
 * Vector addition: C = A + B.
 *
 * This sample is a very basic sample that implements element by element
 * vector addition. It is the same as the sample illustrating Chapter 3
 * of the programming guide with some additions like error checking.
 *
 * The host code (vectorAddDrv.cpp) launches it with N = 50000 and 256 threads
 * per block, so with (N + 255) / 256 = 196 blocks. Verified: memory safety,
 * race freedom and C[i] == A[i] + B[i] for every i < N.
 */

// Device code
/*@
  extract_body
  kernel_dim 1;
  context blockDim.x == 256 && gridDim.x == 196;
  context_everywhere N == 50000;
  context_everywhere A != NULL && \pointer_length(A) == N;
  context_everywhere B != NULL && \pointer_length(B) == N;
  context_everywhere C != NULL && \pointer_length(C) == N;
  // A, B and C are indexed the same way, so each gets its own (labeled) trigger
  context \gtid < N ==> Perm({:A[\gtid]:}, 1\2) ** Perm({:2:B[\gtid]:}, 1\2);
  context \gtid < N ==> Perm({:3:C[\gtid]:}, write);
  ensures \gtid < N ==> {:3:C[\gtid]:} == A[\gtid] + B[\gtid];
@*/
extern "C" __global__ void VecAdd_kernel(/*@unique<1>*/ const float *A, /*@unique<2>*/ const float *B, /*@unique<3>*/ float *C, int N)
{
    int i = blockDim.x * blockIdx.x + threadIdx.x;

    if (i < N)
        C[i] = A[i] + B[i];
}
