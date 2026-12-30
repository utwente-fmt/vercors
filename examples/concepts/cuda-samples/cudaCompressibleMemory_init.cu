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

//:: cases CudaSamplesCudaCompressibleMemoryInit
//:: tool silicon
//:: verdict Pass
// vercors-only: nvcc needs helper_cuda.h from cuda-samples/Common

/* From NVIDIA/cuda-samples, cpp/3_CUDA_Features/cudaCompressibleMemory/saxpy.cu, with VerCors
 * annotations. The part of launchSaxpy that gives x and y their first values from the host, on GPUs
 * where a kernel cannot do that for compressible memory. See cudaCompressibleMemory.cu for the rest;
 * together in one file, the verification takes too long.
 *
 * Changes: this part, and the assignment and the loop in it, are functions of their own; and there
 * are checks that malloc succeeds.
 *
 * Verified: memory safety.
 */

#include <cuda_runtime.h>
#include <helper_cuda.h>
#include <helper_functions.h>
#include <stdio.h>
#include <stdlib.h>

/*@
  context p != NULL && 0 <= i && i < \pointer_length(p);
  context Perm({:p[i]:}, write);
@*/
void setAll(/*@unique<4>*/ float4 *p, int i, const float init_val)
{
    p[i].w = init_val;
    p[i].z = init_val;
    p[i].y = init_val;
    p[i].x = init_val;
}

/*@
  requires n == 10485760;
  context h_x != NULL && \pointer_length(h_x) == 10485760;
  context (\forall* int k; 0 <= k && k < 10485760; Perm({:h_x[k]:}, write));
@*/
void fill(/*@unique<4>*/ float4 *h_x, const size_t n, const float init_val)
{
    /*@
      loop_invariant 0 <= i && i <= n;
      loop_invariant h_x != NULL && \pointer_length(h_x) == 10485760;
      loop_invariant (\forall* int k; 0 <= k && k < 10485760; Perm({:h_x[k]:}, write));
    @*/
    for (int i = 0; i < n; i++) {
        setAll(h_x, i, init_val);
    }
}

/*@
  requires n == 10485760;
  context x != NULL && \pointer_length(x) == 10485760;
  context (\forall* int k; 0 <= k && k < 10485760; Perm({:x[k]:}, write));
  context y != NULL && \pointer_length(y) == 10485760;
  context (\forall* int k; 0 <= k && k < 10485760; Perm({:y[k]:}, write));
@*/
void initFromHost(/*@ device @*/ /*@unique<1>*/ float4 *x, /*@ device @*/ /*@unique<2>*/ float4 *y, const size_t n, const float init_val)
{
    // We are on config where compressible buffer can only be initialized through cudaMemcpy
    // hence, x & y buffers are allocated as compressible and initialized via cudaMemcpy
    // whereas z buffer is allocated as non-compressible.
    /*@unique<4>*/ float4 *h_x = (/*@unique<4>*/ float4 *)malloc(n * sizeof(float4));
    /*@unique<4>*/ float4 *h_y = (/*@unique<4>*/ float4 *)malloc(n * sizeof(float4));
    // Added: the sample does not check this
    if (h_x == NULL) {
        exit(EXIT_FAILURE);
    }
    if (h_y == NULL) {
        exit(EXIT_FAILURE);
    }
    fill(h_x, n, init_val);
    fill(h_y, n, init_val);
    checkCudaErrors(cudaMemcpy(x, h_x, n * sizeof(float4), cudaMemcpyHostToDevice));
    checkCudaErrors(cudaMemcpy(y, h_y, n * sizeof(float4), cudaMemcpyHostToDevice));
    free(h_x);
    free(h_y);
}
