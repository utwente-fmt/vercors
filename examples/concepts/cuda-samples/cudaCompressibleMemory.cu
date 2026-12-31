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

//:: cases CudaSamplesCudaCompressibleMemory
//:: tool silicon
//:: verdict Pass
// vercors-only: nvcc needs helper_cuda.h from cuda-samples/Common

/* From NVIDIA/cuda-samples, cpp/3_CUDA_Features/cudaCompressibleMemory, with VerCors annotations: the whole program.
 *
 * Both kernels and the host. See saxpy_kernels.cu for a proof that saxpy computes the right result.
 *
 * Changes:
 * - The memory is allocated with cudaMalloc. The sample uses the driver API, to get compressible
 *   memory, which VerCors does not support. The checks whether the GPU supports it are left out.
 * - The number of blocks and threads is 64 and 128. The sample asks CUDA for a good number for the
 *   GPU at hand.
 * - runSaxpy is a function of its own: main does this twice.
 * - initFromHost, and the assignment and the loop in it, are functions of their own.
 * - Added: checks that malloc succeeds.
 *
 * Verified: memory safety and race freedom, for the size of the sample.
 *
 * Use --no-infer-heap-context-into-frame and --no-dead-code-check, which save time.
 */

#include <cuda_runtime.h>
#include <helper_cuda.h>
#include <helper_functions.h>
#include <stdio.h>
#include <stdlib.h>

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
@*/
__global__ void saxpy(const float a, /*@unique<1>*/ const float4 *x, /*@unique<2>*/ const float4 *y, /*@unique<3>*/ float4 *z, const size_t n)
{
    /*@
      loop_invariant \gtid <= i && i <= 10485760 + \gtid && (i - \gtid) % 8192 == 0;
      loop_invariant (\forall* int k; 0 <= k && k < 1280; Perm({:x[\gtid + 8192 * k]:}, 1\2));
      loop_invariant (\forall* int k; 0 <= k && k < 1280; Perm({:y[\gtid + 8192 * k]:}, 1\2));
      loop_invariant (\forall* int k; 0 <= k && k < 1280; Perm({:z[\gtid + 8192 * k]:}, write));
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
__global__ void init(/*@unique<1>*/ float4 *x, /*@unique<2>*/ float4 *y, const float val, const size_t n)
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
//@ exits \exit_status == 1;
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

/*@
  requires n == 10485760;
  context x != NULL && \pointer_length(x) == 10485760;
  context (\forall* int k; 0 <= k && k < 10485760; Perm({:x[k]:}, write));
  context y != NULL && \pointer_length(y) == 10485760;
  context (\forall* int k; 0 <= k && k < 10485760; Perm({:y[k]:}, write));
  context z != NULL && \pointer_length(z) == 10485760;
  context (\forall* int k; 0 <= k && k < 10485760; Perm({:z[k]:}, write));
@*/
//@ exits \exit_status == 1;
void launchSaxpy(const float  a,
                 /*@ device @*/ /*@unique<1>*/ float4      *x,
                 /*@ device @*/ /*@unique<2>*/ float4      *y,
                 /*@ device @*/ /*@unique<3>*/ float4      *z,
                 const size_t n,
                 const float  init_val,
                 const bool   compressibleZbuf)
{
    cudaEvent_t start, stop;
    float       ms;

    if (!compressibleZbuf) {
        initFromHost(x, y, n, init_val);
    }
    else {
        init<<<64, 128>>>(x, y, init_val, n);
        getLastCudaError("init");
    }

    checkCudaErrors(cudaEventCreate(&start));
    checkCudaErrors(cudaEventCreate(&stop));
    checkCudaErrors(cudaEventRecord(start));
    saxpy<<<64, 128>>>(a, x, y, z, n);
    getLastCudaError("saxpy");
    checkCudaErrors(cudaEventRecord(stop));
    checkCudaErrors(cudaEventSynchronize(stop));
    checkCudaErrors(cudaEventElapsedTime(&ms, start, stop));
}

// Added: main does this twice, for compressible and for other memory
//@ requires n == 10485760;
//@ exits \exit_status == 1;
void runSaxpy(const float a, const size_t n, const float init_val, const bool compressibleZbuf)
{
    /*@unique<1>*/ float4 *x;
    /*@unique<2>*/ float4 *y;
    /*@unique<3>*/ float4 *z;
    checkCudaErrors(cudaMalloc((void **)&x, n * sizeof(float4)));
    checkCudaErrors(cudaMalloc((void **)&y, n * sizeof(float4)));
    checkCudaErrors(cudaMalloc((void **)&z, n * sizeof(float4)));
    launchSaxpy(a, x, y, z, n, init_val, compressibleZbuf);
    checkCudaErrors(cudaFree(x));
    checkCudaErrors(cudaFree(y));
    checkCudaErrors(cudaFree(z));
}

//@ exits \exit_status == 1;
int main(int argc, char **argv)
{
    const size_t n = 10485760;

    cudaDeviceProp deviceProp;
    checkCudaErrors(cudaGetDeviceProperties(&deviceProp, 0));
    int major = deviceProp.major;
    int minor = deviceProp.minor;


    // Allocating compressible memory
    bool compressibleZbuf = false;
    if ((major == 8 && minor == 0) || (major == 8 && minor == 6)) {
        // On SM 8.0 and 8.6 GPUs compressible buffer can only be initialized
        // through cudaMemcpy.
        printf("allocating non-compressible Z buffer\n");
        compressibleZbuf = false;
    }
    else {
        compressibleZbuf = true;
    }

    const float a        = 1.0f;
    const float init_val = 1.0f;
    runSaxpy(a, n, init_val, compressibleZbuf);


    // Allocating non-compressible memory

    runSaxpy(a, n, init_val, compressibleZbuf);


    return EXIT_SUCCESS;
}
