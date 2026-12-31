/* Copyright (c) 2026, NVIDIA CORPORATION. All rights reserved.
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

//:: cases CudaSamplesSimpleCallback
//:: tool silicon
//:: verdict Pass

/* From NVIDIA/cuda-samples, cpp/0_Introduction/simpleCallback/simpleCallback.cu, with VerCors
 * annotations: the host fills a buffer, a stream copies it to the GPU, runs a kernel, copies it
 * back, and calls a function on the host that checks the result.
 *
 * Changes:
 * - VerCors does not support structs with pointers on streams. So the members of the struct Workload are local
 *   variables, its id is a constant, and the host function gets the buffer. Its result, the member
 *   success, is in one extra element at the end of the buffer.
 * - The host calls preprocess, where the sample starts a worker thread with it and directly waits
 *   for that thread.
 * - Errors are checked. (The sample leaves that out, and says that real applications should do so.)
 *
 * Verified: memory safety and race freedom, and that the host function finds the right results: if
 * there is no error, the program prints SUCCESS. (So its code for a wrong result cannot be reached:
 * use --no-dead-code-check.)
 */

#include <cstdio>
#include <cstdlib>

#include <cuda_runtime.h>

const int NumElements = 100000;
const int Id          = 42; // arbitrary tag added to each element

// GPU kernel: increment every element by one.
/*@
  extract_body
  kernel_dim 1;
  context blockDim.x == 256;
  context_everywhere data != NULL && \pointer_length(data) == n && n <= 256 * gridDim.x;
  context \gtid < n ==> Perm({:data[\gtid]:}, write);
  ensures \gtid < n ==> {:data[\gtid]:} == \old(data[\gtid]) + 1;
@*/
__global__ void incrementKernel(/*@unique<1>*/ int *data, int n)
{
    int i = blockIdx.x * blockDim.x + threadIdx.x;
    if (i < n) {
        data[i] += 1;
    }
}

// Stage 3: CPU post-processing, scheduled on the stream via cudaLaunchHostFunc.
//
// CUDA invokes this automatically once the H2D copy, the kernel, and the D2H
// copy that precede it on the stream have all finished. Every element should
// now equal its original value plus one (from the kernel).
//
// Reminder: DO NOT call any CUDA API from inside this function.
/*@
  context h_data != NULL && \pointer_length(h_data) == 100001;
  context (\forall* int i; 0 <= i && i < 100001; Perm({:h_data[i]:}, write));
  requires (\forall int i; 0 <= i && i < 100000; {:h_data[i]:} == 42 + i + 1);
  ensures h_data[100000] == 1;
  decreases;
@*/
void CUDART_CB postprocess(int *h_data)
{
    printf("[host func] Stage 3: callback fired automatically - the GPU work is done!\n");
    printf("[host func] First 3 results: %d, %d, %d (each input +1)\n", h_data[0], h_data[1], h_data[2]);

    bool verify = true;
    /*@
      loop_invariant 0 <= i && i <= 100000 && verify;
      loop_invariant (\forall* int j; 0 <= j && j < 100001; Perm({:h_data[j]:}, write));
      loop_invariant (\forall int j; 0 <= j && j < 100000; {:h_data[j]:} == 42 + j + 1);
      decreases 100000 - i;
    @*/
    for (int i = 0; i < NumElements; ++i) {
        if (h_data[i] != Id + i + 1) {
            verify = false;
            break;
        }
    }
    h_data[NumElements] = verify ? 1 : 0;
    printf("[host func] Verified all %d results: %s\n", NumElements, verify ? "PASS" : "MISMATCH");
}

// CPU pre-processing + full GPU pipeline enqueue: fills the input buffer, then enqueues the full
// GPU pipeline (H2D, kernel, D2H, host func) onto the stream.
/*@
  requires cuda_stream(stream);
  requires stream > 0;
  requires h_data != NULL && \pointer_length(h_data) == 100001;
  requires d_data != NULL && \pointer_length(d_data) == 100000;
  requires (\forall* int j; 0 <= j && j < 100001; Perm({:h_data[j]:}, write));
  requires (\forall* int j; 0 <= j && j < 100000; Perm({:d_data[j]:}, write));
  ensures \result ==> cuda_stream(stream);
  // The buffers belong to the stream until the host synchronises with it
  ensures \result ==> (\forall* int j; 0 <= j && j < 100001; Perm({:\stream_view(stream, h_data)[j]:}, write));
  ensures \result ==> (\forall* int j; 0 <= j && j < 100000; Perm({:\stream_view(stream, d_data)[j]:}, write));
  ensures \result ==> \stream_view(stream, h_data)[100000] == 1;
@*/
bool preprocess(int *h_data, /*@ device @*/ /*@unique<1>*/ int *d_data, cudaStream_t stream)
{
    // Stage 1: CPU pre-processing ----------------------------------
    printf("[thread]    Stage 1: CPU pre-processing on a worker thread...\n");
    /*@
      loop_invariant 0 <= i && i <= 100000;
      loop_invariant (\forall* int j; 0 <= j && j < 100001; Perm({:h_data[j]:}, write));
      loop_invariant (\forall int j; 0 <= j && j < i; {:h_data[j]:} == 42 + j);
    @*/
    for (int i = 0; i < NumElements; ++i) {
        h_data[i] = Id + i;
    }
    printf("[thread]    Filled %d elements. First 3 inputs: %d, %d, %d\n\n",
           NumElements, h_data[0], h_data[1], h_data[2]);

    // Stage 2: enqueue GPU work from this thread -------------------
    const size_t  bytes           = NumElements * sizeof(int);
    const int     threadsPerBlock = 256;
    const int     blocks          = (NumElements + threadsPerBlock - 1) / threadsPerBlock;

    printf("[thread]    Stage 2: enqueuing H2D copy, kernel, D2H copy on the stream\n");
    if (cudaMemcpyAsync(d_data, h_data, bytes, cudaMemcpyHostToDevice, stream) != cudaSuccess) return false;
    incrementKernel<<<blocks, threadsPerBlock, 0, stream>>>(d_data, NumElements);
    if (cudaGetLastError() != cudaSuccess) return false;
    if (cudaMemcpyAsync(h_data, d_data, bytes, cudaMemcpyDeviceToHost, stream) != cudaSuccess) return false;

    // Stage 3: schedule CPU post-processing on the stream -----------
    printf("[thread]    Registering post-processing callback with cudaLaunchHostFunc\n\n");
    if (cudaLaunchHostFunc(stream, (cudaHostFn_t)postprocess, h_data) != cudaSuccess) return false;
    return true;
}

int main()
{
    printf("=====================================================\n");
    printf("  simpleCallback: CPU -> GPU -> CPU pipeline demo\n");
    printf("=====================================================\n");

    // Use the first available CUDA device.
    int devID = 0;
    cudaSetDevice(devID);

    int major = 0, minor = 0, smCount = 0;
    cudaDeviceGetAttribute(&major, cudaDevAttrComputeCapabilityMajor, devID);
    cudaDeviceGetAttribute(&minor, cudaDevAttrComputeCapabilityMinor, devID);
    cudaDeviceGetAttribute(&smCount, cudaDevAttrMultiProcessorCount, devID);
    printf("Using GPU %d: compute capability %d.%d, %d SMs\n", devID, major, minor, smCount);

    // Allocate resources
    int         *h_data; // pinned host buffer (fast async copies)
    /*@unique<1>*/ int *d_data; // device buffer
    cudaStream_t stream; // the single stream that orders all the work

    // Pinned (page-locked) host memory enables true asynchronous copies.
    if (cudaMallocHost((void **)&h_data, (NumElements + 1) * sizeof(int)) != cudaSuccess) return EXIT_FAILURE;
    if (cudaMalloc((void **)&d_data, NumElements * sizeof(int)) != cudaSuccess) return EXIT_FAILURE;
    if (cudaStreamCreate(&stream) != cudaSuccess) return EXIT_FAILURE;

    if (!preprocess(h_data, d_data, stream)) return EXIT_FAILURE;
    printf("[main]      GPU work has been enqueued.\n");

    // Block until the whole pipeline (including the host function) is complete.
    printf("[main]      Waiting for the stream (and callback) to finish...\n\n");
    if (cudaStreamSynchronize(stream) != cudaSuccess) return EXIT_FAILURE;

    //@ assert h_data[100000] == 1;
    bool success = h_data[NumElements] == 1;

    // Clean up
    cudaStreamDestroy(stream);
    cudaFree(d_data);
    cudaFreeHost(h_data);

    printf("\n[main]      Pipeline complete. Result: %s\n", success ? "SUCCESS" : "FAILURE");
    return success ? EXIT_SUCCESS : EXIT_FAILURE;
}
