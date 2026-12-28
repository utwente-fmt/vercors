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

//:: cases CudaSamplesSharedCtx
//:: tool silicon
//:: verdict Pass

/* From NVIDIA/cuda-samples, cpp/10_Safety/sharedCtx/sharedCtx.cu, with VerCors
 * annotations. Only the function that both processes of the sample run on the GPU
 * is here: it copies data, launches a kernel and copies the result back, on a
 * non-blocking stream. Changes: stream is compared to 0 instead of nullptr, and see
 * below.
 *
 * Verified: memory safety and race freedom, and that the host reads i + 1 at every
 * index i. An allocation, the creation of the stream and the launch may fail; the
 * copies and synchronisations are assumed to succeed (with all possible failures, the
 * verification takes more than 10 minutes).
 *
 * VerCors rejects the end of the sample's error path: when the launch
 * failed, it frees host and device, while the copy that was given to
 * the stream before may still use them. (NVIDIA says that cudaFree may wait for such
 * work, but not that it does.) Here, the memory is not freed in that case.
 */

#include <cuda_runtime.h>
#include <stdio.h>
#include <stdlib.h>

static const int          kElements  = 256;

/*@
  extract_body
  kernel_dim 1;
  context blockDim.x == 256;
  context_everywhere n == 256 * gridDim.x;
  context_everywhere data != NULL && \pointer_length(data) == n;
  context Perm({:data[\gtid]:}, write);
  ensures {:data[\gtid]:} == \old(data[\gtid]) + 1;
@*/
__global__ void incrementKernel(/*@unique<1>*/ int *data, int n)
{
    int i = blockIdx.x * blockDim.x + threadIdx.x;
    if (i < n) {
        data[i] += 1;
    }
}

//@ ensures \result == (err == 0);
static bool checkRt(cudaError_t err, const char *what)
{
    if (err != cudaSuccess) {
        printf("sharedCtx: %s failed: %s\n", what, cudaGetErrorString(err));
        return false;
    }
    return true;
}

// Launch a kernel on the current primary context and check the result.
//@ requires cuda_assume_copies_succeed() && cuda_assume_streams_succeed();
static bool runIncrement(const char *role)
{
    /*@unique<2>*/ int *host = static_cast</*@unique<2>*/ int *>(malloc(sizeof(int) * kElements));
    if (host == nullptr) {
        printf("sharedCtx: %s host allocation failed\n", role);
        return false;
    }
    /*@
      loop_invariant 0 <= i && i <= 256 && host != NULL && \pointer_length(host) == 256;
      loop_invariant (\forall* int j; 0 <= j && j < 256; Perm({:host[j]:}, write));
      loop_invariant (\forall int j; 0 <= j && j < i; {:host[j]:} == j);
    @*/
    for (int i = 0; i < kElements; ++i) {
        host[i] = i;
    }

    /*@unique<1>*/ int         *device = nullptr;
    cudaStream_t stream = 0;
    if (!checkRt(cudaMalloc(&device, sizeof(int) * kElements), "cudaMalloc")
        || !checkRt(cudaStreamCreateWithFlags(&stream, cudaStreamNonBlocking), "cudaStreamCreateWithFlags")
        || !checkRt(cudaMemcpyAsync(device, host, sizeof(int) * kElements, cudaMemcpyHostToDevice, stream),
                    "cudaMemcpyAsync HtoD")) {
        if (device != nullptr) {
            checkRt(cudaFree(device), "cudaFree");
        }
        if (stream != 0) {
            checkRt(cudaStreamDestroy(stream), "cudaStreamDestroy");
        }
        free(host);
        return false;
    }

    incrementKernel<<<1, kElements, 0, stream>>>(device, kElements);
    if (!checkRt(cudaGetLastError(), "incrementKernel launch")
        || !checkRt(cudaStreamSynchronize(stream), "cudaStreamSynchronize")
        || !checkRt(cudaMemcpyAsync(host, device, sizeof(int) * kElements, cudaMemcpyDeviceToHost, stream),
                    "cudaMemcpyAsync DtoH")
        || !checkRt(cudaStreamSynchronize(stream), "cudaStreamSynchronize")) {
        checkRt(cudaStreamDestroy(stream), "cudaStreamDestroy");
        // The sample frees device and host here, see above
        return false;
    }

    bool released = checkRt(cudaStreamDestroy(stream), "cudaStreamDestroy");
    released      = checkRt(cudaFree(device), "cudaFree") && released;

    bool ok = true;
    /*@
      loop_invariant 0 <= i && i <= 256 && host != NULL && \pointer_length(host) == 256;
      loop_invariant (\forall* int j; 0 <= j && j < 256; Perm({:host[j]:}, write));
      loop_invariant (\forall int j; 0 <= j && j < 256; {:host[j]:} == j + 1);
      loop_invariant ok;
    @*/
    for (int i = 0; i < kElements; ++i) {
        if (host[i] != i + 1) {
            printf("sharedCtx: %s mismatch at %d (got %d)\n", role, i, host[i]);
            ok = false;
            break;
        }
    }

    free(host);
    if (ok && released) {
        printf("sharedCtx: %s kernel passed\n", role);
    }
    return ok && released;
}

