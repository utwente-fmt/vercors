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

//:: cases CudaSamplesSimpleDrvRuntime
//:: tool silicon
//:: verdict Pass
// vercors-only: nvcc needs helper_cuda.h from cuda-samples/Common

/* From NVIDIA/cuda-samples, cpp/0_Introduction/simpleDrvRuntime, with VerCors annotations: the whole program.
 *
 * The kernel and the host.
 *
 * Changes:
 * - The kernel is in the same file, and is launched with <<<...>>> on the stream of the sample.
 *   The sample loads the compiled kernel from a file and launches it with cuLaunchKernel, through
 *   the driver API, which VerCors does not support. The other calls of the driver API are left out
 *   too.
 * - The global pointers are variables of main, and the check of the result is a function of its
 *   own.
 *
 * Verified: memory safety, race freedom, and that after cudaStreamSynchronize the array h_C on the
 * host is the sum of h_A and h_B.
 *
 * Use --no-infer-heap-context-into-frame and --no-dead-code-check, which save time.
 */

#include <cuda_runtime.h>
#include <helper_cuda.h>
#include <helper_functions.h>
#include <math.h>
#include <stdio.h>
#include <stdlib.h>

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
__global__ void VecAdd_kernel(/*@unique<1>*/ const float *A, /*@unique<2>*/ const float *B, /*@unique<3>*/ float *C, int N)
{
    int i = blockDim.x * blockIdx.x + threadIdx.x;

    if (i < N)
        C[i] = A[i] + B[i];
}

// Allocates an array with random float entries.
/*@
  requires n == 50000;
  context data != NULL && \pointer_length(data) == 50000;
  context (\forall* int k; 0 <= k && k < 50000; Perm({:data[k]:}, write));
@*/
void RandomInit(/*@unique<4>*/ float *data, int n)
{
    /*@
      loop_invariant 0 <= i && i <= n;
      loop_invariant (\forall* int k; 0 <= k && k < 50000; Perm({:data[k]:}, write));
    @*/
    for (int i = 0; i < n; ++i) {
        data[i] = rand() / (float)RAND_MAX;
    }
}

// Added: the check of the result is a function of its own
/*@
  requires N == 50000;
  context h_A != NULL && \pointer_length(h_A) == 50000;
  context (\forall* int k; 0 <= k && k < 50000; Perm({:h_A[k]:}, write));
  context h_B != NULL && \pointer_length(h_B) == 50000;
  context (\forall* int k; 0 <= k && k < 50000; Perm({:h_B[k]:}, write));
  context h_C != NULL && \pointer_length(h_C) == 50000;
  context (\forall* int k; 0 <= k && k < 50000; Perm({:h_C[k]:}, write));
  ensures 0 <= \result && \result <= N;
@*/
int checkResult(/*@unique<4>*/ float *h_A, /*@unique<4>*/ float *h_B, /*@unique<5>*/ float *h_C, int N)
{
    // Verify result
    int i;

    /*@
      loop_invariant 0 <= i && i <= 50000;
      loop_invariant h_A != NULL && \pointer_length(h_A) == 50000;
      loop_invariant (\forall* int k; 0 <= k && k < 50000; Perm({:h_A[k]:}, write));
      loop_invariant h_B != NULL && \pointer_length(h_B) == 50000;
      loop_invariant (\forall* int k; 0 <= k && k < 50000; Perm({:h_B[k]:}, write));
      loop_invariant h_C != NULL && \pointer_length(h_C) == 50000;
      loop_invariant (\forall* int k; 0 <= k && k < 50000; Perm({:h_C[k]:}, write));
    @*/
    for (i = 0; i < N; ++i) {
        float sum = h_A[i] + h_B[i];

        if (fabs(h_C[i] - sum) > 1e-7f) {
            break;
        }
    }
    return i;
}

// Host code
//@ exits \exit_status == 0 || \exit_status == 1;
int main(int argc, char **argv)
{
    /*@unique<4>*/ float *h_A;
    /*@unique<4>*/ float *h_B;
    /*@unique<5>*/ float *h_C;
    /*@unique<1>*/ float *d_A;
    /*@unique<2>*/ float *d_B;
    /*@unique<3>*/ float *d_C;

    printf("simpleDrvRuntime..\n");
    int    N    = 50000;
    size_t size = N * sizeof(float);

    // Allocate input vectors h_A and h_B in host memory
    checkCudaErrors(cudaMallocHost((void **)&h_A, size));
    checkCudaErrors(cudaMallocHost((void **)&h_B, size));
    checkCudaErrors(cudaMallocHost((void **)&h_C, size));

    // Initialize input vectors
    RandomInit(h_A, N);
    RandomInit(h_B, N);

    // Allocate vectors in device memory
    checkCudaErrors(cudaMalloc((void **)(&d_A), size));
    checkCudaErrors(cudaMalloc((void **)(&d_B), size));
    checkCudaErrors(cudaMalloc((void **)(&d_C), size));

    cudaStream_t stream;
    checkCudaErrors(cudaStreamCreateWithFlags(&stream, cudaStreamNonBlocking));
    // Copy vectors from host memory to device memory
    checkCudaErrors(cudaMemcpyAsync(d_A, h_A, size, cudaMemcpyHostToDevice, stream));
    checkCudaErrors(cudaMemcpyAsync(d_B, h_B, size, cudaMemcpyHostToDevice, stream));

    int threadsPerBlock = 256;
    int blocksPerGrid   = (N + threadsPerBlock - 1) / threadsPerBlock;

    // Launch the CUDA kernel
    VecAdd_kernel<<<blocksPerGrid, threadsPerBlock, 0, stream>>>(d_A, d_B, d_C, N);
    getLastCudaError("VecAdd_kernel");

    // Copy result from device memory to host memory
    // h_C contains the result in host memory
    checkCudaErrors(cudaMemcpyAsync(h_C, d_C, size, cudaMemcpyDeviceToHost, stream));
    checkCudaErrors(cudaStreamSynchronize(stream));
    //@ assert (\forall int k; 0 <= k && k < 50000; {:h_C[k]:} == h_A[k] + h_B[k]);
    int i = checkResult(h_A, h_B, h_C, N);

    // Free device memory
    checkCudaErrors(cudaFree(d_A));
    checkCudaErrors(cudaFree(d_B));
    checkCudaErrors(cudaFree(d_C));

    // Free host memory
    if (h_A) {
        checkCudaErrors(cudaFreeHost(h_A));
    }

    if (h_B) {
        checkCudaErrors(cudaFreeHost(h_B));
    }

    if (h_C) {
        checkCudaErrors(cudaFreeHost(h_C));
    }

    printf("%s\n", (i == N) ? "Result = PASS" : "Result = FAIL");

    exit((i == N) ? EXIT_SUCCESS : EXIT_FAILURE);
}
