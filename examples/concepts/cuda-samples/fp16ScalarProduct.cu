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

//:: cases CudaSamplesFp16ScalarProduct
//:: tool silicon
//:: verdict Pass
// vercors-only: the kernels have no body

/* From NVIDIA/cuda-samples, cpp/0_Introduction/fp16ScalarProduct, with VerCors annotations: the whole program.
 *
 * The kernels have a contract but no body here. They are verified with these contracts in
 * fp16ScalarProduct_intrinsics.cu and fp16ScalarProduct_native.cu. (The contracts leave out shared
 * memory, which a launch gives.)
 *
 * Changes:
 * - The kernels get the two device arrays through local pointers instead of directly from the
 *   array devVec.
 * - sizeof *p is written with the type, and an element of the input is written member by member.
 * - The random numbers have a fixed seed.
 * - The check of the compute capability is unchanged.
 *
 * Verified: memory safety and race freedom of the host, for the sizes of the sample.
 *
 * Use --no-infer-heap-context-into-frame and --no-dead-code-check, which save time.
 */

#include "cuda_fp16.h"
#include <cuda_runtime.h>
#include <helper_cuda.h>
#include <stdio.h>
#include <stdlib.h>

#define NUM_OF_BLOCKS  128
#define NUM_OF_THREADS 128

// The kernels, with the contracts that are verified in fp16ScalarProduct_intrinsics.cu and
// fp16ScalarProduct_native.cu
/*@
  kernel_dim 1;
  context blockDim.x == 128 && gridDim.x == 128;
  requires 0 < size && size <= 1073741824;
  context a != NULL && b != NULL && \pointer_length(a) == size && \pointer_length(b) == size;
  context results != NULL && \pointer_length(results) == gridDim.x;
  context (\forall* int k; 0 <= k && k < size; Perm({:a[k].x:}, 1\32768) ** Perm({:a[k].y:}, 1\32768));
  context (\forall* int k; 0 <= k && k < size; Perm({:b[k].x:}, 1\32768) ** Perm({:b[k].y:}, 1\32768));
  context threadIdx.x == 0 ==> Perm({:results[blockIdx.x]:}, write);
@*/
__global__ void
scalarProductKernel_intrinsics(/*@unique<1>*/ half2 const *const a, /*@unique<1>*/ half2 const *const b, /*@unique<3>*/ float *const results, size_t const size);

/*@
  kernel_dim 1;
  context blockDim.x == 128 && gridDim.x == 128;
  requires 0 < size && size <= 1073741824;
  context a != NULL && b != NULL && \pointer_length(a) == size && \pointer_length(b) == size;
  context results != NULL && \pointer_length(results) == gridDim.x;
  context (\forall* int k; 0 <= k && k < size; Perm({:a[k].x:}, 1\32768) ** Perm({:a[k].y:}, 1\32768));
  context (\forall* int k; 0 <= k && k < size; Perm({:b[k].x:}, 1\32768) ** Perm({:b[k].y:}, 1\32768));
  context threadIdx.x == 0 ==> Perm({:results[blockIdx.x]:}, write);
@*/
__global__ void
scalarProductKernel_native(/*@unique<1>*/ half2 const *const a, /*@unique<1>*/ half2 const *const b, /*@unique<3>*/ float *const results, size_t const size);

/*@
  requires size == 262144;
  context a != NULL && \pointer_length(a) == size;
  context (\forall* int k; 0 <= k && k < 262144; Perm({:a[k].x:}, write) ** Perm({:a[k].y:}, write));
@*/
void generateInput(/*@unique<4>*/ half2 *a, size_t size)
{
    /*@
      loop_invariant 0 <= i && i <= size;
      loop_invariant (\forall* int k; 0 <= k && k < 262144; Perm({:a[k].x:}, write) ** Perm({:a[k].y:}, write));
    @*/
    for (size_t i = 0; i < size; ++i) {
        a[i].x = static_cast<float>(rand() % 4);
        a[i].y = static_cast<float>(rand() % 2);
    }
}

//@ requires argc >= 1 && argv != NULL && \pointer_length(argv) == argc;
//@ requires (\forall* int i; 0 <= i && i < argc; Perm(argv[i], 1\2));
int main(int argc, char *argv[])
{
    srand(5347);
    size_t size = NUM_OF_BLOCKS * NUM_OF_THREADS * 16;

    /*@unique<4>*/ half2 *vec[2];
    /*@unique<1>*/ half2 *devVec[2];

    /*@unique<5>*/ float *results;
    /*@unique<3>*/ float *devResults;

    int devID = findCudaDevice(argc, (const char **)argv);

    cudaDeviceProp devProp;
    checkCudaErrors(cudaGetDeviceProperties(&devProp, devID));

    if (devProp.major < 5 || (devProp.major == 5 && devProp.minor < 3)) {
        printf("ERROR: fp16ScalarProduct requires GPU devices with compute SM 5.3 or "
               "higher.\n");
        return EXIT_WAIVED;
    }

    /*@
      loop_invariant 0 <= i && i <= 2 && size == 262144;
      loop_invariant Perm(vec[0], write) ** Perm(vec[1], write) ** Perm(devVec[0], write) ** Perm(devVec[1], write);
      loop_invariant i > 0 ==> vec[0] != NULL && \pointer_length(vec[0]) == 262144 && \pointer_block_offset(vec[0]) == 0;
      loop_invariant i > 0 ==> (\forall* int k; 0 <= k && k < 262144; Perm({:vec[0][k].x:}, write) ** Perm({:vec[0][k].y:}, write));
      loop_invariant i > 0 ==> devVec[0] != NULL && \pointer_length(devVec[0]) == 262144 && \pointer_block_offset(devVec[0]) == 0;
      loop_invariant i > 0 ==> (\forall* int k; 0 <= k && k < 262144; Perm({:devVec[0][k].x:}, write) ** Perm({:devVec[0][k].y:}, write));
      loop_invariant i > 1 ==> vec[1] != NULL && \pointer_length(vec[1]) == 262144 && \pointer_block_offset(vec[1]) == 0;
      loop_invariant i > 1 ==> (\forall* int k; 0 <= k && k < 262144; Perm({:vec[1][k].x:}, write) ** Perm({:vec[1][k].y:}, write));
      loop_invariant i > 1 ==> devVec[1] != NULL && \pointer_length(devVec[1]) == 262144 && \pointer_block_offset(devVec[1]) == 0;
      loop_invariant i > 1 ==> (\forall* int k; 0 <= k && k < 262144; Perm({:devVec[1][k].x:}, write) ** Perm({:devVec[1][k].y:}, write));
    @*/
    for (int i = 0; i < 2; ++i) {
        checkCudaErrors(cudaMallocHost(&vec[i], size * sizeof(half2)));
        checkCudaErrors(cudaMalloc(&devVec[i], size * sizeof(half2)));
    }

    checkCudaErrors(cudaMallocHost(&results, NUM_OF_BLOCKS * sizeof(float)));
    checkCudaErrors(cudaMalloc(&devResults, NUM_OF_BLOCKS * sizeof(float)));

    /*@
      loop_invariant 0 <= i && i <= 2 && size == 262144;
      loop_invariant Perm(vec[0], write) ** Perm(vec[1], write) ** Perm(devVec[0], write) ** Perm(devVec[1], write);
      loop_invariant vec[0] != NULL && \pointer_length(vec[0]) == 262144 && \pointer_block_offset(vec[0]) == 0;
      loop_invariant (\forall* int k; 0 <= k && k < 262144; Perm({:vec[0][k].x:}, write) ** Perm({:vec[0][k].y:}, write));
      loop_invariant devVec[0] != NULL && \pointer_length(devVec[0]) == 262144 && \pointer_block_offset(devVec[0]) == 0;
      loop_invariant (\forall* int k; 0 <= k && k < 262144; Perm({:devVec[0][k].x:}, write) ** Perm({:devVec[0][k].y:}, write));
      loop_invariant vec[1] != NULL && \pointer_length(vec[1]) == 262144 && \pointer_block_offset(vec[1]) == 0;
      loop_invariant (\forall* int k; 0 <= k && k < 262144; Perm({:vec[1][k].x:}, write) ** Perm({:vec[1][k].y:}, write));
      loop_invariant devVec[1] != NULL && \pointer_length(devVec[1]) == 262144 && \pointer_block_offset(devVec[1]) == 0;
      loop_invariant (\forall* int k; 0 <= k && k < 262144; Perm({:devVec[1][k].x:}, write) ** Perm({:devVec[1][k].y:}, write));
    @*/
    for (int i = 0; i < 2; ++i) {
        generateInput(vec[i], size);
        checkCudaErrors(cudaMemcpy(devVec[i], vec[i], size * sizeof(half2), cudaMemcpyHostToDevice));
    }

    /*@ device @*/ /*@unique<1>*/ half2 *devA = devVec[0];
    /*@ device @*/ /*@unique<1>*/ half2 *devB = devVec[1];
    scalarProductKernel_native<<<NUM_OF_BLOCKS, NUM_OF_THREADS>>>(devA, devB, devResults, size);

    checkCudaErrors(cudaMemcpy(results, devResults, NUM_OF_BLOCKS * sizeof(float), cudaMemcpyDeviceToHost));

    float result_native = 0;
    /*@
      loop_invariant 0 <= i && i <= 128;
      loop_invariant results != NULL && \pointer_length(results) == 128;
      loop_invariant (\forall* int k; 0 <= k && k < 128; Perm({:results[k]:}, write));
    @*/
    for (int i = 0; i < NUM_OF_BLOCKS; ++i) {
        result_native += results[i];
    }
    printf("Result native operators\t: %f \n", result_native);

    scalarProductKernel_intrinsics<<<NUM_OF_BLOCKS, NUM_OF_THREADS>>>(devA, devB, devResults, size);

    checkCudaErrors(cudaMemcpy(results, devResults, NUM_OF_BLOCKS * sizeof(float), cudaMemcpyDeviceToHost));

    float result_intrinsics = 0;
    /*@
      loop_invariant 0 <= i && i <= 128;
      loop_invariant results != NULL && \pointer_length(results) == 128;
      loop_invariant (\forall* int k; 0 <= k && k < 128; Perm({:results[k]:}, write));
    @*/
    for (int i = 0; i < NUM_OF_BLOCKS; ++i) {
        result_intrinsics += results[i];
    }
    printf("Result intrinsics\t: %f \n", result_intrinsics);

    printf("&&&& fp16ScalarProduct %s\n", (fabs(result_intrinsics - result_native) < 0.00001) ? "PASSED" : "FAILED");

    /*@
      loop_invariant 0 <= i && i <= 2;
      loop_invariant Perm(vec[0], write) ** Perm(vec[1], write) ** Perm(devVec[0], write) ** Perm(devVec[1], write);
      loop_invariant i <= 0 ==> vec[0] != NULL && \pointer_length(vec[0]) == 262144 && \pointer_block_offset(vec[0]) == 0;
      loop_invariant i <= 0 ==> (\forall* int k; 0 <= k && k < 262144; Perm({:vec[0][k].x:}, write) ** Perm({:vec[0][k].y:}, write));
      loop_invariant i <= 0 ==> devVec[0] != NULL && \pointer_length(devVec[0]) == 262144 && \pointer_block_offset(devVec[0]) == 0;
      loop_invariant i <= 0 ==> (\forall* int k; 0 <= k && k < 262144; Perm({:devVec[0][k].x:}, write) ** Perm({:devVec[0][k].y:}, write));
      loop_invariant i <= 1 ==> vec[1] != NULL && \pointer_length(vec[1]) == 262144 && \pointer_block_offset(vec[1]) == 0;
      loop_invariant i <= 1 ==> (\forall* int k; 0 <= k && k < 262144; Perm({:vec[1][k].x:}, write) ** Perm({:vec[1][k].y:}, write));
      loop_invariant i <= 1 ==> devVec[1] != NULL && \pointer_length(devVec[1]) == 262144 && \pointer_block_offset(devVec[1]) == 0;
      loop_invariant i <= 1 ==> (\forall* int k; 0 <= k && k < 262144; Perm({:devVec[1][k].x:}, write) ** Perm({:devVec[1][k].y:}, write));
    @*/
    for (int i = 0; i < 2; ++i) {
        checkCudaErrors(cudaFree(devVec[i]));
        checkCudaErrors(cudaFreeHost(vec[i]));
    }

    checkCudaErrors(cudaFree(devResults));
    checkCudaErrors(cudaFreeHost(results));

    return EXIT_SUCCESS;
}
