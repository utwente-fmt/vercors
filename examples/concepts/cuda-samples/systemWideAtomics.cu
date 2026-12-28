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

//:: cases CudaSamplesSystemWideAtomics
//:: tool silicon
//:: verdict Pass
// vercors-only: nvcc needs helper_cuda.h from cuda-samples/Common

/* From NVIDIA/cuda-samples, cpp/0_Introduction/systemWideAtomics, with VerCors
 * annotations.
 *
 * Changes: the host always waits for the kernel before it does its own atomic
 * operations, and it only uses managed memory. The variable tid is an int. In the original, the host and the
 * kernel can update the memory at the same time. Both only use atomic
 * operations, but VerCors has no invariants that the host and a kernel share.
 * The body of atomicKernel_CPU and the bitwise operations are left out.
 *
 * Verified: memory safety and race freedom of the kernel and the host code.
 */

/* A program demonstrating trivial use of system-wide atomics on migratable
 * memory.
 */

#include <cstdio>
#include <ctime>
#include <cuda_runtime.h>
#include <helper_cuda.h>
#include <math.h>
#include <stdint.h>

#define min(a, b) (a) < (b) ? (a) : (b)
#define max(a, b) (a) > (b) ? (a) : (b)

#define LOOP_NUM 50

/*@
  extract_body
  kernel_dim 1;
  context blockDim.x == 256 && gridDim.x == 64;
  context_everywhere atom_arr != NULL && \pointer_length(atom_arr) == 10;
  kernel_invariant (\forall* int i; 0 <= i && i < 10; Perm({:atom_arr[i]:}, write));
@*/
__global__ void atomicKernel(/*@unique<1>*/ int *atom_arr)
{
    int tid = blockDim.x * blockIdx.x + threadIdx.x;

    /*@
      loop_invariant 0 <= i && i <= 50;
      decreases 50 - i;
    @*/
    for (int i = 0; i < LOOP_NUM; i++) {
        // Atomic addition
        atomicAdd_system(&atom_arr[0], 10);

        // Atomic exchange
        atomicExch_system(&atom_arr[1], tid);

        // Atomic maximum
        atomicMax_system(&atom_arr[2], tid);

        // Atomic minimum
        atomicMin_system(&atom_arr[3], tid);

        // Atomic increment (modulo 17+1)
        atomicInc_system(&atom_arr[4], 17);

        // Atomic decrement
        atomicDec_system(&atom_arr[5], 137);

        // Atomic compare-and-swap
        atomicCAS_system(&atom_arr[6], tid - 1, tid);

        // (The bitwise atomic instructions And, Or and Xor on elements 7, 8 and 9
        // are left out: their verification does not finish)
    }
}

// The host does the same, as threads no_of_threads .. 2 * no_of_threads - 1
/*@
  context atom_arr != NULL && \pointer_length(atom_arr) == 10;
  context (\forall* int i; 0 <= i && i < 10; Perm({:atom_arr[i]:}, write));
@*/
void atomicKernel_CPU(/*@unique<1>*/ int *atom_arr, int no_of_threads);

////////////////////////////////////////////////////////////////////////////////
//! Compute reference data set
//! Each element is multiplied with the number of threads / array length
//! @param reference  reference data, computed but preallocated
//! @param idata      input data as provided to device
//! @param len        number of elements in reference / idata
////////////////////////////////////////////////////////////////////////////////
/*@
  requires len == 32768;
  context testData != NULL && \pointer_length(testData) == 10;
  context (\forall* int i; 0 <= i && i < 10; Perm({:testData[i]:}, 1\2));
@*/
int verify(/*@unique<1>*/ int *testData, const int len)
{
    int val = 0;

    //@ loop_invariant 0 <= i; loop_invariant (\forall* int j; 0 <= j && j < 10; Perm({:testData[j]:}, 1\2));
    for (int i = 0; i < len * LOOP_NUM; ++i) {
        val += 10;
    }

    if (val != testData[0]) {
        printf("atomicAdd failed val = %d testData = %d\n", val, testData[0]);
        return false;
    }

    val = 0;

    bool found = false;

    //@ loop_invariant 0 <= i; loop_invariant (\forall* int j; 0 <= j && j < 10; Perm({:testData[j]:}, 1\2));
    for (int i = 0; i < len; ++i) {
        // second element should be a member of [0, len)
        if (i == testData[1]) {
            found = true;
            break;
        }
    }

    if (!found) {
        printf("atomicExch failed\n");
        return false;
    }

    val = -(1 << 8);

    //@ loop_invariant 0 <= i; loop_invariant (\forall* int j; 0 <= j && j < 10; Perm({:testData[j]:}, 1\2));
    for (int i = 0; i < len; ++i) {
        // third element should be len-1
        val = max(val, i);
    }

    if (val != testData[2]) {
        printf("atomicMax failed\n");
        return false;
    }

    val = 1 << 8;

    //@ loop_invariant 0 <= i; loop_invariant (\forall* int j; 0 <= j && j < 10; Perm({:testData[j]:}, 1\2));
    for (int i = 0; i < len; ++i) {
        val = min(val, i);
    }

    if (val != testData[3]) {
        printf("atomicMin failed\n");
        return false;
    }

    int limit = 17;
    val       = 0;

    //@ loop_invariant 0 <= i; loop_invariant (\forall* int j; 0 <= j && j < 10; Perm({:testData[j]:}, 1\2));
    for (int i = 0; i < len * LOOP_NUM; ++i) {
        val = (val >= limit) ? 0 : val + 1;
    }

    if (val != testData[4]) {
        printf("atomicInc failed\n");
        return false;
    }

    limit = 137;
    val   = 0;

    //@ loop_invariant 0 <= i; loop_invariant (\forall* int j; 0 <= j && j < 10; Perm({:testData[j]:}, 1\2));
    for (int i = 0; i < len * LOOP_NUM; ++i) {
        val = ((val == 0) || (val > limit)) ? limit : val - 1;
    }

    if (val != testData[5]) {
        printf("atomicDec failed\n");
        return false;
    }

    found = false;

    //@ loop_invariant 0 <= i; loop_invariant (\forall* int j; 0 <= j && j < 10; Perm({:testData[j]:}, 1\2));
    for (int i = 0; i < len; ++i) {
        // seventh element should be a member of [0, len)
        if (i == testData[6]) {
            found = true;
            break;
        }
    }

    if (!found) {
        printf("atomicCAS failed\n");
        return false;
    }

    return true;
}

//@ requires argc >= 1 && argv != NULL && \pointer_length(argv) == argc;
//@ requires (\forall* int i; 0 <= i && i < argc; Perm(argv[i], 1\2));
//@ requires cuda_assume_launch_succeeds();
int main(int argc, char **argv)
{
    // set device
    cudaDeviceProp device_prop;
    int            dev_id = findCudaDevice(argc, (const char **)argv);
    checkCudaErrors(cudaGetDeviceProperties(&device_prop, dev_id));

    if (!device_prop.managedMemory) {
        // This samples requires being run on a device that supports Unified Memory
        fprintf(stderr, "Unified Memory not supported on this device\n");
        exit(EXIT_WAIVED);
    }

    int computeMode;
    checkCudaErrors(cudaDeviceGetAttribute(&computeMode, cudaDevAttrComputeMode, dev_id));
    if (computeMode == cudaComputeModeProhibited) {
        // This sample requires being run with a default or process exclusive mode
        fprintf(stderr,
                "This sample requires a device in either default or process "
                "exclusive mode\n");
        exit(EXIT_WAIVED);
    }

    int concurrentManagedAccess;
    checkCudaErrors(cudaDeviceGetAttribute(&concurrentManagedAccess, cudaDevAttrConcurrentManagedAccess, dev_id));

    if (device_prop.major < 6) {
        printf("%s: requires a minimum CUDA compute 6.0 capability, waiving "
               "testing.\n",
               argv[0]);
        exit(EXIT_WAIVED);
    }

    unsigned int numThreads = 256;
    unsigned int numBlocks  = 64;
    unsigned int numData    = 10;

    /*@unique<1>*/ int *atom_arr;
    checkCudaErrors(cudaMallocManaged(&atom_arr, sizeof(int) * numData));

    /*@
      loop_invariant 0 <= i && i <= 10;
      loop_invariant (\forall* int j; 0 <= j && j < 10; Perm({:atom_arr[j]:}, write));
    @*/
    for (unsigned int i = 0; i < numData; i++)
        atom_arr[i] = 0;

    // To make the AND and XOR tests generate something other than 0...
    atom_arr[7] = atom_arr[9] = 0xff;

    atomicKernel<<<numBlocks, numThreads>>>(atom_arr);

    // Do device synchronize for devices that don't support concurrent managed access such as WSL.
    checkCudaErrors(cudaDeviceSynchronize());

    atomicKernel_CPU(atom_arr, numBlocks * numThreads);

    checkCudaErrors(cudaDeviceSynchronize());

    // Compute & verify reference solution
    int testResult = verify(atom_arr, 2 * numThreads * numBlocks);

    cudaFree(atom_arr);

    printf("systemWideAtomics completed, returned %s \n", testResult ? "OK" : "ERROR!");
    exit(testResult ? EXIT_SUCCESS : EXIT_FAILURE);
}
