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

//:: cases CudaSamplesAlignedTypes
//:: tool silicon
//:: verdict Pass
// vercors-only: functions without body

/* From NVIDIA/cuda-samples, cpp/6_Performance/alignedTypes, with VerCors annotations: the whole program.
 *
 * The main part: the kernel, the function runTest that times and checks it, and the main program,
 * for three of the twelve types (uint8, I32 and LA32). With all types, the verification needs too
 * much memory. The kernel is also verified for RGBA32 in alignedTypes_kernel.cu.
 *
 * Changes:
 * - Each type has its own memory and timer. The sample uses the same memory for elements of all
 *   types, with a cast.
 * - The sample fills the input and compares the results as arrays of bytes. VerCors does not support
 *   the cast of an element to its bytes. Here, the loops go over the elements, and the two functions
 *   for the bytes of one element (fillBytes and sameBytes) are assumed.
 * - The program stops when malloc fails, which the sample does not check.
 *
 * Assumed: the size of each type is one of 1, 2, 4, 8, 12, 16 and 32 bytes.
 *
 * Verified: memory safety and race freedom of the kernel and the host, for any amount of memory up
 * to that of the sample.
 *
 * Use --opaque-bitwise-operators, for the mask of the size of the memory. The options
 * --no-infer-heap-context-into-frame and --no-dead-code-check save time.
 */

#include <cuda_runtime.h>
#include <helper_cuda.h>
#include <helper_functions.h>
#include <math.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

typedef unsigned char uint8;

typedef unsigned short int uint16;

typedef struct
{
    unsigned char r, g, b, a;
} RGBA8_misaligned;

typedef struct
{
    unsigned int l, a;
} LA32_misaligned;

typedef struct
{
    unsigned int r, g, b;
} RGB32_misaligned;

typedef struct
{
    unsigned int r, g, b, a;
} RGBA32_misaligned;

////////////////////////////////////////////////////////////////////////////////
// Aligned types
////////////////////////////////////////////////////////////////////////////////
typedef struct __align__(4)
{
    unsigned char r, g, b, a;
} RGBA8;

typedef unsigned int I32;

typedef struct __align__(8)
{
    unsigned int l, a;
} LA32;

typedef struct __align__(16)
{
    unsigned int r, g, b;
} RGB32;

typedef struct __align__(16)
{
    unsigned int r, g, b, a;
} RGBA32;

////////////////////////////////////////////////////////////////////////////////
// Because G80 class hardware natively supports global memory operations
// only with data elements of 4, 8 and 16 bytes, if structure size
// exceeds 16 bytes, it can't be efficiently read or written,
// since more than one global memory non-coalescable load/store instructions
// will be generated, even if __align__ option is supplied.
// "Structure of arrays" storage strategy offers best performance
// in general case. See section 5.1.2 of the Programming Guide.
////////////////////////////////////////////////////////////////////////////////
typedef struct __align__(16)
{
    RGBA32 c1, c2;
} RGBA32_2;

////////////////////////////////////////////////////////////////////////////////
// Common host and device functions
////////////////////////////////////////////////////////////////////////////////
// Round a / b to nearest lower integer value
//@ requires a >= 0 && (b == 1 || b == 2 || b == 4 || b == 8 || b == 12 || b == 16 || b == 32);
//@ ensures \result == a / b && 0 <= \result && \result <= a;
int iDivDown(int a, int b) { return a / b; }

// Align a to nearest lower multiple of b
//@ requires a >= 0 && b > 0;
//@ ensures \result == a - a % b;
int iAlignDown(int a, int b) { return a - a % b; }

////////////////////////////////////////////////////////////////////////////////
// Simple CUDA kernel.
// Copy is carried out on per-element basis,
// so it's not per-byte in case of padded structures.
////////////////////////////////////////////////////////////////////////////////
template <class TData>
/*@
  extract_body
  kernel_dim 1;
  context blockDim.x == 256 && gridDim.x == 64;
  context_everywhere numElements <= 50000000;
  context_everywhere d_odata != NULL && \pointer_length(d_odata) >= numElements;
  context_everywhere d_idata != NULL && \pointer_length(d_idata) >= numElements;
  context (\forall* int k; 0 <= k && k < 3052 && \gtid + 16384 * k < numElements; Perm({:d_odata[\gtid + 16384 * k]:}, write));
  context (\forall* int k; 0 <= k && k < 3052 && \gtid + 16384 * k < numElements; Perm({:d_idata[\gtid + 16384 * k]:}, 1\2));
@*/
__global__ void testKernel(/*@unique<1>*/ TData *d_odata, /*@unique<2>*/ TData *d_idata, int numElements)
{
    const int tid        = blockDim.x * blockIdx.x + threadIdx.x;
    const int numThreads = blockDim.x * gridDim.x;

    //@ ghost int m = 0;
    /*@
      loop_invariant 0 <= m && pos == \gtid + 16384 * m;
      loop_invariant (\forall* int k; 0 <= k && k < 3052 && \gtid + 16384 * k < numElements; Perm({:d_odata[\gtid + 16384 * k]:}, write));
      loop_invariant (\forall* int k; 0 <= k && k < 3052 && \gtid + 16384 * k < numElements; Perm({:d_idata[\gtid + 16384 * k]:}, 1\2));
      decreases numElements + 16384 - pos;
    @*/
    for (int pos = tid; pos < numElements; pos += numThreads) {
        d_odata[pos] = d_idata[pos];
        //@ ghost m = m + 1;
    }
}

// Fills an element with the bytes first, first + 1, and so on. Contract only: VerCors does not support
// the cast of an element to its bytes.
template <class TData>
/*@
  requires element != NULL && \pointer_length(element) >= 1;
  context Perm(element[0], write);
@*/
void fillBytes(/*@unique<3>*/ TData *element, int first)
{
    //@ assume false;
}

// Whether the first packedElementSize bytes of two elements are the same. Contract only, see above.
template <class TData>
bool sameBytes(TData src, TData dst, int packedElementSize)
{
    //@ assume false;
    return true;
}

// Fills the input. The sample does this in the main program.
template <class TData>
/*@
  requires numElements >= 0;
  context h_idata != NULL && \pointer_length(h_idata) == numElements;
  context (\forall* int k; 0 <= k && k < numElements; Perm({:h_idata[k]:}, write));
@*/
void initInput(/*@unique<3>*/ TData *h_idata, int numElements)
{
    /*@
      loop_invariant 0 <= pos && pos <= numElements;
      loop_invariant (\forall* int k; 0 <= k && k < numElements; Perm({:h_idata[k]:}, write));
    @*/
    for (int pos = 0; pos < numElements; pos++) {
        fillBytes<TData>(h_idata + pos, pos * (int)sizeof(TData));
    }
}

////////////////////////////////////////////////////////////////////////////////
// Validation routine for simple copy kernel.
// We must know "packed" size of TData (number_of_fields * sizeof(simple_type))
// and compare only these "packed" parts of the structure,
// containing actual user data. The compiler behavior with padding bytes
// is undefined, since padding is merely a placeholder
// and doesn't contain any user data.
////////////////////////////////////////////////////////////////////////////////
template <class TData>
/*@
  requires numElements >= 0;
  context h_odata != NULL && \pointer_length(h_odata) == numElements;
  context h_idata != NULL && \pointer_length(h_idata) == numElements;
  context (\forall* int k; 0 <= k && k < numElements; Perm({:h_odata[k]:}, write));
  context (\forall* int k; 0 <= k && k < numElements; Perm({:h_idata[k]:}, 1\2));
@*/
int testCPU(/*@unique<4>*/ TData *h_odata, /*@unique<3>*/ TData *h_idata, int numElements, int packedElementSize)
{
    /*@
      loop_invariant 0 <= pos && pos <= numElements;
      loop_invariant (\forall* int k; 0 <= k && k < numElements; Perm({:h_odata[k]:}, write));
      loop_invariant (\forall* int k; 0 <= k && k < numElements; Perm({:h_idata[k]:}, 1\2));
    @*/
    for (int pos = 0; pos < numElements; pos++) {
        TData src = h_idata[pos];
        TData dst = h_odata[pos];

        if (!sameBytes<TData>(src, dst, packedElementSize)) {
            return 0;
        }
    }

    return 1;
}

////////////////////////////////////////////////////////////////////////////////
// Data configuration
////////////////////////////////////////////////////////////////////////////////
// Memory chunk size in bytes. Reused for test
#define MEM_SIZE 50000000
#define NUM_ITERATIONS 32

template <class TData>
//@ exits \exit_status == 1;
//@ requires memory_size >= 256 && memory_size <= 50000000;
int runTest(int packedElementSize, int memory_size)
{
    //@ assume sizeof(TData) == 1 || sizeof(TData) == 2 || sizeof(TData) == 4 || sizeof(TData) == 8 || sizeof(TData) == 12 || sizeof(TData) == 16 || sizeof(TData) == 32;
    const int totalMemSizeAligned = iAlignDown(memory_size, sizeof(TData));
    const int numElements         = iDivDown(memory_size, sizeof(TData));

    // Here, each type has its own timer and memory
    StopWatchInterface *hTimer = NULL;
    sdkCreateTimer(&hTimer);
    /*@unique<3>*/ TData *h_idataCPU = (/*@unique<3>*/ TData *)malloc(numElements * sizeof(TData));
    /*@unique<4>*/ TData *h_odataGPU = (/*@unique<4>*/ TData *)malloc(numElements * sizeof(TData));
    if (h_idataCPU == NULL || h_odataGPU == NULL) {
        exit(EXIT_FAILURE);
    }
    /*@unique<2>*/ TData *d_idata;
    /*@unique<1>*/ TData *d_odata;
    checkCudaErrors(cudaMalloc((void **)&d_idata, numElements * sizeof(TData)));
    checkCudaErrors(cudaMalloc((void **)&d_odata, numElements * sizeof(TData)));
    initInput<TData>(h_idataCPU, numElements);
    checkCudaErrors(cudaMemcpy(d_idata, h_idataCPU, numElements * sizeof(TData), cudaMemcpyHostToDevice));

    // Clean output buffer before current test
    checkCudaErrors(cudaMemset(d_odata, 0, numElements * sizeof(TData)));
    // Run test
    checkCudaErrors(cudaDeviceSynchronize());
    sdkResetTimer(&hTimer);
    sdkStartTimer(&hTimer);

    /*@
      loop_invariant 0 <= i && i <= 32;
      loop_invariant (\forall* int k; 0 <= k && k < numElements; Perm({:d_odata[k]:}, write));
      loop_invariant (\forall* int k; 0 <= k && k < numElements; Perm({:d_idata[k]:}, write));
    @*/
    for (int i = 0; i < NUM_ITERATIONS; i++) {
        testKernel<TData><<<64, 256>>>(d_odata, d_idata, numElements);
        getLastCudaError("testKernel() execution failed\n");
    }

    checkCudaErrors(cudaDeviceSynchronize());
    sdkStopTimer(&hTimer);
    double gpuTime = sdkGetTimerValue(&hTimer) / NUM_ITERATIONS;
    printf("Avg. time: %f ms / Copy throughput: %f GB/s.\n",
           gpuTime,
           (double)totalMemSizeAligned / (gpuTime * 0.001 * 1073741824.0));

    // Read back GPU results and run validation
    checkCudaErrors(cudaMemcpy(h_odataGPU, d_odata, numElements * sizeof(TData), cudaMemcpyDeviceToHost));
    int flag = testCPU<TData>(h_odataGPU, h_idataCPU, numElements, packedElementSize);

    printf(flag ? "\tTEST OK\n" : "\tTEST FAILURE\n");

    checkCudaErrors(cudaFree(d_idata));
    checkCudaErrors(cudaFree(d_odata));
    free(h_odataGPU);
    free(h_idataCPU);

    sdkDeleteTimer(&hTimer);

    return !flag;
}

//@ requires argc >= 1 && argv != NULL && \pointer_length(argv) == argc;
//@ requires (\forall* int i; 0 <= i && i < argc; Perm(argv[i], 1\2));
//@ exits \exit_status == 0 || \exit_status == 1;
int main(int argc, char **argv)
{
    int nTotalFailures = 0;

    int            devID;
    cudaDeviceProp deviceProp;
    printf("[%s] - Starting...\n", argv[0]);

    // find first CUDA device
    devID = findCudaDevice(argc, (const char **)argv);

    // get number of SMs on this GPU
    checkCudaErrors(cudaGetDeviceProperties(&deviceProp, devID));
    printf("[%s] has %d MP(s) x %d (Cores/MP) = %d (Cores)\n",
           deviceProp.name,
           deviceProp.multiProcessorCount,
           _ConvertSMVer2Cores(deviceProp.major, deviceProp.minor),
           _ConvertSMVer2Cores(deviceProp.major, deviceProp.minor) * deviceProp.multiProcessorCount);

    // Anything that is less than 192 Cores will have a scaled down workload
    float scale_factor = max(
        (192.0f / (_ConvertSMVer2Cores(deviceProp.major, deviceProp.minor) * (float)deviceProp.multiProcessorCount)),
        1.0f);

    int MemorySize = (int)(MEM_SIZE / scale_factor) & 0xffffff00; // force multiple of 256 bytes

    printf("> Compute scaling value = %4.2f\n", scale_factor);
    printf("> Memory Size = %d\n", MemorySize);

    printf("Testing misaligned types...\n");
    printf("uint8...\n");
    nTotalFailures += runTest<uint8>(1, MemorySize);

    printf("Testing aligned types...\n");
    printf("I32...\n");
    nTotalFailures += runTest<I32>(4, MemorySize);

    printf("LA32...\n");
    nTotalFailures += runTest<LA32>(8, MemorySize);

    printf("\n[alignedTypes] -> Test Results: %d Failures\n", nTotalFailures);

    printf("Shutting down...\n");
    if (nTotalFailures != 0) {
        printf("Test failed!\n");
        exit(EXIT_FAILURE);
    }

    printf("Test passed\n");
    exit(EXIT_SUCCESS);
}
