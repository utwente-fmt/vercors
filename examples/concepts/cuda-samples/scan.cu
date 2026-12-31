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

//:: cases CudaSamplesScan
//:: tool silicon
//:: verdict Pass
// vercors-only: nvcc needs helper_cuda.h from cuda-samples/Common

/* From NVIDIA/cuda-samples, cpp/2_Concepts_and_Techniques/scan, with VerCors annotations: the whole program.
 *
 * The main program, the interface functions and the kernels in one file, for one length of the
 * short arrays (1024) and one of the large arrays (262144). The sample also runs smaller lengths
 * of both.
 *
 * Changes:
 * - MIN_SHORT_ARRAY_SIZE and MIN_LARGE_ARRAY_SIZE are equal to the maximum, so each loop over the
 *   lengths does one step.
 * - The kernels have arrays of uint instead of uint4, because VerCors does not support the casts
 *   from uint * to uint4 * at the launch. They read and write four elements. The kernels with
 *   uint4 are verified in scan_kernels.cu.
 * - The shared variable buf is an array of one element.
 * - The reference on the CPU uses an index instead of moving its pointers.
 * - The program stops when malloc fails, which the sample does not check.
 *
 * Verified: memory safety and race freedom of the kernels, the host and the reference on the CPU.
 * The computed sums are not specified.
 *
 * Use --no-infer-heap-context-into-frame and --no-dead-code-check and --opaque-bitwise-operators, which save time.
 */

#include <assert.h>
#include <cooperative_groups.h>
#include <cuda_runtime.h>
#include <helper_cuda.h>
#include <helper_functions.h>
#include <stdio.h>
#include <stdlib.h>

namespace cg = cooperative_groups;

typedef unsigned int uint;

// All three kernels run 512 threads per workgroup
// Must be a power of two
#define THREADBLOCK_SIZE 256

////////////////////////////////////////////////////////////////////////////////
// Basic scan codelets
////////////////////////////////////////////////////////////////////////////////
// Naive inclusive scan: O(N * log2(N)) operations
// Allocate 2 * 'size' local memory, initialize the first half
// with 'size' zeros avoiding if(pos >= offset) condition evaluation
// and saving instructions
inline __device__ uint scan1Inclusive(uint idata, volatile uint *s_Data, uint size, cg::thread_block cta)
{
    uint pos    = 2 * threadIdx.x - (threadIdx.x & (size - 1));
    //@ assert pos == threadIdx.x;
    s_Data[pos] = 0;
    pos += size;
    s_Data[pos] = idata;

    // all threads read their own element, and that of the thread offset before them
    /*@
      loop_invariant offset == 1 || offset == 2 || offset == 4 || offset == 8 || offset == 16 || offset == 32 || offset == 64 || offset == 128 || offset == 256;
      loop_invariant Perm(s_Data[threadIdx.x + 256], write) ** Perm(s_Data[threadIdx.x], write);
      decreases 256 - offset;
    @*/
    for (uint offset = 1; offset < size; offset <<= 1) {
        /*@
          requires Perm({:s_Data[threadIdx.x + 256]:}, write);
          requires threadIdx.x >= 256 - offset ==> Perm({:s_Data[threadIdx.x]:}, 1\2);
          ensures Perm({:s_Data[threadIdx.x + 256]:}, threadIdx.x < 256 - offset ? 1\2 : 1\1);
          ensures Perm({:s_Data[threadIdx.x + 256 - offset]:}, 1\2);
        @*/
        cg::sync(cta);
        uint t = s_Data[pos] + s_Data[pos - offset];
        /*@
          requires Perm({:s_Data[threadIdx.x + 256]:}, threadIdx.x < 256 - offset ? 1\2 : 1\1);
          requires Perm({:s_Data[threadIdx.x + 256 - offset]:}, 1\2);
          ensures Perm({:s_Data[threadIdx.x + 256]:}, write);
          ensures threadIdx.x >= 256 - offset ==> Perm({:s_Data[threadIdx.x]:}, 1\2);
        @*/
        cg::sync(cta);
        s_Data[pos] = t;
    }

    return s_Data[pos];
}

inline __device__ uint scan1Exclusive(uint idata, volatile uint *s_Data, uint size, cg::thread_block cta)
{
    return scan1Inclusive(idata, s_Data, size, cta) - idata;
}

inline __device__ uint4 scan4Inclusive(uint4 idata4, volatile uint *s_Data, uint size, cg::thread_block cta)
{
    // Level-0 inclusive scan
    idata4.y += idata4.x;
    idata4.z += idata4.y;
    idata4.w += idata4.z;

    // Level-1 exclusive scan
    uint oval = scan1Exclusive(idata4.w, s_Data, size / 4, cta);

    idata4.x += oval;
    idata4.y += oval;
    idata4.z += oval;
    idata4.w += oval;

    return idata4;
}

// Exclusive vector scan: the array to be scanned is stored
// in local thread memory scope as uint4
inline __device__ uint4 scan4Exclusive(uint4 idata4, volatile uint *s_Data, uint size, cg::thread_block cta)
{
    uint4 odata4 = scan4Inclusive(idata4, s_Data, size, cta);
    odata4.x -= idata4.x;
    odata4.y -= idata4.y;
    odata4.z -= idata4.z;
    odata4.w -= idata4.w;
    return odata4;
}

////////////////////////////////////////////////////////////////////////////////
// Scan kernels
////////////////////////////////////////////////////////////////////////////////
/*@
  extract_body
  kernel_dim 1;
  context blockDim.x == 256 && gridDim.x == 6656;
  context_everywhere size == 1024;
  context_everywhere d_Dst != NULL && \pointer_length(d_Dst) == 6815744;
  context_everywhere d_Src != NULL && \pointer_length(d_Src) == 6815744;
  context (\forall* int q; 0 <= q && q < 4; Perm({:d_Dst[4 * \gtid + q]:}, write));
  context (\forall* int q; 0 <= q && q < 4; Perm({:d_Src[4 * \gtid + q]:}, 1\2));
  requires Perm({:s_Data[threadIdx.x]:}, write) ** Perm({:s_Data[threadIdx.x + 256]:}, write);
@*/
__global__ void scanExclusiveShared(/*@unique<2>*/ uint *d_Dst, /*@unique<3>*/ uint *d_Src, uint size)
{
    // Handle to thread block group
    cg::thread_block cta = cg::this_thread_block();
    __shared__ uint  s_Data[2 * THREADBLOCK_SIZE];

    uint pos = blockIdx.x * blockDim.x + threadIdx.x;

    // Load data
    uint4 idata4 = make_uint4(d_Src[4 * pos], d_Src[4 * pos + 1], d_Src[4 * pos + 2], d_Src[4 * pos + 3]);

    // Calculate exclusive scan
    uint4 odata4 = scan4Exclusive(idata4, s_Data, size, cta);

    // Write back
    d_Dst[4 * pos] = odata4.x;
    d_Dst[4 * pos + 1] = odata4.y;
    d_Dst[4 * pos + 2] = odata4.z;
    d_Dst[4 * pos + 3] = odata4.w;
}

// Exclusive scan of top elements of bottom-level scans (4 * THREADBLOCK_SIZE)
/*@
  extract_body
  kernel_dim 1;
  context blockDim.x == 256 && gridDim.x == 26;
  context_everywhere arrayLength == 256 && N == 6656;
  context_everywhere d_Buf != NULL && \pointer_length(d_Buf) == 65536;
  context_everywhere d_Dst != NULL && \pointer_length(d_Dst) == 6815744;
  context_everywhere d_Src != NULL && \pointer_length(d_Src) == 6815744;
  context Perm({:d_Buf[\gtid]:}, write);
  context Perm({:d_Dst[1023 + 1024 * threadIdx.x + 262144 * blockIdx.x]:}, 1\2);
  context Perm({:d_Src[1023 + 1024 * threadIdx.x + 262144 * blockIdx.x]:}, 1\2);
  requires Perm({:s_Data[threadIdx.x]:}, write) ** Perm({:s_Data[threadIdx.x + 256]:}, write);
@*/
__global__ void scanExclusiveShared2(/*@unique<1>*/ uint *d_Buf, /*@unique<2>*/ uint *d_Dst, /*@unique<3>*/ uint *d_Src, uint N, uint arrayLength)
{
    // Handle to thread block group
    cg::thread_block cta = cg::this_thread_block();
    __shared__ uint  s_Data[2 * THREADBLOCK_SIZE];

    // Skip loads and stores for inactive threads of last threadblock (pos >= N)
    uint pos = blockIdx.x * blockDim.x + threadIdx.x;

    // Load top elements
    // Convert results of bottom-level scan back to inclusive
    uint idata = 0;

    if (pos < N)
        idata = d_Dst[(4 * THREADBLOCK_SIZE) - 1 + (4 * THREADBLOCK_SIZE) * pos]
              + d_Src[(4 * THREADBLOCK_SIZE) - 1 + (4 * THREADBLOCK_SIZE) * pos];

    // Compute
    uint odata = scan1Exclusive(idata, s_Data, arrayLength, cta);

    // Avoid out-of-bound access
    if (pos < N) {
        d_Buf[pos] = odata;
    }
}

// Final step of large-array scan: combine basic inclusive scan with exclusive
// scan of top elements of input arrays
/*@
  extract_body
  kernel_dim 1;
  context blockDim.x == 256 && gridDim.x == 6656;
  context_everywhere d_Data != NULL && \pointer_length(d_Data) == 6815744;
  context_everywhere d_Buffer != NULL && \pointer_length(d_Buffer) == 65536;
  context (\forall* int q; 0 <= q && q < 4; Perm({:d_Data[4 * \gtid + q]:}, write));
  context threadIdx.x == 0 ==> Perm({:d_Buffer[blockIdx.x]:}, 1\2);
  requires threadIdx.x == 0 ==> Perm(buf[0], write);
@*/
__global__ void uniformUpdate(/*@unique<2>*/ uint *d_Data, /*@unique<1>*/ uint *d_Buffer)
{
    // Handle to thread block group
    cg::thread_block cta = cg::this_thread_block();
    __shared__ uint  buf[1];
    uint             pos = blockIdx.x * blockDim.x + threadIdx.x;

    if (threadIdx.x == 0) {
        buf[0] = d_Buffer[blockIdx.x];
    }

    /*@
      requires threadIdx.x == 0 ==> Perm(buf[0], write);
      ensures Perm(buf[0], 1\256);
    @*/
    cg::sync(cta);

    uint4 data4 = make_uint4(d_Data[4 * pos], d_Data[4 * pos + 1], d_Data[4 * pos + 2], d_Data[4 * pos + 3]);
    data4.x += buf[0];
    data4.y += buf[0];
    data4.z += buf[0];
    data4.w += buf[0];
    d_Data[4 * pos] = data4.x;
    d_Data[4 * pos + 1] = data4.y;
    d_Data[4 * pos + 2] = data4.z;
    d_Data[4 * pos + 3] = data4.w;
}

////////////////////////////////////////////////////////////////////////////////
// Interface function
////////////////////////////////////////////////////////////////////////////////
// Derived as 32768 (max power-of-two gridDim.x) * 4 * THREADBLOCK_SIZE
// Due to scanExclusiveShared<<<>>>() 1D block addressing
#define MAX_BATCH_ELEMENTS (64 * 1048576)
#define MIN_SHORT_ARRAY_SIZE (4 * THREADBLOCK_SIZE)
#define MAX_SHORT_ARRAY_SIZE (4 * THREADBLOCK_SIZE)
#define MIN_LARGE_ARRAY_SIZE (4 * THREADBLOCK_SIZE * THREADBLOCK_SIZE)
#define MAX_LARGE_ARRAY_SIZE (4 * THREADBLOCK_SIZE * THREADBLOCK_SIZE)

// Internal exclusive scan buffer
/*@unique<1>*/ uint *d_Buf;

/*@
  context Perm(d_Buf, write);
  ensures d_Buf != NULL && \pointer_length(d_Buf) == 65536 && \pointer_block_offset(d_Buf) == 0 && \pointer_block_length(d_Buf) == 65536;
  ensures (\forall* int k; 0 <= k && k < 65536; Perm({:d_Buf[k]:}, write));
@*/
//@ exits \exit_status == 1;
void initScan(void)
{
    checkCudaErrors(cudaMalloc((void **)&d_Buf, (MAX_BATCH_ELEMENTS / (4 * THREADBLOCK_SIZE)) * sizeof(uint)));
}

/*@
  context Perm(d_Buf, write);
  requires d_Buf != NULL && \pointer_length(d_Buf) == 65536 && \pointer_block_offset(d_Buf) == 0 && \pointer_block_length(d_Buf) == 65536;
  requires (\forall* int k; 0 <= k && k < 65536; Perm({:d_Buf[k]:}, write));
@*/
//@ exits \exit_status == 1;
void closeScan(void) 
{
    /*@ device @*/ /*@unique<1>*/ uint *d_Buffer = d_Buf;
    checkCudaErrors(cudaFree(d_Buffer));
}

/*@
  context Perm(log2L, write);
  requires L == 1 || L == 2 || L == 4 || L == 8 || L == 16 || L == 32 || L == 64 || L == 128 || L == 256 || L == 512 || L == 1024 || L == 2048 || L == 4096 || L == 8192 || L == 16384 || L == 32768 || L == 65536 || L == 131072 || L == 262144;
  ensures \result == 1;
@*/
uint factorRadix2(uint &log2L, uint L)
{
    if (!L) {
        log2L = 0;
        return 0;
    }
    else {
        /*@
          loop_invariant Perm(log2L, write);
          loop_invariant L == 1 || L == 2 || L == 4 || L == 8 || L == 16 || L == 32 || L == 64 || L == 128 || L == 256 || L == 512 || L == 1024 || L == 2048 || L == 4096 || L == 8192 || L == 16384 || L == 32768 || L == 65536 || L == 131072 || L == 262144;
        @*/
        for (log2L = 0; (L & 1) == 0; L >>= 1, log2L++)
            ;

        return L;
    }
}

//@ requires divisor > 0;
//@ ensures \result == ((dividend % divisor) == 0 ? dividend / divisor : dividend / divisor + 1);
uint iDivUp(uint dividend, uint divisor)
{
    return ((dividend % divisor) == 0) ? (dividend / divisor) : (dividend / divisor + 1);
}

/*@
  context arrayLength == 1024 && batchSize == 6656;
  context d_Dst != NULL && \pointer_length(d_Dst) == 6815744;
  context (\forall* int k; 0 <= k && k < 6815744; Perm({:d_Dst[k]:}, write));
  context d_Src != NULL && \pointer_length(d_Src) == 6815744;
  context (\forall* int k; 0 <= k && k < 6815744; Perm({:d_Src[k]:}, 1\2));
@*/
//@ exits \exit_status == 1;
size_t scanExclusiveShort(/*@ device @*/ /*@unique<2>*/ uint *d_Dst, /*@ device @*/ /*@unique<3>*/ uint *d_Src, uint batchSize, uint arrayLength)
{
    // Check power-of-two factorization
    uint log2L;
    uint factorizationRemainder = factorRadix2(log2L, arrayLength);
    assert(factorizationRemainder == 1);

    // Check supported size range
    assert((arrayLength >= MIN_SHORT_ARRAY_SIZE) && (arrayLength <= MAX_SHORT_ARRAY_SIZE));

    // Check total batch size limit
    assert((batchSize * arrayLength) <= MAX_BATCH_ELEMENTS);

    // Check all threadblocks to be fully packed with data
    assert((batchSize * arrayLength) % (4 * THREADBLOCK_SIZE) == 0);

    scanExclusiveShared<<<(batchSize * arrayLength) / (4 * THREADBLOCK_SIZE), THREADBLOCK_SIZE>>>(
        d_Dst, d_Src, arrayLength);
    getLastCudaError("scanExclusiveShared() execution FAILED\n");

    return THREADBLOCK_SIZE;
}

/*@
  context arrayLength == 262144 && batchSize == 26;
  context d_Dst != NULL && \pointer_length(d_Dst) == 6815744;
  context (\forall* int k; 0 <= k && k < 6815744; Perm({:d_Dst[k]:}, write));
  context d_Src != NULL && \pointer_length(d_Src) == 6815744;
  context (\forall* int k; 0 <= k && k < 6815744; Perm({:d_Src[k]:}, 1\2));
  context Perm(d_Buf, 1\2);
  context d_Buf != NULL && \pointer_length(d_Buf) == 65536;
  context (\forall* int k; 0 <= k && k < 65536; Perm({:d_Buf[k]:}, write));
@*/
//@ exits \exit_status == 1;
size_t scanExclusiveLarge(/*@ device @*/ /*@unique<2>*/ uint *d_Dst, /*@ device @*/ /*@unique<3>*/ uint *d_Src, uint batchSize, uint arrayLength)
{
    // Check power-of-two factorization
    uint log2L;
    uint factorizationRemainder = factorRadix2(log2L, arrayLength);
    assert(factorizationRemainder == 1);

    // Check supported size range
    assert((arrayLength >= MIN_LARGE_ARRAY_SIZE) && (arrayLength <= MAX_LARGE_ARRAY_SIZE));

    // Check total batch size limit
    assert((batchSize * arrayLength) <= MAX_BATCH_ELEMENTS);

    scanExclusiveShared<<<(batchSize * arrayLength) / (4 * THREADBLOCK_SIZE), THREADBLOCK_SIZE>>>(
        d_Dst, d_Src, 4 * THREADBLOCK_SIZE);
    getLastCudaError("scanExclusiveShared() execution FAILED\n");

    // Not all threadblocks need to be packed with input data:
    // inactive threads of highest threadblock just don't do global reads and
    // writes
    /*@ device @*/ /*@unique<1>*/ uint *d_Buffer = d_Buf;
    const uint blockCount2 = iDivUp((batchSize * arrayLength) / (4 * THREADBLOCK_SIZE), THREADBLOCK_SIZE);
    scanExclusiveShared2<<<blockCount2, THREADBLOCK_SIZE>>>(d_Buffer,
                                                            d_Dst,
                                                            d_Src,
                                                            (batchSize * arrayLength) / (4 * THREADBLOCK_SIZE),
                                                            arrayLength / (4 * THREADBLOCK_SIZE));
    getLastCudaError("scanExclusiveShared2() execution FAILED\n");

    uniformUpdate<<<(batchSize * arrayLength) / (4 * THREADBLOCK_SIZE), THREADBLOCK_SIZE>>>(d_Dst,
                                                                                            d_Buffer);
    getLastCudaError("uniformUpdate() execution FAILED\n");

    return THREADBLOCK_SIZE;
}

// Reference CPU scan
/*@
  context ((arrayLength == 1024 && batchSize == 6656) || (arrayLength == 262144 && batchSize == 26));
  context dst != NULL && \pointer_length(dst) == 6815744;
  context src != NULL && \pointer_length(src) == 6815744;
  context (\forall* int k; 0 <= k && k < 6815744; Perm({:dst[k]:}, write));
  context (\forall* int k; 0 <= k && k < 6815744; Perm({:src[k]:}, 1\2));
@*/
void scanExclusiveHost(/*@unique<5>*/ uint *dst, /*@unique<4>*/ uint *src, uint batchSize, uint arrayLength)
{
    /*@
      loop_invariant 0 <= i && i <= batchSize;
      loop_invariant (\forall* int k; 0 <= k && k < 6815744; Perm({:dst[k]:}, write));
      loop_invariant (\forall* int k; 0 <= k && k < 6815744; Perm({:src[k]:}, 1\2));
    @*/
    for (uint i = 0; i < batchSize; i++) {
        dst[i * arrayLength] = 0;

        /*@
          loop_invariant 1 <= j && j <= arrayLength;
          loop_invariant (\forall* int k; 0 <= k && k < 6815744; Perm({:dst[k]:}, write));
          loop_invariant (\forall* int k; 0 <= k && k < 6815744; Perm({:src[k]:}, 1\2));
        @*/
        for (uint j = 1; j < arrayLength; j++)
            dst[i * arrayLength + j] = src[i * arrayLength + j - 1] + dst[i * arrayLength + j - 1];
    }
}

//@ context Perm(d_Buf, write);
//@ requires argc >= 1 && argv != NULL && \pointer_length(argv) == argc;
//@ requires (\forall* int i; 0 <= i && i < argc; Perm(argv[i], 1\2));
//@ exits \exit_status == 0 || \exit_status == 1;
int main(int argc, char **argv)
{
    const uint N = 13 * 1048576 / 2;

    printf("%s Starting...\n\n", argv[0]);

    // Use command-line specified CUDA device, otherwise use device with highest
    // Gflops/s
    findCudaDevice(argc, (const char **)argv);

    /*@unique<3>*/ uint *d_Input;
    /*@unique<2>*/ uint *d_Output;
    /*@unique<4>*/ uint *h_Input;
    /*@unique<5>*/ uint *h_OutputCPU;
    /*@unique<6>*/ uint *h_OutputGPU;
    StopWatchInterface *hTimer = NULL;

    printf("Allocating and initializing host arrays...\n");
    sdkCreateTimer(&hTimer);
    h_Input     = (/*@unique<4>*/ uint *)malloc(N * sizeof(uint));
    h_OutputCPU = (/*@unique<5>*/ uint *)malloc(N * sizeof(uint));
    h_OutputGPU = (/*@unique<6>*/ uint *)malloc(N * sizeof(uint));
    // Added: the sample does not check this
    if (h_Input == NULL || h_OutputCPU == NULL || h_OutputGPU == NULL) {
        exit(EXIT_FAILURE);
    }
    srand(2009);

    /*@
      loop_invariant 0 <= i && i <= 6815744;
      loop_invariant h_Input != NULL && \pointer_length(h_Input) == 6815744;
      loop_invariant (\forall* int k; 0 <= k && k < 6815744; Perm({:h_Input[k]:}, write));
    @*/
    for (uint i = 0; i < N; i++) {
        h_Input[i] = rand();
    }

    printf("Allocating and initializing CUDA arrays...\n");
    checkCudaErrors(cudaMalloc((void **)&d_Input, N * sizeof(uint)));
    checkCudaErrors(cudaMalloc((void **)&d_Output, N * sizeof(uint)));
    checkCudaErrors(cudaMemcpy(d_Input, h_Input, N * sizeof(uint), cudaMemcpyHostToDevice));

    printf("Initializing CUDA-C scan...\n\n");
    initScan();

    int       globalFlag = 1;
    size_t    szWorkgroup;
    const int iCycles = 100;
    printf("*** Running GPU scan for short arrays (%d identical iterations)...\n\n", iCycles);

    /*@
      loop_invariant arrayLength == 1024 || arrayLength == 2048;
      loop_invariant d_Input != NULL && \pointer_length(d_Input) == 6815744;
      loop_invariant (\forall* int k; 0 <= k && k < 6815744; Perm({:d_Input[k]:}, write));
      loop_invariant d_Output != NULL && \pointer_length(d_Output) == 6815744;
      loop_invariant (\forall* int k; 0 <= k && k < 6815744; Perm({:d_Output[k]:}, write));
      loop_invariant h_Input != NULL && \pointer_length(h_Input) == 6815744;
      loop_invariant (\forall* int k; 0 <= k && k < 6815744; Perm({:h_Input[k]:}, write));
      loop_invariant h_OutputCPU != NULL && \pointer_length(h_OutputCPU) == 6815744;
      loop_invariant (\forall* int k; 0 <= k && k < 6815744; Perm({:h_OutputCPU[k]:}, write));
      loop_invariant h_OutputGPU != NULL && \pointer_length(h_OutputGPU) == 6815744;
      loop_invariant (\forall* int k; 0 <= k && k < 6815744; Perm({:h_OutputGPU[k]:}, write));
      loop_invariant Perm(d_Buf, write);
      loop_invariant d_Buf != NULL && \pointer_block_offset(d_Buf) == 0 && \pointer_block_length(d_Buf) == 65536 && \pointer_length(d_Buf) == 65536;
      loop_invariant (\forall* int k; 0 <= k && k < 65536; Perm({:d_Buf[k]:}, write));
    @*/
    for (uint arrayLength = MIN_SHORT_ARRAY_SIZE; arrayLength <= MAX_SHORT_ARRAY_SIZE; arrayLength <<= 1) {
        printf("Running scan for %u elements (%u arrays)...\n", arrayLength, N / arrayLength);
        checkCudaErrors(cudaDeviceSynchronize());
        sdkResetTimer(&hTimer);
        sdkStartTimer(&hTimer);

        /*@
          loop_invariant 0 <= i && i <= 100;
          loop_invariant d_Input != NULL && \pointer_length(d_Input) == 6815744;
          loop_invariant (\forall* int k; 0 <= k && k < 6815744; Perm({:d_Input[k]:}, write));
          loop_invariant d_Output != NULL && \pointer_length(d_Output) == 6815744;
          loop_invariant (\forall* int k; 0 <= k && k < 6815744; Perm({:d_Output[k]:}, write));
          loop_invariant Perm(d_Buf, write);
          loop_invariant d_Buf != NULL && \pointer_block_offset(d_Buf) == 0 && \pointer_block_length(d_Buf) == 65536 && \pointer_length(d_Buf) == 65536;
          loop_invariant (\forall* int k; 0 <= k && k < 65536; Perm({:d_Buf[k]:}, write));
        @*/
        for (int i = 0; i < iCycles; i++) {
            szWorkgroup = scanExclusiveShort(d_Output, d_Input, N / arrayLength, arrayLength);
        }

        checkCudaErrors(cudaDeviceSynchronize());
        sdkStopTimer(&hTimer);
        double timerValue = 1.0e-3 * sdkGetTimerValue(&hTimer) / iCycles;

        printf("Validating the results...\n");
        printf("...reading back GPU results\n");
        checkCudaErrors(cudaMemcpy(h_OutputGPU, d_Output, N * sizeof(uint), cudaMemcpyDeviceToHost));

        printf(" ...scanExclusiveHost()\n");
        scanExclusiveHost(h_OutputCPU, h_Input, N / arrayLength, arrayLength);

        // Compare GPU results with CPU results and accumulate error for this test
        printf(" ...comparing the results\n");
        int localFlag = 1;

        /*@
          loop_invariant 0 <= i && i <= 6815744;
          loop_invariant h_OutputCPU != NULL && \pointer_length(h_OutputCPU) == 6815744;
          loop_invariant (\forall* int k; 0 <= k && k < 6815744; Perm({:h_OutputCPU[k]:}, write));
          loop_invariant h_OutputGPU != NULL && \pointer_length(h_OutputGPU) == 6815744;
          loop_invariant (\forall* int k; 0 <= k && k < 6815744; Perm({:h_OutputGPU[k]:}, write));
        @*/
        for (uint i = 0; i < N; i++) {
            if (h_OutputCPU[i] != h_OutputGPU[i]) {
                localFlag = 0;
                break;
            }
        }

        // Log message on individual test result, then accumulate to global flag
        printf(" ...Results %s\n\n", (localFlag == 1) ? "Match" : "DON'T Match !!!");
        globalFlag = globalFlag && localFlag;

        // Data log
        if (arrayLength == MAX_SHORT_ARRAY_SIZE) {
            printf("\n");
            printf("scan, Throughput = %.4f MElements/s, Time = %.5f s, Size = %u "
                   "Elements, NumDevsUsed = %u, Workgroup = %u\n",
                   (1.0e-6 * (double)arrayLength / timerValue),
                   timerValue,
                   (unsigned int)arrayLength,
                   1,
                   (unsigned int)szWorkgroup);
            printf("\n");
        }
    }

    printf("***Running GPU scan for large arrays (%u identical iterations)...\n\n", iCycles);

    /*@
      loop_invariant arrayLength == 262144 || arrayLength == 524288;
      loop_invariant d_Input != NULL && \pointer_length(d_Input) == 6815744;
      loop_invariant (\forall* int k; 0 <= k && k < 6815744; Perm({:d_Input[k]:}, write));
      loop_invariant d_Output != NULL && \pointer_length(d_Output) == 6815744;
      loop_invariant (\forall* int k; 0 <= k && k < 6815744; Perm({:d_Output[k]:}, write));
      loop_invariant h_Input != NULL && \pointer_length(h_Input) == 6815744;
      loop_invariant (\forall* int k; 0 <= k && k < 6815744; Perm({:h_Input[k]:}, write));
      loop_invariant h_OutputCPU != NULL && \pointer_length(h_OutputCPU) == 6815744;
      loop_invariant (\forall* int k; 0 <= k && k < 6815744; Perm({:h_OutputCPU[k]:}, write));
      loop_invariant h_OutputGPU != NULL && \pointer_length(h_OutputGPU) == 6815744;
      loop_invariant (\forall* int k; 0 <= k && k < 6815744; Perm({:h_OutputGPU[k]:}, write));
      loop_invariant Perm(d_Buf, write);
      loop_invariant d_Buf != NULL && \pointer_block_offset(d_Buf) == 0 && \pointer_block_length(d_Buf) == 65536 && \pointer_length(d_Buf) == 65536;
      loop_invariant (\forall* int k; 0 <= k && k < 65536; Perm({:d_Buf[k]:}, write));
    @*/
    for (uint arrayLength = MIN_LARGE_ARRAY_SIZE; arrayLength <= MAX_LARGE_ARRAY_SIZE; arrayLength <<= 1) {
        printf("Running scan for %u elements (%u arrays)...\n", arrayLength, N / arrayLength);
        checkCudaErrors(cudaDeviceSynchronize());
        sdkResetTimer(&hTimer);
        sdkStartTimer(&hTimer);

        /*@
          loop_invariant 0 <= i && i <= 100;
          loop_invariant d_Input != NULL && \pointer_length(d_Input) == 6815744;
          loop_invariant (\forall* int k; 0 <= k && k < 6815744; Perm({:d_Input[k]:}, write));
          loop_invariant d_Output != NULL && \pointer_length(d_Output) == 6815744;
          loop_invariant (\forall* int k; 0 <= k && k < 6815744; Perm({:d_Output[k]:}, write));
          loop_invariant Perm(d_Buf, write);
          loop_invariant d_Buf != NULL && \pointer_block_offset(d_Buf) == 0 && \pointer_block_length(d_Buf) == 65536 && \pointer_length(d_Buf) == 65536;
          loop_invariant (\forall* int k; 0 <= k && k < 65536; Perm({:d_Buf[k]:}, write));
        @*/
        for (int i = 0; i < iCycles; i++) {
            szWorkgroup = scanExclusiveLarge(d_Output, d_Input, N / arrayLength, arrayLength);
        }

        checkCudaErrors(cudaDeviceSynchronize());
        sdkStopTimer(&hTimer);
        double timerValue = 1.0e-3 * sdkGetTimerValue(&hTimer) / iCycles;

        printf("Validating the results...\n");
        printf("...reading back GPU results\n");
        checkCudaErrors(cudaMemcpy(h_OutputGPU, d_Output, N * sizeof(uint), cudaMemcpyDeviceToHost));

        printf("...scanExclusiveHost()\n");
        scanExclusiveHost(h_OutputCPU, h_Input, N / arrayLength, arrayLength);

        // Compare GPU results with CPU results and accumulate error for this test
        printf(" ...comparing the results\n");
        int localFlag = 1;

        /*@
          loop_invariant 0 <= i && i <= 6815744;
          loop_invariant h_OutputCPU != NULL && \pointer_length(h_OutputCPU) == 6815744;
          loop_invariant (\forall* int k; 0 <= k && k < 6815744; Perm({:h_OutputCPU[k]:}, write));
          loop_invariant h_OutputGPU != NULL && \pointer_length(h_OutputGPU) == 6815744;
          loop_invariant (\forall* int k; 0 <= k && k < 6815744; Perm({:h_OutputGPU[k]:}, write));
        @*/
        for (uint i = 0; i < N; i++) {
            if (h_OutputCPU[i] != h_OutputGPU[i]) {
                localFlag = 0;
                break;
            }
        }

        // Log message on individual test result, then accumulate to global flag
        printf(" ...Results %s\n\n", (localFlag == 1) ? "Match" : "DON'T Match !!!");
        globalFlag = globalFlag && localFlag;

        // Data log
        if (arrayLength == MAX_LARGE_ARRAY_SIZE) {
            printf("\n");
            printf("scan, Throughput = %.4f MElements/s, Time = %.5f s, Size = %u "
                   "Elements, NumDevsUsed = %u, Workgroup = %u\n",
                   (1.0e-6 * (double)arrayLength / timerValue),
                   timerValue,
                   (unsigned int)arrayLength,
                   1,
                   (unsigned int)szWorkgroup);
            printf("\n");
        }
    }

    printf("Shutting down...\n");
    closeScan();
    checkCudaErrors(cudaFree(d_Output));
    checkCudaErrors(cudaFree(d_Input));

    sdkDeleteTimer(&hTimer);

    // pass or fail (cumulative... all tests in the loop)
    exit(globalFlag ? EXIT_SUCCESS : EXIT_FAILURE);
}
