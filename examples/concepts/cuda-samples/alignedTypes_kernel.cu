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

//:: cases CudaSamplesAlignedTypesKernel
//:: tool silicon
//:: verdict Pass

/* From NVIDIA/cuda-samples, cpp/6_Performance/alignedTypes/alignedTypes.cu, with VerCors
 * annotations. The kernel is unchanged. The host code is replaced: the sample uses
 * one block of memory for elements of all types. Here, each type has its own memory.
 *
 * Verified: memory safety and race freedom, for any number of elements, and for two
 * of the twelve types of the sample.
 */

#include <cuda_runtime.h>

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
// Simple CUDA kernel.
// Copy is carried out on per-element basis,
// so it's not per-byte in case of padded structures.
////////////////////////////////////////////////////////////////////////////////
template <class TData>
/*@
  extract_body
  kernel_dim 1;
  context blockDim.x == 256 && gridDim.x == 64;
  context_everywhere d_odata != NULL && \pointer_length(d_odata) >= numElements;
  context_everywhere d_idata != NULL && \pointer_length(d_idata) >= numElements;
  context (\forall* int k; 0 <= k && k <= numElements / 16384 && \gtid + 16384 * k < numElements; Perm({:d_odata[\gtid + 16384 * k]:}, write));
  context (\forall* int k; 0 <= k && k <= numElements / 16384 && \gtid + 16384 * k < numElements; Perm({:d_idata[\gtid + 16384 * k]:}, 1\2));
@*/
__global__ void testKernel(TData *d_odata, TData *d_idata, int numElements)
{
    const int tid        = blockDim.x * blockIdx.x + threadIdx.x;
    const int numThreads = blockDim.x * gridDim.x;

    /*@
      loop_invariant \gtid <= pos && (pos - \gtid) % 16384 == 0;
      loop_invariant (\forall* int k; 0 <= k && k <= numElements / 16384 && \gtid + 16384 * k < numElements; Perm({:d_odata[\gtid + 16384 * k]:}, write));
      loop_invariant (\forall* int k; 0 <= k && k <= numElements / 16384 && \gtid + 16384 * k < numElements; Perm({:d_idata[\gtid + 16384 * k]:}, 1\2));
      decreases numElements + 16384 - pos;
    @*/
    for (int pos = tid; pos < numElements; pos += numThreads) {
        d_odata[pos] = d_idata[pos];
    }
}

template <class TData>
//@ requires numElements > 0 && cuda_assume_launch_succeeds() && cuda_assume_alloc_succeeds();
void runTest(int numElements)
{
    TData *d_idata;
    TData *d_odata;
    cudaMalloc(&d_idata, numElements * sizeof(TData));
    cudaMalloc(&d_odata, numElements * sizeof(TData));
    testKernel<TData><<<64, 256>>>(d_odata, d_idata, numElements);
    cudaFree(d_idata);
    cudaFree(d_odata);
}

//@ requires cuda_assume_launch_succeeds() && cuda_assume_alloc_succeeds();
int main()
{
    runTest<uint8>(1000000);
    runTest<RGBA32>(1000000);
    return 0;
}
