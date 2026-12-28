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

//:: cases CudaSamplesScanKernels
//:: tool silicon
//:: verdict Pass

/* From NVIDIA/cuda-samples, cpp/2_Concepts_and_Techniques/scan/scan.cu, with VerCors
 * annotations. The kernels and their device functions, without the host code. Change:
 * the shared variable buf is an array of one element.
 *
 * Verified: memory safety and race freedom, for any number of blocks, and for the largest
 * arrays that a block scans (size == 1024 and arrayLength == 256). The device functions
 * have barriers, so VerCors verifies their bodies in the kernels.
 */

#include <cooperative_groups.h>
#include <cuda_runtime.h>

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
  context blockDim.x == 256;
  context_everywhere size == 1024;
  context_everywhere d_Dst != NULL && \pointer_length(d_Dst) == 256 * gridDim.x;
  context_everywhere d_Src != NULL && \pointer_length(d_Src) == 256 * gridDim.x;
  context Perm({:d_Dst[\gtid]:}, write) ** Perm({:d_Src[\gtid]:}, 1\2);
  requires Perm({:s_Data[threadIdx.x]:}, write) ** Perm({:s_Data[threadIdx.x + 256]:}, write);
@*/
__global__ void scanExclusiveShared(uint4 *d_Dst, uint4 *d_Src, uint size)
{
    // Handle to thread block group
    cg::thread_block cta = cg::this_thread_block();
    __shared__ uint  s_Data[2 * THREADBLOCK_SIZE];

    uint pos = blockIdx.x * blockDim.x + threadIdx.x;

    // Load data
    uint4 idata4 = d_Src[pos];

    // Calculate exclusive scan
    uint4 odata4 = scan4Exclusive(idata4, s_Data, size, cta);

    // Write back
    d_Dst[pos] = odata4;
}

// Exclusive scan of top elements of bottom-level scans (4 * THREADBLOCK_SIZE)
/*@
  extract_body
  kernel_dim 1;
  context blockDim.x == 256;
  context_everywhere arrayLength == 256 && N <= 256 * gridDim.x;
  context_everywhere d_Buf != NULL && \pointer_length(d_Buf) >= N;
  context_everywhere d_Dst != NULL && \pointer_length(d_Dst) >= 1024 * N;
  context_everywhere d_Src != NULL && \pointer_length(d_Src) >= 1024 * N;
  context \gtid < N ==> Perm({:d_Buf[\gtid]:}, write);
  context \gtid < N ==> Perm({:2:d_Dst[1023 + 1024 * threadIdx.x + 262144 * blockIdx.x]:}, 1\2);
  context \gtid < N ==> Perm({:3:d_Src[1023 + 1024 * threadIdx.x + 262144 * blockIdx.x]:}, 1\2);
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
  context blockDim.x == 256;
  context_everywhere d_Data != NULL && \pointer_length(d_Data) == 256 * gridDim.x;
  context_everywhere d_Buffer != NULL && \pointer_length(d_Buffer) == gridDim.x;
  context Perm({:d_Data[\gtid]:}, write);
  context threadIdx.x == 0 ==> Perm({:d_Buffer[blockIdx.x]:}, 1\2);
  requires threadIdx.x == 0 ==> Perm(buf[0], write);
@*/
__global__ void uniformUpdate(uint4 *d_Data, uint *d_Buffer)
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

    uint4 data4 = d_Data[pos];
    data4.x += buf[0];
    data4.y += buf[0];
    data4.z += buf[0];
    data4.w += buf[0];
    d_Data[pos] = data4;
}
