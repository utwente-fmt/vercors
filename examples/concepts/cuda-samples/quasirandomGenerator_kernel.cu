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

//:: cases CudaSamplesQuasirandomGeneratorKernel
//:: tool silicon
//:: verdict Pass

/* From NVIDIA/cuda-samples, cpp/5_Domain_Specific/quasirandomGenerator, with VerCors
 * annotations. The kernel that generates the numbers, without the host code and the
 * second kernel. Change: c_Table has one dimension instead of two, as VerCors does not
 * support constant memory with two dimensions.
 *
 * Verified: memory safety and race freedom, for the size of the sample.
 */

#include <cuda_runtime.h>

#define QRNG_DIMENSIONS 3
#define QRNG_RESOLUTION 31
#define INT_SCALE       (1.0f / (float)0x80000001U)

// Fast integer multiplication
#define MUL(a, b) __umul24(a, b)

////////////////////////////////////////////////////////////////////////////////
// Niederreiter quasirandom number generation kernel
////////////////////////////////////////////////////////////////////////////////
static __constant__ unsigned int c_Table[QRNG_DIMENSIONS * QRNG_RESOLUTION];

/*@
  extract_body
  kernel_dim 2;
  context blockDim.x == 128 && blockDim.y == 3 && gridDim.x == 128 && gridDim.y == 1;
  context_everywhere N == 1048576;
  // integers have no bound in VerCors, so the numbers have to fit in 32 bits
  context_everywhere 0 <= seed && seed + N < 4294967296;
  context_everywhere d_Output != NULL && \pointer_length(d_Output) == 3145728;
  context (\forall* int k; 0 <= k && k < 64 && 0 <= threadIdx.x + blockIdx.x * 128 + 16384 * k + 1048576 * threadIdx.y && threadIdx.x + blockIdx.x * 128 + 16384 * k + 1048576 * threadIdx.y < 3145728; Perm({:d_Output[threadIdx.x + blockIdx.x * 128 + 16384 * k + 1048576 * threadIdx.y]:}, write));
  context (\forall* int k; 0 <= k && k < 93; Perm({:c_Table[k]:}, 1\49152));
  context (\forall int k; 0 <= k && k < 93; 0 <= {:c_Table[k]:} && c_Table[k] < 4294967296);
@*/
static __global__ void quasirandomGeneratorKernel(float *d_Output, unsigned int seed, unsigned int N)
{
    unsigned int *dimBase = &c_Table[threadIdx.y * QRNG_RESOLUTION];
    unsigned int  tid     = MUL(blockDim.x, blockIdx.x) + threadIdx.x;
    unsigned int  threadN = MUL(blockDim.x, gridDim.x);

    /*@
      loop_invariant tid <= pos && (pos - tid) % 16384 == 0;
      loop_invariant (\forall* int k; 0 <= k && k < 64 && 0 <= threadIdx.x + blockIdx.x * 128 + 16384 * k + 1048576 * threadIdx.y && threadIdx.x + blockIdx.x * 128 + 16384 * k + 1048576 * threadIdx.y < 3145728; Perm({:d_Output[threadIdx.x + blockIdx.x * 128 + 16384 * k + 1048576 * threadIdx.y]:}, write));
      loop_invariant (\forall* int k; 0 <= k && k < 93; Perm({:c_Table[k]:}, 1\49152));
      loop_invariant (\forall int k; 0 <= k && k < 93; 0 <= {:c_Table[k]:} && c_Table[k] < 4294967296);
      decreases N + 16384 - pos;
    @*/
    for (unsigned int pos = tid; pos < N; pos += threadN) {
        unsigned int result = 0;
        unsigned int data   = seed + pos;

        /*@
          loop_invariant 0 <= bit && bit <= 31;
          loop_invariant 0 <= data && data < 4294967296 && 0 <= result && result < 4294967296;
          loop_invariant (\forall* int k; 0 <= k && k < 93; Perm({:c_Table[k]:}, 1\49152));
          loop_invariant (\forall int k; 0 <= k && k < 93; 0 <= {:c_Table[k]:} && c_Table[k] < 4294967296);
          decreases 31 - bit;
        @*/
        for (int bit = 0; bit < QRNG_RESOLUTION; bit++, data >>= 1)
            if (data & 1) {
                result ^= dimBase[bit];
            }

        d_Output[MUL(threadIdx.y, N) + pos] = (float)(result + 1) * INT_SCALE;
    }
}
