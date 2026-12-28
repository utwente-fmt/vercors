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

/*
 * Portions Copyright (c) 2009 Mike Giles, Oxford University.  All rights
 * reserved.
 * Portions Copyright (c) 2008 Frances Y. Kuo and Stephen Joe.  All rights
 * reserved.
 *
 * Sobol Quasi-random Number Generator example
 *
 * Based on CUDA code submitted by Mike Giles, Oxford University, United Kingdom
 * http://people.maths.ox.ac.uk/~gilesm/
 *
 * and C code developed by Stephen Joe, University of Waikato, New Zealand
 * and Frances Kuo, University of New South Wales, Australia
 * http://web.maths.unsw.edu.au/~fkuo/sobol/
 *
 * For theoretical background see:
 *
 * P. Bratley and B.L. Fox.
 * Implementing Sobol's quasirandom sequence generator
 * http://portal.acm.org/citation.cfm?id=42288
 * ACM Trans. on Math. Software, 14(1):88-100, 1988
 *
 * S. Joe and F. Kuo.
 * Remark on algorithm 659: implementing Sobol's quasirandom sequence generator.
 * http://portal.acm.org/citation.cfm?id=641879
 * ACM Trans. on Math. Software, 29(1):49-57, 2003
 *
 */

//:: cases CudaSamplesSobolQRNGKernel
//:: tool silicon
//:: verdict Pass

/* From NVIDIA/cuda-samples, cpp/5_Domain_Specific/SobolQRNG/sobol_gpu.cu, with VerCors
 * annotations. The kernel, without the host code. Change: mask = -(g & 1) relies on the wrap of
 * unsigned numbers, which VerCors does not model, so it is written as a condition.
 *
 * Verified: memory safety and race freedom, for 100000 vectors, 16 blocks per dimension, and any
 * number of dimensions.
 */

#include <cooperative_groups.h>
#include <cuda_runtime.h>

namespace cg = cooperative_groups;

#define n_directions 32

#define k_2powneg32 2.3283064E-10F

/*@
  extract_body
  kernel_dim 2;
  context blockDim.x == 64 && blockDim.y == 1 && gridDim.x == 16;
  context_everywhere n_vectors == 100000 && n_dimensions == gridDim.y;
  context_everywhere d_directions != NULL && \pointer_length(d_directions) == 32 * gridDim.y;
  context_everywhere d_output != NULL && \pointer_length(d_output) == 100000 * gridDim.y;
  context (\forall* int k; 0 <= k && k < 32 * gridDim.y; Perm({:d_directions[k]:}, read));
  // integers have no bound in VerCors, so that these fit in 32 bits is a condition
  requires (\forall int k; 0 <= k && k < 32 * gridDim.y; 0 <= {:d_directions[k]:} && d_directions[k] < 4294967296);
  context (\forall* int k; 0 <= k && k < 98 && threadIdx.x + 64 * blockIdx.x + 1024 * k < 100000; Perm({:d_output[threadIdx.x + 64 * blockIdx.x + 1024 * k + 100000 * blockIdx.y]:}, write));
  requires threadIdx.x < 32 ==> Perm({:v[threadIdx.x]:}, write);
@*/
__global__ void sobolGPU_kernel(unsigned n_vectors, unsigned n_dimensions, /*@unique<1>*/ unsigned *d_directions, /*@unique<2>*/ float *d_output)
{
    // Handle to thread block group
    cg::thread_block        cta = cg::this_thread_block();
    __shared__ unsigned int v[n_directions];

    // Offset into the correct dimension as specified by the
    // block y coordinate
    d_directions = d_directions + n_directions * blockIdx.y;
    d_output     = d_output + n_vectors * blockIdx.y;

    // Copy the direction numbers for this dimension into shared
    // memory - there are only 32 direction numbers so only the
    // first 32 (n_directions) threads need participate.
    if (threadIdx.x < n_directions) {
        v[threadIdx.x] = d_directions[threadIdx.x];
    }

    /*@
      requires threadIdx.x < 32 ==> Perm({:v[threadIdx.x]:}, write);
      requires threadIdx.x < 32 ==> 0 <= {:v[threadIdx.x]:} && v[threadIdx.x] < 4294967296;
      ensures (\forall* int k; 0 <= k && k < 32; Perm({:v[k]:}, 1\64));
      ensures (\forall int k; 0 <= k && k < 32; 0 <= {:v[k]:} && v[k] < 4294967296);
    @*/
    cg::sync(cta);

    // Set initial index (i.e. which vector this thread is
    // computing first) and stride (i.e. step to the next vector
    // for this thread)
    int i0     = threadIdx.x + blockIdx.x * blockDim.x;
    int stride = gridDim.x * blockDim.x;

    // Get the gray code of the index
    // c.f. Numerical Recipes in C, chapter 20
    // http://www.nrbook.com/a/bookcpdf/c20-2.pdf
    unsigned int g = i0 ^ (i0 >> 1);
    //@ assert 0 <= g && g < 4294967296;

    // Initialisation for first point x[i0]
    // In the Bratley and Fox paper this is equation (*), where
    // we are computing the value for x[n] without knowing the
    // value of x[n-1].
    unsigned int X = 0;
    unsigned int mask;

    /*@
      loop_invariant 0 <= k && k <= 10 && stride == 1024;
      loop_invariant 0 <= X && X < 4294967296 && 0 <= g && g < 4294967296;
      loop_invariant (\forall* int k; 0 <= k && k < 32; Perm({:v[k]:}, 1\64));
      loop_invariant (\forall int k; 0 <= k && k < 32; 0 <= {:v[k]:} && v[k] < 4294967296);
      decreases 10 - k;
    @*/
    for (unsigned int k = 0; k < __ffs(stride) - 1; k++) {
        // We want X ^= g_k * v[k], where g_k is one or zero.
        // We do this by setting a mask with all bits equal to
        // g_k. In reality we keep shifting g so that g_k is the
        // LSB of g. This way we avoid multiplication.
        mask = (g & 1) == 1 ? 0xFFFFFFFFU : 0U; // the sample has -(g & 1), see above
        X ^= mask & v[k];
        g = g >> 1;
    }

    if (i0 < n_vectors) {
        d_output[i0] = (float)X * k_2powneg32;
    }

    // Now do rest of points, using the stride
    // Here we want to generate x[i] from x[i-stride] where we
    // don't have any of the x in between, therefore we have to
    // revisit the equation (**), this is easiest with an example
    // so assume stride is 16.
    // From x[n] to x[n+16] there will be:
    //   8 changes in the first bit
    //   4 changes in the second bit
    //   2 changes in the third bit
    //   1 change in the fourth
    //   1 change in one of the remaining bits
    //
    // What this means is that in the equation:
    //   x[n+1] = x[n] ^ v[p]
    //   x[n+2] = x[n+1] ^ v[q] = x[n] ^ v[p] ^ v[q]
    //   ...
    // We will apply xor with v[1] eight times, v[2] four times,
    // v[3] twice, v[4] once and one other direction number once.
    // Since two xors cancel out, we can skip even applications
    // and just apply xor with v[4] (i.e. log2(16)) and with
    // the current applicable direction number.
    // Note that all these indices count from 1, so we need to
    // subtract 1 from them all to account for C arrays counting
    // from zero.
    unsigned int v_log2stridem1 = v[__ffs(stride) - 2];
    unsigned int v_stridemask   = stride - 1;
    //@ ghost int m = 0;

    /*@
      loop_invariant 0 <= m && i == i0 + 1024 * (m + 1) && stride == 1024 && v_stridemask == 1023;
      loop_invariant 0 <= X && X < 4294967296 && 0 <= v_log2stridem1 && v_log2stridem1 < 4294967296;
      loop_invariant (\forall* int k; 0 <= k && k < 32; Perm({:v[k]:}, 1\64));
      loop_invariant (\forall int k; 0 <= k && k < 32; 0 <= {:v[k]:} && v[k] < 4294967296);
      loop_invariant (\forall* int k; 0 <= k && k < 98 && i0 + 1024 * k < 100000; Perm({:d_output[i0 + 1024 * k]:}, write));
      decreases 102048 - i;
    @*/
    for (unsigned int i = i0 + stride; i < n_vectors; i += stride) {
        // x[i] = x[i-stride] ^ v[b] ^ v[c]
        //  where b is log2(stride) minus 1 for C array indexing
        //  where c is the index of the rightmost zero bit in i,
        //  not including the bottom log2(stride) bits, minus 1
        //  for C array indexing
        // In the Bratley and Fox paper this is equation (**)
        //@ assert perm(d_output[i0 + 1024 * (m + 1)]) == write;
        //@ assert 0 <= m + 1 && m + 1 < 98;
        //@ assert {:d_output[i0 + 1024 * (m + 1)]:} == d_output[i];
        X ^= v_log2stridem1 ^ v[__ffs(~((i - stride) | v_stridemask)) - 1];
        //@ assert perm(d_output[i]) == write;
        d_output[i] = (float)X * k_2powneg32;
        //@ ghost m = m + 1;
    }
}
