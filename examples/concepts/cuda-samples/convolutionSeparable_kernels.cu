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

//:: cases CudaSamplesConvolutionSeparableKernels
//:: tool silicon
//:: verdict Pass

/* From NVIDIA/cuda-samples, cpp/2_Concepts_and_Techniques/convolutionSeparable, with VerCors
 * annotations. The two kernels, without the host code. Change: the kernels of the sample first
 * add an offset to the pointers d_Src and d_Dst. For the first blocks, that gives a pointer to
 * before the start of the array, which C++ does not allow. Here, the offset is added to the
 * index instead.
 *
 * Verified: memory safety and race freedom, for the size of the sample (3072 x 3072).
 */

#include <cooperative_groups.h>
#include <cuda_runtime.h>

namespace cg = cooperative_groups;

#define KERNEL_RADIUS 8
#define KERNEL_LENGTH (2 * KERNEL_RADIUS + 1)

__constant__ float c_Kernel[KERNEL_LENGTH];

#define ROWS_BLOCKDIM_X   16
#define ROWS_BLOCKDIM_Y   4
#define ROWS_RESULT_STEPS 8
#define ROWS_HALO_STEPS   1

/*@
  extract_body
  kernel_dim 2;
  context blockDim.x == 16 && blockDim.y == 4 && gridDim.x == 24 && gridDim.y == 768;
  context_everywhere imageW == 3072 && imageH == 3072 && pitch == 3072;
  context_everywhere d_Dst != NULL && \pointer_length(d_Dst) == 9437184;
  context_everywhere d_Src != NULL && \pointer_length(d_Src) == 9437184;
  context (\forall* int k; 0 <= k && k < 9437184; Perm({:d_Src[k]:}, read));
  context (\forall* int k; 0 <= k && k < 17; Perm({:c_Kernel[k]:}, read));
  context (\forall* int j; 0 <= j && j < 8; Perm({:d_Dst[threadIdx.x + 16 * j + 128 * blockIdx.x + 3072 * threadIdx.y + 12288 * blockIdx.y]:}, write));
  requires (\forall* int k; 0 <= k && k < 10; Perm({:s_Data[threadIdx.y][threadIdx.x + 16 * k]:}, write));
@*/
__global__ void convolutionRowsKernel(/*@unique<1>*/ float *d_Dst, /*@unique<2>*/ float *d_Src, int imageW, int imageH, int pitch)
{
    // Handle to thread block group
    cg::thread_block cta = cg::this_thread_block();
    __shared__ float s_Data[ROWS_BLOCKDIM_Y][(ROWS_RESULT_STEPS + 2 * ROWS_HALO_STEPS) * ROWS_BLOCKDIM_X];

    // Offset to the left halo edge
    const int baseX = (blockIdx.x * ROWS_RESULT_STEPS - ROWS_HALO_STEPS) * ROWS_BLOCKDIM_X + threadIdx.x;
    const int baseY = blockIdx.y * ROWS_BLOCKDIM_Y + threadIdx.y;

    const int base = baseY * pitch + baseX;
    //@ assert base == baseY * 3072 + baseX;

// Load main data
#pragma unroll

    /*@
      loop_invariant 1 <= i && i <= 9;
      loop_invariant (\forall* int k; 0 <= k && k < 9437184; Perm({:d_Src[k]:}, read));
      loop_invariant (\forall* int k; 0 <= k && k < 10; Perm({:s_Data[threadIdx.y][threadIdx.x + 16 * k]:}, write));
      decreases 9 - i;
    @*/
    for (int i = ROWS_HALO_STEPS; i < ROWS_HALO_STEPS + ROWS_RESULT_STEPS; i++) {
        s_Data[threadIdx.y][threadIdx.x + i * ROWS_BLOCKDIM_X] = d_Src[base + i * ROWS_BLOCKDIM_X];
    }

// Load left halo
#pragma unroll

    /*@
      loop_invariant 0 <= i && i <= 1;
      loop_invariant (\forall* int k; 0 <= k && k < 9437184; Perm({:d_Src[k]:}, read));
      loop_invariant (\forall* int k; 0 <= k && k < 10; Perm({:s_Data[threadIdx.y][threadIdx.x + 16 * k]:}, write));
      decreases 1 - i;
    @*/
    for (int i = 0; i < ROWS_HALO_STEPS; i++) {
        s_Data[threadIdx.y][threadIdx.x + i * ROWS_BLOCKDIM_X] =
            (baseX >= -i * ROWS_BLOCKDIM_X) ? d_Src[base + i * ROWS_BLOCKDIM_X] : 0;
    }

// Load right halo
#pragma unroll

    /*@
      loop_invariant 9 <= i && i <= 10;
      loop_invariant (\forall* int k; 0 <= k && k < 9437184; Perm({:d_Src[k]:}, read));
      loop_invariant (\forall* int k; 0 <= k && k < 10; Perm({:s_Data[threadIdx.y][threadIdx.x + 16 * k]:}, write));
      decreases 10 - i;
    @*/
    for (int i = ROWS_HALO_STEPS + ROWS_RESULT_STEPS; i < ROWS_HALO_STEPS + ROWS_RESULT_STEPS + ROWS_HALO_STEPS; i++) {
        s_Data[threadIdx.y][threadIdx.x + i * ROWS_BLOCKDIM_X] =
            (imageW - baseX > i * ROWS_BLOCKDIM_X) ? d_Src[base + i * ROWS_BLOCKDIM_X] : 0;
    }

    // Compute and store results
    /*@
      requires (\forall* int k; 0 <= k && k < 10; Perm({:s_Data[threadIdx.y][threadIdx.x + 16 * k]:}, write));
      ensures (\forall* int k; 0 <= k && k < 160; Perm({:s_Data[threadIdx.y][k]:}, 1\16));
    @*/
    cg::sync(cta);
#pragma unroll

    /*@
      loop_invariant 1 <= i && i <= 9;
      loop_invariant (\forall* int k; 0 <= k && k < 17; Perm({:c_Kernel[k]:}, read));
      loop_invariant (\forall* int k; 0 <= k && k < 160; Perm({:s_Data[threadIdx.y][k]:}, 1\16));
      loop_invariant (\forall* int j; 0 <= j && j < 8; Perm({:d_Dst[threadIdx.x + 16 * j + 128 * blockIdx.x + 3072 * threadIdx.y + 12288 * blockIdx.y]:}, write));
      decreases 9 - i;
    @*/
    for (int i = ROWS_HALO_STEPS; i < ROWS_HALO_STEPS + ROWS_RESULT_STEPS; i++) {
        float sum = 0;

#pragma unroll

        /*@
          loop_invariant -8 <= j && j <= 9;
          loop_invariant (\forall* int k; 0 <= k && k < 17; Perm({:c_Kernel[k]:}, read));
          loop_invariant (\forall* int k; 0 <= k && k < 160; Perm({:s_Data[threadIdx.y][k]:}, 1\16));
          decreases 9 - j;
        @*/
        for (int j = -KERNEL_RADIUS; j <= KERNEL_RADIUS; j++) {
            sum += c_Kernel[KERNEL_RADIUS - j] * s_Data[threadIdx.y][threadIdx.x + i * ROWS_BLOCKDIM_X + j];
        }

        d_Dst[base + i * ROWS_BLOCKDIM_X] = sum;
    }
}

#define COLUMNS_BLOCKDIM_X   16
#define COLUMNS_BLOCKDIM_Y   8
#define COLUMNS_RESULT_STEPS 8
#define COLUMNS_HALO_STEPS   1

/*@
  extract_body
  kernel_dim 2;
  context blockDim.x == 16 && blockDim.y == 8 && gridDim.x == 192 && gridDim.y == 48;
  context_everywhere imageW == 3072 && imageH == 3072 && pitch == 3072;
  context_everywhere d_Dst != NULL && \pointer_length(d_Dst) == 9437184;
  context_everywhere d_Src != NULL && \pointer_length(d_Src) == 9437184;
  context (\forall* int k; 0 <= k && k < 9437184; Perm({:d_Src[k]:}, read));
  context (\forall* int k; 0 <= k && k < 17; Perm({:c_Kernel[k]:}, read));
  context (\forall* int j; 0 <= j && j < 8; Perm({:d_Dst[threadIdx.x + 16 * blockIdx.x + 3072 * threadIdx.y + 24576 * j + 196608 * blockIdx.y]:}, write));
  requires (\forall* int k; 0 <= k && k < 10; Perm({:s_Data[threadIdx.x][threadIdx.y + 8 * k]:}, write));
@*/
__global__ void convolutionColumnsKernel(/*@unique<1>*/ float *d_Dst, /*@unique<2>*/ float *d_Src, int imageW, int imageH, int pitch)
{
    // Handle to thread block group
    cg::thread_block cta = cg::this_thread_block();
    __shared__ float s_Data[COLUMNS_BLOCKDIM_X]
                           [(COLUMNS_RESULT_STEPS + 2 * COLUMNS_HALO_STEPS) * COLUMNS_BLOCKDIM_Y + 1];

    // Offset to the upper halo edge
    const int baseX = blockIdx.x * COLUMNS_BLOCKDIM_X + threadIdx.x;
    const int baseY = (blockIdx.y * COLUMNS_RESULT_STEPS - COLUMNS_HALO_STEPS) * COLUMNS_BLOCKDIM_Y + threadIdx.y;
    const int base = baseY * pitch + baseX;
    //@ assert base == baseY * 3072 + baseX;

// Main data
#pragma unroll

    /*@
      loop_invariant 1 <= i && i <= 9;
      loop_invariant (\forall* int k; 0 <= k && k < 9437184; Perm({:d_Src[k]:}, read));
      loop_invariant (\forall* int k; 0 <= k && k < 10; Perm({:s_Data[threadIdx.x][threadIdx.y + 8 * k]:}, write));
      decreases 9 - i;
    @*/
    for (int i = COLUMNS_HALO_STEPS; i < COLUMNS_HALO_STEPS + COLUMNS_RESULT_STEPS; i++) {
        s_Data[threadIdx.x][threadIdx.y + i * COLUMNS_BLOCKDIM_Y] = d_Src[base + i * COLUMNS_BLOCKDIM_Y * pitch];
    }

// Upper halo
#pragma unroll

    /*@
      loop_invariant 0 <= i && i <= 1;
      loop_invariant (\forall* int k; 0 <= k && k < 9437184; Perm({:d_Src[k]:}, read));
      loop_invariant (\forall* int k; 0 <= k && k < 10; Perm({:s_Data[threadIdx.x][threadIdx.y + 8 * k]:}, write));
      decreases 1 - i;
    @*/
    for (int i = 0; i < COLUMNS_HALO_STEPS; i++) {
        s_Data[threadIdx.x][threadIdx.y + i * COLUMNS_BLOCKDIM_Y] =
            (baseY >= -i * COLUMNS_BLOCKDIM_Y) ? d_Src[base + i * COLUMNS_BLOCKDIM_Y * pitch] : 0;
    }

// Lower halo
#pragma unroll

    /*@
      loop_invariant 9 <= i && i <= 10;
      loop_invariant (\forall* int k; 0 <= k && k < 9437184; Perm({:d_Src[k]:}, read));
      loop_invariant (\forall* int k; 0 <= k && k < 10; Perm({:s_Data[threadIdx.x][threadIdx.y + 8 * k]:}, write));
      decreases 10 - i;
    @*/
    for (int i = COLUMNS_HALO_STEPS + COLUMNS_RESULT_STEPS;
         i < COLUMNS_HALO_STEPS + COLUMNS_RESULT_STEPS + COLUMNS_HALO_STEPS;
         i++) {
        s_Data[threadIdx.x][threadIdx.y + i * COLUMNS_BLOCKDIM_Y] =
            (imageH - baseY > i * COLUMNS_BLOCKDIM_Y) ? d_Src[base + i * COLUMNS_BLOCKDIM_Y * pitch] : 0;
    }

    // Compute and store results
    /*@
      requires (\forall* int k; 0 <= k && k < 10; Perm({:s_Data[threadIdx.x][threadIdx.y + 8 * k]:}, write));
      ensures (\forall* int k; 0 <= k && k < 80; Perm({:s_Data[threadIdx.x][k]:}, 1\8));
    @*/
    cg::sync(cta);
#pragma unroll

    /*@
      loop_invariant 1 <= i && i <= 9;
      loop_invariant (\forall* int k; 0 <= k && k < 17; Perm({:c_Kernel[k]:}, read));
      loop_invariant (\forall* int k; 0 <= k && k < 80; Perm({:s_Data[threadIdx.x][k]:}, 1\8));
      loop_invariant (\forall* int j; 0 <= j && j < 8; Perm({:d_Dst[threadIdx.x + 16 * blockIdx.x + 3072 * threadIdx.y + 24576 * j + 196608 * blockIdx.y]:}, write));
      decreases 9 - i;
    @*/
    for (int i = COLUMNS_HALO_STEPS; i < COLUMNS_HALO_STEPS + COLUMNS_RESULT_STEPS; i++) {
        float sum = 0;
#pragma unroll

        /*@
          loop_invariant -8 <= j && j <= 9;
          loop_invariant (\forall* int k; 0 <= k && k < 17; Perm({:c_Kernel[k]:}, read));
          loop_invariant (\forall* int k; 0 <= k && k < 80; Perm({:s_Data[threadIdx.x][k]:}, 1\8));
          decreases 9 - j;
        @*/
        for (int j = -KERNEL_RADIUS; j <= KERNEL_RADIUS; j++) {
            sum += c_Kernel[KERNEL_RADIUS - j] * s_Data[threadIdx.x][threadIdx.y + i * COLUMNS_BLOCKDIM_Y + j];
        }

        d_Dst[base + i * COLUMNS_BLOCKDIM_Y * pitch] = sum;
    }
}
