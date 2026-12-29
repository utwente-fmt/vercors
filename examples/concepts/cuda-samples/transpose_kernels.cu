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

//:: cases CudaSamplesTransposeKernels
//:: tool silicon
//:: verdict Pass

/* From NVIDIA/cuda-samples, cpp/6_Performance/transpose/transpose.cu, with VerCors
 * annotations. The kernels, without transposeDiagonal (see transpose_diagonal.cu) and the host (see
 * transpose.cu). The code of
 * the kernels is unchanged.
 *
 * Verified, for the default size of 1024 x 1024: memory safety and race freedom of
 * seven kernels, and that copy and transposeNaive give the right result.
 */

#include <cooperative_groups.h>
#include <cuda_runtime.h>

namespace cg = cooperative_groups;

#define TILE_DIM   32
#define BLOCK_ROWS 16

// -------------------------------------------------------
// Copies
// width and height must be integral multiples of TILE_DIM
// -------------------------------------------------------

/*@
  extract_body
  kernel_dim 2;
  context blockDim.x == 32 && blockDim.y == 16 && gridDim.x == 32 && gridDim.y == 32;
  context_everywhere width == 1024 && height == 1024;
  context_everywhere odata != NULL && \pointer_length(odata) == 1048576;
  context_everywhere idata != NULL && \pointer_length(idata) == 1048576;
  context Perm({:idata[blockIdx.x * 32 + threadIdx.x + 1024 * (blockIdx.y * 32 + threadIdx.y)]:}, 1\2);
  context Perm({:idata[blockIdx.x * 32 + threadIdx.x + 1024 * (blockIdx.y * 32 + threadIdx.y + 16)]:}, 1\2);
  context Perm({:2:odata[blockIdx.x * 32 + threadIdx.x + 1024 * (blockIdx.y * 32 + threadIdx.y)]:}, write);
  context Perm({:2:odata[blockIdx.x * 32 + threadIdx.x + 1024 * (blockIdx.y * 32 + threadIdx.y + 16)]:}, write);
  ensures {:2:odata[blockIdx.x * 32 + threadIdx.x + 1024 * (blockIdx.y * 32 + threadIdx.y)]:} == idata[blockIdx.x * 32 + threadIdx.x + 1024 * (blockIdx.y * 32 + threadIdx.y)];
  ensures {:2:odata[blockIdx.x * 32 + threadIdx.x + 1024 * (blockIdx.y * 32 + threadIdx.y + 16)]:} == idata[blockIdx.x * 32 + threadIdx.x + 1024 * (blockIdx.y * 32 + threadIdx.y + 16)];
@*/
__global__ void copy(/*@unique<1>*/ float *odata, /*@unique<2>*/ float *idata, int width, int height)
{
    int xIndex = blockIdx.x * TILE_DIM + threadIdx.x;
    int yIndex = blockIdx.y * TILE_DIM + threadIdx.y;

    int index = xIndex + width * yIndex;
    //@ assert index == xIndex + 1024 * yIndex;

    /*@
      loop_invariant i == 0 || i == 16 || i == 32;
      loop_invariant Perm(idata[blockIdx.x * 32 + threadIdx.x + 1024 * (blockIdx.y * 32 + threadIdx.y)], 1\2);
      loop_invariant Perm(idata[blockIdx.x * 32 + threadIdx.x + 1024 * (blockIdx.y * 32 + threadIdx.y + 16)], 1\2);
      loop_invariant Perm(odata[blockIdx.x * 32 + threadIdx.x + 1024 * (blockIdx.y * 32 + threadIdx.y)], write);
      loop_invariant Perm(odata[blockIdx.x * 32 + threadIdx.x + 1024 * (blockIdx.y * 32 + threadIdx.y + 16)], write);
      loop_invariant i > 0 ==> odata[blockIdx.x * 32 + threadIdx.x + 1024 * (blockIdx.y * 32 + threadIdx.y)] == idata[blockIdx.x * 32 + threadIdx.x + 1024 * (blockIdx.y * 32 + threadIdx.y)];
      loop_invariant i > 16 ==> odata[blockIdx.x * 32 + threadIdx.x + 1024 * (blockIdx.y * 32 + threadIdx.y + 16)] == idata[blockIdx.x * 32 + threadIdx.x + 1024 * (blockIdx.y * 32 + threadIdx.y + 16)];
      decreases 32 - i;
    @*/
    for (int i = 0; i < TILE_DIM; i += BLOCK_ROWS) {
        //@ ghost if (i == 0) { assert i * width == 0 && i * height == 0; } else { assert i == 16 && i * width == 16384 && i * height == 16384; }
        odata[index + i * width] = idata[index + i * width];
    }
}

/*@
  extract_body
  kernel_dim 2;
  context blockDim.x == 32 && blockDim.y == 16 && gridDim.x == 32 && gridDim.y == 32;
  context_everywhere width == 1024 && height == 1024;
  context_everywhere odata != NULL && \pointer_length(odata) == 1048576;
  context_everywhere idata != NULL && \pointer_length(idata) == 1048576;
  context Perm({:idata[blockIdx.x * 32 + threadIdx.x + 1024 * (blockIdx.y * 32 + threadIdx.y)]:}, 1\2);
  context Perm({:idata[blockIdx.x * 32 + threadIdx.x + 1024 * (blockIdx.y * 32 + threadIdx.y + 16)]:}, 1\2);
  context Perm({:2:odata[blockIdx.x * 32 + threadIdx.x + 1024 * (blockIdx.y * 32 + threadIdx.y)]:}, write);
  context Perm({:2:odata[blockIdx.x * 32 + threadIdx.x + 1024 * (blockIdx.y * 32 + threadIdx.y + 16)]:}, write);
  requires Perm({:tile[threadIdx.y][threadIdx.x]:}, write);
  requires Perm({:tile[threadIdx.y + 16][threadIdx.x]:}, write);
@*/
__global__ void copySharedMem(/*@unique<1>*/ float *odata, /*@unique<2>*/ float *idata, int width, int height)
{
    // Handle to thread block group
    cg::thread_block cta = cg::this_thread_block();
    __shared__ float tile[TILE_DIM][TILE_DIM];

    int xIndex = blockIdx.x * TILE_DIM + threadIdx.x;
    int yIndex = blockIdx.y * TILE_DIM + threadIdx.y;

    int index = xIndex + width * yIndex;
    //@ assert index == xIndex + 1024 * yIndex;

    /*@
      loop_invariant i == 0 || i == 16 || i == 32;
      loop_invariant Perm(idata[blockIdx.x * 32 + threadIdx.x + 1024 * (blockIdx.y * 32 + threadIdx.y)], 1\2);
      loop_invariant Perm(idata[blockIdx.x * 32 + threadIdx.x + 1024 * (blockIdx.y * 32 + threadIdx.y + 16)], 1\2);
      loop_invariant Perm(tile[threadIdx.y][threadIdx.x], write);
      loop_invariant Perm(tile[threadIdx.y + 16][threadIdx.x], write);
      decreases 32 - i;
    @*/
    for (int i = 0; i < TILE_DIM; i += BLOCK_ROWS) {
        //@ ghost if (i == 0) { assert i * width == 0 && i * height == 0; } else { assert i == 16 && i * width == 16384 && i * height == 16384; }
        if (xIndex < width && yIndex < height) {
            tile[threadIdx.y + i][threadIdx.x] = idata[index + i * width];
            tile[threadIdx.y + i][threadIdx.x] = idata[index + i * width];
        }
    }

    /*@
      requires Perm({:tile[threadIdx.y][threadIdx.x]:}, write);
      requires Perm({:tile[threadIdx.y + 16][threadIdx.x]:}, write);
      ensures Perm({:tile[threadIdx.y][threadIdx.x]:}, write);
      ensures Perm({:tile[threadIdx.y + 16][threadIdx.x]:}, write);
    @*/
    cg::sync(cta);

    /*@
      loop_invariant i == 0 || i == 16 || i == 32;
      loop_invariant Perm(odata[blockIdx.x * 32 + threadIdx.x + 1024 * (blockIdx.y * 32 + threadIdx.y)], write);
      loop_invariant Perm(odata[blockIdx.x * 32 + threadIdx.x + 1024 * (blockIdx.y * 32 + threadIdx.y + 16)], write);
      loop_invariant Perm(tile[threadIdx.y][threadIdx.x], write);
      loop_invariant Perm(tile[threadIdx.y + 16][threadIdx.x], write);
      decreases 32 - i;
    @*/
    for (int i = 0; i < TILE_DIM; i += BLOCK_ROWS) {
        //@ ghost if (i == 0) { assert i * width == 0 && i * height == 0; } else { assert i == 16 && i * width == 16384 && i * height == 16384; }
        if (xIndex < height && yIndex < width) {
            odata[index + i * width] = tile[threadIdx.y + i][threadIdx.x];
            odata[index + i * width] = tile[threadIdx.y + i][threadIdx.x];
        }
    }
}

// -------------------------------------------------------
// Transposes
// width and height must be integral multiples of TILE_DIM
// -------------------------------------------------------

/*@
  extract_body
  kernel_dim 2;
  context blockDim.x == 32 && blockDim.y == 16 && gridDim.x == 32 && gridDim.y == 32;
  context_everywhere width == 1024 && height == 1024;
  context_everywhere odata != NULL && \pointer_length(odata) == 1048576;
  context_everywhere idata != NULL && \pointer_length(idata) == 1048576;
  context Perm({:idata[blockIdx.x * 32 + threadIdx.x + 1024 * (blockIdx.y * 32 + threadIdx.y)]:}, 1\2);
  context Perm({:idata[blockIdx.x * 32 + threadIdx.x + 1024 * (blockIdx.y * 32 + threadIdx.y + 16)]:}, 1\2);
  context Perm({:2:odata[blockIdx.y * 32 + threadIdx.y + 1024 * (blockIdx.x * 32 + threadIdx.x)]:}, write);
  context Perm({:2:odata[blockIdx.y * 32 + threadIdx.y + 16 + 1024 * (blockIdx.x * 32 + threadIdx.x)]:}, write);
  ensures {:2:odata[blockIdx.y * 32 + threadIdx.y + 1024 * (blockIdx.x * 32 + threadIdx.x)]:} == idata[blockIdx.x * 32 + threadIdx.x + 1024 * (blockIdx.y * 32 + threadIdx.y)];
  ensures {:2:odata[blockIdx.y * 32 + threadIdx.y + 16 + 1024 * (blockIdx.x * 32 + threadIdx.x)]:} == idata[blockIdx.x * 32 + threadIdx.x + 1024 * (blockIdx.y * 32 + threadIdx.y + 16)];
@*/
__global__ void transposeNaive(/*@unique<1>*/ float *odata, /*@unique<2>*/ float *idata, int width, int height)
{
    int xIndex = blockIdx.x * TILE_DIM + threadIdx.x;
    int yIndex = blockIdx.y * TILE_DIM + threadIdx.y;

    int index_in  = xIndex + width * yIndex;
    //@ assert index_in == xIndex + 1024 * yIndex;
    int index_out = yIndex + height * xIndex;
    //@ assert index_out == yIndex + 1024 * xIndex;

    /*@
      loop_invariant i == 0 || i == 16 || i == 32;
      loop_invariant Perm(idata[blockIdx.x * 32 + threadIdx.x + 1024 * (blockIdx.y * 32 + threadIdx.y)], 1\2);
      loop_invariant Perm(idata[blockIdx.x * 32 + threadIdx.x + 1024 * (blockIdx.y * 32 + threadIdx.y + 16)], 1\2);
      loop_invariant Perm(odata[blockIdx.y * 32 + threadIdx.y + 1024 * (blockIdx.x * 32 + threadIdx.x)], write);
      loop_invariant Perm(odata[blockIdx.y * 32 + threadIdx.y + 16 + 1024 * (blockIdx.x * 32 + threadIdx.x)], write);
      loop_invariant i > 0 ==> odata[blockIdx.y * 32 + threadIdx.y + 1024 * (blockIdx.x * 32 + threadIdx.x)] == idata[blockIdx.x * 32 + threadIdx.x + 1024 * (blockIdx.y * 32 + threadIdx.y)];
      loop_invariant i > 16 ==> odata[blockIdx.y * 32 + threadIdx.y + 16 + 1024 * (blockIdx.x * 32 + threadIdx.x)] == idata[blockIdx.x * 32 + threadIdx.x + 1024 * (blockIdx.y * 32 + threadIdx.y + 16)];
      decreases 32 - i;
    @*/
    for (int i = 0; i < TILE_DIM; i += BLOCK_ROWS) {
        //@ ghost if (i == 0) { assert i * width == 0 && i * height == 0; } else { assert i == 16 && i * width == 16384 && i * height == 16384; }
        odata[index_out + i] = idata[index_in + i * width];
    }
}

// coalesced transpose (with bank conflicts)

/*@
  extract_body
  kernel_dim 2;
  context blockDim.x == 32 && blockDim.y == 16 && gridDim.x == 32 && gridDim.y == 32;
  context_everywhere width == 1024 && height == 1024;
  context_everywhere odata != NULL && \pointer_length(odata) == 1048576;
  context_everywhere idata != NULL && \pointer_length(idata) == 1048576;
  context Perm({:idata[blockIdx.x * 32 + threadIdx.x + 1024 * (blockIdx.y * 32 + threadIdx.y)]:}, 1\2);
  context Perm({:idata[blockIdx.x * 32 + threadIdx.x + 1024 * (blockIdx.y * 32 + threadIdx.y + 16)]:}, 1\2);
  context Perm({:2:odata[blockIdx.y * 32 + threadIdx.x + 1024 * (blockIdx.x * 32 + threadIdx.y)]:}, write);
  context Perm({:2:odata[blockIdx.y * 32 + threadIdx.x + 1024 * (blockIdx.x * 32 + threadIdx.y + 16)]:}, write);
  requires Perm({:tile[threadIdx.y][threadIdx.x]:}, write);
  requires Perm({:tile[threadIdx.y + 16][threadIdx.x]:}, write);
@*/
__global__ void transposeCoalesced(/*@unique<1>*/ float *odata, /*@unique<2>*/ float *idata, int width, int height)
{
    // Handle to thread block group
    cg::thread_block cta = cg::this_thread_block();
    __shared__ float tile[TILE_DIM][TILE_DIM];

    int xIndex   = blockIdx.x * TILE_DIM + threadIdx.x;
    int yIndex   = blockIdx.y * TILE_DIM + threadIdx.y;
    int index_in = xIndex + (yIndex)*width;
    //@ assert index_in == xIndex + 1024 * yIndex;

    xIndex        = blockIdx.y * TILE_DIM + threadIdx.x;
    yIndex        = blockIdx.x * TILE_DIM + threadIdx.y;
    int index_out = xIndex + (yIndex)*height;
    //@ assert index_out == xIndex + 1024 * yIndex;

    /*@
      loop_invariant i == 0 || i == 16 || i == 32;
      loop_invariant Perm(idata[blockIdx.x * 32 + threadIdx.x + 1024 * (blockIdx.y * 32 + threadIdx.y)], 1\2);
      loop_invariant Perm(idata[blockIdx.x * 32 + threadIdx.x + 1024 * (blockIdx.y * 32 + threadIdx.y + 16)], 1\2);
      loop_invariant Perm(tile[threadIdx.y][threadIdx.x], write);
      loop_invariant Perm(tile[threadIdx.y + 16][threadIdx.x], write);
      decreases 32 - i;
    @*/
    for (int i = 0; i < TILE_DIM; i += BLOCK_ROWS) {
        //@ ghost if (i == 0) { assert i * width == 0 && i * height == 0; } else { assert i == 16 && i * width == 16384 && i * height == 16384; }
        tile[threadIdx.y + i][threadIdx.x] = idata[index_in + i * width];
    }

    /*@
      requires Perm({:tile[threadIdx.y][threadIdx.x]:}, write);
      requires Perm({:tile[threadIdx.y + 16][threadIdx.x]:}, write);
      ensures Perm({:tile[threadIdx.x][threadIdx.y]:}, write);
      ensures Perm({:tile[threadIdx.x][threadIdx.y + 16]:}, write);
    @*/
    cg::sync(cta);

    /*@
      loop_invariant i == 0 || i == 16 || i == 32;
      loop_invariant Perm(odata[blockIdx.y * 32 + threadIdx.x + 1024 * (blockIdx.x * 32 + threadIdx.y)], write);
      loop_invariant Perm(odata[blockIdx.y * 32 + threadIdx.x + 1024 * (blockIdx.x * 32 + threadIdx.y + 16)], write);
      loop_invariant Perm(tile[threadIdx.x][threadIdx.y], write);
      loop_invariant Perm(tile[threadIdx.x][threadIdx.y + 16], write);
      decreases 32 - i;
    @*/
    for (int i = 0; i < TILE_DIM; i += BLOCK_ROWS) {
        //@ ghost if (i == 0) { assert i * width == 0 && i * height == 0; } else { assert i == 16 && i * width == 16384 && i * height == 16384; }
        odata[index_out + i * height] = tile[threadIdx.x][threadIdx.y + i];
    }
}

// Coalesced transpose with no bank conflicts

/*@
  extract_body
  kernel_dim 2;
  context blockDim.x == 32 && blockDim.y == 16 && gridDim.x == 32 && gridDim.y == 32;
  context_everywhere width == 1024 && height == 1024;
  context_everywhere odata != NULL && \pointer_length(odata) == 1048576;
  context_everywhere idata != NULL && \pointer_length(idata) == 1048576;
  context Perm({:idata[blockIdx.x * 32 + threadIdx.x + 1024 * (blockIdx.y * 32 + threadIdx.y)]:}, 1\2);
  context Perm({:idata[blockIdx.x * 32 + threadIdx.x + 1024 * (blockIdx.y * 32 + threadIdx.y + 16)]:}, 1\2);
  context Perm({:2:odata[blockIdx.y * 32 + threadIdx.x + 1024 * (blockIdx.x * 32 + threadIdx.y)]:}, write);
  context Perm({:2:odata[blockIdx.y * 32 + threadIdx.x + 1024 * (blockIdx.x * 32 + threadIdx.y + 16)]:}, write);
  requires Perm({:tile[threadIdx.y][threadIdx.x]:}, write);
  requires Perm({:tile[threadIdx.y + 16][threadIdx.x]:}, write);
@*/
__global__ void transposeNoBankConflicts(/*@unique<1>*/ float *odata, /*@unique<2>*/ float *idata, int width, int height)
{
    // Handle to thread block group
    cg::thread_block cta = cg::this_thread_block();
    __shared__ float tile[TILE_DIM][TILE_DIM + 1];

    int xIndex   = blockIdx.x * TILE_DIM + threadIdx.x;
    int yIndex   = blockIdx.y * TILE_DIM + threadIdx.y;
    int index_in = xIndex + (yIndex)*width;
    //@ assert index_in == xIndex + 1024 * yIndex;

    xIndex        = blockIdx.y * TILE_DIM + threadIdx.x;
    yIndex        = blockIdx.x * TILE_DIM + threadIdx.y;
    int index_out = xIndex + (yIndex)*height;
    //@ assert index_out == xIndex + 1024 * yIndex;

    /*@
      loop_invariant i == 0 || i == 16 || i == 32;
      loop_invariant Perm(idata[blockIdx.x * 32 + threadIdx.x + 1024 * (blockIdx.y * 32 + threadIdx.y)], 1\2);
      loop_invariant Perm(idata[blockIdx.x * 32 + threadIdx.x + 1024 * (blockIdx.y * 32 + threadIdx.y + 16)], 1\2);
      loop_invariant Perm(tile[threadIdx.y][threadIdx.x], write);
      loop_invariant Perm(tile[threadIdx.y + 16][threadIdx.x], write);
      decreases 32 - i;
    @*/
    for (int i = 0; i < TILE_DIM; i += BLOCK_ROWS) {
        //@ ghost if (i == 0) { assert i * width == 0 && i * height == 0; } else { assert i == 16 && i * width == 16384 && i * height == 16384; }
        tile[threadIdx.y + i][threadIdx.x] = idata[index_in + i * width];
    }

    /*@
      requires Perm({:tile[threadIdx.y][threadIdx.x]:}, write);
      requires Perm({:tile[threadIdx.y + 16][threadIdx.x]:}, write);
      ensures Perm({:tile[threadIdx.x][threadIdx.y]:}, write);
      ensures Perm({:tile[threadIdx.x][threadIdx.y + 16]:}, write);
    @*/
    cg::sync(cta);

    /*@
      loop_invariant i == 0 || i == 16 || i == 32;
      loop_invariant Perm(odata[blockIdx.y * 32 + threadIdx.x + 1024 * (blockIdx.x * 32 + threadIdx.y)], write);
      loop_invariant Perm(odata[blockIdx.y * 32 + threadIdx.x + 1024 * (blockIdx.x * 32 + threadIdx.y + 16)], write);
      loop_invariant Perm(tile[threadIdx.x][threadIdx.y], write);
      loop_invariant Perm(tile[threadIdx.x][threadIdx.y + 16], write);
      decreases 32 - i;
    @*/
    for (int i = 0; i < TILE_DIM; i += BLOCK_ROWS) {
        //@ ghost if (i == 0) { assert i * width == 0 && i * height == 0; } else { assert i == 16 && i * width == 16384 && i * height == 16384; }
        odata[index_out + i * height] = tile[threadIdx.x][threadIdx.y + i];
    }
}

// --------------------------------------------------------------------
// Partial transposes
// NB: the coarse- and fine-grained routines only perform part of a
//     transpose and will fail the test against the reference solution
//
//     They are used to assess performance characteristics of different
//     components of a full transpose
// --------------------------------------------------------------------

/*@
  extract_body
  kernel_dim 2;
  context blockDim.x == 32 && blockDim.y == 16 && gridDim.x == 32 && gridDim.y == 32;
  context_everywhere width == 1024 && height == 1024;
  context_everywhere odata != NULL && \pointer_length(odata) == 1048576;
  context_everywhere idata != NULL && \pointer_length(idata) == 1048576;
  context Perm({:idata[blockIdx.x * 32 + threadIdx.x + 1024 * (blockIdx.y * 32 + threadIdx.y)]:}, 1\2);
  context Perm({:idata[blockIdx.x * 32 + threadIdx.x + 1024 * (blockIdx.y * 32 + threadIdx.y + 16)]:}, 1\2);
  context Perm({:2:odata[blockIdx.x * 32 + threadIdx.x + 1024 * (blockIdx.y * 32 + threadIdx.y)]:}, write);
  context Perm({:2:odata[blockIdx.x * 32 + threadIdx.x + 1024 * (blockIdx.y * 32 + threadIdx.y + 16)]:}, write);
  requires Perm({:block[threadIdx.y][threadIdx.x]:}, write);
  requires Perm({:block[threadIdx.y + 16][threadIdx.x]:}, write);
@*/
__global__ void transposeFineGrained(/*@unique<1>*/ float *odata, /*@unique<2>*/ float *idata, int width, int height)
{
    // Handle to thread block group
    cg::thread_block cta = cg::this_thread_block();
    __shared__ float block[TILE_DIM][TILE_DIM + 1];

    int xIndex = blockIdx.x * TILE_DIM + threadIdx.x;
    int yIndex = blockIdx.y * TILE_DIM + threadIdx.y;
    int index  = xIndex + (yIndex)*width;
    //@ assert index == xIndex + 1024 * yIndex;

    /*@
      loop_invariant i == 0 || i == 16 || i == 32;
      loop_invariant Perm(idata[blockIdx.x * 32 + threadIdx.x + 1024 * (blockIdx.y * 32 + threadIdx.y)], 1\2);
      loop_invariant Perm(idata[blockIdx.x * 32 + threadIdx.x + 1024 * (blockIdx.y * 32 + threadIdx.y + 16)], 1\2);
      loop_invariant Perm(block[threadIdx.y][threadIdx.x], write);
      loop_invariant Perm(block[threadIdx.y + 16][threadIdx.x], write);
      decreases 32 - i;
    @*/
    for (int i = 0; i < TILE_DIM; i += BLOCK_ROWS) {
        //@ ghost if (i == 0) { assert i * width == 0 && i * height == 0; } else { assert i == 16 && i * width == 16384 && i * height == 16384; }
        block[threadIdx.y + i][threadIdx.x] = idata[index + i * width];
    }

    /*@
      requires Perm({:block[threadIdx.y][threadIdx.x]:}, write);
      requires Perm({:block[threadIdx.y + 16][threadIdx.x]:}, write);
      ensures Perm({:block[threadIdx.x][threadIdx.y]:}, write);
      ensures Perm({:block[threadIdx.x][threadIdx.y + 16]:}, write);
    @*/
    cg::sync(cta);

    /*@
      loop_invariant i == 0 || i == 16 || i == 32;
      loop_invariant Perm(odata[blockIdx.x * 32 + threadIdx.x + 1024 * (blockIdx.y * 32 + threadIdx.y)], write);
      loop_invariant Perm(odata[blockIdx.x * 32 + threadIdx.x + 1024 * (blockIdx.y * 32 + threadIdx.y + 16)], write);
      loop_invariant Perm(block[threadIdx.x][threadIdx.y], write);
      loop_invariant Perm(block[threadIdx.x][threadIdx.y + 16], write);
      decreases 32 - i;
    @*/
    for (int i = 0; i < TILE_DIM; i += BLOCK_ROWS) {
        //@ ghost if (i == 0) { assert i * width == 0 && i * height == 0; } else { assert i == 16 && i * width == 16384 && i * height == 16384; }
        odata[index + i * height] = block[threadIdx.x][threadIdx.y + i];
    }
}

/*@
  extract_body
  kernel_dim 2;
  context blockDim.x == 32 && blockDim.y == 16 && gridDim.x == 32 && gridDim.y == 32;
  context_everywhere width == 1024 && height == 1024;
  context_everywhere odata != NULL && \pointer_length(odata) == 1048576;
  context_everywhere idata != NULL && \pointer_length(idata) == 1048576;
  context Perm({:idata[blockIdx.x * 32 + threadIdx.x + 1024 * (blockIdx.y * 32 + threadIdx.y)]:}, 1\2);
  context Perm({:idata[blockIdx.x * 32 + threadIdx.x + 1024 * (blockIdx.y * 32 + threadIdx.y + 16)]:}, 1\2);
  context Perm({:2:odata[blockIdx.y * 32 + threadIdx.x + 1024 * (blockIdx.x * 32 + threadIdx.y)]:}, write);
  context Perm({:2:odata[blockIdx.y * 32 + threadIdx.x + 1024 * (blockIdx.x * 32 + threadIdx.y + 16)]:}, write);
  requires Perm({:block[threadIdx.y][threadIdx.x]:}, write);
  requires Perm({:block[threadIdx.y + 16][threadIdx.x]:}, write);
@*/
__global__ void transposeCoarseGrained(/*@unique<1>*/ float *odata, /*@unique<2>*/ float *idata, int width, int height)
{
    // Handle to thread block group
    cg::thread_block cta = cg::this_thread_block();
    __shared__ float block[TILE_DIM][TILE_DIM + 1];

    int xIndex   = blockIdx.x * TILE_DIM + threadIdx.x;
    int yIndex   = blockIdx.y * TILE_DIM + threadIdx.y;
    int index_in = xIndex + (yIndex)*width;
    //@ assert index_in == xIndex + 1024 * yIndex;

    xIndex        = blockIdx.y * TILE_DIM + threadIdx.x;
    yIndex        = blockIdx.x * TILE_DIM + threadIdx.y;
    int index_out = xIndex + (yIndex)*height;
    //@ assert index_out == xIndex + 1024 * yIndex;

    /*@
      loop_invariant i == 0 || i == 16 || i == 32;
      loop_invariant Perm(idata[blockIdx.x * 32 + threadIdx.x + 1024 * (blockIdx.y * 32 + threadIdx.y)], 1\2);
      loop_invariant Perm(idata[blockIdx.x * 32 + threadIdx.x + 1024 * (blockIdx.y * 32 + threadIdx.y + 16)], 1\2);
      loop_invariant Perm(block[threadIdx.y][threadIdx.x], write);
      loop_invariant Perm(block[threadIdx.y + 16][threadIdx.x], write);
      decreases 32 - i;
    @*/
    for (int i = 0; i < TILE_DIM; i += BLOCK_ROWS) {
        //@ ghost if (i == 0) { assert i * width == 0 && i * height == 0; } else { assert i == 16 && i * width == 16384 && i * height == 16384; }
        block[threadIdx.y + i][threadIdx.x] = idata[index_in + i * width];
    }

    /*@
      requires Perm({:block[threadIdx.y][threadIdx.x]:}, write);
      requires Perm({:block[threadIdx.y + 16][threadIdx.x]:}, write);
      ensures Perm({:block[threadIdx.y][threadIdx.x]:}, write);
      ensures Perm({:block[threadIdx.y + 16][threadIdx.x]:}, write);
    @*/
    cg::sync(cta);

    /*@
      loop_invariant i == 0 || i == 16 || i == 32;
      loop_invariant Perm(odata[blockIdx.y * 32 + threadIdx.x + 1024 * (blockIdx.x * 32 + threadIdx.y)], write);
      loop_invariant Perm(odata[blockIdx.y * 32 + threadIdx.x + 1024 * (blockIdx.x * 32 + threadIdx.y + 16)], write);
      loop_invariant Perm(block[threadIdx.y][threadIdx.x], write);
      loop_invariant Perm(block[threadIdx.y + 16][threadIdx.x], write);
      decreases 32 - i;
    @*/
    for (int i = 0; i < TILE_DIM; i += BLOCK_ROWS) {
        //@ ghost if (i == 0) { assert i * width == 0 && i * height == 0; } else { assert i == 16 && i * width == 16384 && i * height == 16384; }
        odata[index_out + i * height] = block[threadIdx.y + i][threadIdx.x];
    }
}
