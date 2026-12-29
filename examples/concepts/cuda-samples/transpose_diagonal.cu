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

//:: cases CudaSamplesTransposeDiagonal
//:: tool silicon
//:: verdict Pass

/* From NVIDIA/cuda-samples, cpp/6_Performance/transpose/transpose.cu, with VerCors annotations. The
 * kernel transposeDiagonal. The other kernels are in transpose_kernels.cu, and the host is in
 * transpose.cu. The code is unchanged.
 *
 * Verified, for the default size of 1024 x 1024: memory safety and race freedom.
 *
 * Use --no-infer-heap-context-into-frame and --no-dead-code-check, which save time. (The branch for a
 * matrix that is not square is not reached.)
 */

#include <cooperative_groups.h>
#include <cuda_runtime.h>

namespace cg = cooperative_groups;

#define TILE_DIM   32
#define BLOCK_ROWS 16

/*@
  extract_body
  kernel_dim 2;
  context blockDim.x == 32 && blockDim.y == 16 && gridDim.x == 32 && gridDim.y == 32;
  context_everywhere width == 1024 && height == 1024;
  context_everywhere odata != NULL && \pointer_length(odata) == 1048576;
  context_everywhere idata != NULL && \pointer_length(idata) == 1048576;
  // The thread that has element k: its tile is on another diagonal in every row of blocks
  context (\forall* int k; 0 <= k && k < 1048576 && threadIdx.x == k % 32 && threadIdx.y == k / 1024 % 16 && blockIdx.x == k / 32768 && blockIdx.y == (k % 1024 / 32 - k / 32768 + 32) % 32; Perm({:idata[k]:}, 1\2));
  context (\forall* int k; 0 <= k && k < 1048576 && threadIdx.x == k % 32 && threadIdx.y == k / 1024 % 16 && blockIdx.x == k % 1024 / 32 && blockIdx.y == (k / 32768 - k % 1024 / 32 + 32) % 32; Perm({:odata[k]:}, write));
  requires Perm({:tile[threadIdx.y][threadIdx.x]:}, write);
  requires Perm({:tile[threadIdx.y + 16][threadIdx.x]:}, write);
@*/
__global__ void transposeDiagonal(/*@unique<1>*/ float *odata, /*@unique<2>*/ float *idata, int width, int height)
{
    // Handle to thread block group
    cg::thread_block cta = cg::this_thread_block();
    __shared__ float tile[TILE_DIM][TILE_DIM + 1];

    int blockIdx_x, blockIdx_y;

    // do diagonal reordering
    if (width == height) {
        blockIdx_y = blockIdx.x;
        blockIdx_x = (blockIdx.x + blockIdx.y) % gridDim.x;
    }
    else {
        int bid    = blockIdx.x + gridDim.x * blockIdx.y;
        blockIdx_y = bid % gridDim.y;
        blockIdx_x = ((bid / gridDim.y) + blockIdx_y) % gridDim.x;
    }

    //@ assert blockIdx_y == blockIdx.x && 0 <= blockIdx_x && blockIdx_x < 32 && (blockIdx_x - blockIdx.x + 32) % 32 == blockIdx.y;

    // from here on the code is same as previous kernel except blockIdx_x replaces
    // blockIdx.x and similarly for y

    int xIndex   = blockIdx_x * TILE_DIM + threadIdx.x;
    int yIndex   = blockIdx_y * TILE_DIM + threadIdx.y;
    int index_in = xIndex + (yIndex)*width;
    //@ assert index_in == xIndex + 1024 * yIndex;

    xIndex        = blockIdx_y * TILE_DIM + threadIdx.x;
    yIndex        = blockIdx_x * TILE_DIM + threadIdx.y;
    int index_out = xIndex + (yIndex)*height;
    //@ assert index_out == xIndex + 1024 * yIndex;

    /*@
      loop_invariant i == 0 || i == 16 || i == 32;
      loop_invariant (\forall* int k; 0 <= k && k < 1048576 && threadIdx.x == k % 32 && threadIdx.y == k / 1024 % 16 && blockIdx.x == k / 32768 && blockIdx.y == (k % 1024 / 32 - k / 32768 + 32) % 32; Perm({:idata[k]:}, 1\2));
      loop_invariant Perm(tile[threadIdx.y][threadIdx.x], write);
      loop_invariant Perm(tile[threadIdx.y + 16][threadIdx.x], write);
      decreases 32 - i;
    @*/
    for (int i = 0; i < TILE_DIM; i += BLOCK_ROWS) {
        //@ ghost if (i == 0) { assert i * width == 0 && i * height == 0; } else { assert i == 16 && i * width == 16384 && i * height == 16384; }
        //@ assert 0 <= index_in + i * width && index_in + i * width < 1048576;
        //@ assert perm(idata[index_in + i * width]) == 1\2;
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
      loop_invariant (\forall* int k; 0 <= k && k < 1048576 && threadIdx.x == k % 32 && threadIdx.y == k / 1024 % 16 && blockIdx.x == k % 1024 / 32 && blockIdx.y == (k / 32768 - k % 1024 / 32 + 32) % 32; Perm({:odata[k]:}, write));
      loop_invariant Perm(tile[threadIdx.x][threadIdx.y], write);
      loop_invariant Perm(tile[threadIdx.x][threadIdx.y + 16], write);
      decreases 32 - i;
    @*/
    for (int i = 0; i < TILE_DIM; i += BLOCK_ROWS) {
        //@ ghost if (i == 0) { assert i * width == 0 && i * height == 0; } else { assert i == 16 && i * width == 16384 && i * height == 16384; }
        //@ assert 0 <= index_out + i * height && index_out + i * height < 1048576;
        //@ assert perm(odata[index_out + i * height]) == write;
        odata[index_out + i * height] = tile[threadIdx.x][threadIdx.y + i];
    }
}
