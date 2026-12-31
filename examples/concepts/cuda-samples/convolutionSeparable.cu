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

//:: cases CudaSamplesConvolutionSeparable
//:: tool silicon
//:: verdict Pass
// vercors-only: nvcc needs helper_cuda.h from cuda-samples/Common

/* From NVIDIA/cuda-samples, cpp/2_Concepts_and_Techniques/convolutionSeparable, with VerCors annotations: the whole program.
 *
 * Changes:
 * - The kernels add the offset to the index instead of to the pointer: the sample makes a pointer
 *   to before the start of the array.
 * - The program stops when malloc fails, which the sample does not check.
 *
 * Verified: memory safety and race freedom of the kernels, the host and the reference on the CPU,
 * for the sizes of the sample. What the kernels compute is not specified.
 *
 * Use --no-infer-heap-context-into-frame and --no-dead-code-check, which save time.
 */

#include <assert.h>
#include <cooperative_groups.h>
#include <cuda_runtime.h>
#include <helper_cuda.h>
#include <helper_functions.h>
#include <math.h>
#include <stdio.h>
#include <stdlib.h>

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
  context (\forall* int k; 0 <= k && k < 9437184; Perm({:d_Src[k]:}, 1\4194304));
  context (\forall* int k; 0 <= k && k < 17; Perm({:c_Kernel[k]:}, 1\4194304));
  context (\forall* int j; 0 <= j && j < 8; Perm({:d_Dst[threadIdx.x + 16 * j + 128 * blockIdx.x + 3072 * threadIdx.y + 12288 * blockIdx.y]:}, write));
  requires (\forall* int k; 0 <= k && k < 10; Perm({:s_Data[threadIdx.y][threadIdx.x + 16 * k]:}, write));
@*/
__global__ void convolutionRowsKernel(/*@unique<1>*/ float *d_Dst, /*@unique<1>*/ float *d_Src, int imageW, int imageH, int pitch)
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
      loop_invariant (\forall* int k; 0 <= k && k < 9437184; Perm({:d_Src[k]:}, 1\4194304));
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
      loop_invariant (\forall* int k; 0 <= k && k < 9437184; Perm({:d_Src[k]:}, 1\4194304));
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
      loop_invariant (\forall* int k; 0 <= k && k < 9437184; Perm({:d_Src[k]:}, 1\4194304));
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
      loop_invariant (\forall* int k; 0 <= k && k < 17; Perm({:c_Kernel[k]:}, 1\4194304));
      loop_invariant (\forall* int k; 0 <= k && k < 160; Perm({:s_Data[threadIdx.y][k]:}, 1\16));
      loop_invariant (\forall* int j; 0 <= j && j < 8; Perm({:d_Dst[threadIdx.x + 16 * j + 128 * blockIdx.x + 3072 * threadIdx.y + 12288 * blockIdx.y]:}, write));
      decreases 9 - i;
    @*/
    for (int i = ROWS_HALO_STEPS; i < ROWS_HALO_STEPS + ROWS_RESULT_STEPS; i++) {
        float sum = 0;

#pragma unroll

        /*@
          loop_invariant -8 <= j && j <= 9;
          loop_invariant (\forall* int k; 0 <= k && k < 17; Perm({:c_Kernel[k]:}, 1\4194304));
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
  context (\forall* int k; 0 <= k && k < 9437184; Perm({:d_Src[k]:}, 1\4194304));
  context (\forall* int k; 0 <= k && k < 17; Perm({:c_Kernel[k]:}, 1\4194304));
  context (\forall* int j; 0 <= j && j < 8; Perm({:d_Dst[threadIdx.x + 16 * blockIdx.x + 3072 * threadIdx.y + 24576 * j + 196608 * blockIdx.y]:}, write));
  requires (\forall* int k; 0 <= k && k < 10; Perm({:s_Data[threadIdx.x][threadIdx.y + 8 * k]:}, write));
@*/
__global__ void convolutionColumnsKernel(/*@unique<1>*/ float *d_Dst, /*@unique<1>*/ float *d_Src, int imageW, int imageH, int pitch)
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
      loop_invariant (\forall* int k; 0 <= k && k < 9437184; Perm({:d_Src[k]:}, 1\4194304));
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
      loop_invariant (\forall* int k; 0 <= k && k < 9437184; Perm({:d_Src[k]:}, 1\4194304));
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
      loop_invariant (\forall* int k; 0 <= k && k < 9437184; Perm({:d_Src[k]:}, 1\4194304));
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
      loop_invariant (\forall* int k; 0 <= k && k < 17; Perm({:c_Kernel[k]:}, 1\4194304));
      loop_invariant (\forall* int k; 0 <= k && k < 80; Perm({:s_Data[threadIdx.x][k]:}, 1\8));
      loop_invariant (\forall* int j; 0 <= j && j < 8; Perm({:d_Dst[threadIdx.x + 16 * blockIdx.x + 3072 * threadIdx.y + 24576 * j + 196608 * blockIdx.y]:}, write));
      decreases 9 - i;
    @*/
    for (int i = COLUMNS_HALO_STEPS; i < COLUMNS_HALO_STEPS + COLUMNS_RESULT_STEPS; i++) {
        float sum = 0;
#pragma unroll

        /*@
          loop_invariant -8 <= j && j <= 9;
          loop_invariant (\forall* int k; 0 <= k && k < 17; Perm({:c_Kernel[k]:}, 1\4194304));
          loop_invariant (\forall* int k; 0 <= k && k < 80; Perm({:s_Data[threadIdx.x][k]:}, 1\8));
          decreases 9 - j;
        @*/
        for (int j = -KERNEL_RADIUS; j <= KERNEL_RADIUS; j++) {
            sum += c_Kernel[KERNEL_RADIUS - j] * s_Data[threadIdx.x][threadIdx.y + i * COLUMNS_BLOCKDIM_Y + j];
        }

        d_Dst[base + i * COLUMNS_BLOCKDIM_Y * pitch] = sum;
    }
}

/*@
  context h_Kernel != NULL && \pointer_length(h_Kernel) == 17;
  context (\forall* int k; 0 <= k && k < 17; Perm({:h_Kernel[k]:}, 1\2));
  context (\forall* int k; 0 <= k && k < 17; Perm({:c_Kernel[k]:}, write));
@*/
void setConvolutionKernel(/*@unique<3>*/ float *h_Kernel)
{
    cudaMemcpyToSymbol(c_Kernel, h_Kernel, KERNEL_LENGTH * sizeof(float));
}

/*@
  context imageW == 3072 && imageH == 3072;
  context d_Dst != NULL && \pointer_length(d_Dst) == 9437184 && d_Src != NULL && \pointer_length(d_Src) == 9437184;
  context (\forall* int k; 0 <= k && k < 9437184; Perm({:d_Dst[k]:}, write));
  context (\forall* int k; 0 <= k && k < 9437184; Perm({:d_Src[k]:}, 1\2));
  context (\forall* int k; 0 <= k && k < 17; Perm({:c_Kernel[k]:}, write));
@*/
//@ exits \exit_status == 1;
void convolutionRowsGPU(/*@ device @*/ /*@unique<1>*/ float *d_Dst, /*@ device @*/ /*@unique<1>*/ float *d_Src, int imageW, int imageH)
{
    assert(ROWS_BLOCKDIM_X * ROWS_HALO_STEPS >= KERNEL_RADIUS);
    assert(imageW % (ROWS_RESULT_STEPS * ROWS_BLOCKDIM_X) == 0);
    assert(imageH % ROWS_BLOCKDIM_Y == 0);

    dim3 blocks(imageW / (ROWS_RESULT_STEPS * ROWS_BLOCKDIM_X), imageH / ROWS_BLOCKDIM_Y);
    dim3 threads(ROWS_BLOCKDIM_X, ROWS_BLOCKDIM_Y);

    convolutionRowsKernel<<<blocks, threads>>>(d_Dst, d_Src, imageW, imageH, imageW);
    getLastCudaError("convolutionRowsKernel() execution failed\n");
}

/*@
  context imageW == 3072 && imageH == 3072;
  context d_Dst != NULL && \pointer_length(d_Dst) == 9437184 && d_Src != NULL && \pointer_length(d_Src) == 9437184;
  context (\forall* int k; 0 <= k && k < 9437184; Perm({:d_Dst[k]:}, write));
  context (\forall* int k; 0 <= k && k < 9437184; Perm({:d_Src[k]:}, 1\2));
  context (\forall* int k; 0 <= k && k < 17; Perm({:c_Kernel[k]:}, write));
@*/
//@ exits \exit_status == 1;
void convolutionColumnsGPU(/*@ device @*/ /*@unique<1>*/ float *d_Dst, /*@ device @*/ /*@unique<1>*/ float *d_Src, int imageW, int imageH)
{
    assert(COLUMNS_BLOCKDIM_Y * COLUMNS_HALO_STEPS >= KERNEL_RADIUS);
    assert(imageW % COLUMNS_BLOCKDIM_X == 0);
    assert(imageH % (COLUMNS_RESULT_STEPS * COLUMNS_BLOCKDIM_Y) == 0);

    dim3 blocks(imageW / COLUMNS_BLOCKDIM_X, imageH / (COLUMNS_RESULT_STEPS * COLUMNS_BLOCKDIM_Y));
    dim3 threads(COLUMNS_BLOCKDIM_X, COLUMNS_BLOCKDIM_Y);

    convolutionColumnsKernel<<<blocks, threads>>>(d_Dst, d_Src, imageW, imageH, imageW);
    getLastCudaError("convolutionColumnsKernel() execution failed\n");
}

/*@
  context imageW == 3072 && imageH == 3072 && kernelR == 8;
  context h_Dst != NULL && \pointer_length(h_Dst) == 9437184 && h_Src != NULL && \pointer_length(h_Src) == 9437184 && h_Kernel != NULL && \pointer_length(h_Kernel) == 17;
  context (\forall* int i; 0 <= i && i < 9437184; Perm({:h_Dst[i]:}, write));
  context (\forall* int i; 0 <= i && i < 9437184; Perm({:h_Src[i]:}, 1\2));
  context (\forall* int i; 0 <= i && i < 17; Perm({:h_Kernel[i]:}, 1\2));
@*/
void convolutionRowCPU(/*@unique<4>*/ float *h_Dst, /*@unique<4>*/ float *h_Src, /*@unique<3>*/ float *h_Kernel, int imageW, int imageH, int kernelR)
{
    /*@
      loop_invariant 0 <= y && y <= 3072;
      loop_invariant (\forall* int i; 0 <= i && i < 9437184; Perm({:h_Dst[i]:}, write));
      loop_invariant (\forall* int i; 0 <= i && i < 9437184; Perm({:h_Src[i]:}, 1\2));
      loop_invariant (\forall* int i; 0 <= i && i < 17; Perm({:h_Kernel[i]:}, 1\2));
    @*/
    for (int y = 0; y < imageH; y++) {
        /*@
          loop_invariant 0 <= x && x <= 3072;
          loop_invariant (\forall* int i; 0 <= i && i < 9437184; Perm({:h_Dst[i]:}, write));
          loop_invariant (\forall* int i; 0 <= i && i < 9437184; Perm({:h_Src[i]:}, 1\2));
          loop_invariant (\forall* int i; 0 <= i && i < 17; Perm({:h_Kernel[i]:}, 1\2));
        @*/
        for (int x = 0; x < imageW; x++) {
            float sum = 0;

            /*@
              loop_invariant -8 <= k && k <= 9;
              loop_invariant (\forall* int i; 0 <= i && i < 9437184; Perm({:h_Src[i]:}, 1\2));
              loop_invariant (\forall* int i; 0 <= i && i < 17; Perm({:h_Kernel[i]:}, 1\2));
            @*/
            for (int k = -kernelR; k <= kernelR; k++) {
                int d = x + k;

                if (d >= 0 && d < imageW)
                    sum += h_Src[y * imageW + d] * h_Kernel[kernelR - k];
            }

            h_Dst[y * imageW + x] = sum;
        }
    }
}

/*@
  context imageW == 3072 && imageH == 3072 && kernelR == 8;
  context h_Dst != NULL && \pointer_length(h_Dst) == 9437184 && h_Src != NULL && \pointer_length(h_Src) == 9437184 && h_Kernel != NULL && \pointer_length(h_Kernel) == 17;
  context (\forall* int i; 0 <= i && i < 9437184; Perm({:h_Dst[i]:}, write));
  context (\forall* int i; 0 <= i && i < 9437184; Perm({:h_Src[i]:}, 1\2));
  context (\forall* int i; 0 <= i && i < 17; Perm({:h_Kernel[i]:}, 1\2));
@*/
void convolutionColumnCPU(/*@unique<4>*/ float *h_Dst, /*@unique<4>*/ float *h_Src, /*@unique<3>*/ float *h_Kernel, int imageW, int imageH, int kernelR)
{
    /*@
      loop_invariant 0 <= y && y <= 3072;
      loop_invariant (\forall* int i; 0 <= i && i < 9437184; Perm({:h_Dst[i]:}, write));
      loop_invariant (\forall* int i; 0 <= i && i < 9437184; Perm({:h_Src[i]:}, 1\2));
      loop_invariant (\forall* int i; 0 <= i && i < 17; Perm({:h_Kernel[i]:}, 1\2));
    @*/
    for (int y = 0; y < imageH; y++) {
        /*@
          loop_invariant 0 <= x && x <= 3072;
          loop_invariant (\forall* int i; 0 <= i && i < 9437184; Perm({:h_Dst[i]:}, write));
          loop_invariant (\forall* int i; 0 <= i && i < 9437184; Perm({:h_Src[i]:}, 1\2));
          loop_invariant (\forall* int i; 0 <= i && i < 17; Perm({:h_Kernel[i]:}, 1\2));
        @*/
        for (int x = 0; x < imageW; x++) {
            float sum = 0;

            /*@
              loop_invariant -8 <= k && k <= 9;
              loop_invariant (\forall* int i; 0 <= i && i < 9437184; Perm({:h_Src[i]:}, 1\2));
              loop_invariant (\forall* int i; 0 <= i && i < 17; Perm({:h_Kernel[i]:}, 1\2));
            @*/
            for (int k = -kernelR; k <= kernelR; k++) {
                int d = y + k;

                if (d >= 0 && d < imageH)
                    sum += h_Src[d * imageW + x] * h_Kernel[kernelR - k];
            }

            h_Dst[y * imageW + x] = sum;
        }
    }
}

//@ requires argc >= 1 && argv != NULL && \pointer_length(argv) == argc;
//@ requires (\forall* int i; 0 <= i && i < argc; Perm(argv[i], 1\2));
//@ exits \exit_status == 0 || \exit_status == 1;
int main(int argc, char **argv)
{
    // start logs
    printf("[%s] - Starting...\n", argv[0]);

    /*@unique<3>*/ float *h_Kernel;
    /*@unique<4>*/ float *h_Input;
    /*@unique<4>*/ float *h_Buffer;
    /*@unique<4>*/ float *h_OutputCPU;
    /*@unique<4>*/ float *h_OutputGPU;

    /*@unique<1>*/ float *d_Input;
    /*@unique<1>*/ float *d_Output;
    /*@unique<1>*/ float *d_Buffer;

    const int imageW     = 3072;
    const int imageH     = 3072;
    const int iterations = 16;

    StopWatchInterface *hTimer = NULL;

    // Use command-line specified CUDA device, otherwise use device with highest
    // Gflops/s
    findCudaDevice(argc, (const char **)argv);

    sdkCreateTimer(&hTimer);

    printf("Image Width x Height = %i x %i\n\n", imageW, imageH);
    printf("Allocating and initializing host arrays...\n");
    h_Kernel    = (/*@unique<3>*/ float *)malloc(KERNEL_LENGTH * sizeof(float));
    h_Input     = (/*@unique<4>*/ float *)malloc(imageW * imageH * sizeof(float));
    h_Buffer    = (/*@unique<4>*/ float *)malloc(imageW * imageH * sizeof(float));
    h_OutputCPU = (/*@unique<4>*/ float *)malloc(imageW * imageH * sizeof(float));
    h_OutputGPU = (/*@unique<4>*/ float *)malloc(imageW * imageH * sizeof(float));
    // Added: the sample does not check this
    if (h_Kernel == NULL || h_Input == NULL || h_Buffer == NULL || h_OutputCPU == NULL || h_OutputGPU == NULL) {
        exit(EXIT_FAILURE);
    }
    srand(200);

    /*@
      loop_invariant 0 <= i && i <= 17;
      loop_invariant h_Kernel != NULL && \pointer_length(h_Kernel) == 17;
      loop_invariant (\forall* int k; 0 <= k && k < 17; Perm({:h_Kernel[k]:}, write));
    @*/
    for (unsigned int i = 0; i < KERNEL_LENGTH; i++) {
        h_Kernel[i] = (float)(rand() % 16);
    }

    /*@
      loop_invariant 0 <= i && i <= 9437184;
      loop_invariant h_Input != NULL && \pointer_length(h_Input) == 9437184;
      loop_invariant (\forall* int k; 0 <= k && k < 9437184; Perm({:h_Input[k]:}, write));
    @*/
    for (unsigned i = 0; i < imageW * imageH; i++) {
        h_Input[i] = (float)(rand() % 16);
    }

    printf("Allocating and initializing CUDA arrays...\n");
    checkCudaErrors(cudaMalloc((void **)&d_Input, imageW * imageH * sizeof(float)));
    checkCudaErrors(cudaMalloc((void **)&d_Output, imageW * imageH * sizeof(float)));
    checkCudaErrors(cudaMalloc((void **)&d_Buffer, imageW * imageH * sizeof(float)));

    setConvolutionKernel(h_Kernel);
    checkCudaErrors(cudaMemcpy(d_Input, h_Input, imageW * imageH * sizeof(float), cudaMemcpyHostToDevice));

    printf("Running GPU convolution (%u identical iterations)...\n\n", iterations);

    /*@
      loop_invariant -1 <= i && i <= 16;
      loop_invariant d_Input != NULL && \pointer_length(d_Input) == 9437184;
      loop_invariant (\forall* int k; 0 <= k && k < 9437184; Perm({:d_Input[k]:}, write));
      loop_invariant d_Output != NULL && \pointer_length(d_Output) == 9437184;
      loop_invariant (\forall* int k; 0 <= k && k < 9437184; Perm({:d_Output[k]:}, write));
      loop_invariant d_Buffer != NULL && \pointer_length(d_Buffer) == 9437184;
      loop_invariant (\forall* int k; 0 <= k && k < 9437184; Perm({:d_Buffer[k]:}, write));
      loop_invariant (\forall* int k; 0 <= k && k < 17; Perm({:c_Kernel[k]:}, write));
    @*/
    for (int i = -1; i < iterations; i++) {
        // i == -1 -- warmup iteration
        if (i == 0) {
            checkCudaErrors(cudaDeviceSynchronize());
            sdkResetTimer(&hTimer);
            sdkStartTimer(&hTimer);
        }

        convolutionRowsGPU(d_Buffer, d_Input, imageW, imageH);

        convolutionColumnsGPU(d_Output, d_Buffer, imageW, imageH);
    }

    checkCudaErrors(cudaDeviceSynchronize());
    sdkStopTimer(&hTimer);
    double gpuTime = 0.001 * sdkGetTimerValue(&hTimer) / (double)iterations;
    printf("convolutionSeparable, Throughput = %.4f MPixels/sec, Time = %.5f s, "
           "Size = %u Pixels, NumDevsUsed = %i, Workgroup = %u\n",
           (1.0e-6 * (double)(imageW * imageH) / gpuTime),
           gpuTime,
           (imageW * imageH),
           1,
           0);

    printf("\nReading back GPU results...\n\n");
    checkCudaErrors(cudaMemcpy(h_OutputGPU, d_Output, imageW * imageH * sizeof(float), cudaMemcpyDeviceToHost));

    printf("Checking the results...\n");
    printf(" ...running convolutionRowCPU()\n");
    convolutionRowCPU(h_Buffer, h_Input, h_Kernel, imageW, imageH, KERNEL_RADIUS);

    printf(" ...running convolutionColumnCPU()\n");
    convolutionColumnCPU(h_OutputCPU, h_Buffer, h_Kernel, imageW, imageH, KERNEL_RADIUS);

    printf(" ...comparing the results\n");
    double sum = 0, delta = 0;

    /*@
      loop_invariant 0 <= i && i <= 9437184;
      loop_invariant h_OutputGPU != NULL && \pointer_length(h_OutputGPU) == 9437184;
      loop_invariant (\forall* int k; 0 <= k && k < 9437184; Perm({:h_OutputGPU[k]:}, write));
      loop_invariant h_OutputCPU != NULL && \pointer_length(h_OutputCPU) == 9437184;
      loop_invariant (\forall* int k; 0 <= k && k < 9437184; Perm({:h_OutputCPU[k]:}, write));
    @*/
    for (unsigned i = 0; i < imageW * imageH; i++) {
        delta += (h_OutputGPU[i] - h_OutputCPU[i]) * (h_OutputGPU[i] - h_OutputCPU[i]);
        sum += h_OutputCPU[i] * h_OutputCPU[i];
    }

    double L2norm = sqrt(delta / sum);
    printf(" ...Relative L2 norm: %E\n\n", L2norm);
    printf("Shutting down...\n");

    checkCudaErrors(cudaFree(d_Buffer));
    checkCudaErrors(cudaFree(d_Output));
    checkCudaErrors(cudaFree(d_Input));
    free(h_OutputGPU);
    free(h_OutputCPU);
    free(h_Buffer);
    free(h_Input);
    free(h_Kernel);

    sdkDeleteTimer(&hTimer);

    if (L2norm > 1e-6) {
        printf("Test failed!\n");
        exit(EXIT_FAILURE);
    }

    printf("Test passed\n");
    exit(EXIT_SUCCESS);
}
