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

//:: cases CudaSamplesTranspose
//:: tool silicon
//:: verdict Pass
// vercors-only: the kernels have no body

/* From NVIDIA/cuda-samples, cpp/6_Performance/transpose, with VerCors annotations: the whole program.
 *
 * The host with all eight kernels. The kernels have a contract but no body here. They are verified
 * with these contracts in transpose_kernels.cu and transpose_diagonal.cu.
 *
 * Changes:
 * - The size is the default one, 1024 by 1024. The code that computes the size from the properties
 *   of the GPU, or takes it from the command line, is left out.
 * - A switch launches the kernels, instead of a pointer to a kernel.
 * - The program stops when malloc fails, which the sample does not check.
 * - The bandwidth is only computed when the measured time is not 0, since it divides by the time.
 * - The sample sets the memory to 0 twice after each kernel, here once.
 * - compareData, which compares two arrays, has a contract but no body.
 *
 * Verified: memory safety and race freedom of the host.
 *
 * Use --no-infer-heap-context-into-frame and --no-dead-code-check, which save time.
 */

#include <cuda_runtime.h>
#include <helper_cuda.h>
#include <stdio.h>
#include <stdlib.h>

#define TILE_DIM   32
#define BLOCK_ROWS 16

// Number of repetitions used for timing.  Two sets of repetitions are performed:
// 1) over kernel launches and 2) inside the kernel over just the loads and stores
#define NUM_REPS 100

// The kernels, with the contracts that are verified in transpose_kernels.cu and
// transpose_diagonal.cu
/*@
  kernel_dim 2;
  context blockDim.x == 32 && blockDim.y == 16 && gridDim.x == 32 && gridDim.y == 32;
  context_everywhere width == 1024 && height == 1024;
  context_everywhere odata != NULL && \pointer_length(odata) == 1048576;
  context_everywhere idata != NULL && \pointer_length(idata) == 1048576;
  context Perm({:idata[blockIdx.x * 32 + threadIdx.x + 1024 * (blockIdx.y * 32 + threadIdx.y)]:}, 1\2);
  context Perm({:idata[blockIdx.x * 32 + threadIdx.x + 1024 * (blockIdx.y * 32 + threadIdx.y + 16)]:}, 1\2);
  context Perm({:2:odata[blockIdx.x * 32 + threadIdx.x + 1024 * (blockIdx.y * 32 + threadIdx.y)]:}, write);
  context Perm({:2:odata[blockIdx.x * 32 + threadIdx.x + 1024 * (blockIdx.y * 32 + threadIdx.y + 16)]:}, write);
@*/
__global__ void copy(/*@unique<1>*/ float *odata, /*@unique<2>*/ float *idata, int width, int height);

/*@
  kernel_dim 2;
  context blockDim.x == 32 && blockDim.y == 16 && gridDim.x == 32 && gridDim.y == 32;
  context_everywhere width == 1024 && height == 1024;
  context_everywhere odata != NULL && \pointer_length(odata) == 1048576;
  context_everywhere idata != NULL && \pointer_length(idata) == 1048576;
  context Perm({:idata[blockIdx.x * 32 + threadIdx.x + 1024 * (blockIdx.y * 32 + threadIdx.y)]:}, 1\2);
  context Perm({:idata[blockIdx.x * 32 + threadIdx.x + 1024 * (blockIdx.y * 32 + threadIdx.y + 16)]:}, 1\2);
  context Perm({:2:odata[blockIdx.x * 32 + threadIdx.x + 1024 * (blockIdx.y * 32 + threadIdx.y)]:}, write);
  context Perm({:2:odata[blockIdx.x * 32 + threadIdx.x + 1024 * (blockIdx.y * 32 + threadIdx.y + 16)]:}, write);
@*/
__global__ void copySharedMem(/*@unique<1>*/ float *odata, /*@unique<2>*/ float *idata, int width, int height);

/*@
  kernel_dim 2;
  context blockDim.x == 32 && blockDim.y == 16 && gridDim.x == 32 && gridDim.y == 32;
  context_everywhere width == 1024 && height == 1024;
  context_everywhere odata != NULL && \pointer_length(odata) == 1048576;
  context_everywhere idata != NULL && \pointer_length(idata) == 1048576;
  context Perm({:idata[blockIdx.x * 32 + threadIdx.x + 1024 * (blockIdx.y * 32 + threadIdx.y)]:}, 1\2);
  context Perm({:idata[blockIdx.x * 32 + threadIdx.x + 1024 * (blockIdx.y * 32 + threadIdx.y + 16)]:}, 1\2);
  context Perm({:2:odata[blockIdx.y * 32 + threadIdx.y + 1024 * (blockIdx.x * 32 + threadIdx.x)]:}, write);
  context Perm({:2:odata[blockIdx.y * 32 + threadIdx.y + 16 + 1024 * (blockIdx.x * 32 + threadIdx.x)]:}, write);
@*/
__global__ void transposeNaive(/*@unique<1>*/ float *odata, /*@unique<2>*/ float *idata, int width, int height);

/*@
  kernel_dim 2;
  context blockDim.x == 32 && blockDim.y == 16 && gridDim.x == 32 && gridDim.y == 32;
  context_everywhere width == 1024 && height == 1024;
  context_everywhere odata != NULL && \pointer_length(odata) == 1048576;
  context_everywhere idata != NULL && \pointer_length(idata) == 1048576;
  context Perm({:idata[blockIdx.x * 32 + threadIdx.x + 1024 * (blockIdx.y * 32 + threadIdx.y)]:}, 1\2);
  context Perm({:idata[blockIdx.x * 32 + threadIdx.x + 1024 * (blockIdx.y * 32 + threadIdx.y + 16)]:}, 1\2);
  context Perm({:2:odata[blockIdx.y * 32 + threadIdx.x + 1024 * (blockIdx.x * 32 + threadIdx.y)]:}, write);
  context Perm({:2:odata[blockIdx.y * 32 + threadIdx.x + 1024 * (blockIdx.x * 32 + threadIdx.y + 16)]:}, write);
@*/
__global__ void transposeCoalesced(/*@unique<1>*/ float *odata, /*@unique<2>*/ float *idata, int width, int height);

/*@
  kernel_dim 2;
  context blockDim.x == 32 && blockDim.y == 16 && gridDim.x == 32 && gridDim.y == 32;
  context_everywhere width == 1024 && height == 1024;
  context_everywhere odata != NULL && \pointer_length(odata) == 1048576;
  context_everywhere idata != NULL && \pointer_length(idata) == 1048576;
  context Perm({:idata[blockIdx.x * 32 + threadIdx.x + 1024 * (blockIdx.y * 32 + threadIdx.y)]:}, 1\2);
  context Perm({:idata[blockIdx.x * 32 + threadIdx.x + 1024 * (blockIdx.y * 32 + threadIdx.y + 16)]:}, 1\2);
  context Perm({:2:odata[blockIdx.y * 32 + threadIdx.x + 1024 * (blockIdx.x * 32 + threadIdx.y)]:}, write);
  context Perm({:2:odata[blockIdx.y * 32 + threadIdx.x + 1024 * (blockIdx.x * 32 + threadIdx.y + 16)]:}, write);
@*/
__global__ void transposeNoBankConflicts(/*@unique<1>*/ float *odata, /*@unique<2>*/ float *idata, int width, int height);

/*@
  kernel_dim 2;
  context blockDim.x == 32 && blockDim.y == 16 && gridDim.x == 32 && gridDim.y == 32;
  context_everywhere width == 1024 && height == 1024;
  context_everywhere odata != NULL && \pointer_length(odata) == 1048576;
  context_everywhere idata != NULL && \pointer_length(idata) == 1048576;
  context Perm({:idata[blockIdx.x * 32 + threadIdx.x + 1024 * (blockIdx.y * 32 + threadIdx.y)]:}, 1\2);
  context Perm({:idata[blockIdx.x * 32 + threadIdx.x + 1024 * (blockIdx.y * 32 + threadIdx.y + 16)]:}, 1\2);
  context Perm({:2:odata[blockIdx.y * 32 + threadIdx.x + 1024 * (blockIdx.x * 32 + threadIdx.y)]:}, write);
  context Perm({:2:odata[blockIdx.y * 32 + threadIdx.x + 1024 * (blockIdx.x * 32 + threadIdx.y + 16)]:}, write);
@*/
__global__ void transposeCoarseGrained(/*@unique<1>*/ float *odata, /*@unique<2>*/ float *idata, int width, int height);

/*@
  kernel_dim 2;
  context blockDim.x == 32 && blockDim.y == 16 && gridDim.x == 32 && gridDim.y == 32;
  context_everywhere width == 1024 && height == 1024;
  context_everywhere odata != NULL && \pointer_length(odata) == 1048576;
  context_everywhere idata != NULL && \pointer_length(idata) == 1048576;
  context Perm({:idata[blockIdx.x * 32 + threadIdx.x + 1024 * (blockIdx.y * 32 + threadIdx.y)]:}, 1\2);
  context Perm({:idata[blockIdx.x * 32 + threadIdx.x + 1024 * (blockIdx.y * 32 + threadIdx.y + 16)]:}, 1\2);
  context Perm({:2:odata[blockIdx.x * 32 + threadIdx.x + 1024 * (blockIdx.y * 32 + threadIdx.y)]:}, write);
  context Perm({:2:odata[blockIdx.x * 32 + threadIdx.x + 1024 * (blockIdx.y * 32 + threadIdx.y + 16)]:}, write);
@*/
__global__ void transposeFineGrained(/*@unique<1>*/ float *odata, /*@unique<2>*/ float *idata, int width, int height);

/*@
  kernel_dim 2;
  context blockDim.x == 32 && blockDim.y == 16 && gridDim.x == 32 && gridDim.y == 32;
  context_everywhere width == 1024 && height == 1024;
  context_everywhere odata != NULL && \pointer_length(odata) == 1048576;
  context_everywhere idata != NULL && \pointer_length(idata) == 1048576;
  // The thread that has element k: its tile is on another diagonal in every row of blocks
  context (\forall* int k; 0 <= k && k < 1048576 && threadIdx.x == k % 32 && threadIdx.y == k / 1024 % 16 && blockIdx.x == k / 32768 && blockIdx.y == (k % 1024 / 32 - k / 32768 + 32) % 32; Perm({:idata[k]:}, 1\2));
  context (\forall* int k; 0 <= k && k < 1048576 && threadIdx.x == k % 32 && threadIdx.y == k / 1024 % 16 && blockIdx.x == k % 1024 / 32 && blockIdx.y == (k / 32768 - k % 1024 / 32 + 32) % 32; Perm({:odata[k]:}, write));
@*/
__global__ void transposeDiagonal(/*@unique<1>*/ float *odata, /*@unique<2>*/ float *idata, int width, int height);

// Launches kernel k. (The sample has a pointer to the kernel.)
/*@
  requires 0 <= k && k < 8 && size_x == 1024 && size_y == 1024;
  context d_odata != NULL && \pointer_length(d_odata) == 1048576;
  context d_idata != NULL && \pointer_length(d_idata) == 1048576;
  context (\forall* int k; 0 <= k && k < 1048576; Perm({:d_odata[k]:}, write));
  context (\forall* int k; 0 <= k && k < 1048576; Perm({:d_idata[k]:}, 1\2));
@*/
void launch(int k, /*@ device @*/ /*@unique<1>*/ float *d_odata, /*@ device @*/ /*@unique<2>*/ float *d_idata, int size_x, int size_y)
{
    // execution configuration parameters
    dim3 grid(size_x / TILE_DIM, size_y / TILE_DIM), threads(TILE_DIM, BLOCK_ROWS);

    switch (k) {
    case 0:
        copy<<<grid, threads>>>(d_odata, d_idata, size_x, size_y);
        break;

    case 1:
        copySharedMem<<<grid, threads>>>(d_odata, d_idata, size_x, size_y);
        break;

    case 2:
        transposeNaive<<<grid, threads>>>(d_odata, d_idata, size_x, size_y);
        break;

    case 3:
        transposeCoalesced<<<grid, threads>>>(d_odata, d_idata, size_x, size_y);
        break;

    case 4:
        transposeNoBankConflicts<<<grid, threads>>>(d_odata, d_idata, size_x, size_y);
        break;

    case 5:
        transposeCoarseGrained<<<grid, threads>>>(d_odata, d_idata, size_x, size_y);
        break;

    case 6:
        transposeFineGrained<<<grid, threads>>>(d_odata, d_idata, size_x, size_y);
        break;

    case 7:
        transposeDiagonal<<<grid, threads>>>(d_odata, d_idata, size_x, size_y);
        break;
    }
}

// Compares the arrays, with a tolerance
/*@
  requires len == 1048576;
  context reference != NULL && \pointer_length(reference) == len;
  context data != NULL && \pointer_length(data) == len;
  context (\forall* int k; 0 <= k && k < 1048576; Perm({:reference[k]:}, 1\4));
  context (\forall* int k; 0 <= k && k < 1048576; Perm({:data[k]:}, 1\4));
@*/
bool compareData(/*@unique<3>*/ float *reference, /*@unique<3>*/ float *data, unsigned int len, float epsilon, float threshold);

// Compute reference data set
/*@
  requires size_x == 1024 && size_y == 1024;
  context gold != NULL && \pointer_length(gold) == 1048576;
  context idata != NULL && \pointer_length(idata) == 1048576;
  context (\forall* int k; 0 <= k && k < 1048576; Perm({:gold[k]:}, write));
  context (\forall* int k; 0 <= k && k < 1048576; Perm({:idata[k]:}, 1\2));
@*/
void computeTransposeGold(/*@unique<3>*/ float *gold, /*@unique<3>*/ float *idata, const int size_x, const int size_y)
{
    /*@
      loop_invariant 0 <= y && y <= 1024;
      loop_invariant (\forall* int k; 0 <= k && k < 1048576; Perm({:gold[k]:}, write));
      loop_invariant (\forall* int k; 0 <= k && k < 1048576; Perm({:idata[k]:}, 1\2));
    @*/
    for (int y = 0; y < size_y; ++y) {
        /*@
          loop_invariant 0 <= x && x <= 1024;
          loop_invariant (\forall* int k; 0 <= k && k < 1048576; Perm({:gold[k]:}, write));
          loop_invariant (\forall* int k; 0 <= k && k < 1048576; Perm({:idata[k]:}, 1\2));
        @*/
        for (int x = 0; x < size_x; ++x) {
            gold[(x * size_y) + y] = idata[(y * size_x) + x];
        }
    }
}

//@ requires argc >= 1 && argv != NULL && \pointer_length(argv) == argc;
//@ requires (\forall* int i; 0 <= i && i < argc; Perm(argv[i], 1\2));
//@ exits \exit_status == 0 || \exit_status == 1;
int main(int argc, char **argv)
{
    int devID = findCudaDevice(argc, (const char **)argv);

    int size_x = 1024;
    int size_y = 1024;

    // CUDA events
    cudaEvent_t start, stop;

    // size of memory required to store the matrix
    size_t mem_size = sizeof(float) * size_x * size_y;

    // allocate host memory
    /*@unique<3>*/ float *h_idata       = (/*@unique<3>*/ float *)malloc(size_x * size_y * sizeof(float));
    /*@unique<3>*/ float *h_odata       = (/*@unique<3>*/ float *)malloc(size_x * size_y * sizeof(float));
    /*@unique<3>*/ float *transposeGold = (/*@unique<3>*/ float *)malloc(size_x * size_y * sizeof(float));
    // Added: the sample does not check this
    if (h_idata == NULL || h_odata == NULL || transposeGold == NULL) {
        exit(EXIT_FAILURE);
    }

    // allocate device memory
    /*@unique<2>*/ float *d_idata;
    /*@unique<1>*/ float *d_odata;
    checkCudaErrors(cudaMalloc((void **)&d_idata, size_x * size_y * sizeof(float)));
    checkCudaErrors(cudaMalloc((void **)&d_odata, size_x * size_y * sizeof(float)));

    // initialize host data
    /*@
      loop_invariant 0 <= i && i <= 1048576;
      loop_invariant h_idata != NULL && \pointer_length(h_idata) == 1048576;
      loop_invariant (\forall* int k; 0 <= k && k < 1048576; Perm({:h_idata[k]:}, write));
    @*/
    for (int i = 0; i < (size_x * size_y); ++i) {
        h_idata[i] = (float)i;
    }

    // copy host data to device
    checkCudaErrors(cudaMemcpy(d_idata, h_idata, size_x * size_y * sizeof(float), cudaMemcpyHostToDevice));

    // Compute reference transpose solution
    computeTransposeGold(transposeGold, h_idata, size_x, size_y);

    // create events for timing
    checkCudaErrors(cudaEventCreate(&start));
    checkCudaErrors(cudaEventCreate(&stop));

    //
    // loop over different kernels
    //

    bool success = true;

    /*@
      loop_invariant 0 <= k && k <= 8 && size_x == 1024 && size_y == 1024 && mem_size == 4194304;
      loop_invariant Perm(start, write) ** \initialized(start) ** Perm(stop, write) ** \initialized(stop);
      loop_invariant h_idata != NULL && \pointer_length(h_idata) == 1048576;
      loop_invariant (\forall* int k; 0 <= k && k < 1048576; Perm({:h_idata[k]:}, write));
      loop_invariant h_odata != NULL && \pointer_length(h_odata) == 1048576;
      loop_invariant (\forall* int k; 0 <= k && k < 1048576; Perm({:h_odata[k]:}, write));
      loop_invariant transposeGold != NULL && \pointer_length(transposeGold) == 1048576;
      loop_invariant (\forall* int k; 0 <= k && k < 1048576; Perm({:transposeGold[k]:}, write));
      loop_invariant d_idata != NULL && \pointer_length(d_idata) == 1048576;
      loop_invariant (\forall* int k; 0 <= k && k < 1048576; Perm({:d_idata[k]:}, write));
      loop_invariant d_odata != NULL && \pointer_length(d_odata) == 1048576;
      loop_invariant (\forall* int k; 0 <= k && k < 1048576; Perm({:d_odata[k]:}, write));
    @*/
    for (int k = 0; k < 8; k++) {
        // Clear error status
        checkCudaErrors(cudaGetLastError());

        // warmup to avoid timing startup
        launch(k, d_odata, d_idata, size_x, size_y);

        // take measurements for loop over kernel launches
        checkCudaErrors(cudaEventRecord(start, 0));

        /*@
          loop_invariant 0 <= i && i <= 100;
          loop_invariant d_idata != NULL && \pointer_length(d_idata) == 1048576;
          loop_invariant (\forall* int k; 0 <= k && k < 1048576; Perm({:d_idata[k]:}, write));
          loop_invariant d_odata != NULL && \pointer_length(d_odata) == 1048576;
          loop_invariant (\forall* int k; 0 <= k && k < 1048576; Perm({:d_odata[k]:}, write));
        @*/
        for (int i = 0; i < NUM_REPS; i++) {
            launch(k, d_odata, d_idata, size_x, size_y);
            // Ensure no launch failure
            checkCudaErrors(cudaGetLastError());
        }

        checkCudaErrors(cudaEventRecord(stop, 0));
        checkCudaErrors(cudaEventSynchronize(stop));
        float kernelTime;
        checkCudaErrors(cudaEventElapsedTime(&kernelTime, start, stop));

        checkCudaErrors(cudaMemcpy(h_odata, d_odata, size_x * size_y * sizeof(float), cudaMemcpyDeviceToHost));

        // compare with the reference solution
        bool res;
        if (k == 0 || k == 1) {
            res = compareData(h_idata, h_odata, size_x * size_y, 0.01f, 0.0f);
        }
        else if (k == 5 || k == 6) {
            // fine- and coarse-grained kernels are not full
            // transposes, so bypass check
            res = compareData(h_odata, h_odata, size_x * size_y, 0.01f, 0.0f);
        }
        else {
            res = compareData(transposeGold, h_odata, size_x * size_y, 0.01f, 0.0f);
        }

        if (res == false) {
            printf("*** kernel %d FAILED ***\n", k);
            success = false;
        }

        // take measurements for loop inside kernel
        checkCudaErrors(cudaMemcpy(h_odata, d_odata, size_x * size_y * sizeof(float), cudaMemcpyDeviceToHost));

        // compare with the reference solution
        if (k == 0 || k == 1) {
            res = compareData(h_idata, h_odata, size_x * size_y, 0.01f, 0.0f);
        }
        else if (k == 5 || k == 6) {
            // fine- and coarse-grained kernels are not full
            // transposes, so bypass check
            res = compareData(h_odata, h_odata, size_x * size_y, 0.01f, 0.0f);
        }
        else {
            res = compareData(transposeGold, h_odata, size_x * size_y, 0.01f, 0.0f);
        }

        if (res == false) {
            printf("*** kernel %d FAILED ***\n", k);
            success = false;
        }

        // report effective bandwidths
        if (kernelTime > 0) {
            float kernelBandwidth = 2.0f * 1000.0f * mem_size / (1024 * 1024 * 1024) / (kernelTime / NUM_REPS);
            printf("transpose %d, Throughput = %.4f GB/s, Time = %.5f ms, Size = %u fp32 elements, NumDevsUsed = %u, Workgroup = %u\n",
                   k, kernelBandwidth, kernelTime / NUM_REPS, (size_x * size_y), 1, TILE_DIM * BLOCK_ROWS);
        }

        // Reset d_odata to zero before starting the next loop iteration to avoid
        // carrying over results from previous kernels.
        /*@
          loop_invariant 0 <= i && i <= 1048576;
          loop_invariant h_odata != NULL && \pointer_length(h_odata) == 1048576;
          loop_invariant (\forall* int k; 0 <= k && k < 1048576; Perm({:h_odata[k]:}, write));
        @*/
        for (int i = 0; i < (size_x * size_y); ++i) {
            h_odata[i] = 0;
        }
        // copy host data to device
        checkCudaErrors(cudaMemcpy(d_odata, h_odata, size_x * size_y * sizeof(float), cudaMemcpyHostToDevice));
    }

    // cleanup
    free(h_idata);
    free(h_odata);
    free(transposeGold);
    cudaFree(d_idata);
    cudaFree(d_odata);

    checkCudaErrors(cudaEventDestroy(start));
    checkCudaErrors(cudaEventDestroy(stop));

    if (!success) {
        printf("Test failed!\n");
        exit(EXIT_FAILURE);
    }

    printf("Test passed\n");
    exit(EXIT_SUCCESS);
}
