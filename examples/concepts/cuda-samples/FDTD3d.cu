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

//:: cases CudaSamplesFDTD3d
//:: tool silicon
//:: verdict Pass
// vercors-only: the kernel has no body

/* From NVIDIA/cuda-samples, cpp/5_Domain_Specific/FDTD3d, with VerCors annotations: the whole program.
 *
 * The main part of the host: the function fdtdGPU, which computes a number of steps and swaps the
 * two buffers after each step. The kernel has a contract but no body here. It is verified with
 * this contract in FDTD3d_kernel.cu.
 *
 * Changes:
 * - The size of the volume is 384 by 384 by 128 and that of the blocks is 32 by 16. The sample
 *   computes these from the properties of the GPU and the command line.
 * - The code to measure the time, which is off by default, is on (GPU_PROFILING), so that it is
 *   verified too.
 *
 * Verified: memory safety and race freedom of the host, for any number of steps. The sample does
 * not check whether the launches succeed, so that is assumed.
 *
 * Use --no-infer-heap-context-into-frame and --no-dead-code-check, which save time.
 */

#include <cuda_runtime.h>
#include <helper_cuda.h>
#include <stdio.h>
#include <stdlib.h>

#define GPU_PROFILING
#define k_blockDimX    32
#define k_blockDimMaxY 16
#define RADIUS 4

__constant__ float stencil[RADIUS + 1];

// The kernel, with the contract that is verified in FDTD3d_kernel.cu
/*@
  kernel_dim 2;
  context blockDim.x == 32 && blockDim.y == 16 && gridDim.x == 12 && gridDim.y == 24;
  context_everywhere dimx == 384 && dimy == 384 && dimz == 128;
  context_everywhere output != NULL && \pointer_length(output) == 20898304;
  context_everywhere input != NULL && \pointer_length(input) == 20898304;
  context (\forall* int k; 0 <= k && k < 20898304; Perm({:input[k]:}, 1\1048576));
  context (\forall* int k; 0 <= k && k < 5; Perm({:stencil[k]:}, 1\1048576));
  context (\forall* int z; 0 <= z && z < 128; Perm({:output[616228 + threadIdx.x + 32 * blockIdx.x + 392 * threadIdx.y + 6272 * blockIdx.y + 153664 * z]:}, write));
@*/
__global__ void
FiniteDifferencesKernel(/*@unique<1>*/ float *output, /*@unique<1>*/ const float *input, const int dimx, const int dimy, const int dimz);

/*@
  requires cuda_assume_launch_succeeds();
  requires dimx == 384 && dimy == 384 && dimz == 128 && radius == 4 && timesteps >= 0;
  requires argc >= 1 && argv != NULL && \pointer_length(argv) == argc;
  context output != NULL && \pointer_length(output) == 20898304 && input != NULL && \pointer_length(input) == 20898304 && coeff != NULL && \pointer_length(coeff) == 5;
  context (\forall* int k; 0 <= k && k < 20898304; Perm({:output[k]:}, write));
  context (\forall* int k; 0 <= k && k < 20898304; Perm({:input[k]:}, 1\2));
  context (\forall* int k; 0 <= k && k < 5; Perm({:coeff[k]:}, 1\2));
  context (\forall* int k; 0 <= k && k < 5; Perm({:stencil[k]:}, write));
@*/
//@ exits \exit_status == 1;
bool fdtdGPU(/*@unique<3>*/ float *output, /*@unique<4>*/ float *input, /*@unique<5>*/ float *coeff, const int dimx, const int dimy, const int dimz, const int radius, const int timesteps, const int argc, const char **argv)
{
    const int    outerDimx    = dimx + 2 * radius;
    const int    outerDimy    = dimy + 2 * radius;
    const int    outerDimz    = dimz + 2 * radius;
    const int    volumeSize   = outerDimx * outerDimy * outerDimz;
    int          deviceCount  = 0;
    int          targetDevice = 0;
    /*@unique<1>*/ float *bufferOut    = 0;
    /*@unique<1>*/ float *bufferIn     = 0;

    // Ensure that the inner data starts on a 128B boundary
    const int padding          = 32 - radius; // 128 / sizeof(float)
    const int paddedVolumeSize = volumeSize + padding;

#ifdef GPU_PROFILING
    cudaEvent_t profileStart     = 0;
    cudaEvent_t profileEnd       = 0;
    const int   profileTimesteps = timesteps - 1;

    if (profileTimesteps < 1) {
        printf(" cannot profile with fewer than two timesteps (timesteps=%d), profiling is disabled.\n", timesteps);
    }
#endif

    // Check the radius is valid
    if (radius != RADIUS) {
        printf("radius is invalid, must be %d - see kernel for details.\n", RADIUS);
        exit(EXIT_FAILURE);
    }

    // Get the number of CUDA enabled GPU devices
    checkCudaErrors(cudaGetDeviceCount(&deviceCount));

    // Select target device (device 0 by default)
    targetDevice = findCudaDevice(argc, (const char **)argv);

    checkCudaErrors(cudaSetDevice(targetDevice));

    // Allocate memory buffers
    checkCudaErrors(cudaMalloc((void **)&bufferOut, paddedVolumeSize * sizeof(float)));
    checkCudaErrors(cudaMalloc((void **)&bufferIn, paddedVolumeSize * sizeof(float)));

    // Set the block size
    dim3 dimBlock(k_blockDimX, k_blockDimMaxY);
    dim3 dimGrid(dimx / k_blockDimX, dimy / k_blockDimMaxY);

    // Copy the input to the device input buffer
    checkCudaErrors(cudaMemcpy(bufferIn + padding, input, volumeSize * sizeof(float), cudaMemcpyHostToDevice));

    // Copy the input to the device output buffer (actually only need the halo)
    checkCudaErrors(cudaMemcpy(bufferOut + padding, input, volumeSize * sizeof(float), cudaMemcpyHostToDevice));

    // Copy the coefficients to the device coefficient buffer
    checkCudaErrors(cudaMemcpyToSymbol(stencil, coeff, (radius + 1) * sizeof(float)));

#ifdef GPU_PROFILING
    // Create the events
    checkCudaErrors(cudaEventCreate(&profileStart));
    checkCudaErrors(cudaEventCreate(&profileEnd));
#endif

    // Execute the FDTD
    /*@ device @*/ /*@unique<1>*/ float *bufferSrc = bufferIn + padding;
    /*@ device @*/ /*@unique<1>*/ float *bufferDst = bufferOut + padding;
    printf(" GPU FDTD loop\n");

#ifdef GPU_PROFILING
    // Enqueue start event
    checkCudaErrors(cudaEventRecord(profileStart, 0));
#endif

    /*@
      loop_invariant 0 <= it && it <= timesteps;
      loop_invariant Perm(dimBlock, write) ** dimBlock.x == 32 ** dimBlock.y == 16 ** dimBlock.z == 1;
      loop_invariant Perm(dimGrid, write) ** dimGrid.x == 12 ** dimGrid.y == 24 ** dimGrid.z == 1;
      loop_invariant bufferIn != NULL && \pointer_length(bufferIn) == 20898332 && \pointer_block_offset(bufferIn) == 0;
      loop_invariant bufferOut != NULL && \pointer_length(bufferOut) == 20898332 && \pointer_block_offset(bufferOut) == 0;
      // The buffers are swapped in every step
      loop_invariant (it % 2 == 0 && bufferSrc == bufferIn + 28 && bufferDst == bufferOut + 28) || (it % 2 == 1 && bufferSrc == bufferOut + 28 && bufferDst == bufferIn + 28);
      loop_invariant (\forall* int k; 0 <= k && k < 20898332; Perm({:bufferIn[k]:}, write));
      loop_invariant (\forall* int k; 0 <= k && k < 20898332; Perm({:bufferOut[k]:}, write));
      loop_invariant (\forall* int k; 0 <= k && k < 5; Perm({:stencil[k]:}, write));
    @*/
    for (int it = 0; it < timesteps; it++) {
        printf("\tt = %d ", it);

        // Launch the kernel
        printf("launch kernel\n");
        //@ assert (\forall int k; 0 <= k && k < 20898304; {:bufferSrc + k:} == (bufferSrc == bufferIn + 28 ? bufferIn + (k + 28) : bufferOut + (k + 28)));
        //@ assert (\forall int k; 0 <= k && k < 20898304; {:bufferDst + k:} == (bufferDst == bufferIn + 28 ? bufferIn + (k + 28) : bufferOut + (k + 28)));
        FiniteDifferencesKernel<<<dimGrid, dimBlock>>>(bufferDst, bufferSrc, dimx, dimy, dimz);

        // Toggle the buffers
        /*@ device @*/ /*@unique<1>*/ float *tmp = bufferDst;
        bufferDst  = bufferSrc;
        bufferSrc  = tmp;
    }

    printf("\n");

#ifdef GPU_PROFILING
    // Enqueue end event
    checkCudaErrors(cudaEventRecord(profileEnd, 0));
#endif

    // Wait for the kernel to complete
    checkCudaErrors(cudaDeviceSynchronize());

    // Read the result back, result is in bufferSrc (after final toggle)
    //@ assert (\forall int k; 0 <= k && k < 20898304; {:bufferSrc + k:} == (bufferSrc == bufferIn + 28 ? bufferIn + (k + 28) : bufferOut + (k + 28)));
    checkCudaErrors(cudaMemcpy(output, bufferSrc, volumeSize * sizeof(float), cudaMemcpyDeviceToHost));

// Report time
#ifdef GPU_PROFILING
    float elapsedTimeMS = 0;

    if (profileTimesteps > 0) {
        checkCudaErrors(cudaEventElapsedTime(&elapsedTimeMS, profileStart, profileEnd));
    }

    if (profileTimesteps > 0) {
        // Convert milliseconds to seconds
        double elapsedTime    = elapsedTimeMS * 1.0e-3;
        double avgElapsedTime = elapsedTime / (double)profileTimesteps;
        // Determine number of computations per timestep
        size_t pointsComputed = dimx * dimy * dimz;
        // Determine throughput
        double throughputM = 1.0e-6 * (double)pointsComputed / avgElapsedTime;
        printf("FDTD3d, Throughput = %.4f MPoints/s, Time = %.5f s, Size = %u Points, NumDevsUsed = %u, Blocksize = %u\n",
               throughputM, avgElapsedTime, pointsComputed, 1, dimBlock.x * dimBlock.y);
    }
#endif

    // Cleanup
    if (bufferIn) {
        checkCudaErrors(cudaFree(bufferIn));
    }

    if (bufferOut) {
        checkCudaErrors(cudaFree(bufferOut));
    }

#ifdef GPU_PROFILING
    if (profileStart) {
        checkCudaErrors(cudaEventDestroy(profileStart));
    }

    if (profileEnd) {
        checkCudaErrors(cudaEventDestroy(profileEnd));
    }
#endif

    return true;
}
