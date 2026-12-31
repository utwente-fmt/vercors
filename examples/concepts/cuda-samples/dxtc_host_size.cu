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

//:: cases CudaSamplesDxtcHostSize
//:: tool silicon
//:: verdict Fail
// vercors-only: compress and computePermutations have no body

/* From NVIDIA/cuda-samples, cpp/5_Domain_Specific/dxtc/dxtc.cu, with VerCors annotations. The host
 * program: main, from the conversion of the image until the memory is freed.
 *
 * Changes:
 * - Reading the image, and writing and comparing the result, are left out: the image is a parameter,
 *   as an array of uint.
 * - The kernel compress has a contract but no body. See dxtc_load.cu, dxtc_colorSums.cu and
 *   dxtc_errors.cu for its parts.
 * - computePermutations has a contract but no body.
 * - The results are an array of uint2 from the start, instead of an array of uint that is cast.
 * - i & 3 is i % 4. The average time is not computed.
 * - Added: a check that malloc succeeds.
 *
 * Assumed: a value of type uint is between 0 and 2^32 - 1.
 *
 * There is a mistake for images whose width or height is not a multiple of 4, here 510 x 512. The
 * number of blocks is rounded up, but the memory for the image and for the results is not. So the
 * kernel reads and writes past the end of that memory, and VerCors rejects the launch. The memory
 * checker of NVIDIA (compute-sanitizer, with --padding 8192) reports the writes. The image of the
 * sample itself is 512 x 512 pixels, see dxtc_host.cu.
 */

#include <cuda_runtime.h>
#include <helper_cuda.h>
#include <helper_functions.h>
#include <helper_timer.h>
#include <assert.h>
#include <stdio.h>
#include <stdlib.h>

typedef unsigned int uint;

#define NUM_THREADS 64 // Number of threads per block.
#define MIN(a, b) ((a) < (b) ? (a) : (b))

/*@
  kernel_dim 1;
  context blockDim.x == 64 && 0 <= blockOffset && gridDim.x <= 16384 && blockOffset <= 1073741824;
  context_everywhere permutations != NULL && \pointer_length(permutations) >= 992;
  context_everywhere image != NULL && \pointer_length(image) >= 16 * (blockOffset + gridDim.x);
  context_everywhere result != NULL && \pointer_length(result) >= blockOffset + gridDim.x;
  context (\forall* int k; 0 <= k && k < 992; Perm({:permutations[k]:}, 1\2097152));
  context (\forall* int k; 0 <= k && k < 16 * (blockOffset + gridDim.x); Perm({:image[k]:}, 1\2097152));
  requires (\forall int k; 0 <= k && k < 992; 0 <= {:permutations[k]:} && permutations[k] < 4294967296);
  requires (\forall int k; 0 <= k && k < 16 * (blockOffset + gridDim.x); 0 <= {:image[k]:} && image[k] < 4294967296);
  context threadIdx.x == 0 ==> Perm({:result[blockIdx.x + blockOffset].x:}, write);
  context threadIdx.x == 0 ==> Perm({:result[blockIdx.x + blockOffset].y:}, write);
@*/
__global__ void compress(/*@unique<1>*/ const uint *permutations, /*@unique<3>*/ const uint *image, /*@unique<2>*/ uint2 *result, int blockOffset);

// From permutations.h
/*@
  context permutations != NULL && \pointer_length(permutations) == 1024;
  context (\forall* int k; 0 <= k && k < 1024; Perm({:permutations[k]:}, write));
  ensures (\forall int k; 0 <= k && k < 1024; 0 <= {:permutations[k]:} && permutations[k] < 4294967296);
@*/
void computePermutations(/*@unique<4>*/ uint *permutations);

/*@
  requires w == 510 && h == 512;
  context data != NULL && \pointer_length(data) == 261120;
  context (\forall* int k; 0 <= k && k < 261120; Perm({:data[k]:}, 1\2));
  context (\forall int k; 0 <= k && k < 261120; 0 <= {:data[k]:} && data[k] < 4294967296);
  context h_result != NULL && \pointer_length(h_result) == 16256;
  context (\forall* int k; 0 <= k && k < 16256; Perm({:h_result[k].x:}, write));
  context (\forall* int k; 0 <= k && k < 16256; Perm({:h_result[k].y:}, write));
@*/
//@ exits \exit_status == 1;
void compressImage(/*@unique<5>*/ uint *data, /*@unique<7>*/ uint2 *h_result, uint w, uint h)
{
    // Allocate input image.
    const uint memSize = w * h * 4;
    assert(0 != memSize);
    /*@unique<6>*/ uint *block_image = (/*@unique<6>*/ uint *)malloc(memSize);
    // Added: the sample does not check this
    if (block_image == NULL) {
        exit(EXIT_FAILURE);
    }

    // Convert linear image to block linear.
    /*@
      loop_invariant 0 <= by && by <= 128;
      loop_invariant block_image != NULL && \pointer_length(block_image) == 261120;
      loop_invariant (\forall* int k; 0 <= k && k < 261120; Perm({:block_image[k]:}, write));
      loop_invariant (\forall* int k; 0 <= k && k < 261120; Perm({:data[k]:}, 1\4));
      loop_invariant (\forall int k; 0 <= k && k < 261120; 0 <= {:data[k]:} && data[k] < 4294967296);
    @*/
    for (uint by = 0; by < h / 4; by++) {
        /*@
          loop_invariant 0 <= bx && bx <= 127;
          loop_invariant (\forall* int k; 0 <= k && k < 261120; Perm({:block_image[k]:}, write));
          loop_invariant (\forall* int k; 0 <= k && k < 261120; Perm({:data[k]:}, 1\8));
          loop_invariant (\forall int k; 0 <= k && k < 261120; 0 <= {:data[k]:} && data[k] < 4294967296);
        @*/
        for (uint bx = 0; bx < w / 4; bx++) {
            /*@
              loop_invariant 0 <= i && i <= 16;
              loop_invariant (\forall* int k; 0 <= k && k < 261120; Perm({:block_image[k]:}, write));
              loop_invariant (\forall* int k; 0 <= k && k < 261120; Perm({:data[k]:}, 1\16));
            @*/
            for (int i = 0; i < 16; i++) {
                const int x = i % 4;
                const int y = i / 4;
                block_image[(by * w / 4 + bx) * 16 + i] = data[(by * 4 + y) * 4 * (w / 4) + bx * 4 + x];
            }
        }
    }
    // a uint is always between these, but VerCors does not know that
    //@ assume (\forall int k; 0 <= k && k < 261120; 0 <= {:block_image[k]:} && block_image[k] < 4294967296);

    // copy into global mem
    /*@unique<3>*/ uint *d_data = NULL;
    checkCudaErrors(cudaMalloc((void **)&d_data, memSize));

    // Result
    /*@unique<2>*/ uint2 *d_result = NULL;
    const uint compressedBlocks = (w / 4) * (h / 4);
    checkCudaErrors(cudaMalloc((void **)&d_result, compressedBlocks * sizeof(uint2)));

    // Compute permutations.
    /*@unique<4>*/ uint permutations[1024];
    computePermutations(permutations);

    // Copy permutations host to devie.
    /*@unique<1>*/ uint *d_permutations = NULL;
    checkCudaErrors(cudaMalloc((void **)&d_permutations, 1024 * sizeof(uint)));
    checkCudaErrors(cudaMemcpy(d_permutations, permutations, 1024 * sizeof(uint), cudaMemcpyHostToDevice));

    // create a timer
    StopWatchInterface *timer = NULL;
    sdkCreateTimer(&timer);

    // Copy image from host to device
    checkCudaErrors(cudaMemcpy(d_data, block_image, memSize, cudaMemcpyHostToDevice));

    // Determine launch configuration and run timed computation numIterations
    // times
    uint blocks = ((w + 3) / 4) * ((h + 3) / 4); // rounds up by 1 block in each dim if %4 != 0

    int            devID;
    cudaDeviceProp deviceProp;

    // get number of SMs on this GPU
    checkCudaErrors(cudaGetDevice(&devID));
    checkCudaErrors(cudaGetDeviceProperties(&deviceProp, devID));

    // Restrict the numbers of blocks to launch on low end GPUs to avoid kernel
    // timeout
    int blocksPerLaunch = MIN(blocks, 768 * deviceProp.multiProcessorCount);

    printf("Running DXT Compression on %u x %u image...\n", w, h);
    printf("\n%u Blocks, %u Threads per Block, %u Threads in Grid...\n\n", blocks, NUM_THREADS, blocks * NUM_THREADS);
    int numIterations = 1;

    /*@
      loop_invariant -1 <= i && i <= 1;
      loop_invariant d_data != NULL && \pointer_length(d_data) == 261120;
      loop_invariant (\forall* int k; 0 <= k && k < 261120; Perm({:d_data[k]:}, write));
      loop_invariant (\forall int k; 0 <= k && k < 261120; 0 <= {:d_data[k]:} && d_data[k] < 4294967296);
      loop_invariant d_permutations != NULL && \pointer_length(d_permutations) == 1024;
      loop_invariant (\forall* int k; 0 <= k && k < 1024; Perm({:d_permutations[k]:}, write));
      loop_invariant (\forall int k; 0 <= k && k < 1024; 0 <= {:d_permutations[k]:} && d_permutations[k] < 4294967296);
      loop_invariant d_result != NULL && \pointer_length(d_result) == 16256;
      loop_invariant (\forall* int k; 0 <= k && k < 16256; Perm({:d_result[k].x:}, write));
      loop_invariant (\forall* int k; 0 <= k && k < 16256; Perm({:d_result[k].y:}, write));
    @*/
    for (int i = -1; i < numIterations; ++i) {
        if (i == 0) {
            checkCudaErrors(cudaDeviceSynchronize());
            sdkStartTimer(&timer);
        }

        /*@
          loop_invariant 0 <= j;
          loop_invariant d_data != NULL && \pointer_length(d_data) == 261120;
          loop_invariant (\forall* int k; 0 <= k && k < 261120; Perm({:d_data[k]:}, write));
          loop_invariant (\forall int k; 0 <= k && k < 261120; 0 <= {:d_data[k]:} && d_data[k] < 4294967296);
          loop_invariant d_permutations != NULL && \pointer_length(d_permutations) == 1024;
          loop_invariant (\forall* int k; 0 <= k && k < 1024; Perm({:d_permutations[k]:}, write));
          loop_invariant (\forall int k; 0 <= k && k < 1024; 0 <= {:d_permutations[k]:} && d_permutations[k] < 4294967296);
          loop_invariant d_result != NULL && \pointer_length(d_result) == 16256;
          loop_invariant (\forall* int k; 0 <= k && k < 16256; Perm({:d_result[k].x:}, write));
          loop_invariant (\forall* int k; 0 <= k && k < 16256; Perm({:d_result[k].y:}, write));
        @*/
        for (int j = 0; j < (int)blocks; j += blocksPerLaunch) {
            compress<<<MIN(blocksPerLaunch, blocks - j), NUM_THREADS>>>(d_permutations, d_data, d_result, j);
        }
    }

    getLastCudaError("compress");

    // sync to host, stop timer, record perf
    checkCudaErrors(cudaDeviceSynchronize());
    sdkStopTimer(&timer);

    // copy result data from device to host
    checkCudaErrors(cudaMemcpy(h_result, d_result, compressedBlocks * sizeof(uint2), cudaMemcpyDeviceToHost));

    // Free allocated resources and exit
    checkCudaErrors(cudaFree(d_permutations));
    checkCudaErrors(cudaFree(d_data));
    checkCudaErrors(cudaFree(d_result));
    free(block_image);
    sdkDeleteTimer(&timer);
}
