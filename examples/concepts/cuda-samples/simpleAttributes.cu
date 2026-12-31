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

//:: cases CudaSamplesSimpleAttributes
//:: tool silicon
//:: verdict Pass
// vercors-only: nvcc needs helper_cuda.h from cuda-samples/Common

/* From NVIDIA/cuda-samples, cpp/0_Introduction/simpleAttributes/simpleAttributes.cu, with VerCors
 * annotations: the whole program.
 *
 * Changes:
 * - All accesses that race in the sample (see simpleAttributes_race.cu) are atomic.
 * - The shared variable hit is an array of one element.
 * - The policy of the cache, which does not influence the result, does not get its base_ptr: VerCors
 *   does not support the cast to void* of a pointer with a unique type. The initializer = {0} of a struct
 *   is left out too; all fields are set after it.
 * - The number of blocks is 65535, which is the value of maxGridSize[1] on all GPUs.
 * - The program stops when the size of the cache is 0, since the kernel divides by the size.
 *
 * Verified: memory safety and race freedom of the kernel and the host, for a cache of any size.
 * (Integers do not wrap in VerCors. In C, idx = -idx overflows for the smallest number, which is not
 * covered. Termination of the loop in the kernel is assumed.)
 *
 * Use --opaque-bitwise-operators: the bit operations are then arithmetic on powers of two.
 */

#include <cstdint>
#include <cstdio>
#include <cstdlib>
#include <cuda_runtime.h>
#include <helper_cuda.h>
#include <helper_functions.h>

/*@
  ensures Perm(\result.base_ptr, write) ** Perm(\result.num_bytes, write) ** Perm(\result.hitRatio, write) ** Perm(\result.hitProp, write) ** Perm(\result.missProp, write);
@*/
cudaAccessPolicyWindow initAccessPolicyWindow(void)
{
    cudaAccessPolicyWindow accessPolicyWindow;
    accessPolicyWindow.base_ptr               = (void *)0;
    accessPolicyWindow.num_bytes              = 0;
    accessPolicyWindow.hitRatio               = 0.f;
    accessPolicyWindow.hitProp                = cudaAccessPropertyNormal;
    accessPolicyWindow.missProp               = cudaAccessPropertyStreaming;
    return accessPolicyWindow;
}

/*@
  extract_body
  kernel_dim 2;
  context blockDim.x == 32 && blockDim.y == 32;
  // tID is a number of 32 bits
  requires gridDim.x <= 65535 && gridDim.y == 1;
  context_everywhere data != NULL && dataSize > 0 && \pointer_length(data) == dataSize;
  context_everywhere trash != NULL && bigDataSize > 0 && \pointer_length(trash) == bigDataSize;
  // All threads use all of the memory, so only atomic operations can access it
  kernel_invariant (\forall* int j; 0 <= j && j < dataSize; Perm({:data[j]:}, write));
  kernel_invariant (\forall* int j; 0 <= j && j < bigDataSize; Perm({:trash[j]:}, write));
  kernel_invariant Perm(hit[0], write);
@*/
static __global__ void kernCacheSegmentTest(/*@unique<1>*/ int *data, int dataSize, /*@unique<2>*/ int *trash, int bigDataSize, int hitCount)
{
    __shared__ unsigned int hit[1];
    int                     row    = blockIdx.y * blockDim.y + threadIdx.y;
    int                     col    = blockIdx.x * blockDim.x + threadIdx.x;
    int                     tID    = row * blockDim.y + col;
    uint32_t                psRand = tID;

    atomicExch(&hit[0], 0);
    __syncthreads();
    /*@
      loop_invariant 0 <= psRand && psRand < 4294967296;
      // The threads together increase hit until it is hitCount
      decreases assume;
    @*/
    while (atomicAdd(&hit[0], 0) < hitCount) {
        psRand ^= psRand << 13;
        psRand ^= psRand >> 17;
        psRand ^= psRand << 5;

        int idx = tID - psRand;
        if (idx < 0) {
            idx = -idx;
        }

        if ((tID % 2) == 0) {
            int other = atomicAdd(&data[idx % dataSize], 0);
            atomicAdd(&data[psRand % dataSize], other);
        }
        else {
            int other = atomicAdd(&trash[idx % bigDataSize], 0);
            atomicAdd(&trash[psRand % bigDataSize], other);
        }

        atomicAdd(&hit[0], 1);
    }
}

//@ exits \exit_status == 0 || \exit_status == 1 || \exit_status == 2;
int main(int argc, char **argv)
{
    cudaAccessPolicyWindow accessPolicyWindow;
    cudaDeviceProp         deviceProp;
    cudaStreamAttrValue    streamAttrValue;
    cudaStream_t           stream;
    cudaStreamAttrID       streamAttrID;
    /*@unique<1>*/ int    *dataDevicePointer;
    /*@unique<3>*/ int    *dataHostPointer;
    int                    dataSize;
    /*@unique<2>*/ int    *bigDataDevicePointer;
    /*@unique<4>*/ int    *bigDataHostPointer;
    int                    bigDataSize;
    StopWatchInterface    *timer = 0;

    // use command-line specified CUDA device, otherwise use device with highest
    // Gflops/s
    int devID = findCudaDevice(argc, (const char **)argv);
    sdkCreateTimer(&timer);
    sdkStartTimer(&timer);
    // Get device properties
    checkCudaErrors(cudaGetDeviceProperties(&deviceProp, devID));
    dim3 blocks(65535, 1);
    dim3 threads(32, 32);

    // Make sure device the l2 optimization
    if (deviceProp.persistingL2CacheMaxSize == 0) {
        printf("Waiving execution as device %d does not support persisting L2 Caching\n", devID);
        exit(EXIT_WAIVED);
    }

    // Create stream to assiocate with window
    checkCudaErrors(cudaStreamCreate(&stream));

    // Set the amount of l2 cache that will be persisting to maximum the device
    // can support
    checkCudaErrors(cudaDeviceSetLimit(cudaLimitPersistingL2CacheSize, deviceProp.persistingL2CacheMaxSize));

    // Stream attribute to set
    streamAttrID = cudaStreamAttributeAccessPolicyWindow;

    // Default window
    streamAttrValue.accessPolicyWindow = initAccessPolicyWindow();
    accessPolicyWindow                 = initAccessPolicyWindow();

    // Allocate size of both buffers
    bigDataSize = (deviceProp.l2CacheSize * 4) / sizeof(int);
    dataSize    = (deviceProp.l2CacheSize / 4) / sizeof(int);

    // Added: the kernel divides by the sizes
    if (dataSize == 0) {
        exit(EXIT_WAIVED);
    }

    // Allocate data
    checkCudaErrors(cudaMallocHost(&dataHostPointer, dataSize * sizeof(int)));
    checkCudaErrors(cudaMallocHost(&bigDataHostPointer, bigDataSize * sizeof(int)));

    /*@
      loop_invariant 0 <= i && i <= bigDataSize && 0 < dataSize && dataSize <= bigDataSize;
      loop_invariant dataHostPointer != NULL && \pointer_length(dataHostPointer) == dataSize;
      loop_invariant bigDataHostPointer != NULL && \pointer_length(bigDataHostPointer) == bigDataSize;
      loop_invariant (\forall* int k; 0 <= k && k < dataSize; Perm({:dataHostPointer[k]:}, write));
      loop_invariant (\forall* int k; 0 <= k && k < bigDataSize; Perm({:bigDataHostPointer[k]:}, write));
    @*/
    for (int i = 0; i < bigDataSize; ++i) {
        if (i < dataSize) {
            dataHostPointer[i] = i;
        }

        bigDataHostPointer[bigDataSize - i - 1] = i;
    }

    checkCudaErrors(cudaMalloc((void **)&dataDevicePointer, dataSize * sizeof(int)));
    checkCudaErrors(cudaMalloc((void **)&bigDataDevicePointer, bigDataSize * sizeof(int)));
    checkCudaErrors(cudaMemcpyAsync(dataDevicePointer, dataHostPointer, dataSize * sizeof(int), cudaMemcpyHostToDevice, stream));
    checkCudaErrors(cudaMemcpyAsync(bigDataDevicePointer, bigDataHostPointer, bigDataSize * sizeof(int), cudaMemcpyHostToDevice, stream));

    // Make a window for the buffer of interest
    accessPolicyWindow.num_bytes       = dataSize * sizeof(int);
    accessPolicyWindow.hitRatio        = 1.f;
    accessPolicyWindow.hitProp         = cudaAccessPropertyPersisting;
    accessPolicyWindow.missProp        = cudaAccessPropertyNormal;
    streamAttrValue.accessPolicyWindow = accessPolicyWindow;

    // Assign window to stream
    checkCudaErrors(cudaStreamSetAttribute(stream, streamAttrID, &streamAttrValue));

    // Demote any previous persisting lines
    checkCudaErrors(cudaCtxResetPersistingL2Cache());

    checkCudaErrors(cudaStreamSynchronize(stream));
    kernCacheSegmentTest<<<blocks, threads, 0, stream>>>(dataDevicePointer, dataSize, bigDataDevicePointer, bigDataSize, 0xAFFFF);

    checkCudaErrors(cudaStreamSynchronize(stream));
    // check if kernel execution generated and error
    getLastCudaError("Kernel execution failed");

    // Free memory
    checkCudaErrors(cudaFreeHost(dataHostPointer));
    checkCudaErrors(cudaFreeHost(bigDataHostPointer));
    checkCudaErrors(cudaFree(dataDevicePointer));
    checkCudaErrors(cudaFree(bigDataDevicePointer));

    sdkStopTimer(&timer);
    printf("Processing time: %f (ms)\n", sdkGetTimerValue(&timer));
    sdkDeleteTimer(&timer);

    exit(EXIT_SUCCESS);
}
