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

//:: cases CudaSamplesAsyncAPI
//:: tool silicon
//:: verdict Pass
// vercors-only: nvcc needs helper_cuda.h from cuda-samples/Common

/* From NVIDIA/cuda-samples, cpp/0_Introduction/asyncAPI/asyncAPI.cu, with
 * VerCors annotations.
 *
 * Verified: memory safety and race freedom of the kernel and the host code,
 * where the CPU works while the GPU does: the host does not use a and d_a
 * before the event stop is done. The sample does not check whether giving the
 * copies and the kernel to the GPU succeeds, so that is assumed in main.
 */

/*
 * This sample illustrates the usage of CUDA events for both GPU timing and
 * overlapping CPU and GPU execution.  Events are inserted into a stream
 * of CUDA calls.  Since CUDA stream calls are asynchronous, the CPU can
 * perform computations while GPU is executing (including DMA memcopies
 * between the host and device).  CPU can query CUDA events to determine
 * whether GPU has completed tasks.
 */

// includes, system
#include <stdio.h>

// includes CUDA Runtime
#include <cuda_profiler_api.h>
#include <cuda_runtime.h>

// includes, project
#include <helper_cuda.h>
#include <helper_functions.h> // helper utility functions

// n = 16 * 1024 * 1024 elements, 512 threads per block
//@ inline pure int N() = 16777216;
/*@
  extract_body
  kernel_dim 1;
  context blockDim.x == 512;
  context_everywhere g_data != NULL && \pointer_length(g_data) == 512 * gridDim.x;
  context Perm({:g_data[\gtid]:}, write);
  ensures {:g_data[\gtid]:} == \old(g_data[\gtid]) + inc_value;
@*/
__global__ void increment_kernel(/*@unique<1>*/ int *g_data, int inc_value)
{
    int idx     = blockIdx.x * blockDim.x + threadIdx.x;
    g_data[idx] = g_data[idx] + inc_value;
}

/*@
  context n >= 0 && data != NULL && \pointer_length(data) >= n;
  context (\forall* int i; 0 <= i && i < n; Perm(data[i], 1\2));
@*/
bool correct_output(/*@unique<2>*/ int *data, const int n, const int x)
{
    /*@
      loop_invariant 0 <= i && i <= n;
      loop_invariant data != NULL && \pointer_length(data) >= n;
      loop_invariant (\forall* int j; 0 <= j && j < n; Perm(data[j], 1\2));
    @*/
    for (int i = 0; i < n; i++)
        if (data[i] != x) {
            printf("Error! data[%d] = %d, ref = %d\n", i, data[i], x);
            return false;
        }

    return true;
}

// argv holds argc arguments
//@ requires argc >= 1 && argv != NULL && \pointer_length(argv) == argc;
//@ requires (\forall* int i; 0 <= i && i < argc; Perm(argv[i], 1\2));
// The GPU accepts the copies and the kernel
//@ requires cuda_assume_copies_succeed() && cuda_assume_launch_succeeds() && cuda_assume_streams_succeed();
//@ exits \exit_status == 0 || \exit_status == 1;
int main(int argc, char *argv[])
{
    int            devID;
    cudaDeviceProp deviceProps;

    printf("[%s] - Starting...\n", argv[0]);

    // This will pick the best possible CUDA capable device
    devID = findCudaDevice(argc, (const char **)argv);

    // get device name
    checkCudaErrors(cudaGetDeviceProperties(&deviceProps, devID));
    printf("CUDA device [%s]\n", deviceProps.name);

    int n      = 16 * 1024 * 1024;
    int nbytes = n * sizeof(int);
    int value  = 26;

    // allocate host memory
    /*@unique<2>*/ int *a = 0;
    checkCudaErrors(cudaMallocHost((void **)&a, nbytes));
    memset(a, 0, nbytes);

    // allocate device memory
    /*@unique<1>*/ int *d_a = 0;
    checkCudaErrors(cudaMalloc((void **)&d_a, nbytes));
    checkCudaErrors(cudaMemset(d_a, 255, nbytes));

    // set kernel launch configuration
    dim3 threads = dim3(512, 1);
    dim3 blocks  = dim3(n / threads.x, 1);

    // create cuda event handles
    cudaEvent_t start, stop;
    checkCudaErrors(cudaEventCreate(&start));
    checkCudaErrors(cudaEventCreate(&stop));

    StopWatchInterface *timer = NULL;
    sdkCreateTimer(&timer);
    sdkResetTimer(&timer);

    checkCudaErrors(cudaDeviceSynchronize());
    float gpu_time = 0.0f;

    // asynchronously issue work to the GPU (all to stream 0)
    checkCudaErrors(cudaProfilerStart());
    sdkStartTimer(&timer);
    cudaEventRecord(start, 0);
    cudaMemcpyAsync(d_a, a, nbytes, cudaMemcpyHostToDevice, 0);
    increment_kernel<<<blocks, threads>>>(d_a, value);
    cudaMemcpyAsync(a, d_a, nbytes, cudaMemcpyDeviceToHost, 0);
    cudaEventRecord(stop, 0);
    sdkStopTimer(&timer);
    checkCudaErrors(cudaProfilerStop());

    // have CPU do some work while waiting for stage 1 to finish
    unsigned long int counter = 0;

    /*@
      // the locals whose address is taken (so they are on the heap)
      loop_invariant Perm(start, write) ** Perm(stop, write) ** Perm(timer, write);
      loop_invariant Perm(gpu_time, write);
      loop_invariant a != NULL && \pointer_length(a) == N();
      // the event stop holds the permissions: the work before it uses a and d_a
      loop_invariant Perm(cuda_event_record(start)[0], write);
      loop_invariant Perm(cuda_event_record(stop)[0], write);
      loop_invariant cuda_record_stream(cuda_event(start)) == 0 && cuda_record_event(cuda_event(start)) == start;
      loop_invariant cuda_record_stream(cuda_event(stop)) == 0 && cuda_record_event(cuda_event(stop)) == stop;
      loop_invariant (\forall* int i; 0 <= i && i < N(); Perm({:\stream_view(cuda_event(stop), a)[i]:}, write));
      loop_invariant d_a != NULL && \pointer_length(d_a) == N();
      loop_invariant (\forall* int i; 0 <= i && i < N(); Perm({:\stream_view(cuda_event(stop), d_a)[i]:}, write));
    @*/
    while (cudaEventQuery(stop) == cudaErrorNotReady) {
        counter++;
    }

    checkCudaErrors(cudaEventElapsedTime(&gpu_time, start, stop));

    // print the cpu and gpu times
    printf("time spent executing by the GPU: %.2f\n", gpu_time);
    printf("time spent by CPU in CUDA calls: %.2f\n", sdkGetTimerValue(&timer));
    printf("CPU executed %lu iterations while waiting for GPU to finish\n", counter);

    // check the output for correctness
    bool bFinalResults = correct_output(a, n, value);

    // release resources
    checkCudaErrors(cudaEventDestroy(start));
    checkCudaErrors(cudaEventDestroy(stop));
    checkCudaErrors(cudaFreeHost(a));
    checkCudaErrors(cudaFree(d_a));

    exit(bFinalResults ? EXIT_SUCCESS : EXIT_FAILURE);
}
