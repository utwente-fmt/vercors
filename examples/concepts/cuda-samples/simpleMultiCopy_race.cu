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

//:: cases CudaSamplesSimpleMultiCopyRace
//:: tool silicon
//:: verdict Fail
// vercors-only: nvcc needs helper_cuda.h from cuda-samples/Common

/* From NVIDIA/cuda-samples, cpp/0_Introduction/simpleMultiCopy/simpleMultiCopy.cu, with
 * VerCors annotations: the kernel, and the loop of processWithStreams(1) with SIMULATE_IO.
 * With one stream, current_stream and next_stream are both 0, so the arrays of streams,
 * events and buffers have one element, and are ordinary variables here. The loop
 * is in a function with a contract, cycles, for any number of repetitions above 0 (the sample
 * has 10). Calls are assumed to succeed.
 *
 * Use --no-dead-code-check and --backend-option --moreJoins=1, which save time.
 *
 * The order of the calls is that of the sample. VerCors rejects it: in the second iteration,
 * the host reads h_data_out while the GPU may still write it, and writes h_data_in while the
 * GPU may still read it. The host only waits for cycleDone after that.
 */

#include <stdio.h>
#include <cuda_runtime.h>
#include <helper_cuda.h>

#define SIMULATE_IO

/*@
  extract_body
  kernel_dim 1;
  context blockDim.x == 512;
  context_everywhere N == 512 * gridDim.x && inner_reps == 5;
  context_everywhere g_out != NULL && \pointer_length(g_out) == N;
  context_everywhere g_in != NULL && \pointer_length(g_in) == N;
  context Perm({:g_in[\gtid]:}, write) ** Perm({:2:g_out[\gtid]:}, write);
  ensures {:2:g_out[\gtid]:} == g_in[\gtid] + 1;
@*/
__global__ void incKernel(/*@unique<1>*/ int *g_out, /*@unique<2>*/ int *g_in, int N, int inner_reps)
{
    int idx = blockIdx.x * blockDim.x + threadIdx.x;

    if (idx < N) {
        /*@
          loop_invariant 0 <= i && i <= inner_reps;
          loop_invariant Perm(g_in[idx], write) ** Perm(g_out[idx], write);
          loop_invariant i > 0 ==> g_out[idx] == g_in[idx] + 1;
          decreases inner_reps - i;
        @*/
        for (int i = 0; i < inner_reps; ++i) {
            g_out[idx] = g_in[idx] + 1;
        }
    }
}

// The loop of processWithStreams
/*@
  requires nreps > 0;
  requires cuda_assume_launch_succeeds() && cuda_assume_copies_succeed() && cuda_assume_streams_succeed();
  context N > 0 && N % 512 == 0 && N <= 536870912 && inner_reps == 5;
  context h_in != NULL && \pointer_length(h_in) == N && \pointer_block_offset(h_in) == 0;
  context h_out != NULL && \pointer_length(h_out) == N && \pointer_block_offset(h_out) == 0;
  context d_in != NULL && \pointer_length(d_in) == N && \pointer_block_offset(d_in) == 0;
  context d_out != NULL && \pointer_length(d_out) == N && \pointer_block_offset(d_out) == 0;
  context h_data_source != NULL && \pointer_length(h_data_source) == N && \pointer_block_offset(h_data_source) == 0;
  context h_data_sink != NULL && \pointer_length(h_data_sink) == N && \pointer_block_offset(h_data_sink) == 0;
  context (\forall* int k; 0 <= k && k < N; Perm({:h_data_source[k]:}, write));
  context (\forall* int k; 0 <= k && k < N; Perm({:h_data_sink[k]:}, write));
  context cuda_stream(stream);
  context Perm(cuda_event_record(cycleDone)[0], write);
  context cuda_record_stream(cuda_event(cycleDone)) == stream && cuda_record_event(cuda_event(cycleDone)) == cycleDone;
  requires (\forall* int k; 0 <= k && k < N; Perm({:h_in[k]:}, 1\2));
  requires (\forall* int k; 0 <= k && k < N; Perm({:h_in[k]:}, 1\2));
  requires (\forall* int k; 0 <= k && k < N; Perm({:h_out[k]:}, write));
  requires (\forall* int k; 0 <= k && k < N; Perm({:d_in[k]:}, write));
  requires (\forall* int k; 0 <= k && k < N; Perm({:d_out[k]:}, write));
  // after the first iteration, the event holds the buffers (a copy only reads h_in, so the host keeps a half)
  ensures (\forall* int k; 0 <= k && k < N; Perm({:h_in[k]:}, 1\2));
  ensures (\forall* int k; 0 <= k && k < N; Perm({:\stream_view(cuda_event(cycleDone), h_in)[k]:}, 1\2));
  ensures (\forall* int k; 0 <= k && k < N; Perm({:\stream_view(cuda_event(cycleDone), h_out)[k]:}, write));
  ensures (\forall* int k; 0 <= k && k < N; Perm({:\stream_view(cuda_event(cycleDone), d_in)[k]:}, write));
  ensures (\forall* int k; 0 <= k && k < N; Perm({:\stream_view(cuda_event(cycleDone), d_out)[k]:}, write));
@*/
//@ exits \exit_status == 1;
void cycles(/*@unique<3>*/ int *h_in, /*@unique<5>*/ int *h_out, /*@ device @*/ /*@unique<2>*/ int *d_in, /*@ device @*/ /*@unique<1>*/ int *d_out, /*@unique<7>*/ int *h_data_source, /*@unique<8>*/ int *h_data_sink, cudaStream_t stream, cudaEvent_t cycleDone, int N, int nreps, int inner_reps)
{
    int memsize = N * sizeof(int);
    dim3 block(512);
    dim3 grid(N / 512);

    /*@
      loop_invariant 0 <= i;
      loop_invariant N > 0 && N % 512 == 0 && N <= 536870912 && memsize == N * 4 && inner_reps == 5;
      loop_invariant cuda_assume_launch_succeeds() && cuda_assume_copies_succeed() && cuda_assume_streams_succeed();
      loop_invariant h_in != NULL && \pointer_length(h_in) == N;
      loop_invariant h_out != NULL && \pointer_length(h_out) == N;
      loop_invariant d_in != NULL && \pointer_length(d_in) == N;
      loop_invariant d_out != NULL && \pointer_length(d_out) == N;
      loop_invariant h_data_source != NULL && \pointer_length(h_data_source) == N;
      loop_invariant h_data_sink != NULL && \pointer_length(h_data_sink) == N;
      loop_invariant (\forall* int k; 0 <= k && k < N; Perm({:h_data_source[k]:}, write));
      loop_invariant (\forall* int k; 0 <= k && k < N; Perm({:h_data_sink[k]:}, write));
      loop_invariant Perm(block, write) ** block.x == 512 ** block.y == 1 ** block.z == 1;
      loop_invariant Perm(grid, write) ** grid.x == N / 512 ** grid.y == 1 ** grid.z == 1;
      loop_invariant cuda_stream(stream);
      loop_invariant Perm(cuda_event_record(cycleDone)[0], write);
      loop_invariant cuda_record_stream(cuda_event(cycleDone)) == stream && cuda_record_event(cuda_event(cycleDone)) == cycleDone;
      // after the first iteration, the event holds the buffers
      // (a copy only reads h_in, so the host keeps a half)
      loop_invariant (\forall* int k; 0 <= k && k < N; Perm({:h_in[k]:}, 1\2));
      loop_invariant i == 0 ==> (\forall* int k; 0 <= k && k < N; Perm({:h_in[k]:}, 1\2));
      loop_invariant i > 0 ==> (\forall* int k; 0 <= k && k < N; Perm({:\stream_view(cuda_event(cycleDone), h_in)[k]:}, 1\2));
      loop_invariant i == 0 ==> (\forall* int k; 0 <= k && k < N; Perm({:h_out[k]:}, write));
      loop_invariant i > 0 ==> (\forall* int k; 0 <= k && k < N; Perm({:\stream_view(cuda_event(cycleDone), h_out)[k]:}, write));
      loop_invariant i == 0 ==> (\forall* int k; 0 <= k && k < N; Perm({:d_in[k]:}, write));
      loop_invariant i > 0 ==> (\forall* int k; 0 <= k && k < N; Perm({:\stream_view(cuda_event(cycleDone), d_in)[k]:}, write));
      loop_invariant i == 0 ==> (\forall* int k; 0 <= k && k < N; Perm({:d_out[k]:}, write));
      loop_invariant i > 0 ==> (\forall* int k; 0 <= k && k < N; Perm({:\stream_view(cuda_event(cycleDone), d_out)[k]:}, write));
    @*/
    for (int i = 0; i < nreps; ++i) {
        //@ ghost if (i == 0) { assert i == 0; } else { assert i > 0; }
#ifdef SIMULATE_IO
        // Store the result
        memcpy(h_data_sink, h_out, memsize);

        // Read new input
        memcpy(h_in, h_data_source, memsize);
#endif

        // Ensure that processing and copying of the last cycle has finished
        cudaEventSynchronize(cycleDone);

        // Process current frame
        incKernel<<<grid, block, 0, stream>>>(d_out, d_in, N, inner_reps);

        // Upload next frame
        checkCudaErrors(cudaMemcpyAsync(d_in, h_in, memsize, cudaMemcpyHostToDevice, stream));

        // Download current frame
        checkCudaErrors(cudaMemcpyAsync(h_out, d_out, memsize, cudaMemcpyDeviceToHost, stream));

        checkCudaErrors(cudaEventRecord(cycleDone, stream));
    }
}

/*@
  requires N > 0 && N % 512 == 0 && N <= 536870912;
  requires inner_reps == 5 && nreps > 0;
  requires cuda_assume_launch_succeeds() && cuda_assume_copies_succeed() && cuda_assume_streams_succeed();
  context h_in != NULL && \pointer_length(h_in) == N && \pointer_block_offset(h_in) == 0;
  context (\forall* int k; 0 <= k && k < N; Perm({:h_in[k]:}, write));
  context h_out != NULL && \pointer_length(h_out) == N && \pointer_block_offset(h_out) == 0;
  context (\forall* int k; 0 <= k && k < N; Perm({:h_out[k]:}, write));
  context d_in != NULL && \pointer_length(d_in) == N && \pointer_block_offset(d_in) == 0;
  context (\forall* int k; 0 <= k && k < N; Perm({:d_in[k]:}, write));
  context d_out != NULL && \pointer_length(d_out) == N && \pointer_block_offset(d_out) == 0;
  context (\forall* int k; 0 <= k && k < N; Perm({:d_out[k]:}, write));
  context h_data_source != NULL && \pointer_length(h_data_source) == N && \pointer_block_offset(h_data_source) == 0;
  context (\forall* int k; 0 <= k && k < N; Perm({:h_data_source[k]:}, write));
  context h_data_sink != NULL && \pointer_length(h_data_sink) == N && \pointer_block_offset(h_data_sink) == 0;
  context (\forall* int k; 0 <= k && k < N; Perm({:h_data_sink[k]:}, write));
@*/
//@ exits \exit_status == 1;
float processWithStreams(/*@unique<3>*/ int *h_in, /*@unique<5>*/ int *h_out, /*@ device @*/ /*@unique<2>*/ int *d_in, /*@ device @*/ /*@unique<1>*/ int *d_out, /*@unique<7>*/ int *h_data_source, /*@unique<8>*/ int *h_data_sink, int N, int nreps, int inner_reps)
{
    cudaStream_t stream;
    checkCudaErrors(cudaStreamCreate(&stream));
    cudaEvent_t cycleDone;
    checkCudaErrors(cudaEventCreate(&cycleDone));
    cudaEventRecord(cycleDone, stream);
    cudaEvent_t start, stop;
    cudaEventCreate(&start);
    cudaEventCreate(&stop);

    float time;

    cudaEventRecord(start, 0);

    cycles(h_in, h_out, d_in, d_out, h_data_source, h_data_sink, stream, cycleDone, N, nreps, inner_reps);

    cudaEventRecord(stop, 0);

    cudaDeviceSynchronize();

    cudaEventElapsedTime(&time, start, stop);

    return time;
}
