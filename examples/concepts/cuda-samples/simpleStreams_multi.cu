/* Copyright (c) 2026, NVIDIA CORPORATION. All rights reserved.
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

//:: cases CudaSamplesSimpleStreamsMulti
//:: tool silicon
//:: verdict Pass

/* From NVIDIA/cuda-samples, cpp/0_Introduction/simpleStreams/simpleStreams.cu, with VerCors
 * annotations. The function run_multi_stream, which divides the work over an array of four
 * streams. See simpleStreams.cu for the rest.
 *
 * Changes: the events that measure the time are left out, and the work of one stream (start_chunk)
 * and waiting for it (wait_chunk) are functions with a contract.
 *
 * Verified: memory safety and race freedom, and that h_out has the squares of h_in. The sample
 * does not check whether the calls succeed, so that is assumed.
 *
 * Use --no-infer-heap-context-into-frame and --no-dead-code-check, which save time.
 */

/*
 * This sample illustrates the usage of CUDA streams for overlapping
 * kernel execution with device/host memcopies.  The kernel computes an
 * element-wise square of a float array, after which the result is copied
 * back to host (CPU) memory.  To increase performance, multiple
 * kernel/memcopy pairs are launched asynchronously, each pair in its
 * own stream.  A GPU can overlap a kernel and a memcopy as long as they
 * are issued in different streams.  Thus, if n pairs are launched, the
 * streamed approach can reduce the memcopy cost to the (1/n)th of a
 * single copy of the entire data set.
 *
 * Additionally, this sample uses CUDA events to measure elapsed time for
 * CUDA calls.  Events are a part of CUDA API and provide a system independent
 * way to measure execution times on CUDA devices with approximately 0.5
 * microsecond precision.
 *
 */

// System includes
#include <stdio.h>

// CUDA runtime
#include <cuda_runtime.h>

#define N (1 << 24) // ~16M elements
#define BLOCK 256   // threads per block
#define NUM_STREAMS 4   // number of concurrent streams

// Kernel: computes element-wise square of the input array
/*@
  extract_body
  kernel_dim 1;
  context blockDim.x == 256;
  context_everywhere n >= 0 && n <= 256 * gridDim.x;
  context_everywhere in != NULL && \pointer_length(in) == n;
  context_everywhere out != NULL && \pointer_length(out) == n;
  context \gtid < n ==> Perm({:in[\gtid]:}, 1\2);
  context \gtid < n ==> Perm({:out[\gtid]:}, write);
  ensures \gtid < n ==> {:out[\gtid]:} == in[\gtid] * in[\gtid];
@*/
__global__ void square_kernel(/*@unique<1>*/ const float* in, /*@unique<2>*/ float* out, int n){
    int idx = blockIdx.x * blockDim.x + threadIdx.x;
    if (idx < n){
        out[idx] = in[idx] * in[idx];
    }
}

// The work of one stream: copy a chunk to the device, run the kernel, copy the result back
/*@
  requires cuda_assume_streams_succeed() && cuda_assume_copies_succeed() && cuda_assume_launch_succeeds();
  context chunk == 4194304 && stream > 0;
  context cuda_stream(stream);
  context h_in != NULL && \pointer_length(h_in) == 16777216 && h_out != NULL && \pointer_length(h_out) == 16777216;
  context d_in != NULL && \pointer_length(d_in) == 4194304 && d_out != NULL && \pointer_length(d_out) == 4194304;
  context offset == 0 || offset == 4194304 || offset == 8388608 || offset == 12582912;
  requires (\forall* int k; offset <= k && k < offset + 4194304; Perm({:h_in[k]:}, 1\2));
  requires (\forall* int k; offset <= k && k < offset + 4194304; Perm({:h_out[k]:}, write));
  requires (\forall* int k; 0 <= k && k < 4194304; Perm({:d_in[k]:}, write));
  requires (\forall* int k; 0 <= k && k < 4194304; Perm({:d_out[k]:}, write));
  ensures (\forall* int k; offset <= k && k < offset + 4194304; Perm({:\stream_view(stream, h_in)[k]:}, 1\2));
  ensures (\forall* int k; offset <= k && k < offset + 4194304; Perm({:\stream_view(stream, h_out)[k]:}, write));
  ensures (\forall* int k; 0 <= k && k < 4194304; Perm({:\stream_view(stream, d_in)[k]:}, write));
  ensures (\forall* int k; 0 <= k && k < 4194304; Perm({:\stream_view(stream, d_out)[k]:}, write));
  ensures (\forall int k; offset <= k && k < offset + 4194304; {:\stream_view(stream, h_out)[k]:} == \stream_view(stream, h_in)[k] * \stream_view(stream, h_in)[k]);
@*/
void start_chunk(/*@unique<3>*/ float *h_in, /*@unique<4>*/ float *h_out, /*@ device @*/ /*@unique<1>*/ float *d_in, /*@ device @*/ /*@unique<2>*/ float *d_out, int offset, int chunk, cudaStream_t stream)
{
    // H2D: copy this stream's chunk to the device
    cudaMemcpyAsync(d_in, h_in + offset, chunk * sizeof(float), cudaMemcpyHostToDevice, stream);

    // kernel: will only start after the H2D copy in this stream completes
    int grid = (chunk + BLOCK - 1) / BLOCK;
    square_kernel<<<grid, BLOCK, 0, stream>>>(d_in, d_out, chunk);

    // D2H: copy result back; starts after the kernel in this stream finishes
    cudaMemcpyAsync(h_out + offset, d_out, chunk * sizeof(float), cudaMemcpyDeviceToHost, stream);
    // Element k of the array is element k - offset of the chunk
    //@ assert (\forall int k; offset <= k && k < offset + 4194304; {:\stream_view(stream, h_in) + k:} == \stream_view(stream, h_in + offset) + (k - offset));
    //@ assert (\forall int k; offset <= k && k < offset + 4194304; {:\stream_view(stream, h_out) + k:} == \stream_view(stream, h_out + offset) + (k - offset));
}

// Wait for the work of one stream
/*@
  requires cuda_assume_streams_succeed() && cuda_assume_copies_succeed() && cuda_assume_launch_succeeds();
  context stream > 0;
  context cuda_stream(stream);
  context h_in != NULL && \pointer_length(h_in) == 16777216 && h_out != NULL && \pointer_length(h_out) == 16777216;
  context d_in != NULL && \pointer_length(d_in) == 4194304 && d_out != NULL && \pointer_length(d_out) == 4194304;
  context offset == 0 || offset == 4194304 || offset == 8388608 || offset == 12582912;
  requires (\forall* int k; offset <= k && k < offset + 4194304; Perm({:\stream_view(stream, h_in)[k]:}, 1\2));
  requires (\forall* int k; offset <= k && k < offset + 4194304; Perm({:\stream_view(stream, h_out)[k]:}, write));
  requires (\forall* int k; 0 <= k && k < 4194304; Perm({:\stream_view(stream, d_in)[k]:}, write));
  requires (\forall* int k; 0 <= k && k < 4194304; Perm({:\stream_view(stream, d_out)[k]:}, write));
  requires (\forall int k; offset <= k && k < offset + 4194304; {:\stream_view(stream, h_out)[k]:} == \stream_view(stream, h_in)[k] * \stream_view(stream, h_in)[k]);
  ensures (\forall* int k; offset <= k && k < offset + 4194304; Perm({:h_in[k]:}, 1\2));
  ensures (\forall* int k; offset <= k && k < offset + 4194304; Perm({:h_out[k]:}, write));
  ensures (\forall* int k; 0 <= k && k < 4194304; Perm({:d_in[k]:}, write));
  ensures (\forall* int k; 0 <= k && k < 4194304; Perm({:d_out[k]:}, write));
  ensures (\forall int k; offset <= k && k < offset + 4194304; {:h_out[k]:} == h_in[k] * h_in[k]);
@*/
void wait_chunk(/*@unique<3>*/ float *h_in, /*@unique<4>*/ float *h_out, /*@ device @*/ /*@unique<1>*/ float *d_in, /*@ device @*/ /*@unique<2>*/ float *d_out, int offset, cudaStream_t stream)
{
    cudaStreamSynchronize(stream);
}

// Split the work over 4 streams
/*@
  requires cuda_assume_alloc_succeeds() && cuda_assume_copies_succeed() && cuda_assume_launch_succeeds() && cuda_assume_streams_succeed();
  context n == 16777216;
  context h_in != NULL && \pointer_length(h_in) == 16777216 && h_out != NULL && \pointer_length(h_out) == 16777216;
  context (\forall* int k; 0 <= k && k < 16777216; Perm({:h_in[k]:}, 1\2));
  context (\forall* int k; 0 <= k && k < 16777216; Perm({:h_out[k]:}, write));
  ensures (\forall int k; 0 <= k && k < 16777216; {:h_out[k]:} == h_in[k] * h_in[k]);
@*/
void run_multi_stream(/*@unique<3>*/ float* h_in, /*@unique<4>*/ float* h_out, int n){
    int chunk = n / NUM_STREAMS;

    /*@unique<1>*/ float *d_in[NUM_STREAMS];
    /*@unique<2>*/ float *d_out[NUM_STREAMS]; // per-stream device buffers
    cudaStream_t streams[NUM_STREAMS];

    // allocate and initialize an array of stream handles
    /*@
      loop_invariant chunk == 4194304;
      loop_invariant 0 <= i && i <= 4;
      loop_invariant Perm(streams[0], write) ** Perm(d_in[0], write) ** Perm(d_out[0], write);
      loop_invariant Perm(streams[1], write) ** Perm(d_in[1], write) ** Perm(d_out[1], write);
      loop_invariant Perm(streams[2], write) ** Perm(d_in[2], write) ** Perm(d_out[2], write);
      loop_invariant Perm(streams[3], write) ** Perm(d_in[3], write) ** Perm(d_out[3], write);
      loop_invariant i > 0 ==> streams[0] > 0;
      loop_invariant i > 0 ==> cuda_stream(streams[0]);
      loop_invariant i > 0 ==> d_in[0] != NULL && \pointer_length(d_in[0]) == 4194304 && \pointer_block_offset(d_in[0]) == 0;
      loop_invariant i > 0 ==> d_out[0] != NULL && \pointer_length(d_out[0]) == 4194304 && \pointer_block_offset(d_out[0]) == 0;
      loop_invariant i > 0 ==> (\forall* int k; 0 <= k && k < 4194304; Perm({:d_in[0][k]:}, write));
      loop_invariant i > 0 ==> (\forall* int k; 0 <= k && k < 4194304; Perm({:d_out[0][k]:}, write));
      loop_invariant i > 1 ==> streams[1] > 0;
      loop_invariant i > 1 ==> cuda_stream(streams[1]);
      loop_invariant i > 1 ==> d_in[1] != NULL && \pointer_length(d_in[1]) == 4194304 && \pointer_block_offset(d_in[1]) == 0;
      loop_invariant i > 1 ==> d_out[1] != NULL && \pointer_length(d_out[1]) == 4194304 && \pointer_block_offset(d_out[1]) == 0;
      loop_invariant i > 1 ==> (\forall* int k; 0 <= k && k < 4194304; Perm({:d_in[1][k]:}, write));
      loop_invariant i > 1 ==> (\forall* int k; 0 <= k && k < 4194304; Perm({:d_out[1][k]:}, write));
      loop_invariant i > 2 ==> streams[2] > 0;
      loop_invariant i > 2 ==> cuda_stream(streams[2]);
      loop_invariant i > 2 ==> d_in[2] != NULL && \pointer_length(d_in[2]) == 4194304 && \pointer_block_offset(d_in[2]) == 0;
      loop_invariant i > 2 ==> d_out[2] != NULL && \pointer_length(d_out[2]) == 4194304 && \pointer_block_offset(d_out[2]) == 0;
      loop_invariant i > 2 ==> (\forall* int k; 0 <= k && k < 4194304; Perm({:d_in[2][k]:}, write));
      loop_invariant i > 2 ==> (\forall* int k; 0 <= k && k < 4194304; Perm({:d_out[2][k]:}, write));
      loop_invariant i > 3 ==> streams[3] > 0;
      loop_invariant i > 3 ==> cuda_stream(streams[3]);
      loop_invariant i > 3 ==> d_in[3] != NULL && \pointer_length(d_in[3]) == 4194304 && \pointer_block_offset(d_in[3]) == 0;
      loop_invariant i > 3 ==> d_out[3] != NULL && \pointer_length(d_out[3]) == 4194304 && \pointer_block_offset(d_out[3]) == 0;
      loop_invariant i > 3 ==> (\forall* int k; 0 <= k && k < 4194304; Perm({:d_in[3][k]:}, write));
      loop_invariant i > 3 ==> (\forall* int k; 0 <= k && k < 4194304; Perm({:d_out[3][k]:}, write));
    @*/
    for(int i = 0; i < NUM_STREAMS; i++){
        cudaStreamCreateWithFlags(&streams[i], cudaStreamNonBlocking);
        cudaMalloc(&d_in[i], chunk * sizeof(float));
        cudaMalloc(&d_out[i], chunk * sizeof(float));
    }

    // asynchronously launch 4 copies + kernels + copies, each in its own
    // stream so they can overlap on the device
    /*@
      loop_invariant h_in != NULL && \pointer_length(h_in) == 16777216 && h_out != NULL && \pointer_length(h_out) == 16777216;
      loop_invariant 0 <= i && i <= 4 && chunk == 4194304;
      loop_invariant Perm(streams[0], write) ** Perm(d_in[0], write) ** Perm(d_out[0], write);
      loop_invariant Perm(streams[1], write) ** Perm(d_in[1], write) ** Perm(d_out[1], write);
      loop_invariant Perm(streams[2], write) ** Perm(d_in[2], write) ** Perm(d_out[2], write);
      loop_invariant Perm(streams[3], write) ** Perm(d_in[3], write) ** Perm(d_out[3], write);
      loop_invariant streams[0] > 0;
      loop_invariant cuda_stream(streams[0]);
      loop_invariant d_in[0] != NULL && \pointer_length(d_in[0]) == 4194304 && \pointer_block_offset(d_in[0]) == 0;
      loop_invariant d_out[0] != NULL && \pointer_length(d_out[0]) == 4194304 && \pointer_block_offset(d_out[0]) == 0;
      loop_invariant streams[1] > 0;
      loop_invariant cuda_stream(streams[1]);
      loop_invariant d_in[1] != NULL && \pointer_length(d_in[1]) == 4194304 && \pointer_block_offset(d_in[1]) == 0;
      loop_invariant d_out[1] != NULL && \pointer_length(d_out[1]) == 4194304 && \pointer_block_offset(d_out[1]) == 0;
      loop_invariant streams[2] > 0;
      loop_invariant cuda_stream(streams[2]);
      loop_invariant d_in[2] != NULL && \pointer_length(d_in[2]) == 4194304 && \pointer_block_offset(d_in[2]) == 0;
      loop_invariant d_out[2] != NULL && \pointer_length(d_out[2]) == 4194304 && \pointer_block_offset(d_out[2]) == 0;
      loop_invariant streams[3] > 0;
      loop_invariant cuda_stream(streams[3]);
      loop_invariant d_in[3] != NULL && \pointer_length(d_in[3]) == 4194304 && \pointer_block_offset(d_in[3]) == 0;
      loop_invariant d_out[3] != NULL && \pointer_length(d_out[3]) == 4194304 && \pointer_block_offset(d_out[3]) == 0;
      loop_invariant i <= 0 ==> (\forall* int k; 0 <= k && k < 4194304; Perm({:h_in[k]:}, 1\2));
      loop_invariant i <= 0 ==> (\forall* int k; 0 <= k && k < 4194304; Perm({:h_out[k]:}, write));
      loop_invariant i <= 0 ==> (\forall* int k; 0 <= k && k < 4194304; Perm({:d_in[0][k]:}, write));
      loop_invariant i <= 0 ==> (\forall* int k; 0 <= k && k < 4194304; Perm({:d_out[0][k]:}, write));
      loop_invariant i <= 1 ==> (\forall* int k; 4194304 <= k && k < 4194304 + 4194304; Perm({:h_in[k]:}, 1\2));
      loop_invariant i <= 1 ==> (\forall* int k; 4194304 <= k && k < 4194304 + 4194304; Perm({:h_out[k]:}, write));
      loop_invariant i <= 1 ==> (\forall* int k; 0 <= k && k < 4194304; Perm({:d_in[1][k]:}, write));
      loop_invariant i <= 1 ==> (\forall* int k; 0 <= k && k < 4194304; Perm({:d_out[1][k]:}, write));
      loop_invariant i <= 2 ==> (\forall* int k; 8388608 <= k && k < 8388608 + 4194304; Perm({:h_in[k]:}, 1\2));
      loop_invariant i <= 2 ==> (\forall* int k; 8388608 <= k && k < 8388608 + 4194304; Perm({:h_out[k]:}, write));
      loop_invariant i <= 2 ==> (\forall* int k; 0 <= k && k < 4194304; Perm({:d_in[2][k]:}, write));
      loop_invariant i <= 2 ==> (\forall* int k; 0 <= k && k < 4194304; Perm({:d_out[2][k]:}, write));
      loop_invariant i <= 3 ==> (\forall* int k; 12582912 <= k && k < 12582912 + 4194304; Perm({:h_in[k]:}, 1\2));
      loop_invariant i <= 3 ==> (\forall* int k; 12582912 <= k && k < 12582912 + 4194304; Perm({:h_out[k]:}, write));
      loop_invariant i <= 3 ==> (\forall* int k; 0 <= k && k < 4194304; Perm({:d_in[3][k]:}, write));
      loop_invariant i <= 3 ==> (\forall* int k; 0 <= k && k < 4194304; Perm({:d_out[3][k]:}, write));
      loop_invariant i > 0 ==> (\forall* int k; 0 <= k && k < 4194304; Perm({:\stream_view(streams[0], h_in)[k]:}, 1\2));
      loop_invariant i > 0 ==> (\forall* int k; 0 <= k && k < 4194304; Perm({:\stream_view(streams[0], h_out)[k]:}, write));
      loop_invariant i > 0 ==> (\forall* int k; 0 <= k && k < 4194304; Perm({:\stream_view(streams[0], d_in[0])[k]:}, write));
      loop_invariant i > 0 ==> (\forall* int k; 0 <= k && k < 4194304; Perm({:\stream_view(streams[0], d_out[0])[k]:}, write));
      loop_invariant i > 0 ==> (\forall int k; 0 <= k && k < 0 + 4194304; {:\stream_view(streams[0], h_out)[k]:} == \stream_view(streams[0], h_in)[k] * \stream_view(streams[0], h_in)[k]);
      loop_invariant i > 1 ==> (\forall* int k; 4194304 <= k && k < 4194304 + 4194304; Perm({:\stream_view(streams[1], h_in)[k]:}, 1\2));
      loop_invariant i > 1 ==> (\forall* int k; 4194304 <= k && k < 4194304 + 4194304; Perm({:\stream_view(streams[1], h_out)[k]:}, write));
      loop_invariant i > 1 ==> (\forall* int k; 0 <= k && k < 4194304; Perm({:\stream_view(streams[1], d_in[1])[k]:}, write));
      loop_invariant i > 1 ==> (\forall* int k; 0 <= k && k < 4194304; Perm({:\stream_view(streams[1], d_out[1])[k]:}, write));
      loop_invariant i > 1 ==> (\forall int k; 4194304 <= k && k < 4194304 + 4194304; {:\stream_view(streams[1], h_out)[k]:} == \stream_view(streams[1], h_in)[k] * \stream_view(streams[1], h_in)[k]);
      loop_invariant i > 2 ==> (\forall* int k; 8388608 <= k && k < 8388608 + 4194304; Perm({:\stream_view(streams[2], h_in)[k]:}, 1\2));
      loop_invariant i > 2 ==> (\forall* int k; 8388608 <= k && k < 8388608 + 4194304; Perm({:\stream_view(streams[2], h_out)[k]:}, write));
      loop_invariant i > 2 ==> (\forall* int k; 0 <= k && k < 4194304; Perm({:\stream_view(streams[2], d_in[2])[k]:}, write));
      loop_invariant i > 2 ==> (\forall* int k; 0 <= k && k < 4194304; Perm({:\stream_view(streams[2], d_out[2])[k]:}, write));
      loop_invariant i > 2 ==> (\forall int k; 8388608 <= k && k < 8388608 + 4194304; {:\stream_view(streams[2], h_out)[k]:} == \stream_view(streams[2], h_in)[k] * \stream_view(streams[2], h_in)[k]);
      loop_invariant i > 3 ==> (\forall* int k; 12582912 <= k && k < 12582912 + 4194304; Perm({:\stream_view(streams[3], h_in)[k]:}, 1\2));
      loop_invariant i > 3 ==> (\forall* int k; 12582912 <= k && k < 12582912 + 4194304; Perm({:\stream_view(streams[3], h_out)[k]:}, write));
      loop_invariant i > 3 ==> (\forall* int k; 0 <= k && k < 4194304; Perm({:\stream_view(streams[3], d_in[3])[k]:}, write));
      loop_invariant i > 3 ==> (\forall* int k; 0 <= k && k < 4194304; Perm({:\stream_view(streams[3], d_out[3])[k]:}, write));
      loop_invariant i > 3 ==> (\forall int k; 12582912 <= k && k < 12582912 + 4194304; {:\stream_view(streams[3], h_out)[k]:} == \stream_view(streams[3], h_in)[k] * \stream_view(streams[3], h_in)[k]);
    @*/
    for(int i = 0; i < NUM_STREAMS; i++){
        start_chunk(h_in, h_out, d_in[i], d_out[i], i * chunk, chunk, streams[i]);
    }

    // Wait for all streams to complete their work
    /*@
      loop_invariant h_in != NULL && \pointer_length(h_in) == 16777216 && h_out != NULL && \pointer_length(h_out) == 16777216;
      loop_invariant 0 <= i && i <= 4 && chunk == 4194304;
      loop_invariant Perm(streams[0], write) ** Perm(d_in[0], write) ** Perm(d_out[0], write);
      loop_invariant Perm(streams[1], write) ** Perm(d_in[1], write) ** Perm(d_out[1], write);
      loop_invariant Perm(streams[2], write) ** Perm(d_in[2], write) ** Perm(d_out[2], write);
      loop_invariant Perm(streams[3], write) ** Perm(d_in[3], write) ** Perm(d_out[3], write);
      loop_invariant streams[0] > 0;
      loop_invariant cuda_stream(streams[0]);
      loop_invariant d_in[0] != NULL && \pointer_length(d_in[0]) == 4194304 && \pointer_block_offset(d_in[0]) == 0;
      loop_invariant d_out[0] != NULL && \pointer_length(d_out[0]) == 4194304 && \pointer_block_offset(d_out[0]) == 0;
      loop_invariant streams[1] > 0;
      loop_invariant cuda_stream(streams[1]);
      loop_invariant d_in[1] != NULL && \pointer_length(d_in[1]) == 4194304 && \pointer_block_offset(d_in[1]) == 0;
      loop_invariant d_out[1] != NULL && \pointer_length(d_out[1]) == 4194304 && \pointer_block_offset(d_out[1]) == 0;
      loop_invariant streams[2] > 0;
      loop_invariant cuda_stream(streams[2]);
      loop_invariant d_in[2] != NULL && \pointer_length(d_in[2]) == 4194304 && \pointer_block_offset(d_in[2]) == 0;
      loop_invariant d_out[2] != NULL && \pointer_length(d_out[2]) == 4194304 && \pointer_block_offset(d_out[2]) == 0;
      loop_invariant streams[3] > 0;
      loop_invariant cuda_stream(streams[3]);
      loop_invariant d_in[3] != NULL && \pointer_length(d_in[3]) == 4194304 && \pointer_block_offset(d_in[3]) == 0;
      loop_invariant d_out[3] != NULL && \pointer_length(d_out[3]) == 4194304 && \pointer_block_offset(d_out[3]) == 0;
      loop_invariant i <= 0 ==> (\forall* int k; 0 <= k && k < 4194304; Perm({:\stream_view(streams[0], h_in)[k]:}, 1\2));
      loop_invariant i <= 0 ==> (\forall* int k; 0 <= k && k < 4194304; Perm({:\stream_view(streams[0], h_out)[k]:}, write));
      loop_invariant i <= 0 ==> (\forall* int k; 0 <= k && k < 4194304; Perm({:\stream_view(streams[0], d_in[0])[k]:}, write));
      loop_invariant i <= 0 ==> (\forall* int k; 0 <= k && k < 4194304; Perm({:\stream_view(streams[0], d_out[0])[k]:}, write));
      loop_invariant i <= 0 ==> (\forall int k; 0 <= k && k < 0 + 4194304; {:\stream_view(streams[0], h_out)[k]:} == \stream_view(streams[0], h_in)[k] * \stream_view(streams[0], h_in)[k]);
      loop_invariant i <= 1 ==> (\forall* int k; 4194304 <= k && k < 4194304 + 4194304; Perm({:\stream_view(streams[1], h_in)[k]:}, 1\2));
      loop_invariant i <= 1 ==> (\forall* int k; 4194304 <= k && k < 4194304 + 4194304; Perm({:\stream_view(streams[1], h_out)[k]:}, write));
      loop_invariant i <= 1 ==> (\forall* int k; 0 <= k && k < 4194304; Perm({:\stream_view(streams[1], d_in[1])[k]:}, write));
      loop_invariant i <= 1 ==> (\forall* int k; 0 <= k && k < 4194304; Perm({:\stream_view(streams[1], d_out[1])[k]:}, write));
      loop_invariant i <= 1 ==> (\forall int k; 4194304 <= k && k < 4194304 + 4194304; {:\stream_view(streams[1], h_out)[k]:} == \stream_view(streams[1], h_in)[k] * \stream_view(streams[1], h_in)[k]);
      loop_invariant i <= 2 ==> (\forall* int k; 8388608 <= k && k < 8388608 + 4194304; Perm({:\stream_view(streams[2], h_in)[k]:}, 1\2));
      loop_invariant i <= 2 ==> (\forall* int k; 8388608 <= k && k < 8388608 + 4194304; Perm({:\stream_view(streams[2], h_out)[k]:}, write));
      loop_invariant i <= 2 ==> (\forall* int k; 0 <= k && k < 4194304; Perm({:\stream_view(streams[2], d_in[2])[k]:}, write));
      loop_invariant i <= 2 ==> (\forall* int k; 0 <= k && k < 4194304; Perm({:\stream_view(streams[2], d_out[2])[k]:}, write));
      loop_invariant i <= 2 ==> (\forall int k; 8388608 <= k && k < 8388608 + 4194304; {:\stream_view(streams[2], h_out)[k]:} == \stream_view(streams[2], h_in)[k] * \stream_view(streams[2], h_in)[k]);
      loop_invariant i <= 3 ==> (\forall* int k; 12582912 <= k && k < 12582912 + 4194304; Perm({:\stream_view(streams[3], h_in)[k]:}, 1\2));
      loop_invariant i <= 3 ==> (\forall* int k; 12582912 <= k && k < 12582912 + 4194304; Perm({:\stream_view(streams[3], h_out)[k]:}, write));
      loop_invariant i <= 3 ==> (\forall* int k; 0 <= k && k < 4194304; Perm({:\stream_view(streams[3], d_in[3])[k]:}, write));
      loop_invariant i <= 3 ==> (\forall* int k; 0 <= k && k < 4194304; Perm({:\stream_view(streams[3], d_out[3])[k]:}, write));
      loop_invariant i <= 3 ==> (\forall int k; 12582912 <= k && k < 12582912 + 4194304; {:\stream_view(streams[3], h_out)[k]:} == \stream_view(streams[3], h_in)[k] * \stream_view(streams[3], h_in)[k]);
      loop_invariant i > 0 ==> (\forall* int k; 0 <= k && k < 4194304; Perm({:h_in[k]:}, 1\2));
      loop_invariant i > 0 ==> (\forall* int k; 0 <= k && k < 4194304; Perm({:h_out[k]:}, write));
      loop_invariant i > 0 ==> (\forall* int k; 0 <= k && k < 4194304; Perm({:d_in[0][k]:}, write));
      loop_invariant i > 0 ==> (\forall* int k; 0 <= k && k < 4194304; Perm({:d_out[0][k]:}, write));
      loop_invariant i > 0 ==> (\forall int k; 0 <= k && k < 0 + 4194304; {:h_out[k]:} == h_in[k] * h_in[k]);
      loop_invariant i > 1 ==> (\forall* int k; 4194304 <= k && k < 4194304 + 4194304; Perm({:h_in[k]:}, 1\2));
      loop_invariant i > 1 ==> (\forall* int k; 4194304 <= k && k < 4194304 + 4194304; Perm({:h_out[k]:}, write));
      loop_invariant i > 1 ==> (\forall* int k; 0 <= k && k < 4194304; Perm({:d_in[1][k]:}, write));
      loop_invariant i > 1 ==> (\forall* int k; 0 <= k && k < 4194304; Perm({:d_out[1][k]:}, write));
      loop_invariant i > 1 ==> (\forall int k; 4194304 <= k && k < 4194304 + 4194304; {:h_out[k]:} == h_in[k] * h_in[k]);
      loop_invariant i > 2 ==> (\forall* int k; 8388608 <= k && k < 8388608 + 4194304; Perm({:h_in[k]:}, 1\2));
      loop_invariant i > 2 ==> (\forall* int k; 8388608 <= k && k < 8388608 + 4194304; Perm({:h_out[k]:}, write));
      loop_invariant i > 2 ==> (\forall* int k; 0 <= k && k < 4194304; Perm({:d_in[2][k]:}, write));
      loop_invariant i > 2 ==> (\forall* int k; 0 <= k && k < 4194304; Perm({:d_out[2][k]:}, write));
      loop_invariant i > 2 ==> (\forall int k; 8388608 <= k && k < 8388608 + 4194304; {:h_out[k]:} == h_in[k] * h_in[k]);
      loop_invariant i > 3 ==> (\forall* int k; 12582912 <= k && k < 12582912 + 4194304; Perm({:h_in[k]:}, 1\2));
      loop_invariant i > 3 ==> (\forall* int k; 12582912 <= k && k < 12582912 + 4194304; Perm({:h_out[k]:}, write));
      loop_invariant i > 3 ==> (\forall* int k; 0 <= k && k < 4194304; Perm({:d_in[3][k]:}, write));
      loop_invariant i > 3 ==> (\forall* int k; 0 <= k && k < 4194304; Perm({:d_out[3][k]:}, write));
      loop_invariant i > 3 ==> (\forall int k; 12582912 <= k && k < 12582912 + 4194304; {:h_out[k]:} == h_in[k] * h_in[k]);
    @*/
    for(int i=0; i < NUM_STREAMS; i++) {
        wait_chunk(h_in, h_out, d_in[i], d_out[i], i * chunk, streams[i]);
    }

    // release per-stream resources
    /*@
      loop_invariant 0 <= i && i <= 4;
      loop_invariant Perm(streams[0], write) ** Perm(d_in[0], write) ** Perm(d_out[0], write);
      loop_invariant Perm(streams[1], write) ** Perm(d_in[1], write) ** Perm(d_out[1], write);
      loop_invariant Perm(streams[2], write) ** Perm(d_in[2], write) ** Perm(d_out[2], write);
      loop_invariant Perm(streams[3], write) ** Perm(d_in[3], write) ** Perm(d_out[3], write);
      loop_invariant i <= 0 ==> streams[0] > 0;
      loop_invariant i <= 0 ==> cuda_stream(streams[0]);
      loop_invariant i <= 0 ==> d_in[0] != NULL && \pointer_length(d_in[0]) == 4194304 && \pointer_block_offset(d_in[0]) == 0;
      loop_invariant i <= 0 ==> d_out[0] != NULL && \pointer_length(d_out[0]) == 4194304 && \pointer_block_offset(d_out[0]) == 0;
      loop_invariant i <= 0 ==> (\forall* int k; 0 <= k && k < 4194304; Perm({:d_in[0][k]:}, write));
      loop_invariant i <= 0 ==> (\forall* int k; 0 <= k && k < 4194304; Perm({:d_out[0][k]:}, write));
      loop_invariant i <= 1 ==> streams[1] > 0;
      loop_invariant i <= 1 ==> cuda_stream(streams[1]);
      loop_invariant i <= 1 ==> d_in[1] != NULL && \pointer_length(d_in[1]) == 4194304 && \pointer_block_offset(d_in[1]) == 0;
      loop_invariant i <= 1 ==> d_out[1] != NULL && \pointer_length(d_out[1]) == 4194304 && \pointer_block_offset(d_out[1]) == 0;
      loop_invariant i <= 1 ==> (\forall* int k; 0 <= k && k < 4194304; Perm({:d_in[1][k]:}, write));
      loop_invariant i <= 1 ==> (\forall* int k; 0 <= k && k < 4194304; Perm({:d_out[1][k]:}, write));
      loop_invariant i <= 2 ==> streams[2] > 0;
      loop_invariant i <= 2 ==> cuda_stream(streams[2]);
      loop_invariant i <= 2 ==> d_in[2] != NULL && \pointer_length(d_in[2]) == 4194304 && \pointer_block_offset(d_in[2]) == 0;
      loop_invariant i <= 2 ==> d_out[2] != NULL && \pointer_length(d_out[2]) == 4194304 && \pointer_block_offset(d_out[2]) == 0;
      loop_invariant i <= 2 ==> (\forall* int k; 0 <= k && k < 4194304; Perm({:d_in[2][k]:}, write));
      loop_invariant i <= 2 ==> (\forall* int k; 0 <= k && k < 4194304; Perm({:d_out[2][k]:}, write));
      loop_invariant i <= 3 ==> streams[3] > 0;
      loop_invariant i <= 3 ==> cuda_stream(streams[3]);
      loop_invariant i <= 3 ==> d_in[3] != NULL && \pointer_length(d_in[3]) == 4194304 && \pointer_block_offset(d_in[3]) == 0;
      loop_invariant i <= 3 ==> d_out[3] != NULL && \pointer_length(d_out[3]) == 4194304 && \pointer_block_offset(d_out[3]) == 0;
      loop_invariant i <= 3 ==> (\forall* int k; 0 <= k && k < 4194304; Perm({:d_in[3][k]:}, write));
      loop_invariant i <= 3 ==> (\forall* int k; 0 <= k && k < 4194304; Perm({:d_out[3][k]:}, write));
    @*/
    for(int i=0; i < NUM_STREAMS; i++){
        cudaFree(d_in[i]);
        cudaFree(d_out[i]);
        cudaStreamDestroy(streams[i]);
    }
}
