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

//:: cases CudaSamplesSimpleMultiCopyStreams
//:: tool silicon
//:: verdict Pass
// vercors-only: nvcc needs helper_cuda.h from cuda-samples/Common

/* From NVIDIA/cuda-samples, cpp/0_Introduction/simpleMultiCopy/simpleMultiCopy.cu, with VerCors
 * annotations: processWithStreams for an array of four streams, with the allocation of its buffers.
 * The body of the loop is the function cycle, which only has a contract here. It is verified in
 * simpleMultiCopy_cycle.cu.
 *
 * Verified: memory safety and race freedom, for the size of the sample and any number of
 * iterations. It takes 6 minutes, which is too long for a regression test.
 *
 * Use --no-infer-heap-context-into-frame and --no-dead-code-check, which save time.
 */

#include <stdio.h>
#include <cuda_runtime.h>
#include <helper_cuda.h>

#define SIMULATE_IO
#define STREAM_COUNT 4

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

/*@
  requires cuda_assume_launch_succeeds() && cuda_assume_copies_succeed() && cuda_assume_streams_succeed();
  context N == 4194304 && inner_reps == 5;
  context h_in_cur != NULL && \pointer_length(h_in_cur) == 4194304 && \pointer_block_offset(h_in_cur) == 0;
  context h_out_cur != NULL && \pointer_length(h_out_cur) == 4194304 && \pointer_block_offset(h_out_cur) == 0;
  context d_in_cur != NULL && \pointer_length(d_in_cur) == 4194304 && \pointer_block_offset(d_in_cur) == 0;
  context d_out_cur != NULL && \pointer_length(d_out_cur) == 4194304 && \pointer_block_offset(d_out_cur) == 0;
  context h_in_next != NULL && \pointer_length(h_in_next) == 4194304 && \pointer_block_offset(h_in_next) == 0;
  context h_out_next != NULL && \pointer_length(h_out_next) == 4194304 && \pointer_block_offset(h_out_next) == 0;
  context d_in_next != NULL && \pointer_length(d_in_next) == 4194304 && \pointer_block_offset(d_in_next) == 0;
  context d_out_next != NULL && \pointer_length(d_out_next) == 4194304 && \pointer_block_offset(d_out_next) == 0;
  context stream_cur > 0 ** cuda_stream(stream_cur);
  context Perm(cuda_event_record(cycleDone_cur)[0], write);
  context cuda_record_stream(cuda_event(cycleDone_cur)) == stream_cur && cuda_record_event(cuda_event(cycleDone_cur)) == cycleDone_cur;
  context stream_next > 0 ** cuda_stream(stream_next);
  context Perm(cuda_event_record(cycleDone_next)[0], write);
  context cuda_record_stream(cuda_event(cycleDone_next)) == stream_next && cuda_record_event(cuda_event(cycleDone_next)) == cycleDone_next;
  context h_data_source != NULL && \pointer_length(h_data_source) == 4194304 && h_data_sink != NULL && \pointer_length(h_data_sink) == 4194304;
  context (\forall* int k; 0 <= k && k < 4194304; Perm({:h_data_source[k]:}, write));
  context (\forall* int k; 0 <= k && k < 4194304; Perm({:h_data_sink[k]:}, write));
  requires (\forall* int k; 0 <= k && k < 4194304; Perm({:h_out_cur[k]:}, write));
  requires (\forall* int k; 0 <= k && k < 4194304; Perm({:d_out_cur[k]:}, write));
  requires (\forall* int k; 0 <= k && k < 4194304; Perm({:h_in_cur[k]:}, 1\2));
  requires uploaded ==> (\forall* int k; 0 <= k && k < 4194304; Perm({:\stream_view(stream_cur, h_in_cur)[k]:}, 1\2));
  requires uploaded ==> (\forall* int k; 0 <= k && k < 4194304; Perm({:\stream_view(stream_cur, d_in_cur)[k]:}, write));
  requires !uploaded ==> (\forall* int k; 0 <= k && k < 4194304; Perm({:h_in_cur[k]:}, 1\2));
  requires !uploaded ==> (\forall* int k; 0 <= k && k < 4194304; Perm({:d_in_cur[k]:}, write));
  requires (\forall* int k; 0 <= k && k < 4194304; Perm({:h_in_next[k]:}, 1\2));
  requires used && input ==> (\forall* int k; 0 <= k && k < 4194304; Perm({:\stream_view(cuda_event(cycleDone_next), h_in_next)[k]:}, 1\2));
  requires !(used && input) ==> (\forall* int k; 0 <= k && k < 4194304; Perm({:h_in_next[k]:}, 1\2));
  requires used ==> (\forall* int k; 0 <= k && k < 4194304; Perm({:\stream_view(cuda_event(cycleDone_next), h_out_next)[k]:}, write));
  requires used ==> (\forall* int k; 0 <= k && k < 4194304; Perm({:\stream_view(cuda_event(cycleDone_next), d_in_next)[k]:}, write));
  requires used ==> (\forall* int k; 0 <= k && k < 4194304; Perm({:\stream_view(cuda_event(cycleDone_next), d_out_next)[k]:}, write));
  requires !used ==> (\forall* int k; 0 <= k && k < 4194304; Perm({:h_out_next[k]:}, write));
  requires !used ==> (\forall* int k; 0 <= k && k < 4194304; Perm({:d_in_next[k]:}, write));
  requires !used ==> (\forall* int k; 0 <= k && k < 4194304; Perm({:d_out_next[k]:}, write));
  ensures (\forall* int k; 0 <= k && k < 4194304; Perm({:h_in_cur[k]:}, 1\2));
  ensures uploaded ==> (\forall* int k; 0 <= k && k < 4194304; Perm({:\stream_view(cuda_event(cycleDone_cur), h_in_cur)[k]:}, 1\2));
  ensures !uploaded ==> (\forall* int k; 0 <= k && k < 4194304; Perm({:h_in_cur[k]:}, 1\2));
  ensures (\forall* int k; 0 <= k && k < 4194304; Perm({:\stream_view(cuda_event(cycleDone_cur), h_out_cur)[k]:}, write));
  ensures (\forall* int k; 0 <= k && k < 4194304; Perm({:\stream_view(cuda_event(cycleDone_cur), d_in_cur)[k]:}, write));
  ensures (\forall* int k; 0 <= k && k < 4194304; Perm({:\stream_view(cuda_event(cycleDone_cur), d_out_cur)[k]:}, write));
  ensures (\forall* int k; 0 <= k && k < 4194304; Perm({:h_in_next[k]:}, 1\2));
  ensures (\forall* int k; 0 <= k && k < 4194304; Perm({:h_out_next[k]:}, write));
  ensures (\forall* int k; 0 <= k && k < 4194304; Perm({:d_out_next[k]:}, write));
  ensures (\forall* int k; 0 <= k && k < 4194304; Perm({:\stream_view(stream_next, h_in_next)[k]:}, 1\2));
  ensures (\forall* int k; 0 <= k && k < 4194304; Perm({:\stream_view(stream_next, d_in_next)[k]:}, write));
@*/
void cycle(/*@unique<3>*/ int *h_in_cur, /*@unique<5>*/ int *h_out_cur, /*@ device @*/ /*@unique<2>*/ int *d_in_cur, /*@ device @*/ /*@unique<1>*/ int *d_out_cur, cudaStream_t stream_cur, cudaEvent_t cycleDone_cur, /*@unique<3>*/ int *h_in_next, /*@unique<5>*/ int *h_out_next, /*@ device @*/ /*@unique<2>*/ int *d_in_next, /*@ device @*/ /*@unique<1>*/ int *d_out_next, cudaStream_t stream_next, cudaEvent_t cycleDone_next, /*@unique<7>*/ int *h_data_source, /*@unique<8>*/ int *h_data_sink, int N, int inner_reps, bool uploaded, bool used, bool input);

// processWithStreams for an array of four streams, after the allocation of the buffers
/*@
  requires cuda_assume_alloc_succeeds() && cuda_assume_launch_succeeds() && cuda_assume_copies_succeed() && cuda_assume_streams_succeed();
  requires N == 4194304 && inner_reps == 5;
  context h_data_source != NULL && \pointer_length(h_data_source) == 4194304 && h_data_sink != NULL && \pointer_length(h_data_sink) == 4194304;
  context (\forall* int k; 0 <= k && k < 4194304; Perm({:h_data_source[k]:}, write));
  context (\forall* int k; 0 <= k && k < 4194304; Perm({:h_data_sink[k]:}, write));
@*/
void processWithStreams(/*@unique<7>*/ int *h_data_source, /*@unique<8>*/ int *h_data_sink, int N, int nreps, int inner_reps)
{
    /*@unique<3>*/ int *h_in[STREAM_COUNT];
    /*@unique<5>*/ int *h_out[STREAM_COUNT];
    /*@unique<2>*/ int *d_in[STREAM_COUNT];
    /*@unique<1>*/ int *d_out[STREAM_COUNT];
    cudaStream_t stream[STREAM_COUNT];
    cudaEvent_t  cycleDone[STREAM_COUNT];

    /*@
      loop_invariant 0 <= s && s <= 4 && N == 4194304;
      loop_invariant Perm(h_in[0], write) ** Perm(h_out[0], write) ** Perm(d_in[0], write) ** Perm(d_out[0], write) ** Perm(stream[0], write) ** Perm(cycleDone[0], write);
      loop_invariant Perm(h_in[1], write) ** Perm(h_out[1], write) ** Perm(d_in[1], write) ** Perm(d_out[1], write) ** Perm(stream[1], write) ** Perm(cycleDone[1], write);
      loop_invariant Perm(h_in[2], write) ** Perm(h_out[2], write) ** Perm(d_in[2], write) ** Perm(d_out[2], write) ** Perm(stream[2], write) ** Perm(cycleDone[2], write);
      loop_invariant Perm(h_in[3], write) ** Perm(h_out[3], write) ** Perm(d_in[3], write) ** Perm(d_out[3], write) ** Perm(stream[3], write) ** Perm(cycleDone[3], write);
      loop_invariant s > 0 ==> stream[0] > 0;
      loop_invariant s > 0 ==> cuda_stream(stream[0]);
      loop_invariant s > 0 ==> Perm(cuda_event_record(cycleDone[0])[0], write);
      loop_invariant s > 0 ==> cuda_record_stream(cuda_event(cycleDone[0])) == stream[0] && cuda_record_event(cuda_event(cycleDone[0])) == cycleDone[0];
      loop_invariant s > 0 ==> h_in[0] != NULL && \pointer_length(h_in[0]) == 4194304 && \pointer_block_offset(h_in[0]) == 0;
      loop_invariant s > 0 ==> h_out[0] != NULL && \pointer_length(h_out[0]) == 4194304 && \pointer_block_offset(h_out[0]) == 0;
      loop_invariant s > 0 ==> d_in[0] != NULL && \pointer_length(d_in[0]) == 4194304 && \pointer_block_offset(d_in[0]) == 0;
      loop_invariant s > 0 ==> d_out[0] != NULL && \pointer_length(d_out[0]) == 4194304 && \pointer_block_offset(d_out[0]) == 0;
      loop_invariant s > 0 ==> (\forall* int k; 0 <= k && k < 4194304; Perm({:h_in[0][k]:}, write));
      loop_invariant s > 0 ==> (\forall* int k; 0 <= k && k < 4194304; Perm({:h_out[0][k]:}, write));
      loop_invariant s > 0 ==> (\forall* int k; 0 <= k && k < 4194304; Perm({:d_in[0][k]:}, write));
      loop_invariant s > 0 ==> (\forall* int k; 0 <= k && k < 4194304; Perm({:d_out[0][k]:}, write));
      loop_invariant s > 1 ==> stream[1] > 0;
      loop_invariant s > 1 ==> cuda_stream(stream[1]);
      loop_invariant s > 1 ==> Perm(cuda_event_record(cycleDone[1])[0], write);
      loop_invariant s > 1 ==> cuda_record_stream(cuda_event(cycleDone[1])) == stream[1] && cuda_record_event(cuda_event(cycleDone[1])) == cycleDone[1];
      loop_invariant s > 1 ==> h_in[1] != NULL && \pointer_length(h_in[1]) == 4194304 && \pointer_block_offset(h_in[1]) == 0;
      loop_invariant s > 1 ==> h_out[1] != NULL && \pointer_length(h_out[1]) == 4194304 && \pointer_block_offset(h_out[1]) == 0;
      loop_invariant s > 1 ==> d_in[1] != NULL && \pointer_length(d_in[1]) == 4194304 && \pointer_block_offset(d_in[1]) == 0;
      loop_invariant s > 1 ==> d_out[1] != NULL && \pointer_length(d_out[1]) == 4194304 && \pointer_block_offset(d_out[1]) == 0;
      loop_invariant s > 1 ==> (\forall* int k; 0 <= k && k < 4194304; Perm({:h_in[1][k]:}, write));
      loop_invariant s > 1 ==> (\forall* int k; 0 <= k && k < 4194304; Perm({:h_out[1][k]:}, write));
      loop_invariant s > 1 ==> (\forall* int k; 0 <= k && k < 4194304; Perm({:d_in[1][k]:}, write));
      loop_invariant s > 1 ==> (\forall* int k; 0 <= k && k < 4194304; Perm({:d_out[1][k]:}, write));
      loop_invariant s > 2 ==> stream[2] > 0;
      loop_invariant s > 2 ==> cuda_stream(stream[2]);
      loop_invariant s > 2 ==> Perm(cuda_event_record(cycleDone[2])[0], write);
      loop_invariant s > 2 ==> cuda_record_stream(cuda_event(cycleDone[2])) == stream[2] && cuda_record_event(cuda_event(cycleDone[2])) == cycleDone[2];
      loop_invariant s > 2 ==> h_in[2] != NULL && \pointer_length(h_in[2]) == 4194304 && \pointer_block_offset(h_in[2]) == 0;
      loop_invariant s > 2 ==> h_out[2] != NULL && \pointer_length(h_out[2]) == 4194304 && \pointer_block_offset(h_out[2]) == 0;
      loop_invariant s > 2 ==> d_in[2] != NULL && \pointer_length(d_in[2]) == 4194304 && \pointer_block_offset(d_in[2]) == 0;
      loop_invariant s > 2 ==> d_out[2] != NULL && \pointer_length(d_out[2]) == 4194304 && \pointer_block_offset(d_out[2]) == 0;
      loop_invariant s > 2 ==> (\forall* int k; 0 <= k && k < 4194304; Perm({:h_in[2][k]:}, write));
      loop_invariant s > 2 ==> (\forall* int k; 0 <= k && k < 4194304; Perm({:h_out[2][k]:}, write));
      loop_invariant s > 2 ==> (\forall* int k; 0 <= k && k < 4194304; Perm({:d_in[2][k]:}, write));
      loop_invariant s > 2 ==> (\forall* int k; 0 <= k && k < 4194304; Perm({:d_out[2][k]:}, write));
      loop_invariant s > 3 ==> stream[3] > 0;
      loop_invariant s > 3 ==> cuda_stream(stream[3]);
      loop_invariant s > 3 ==> Perm(cuda_event_record(cycleDone[3])[0], write);
      loop_invariant s > 3 ==> cuda_record_stream(cuda_event(cycleDone[3])) == stream[3] && cuda_record_event(cuda_event(cycleDone[3])) == cycleDone[3];
      loop_invariant s > 3 ==> h_in[3] != NULL && \pointer_length(h_in[3]) == 4194304 && \pointer_block_offset(h_in[3]) == 0;
      loop_invariant s > 3 ==> h_out[3] != NULL && \pointer_length(h_out[3]) == 4194304 && \pointer_block_offset(h_out[3]) == 0;
      loop_invariant s > 3 ==> d_in[3] != NULL && \pointer_length(d_in[3]) == 4194304 && \pointer_block_offset(d_in[3]) == 0;
      loop_invariant s > 3 ==> d_out[3] != NULL && \pointer_length(d_out[3]) == 4194304 && \pointer_block_offset(d_out[3]) == 0;
      loop_invariant s > 3 ==> (\forall* int k; 0 <= k && k < 4194304; Perm({:h_in[3][k]:}, write));
      loop_invariant s > 3 ==> (\forall* int k; 0 <= k && k < 4194304; Perm({:h_out[3][k]:}, write));
      loop_invariant s > 3 ==> (\forall* int k; 0 <= k && k < 4194304; Perm({:d_in[3][k]:}, write));
      loop_invariant s > 3 ==> (\forall* int k; 0 <= k && k < 4194304; Perm({:d_out[3][k]:}, write));
    @*/
    for (int s = 0; s < STREAM_COUNT; ++s) {
        checkCudaErrors(cudaMallocHost(&h_in[s], N * sizeof(int)));
        checkCudaErrors(cudaMallocHost(&h_out[s], N * sizeof(int)));
        checkCudaErrors(cudaMalloc(&d_in[s], N * sizeof(int)));
        checkCudaErrors(cudaMalloc(&d_out[s], N * sizeof(int)));
        checkCudaErrors(cudaStreamCreate(&stream[s]));
        checkCudaErrors(cudaEventCreate(&cycleDone[s]));
        cudaEventRecord(cycleDone[s], stream[s]);
    }

    int current_stream = 0;

    /*@
      loop_invariant 0 <= i && current_stream == i % 4 && 0 <= current_stream && current_stream < 4;
      loop_invariant N == 4194304 && inner_reps == 5;
      loop_invariant h_data_source != NULL && \pointer_length(h_data_source) == 4194304 && h_data_sink != NULL && \pointer_length(h_data_sink) == 4194304;
      loop_invariant (\forall* int k; 0 <= k && k < 4194304; Perm({:h_data_source[k]:}, write));
      loop_invariant (\forall* int k; 0 <= k && k < 4194304; Perm({:h_data_sink[k]:}, write));
      loop_invariant Perm(h_in[0], write) ** Perm(h_out[0], write) ** Perm(d_in[0], write) ** Perm(d_out[0], write) ** Perm(stream[0], write) ** Perm(cycleDone[0], write);
      loop_invariant Perm(h_in[1], write) ** Perm(h_out[1], write) ** Perm(d_in[1], write) ** Perm(d_out[1], write) ** Perm(stream[1], write) ** Perm(cycleDone[1], write);
      loop_invariant Perm(h_in[2], write) ** Perm(h_out[2], write) ** Perm(d_in[2], write) ** Perm(d_out[2], write) ** Perm(stream[2], write) ** Perm(cycleDone[2], write);
      loop_invariant Perm(h_in[3], write) ** Perm(h_out[3], write) ** Perm(d_in[3], write) ** Perm(d_out[3], write) ** Perm(stream[3], write) ** Perm(cycleDone[3], write);
      loop_invariant stream[0] > 0;
      loop_invariant cuda_stream(stream[0]);
      loop_invariant Perm(cuda_event_record(cycleDone[0])[0], write);
      loop_invariant cuda_record_stream(cuda_event(cycleDone[0])) == stream[0] && cuda_record_event(cuda_event(cycleDone[0])) == cycleDone[0];
      loop_invariant h_in[0] != NULL && \pointer_length(h_in[0]) == 4194304 && \pointer_block_offset(h_in[0]) == 0;
      loop_invariant h_out[0] != NULL && \pointer_length(h_out[0]) == 4194304 && \pointer_block_offset(h_out[0]) == 0;
      loop_invariant d_in[0] != NULL && \pointer_length(d_in[0]) == 4194304 && \pointer_block_offset(d_in[0]) == 0;
      loop_invariant d_out[0] != NULL && \pointer_length(d_out[0]) == 4194304 && \pointer_block_offset(d_out[0]) == 0;
      loop_invariant stream[1] > 0;
      loop_invariant cuda_stream(stream[1]);
      loop_invariant Perm(cuda_event_record(cycleDone[1])[0], write);
      loop_invariant cuda_record_stream(cuda_event(cycleDone[1])) == stream[1] && cuda_record_event(cuda_event(cycleDone[1])) == cycleDone[1];
      loop_invariant h_in[1] != NULL && \pointer_length(h_in[1]) == 4194304 && \pointer_block_offset(h_in[1]) == 0;
      loop_invariant h_out[1] != NULL && \pointer_length(h_out[1]) == 4194304 && \pointer_block_offset(h_out[1]) == 0;
      loop_invariant d_in[1] != NULL && \pointer_length(d_in[1]) == 4194304 && \pointer_block_offset(d_in[1]) == 0;
      loop_invariant d_out[1] != NULL && \pointer_length(d_out[1]) == 4194304 && \pointer_block_offset(d_out[1]) == 0;
      loop_invariant stream[2] > 0;
      loop_invariant cuda_stream(stream[2]);
      loop_invariant Perm(cuda_event_record(cycleDone[2])[0], write);
      loop_invariant cuda_record_stream(cuda_event(cycleDone[2])) == stream[2] && cuda_record_event(cuda_event(cycleDone[2])) == cycleDone[2];
      loop_invariant h_in[2] != NULL && \pointer_length(h_in[2]) == 4194304 && \pointer_block_offset(h_in[2]) == 0;
      loop_invariant h_out[2] != NULL && \pointer_length(h_out[2]) == 4194304 && \pointer_block_offset(h_out[2]) == 0;
      loop_invariant d_in[2] != NULL && \pointer_length(d_in[2]) == 4194304 && \pointer_block_offset(d_in[2]) == 0;
      loop_invariant d_out[2] != NULL && \pointer_length(d_out[2]) == 4194304 && \pointer_block_offset(d_out[2]) == 0;
      loop_invariant stream[3] > 0;
      loop_invariant cuda_stream(stream[3]);
      loop_invariant Perm(cuda_event_record(cycleDone[3])[0], write);
      loop_invariant cuda_record_stream(cuda_event(cycleDone[3])) == stream[3] && cuda_record_event(cuda_event(cycleDone[3])) == cycleDone[3];
      loop_invariant h_in[3] != NULL && \pointer_length(h_in[3]) == 4194304 && \pointer_block_offset(h_in[3]) == 0;
      loop_invariant h_out[3] != NULL && \pointer_length(h_out[3]) == 4194304 && \pointer_block_offset(h_out[3]) == 0;
      loop_invariant d_in[3] != NULL && \pointer_length(d_in[3]) == 4194304 && \pointer_block_offset(d_in[3]) == 0;
      loop_invariant d_out[3] != NULL && \pointer_length(d_out[3]) == 4194304 && \pointer_block_offset(d_out[3]) == 0;
      loop_invariant (\forall* int k; 0 <= k && k < 4194304; Perm({:h_in[0][k]:}, 1\2));
      loop_invariant current_stream == 0 ==> (\forall* int k; 0 <= k && k < 4194304; Perm({:h_out[0][k]:}, write));
      loop_invariant current_stream == 0 ==> (\forall* int k; 0 <= k && k < 4194304; Perm({:d_out[0][k]:}, write));
      loop_invariant current_stream == 0 && i > 0 ==> (\forall* int k; 0 <= k && k < 4194304; Perm({:\stream_view(stream[0], h_in[0])[k]:}, 1\2));
      loop_invariant current_stream == 0 && i > 0 ==> (\forall* int k; 0 <= k && k < 4194304; Perm({:\stream_view(stream[0], d_in[0])[k]:}, write));
      loop_invariant current_stream == 0 && i == 0 ==> (\forall* int k; 0 <= k && k < 4194304; Perm({:h_in[0][k]:}, 1\2));
      loop_invariant current_stream == 0 && i == 0 ==> (\forall* int k; 0 <= k && k < 4194304; Perm({:d_in[0][k]:}, write));
      loop_invariant current_stream != 0 && i > 4 ==> (\forall* int k; 0 <= k && k < 4194304; Perm({:\stream_view(cuda_event(cycleDone[0]), h_in[0])[k]:}, 1\2));
      loop_invariant current_stream != 0 && i > 0 && i <= 4 ==> (\forall* int k; 0 <= k && k < 4194304; Perm({:h_in[0][k]:}, 1\2));
      loop_invariant current_stream != 0 && i > 0 ==> (\forall* int k; 0 <= k && k < 4194304; Perm({:\stream_view(cuda_event(cycleDone[0]), h_out[0])[k]:}, write));
      loop_invariant current_stream != 0 && i > 0 ==> (\forall* int k; 0 <= k && k < 4194304; Perm({:\stream_view(cuda_event(cycleDone[0]), d_in[0])[k]:}, write));
      loop_invariant current_stream != 0 && i > 0 ==> (\forall* int k; 0 <= k && k < 4194304; Perm({:\stream_view(cuda_event(cycleDone[0]), d_out[0])[k]:}, write));
      loop_invariant (\forall* int k; 0 <= k && k < 4194304; Perm({:h_in[1][k]:}, 1\2));
      loop_invariant current_stream == 1 ==> (\forall* int k; 0 <= k && k < 4194304; Perm({:h_out[1][k]:}, write));
      loop_invariant current_stream == 1 ==> (\forall* int k; 0 <= k && k < 4194304; Perm({:d_out[1][k]:}, write));
      loop_invariant current_stream == 1 && i > 0 ==> (\forall* int k; 0 <= k && k < 4194304; Perm({:\stream_view(stream[1], h_in[1])[k]:}, 1\2));
      loop_invariant current_stream == 1 && i > 0 ==> (\forall* int k; 0 <= k && k < 4194304; Perm({:\stream_view(stream[1], d_in[1])[k]:}, write));
      loop_invariant current_stream != 1 && i > 1 ==> (\forall* int k; 0 <= k && k < 4194304; Perm({:\stream_view(cuda_event(cycleDone[1]), h_in[1])[k]:}, 1\2));
      loop_invariant current_stream != 1 && i > 1 ==> (\forall* int k; 0 <= k && k < 4194304; Perm({:\stream_view(cuda_event(cycleDone[1]), h_out[1])[k]:}, write));
      loop_invariant current_stream != 1 && i > 1 ==> (\forall* int k; 0 <= k && k < 4194304; Perm({:\stream_view(cuda_event(cycleDone[1]), d_in[1])[k]:}, write));
      loop_invariant current_stream != 1 && i > 1 ==> (\forall* int k; 0 <= k && k < 4194304; Perm({:\stream_view(cuda_event(cycleDone[1]), d_out[1])[k]:}, write));
      loop_invariant current_stream != 1 && i <= 1 ==> (\forall* int k; 0 <= k && k < 4194304; Perm({:h_in[1][k]:}, 1\2));
      loop_invariant current_stream != 1 && i <= 1 ==> (\forall* int k; 0 <= k && k < 4194304; Perm({:h_out[1][k]:}, write));
      loop_invariant current_stream != 1 && i <= 1 ==> (\forall* int k; 0 <= k && k < 4194304; Perm({:d_in[1][k]:}, write));
      loop_invariant current_stream != 1 && i <= 1 ==> (\forall* int k; 0 <= k && k < 4194304; Perm({:d_out[1][k]:}, write));
      loop_invariant (\forall* int k; 0 <= k && k < 4194304; Perm({:h_in[2][k]:}, 1\2));
      loop_invariant current_stream == 2 ==> (\forall* int k; 0 <= k && k < 4194304; Perm({:h_out[2][k]:}, write));
      loop_invariant current_stream == 2 ==> (\forall* int k; 0 <= k && k < 4194304; Perm({:d_out[2][k]:}, write));
      loop_invariant current_stream == 2 && i > 0 ==> (\forall* int k; 0 <= k && k < 4194304; Perm({:\stream_view(stream[2], h_in[2])[k]:}, 1\2));
      loop_invariant current_stream == 2 && i > 0 ==> (\forall* int k; 0 <= k && k < 4194304; Perm({:\stream_view(stream[2], d_in[2])[k]:}, write));
      loop_invariant current_stream != 2 && i > 2 ==> (\forall* int k; 0 <= k && k < 4194304; Perm({:\stream_view(cuda_event(cycleDone[2]), h_in[2])[k]:}, 1\2));
      loop_invariant current_stream != 2 && i > 2 ==> (\forall* int k; 0 <= k && k < 4194304; Perm({:\stream_view(cuda_event(cycleDone[2]), h_out[2])[k]:}, write));
      loop_invariant current_stream != 2 && i > 2 ==> (\forall* int k; 0 <= k && k < 4194304; Perm({:\stream_view(cuda_event(cycleDone[2]), d_in[2])[k]:}, write));
      loop_invariant current_stream != 2 && i > 2 ==> (\forall* int k; 0 <= k && k < 4194304; Perm({:\stream_view(cuda_event(cycleDone[2]), d_out[2])[k]:}, write));
      loop_invariant current_stream != 2 && i <= 2 ==> (\forall* int k; 0 <= k && k < 4194304; Perm({:h_in[2][k]:}, 1\2));
      loop_invariant current_stream != 2 && i <= 2 ==> (\forall* int k; 0 <= k && k < 4194304; Perm({:h_out[2][k]:}, write));
      loop_invariant current_stream != 2 && i <= 2 ==> (\forall* int k; 0 <= k && k < 4194304; Perm({:d_in[2][k]:}, write));
      loop_invariant current_stream != 2 && i <= 2 ==> (\forall* int k; 0 <= k && k < 4194304; Perm({:d_out[2][k]:}, write));
      loop_invariant (\forall* int k; 0 <= k && k < 4194304; Perm({:h_in[3][k]:}, 1\2));
      loop_invariant current_stream == 3 ==> (\forall* int k; 0 <= k && k < 4194304; Perm({:h_out[3][k]:}, write));
      loop_invariant current_stream == 3 ==> (\forall* int k; 0 <= k && k < 4194304; Perm({:d_out[3][k]:}, write));
      loop_invariant current_stream == 3 && i > 0 ==> (\forall* int k; 0 <= k && k < 4194304; Perm({:\stream_view(stream[3], h_in[3])[k]:}, 1\2));
      loop_invariant current_stream == 3 && i > 0 ==> (\forall* int k; 0 <= k && k < 4194304; Perm({:\stream_view(stream[3], d_in[3])[k]:}, write));
      loop_invariant current_stream != 3 && i > 3 ==> (\forall* int k; 0 <= k && k < 4194304; Perm({:\stream_view(cuda_event(cycleDone[3]), h_in[3])[k]:}, 1\2));
      loop_invariant current_stream != 3 && i > 3 ==> (\forall* int k; 0 <= k && k < 4194304; Perm({:\stream_view(cuda_event(cycleDone[3]), h_out[3])[k]:}, write));
      loop_invariant current_stream != 3 && i > 3 ==> (\forall* int k; 0 <= k && k < 4194304; Perm({:\stream_view(cuda_event(cycleDone[3]), d_in[3])[k]:}, write));
      loop_invariant current_stream != 3 && i > 3 ==> (\forall* int k; 0 <= k && k < 4194304; Perm({:\stream_view(cuda_event(cycleDone[3]), d_out[3])[k]:}, write));
      loop_invariant current_stream != 3 && i <= 3 ==> (\forall* int k; 0 <= k && k < 4194304; Perm({:h_in[3][k]:}, 1\2));
      loop_invariant current_stream != 3 && i <= 3 ==> (\forall* int k; 0 <= k && k < 4194304; Perm({:h_out[3][k]:}, write));
      loop_invariant current_stream != 3 && i <= 3 ==> (\forall* int k; 0 <= k && k < 4194304; Perm({:d_in[3][k]:}, write));
      loop_invariant current_stream != 3 && i <= 3 ==> (\forall* int k; 0 <= k && k < 4194304; Perm({:d_out[3][k]:}, write));
    @*/
    for (int i = 0; i < nreps; ++i) {
        int next_stream = (current_stream + 1) % STREAM_COUNT;

        //@ ghost if (current_stream == 0) { assert next_stream == 1; } else if (current_stream == 1) { assert next_stream == 2; } else if (current_stream == 2) { assert next_stream == 3; } else { assert current_stream == 3 && next_stream == 0; }
        cycle(h_in[current_stream], h_out[current_stream], d_in[current_stream], d_out[current_stream], stream[current_stream], cycleDone[current_stream],
              h_in[next_stream], h_out[next_stream], d_in[next_stream], d_out[next_stream], stream[next_stream], cycleDone[next_stream],
              h_data_source, h_data_sink, N, inner_reps, i > 0, i > next_stream, next_stream != 0 || i > 4);

        current_stream = next_stream;
    }
}
