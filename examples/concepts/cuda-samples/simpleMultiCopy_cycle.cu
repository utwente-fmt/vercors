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

//:: cases CudaSamplesSimpleMultiCopyCycle
//:: tool silicon
//:: verdict Pass
// vercors-only: nvcc needs helper_cuda.h from cuda-samples/Common

/* From NVIDIA/cuda-samples, cpp/0_Introduction/simpleMultiCopy/simpleMultiCopy.cu, with VerCors
 * annotations: the body of the loop of processWithStreams with SIMULATE_IO, as a function, for a current
 * and a next stream that are different. (See simpleMultiCopy.cu for one stream.) The parameters
 * uploaded, used and input are only for the specification: they say what the streams did before.
 *
 * In this version, the host waits for the event of the next stream before it uses the buffers of that
 * stream. Verified: memory safety and race freedom, for the size of the sample. See
 * simpleMultiCopy_streams.cu for the loop.
 *
 * Use --no-infer-heap-context-into-frame and --no-dead-code-check, which save time.
 * --backend-option --moreJoins=1 and --backend-option --checkTimeout=100 save more: this takes 9
 * minutes without the first, and more than 5 without the second.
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

/*@
  // The buffers of the current stream. The stream has the new input, if it was uploaded.
  resource current_buffers(bool uploaded, int stream, unique<3> int* h_in, unique<5> int* h_out, unique<2> int* d_in, unique<1> int* d_out) =
    h_in != NULL ** \pointer_length(h_in) == 4194304 ** h_out != NULL ** \pointer_length(h_out) == 4194304 **
    d_in != NULL ** \pointer_length(d_in) == 4194304 ** d_out != NULL ** \pointer_length(d_out) == 4194304 **
    (\forall* int k; 0 <= k && k < 4194304; Perm({:h_out[k]:}, write)) **
    (\forall* int k; 0 <= k && k < 4194304; Perm({:d_out[k]:}, write)) **
    (\forall* int k; 0 <= k && k < 4194304; Perm({:h_in[k]:}, 1\2)) **
    (uploaded ==> (\forall* int k; 0 <= k && k < 4194304; Perm({:\stream_view(stream, h_in)[k]:}, 1\2))) **
    (uploaded ==> (\forall* int k; 0 <= k && k < 4194304; Perm({:\stream_view(stream, d_in)[k]:}, write))) **
    (!uploaded ==> (\forall* int k; 0 <= k && k < 4194304; Perm({:h_in[k]:}, 1\2))) **
    (!uploaded ==> (\forall* int k; 0 <= k && k < 4194304; Perm({:d_in[k]:}, write)));

  // The buffers of another stream. If the stream was used, they are free after its last event. If it also
  // had input, that is the memory that it reads.
  resource other_buffers(bool used, bool input, int record, unique<3> int* h_in, unique<5> int* h_out, unique<2> int* d_in, unique<1> int* d_out) =
    h_in != NULL ** \pointer_length(h_in) == 4194304 ** h_out != NULL ** \pointer_length(h_out) == 4194304 **
    d_in != NULL ** \pointer_length(d_in) == 4194304 ** d_out != NULL ** \pointer_length(d_out) == 4194304 **
    (\forall* int k; 0 <= k && k < 4194304; Perm({:h_in[k]:}, 1\2)) **
    (used && input ==> (\forall* int k; 0 <= k && k < 4194304; Perm({:\stream_view(record, h_in)[k]:}, 1\2))) **
    (!(used && input) ==> (\forall* int k; 0 <= k && k < 4194304; Perm({:h_in[k]:}, 1\2))) **
    (used ==> (\forall* int k; 0 <= k && k < 4194304; Perm({:\stream_view(record, h_out)[k]:}, write))) **
    (used ==> (\forall* int k; 0 <= k && k < 4194304; Perm({:\stream_view(record, d_in)[k]:}, write))) **
    (used ==> (\forall* int k; 0 <= k && k < 4194304; Perm({:\stream_view(record, d_out)[k]:}, write))) **
    (!used ==> (\forall* int k; 0 <= k && k < 4194304; Perm({:h_out[k]:}, write))) **
    (!used ==> (\forall* int k; 0 <= k && k < 4194304; Perm({:d_in[k]:}, write))) **
    (!used ==> (\forall* int k; 0 <= k && k < 4194304; Perm({:d_out[k]:}, write)));
@*/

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
  requires current_buffers(uploaded, stream_cur, h_in_cur, h_out_cur, d_in_cur, d_out_cur);
  requires other_buffers(used, input, cuda_event(cycleDone_next), h_in_next, h_out_next, d_in_next, d_out_next);
  ensures other_buffers(true, uploaded, cuda_event(cycleDone_cur), h_in_cur, h_out_cur, d_in_cur, d_out_cur);
  ensures current_buffers(true, stream_next, h_in_next, h_out_next, d_in_next, d_out_next);
@*/
//@ exits \exit_status == 1;
void cycle(/*@unique<3>*/ int *h_in_cur, /*@unique<5>*/ int *h_out_cur, /*@ device @*/ /*@unique<2>*/ int *d_in_cur, /*@ device @*/ /*@unique<1>*/ int *d_out_cur, cudaStream_t stream_cur, cudaEvent_t cycleDone_cur, /*@unique<3>*/ int *h_in_next, /*@unique<5>*/ int *h_out_next, /*@ device @*/ /*@unique<2>*/ int *d_in_next, /*@ device @*/ /*@unique<1>*/ int *d_out_next, cudaStream_t stream_next, cudaEvent_t cycleDone_next, /*@unique<7>*/ int *h_data_source, /*@unique<8>*/ int *h_data_sink, int N, int inner_reps, bool uploaded, bool used, bool input)
{
    //@ unfold current_buffers(uploaded, stream_cur, h_in_cur, h_out_cur, d_in_cur, d_out_cur);
    //@ unfold other_buffers(used, input, cuda_event(cycleDone_next), h_in_next, h_out_next, d_in_next, d_out_next);
    int memsize = N * sizeof(int);

    // Ensure that processing and copying of the last cycle has finished
    cudaEventSynchronize(cycleDone_next);

    // Store the result
    memcpy(h_data_sink, h_out_cur, memsize);

    // Read new input
    memcpy(h_in_next, h_data_source, memsize);

    // Process current frame
    incKernel<<<N / 512, 512, 0, stream_cur>>>(d_out_cur, d_in_cur, N, inner_reps);

    // Upload next frame
    checkCudaErrors(cudaMemcpyAsync(d_in_next, h_in_next, N * sizeof(int), cudaMemcpyHostToDevice, stream_next));

    // Download current frame
    checkCudaErrors(cudaMemcpyAsync(h_out_cur, d_out_cur, N * sizeof(int), cudaMemcpyDeviceToHost, stream_cur));

    checkCudaErrors(cudaEventRecord(cycleDone_cur, stream_cur));
    //@ fold other_buffers(true, uploaded, cuda_event(cycleDone_cur), h_in_cur, h_out_cur, d_in_cur, d_out_cur);
    //@ fold current_buffers(true, stream_next, h_in_next, h_out_next, d_in_next, d_out_next);
}
