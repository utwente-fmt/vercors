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

//:: cases CudaSamplesStreamPriorities
//:: tool silicon
//:: verdict Pass
// vercors-only: nvcc needs helper_cuda.h from cuda-samples/Common

/* From NVIDIA/cuda-samples, cpp/3_CUDA_Features/StreamPriorities, with VerCors
 * annotations. Changes: the macros ERR_EQ and ERR_NE use a block instead of
 * do { .. } while (0), memcmp is a function with a contract, and the events that
 * only measure time are removed. cudaDeviceSynchronize is added after the copies to
 * the device: without it VerCors rejects the program, since by the documentation
 * the kernels in the non-blocking streams may start before the copies are done (see
 * StreamPriorities_race.cu). The loop with the launches, its body and the end of main are functions,
 * which makes verification much faster.
 *
 * Verified: memory safety and race freedom of the kernel and the host code, and
 * that the copies are equal to the source, so that the sample never exits with
 * an error after the kernels. The priority of a stream has no influence on
 * this. The sample does not check the launches, so these are assumed to succeed.
 *
 * Use --no-infer-heap-context-into-frame and --no-dead-code-check, which save time.
 */

// std::system includes
#include <cstdio>

// CUDA-C includes
#include <cuda_runtime.h>
#include <helper_cuda.h>

#define TOTAL_SIZE 256 * 1024 * 1024
#define EACH_SIZE  128 * 1024 * 1024

// # threadblocks
#define TBLOCKS 1024
#define THREADS 512

// throw error on equality
#define ERR_EQ(X, Y)                                                                 \
    {                                                                                \
        if ((X) == (Y)) {                                                            \
            fprintf(stderr, "Error in %s at %s:%d\n", "main", "StreamPriorities.cu", __LINE__); \
            exit(-1);                                                                \
        }                                                                            \
    }

// throw error on difference
#define ERR_NE(X, Y)                                                                 \
    {                                                                                \
        if ((X) != (Y)) {                                                            \
            fprintf(stderr, "Error in %s at %s:%d\n", "main", "StreamPriorities.cu", __LINE__); \
            exit(-1);                                                                \
        }                                                                            \
    }

// copy from source -> destination arrays
// Thread \gtid of the 524288 threads copies the elements \gtid + 524288 * k
/*@
  extract_body
  kernel_dim 1;
  context blockDim.x == 512 && gridDim.x == 1024;
  context n == 134217728;
  context_everywhere dst != NULL && \pointer_length(dst) >= 33554432;
  context_everywhere src != NULL && \pointer_length(src) >= 33554432;
  context (\forall* int k; 0 <= k && k < 64; Perm({:src[\gtid + 524288 * k]:}, 1\2));
  context (\forall* int k; 0 <= k && k < 64; Perm({:dst[\gtid + 524288 * k]:}, write));
  ensures (\forall int k; 0 <= k && k < 64; {:dst[\gtid + 524288 * k]:} == src[\gtid + 524288 * k]);
@*/
__global__ void memcpy_kernel(/*@unique<1>*/ int *dst, /*@unique<2>*/ int *src, size_t n)
{
    int num = gridDim.x * blockDim.x;
    int id  = blockDim.x * blockIdx.x + threadIdx.x;

    /*@
      loop_invariant \gtid <= i && i <= 33554432 + \gtid && (i - \gtid) % 524288 == 0;
      loop_invariant (\forall* int k; 0 <= k && k < 64; Perm({:src[\gtid + 524288 * k]:}, 1\2));
      loop_invariant (\forall* int k; 0 <= k && k < 64; Perm({:dst[\gtid + 524288 * k]:}, write));
      loop_invariant (\forall int k; 0 <= k && k < 64 && \gtid + 524288 * k < i; {:dst[\gtid + 524288 * k]:} == src[\gtid + 524288 * k]);
      decreases n - i;
    @*/
    for (int i = id; i < n / sizeof(int); i += num) {
        dst[i] = src[i];
    }
}

// initialise memory
/*@
  requires n == 268435456;
  context buf != NULL && \pointer_length(buf) == 67108864;
  context (\forall* int i; 0 <= i && i < 67108864; Perm({:buf[i]:}, write));
  ensures (\forall int i; 0 <= i && i < 67108864; {:buf[i]:} == i);
@*/
void mem_init(/*@unique<3>*/ int *buf, size_t n)
{
    /*@
      loop_invariant 0 <= i && i <= 67108864;
      loop_invariant (\forall* int j; 0 <= j && j < 67108864; Perm({:buf[j]:}, write));
      loop_invariant (\forall int j; 0 <= j && j < i; {:buf[j]:} == j);
    @*/
    for (int i = 0; i < n / sizeof(int); i++) {
        buf[i] = i;
    }
}

// 0 when the arrays are equal, as memcmp of string.h
/*@
  requires n == 268435456;
  context a != NULL && \pointer_length(a) == 67108864 && b != NULL && \pointer_length(b) == 67108864;
  context (\forall* int i; 0 <= i && i < 67108864; Perm({:a[i]:}, 1\2));
  context (\forall* int i; 0 <= i && i < 67108864; Perm({:b[i]:}, 1\2));
  requires (\forall int i; 0 <= i && i < 67108864; {:a[i]:} == b[i]);
  ensures \result == 0;
@*/
int memcmp(/*@unique<4>*/ int *a, /*@unique<3>*/ int *b, size_t n);

// The part of the loop of main for one of the two streams
/*@
  requires cuda_assume_launch_succeeds();
  context i == 0 || i == 134217728;
  context cuda_stream(stream);
  context dst != NULL && \pointer_length(dst) == 67108864 && \pointer_block_offset(dst) == 0;
  context src != NULL && \pointer_length(src) == 67108864 && \pointer_block_offset(src) == 0;
  requires (\forall* int k; i / 4 <= k && k < i / 4 + 33554432; Perm({:dst[k]:}, write));
  requires (\forall* int k; i / 4 <= k && k < i / 4 + 33554432; Perm({:src[k]:}, 1\2));
  requires (\forall int k; i / 4 <= k && k < i / 4 + 33554432; {:src[k]:} == k);
  ensures (\forall* int k; i / 4 <= k && k < i / 4 + 33554432; Perm({:\stream_view(stream, dst)[k]:}, write));
  ensures (\forall* int k; i / 4 <= k && k < i / 4 + 33554432; Perm({:\stream_view(stream, src)[k]:}, 1\2));
  ensures (\forall int k; i / 4 <= k && k < i / 4 + 33554432; {:\stream_view(stream, dst)[k]:} == k);
@*/
void launch_part(/*@ device @*/ /*@unique<1>*/ int *dst, /*@ device @*/ /*@unique<2>*/ int *src, int i, cudaStream_t stream)
{
    int j = i / sizeof(int);
    memcpy_kernel<<<TBLOCKS, THREADS, 0, stream>>>(dst + j, src + j, EACH_SIZE);
    //@ assert (\forall int k; j <= k && k < j + 33554432; {:\stream_view(stream, dst) + k:} == \stream_view(stream, dst + j) + (k - j));
    //@ assert (\forall int k; j <= k && k < j + 33554432; {:\stream_view(stream, src) + k:} == \stream_view(stream, src + j) + (k - j));
}

// The middle of main: runs the kernels, and waits for them with events
/*@
  requires cuda_assume_launch_succeeds();
  context cuda_stream(st_low) ** cuda_stream(st_hi);
  requires st_low > 0 && st_hi > 0 && st_low != st_hi;
  context d_dst_low != NULL && \pointer_length(d_dst_low) == 67108864 && \pointer_block_offset(d_dst_low) == 0;
  context d_src_low != NULL && \pointer_length(d_src_low) == 67108864 && \pointer_block_offset(d_src_low) == 0;
  context (\forall* int k; 0 <= k && k < 67108864; Perm({:d_dst_low[k]:}, write));
  requires (\forall* int k; 0 <= k && k < 67108864; Perm({:d_src_low[k]:}, 1\2));
  requires (\forall int k; 0 <= k && k < 67108864; {:d_src_low[k]:} == k);
  ensures (\forall int k; 0 <= k && k < 67108864; {:d_dst_low[k]:} == k);
  context d_dst_hi != NULL && \pointer_length(d_dst_hi) == 67108864 && \pointer_block_offset(d_dst_hi) == 0;
  context d_src_hi != NULL && \pointer_length(d_src_hi) == 67108864 && \pointer_block_offset(d_src_hi) == 0;
  context (\forall* int k; 0 <= k && k < 67108864; Perm({:d_dst_hi[k]:}, write));
  requires (\forall* int k; 0 <= k && k < 67108864; Perm({:d_src_hi[k]:}, 1\2));
  requires (\forall int k; 0 <= k && k < 67108864; {:d_src_hi[k]:} == k);
  ensures (\forall int k; 0 <= k && k < 67108864; {:d_dst_hi[k]:} == k);
@*/
//@ exits \exit_status == 1;
void run_kernels(/*@ device @*/ /*@unique<1>*/ int *d_dst_low, /*@ device @*/ /*@unique<2>*/ int *d_src_low, /*@ device @*/ /*@unique<1>*/ int *d_dst_hi, /*@ device @*/ /*@unique<2>*/ int *d_src_hi, cudaStream_t st_low, cudaStream_t st_hi)
{
    // create some events
    cudaEvent_t ev_end_low;
    cudaEvent_t ev_end_hi;
    checkCudaErrors(cudaEventCreate(&ev_end_low));
    checkCudaErrors(cudaEventCreate(&ev_end_hi));

    /* */

    // call pair of kernels repeatedly (with different priority streams)

    /*@
      loop_invariant cuda_assume_launch_succeeds();
      loop_invariant (i == 0 || i == 134217728 || i == 268435456);
      loop_invariant cuda_stream(st_low) ** cuda_stream(st_hi);
      loop_invariant d_dst_low != NULL && \pointer_length(d_dst_low) == 67108864 && \pointer_block_offset(d_dst_low) == 0;
      loop_invariant d_src_low != NULL && \pointer_length(d_src_low) == 67108864 && \pointer_block_offset(d_src_low) == 0;
      // the first part is done by the stream, the rest is still with the host
      loop_invariant (\forall* int k; 0 <= k && k < i / 4; Perm({:\stream_view(st_low, d_dst_low)[k]:}, write));
      loop_invariant (\forall* int k; 0 <= k && k < i / 4; Perm({:\stream_view(st_low, d_src_low)[k]:}, 1\2));
      loop_invariant (\forall* int k; i / 4 <= k && k < 67108864; Perm({:d_dst_low[k]:}, write));
      loop_invariant (\forall* int k; i / 4 <= k && k < 67108864; Perm({:d_src_low[k]:}, 1\2));
      loop_invariant (\forall int k; 0 <= k && k < i / 4; {:\stream_view(st_low, d_dst_low)[k]:} == k);
      loop_invariant (\forall int k; i / 4 <= k && k < 67108864; {:d_src_low[k]:} == k);
      loop_invariant d_dst_hi != NULL && \pointer_length(d_dst_hi) == 67108864 && \pointer_block_offset(d_dst_hi) == 0;
      loop_invariant d_src_hi != NULL && \pointer_length(d_src_hi) == 67108864 && \pointer_block_offset(d_src_hi) == 0;
      // the first part is done by the stream, the rest is still with the host
      loop_invariant (\forall* int k; 0 <= k && k < i / 4; Perm({:\stream_view(st_hi, d_dst_hi)[k]:}, write));
      loop_invariant (\forall* int k; 0 <= k && k < i / 4; Perm({:\stream_view(st_hi, d_src_hi)[k]:}, 1\2));
      loop_invariant (\forall* int k; i / 4 <= k && k < 67108864; Perm({:d_dst_hi[k]:}, write));
      loop_invariant (\forall* int k; i / 4 <= k && k < 67108864; Perm({:d_src_hi[k]:}, 1\2));
      loop_invariant (\forall int k; 0 <= k && k < i / 4; {:\stream_view(st_hi, d_dst_hi)[k]:} == k);
      loop_invariant (\forall int k; i / 4 <= k && k < 67108864; {:d_src_hi[k]:} == k);
    @*/
    for (int i = 0; i < TOTAL_SIZE; i += EACH_SIZE) {
        launch_part(d_dst_low, d_src_low, i, st_low);
        launch_part(d_dst_hi, d_src_hi, i, st_hi);
    }

    checkCudaErrors(cudaEventRecord(ev_end_low, st_low));
    checkCudaErrors(cudaEventRecord(ev_end_hi, st_hi));

    checkCudaErrors(cudaEventSynchronize(ev_end_low));
    checkCudaErrors(cudaEventSynchronize(ev_end_hi));

    /* */
}

// The end of main: copies the results back and compares them
/*@
  context d_dst_low != NULL && \pointer_length(d_dst_low) == 67108864;
  context (\forall* int k; 0 <= k && k < 67108864; Perm({:d_dst_low[k]:}, write));
  requires (\forall int k; 0 <= k && k < 67108864; {:d_dst_low[k]:} == k);
  context d_dst_hi != NULL && \pointer_length(d_dst_hi) == 67108864;
  context (\forall* int k; 0 <= k && k < 67108864; Perm({:d_dst_hi[k]:}, write));
  requires (\forall int k; 0 <= k && k < 67108864; {:d_dst_hi[k]:} == k);
  context h_dst_low != NULL && \pointer_length(h_dst_low) == 67108864;
  context (\forall* int k; 0 <= k && k < 67108864; Perm({:h_dst_low[k]:}, write));
  context h_dst_hi != NULL && \pointer_length(h_dst_hi) == 67108864;
  context (\forall* int k; 0 <= k && k < 67108864; Perm({:h_dst_hi[k]:}, write));
  context h_src_low != NULL && \pointer_length(h_src_low) == 67108864;
  context (\forall* int k; 0 <= k && k < 67108864; Perm({:h_src_low[k]:}, 1\2));
  requires (\forall int k; 0 <= k && k < 67108864; {:h_src_low[k]:} == k);
  context h_src_hi != NULL && \pointer_length(h_src_hi) == 67108864;
  context (\forall* int k; 0 <= k && k < 67108864; Perm({:h_src_hi[k]:}, 1\2));
  requires (\forall int k; 0 <= k && k < 67108864; {:h_src_hi[k]:} == k);
@*/
//@ exits \exit_status == 1;
void check_results(/*@ device @*/ /*@unique<1>*/ int *d_dst_low, /*@ device @*/ /*@unique<1>*/ int *d_dst_hi, /*@unique<4>*/ int *h_dst_low, /*@unique<4>*/ int *h_dst_hi, /*@unique<3>*/ int *h_src_low, /*@unique<3>*/ int *h_src_hi)
{
    size_t size;
    size = TOTAL_SIZE;
    checkCudaErrors(cudaMemcpy(h_dst_low, d_dst_low, size, cudaMemcpyDeviceToHost));
    checkCudaErrors(cudaMemcpy(h_dst_hi, d_dst_hi, size, cudaMemcpyDeviceToHost));

    // check results of kernels
    ERR_NE(memcmp(h_dst_low, h_src_low, size), 0);
    ERR_NE(memcmp(h_dst_hi, h_src_hi, size), 0);
}

//@ requires argc >= 1 && argv != NULL && \pointer_length(argv) == argc;
//@ requires (\forall* int i; 0 <= i && i < argc; Perm(argv[i], 1\2));
//@ requires cuda_assume_launch_succeeds();
//@ exits \exit_status == -1 || \exit_status == 0 || \exit_status == 1 || \exit_status == 2;
int main(int argc, char **argv)
{
    cudaDeviceProp device_prop;
    int            dev_id;

    printf("Starting [%s]...\n", argv[0]);

    // set device
    dev_id = findCudaDevice(argc, (const char **)argv);
    checkCudaErrors(cudaGetDeviceProperties(&device_prop, dev_id));

    if ((device_prop.major << 4) + device_prop.minor < 0x35) {
        fprintf(stderr,
                "%s requires Compute Capability of SM 3.5 or higher to "
                "run.\nexiting...\n",
                argv[0]);
        exit(EXIT_WAIVED);
    }

    // get the range of priorities available
    // [ greatest_priority, lowest_priority ]
    int priority_low;
    int priority_hi;
    checkCudaErrors(cudaDeviceGetStreamPriorityRange(&priority_low, &priority_hi));

    printf("CUDA stream priority range: LOW: %d to HIGH: %d\n", priority_low, priority_hi);

    // create streams with highest and lowest available priorities
    cudaStream_t st_low;
    cudaStream_t st_hi;
    checkCudaErrors(cudaStreamCreateWithPriority(&st_low, cudaStreamNonBlocking, priority_low));
    checkCudaErrors(cudaStreamCreateWithPriority(&st_hi, cudaStreamNonBlocking, priority_hi));

    size_t size;
    size = TOTAL_SIZE;

    // initialise host data
    /*@unique<3>*/ int *h_src_low;
    /*@unique<3>*/ int *h_src_hi;
    ERR_EQ(h_src_low = (/*@unique<3>*/ int *)malloc(size), NULL);
    ERR_EQ(h_src_hi = (/*@unique<3>*/ int *)malloc(size), NULL);
    mem_init(h_src_low, size);
    mem_init(h_src_hi, size);

    // initialise device data
    /*@unique<4>*/ int *h_dst_low;
    /*@unique<4>*/ int *h_dst_hi;
    ERR_EQ(h_dst_low = (/*@unique<4>*/ int *)malloc(size), NULL);
    ERR_EQ(h_dst_hi = (/*@unique<4>*/ int *)malloc(size), NULL);
    memset(h_dst_low, 0, size);
    memset(h_dst_hi, 0, size);

    // copy source data -> device
    /*@unique<2>*/ int *d_src_low;
    /*@unique<2>*/ int *d_src_hi;
    checkCudaErrors(cudaMalloc(&d_src_low, size));
    checkCudaErrors(cudaMalloc(&d_src_hi, size));
    checkCudaErrors(cudaMemcpy(d_src_low, h_src_low, size, cudaMemcpyHostToDevice));
    checkCudaErrors(cudaMemcpy(d_src_hi, h_src_hi, size, cudaMemcpyHostToDevice));
    // Added: a copy from pageable memory may return before the data is on the
    // device, and a non-blocking stream does not wait for it
    checkCudaErrors(cudaDeviceSynchronize());

    // allocate memory for memcopy destination
    /*@unique<1>*/ int *d_dst_low;
    /*@unique<1>*/ int *d_dst_hi;
    checkCudaErrors(cudaMalloc(&d_dst_low, size));
    checkCudaErrors(cudaMalloc(&d_dst_hi, size));

    run_kernels(d_dst_low, d_src_low, d_dst_hi, d_src_hi, st_low, st_hi);

    check_results(d_dst_low, d_dst_hi, h_dst_low, h_dst_hi, h_src_low, h_src_hi);

    exit(EXIT_SUCCESS);
}
