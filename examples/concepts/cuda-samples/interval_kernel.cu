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

//:: cases CudaSamplesIntervalKernel
//:: tool silicon
//:: verdict Pass
// vercors-only: the functions on intervals have no body

/* From NVIDIA/cuda-samples, cpp/2_Concepts_and_Techniques/interval/cuda_interval.h, with VerCors
 * annotations. The kernel with the implementation that the sample uses by default
 * (newton_interval_naive). The host is in interval.cu.
 *
 * Changes:
 * - VerCors does not support class templates and operators. So interval_gpu is a struct of two
 *   doubles, the operators on it are functions, and the members of the two stacks are in the code.
 * - The kernel gets the two bounds of the first interval as separate parameters.
 * - The functions on intervals (cuda_interval_lib.h) have a contract, that says that they do not
 *   change other memory, but not what they compute. They have no body here.
 * - The sample does not check whether a stack is full before it adds an interval. That there is
 *   space depends on how the search for roots goes, which VerCors cannot know. So the search stops
 *   here when a stack is full.
 *
 * Verified: memory safety and race freedom, for the sizes of the sample.
 */

#include <cuda_runtime.h>

int const BLOCK_SIZE   = 64;
int const GRID_SIZE    = 1024;

#define THREADS      65536
#define DEPTH_RESULT 128
#define DEPTH_WORK   128

struct interval_gpu
{
    double low;
    double up;
};

//@ ensures Perm(\result.low, write) ** Perm(\result.up, write);
//@ ensures \result.low == l && \result.up == u;
__device__ interval_gpu make_interval(double l, double u);
//@ ensures Perm(\result.low, write) ** Perm(\result.up, write);
__device__ interval_gpu empty_interval();
//@ context Perm(x.low, write) ** Perm(x.up, write);
__device__ bool empty(interval_gpu x);
//@ context Perm(x.low, write) ** Perm(x.up, write);
__device__ double median(interval_gpu x);
/*@
  context Perm(x.low, write) ** Perm(x.up, write);
  ensures Perm(\result.low, write) ** Perm(\result.up, write);
@*/
__device__ interval_gpu f(interval_gpu x, int thread_id);
/*@
  context Perm(x.low, write) ** Perm(x.up, write);
  ensures Perm(\result.low, write) ** Perm(\result.up, write);
@*/
__device__ interval_gpu fd(interval_gpu x, int thread_id);
/*@
  context Perm(x.low, write) ** Perm(x.up, write);
  context Perm(y.low, write) ** Perm(y.up, write);
  ensures Perm(\result.low, write) ** Perm(\result.up, write);
@*/
__device__ interval_gpu subtract(interval_gpu x, interval_gpu y);
/*@
  context Perm(x.low, write) ** Perm(x.up, write);
  context Perm(y.low, write) ** Perm(y.up, write);
  ensures Perm(\result.low, write) ** Perm(\result.up, write);
@*/
__device__ interval_gpu intersect(interval_gpu x, interval_gpu y);
// Whether the second part exists
/*@
  context Perm(x.low, write) ** Perm(x.up, write);
  context Perm(y.low, write) ** Perm(y.up, write);
@*/
__device__ bool division_has_part2(interval_gpu x, interval_gpu y);
/*@
  context Perm(x.low, write) ** Perm(x.up, write);
  context Perm(y.low, write) ** Perm(y.up, write);
  ensures Perm(\result.low, write) ** Perm(\result.up, write);
@*/
__device__ interval_gpu division_part1(interval_gpu x, interval_gpu y);
/*@
  context Perm(x.low, write) ** Perm(x.up, write);
  context Perm(y.low, write) ** Perm(y.up, write);
  ensures Perm(\result.low, write) ** Perm(\result.up, write);
@*/
__device__ interval_gpu division_part2(interval_gpu x, interval_gpu y);
// Is this interval small enough to stop iterating?
/*@
  context Perm(x.low, write) ** Perm(x.up, write);
@*/
__device__ bool is_minimal(interval_gpu x, int thread_id);
// In some cases, Newton iterations converge slowly.
// Bisecting the interval accelerates convergence.
/*@
  context Perm(x.low, write) ** Perm(x.up, write);
  context Perm(x1.low, write) ** Perm(x1.up, write);
  context Perm(x2.low, write) ** Perm(x2.up, write);
@*/
__device__ bool should_bisect(interval_gpu x, interval_gpu x1, interval_gpu x2, double alpha);

/*@
  extract_body
  kernel_dim 1;
  context blockDim.x == 64 && gridDim.x == 1024;
  context_everywhere buffer != NULL && \pointer_length(buffer) == 8388608;
  context_everywhere nresults != NULL && \pointer_length(nresults) == 65536;
  // The stack with the results of each thread, interleaved in global memory
  context (\forall* int k; 0 <= k && k < 128; Perm({:buffer[\gtid + 65536 * k].low:}, write) ** Perm({:buffer[\gtid + 65536 * k].up:}, write));
  context Perm({:nresults[\gtid]:}, write);
  ensures {:nresults[\gtid]:} >= 0;
  ensures {:nresults[\gtid]:} <= 128;
@*/
__global__ void test_interval_newton(/*@unique<1>*/ interval_gpu *buffer, /*@unique<2>*/ int *nresults, double low, double up)
{
    int thread_id = blockIdx.x * blockDim.x + threadIdx.x;

    // Intervals to return
    int free_index = thread_id;
    //@ ghost int results = 0;

    double const alpha = .99; // Threshold before switching to bisection

    // Intervals to be processed. Stack in local memory. Managed independently for each thread.
    interval_gpu work[DEPTH_WORK];
    int tos = -1;

    // We start with the whole domain
    work[++tos] = make_interval(low, up);

    /*@
      loop_invariant -1 <= tos && tos < 128;
      loop_invariant 0 <= results && results <= 128 && free_index == thread_id + 65536 * results;
      loop_invariant (\forall* int k; 0 <= k && k < 128; Perm({:buffer[thread_id + 65536 * k].low:}, write) ** Perm({:buffer[thread_id + 65536 * k].up:}, write));
      loop_invariant (\forall* int k; 0 <= k && k < 128; Perm({:work[k].low:}, write) ** Perm({:work[k].up:}, write));
    @*/
    while (tos != -1 && free_index < DEPTH_RESULT * THREADS) {
        interval_gpu ix = work[tos--];

        if (is_minimal(ix, thread_id)) {
            buffer[free_index] = ix;
            free_index += THREADS;
            //@ ghost results = results + 1;
        }
        else {
            // Compute (x - F({x})/F'(ix)) inter ix
            // -> may yield 0, 1 or 2 intervals
            double x  = median(ix);
            interval_gpu iq = f(make_interval(x, x), thread_id);
            interval_gpu id = fd(ix, thread_id);

            bool has_part2 = division_has_part2(iq, id);
            interval_gpu part1 = division_part1(iq, id);
            interval_gpu part2 = empty_interval();
            part1 = intersect(subtract(make_interval(x, x), part1), ix);

            if (has_part2) {
                part2 = division_part2(iq, id);
                part2 = intersect(subtract(make_interval(x, x), part2), ix);
            }

            if (should_bisect(ix, part1, part2, alpha)) {
                // Not so good improvement
                // Switch to bisection method for this step
                part1     = make_interval(ix.low, x);
                part2     = make_interval(x, ix.up);
                has_part2 = true;
            }

            if (!empty(part1)) {
                work[++tos] = part1;
            }

            if (has_part2 && !empty(part2)) {
                if (tos == DEPTH_WORK - 1)
                    break;
                work[++tos] = part2;
            }
        }
    }

    //@ assert free_index / 65536 == results;
    nresults[thread_id] = free_index / THREADS;
}
