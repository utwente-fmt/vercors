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

//:: cases CudaSamplesEigenvaluesHost
//:: tool silicon
//:: verdict Pass
// vercors-only: the kernel has no body

/* From NVIDIA/cuda-samples, cpp/2_Concepts_and_Techniques/eigenvalues, with VerCors annotations:
 * main.cu, bisect_small.cu and gerschgorin.cpp. The host program for small matrices, here 512 x 512.
 *
 * Changes:
 * - The kernel bisectKernel has a contract but no body: it is NOT verified. (All its threads write
 *   the same value to one flag in shared memory without an atomic, which is a data race for VerCors.)
 *   The contract gives each result a position below the size of the matrix, which the host needs.
 * - The larger matrices, with other kernels, are left out, and so are the command line options and
 *   the default matrix from a file: the matrix is random, as when the user gives a size.
 * - computeGerschgorin, which computes with floats, and writeTridiagSymMatlab, which writes a file,
 *   have a contract but no body.
 * - The structs with pointers are separate variables, and the memory for the results is allocated in
 *   runTest. The array eigenvalues of the struct is left out, since it is never used.
 * - Added: checks that malloc succeeds.
 *
 * Assumed: launches succeed. The sample only checks this after its loop, and VerCors rejects that.
 *
 * Verified: memory safety and race freedom of the host.
 */

#include <cuda_runtime.h>
#include <helper_cuda.h>
#include <helper_functions.h>
#include <helper_timer.h>
#include <math.h>
#include <stdio.h>
#include <stdlib.h>

#define MAX_THREADS_BLOCK_SMALL_MATRIX 512

/*@
  kernel_dim 1;
  context gridDim.x == 1 && blockDim.x == 512;
  requires n == 512;
  context g_d != NULL && \pointer_length(g_d) == 512;
  context (\forall* int k; 0 <= k && k < 512; Perm({:g_d[k]:}, 1\512));
  // g_s points to the second element of its memory, and the kernel also reads *(g_s - 1)
  context g_s != NULL && \pointer_block_offset(g_s) == 1 && \pointer_block_length(g_s) == 512;
  context (\forall* int k; -1 <= k && k < 511; Perm({:g_s[k]:}, 1\512));
  context g_left != NULL && \pointer_length(g_left) == 512;
  context Perm({:g_left[\gtid]:}, write);
  context g_right != NULL && \pointer_length(g_right) == 512;
  context Perm({:g_right[\gtid]:}, write);
  context g_left_count != NULL && \pointer_length(g_left_count) == 512;
  context Perm({:g_left_count[\gtid]:}, write);
  context g_right_count != NULL && \pointer_length(g_right_count) == 512;
  context Perm({:g_right_count[\gtid]:}, write);
  // Not proved: the position of the eigenvalue
  ensures 0 <= {:g_left_count[\gtid]:};
  ensures {:g_left_count[\gtid]:} < 512;
@*/
__global__ void bisectKernel(/*@unique<1>*/ float *g_d,
                             /*@unique<2>*/ float *g_s,
                             const unsigned int n,
                             /*@unique<3>*/ float *g_left,
                             /*@unique<4>*/ float *g_right,
                             /*@unique<5>*/ unsigned int *g_left_count,
                             /*@unique<6>*/ unsigned int *g_right_count,
                             const float        lg,
                             const float        ug,
                             const unsigned int lg_eig_count,
                             const unsigned int ug_eig_count,
                             float              epsilon);

// From gerschgorin.cpp
/*@
  requires n == 512;
  context d != NULL && \pointer_length(d) == 512;
  context (\forall* int k; 0 <= k && k < 512; Perm({:d[k]:}, 1\2));
  context s != NULL && \pointer_length(s) == 511;
  context (\forall* int k; 0 <= k && k < 511; Perm({:s[k]:}, 1\2));
  context Perm(lg, write) ** Perm(ug, write);
@*/
void computeGerschgorin(/*@unique<10>*/ float *d, /*@unique<11>*/ float *s, unsigned int n, float &lg, float &ug);

// From matlab.cpp
/*@
  requires n == 512;
  context d != NULL && \pointer_length(d) == 512;
  context (\forall* int k; 0 <= k && k < 512; Perm({:d[k]:}, 1\2));
  context s != NULL && \pointer_length(s) == 511;
  context (\forall* int k; 0 <= k && k < 511; Perm({:s[k]:}, 1\2));
  context eigenvals != NULL && \pointer_length(eigenvals) == 512;
  context (\forall* int k; 0 <= k && k < 512; Perm({:eigenvals[k]:}, 1\2));
@*/
void writeTridiagSymMatlab(/*@unique<10>*/ float *d, /*@unique<11>*/ float *s, /*@unique<14>*/ float *eigenvals, const unsigned int n);

/*@
  requires mat_size == 512;
  context a != NULL && \pointer_length(a) == 512;
  context (\forall* int k; 0 <= k && k < 512; Perm({:a[k]:}, write));
  context b != NULL && \pointer_length(b) == 512;
  context (\forall* int k; 0 <= k && k < 512; Perm({:b[k]:}, write));
@*/
void initInputData(/*@unique<10>*/ float *a, /*@unique<11>*/ float *b, const unsigned int mat_size)
{
    // initialize diagonal and superdiagonal entries with random values
    srand(278217421);

    /*@
      loop_invariant 0 <= i && i <= 512;
      loop_invariant a != NULL && \pointer_length(a) == 512;
      loop_invariant (\forall* int k; 0 <= k && k < 512; Perm({:a[k]:}, write));
      loop_invariant b != NULL && \pointer_length(b) == 512;
      loop_invariant (\forall* int k; 0 <= k && k < 512; Perm({:b[k]:}, write));
    @*/
    for (unsigned int i = 0; i < mat_size; ++i) {
        a[i] = (float)(2.0 * (((double)rand() / (double)RAND_MAX) - 0.5));
        b[i] = (float)(2.0 * (((double)rand() / (double)RAND_MAX) - 0.5));
    }

    // the first element of s is used as padding on the device (thus the
    // whole vector is copied to the device but the kernels are launched
    // with (s+1) as start address
    b[0] = 0.0f;
}

/*@
  requires mat_size == 512 && iterations > 0;
  requires cuda_assume_launch_succeeds();
  context g_a != NULL && \pointer_length(g_a) == 512;
  context (\forall* int k; 0 <= k && k < 512; Perm({:g_a[k]:}, write));
  context g_b != NULL && \pointer_length(g_b) == 512;
  context (\forall* int k; 0 <= k && k < 512; Perm({:g_b[k]:}, write));
  context \pointer_block_offset(g_b) == 0;
  context g_left != NULL && \pointer_length(g_left) == 512;
  context (\forall* int k; 0 <= k && k < 512; Perm({:g_left[k]:}, write));
  context g_right != NULL && \pointer_length(g_right) == 512;
  context (\forall* int k; 0 <= k && k < 512; Perm({:g_right[k]:}, write));
  context g_left_count != NULL && \pointer_length(g_left_count) == 512;
  context (\forall* int k; 0 <= k && k < 512; Perm({:g_left_count[k]:}, write));
  context g_right_count != NULL && \pointer_length(g_right_count) == 512;
  context (\forall* int k; 0 <= k && k < 512; Perm({:g_right_count[k]:}, write));
  ensures (\forall int k; 0 <= k && k < 512; 0 <= {:g_left_count[k]:});
  ensures (\forall int k; 0 <= k && k < 512; {:g_left_count[k]:} < 512);
@*/
//@ exits \exit_status == 1;
void computeEigenvaluesSmallMatrix(/*@ device @*/ /*@unique<1>*/ float *g_a, /*@ device @*/ /*@unique<2>*/ float *g_b, /*@ device @*/ /*@unique<3>*/ float *g_left, /*@ device @*/ /*@unique<4>*/ float *g_right, /*@ device @*/ /*@unique<5>*/ unsigned int *g_left_count, /*@ device @*/ /*@unique<6>*/ unsigned int *g_right_count,
                                   const unsigned int mat_size,
                                   const float        lg,
                                   const float        ug,
                                   const float        precision,
                                   const unsigned int iterations)
{
    StopWatchInterface *timer = NULL;
    sdkCreateTimer(&timer);
    sdkStartTimer(&timer);

    /*@
      loop_invariant 0 <= i;
      loop_invariant g_a != NULL && \pointer_length(g_a) == 512;
      loop_invariant (\forall* int k; 0 <= k && k < 512; Perm({:g_a[k]:}, write));
      loop_invariant g_b != NULL && \pointer_length(g_b) == 512;
      loop_invariant (\forall* int k; 0 <= k && k < 512; Perm({:g_b[k]:}, write));
      loop_invariant g_left != NULL && \pointer_length(g_left) == 512;
      loop_invariant (\forall* int k; 0 <= k && k < 512; Perm({:g_left[k]:}, write));
      loop_invariant g_right != NULL && \pointer_length(g_right) == 512;
      loop_invariant (\forall* int k; 0 <= k && k < 512; Perm({:g_right[k]:}, write));
      loop_invariant g_left_count != NULL && \pointer_length(g_left_count) == 512;
      loop_invariant (\forall* int k; 0 <= k && k < 512; Perm({:g_left_count[k]:}, write));
      loop_invariant g_right_count != NULL && \pointer_length(g_right_count) == 512;
      loop_invariant (\forall* int k; 0 <= k && k < 512; Perm({:g_right_count[k]:}, write));
      loop_invariant i > 0 ==> (\forall int k; 0 <= k && k < 512; 0 <= {:g_left_count[k]:});
      loop_invariant i > 0 ==> (\forall int k; 0 <= k && k < 512; {:g_left_count[k]:} < 512);
    @*/
    for (unsigned int i = 0; i < iterations; ++i) {
        bisectKernel<<<1, MAX_THREADS_BLOCK_SMALL_MATRIX>>>(g_a, g_b + 1, mat_size, g_left, g_right, g_left_count, g_right_count, lg, ug, 0, mat_size, precision);
    }

    checkCudaErrors(cudaDeviceSynchronize());
    sdkStopTimer(&timer);
    getLastCudaError("Kernel launch failed");
    printf("Average time: %f ms (%i iterations)\n", sdkGetTimerValue(&timer) / (float)iterations, iterations);

    sdkDeleteTimer(&timer);
}

/*@
  requires mat_size == 512;
  context g_left != NULL && \pointer_length(g_left) == 512;
  context (\forall* int k; 0 <= k && k < 512; Perm({:g_left[k]:}, write));
  context g_right != NULL && \pointer_length(g_right) == 512;
  context (\forall* int k; 0 <= k && k < 512; Perm({:g_right[k]:}, write));
  context g_left_count != NULL && \pointer_length(g_left_count) == 512;
  context (\forall* int k; 0 <= k && k < 512; Perm({:g_left_count[k]:}, write));
  context g_right_count != NULL && \pointer_length(g_right_count) == 512;
  context (\forall* int k; 0 <= k && k < 512; Perm({:g_right_count[k]:}, write));
@*/
//@ exits \exit_status == 1;
void initResultSmallMatrix(/*@ device @*/ /*@unique<3>*/ float *g_left, /*@ device @*/ /*@unique<4>*/ float *g_right, /*@ device @*/ /*@unique<5>*/ unsigned int *g_left_count, /*@ device @*/ /*@unique<6>*/ unsigned int *g_right_count, const unsigned int mat_size)
{
    unsigned int mat_size_f  = sizeof(float) * mat_size;
    unsigned int mat_size_ui = sizeof(unsigned int) * mat_size;

    // helper variables
    /*@unique<15>*/ float *zero_f = (/*@unique<15>*/ float *)malloc(mat_size_f);
    /*@unique<16>*/ unsigned int *zero_ui = (/*@unique<16>*/ unsigned int *)malloc(mat_size_ui);
    // Added: the sample does not check this
    if (zero_f == NULL) {
        exit(EXIT_FAILURE);
    }
    if (zero_ui == NULL) {
        exit(EXIT_FAILURE);
    }

    /*@
      loop_invariant 0 <= i && i <= 512;
      loop_invariant zero_f != NULL && \pointer_length(zero_f) == 512;
      loop_invariant (\forall* int k; 0 <= k && k < 512; Perm({:zero_f[k]:}, write));
      loop_invariant zero_ui != NULL && \pointer_length(zero_ui) == 512;
      loop_invariant (\forall* int k; 0 <= k && k < 512; Perm({:zero_ui[k]:}, write));
    @*/
    for (unsigned int i = 0; i < mat_size; ++i) {
        zero_f[i]  = 0.0f;
        zero_ui[i] = 0;
    }

    // initialize result memory
    checkCudaErrors(cudaMemcpy(g_left, zero_f, mat_size_f, cudaMemcpyHostToDevice));
    checkCudaErrors(cudaMemcpy(g_right, zero_f, mat_size_f, cudaMemcpyHostToDevice));
    checkCudaErrors(cudaMemcpy(g_right_count, zero_ui, mat_size_ui, cudaMemcpyHostToDevice));
    checkCudaErrors(cudaMemcpy(g_left_count, zero_ui, mat_size_ui, cudaMemcpyHostToDevice));

    free(zero_f);
    free(zero_ui);
}

/*@
  requires mat_size == 512;
  context a != NULL && \pointer_length(a) == 512;
  context (\forall* int k; 0 <= k && k < 512; Perm({:a[k]:}, write));
  context b != NULL && \pointer_length(b) == 512;
  context (\forall* int k; 0 <= k && k < 512; Perm({:b[k]:}, write));
  context g_left != NULL && \pointer_length(g_left) == 512;
  context (\forall* int k; 0 <= k && k < 512; Perm({:g_left[k]:}, write));
  context g_left_count != NULL && \pointer_length(g_left_count) == 512;
  context (\forall* int k; 0 <= k && k < 512; Perm({:g_left_count[k]:}, write));
  requires (\forall int k; 0 <= k && k < 512; 0 <= {:g_left_count[k]:});
  requires (\forall int k; 0 <= k && k < 512; {:g_left_count[k]:} < 512);
@*/
//@ exits \exit_status == 1;
void processResultSmallMatrix(/*@unique<10>*/ float *a, /*@unique<11>*/ float *b, /*@ device @*/ /*@unique<3>*/ float *g_left, /*@ device @*/ /*@unique<5>*/ unsigned int *g_left_count, const unsigned int mat_size)
{
    const unsigned int mat_size_f  = sizeof(float) * mat_size;
    const unsigned int mat_size_ui = sizeof(unsigned int) * mat_size;

    // copy data back to host
    /*@unique<12>*/ float *left = (/*@unique<12>*/ float *)malloc(mat_size_f);
    /*@unique<13>*/ unsigned int *left_count = (/*@unique<13>*/ unsigned int *)malloc(mat_size_ui);
    // Added: the sample does not check this
    if (left == NULL) {
        exit(EXIT_FAILURE);
    }
    if (left_count == NULL) {
        exit(EXIT_FAILURE);
    }

    checkCudaErrors(cudaMemcpy(left, g_left, mat_size_f, cudaMemcpyDeviceToHost));
    checkCudaErrors(cudaMemcpy(left_count, g_left_count, mat_size_ui, cudaMemcpyDeviceToHost));

    /*@unique<14>*/ float *eigenvalues = (/*@unique<14>*/ float *)malloc(mat_size_f);
    // Added: the sample does not check this
    if (eigenvalues == NULL) {
        exit(EXIT_FAILURE);
    }

    /*@
      loop_invariant 0 <= i && i <= 512;
      loop_invariant left != NULL && \pointer_length(left) == 512;
      loop_invariant (\forall* int k; 0 <= k && k < 512; Perm({:left[k]:}, write));
      loop_invariant left_count != NULL && \pointer_length(left_count) == 512;
      loop_invariant (\forall* int k; 0 <= k && k < 512; Perm({:left_count[k]:}, write));
      loop_invariant eigenvalues != NULL && \pointer_length(eigenvalues) == 512;
      loop_invariant (\forall* int k; 0 <= k && k < 512; Perm({:eigenvalues[k]:}, write));
      loop_invariant (\forall int k; 0 <= k && k < 512; 0 <= {:left_count[k]:});
      loop_invariant (\forall int k; 0 <= k && k < 512; {:left_count[k]:} < 512);
    @*/
    for (unsigned int i = 0; i < mat_size; ++i) {
        eigenvalues[left_count[i]] = left[i];
    }

    // save result in matlab format
    writeTridiagSymMatlab(a, b + 1, eigenvalues, mat_size);

    free(left);
    free(left_count);
    free(eigenvalues);
}

//@ requires cuda_assume_launch_succeeds();
//@ exits \exit_status == 1;
void runTest()
{
    unsigned int mat_size = 512;
    // desired precision of eigenvalues
    float        precision    = 0.00001f;
    unsigned int iters_timing = 100;

    // set up input
    /*@unique<10>*/ float *a = (/*@unique<10>*/ float *)malloc(sizeof(float) * mat_size);
    /*@unique<11>*/ float *b = (/*@unique<11>*/ float *)malloc(sizeof(float) * mat_size);
    // Added: the sample does not check this
    if (a == NULL) {
        exit(EXIT_FAILURE);
    }
    if (b == NULL) {
        exit(EXIT_FAILURE);
    }

    initInputData(a, b, mat_size);

    // allocate device memory for input
    /*@unique<1>*/ float *g_a;
    /*@unique<2>*/ float *g_b_raw;
    checkCudaErrors(cudaMalloc((void **)&g_a, sizeof(float) * mat_size));
    checkCudaErrors(cudaMalloc((void **)&g_b_raw, sizeof(float) * mat_size));

    // copy data to device
    checkCudaErrors(cudaMemcpy(g_a, a, sizeof(float) * mat_size, cudaMemcpyHostToDevice));
    checkCudaErrors(cudaMemcpy(g_b_raw, b, sizeof(float) * mat_size, cudaMemcpyHostToDevice));

    // compute Gerschgorin interval
    float lg = 0.0f;
    float ug = 0.0f;
    computeGerschgorin(a, b + 1, mat_size, lg, ug);
    printf("Gerschgorin interval: %f / %f\n", lg, ug);

    // initialize memory for result
    /*@unique<3>*/ float *g_left;
    /*@unique<4>*/ float *g_right;
    /*@unique<5>*/ unsigned int *g_left_count;
    /*@unique<6>*/ unsigned int *g_right_count;
    checkCudaErrors(cudaMalloc((void **)&g_left, sizeof(float) * mat_size));
    checkCudaErrors(cudaMalloc((void **)&g_right, sizeof(float) * mat_size));
    checkCudaErrors(cudaMalloc((void **)&g_left_count, sizeof(unsigned int) * mat_size));
    checkCudaErrors(cudaMalloc((void **)&g_right_count, sizeof(unsigned int) * mat_size));
    initResultSmallMatrix(g_left, g_right, g_left_count, g_right_count, mat_size);

    // run the kernel
    computeEigenvaluesSmallMatrix(g_a, g_b_raw, g_left, g_right, g_left_count, g_right_count, mat_size, lg, ug, precision, iters_timing);

    // get the result from the device and do some sanity checks,
    // save the result
    processResultSmallMatrix(a, b, g_left, g_left_count, mat_size);

    // clean up
    checkCudaErrors(cudaFree(g_left));
    checkCudaErrors(cudaFree(g_right));
    checkCudaErrors(cudaFree(g_left_count));
    checkCudaErrors(cudaFree(g_right_count));

    free(a);
    free(b);
    checkCudaErrors(cudaFree(g_a));
    checkCudaErrors(cudaFree(g_b_raw));
}
