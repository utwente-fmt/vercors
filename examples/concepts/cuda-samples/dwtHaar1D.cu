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

//:: cases CudaSamplesDwtHaar1D
//:: tool silicon
//:: verdict Pass
// vercors-only: the first kernel is not complete

/* From NVIDIA/cuda-samples, cpp/5_Domain_Specific/dwtHaar1D, with VerCors annotations: the whole program.
 *
 * The main part: the functions getLevels and runTest, for a signal of 4096 values, which is the length of the signal that comes with the sample. The
 * computation has two steps: 10 levels with 4 blocks of 512 threads, and 2 levels with one block
 * of 2 threads.
 *
 * Changes:
 * - The names of the files are the default ones, not those of the command line. (The sample copies the
 *   name of the result with strcpy into 256 characters, so a longer name overflows this buffer.)
 * - The program stops when the signal does not have 4096 values.
 * - The functions of helper_image.h and helper_string.h, which read, write and compare files, have
 *   contracts but no body.
 * - The kernel is there twice, once for each step, each with its own contract: dwtHaar1D and
 *   dwtHaar1D_last. The body of the first is verified in dwtHaar1D_kernels.cu.
 * - The program stops when malloc fails, which the sample does not check.
 *
 * Verified: memory safety and race freedom. The values are not specified.
 *
 * Not verified, but a mistake in the sample: with dlevels == 1, the kernel does not write
 * approx_final, because that is inside the condition dlevels > 1. So for signals of 2 or 2048
 * values, the first value of the result is wrong. Tests on a GPU confirm this.
 *
 * Use --no-infer-heap-context-into-frame and --no-dead-code-check and --opaque-bitwise-operators, which save time.
 */

#include <cooperative_groups.h>
#include <cuda_runtime.h>
#include <helper_cuda.h>
#include <helper_functions.h>
#include <stdio.h>
#include <stdlib.h>

namespace cg = cooperative_groups;

#define INV_SQRT_2 0.70710678118654752440f;
const unsigned int LOG_NUM_BANKS = 4;
const unsigned int NUM_BANKS     = 16;

/*@
  extract_body
  kernel_dim 1;
  context blockDim.x == 512;
  context_everywhere od != NULL && \pointer_length(od) >= 512 * gridDim.x;
  context Perm({:od[threadIdx.x + 512 * blockIdx.x]:}, write);
@*/
__global__ void initValue(/*@unique<2>*/ float *od, float value)
{
    // Handle to thread block group
    cg::thread_block cta = cg::this_thread_block();
    // position of write into global memory
    unsigned int index = (blockIdx.x * blockDim.x) + threadIdx.x;

    od[index] = value;

    // sync after each decomposition step
    cg::sync(cta);
}

/*@
  extract_body
  kernel_dim 1;
  // The first step on a signal of 1024 * gridDim.x elements
  context blockDim.x == 512;
  context_everywhere bdim == 512 && dlevels == 10 && slength_step_half == 512 * gridDim.x && 1024 * gridDim.x <= 2147483647;
  context_everywhere id != NULL && \pointer_length(id) == 1024 * gridDim.x;
  context_everywhere od != NULL && \pointer_length(od) == 1024 * gridDim.x;
  context_everywhere approx_final != NULL && \pointer_length(approx_final) == 1024 * gridDim.x;
  context \shared_mem_size(shared) == 1088;
  context (\forall* int j; 0 <= j && j < 2; Perm({:id[1024 * blockIdx.x + threadIdx.x + 512 * j]:}, 1\2));
  // The detail coefficients of every level
  context threadIdx.x < 512 ==> Perm({:od[512 * gridDim.x + 512 * blockIdx.x + threadIdx.x]:}, write);
  context threadIdx.x < 256 ==> Perm({:od[256 * gridDim.x + 256 * blockIdx.x + threadIdx.x]:}, write);
  context threadIdx.x < 128 ==> Perm({:od[128 * gridDim.x + 128 * blockIdx.x + threadIdx.x]:}, write);
  context threadIdx.x < 64 ==> Perm({:od[64 * gridDim.x + 64 * blockIdx.x + threadIdx.x]:}, write);
  context threadIdx.x < 32 ==> Perm({:od[32 * gridDim.x + 32 * blockIdx.x + threadIdx.x]:}, write);
  context threadIdx.x < 16 ==> Perm({:od[16 * gridDim.x + 16 * blockIdx.x + threadIdx.x]:}, write);
  context threadIdx.x < 8 ==> Perm({:od[8 * gridDim.x + 8 * blockIdx.x + threadIdx.x]:}, write);
  context threadIdx.x < 4 ==> Perm({:od[4 * gridDim.x + 4 * blockIdx.x + threadIdx.x]:}, write);
  context threadIdx.x < 2 ==> Perm({:od[2 * gridDim.x + 2 * blockIdx.x + threadIdx.x]:}, write);
  context threadIdx.x < 1 ==> Perm({:od[1 * gridDim.x + 1 * blockIdx.x + threadIdx.x]:}, write);
  context threadIdx.x == 0 ==> Perm({:approx_final[blockIdx.x]:}, write);
  requires (\forall* int j; 0 <= j && j < 2; Perm({:shared[threadIdx.x + 512 * j]:}, write));
@*/
__global__ void dwtHaar1D(/*@unique<1>*/ float *id,
                          /*@unique<2>*/ float *od,
                          /*@unique<3>*/ float *approx_final,
                          const unsigned int dlevels,
                          const unsigned int slength_step_half,
                          const int          bdim)
{
    // The body is verified in dwtHaar1D_kernels.cu
    extern __shared__ float shared[];
    //@ assume false;
}

// The last step on a signal of 4096 elements: a copy of dwtHaar1D with its own contract
/*@
  extract_body
  kernel_dim 1;
  context blockDim.x == 2 && gridDim.x == 1;
  context_everywhere bdim == 2 && dlevels == 2 && slength_step_half == 2;
  context_everywhere id != NULL && \pointer_length(id) == 4096;
  context_everywhere od != NULL && \pointer_length(od) == 4096;
  context_everywhere approx_final != NULL && \pointer_length(approx_final) == 4096;
  context \shared_mem_size(shared) == 4;
  context (\forall* int j; 0 <= j && j < 2; Perm({:id[threadIdx.x + 2 * j]:}, 1\2));
  context Perm({:od[2 + threadIdx.x]:}, write);
  context threadIdx.x == 0 ==> Perm(od[1], write);
  context threadIdx.x == 0 ==> Perm(approx_final[0], write);
  requires (\forall* int j; 0 <= j && j < 2; Perm({:shared[threadIdx.x + 2 * j]:}, write));
@*/
__global__ void dwtHaar1D_last(/*@unique<1>*/ float *id,
                               /*@unique<2>*/ float *od,
                               /*@unique<3>*/ float *approx_final,
                               const unsigned int dlevels,
                               const unsigned int slength_step_half,
                               const int          bdim)
{
    // Handle to thread block group
    cg::thread_block cta = cg::this_thread_block();

    // shared memory for part of the signal
    extern __shared__ float shared[];

    // thread runtime environment, 1D parametrization
    const int gdim = gridDim.x;
    // const int bdim = blockDim.x;
    const int bid = blockIdx.x;
    const int tid = threadIdx.x;

    // global thread id (w.r.t. to total data set)
    const int    tid_global = (bid * bdim) + tid;
    unsigned int idata      = (bid * (2 * bdim)) + tid;

    // read data from global memory
    shared[tid]        = id[idata];
    shared[tid + bdim] = id[idata + bdim];
    /*@
      requires (\forall* int j; 0 <= j && j < 2; Perm({:shared[threadIdx.x + 2 * j]:}, write));
      ensures (\forall* int j; 0 <= j && j < 2; Perm({:shared[2 * threadIdx.x + j]:}, write));
    @*/
    cg::sync(cta);
    //@ assert perm(shared[2 * tid + 0]) == write && perm(shared[2 * tid + 1]) == write;

    // this operation has a two way bank conflicts for all threads, this are two
    // additional cycles for each warp -- all alternatives to avoid this bank
    // conflict are more expensive than the one cycle introduced by serialization
    float data0 = shared[2 * tid];
    float data1 = shared[(2 * tid) + 1];
    /*@
      requires (\forall* int j; 0 <= j && j < 2; Perm({:shared[2 * threadIdx.x + j]:}, write));
      ensures Perm({:shared[threadIdx.x]:}, write);
    @*/
    cg::sync(cta);

    // detail coefficient, not further referenced so directly store in
    // global memory
    od[tid_global + slength_step_half] = (data0 - data1) * INV_SQRT_2;

    // offset to avoid bank conflicts
    // see the scan example for a more detailed description
    unsigned int atid = tid + (tid >> LOG_NUM_BANKS);

    // approximation coefficient
    // store in shared memory for further decomposition steps in this global step
    shared[atid] = (data0 + data1) * INV_SQRT_2;

    // all threads have to write approximation coefficient to shared memory before
    // next steps can take place
    /*@
      requires Perm({:shared[threadIdx.x]:}, write);
      ensures threadIdx.x == 0 ==> Perm(shared[0], write) ** Perm(shared[1], write);
    @*/
    cg::sync(cta);

    // early out if possible
    // the compiler removes this part from the source because dlevels is
    // a constant shader input
    // note: syncthreads in bodies of branches can lead to dead-locks unless
    // the condition evaluates the same way for ALL threads of a block, as in
    // this case
    if (dlevels > 1) {
        // offset to second element in shared element which has to be used for the
        // decomposition, effectively 2^(i - 1)
        unsigned int offset_neighbor = 1;
        // number of active threads per decomposition level
        // identical to the offset for the detail coefficients
        unsigned int num_threads = bdim >> 1;

        // index for the first element of the pair to process
        // the representation is still compact (and therefore still tid * 2)
        // because the first step operated on registers and only the result has been
        // written to shared memory
        unsigned int idata0 = tid * 2;

        // offset levels to make the loop more efficient
        /*@
          loop_invariant i == 1 || i == 2;
          loop_invariant i == 1 ==> num_threads == 1 && offset_neighbor == 1 && idata0 == tid * 2;
          loop_invariant tid == 0 ==> Perm(od[1], write);
          loop_invariant tid == 0 ==> Perm(shared[0], write) ** Perm(shared[1], write);
          decreases 2 - i;
        @*/
        for (unsigned int i = 1; i < dlevels; ++i) {
            // Non-coalesced writes occur if the number of active threads becomes
            // less than 16 for a block because the start address for the first
            // block is not always aligned with 64 byte which is necessary for
            // coalesced access. However, the problem only occurs at high levels
            // with only a small number of active threads so that the total number of
            // non-coalesced access is rather small and does not justify the
            // computations which are necessary to avoid these uncoalesced writes
            // (this has been tested and verified)
            if (tid < num_threads) {
                // update stride, with each decomposition level the stride grows by a
                // factor of 2
                unsigned int idata1 = idata0 + offset_neighbor;

                // position of write into global memory
                unsigned int g_wpos = (num_threads * gdim) + (bid * num_threads) + tid;

                // compute wavelet decomposition step

                // offset to avoid bank conflicts
                unsigned int c_idata0 = idata0 + (idata0 >> LOG_NUM_BANKS);
                unsigned int c_idata1 = idata1 + (idata1 >> LOG_NUM_BANKS);

                // detail coefficient, not further modified so directly store
                // in global memory
                od[g_wpos] = (shared[c_idata0] - shared[c_idata1]) * INV_SQRT_2;

                // approximation coefficient
                // note that the representation in shared memory becomes rather sparse
                // (with a lot of holes inbetween) but the storing scheme in global
                // memory guarantees that the common representation (approx, detail_0,
                // detail_1, ...)
                // is achieved
                shared[c_idata0] = (shared[c_idata0] + shared[c_idata1]) * INV_SQRT_2;

                // update storage offset for details
                num_threads = num_threads >> 1; // div 2
                offset_neighbor <<= 1;          // mul 2
                idata0 = idata0 << 1;           // mul 2
            }

            // sync after each decomposition step
            /*@
              requires threadIdx.x == 0 ==> Perm(shared[0], write) ** Perm(shared[1], write);
              ensures threadIdx.x == 0 ==> Perm(shared[0], write) ** Perm(shared[1], write);
            @*/
            cg::sync(cta);
        }

        // write the top most level element for the next decomposition steps
        // which are performed after an interlock synchronization on host side
        if (0 == tid) {
            approx_final[bid] = shared[0];
        }

    } // end early out if possible
}

/*@
  context levels != NULL && \pointer_length(levels) >= 1 ** Perm(*levels, write);
  requires len == 4096;
  ensures \result && *levels == 12;
@*/
bool getLevels(unsigned int len, unsigned int *levels)
{
    bool retval = false;

    // currently signals up to a length of 2^20 supported
    /*@
      loop_invariant 0 <= i && i <= 12 && !retval;
      loop_invariant Perm(*levels, write);
    @*/
    for (unsigned int i = 0; i < 20; ++i) {
        if (len == (1 << i)) {
            *levels = i;
            retval  = true;
            break;
        }
    }

    return retval;
}

// The helpers of the samples (cuda-samples/Common), with contracts

// The path of the file, in new memory, or NULL
/*@
  ensures \result != NULL ==> \pointer_length(\result) >= 1 && \pointer_length(\result) == \pointer_block_length(\result) && \pointer_block_offset(\result) == 0;
  ensures \result != NULL ==> (\forall* int k; 0 <= k && k < \pointer_length(\result); Perm({:\result[k]:}, write));
@*/
char *sdkFindFilePath(const char *filename, const char *executable_path);

// Reads the numbers in the file into new memory
/*@
  requires filename != NULL;
  context data != NULL && \pointer_length(data) >= 1 ** Perm(data[0], write);
  context len != NULL && \pointer_length(len) >= 1 ** Perm(len[0], write);
  requires data[0] == NULL;
  ensures \result ==> data[0] != NULL && \pointer_length(data[0]) == len[0];
  ensures \result ==> \pointer_block_length(data[0]) == len[0] && \pointer_block_offset(data[0]) == 0;
  ensures \result ==> (\forall* int k; 0 <= k && k < len[0]; Perm({:data[0][k]:}, write));
@*/
bool sdkReadFile(const char *filename, /*@unique<4>*/ float **data, unsigned int *len, bool verbose);

/*@
  requires filename != NULL;
  context data != NULL && \pointer_length(data) >= len;
  context (\forall* int k; 0 <= k && k < len; Perm({:data[k]:}, 1\2));
@*/
bool sdkWriteFile(const char *filename, /*@unique<5>*/ float *data, unsigned int len, float epsilon, bool verbose);

/*@
  requires epsilon >= 0;
  context reference != NULL && \pointer_length(reference) >= len;
  context data != NULL && \pointer_length(data) >= len;
  context (\forall* int k; 0 <= k && k < len; Perm({:reference[k]:}, 1\2));
  context (\forall* int k; 0 <= k && k < len; Perm({:data[k]:}, 1\2));
@*/
bool sdkCompareL2fe(/*@unique<4>*/ float *reference, /*@unique<5>*/ float *data, const unsigned int len, const float epsilon);

//@ requires argc >= 1 && argv != NULL && \pointer_length(argv) == argc;
//@ requires (\forall* int i; 0 <= i && i < argc; Perm(argv[i], 1\2));
//@ exits \exit_status == 1;
void runTest(int argc, char **argv)
{
    bool bResult = false; // flag for final validation of the results

    printf("%s Starting...\n\n", argv[0]);

    // use command-line specified CUDA device, otherwise use device with highest
    // Gflops/s
    findCudaDevice(argc, (const char **)argv);

    char *s_fname      = sdkFindFilePath("signal.dat", argv[0]);
    char *r_gold_fname = sdkFindFilePath("regression.gold.dat", argv[0]);
    const char *r_fname = "result.dat";

    // read in signal
    unsigned int slength = 0;
    /*@unique<4>*/ float *signal  = NULL;

    if (s_fname == NULL) {
        fprintf(stderr, "Cannot find the file containing the signal.\n");

        exit(EXIT_FAILURE);
    }

    if (sdkReadFile(s_fname, &signal, &slength, false) == true) {
        printf("Reading signal from \"%s\"\n", s_fname);
    }
    else {
        exit(EXIT_FAILURE);
    }

    // Added: the size for which this is verified
    if (slength != 4096) {
        exit(EXIT_FAILURE);
    }

    // get the number of decompositions necessary to perform a full decomposition
    unsigned int dlevels_complete = 0;

    if (true != getLevels(slength, &dlevels_complete)) {
        // error message
        fprintf(stderr, "Signal length not supported.\n");
        // cleanup and abort
        free(signal);
        exit(EXIT_FAILURE);
    }

    // device in data
    /*@unique<1>*/ float *d_idata = NULL;
    // device out data
    /*@unique<2>*/ float *d_odata = NULL;
    // device approx_final data
    /*@unique<3>*/ float *approx_final = NULL;
    // The very final approximation coefficient has to be written to the output
    // data, all others are reused as input data in the next global step and
    // therefore have to be written to the input data again.
    // The following flag indicates where to copy approx_final data
    //   - 0 is input, 1 is output
    int approx_is_input;

    // allocate device mem
    const unsigned int smem_size = sizeof(float) * slength;
    checkCudaErrors(cudaMalloc((void **)&d_idata, smem_size));
    checkCudaErrors(cudaMalloc((void **)&d_odata, smem_size));
    checkCudaErrors(cudaMalloc((void **)&approx_final, smem_size));
    // copy input data to device
    checkCudaErrors(cudaMemcpy(d_idata, signal, smem_size, cudaMemcpyHostToDevice));

    // total number of threads
    // in the first decomposition step always one thread computes the average and
    // detail signal for one pair of adjacent values
    unsigned int num_threads_total_left = slength / 2;
    // decomposition levels performed in the current / next step
    unsigned int dlevels_step = dlevels_complete;

    // 1D signal so the arrangement of elements is also 1D
    dim3 block_size;
    dim3 grid_size;

    // number of decomposition levels left after one iteration on the device
    unsigned int dlevels_left = dlevels_complete;

    // if less or equal 1k elements, then the data can be processed in one block,
    // this avoids the Wait-For-Idle (WFI) on host side which is necessary if the
    // computation is split across multiple SM's if enough input data
    if (dlevels_complete <= 10) {
        // decomposition can be performed at once
        block_size.x    = num_threads_total_left;
        approx_is_input = 0;
    }
    else {
        // 512 threads per block
        grid_size.x  = (num_threads_total_left / 512);
        block_size.x = 512;

        // 512 threads corresponds to 10 decomposition steps
        dlevels_step = 10;
        dlevels_left -= 10;

        approx_is_input = 1;
    }

    // Initialize d_odata to 0.0f
    initValue<<<grid_size, block_size>>>(d_odata, 0.0f);

    // do until full decomposition is accomplished
    /*@
      loop_invariant Perm(grid_size.x, write) ** Perm(grid_size.y, write) ** Perm(grid_size.z, write);
      loop_invariant Perm(block_size.x, write) ** Perm(block_size.y, write) ** Perm(block_size.z, write);
      loop_invariant (num_threads_total_left == 2048 && grid_size.x == 4 && block_size.x == 512 && dlevels_step == 10 && dlevels_left == 2 && approx_is_input == 1) || (num_threads_total_left == 2 && grid_size.x == 1 && block_size.x == 2 && dlevels_step == 2 && dlevels_left == -8 && approx_is_input == 0) || num_threads_total_left == 0;
      loop_invariant grid_size.y == 1 && grid_size.z == 1 && block_size.y == 1 && block_size.z == 1;
      loop_invariant (\forall* int k; 0 <= k && k < 4096; Perm({:d_idata[k]:}, write));
      loop_invariant (\forall* int k; 0 <= k && k < 4096; Perm({:d_odata[k]:}, write));
      loop_invariant (\forall* int k; 0 <= k && k < 4096; Perm({:approx_final[k]:}, write));
    @*/
    while (0 != num_threads_total_left) {
        // double the number of threads as bytes
        unsigned int mem_shared = (2 * block_size.x) * sizeof(float);
        // extra memory requirements to avoid bank conflicts
        mem_shared += ((2 * block_size.x) / NUM_BANKS) * sizeof(float);

        // run kernel
        if (block_size.x == 512) {
            dwtHaar1D<<<grid_size, block_size, mem_shared>>>(
                d_idata, d_odata, approx_final, dlevels_step, num_threads_total_left, block_size.x);
        }
        else {
            dwtHaar1D_last<<<grid_size, block_size, mem_shared>>>(
                d_idata, d_odata, approx_final, dlevels_step, num_threads_total_left, block_size.x);
        }

        // Copy approx_final to appropriate location
        if (approx_is_input) {
            checkCudaErrors(cudaMemcpy(d_idata, approx_final, grid_size.x * 4, cudaMemcpyDeviceToDevice));
        }
        else {
            checkCudaErrors(cudaMemcpy(d_odata, approx_final, grid_size.x * 4, cudaMemcpyDeviceToDevice));
        }

        // update level variables
        if (dlevels_left < 10) {
            // approx_final = d_odata;
            approx_is_input = 0;
        }

        // more global steps necessary
        dlevels_step = (dlevels_left > 10) ? dlevels_left - 10 : dlevels_left;
        dlevels_left -= 10;

        // after each step only half the threads are used any longer
        // therefore after 10 steps 2^10 less threads
        num_threads_total_left = num_threads_total_left >> 10;

        // update block and grid size
        grid_size.x = (num_threads_total_left / 512) + (0 != (num_threads_total_left % 512)) ? 1 : 0;

        if (grid_size.x <= 1) {
            block_size.x = num_threads_total_left;
        }
    }

    // get the result back from the server
    // allocate mem for the result
    /*@unique<5>*/ float *odata = (/*@unique<5>*/ float *)malloc(smem_size);
    // Added: the sample does not check this
    if (odata == NULL) {
        exit(EXIT_FAILURE);
    }
    checkCudaErrors(cudaMemcpy(odata, d_odata, smem_size, cudaMemcpyDeviceToHost));

    // post processing
    // write file for regression test
    if (sdkWriteFile(r_fname, odata, slength, 0.001f, false) == true) {
        printf("Writing result to \"%s\"\n", r_fname);
    }
    else {
        exit(EXIT_FAILURE);
    }

    // load the reference solution
    unsigned int len_reference = 0;
    /*@unique<4>*/ float *reference     = NULL;

    if (r_gold_fname == NULL) {
        fprintf(stderr, "Cannot read the file containing the reference result of the wavelet decomposition.\n");

        exit(EXIT_FAILURE);
    }

    if (sdkReadFile(r_gold_fname, &reference, &len_reference, false) == true) {
        printf("Reading reference result from \"%s\"\n", r_gold_fname);
    }
    else {
        exit(EXIT_FAILURE);
    }

    // The sample has assert(slength == len_reference)
    if (slength != len_reference) {
        exit(EXIT_FAILURE);
    }

    // compare the computed solution and the reference
    bResult = (bool)sdkCompareL2fe(reference, odata, slength, 0.001f);
    free(reference);

    // free allocated host and device memory
    checkCudaErrors(cudaFree(d_odata));
    checkCudaErrors(cudaFree(d_idata));
    checkCudaErrors(cudaFree(approx_final));

    free(signal);
    free(odata);
    free(s_fname);
    free(r_gold_fname);

    if (bResult) {
        printf("Test success!\n");
    }
    else {
        printf("Test failure!\n");
    }
}

//@ requires argc >= 1 && argv != NULL && \pointer_length(argv) == argc;
//@ requires (\forall* int i; 0 <= i && i < argc; Perm(argv[i], 1\2));
//@ exits \exit_status == 1;
int main(int argc, char **argv)
{
    // run test
    runTest(argc, argv);
}
