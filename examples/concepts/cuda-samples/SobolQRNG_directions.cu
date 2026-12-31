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

/*
 * Portions Copyright (c) 2009 Mike Giles, Oxford University.  All rights
 * reserved.
 * Portions Copyright (c) 2008 Frances Y. Kuo and Stephen Joe.  All rights
 * reserved.
 *
 * Sobol Quasi-random Number Generator example
 *
 * Based on CUDA code submitted by Mike Giles, Oxford University, United Kingdom
 * http://people.maths.ox.ac.uk/~gilesm/
 *
 * and C code developed by Stephen Joe, University of Waikato, New Zealand
 * and Frances Kuo, University of New South Wales, Australia
 * http://web.maths.unsw.edu.au/~fkuo/sobol/
 *
 * For theoretical background see:
 *
 * P. Bratley and B.L. Fox.
 * Implementing Sobol's quasirandom sequence generator
 * http://portal.acm.org/citation.cfm?id=42288
 * ACM Trans. on Math. Software, 14(1):88-100, 1988
 *
 * S. Joe and F. Kuo.
 * Remark on algorithm 659: implementing Sobol's quasirandom sequence generator.
 * http://portal.acm.org/citation.cfm?id=641879
 * ACM Trans. on Math. Software, 29(1):49-57, 2003
 *
 */

//:: cases CudaSamplesSobolQRNGDirections
//:: tool silicon
//:: verdict Pass

/* From NVIDIA/cuda-samples, cpp/5_Domain_Specific/SobolQRNG/sobol_gold.cpp and sobol_primitives.h, with
 * VerCors annotations: the function that computes the direction numbers. SobolQRNG.cu uses its contract.
 *
 * Changes:
 * - The table sobol_primitives is a parameter instead of a global constant with 10200 entries. The
 *   contract has what the function needs from the table: a degree from 1 to 17, and numbers of 32 bits.
 *   The table of the sample has this for all its entries, except the first, which is not used.
 * - 1U << (31 - i) instead of 1 << (31 - i), because VerCors does not model the conversion of a negative
 *   int to unsigned.
 * - The pointer v is computed from the index of the dimension, because VerCors does not allow a
 *   pointer to the end of an array.
 *
 * Verified: memory safety, for the default of 100 dimensions, and that the numbers have 32 bits.
 *
 * Use --opaque-bitwise-operators, --no-infer-heap-context-into-frame and --no-dead-code-check.
 */

#include <cuda_runtime.h>

#define max_m 17
#define n_directions 32

// Each primitive is stored as a struct where
//  dimension is the dimension number of the polynomial (unused)
//  degree is the degree of the polynomial
//  a is a binary word representing the coefficients
//  m is the array of m values
struct primitive
{
    unsigned int dimension;
    unsigned int degree;
    unsigned int a;
    unsigned int m[max_m];
};

// Create the direction numbers, based on the primitive polynomials.
/*@
  context n_dimensions == 100 && directions != NULL && \pointer_length(directions) == 3200;
  context sobol_primitives != NULL && \pointer_length(sobol_primitives) == 100;
  context (\forall* int e; 0 <= e && e < 100; Perm({:sobol_primitives[e].degree:}, 1\2) ** Perm({:sobol_primitives[e].a:}, 1\2));
  context (\forall int e; 1 <= e && e < 100; 1 <= {:sobol_primitives[e].degree:} && sobol_primitives[e].degree <= 17);
  context (\forall int e; 1 <= e && e < 100; 0 <= {:sobol_primitives[e].a:} && sobol_primitives[e].a < 4294967296);
  context (\forall* int e; 0 <= e && e < 100; Perm({:sobol_primitives[e].m:}, 1\2));
  context (\forall int e; 0 <= e && e < 100; {:sobol_primitives[e].m:} != NULL && \pointer_length(sobol_primitives[e].m) == 17 && \pointer_block_offset(sobol_primitives[e].m) == 0);
  // The arrays in two structs do not overlap
  context (\forall int e, int f; 0 <= e && e < 100 && 0 <= f && f < 100 && e != f; \pointer_block({:sobol_primitives[e].m:}) != \pointer_block({:sobol_primitives[f].m:}));
  context (\forall* int e, int k; 0 <= e && e < 100 && 0 <= k && k < 17; Perm({:sobol_primitives[e].m[k]:}, 1\2));
  context (\forall int e, int k; 1 <= e && e < 100 && 0 <= k && k < 17; 0 <= {:sobol_primitives[e].m[k]:} && sobol_primitives[e].m[k] < 4294967296);
  context (\forall* int k; 0 <= k && k < 3200; Perm({:directions[k]:}, write));
  ensures (\forall int k; 0 <= k && k < 3200; 0 <= {:directions[k]:} && directions[k] < 4294967296);
@*/
void initSobolDirectionVectors(int n_dimensions, unsigned int *directions, const struct primitive *sobol_primitives)
{
    /*@
      loop_invariant 0 <= dim && dim <= 100;
      loop_invariant n_dimensions == 100 && directions != NULL && \pointer_length(directions) == 3200;
      loop_invariant (\forall* int k; 0 <= k && k < 3200; Perm({:directions[k]:}, write));
      loop_invariant (\forall int k; 0 <= k && k < 32 * dim; 0 <= {:directions[k]:} && directions[k] < 4294967296);
      loop_invariant sobol_primitives != NULL && \pointer_length(sobol_primitives) == 100;
      loop_invariant (\forall* int e; 0 <= e && e < 100; Perm({:sobol_primitives[e].degree:}, 1\2) ** Perm({:sobol_primitives[e].a:}, 1\2));
      loop_invariant (\forall int e; 1 <= e && e < 100; 1 <= {:sobol_primitives[e].degree:} && sobol_primitives[e].degree <= 17);
      loop_invariant (\forall int e; 1 <= e && e < 100; 0 <= {:sobol_primitives[e].a:} && sobol_primitives[e].a < 4294967296);
      loop_invariant (\forall* int e; 0 <= e && e < 100; Perm({:sobol_primitives[e].m:}, 1\2));
      loop_invariant (\forall int e; 0 <= e && e < 100; {:sobol_primitives[e].m:} != NULL && \pointer_length(sobol_primitives[e].m) == 17 && \pointer_block_offset(sobol_primitives[e].m) == 0);
      loop_invariant (\forall int e, int f; 0 <= e && e < 100 && 0 <= f && f < 100 && e != f; \pointer_block({:sobol_primitives[e].m:}) != \pointer_block({:sobol_primitives[f].m:}));
      loop_invariant (\forall* int e, int k; 0 <= e && e < 100 && 0 <= k && k < 17; Perm({:sobol_primitives[e].m[k]:}, 1\2));
      loop_invariant (\forall int e, int k; 1 <= e && e < 100 && 0 <= k && k < 17; 0 <= {:sobol_primitives[e].m[k]:} && sobol_primitives[e].m[k] < 4294967296);
    @*/
    for (int dim = 0; dim < n_dimensions; dim++) {
        unsigned int *v = directions + n_directions * dim;

        // First dimension is a special case
        if (dim == 0) {
            /*@
              loop_invariant 0 <= i && i <= 32 && dim == 0 && v == directions + 32 * dim;
              loop_invariant n_dimensions == 100 && directions != NULL && \pointer_length(directions) == 3200;
              loop_invariant (\forall* int k; 0 <= k && k < 3200; Perm({:directions[k]:}, write));
              loop_invariant (\forall int k; 0 <= k && k < i; 0 <= {:directions[k]:} && directions[k] < 4294967296);
              loop_invariant sobol_primitives != NULL && \pointer_length(sobol_primitives) == 100;
              loop_invariant (\forall* int e; 0 <= e && e < 100; Perm({:sobol_primitives[e].degree:}, 1\2) ** Perm({:sobol_primitives[e].a:}, 1\2));
              loop_invariant (\forall int e; 1 <= e && e < 100; 1 <= {:sobol_primitives[e].degree:} && sobol_primitives[e].degree <= 17);
              loop_invariant (\forall int e; 1 <= e && e < 100; 0 <= {:sobol_primitives[e].a:} && sobol_primitives[e].a < 4294967296);
              loop_invariant (\forall* int e; 0 <= e && e < 100; Perm({:sobol_primitives[e].m:}, 1\2));
              loop_invariant (\forall int e; 0 <= e && e < 100; {:sobol_primitives[e].m:} != NULL && \pointer_length(sobol_primitives[e].m) == 17 && \pointer_block_offset(sobol_primitives[e].m) == 0);
              loop_invariant (\forall int e, int f; 0 <= e && e < 100 && 0 <= f && f < 100 && e != f; \pointer_block({:sobol_primitives[e].m:}) != \pointer_block({:sobol_primitives[f].m:}));
              loop_invariant (\forall* int e, int k; 0 <= e && e < 100 && 0 <= k && k < 17; Perm({:sobol_primitives[e].m[k]:}, 1\2));
              loop_invariant (\forall int e, int k; 1 <= e && e < 100 && 0 <= k && k < 17; 0 <= {:sobol_primitives[e].m[k]:} && sobol_primitives[e].m[k] < 4294967296);
            @*/
            for (int i = 0; i < n_directions; i++) {
                // All m's are 1
                v[i] = 1U << (31 - i);
            }
        }
        else {
            int d = sobol_primitives[dim].degree;

            // The first direction numbers (up to the degree of the polynomial)
            // are simply v[i] = m[i] / 2^i (stored in Q0.32 format)
            /*@
              loop_invariant 0 <= i && i <= d && 1 <= d && d <= 17 && 1 <= dim && dim < 100 && v == directions + 32 * dim;
              loop_invariant n_dimensions == 100 && directions != NULL && \pointer_length(directions) == 3200;
              loop_invariant (\forall* int k; 0 <= k && k < 3200; Perm({:directions[k]:}, write));
              loop_invariant (\forall int k; 0 <= k && k < 32 * dim + i; 0 <= {:directions[k]:} && directions[k] < 4294967296);
              loop_invariant sobol_primitives != NULL && \pointer_length(sobol_primitives) == 100;
              loop_invariant (\forall* int e; 0 <= e && e < 100; Perm({:sobol_primitives[e].degree:}, 1\2) ** Perm({:sobol_primitives[e].a:}, 1\2));
              loop_invariant (\forall int e; 1 <= e && e < 100; 1 <= {:sobol_primitives[e].degree:} && sobol_primitives[e].degree <= 17);
              loop_invariant (\forall int e; 1 <= e && e < 100; 0 <= {:sobol_primitives[e].a:} && sobol_primitives[e].a < 4294967296);
              loop_invariant (\forall* int e; 0 <= e && e < 100; Perm({:sobol_primitives[e].m:}, 1\2));
              loop_invariant (\forall int e; 0 <= e && e < 100; {:sobol_primitives[e].m:} != NULL && \pointer_length(sobol_primitives[e].m) == 17 && \pointer_block_offset(sobol_primitives[e].m) == 0);
              loop_invariant (\forall int e, int f; 0 <= e && e < 100 && 0 <= f && f < 100 && e != f; \pointer_block({:sobol_primitives[e].m:}) != \pointer_block({:sobol_primitives[f].m:}));
              loop_invariant (\forall* int e, int k; 0 <= e && e < 100 && 0 <= k && k < 17; Perm({:sobol_primitives[e].m[k]:}, 1\2));
              loop_invariant (\forall int e, int k; 1 <= e && e < 100 && 0 <= k && k < 17; 0 <= {:sobol_primitives[e].m[k]:} && sobol_primitives[e].m[k] < 4294967296);
            @*/
            for (int i = 0; i < d; i++) {
                v[i] = sobol_primitives[dim].m[i] << (31 - i);
            }

            // The remaining direction numbers are computed as described in
            // the Bratley and Fox paper.
            // v[i] = a[1]v[i-1] ^ a[2]v[i-2] ^ ... ^ a[v-1]v[i-d+1] ^ v[i-d] ^
            // v[i-d]/2^d
            /*@
              loop_invariant d <= i && i <= 32 && 1 <= d && d <= 17 && 1 <= dim && dim < 100 && v == directions + 32 * dim;
              loop_invariant n_dimensions == 100 && directions != NULL && \pointer_length(directions) == 3200;
              loop_invariant (\forall* int k; 0 <= k && k < 3200; Perm({:directions[k]:}, write));
              loop_invariant (\forall int k; 0 <= k && k < 32 * dim + i; 0 <= {:directions[k]:} && directions[k] < 4294967296);
              loop_invariant sobol_primitives != NULL && \pointer_length(sobol_primitives) == 100;
              loop_invariant (\forall* int e; 0 <= e && e < 100; Perm({:sobol_primitives[e].degree:}, 1\2) ** Perm({:sobol_primitives[e].a:}, 1\2));
              loop_invariant (\forall int e; 1 <= e && e < 100; 1 <= {:sobol_primitives[e].degree:} && sobol_primitives[e].degree <= 17);
              loop_invariant (\forall int e; 1 <= e && e < 100; 0 <= {:sobol_primitives[e].a:} && sobol_primitives[e].a < 4294967296);
              loop_invariant (\forall* int e; 0 <= e && e < 100; Perm({:sobol_primitives[e].m:}, 1\2));
              loop_invariant (\forall int e; 0 <= e && e < 100; {:sobol_primitives[e].m:} != NULL && \pointer_length(sobol_primitives[e].m) == 17 && \pointer_block_offset(sobol_primitives[e].m) == 0);
              loop_invariant (\forall int e, int f; 0 <= e && e < 100 && 0 <= f && f < 100 && e != f; \pointer_block({:sobol_primitives[e].m:}) != \pointer_block({:sobol_primitives[f].m:}));
              loop_invariant (\forall* int e, int k; 0 <= e && e < 100 && 0 <= k && k < 17; Perm({:sobol_primitives[e].m[k]:}, 1\2));
              loop_invariant (\forall int e, int k; 1 <= e && e < 100 && 0 <= k && k < 17; 0 <= {:sobol_primitives[e].m[k]:} && sobol_primitives[e].m[k] < 4294967296);
            @*/
            for (int i = d; i < n_directions; i++) {
                // First do the v[i-d] ^ v[i-d]/2^d part
                v[i] = v[i - d] ^ (v[i - d] >> d);

                // Now do the a[1]v[i-1] ^ a[2]v[i-2] ^ ... part
                // Note that the coefficients a[] are zero or one and for compactness in
                // the input tables they are stored as bits of a single integer. To
                // extract the relevant bit we use right shift and mask with 1.
                // For example, for a 10 degree polynomial there are ten useful bits in
                // a, so to get a[2] we need to right shift 7 times (to get the 8th bit
                // into the LSB) and then mask with 1.
                /*@
                  loop_invariant 1 <= j && j <= d && d <= i && i < 32 && 1 <= d && d <= 17 && 1 <= dim && dim < 100 && v == directions + 32 * dim;
                  loop_invariant n_dimensions == 100 && directions != NULL && \pointer_length(directions) == 3200;
                  loop_invariant (\forall* int k; 0 <= k && k < 3200; Perm({:directions[k]:}, write));
                  loop_invariant (\forall int k; 0 <= k && k < 32 * dim + i + 1; 0 <= {:directions[k]:} && directions[k] < 4294967296);
                  loop_invariant sobol_primitives != NULL && \pointer_length(sobol_primitives) == 100;
                  loop_invariant (\forall* int e; 0 <= e && e < 100; Perm({:sobol_primitives[e].degree:}, 1\2) ** Perm({:sobol_primitives[e].a:}, 1\2));
                  loop_invariant (\forall int e; 1 <= e && e < 100; 1 <= {:sobol_primitives[e].degree:} && sobol_primitives[e].degree <= 17);
                  loop_invariant (\forall int e; 1 <= e && e < 100; 0 <= {:sobol_primitives[e].a:} && sobol_primitives[e].a < 4294967296);
                  loop_invariant (\forall* int e; 0 <= e && e < 100; Perm({:sobol_primitives[e].m:}, 1\2));
                  loop_invariant (\forall int e; 0 <= e && e < 100; {:sobol_primitives[e].m:} != NULL && \pointer_length(sobol_primitives[e].m) == 17 && \pointer_block_offset(sobol_primitives[e].m) == 0);
                  loop_invariant (\forall int e, int f; 0 <= e && e < 100 && 0 <= f && f < 100 && e != f; \pointer_block({:sobol_primitives[e].m:}) != \pointer_block({:sobol_primitives[f].m:}));
                  loop_invariant (\forall* int e, int k; 0 <= e && e < 100 && 0 <= k && k < 17; Perm({:sobol_primitives[e].m[k]:}, 1\2));
                  loop_invariant (\forall int e, int k; 1 <= e && e < 100 && 0 <= k && k < 17; 0 <= {:sobol_primitives[e].m[k]:} && sobol_primitives[e].m[k] < 4294967296);
                @*/
                for (int j = 1; j < d; j++) {
                    v[i] ^= (((sobol_primitives[dim].a >> (d - 1 - j)) & 1) * v[i - j]);
                }
            }
        }
    }
}
