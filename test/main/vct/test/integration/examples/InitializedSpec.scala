package vct.test.integration.examples

import vct.test.integration.helper.VercorsSpec

/** Tests of --check-initialized: variables and memory have a value before they are used. */
class InitializedSpec extends VercorsSpec {

  vercors should fail withCode "localUninitialized" using silicon flag "--check-initialized" in "A local without a value as argument" cuda """
#include <cuda_runtime.h>
#include <stdlib.h>
#include <assert.h>
int f(int y) { return y + 1; }
int main() {
  int x;
  return f(x);
}
"""

  vercors should verify using silicon in "The same without the option" cuda """
#include <cuda_runtime.h>
#include <stdlib.h>
#include <assert.h>
// vercors-only: the result is undefined
int f(int y) { return y + 1; }
int main() {
  int x;
  return f(x);
}
"""

  vercors should verify using silicon flag "--check-initialized" in "A local that gets a value in both branches" cuda """
#include <cuda_runtime.h>
#include <stdlib.h>
#include <assert.h>
int f(int y) { return y + 1; }
int main(int argc, char** argv) {
  int x;
  if (argc > 1) x = 1; else x = 2;
  int a[4];
  a[1] = x;
  int r = f(a[1]);
  return 0;
}
"""

  vercors should fail withCode "localUninitialized" using silicon flag "--check-initialized" in "A local that gets a value in one branch" cuda """
#include <cuda_runtime.h>
#include <stdlib.h>
#include <assert.h>
int main(int argc, char** argv) {
  int x;
  if (argc > 1) x = 1;
  int y = x;
  return 0;
}
"""

  vercors should fail withCode "localUninitialized" using silicon flag "--check-initialized" in "A pointer without a value" cuda """
#include <cuda_runtime.h>
#include <stdlib.h>
#include <assert.h>
int main() {
  int *p;
  if (p != NULL) return 1;
  return 0;
}
"""

  vercors should fail withCode "ptrUninitialized" using silicon flag "--check-initialized" in "An element of an array that was not written" cuda """
#include <cuda_runtime.h>
#include <stdlib.h>
#include <assert.h>
int main() {
  int a[4];
  a[1] = 3;
  int y = a[2];
  return 0;
}
"""

  vercors should fail withCode "ptrUninitialized" using silicon flag "--check-initialized" in "A bool that was not written, while both bools are written elsewhere" cuda """
#include <cuda_runtime.h>
#include <stdlib.h>
#include <assert.h>
int main() {
  bool a[4];
  a[0] = true;
  a[1] = false;
  if (a[2]) return 1;
  return 0;
}
"""

  vercors should verify using silicon flag "--check-initialized" in "A loop that writes a local and an array" cuda """
#include <cuda_runtime.h>
#include <stdlib.h>
#include <assert.h>
int main() {
  int a[8];
  int last;
  /*@
    loop_invariant 0 <= i && i <= 8;
    loop_invariant (\forall* int j; 0 <= j && j < 8; Perm({:a[j]:}, write));
    loop_invariant (\forall int j; 0 <= j && j < i; \initialized({:a[j]:}));
    loop_invariant i > 0 ==> \initialized(last);
  @*/
  for (int i = 0; i < 8; i++) { a[i] = 2 * i; last = i; }
  int s = a[3] + last;
  return 0;
}
"""

  vercors should fail withCode "ptrUninitialized" using silicon flag "--check-initialized" in "A condition cannot compare memory without a value" cuda """
#include <cuda_runtime.h>
#include <stdlib.h>
#include <assert.h>
int main() {
  int a[8];
  //@ assert a[3] == a[3];
  return 0;
}
"""

  vercors should verify using silicon flag "--check-initialized" in "Work on a stream with memory that has a value" cuda """
#include <cuda_runtime.h>
#include <stdlib.h>
#include <assert.h>

/*@
  extract_body
  kernel_dim 1;
  context blockDim.x == 32 && n == 32 * gridDim.x;
  context_everywhere a != NULL && \pointer_length(a) == n;
  context_everywhere b != NULL && \pointer_length(b) == n;
  context Perm({:a[\gtid]:}, 1\2);
  requires \initialized({:a[\gtid]:});
  context Perm({:b[\gtid]:}, write);
  ensures {:b[\gtid]:} == a[\gtid] + 1;
@*/
__global__ void inc(/*@unique<1>*/ int *a, /*@unique<2>*/ int *b, int n) {
  int i = blockIdx.x * blockDim.x + threadIdx.x;
  b[i] = a[i] + 1;
}

// Stops the program when a call failed
//@ ensures status == 0;
//@ exits \exit_status == 1;
void check(cudaError_t status) {
  if (status != cudaSuccess) exit(1);
}

/*@
  requires blocks > 0 && blocks <= 65535;
@*/
//@ exits \exit_status == 1;
void run(int blocks) {
  int n = 32 * blocks;
  /*@unique<3>*/ int *in;
  /*@unique<4>*/ int *out;
  /*@unique<1>*/ int *a;
  /*@unique<2>*/ int *b;
  check(cudaMallocHost(&in, n * sizeof(int)));
  check(cudaMallocHost(&out, n * sizeof(int)));
  check(cudaMalloc(&a, n * sizeof(int)));
  check(cudaMalloc(&b, n * sizeof(int)));
  /*@
    loop_invariant 0 <= i && i <= n;
    loop_invariant (\forall* int j; 0 <= j && j < n; Perm({:in[j]:}, write));
    loop_invariant (\forall int j; 0 <= j && j < i; {:in[j]:} == j);
  @*/
  for (int i = 0; i < n; i++) in[i] = i;
  cudaStream_t s;
  check(cudaStreamCreate(&s));
  cudaStream_t t;
  check(cudaStreamCreate(&t));
  check(cudaMemcpyAsync(a, in, n * sizeof(int), cudaMemcpyHostToDevice, s));
  inc<<<blocks, 32, 0, s>>>(a, b, n);
  check(cudaGetLastError());
  check(cudaMemcpyAsync(out, b, n * sizeof(int), cudaMemcpyDeviceToHost, s));
  check(cudaStreamSynchronize(s));
  assert(out[n - 1] == n);
}

//@ exits \exit_status == 1;
int main() {
  run(4);
  return 0;
}
"""

  vercors should fail withCode "preFailed:false" using silicon flag "--check-initialized" in "A kernel that gets memory without a value" cuda """
#include <cuda_runtime.h>
#include <stdlib.h>
#include <assert.h>

/*@
  extract_body
  kernel_dim 1;
  context blockDim.x == 32 && n == 32 * gridDim.x;
  context_everywhere a != NULL && \pointer_length(a) == n;
  context_everywhere b != NULL && \pointer_length(b) == n;
  context Perm({:a[\gtid]:}, 1\2);
  requires \initialized({:a[\gtid]:});
  context Perm({:b[\gtid]:}, write);
  ensures {:b[\gtid]:} == a[\gtid] + 1;
@*/
__global__ void inc(/*@unique<1>*/ int *a, /*@unique<2>*/ int *b, int n) {
  int i = blockIdx.x * blockDim.x + threadIdx.x;
  b[i] = a[i] + 1;
}

// Stops the program when a call failed
//@ ensures status == 0;
//@ exits \exit_status == 1;
void check(cudaError_t status) {
  if (status != cudaSuccess) exit(1);
}

/*@
  requires blocks > 0 && blocks <= 65535;
@*/
//@ exits \exit_status == 1;
void run(int blocks) {
  int n = 32 * blocks;
  /*@unique<3>*/ int *in;
  /*@unique<4>*/ int *out;
  /*@unique<1>*/ int *a;
  /*@unique<2>*/ int *b;
  check(cudaMallocHost(&in, n * sizeof(int)));
  check(cudaMallocHost(&out, n * sizeof(int)));
  check(cudaMalloc(&a, n * sizeof(int)));
  check(cudaMalloc(&b, n * sizeof(int)));
  /*@
    loop_invariant 0 <= i && i <= n;
    loop_invariant (\forall* int j; 0 <= j && j < n; Perm({:in[j]:}, write));
    loop_invariant (\forall int j; 0 <= j && j < i; {:in[j]:} == j);
  @*/
  for (int i = 0; i < n; i++) in[i] = i;
  // vercors-only: the result is undefined
  inc<<<blocks, 32>>>(a, b, n);
  check(cudaGetLastError());
  check(cudaMemcpy(out, b, n * sizeof(int), cudaMemcpyDeviceToHost));
  assert(out[n - 1] == n);
  cudaFree(a);
  cudaFree(b);
  cudaFreeHost(in);
  cudaFreeHost(out);
}

//@ exits \exit_status == 1;
int main() {
  run(4);
  return 0;
}
"""

  vercors should fail withCode "localUninitialized" using silicon flag "--check-initialized" in "A local of a kernel without a value" cuda """
#include <cuda_runtime.h>
#include <math.h>
#include <assert.h>
/*@
  extract_body
  kernel_dim 1;
  context blockDim.x == 32 && gridDim.x == 4;
  context_everywhere a != NULL && \pointer_length(a) == 128;
  context Perm({:a[\gtid]:}, write);
@*/
__global__ void k(int *a, int n) {
  int i = blockIdx.x * blockDim.x + threadIdx.x;
  int x;
  a[i] = x;
}
"""

  vercors should fail withCode "ptrUninitialized" using silicon flag "--check-initialized" in "Shared memory that was not written" cuda """
#include <cuda_runtime.h>
#include <math.h>
#include <assert.h>
/*@
  extract_body
  kernel_dim 1;
  context blockDim.x == 32 && gridDim.x == 4;
  context_everywhere a != NULL && \pointer_length(a) == 128;
  context Perm({:a[\gtid]:}, write);
  requires Perm({:s[\ltid]:}, write);
@*/
__global__ void k(int *a, int n) {
  int i = blockIdx.x * blockDim.x + threadIdx.x;
  __shared__ int s[32];
  a[i] = s[threadIdx.x];
}
"""

  vercors should verify using silicon flag "--check-initialized" in "Shared memory that is written before a barrier" cuda """
#include <cuda_runtime.h>
// Reverses the elements of each block, through shared memory
/*@
  extract_body
  kernel_dim 1;
  context blockDim.x == 32 && n == 32 * gridDim.x;
  context_everywhere a != NULL && \pointer_length(a) == n;
  context Perm({:a[\gtid]:}, write);
  context \initialized({:a[\gtid]:});
  requires Perm({:s[\ltid]:}, write);
@*/
__global__ void reverse(int *a, int n) {
  __shared__ int s[32];
  int t = threadIdx.x;
  int i = blockIdx.x * blockDim.x + t;
  s[t] = a[i];
  /*@
    requires Perm({:s[threadIdx.x]:}, write);
    requires \initialized(s[threadIdx.x]);
    ensures (\forall* int k; 0 <= k && k < 32; Perm({:s[k]:}, 1\64));
    ensures (\forall int k; 0 <= k && k < 32; \initialized({:s[k]:}));
  @*/
  __syncthreads();
  a[i] = s[31 - t];
}
"""

  vercors should fail withCode "ptrUninitialized" using silicon flag "--check-initialized" in "Memory of malloc in C" c """
#include <stdlib.h>
int main() {
  int *a = (int *) malloc(4 * sizeof(int));
  a[0] = 1;
  int y = a[0] + a[1];
  free(a);
  return 0;
}
"""

  vercors should fail withCode "fieldUninitialized" using silicon flag "--check-initialized" in "A field of a struct that was not written" cuda """
#include <cuda_runtime.h>
#include <stdlib.h>
#include <assert.h>
struct pair { int x; int y; };
int main() {
  pair p;
  p.x = 1;
  int s = p.x + p.y;
  return 0;
}
"""

  vercors should verify using silicon flag "--check-initialized" in "A struct of which all fields are written, and a copy of it" cuda """
#include <cuda_runtime.h>
#include <stdlib.h>
#include <assert.h>
struct pair { int x; int y; };
int main() {
  pair p;
  p.x = 1;
  p.y = 2;
  pair q = p;
  int s = q.x + q.y;
  return 0;
}
"""

  vercors should fail withCode "fieldUninitialized" using silicon flag "--check-initialized" in "A copy of a struct with a field that was not written" cuda """
#include <cuda_runtime.h>
#include <stdlib.h>
#include <assert.h>
struct pair { int x; int y; };
int main() {
  pair p;
  p.x = 1;
  pair q = p;
  int s = q.x + q.y;
  return 0;
}
"""

  vercors should fail withCode "fieldUninitialized" using silicon flag "--check-initialized" in "A function that reads a field that its contract does not mention" cuda """
#include <cuda_runtime.h>
#include <stdlib.h>
#include <assert.h>
struct pair { int x; int y; };
/*@
  requires p != NULL ** Perm(p->x, write) ** Perm(p->y, write);
  requires p->x == 1;
@*/
int sum(pair *p) { return p->x + p->y; }
"""

  vercors should verify using silicon flag "--check-initialized" in "A function that writes a field before it reads it" cuda """
#include <cuda_runtime.h>
#include <stdlib.h>
#include <assert.h>
struct pair { int x; int y; };
/*@
  context p != NULL ** Perm(p->x, write) ** Perm(p->y, write);
  context \initialized(p->x);
  ensures \initialized(p->y);
@*/
int sum(pair *p) { p->y = 3; return p->x + p->y; }
"""

  // After a copy failed on the GPU, no later work runs
  vercors should verify using silicon in "A launch after a copy that may fail later" cuda """
#include <cuda_runtime.h>
#include <stdlib.h>
#include <assert.h>

/*@
  extract_body
  kernel_dim 1;
  context blockDim.x == 32 && n == 32 * gridDim.x;
  context_everywhere a != NULL && \pointer_length(a) == n;
  context_everywhere b != NULL && \pointer_length(b) == n;
  context Perm({:a[\gtid]:}, 1\2);
  requires {:a[\gtid]:} >= 0;
  context Perm({:b[\gtid]:}, write);
  ensures {:b[\gtid]:} == a[\gtid] + 1;
@*/
__global__ void inc(/*@unique<1>*/ int *a, /*@unique<2>*/ int *b, int n) {
  int i = blockIdx.x * blockDim.x + threadIdx.x;
  b[i] = a[i] + 1;
}

// Stops the program when a call failed
//@ ensures status == 0;
//@ exits \exit_status == 1;
void check(cudaError_t status) {
  if (status != cudaSuccess) exit(1);
}

/*@
  requires blocks > 0 && blocks <= 65535;
@*/
//@ exits \exit_status == 1;
void run(int blocks) {
  int n = 32 * blocks;
  /*@unique<3>*/ int *in;
  /*@unique<4>*/ int *out;
  /*@unique<1>*/ int *a;
  /*@unique<2>*/ int *b;
  check(cudaMallocHost(&in, n * sizeof(int)));
  check(cudaMallocHost(&out, n * sizeof(int)));
  check(cudaMalloc(&a, n * sizeof(int)));
  check(cudaMalloc(&b, n * sizeof(int)));
  /*@
    loop_invariant 0 <= i && i <= n;
    loop_invariant (\forall* int j; 0 <= j && j < n; Perm({:in[j]:}, write));
    loop_invariant (\forall int j; 0 <= j && j < i; {:in[j]:} == j);
  @*/
  for (int i = 0; i < n; i++) in[i] = i;
  cudaStream_t s;
  check(cudaStreamCreate(&s));
  cudaStream_t t;
  check(cudaStreamCreate(&t));
  check(cudaMemcpyAsync(a, in, n * sizeof(int), cudaMemcpyHostToDevice, s));
  inc<<<blocks, 32, 0, s>>>(a, b, n);
  check(cudaGetLastError());
  check(cudaMemcpyAsync(out, b, n * sizeof(int), cudaMemcpyDeviceToHost, s));
  check(cudaStreamSynchronize(s));
  assert(out[n - 1] == n);
}

//@ exits \exit_status == 1;
int main() {
  run(4);
  return 0;
}
"""
}
