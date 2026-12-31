package vct.test.integration.examples

import vct.test.integration.helper.VercorsSpec

import java.nio.file.{Files, Paths}

/** Asynchronous work on CUDA streams, see [[vct.rewrite.EncodeStreams]]. */
class CudaStreamsSpec extends VercorsSpec {

  // Kernels: b = a + 1, a = a + 1, and that for 64 elements
  private val kernels = """#include <assert.h>
#include <cuda_runtime.h>
#include <stdlib.h>

/*@
  extract_body
  kernel_dim 1;
  context blockDim.x == 32 && gridDim.x == 4;
  context_everywhere a != NULL && \pointer_length(a) == 128;
  context_everywhere b != NULL && \pointer_length(b) == 128;
  context Perm({:a[\gtid]:}, 1\2);
  context Perm({:b[\gtid]:}, write);
  ensures {:b[\gtid]:} == a[\gtid] + 1;
@*/
__global__ void inc(/*@unique<1>*/ int *a, /*@unique<2>*/ int *b) {
  int i = blockIdx.x * blockDim.x + threadIdx.x;
  b[i] = a[i] + 1;
}

/*@
  extract_body
  kernel_dim 1;
  context blockDim.x == 32 && gridDim.x == 4;
  context_everywhere a != NULL && \pointer_length(a) == 128;
  context Perm({:a[\gtid]:}, write);
  ensures {:a[\gtid]:} == \old(a[\gtid]) + 1;
@*/
__global__ void bump(/*@unique<1>*/ int *a) {
  int i = blockIdx.x * blockDim.x + threadIdx.x;
  a[i] = a[i] + 1;
}

/*@
  extract_body
  kernel_dim 1;
  context blockDim.x == 32 && gridDim.x == 2;
  context_everywhere a != NULL && \pointer_length(a) >= 64;
  context Perm({:a[\gtid]:}, write);
@*/
__global__ void bump_half(/*@unique<1>*/ int *a) {
  int i = blockIdx.x * blockDim.x + threadIdx.x;
  a[i] = a[i] + 1;
}

// Stops the program when a call failed
//@ ensures status == 0;
//@ exits \exit_status == 1;
void check(cudaError_t status) {
  if (status != cudaSuccess) exit(1);
}
"""

  private val assumeSuccess = """/*@
  requires cuda_assume_alloc_succeeds() && cuda_assume_copies_succeed();
  requires cuda_assume_launch_succeeds() && cuda_assume_streams_succeed();
@*/
"""

  // h and g are on the host, and a and b on the device; h[i] == i
  private val setup = """
//@ exits \exit_status == 1;
int main() {
  int *h;
  int *g;
  /*@unique<1>*/ int *a;
  /*@unique<2>*/ int *b;
  check(cudaMallocHost(&h, 128 * sizeof(int)));
  check(cudaMallocHost(&g, 128 * sizeof(int)));
  check(cudaMalloc(&a, 128 * sizeof(int)));
  check(cudaMalloc(&b, 128 * sizeof(int)));
  /*@
    loop_invariant 0 <= i && i <= 128;
    loop_invariant (\forall* int j; 0 <= j && j < 128; Perm({:h[j]:}, write));
    loop_invariant (\forall int j; 0 <= j && j < i; {:h[j]:} == j);
  @*/
  for (int i = 0; i < 128; i++) h[i] = i;
  cudaStream_t s;
  check(cudaStreamCreate(&s));
  cudaStream_t t;
  check(cudaStreamCreate(&t));
"""

  private def program(body: String): String =
    kernels + assumeSuccess + setup + body + "  return 0;\n}\n"

  // Calls may fail
  private def failingProgram(body: String): String =
    kernels + setup + body + "  return 0;\n}\n"

  // The copies and the kernel of a stream are ordered: no synchronisation is
  // needed in between, and the values are known afterwards
  vercors should verify using silicon in "Work on one stream" cuda program("""  cudaMemcpyAsync(a, h, 128 * sizeof(int), cudaMemcpyHostToDevice, s);
  inc<<<4, 32, 0, s>>>(a, b);
  cudaMemcpyAsync(g, b, 128 * sizeof(int), cudaMemcpyDeviceToHost, s);
  //@ assert h[5] == 5;
  cudaStreamSynchronize(s);
  //@ assert (\forall int j; 0 <= j && j < 128; {:g[j]:} == j + 1);
  h[0] = 1;
  g[0] = 1;
  cudaStreamDestroy(s);
  cudaStreamDestroy(t);
  cudaFree(a);
  cudaFree(b);
  cudaFreeHost(h);
  cudaFreeHost(g);
""")

  // The same program does not verify vacuously
  vercors should fail withCode "assertFailed:false" using silicon in "Work on one stream does not verify false" cuda program("""  cudaMemcpyAsync(a, h, 128 * sizeof(int), cudaMemcpyHostToDevice, s);
  inc<<<4, 32, 0, s>>>(a, b);
  cudaMemcpyAsync(g, b, 128 * sizeof(int), cudaMemcpyDeviceToHost, s);
  cudaStreamSynchronize(s);
  //@ assert false;
  assert(false);
""")

  // Without the assumptions, a program must check every call, the
  // launch, and the synchronisation (for copies that fail later)
  vercors should verify using silicon in "Work on one stream, where calls may fail" cuda failingProgram("""  check(cudaMemcpyAsync(a, h, 128 * sizeof(int), cudaMemcpyHostToDevice, s));
  inc<<<4, 32, 0, s>>>(a, b);
  check(cudaGetLastError());
  check(cudaMemcpyAsync(g, b, 128 * sizeof(int), cudaMemcpyDeviceToHost, s));
  check(cudaStreamSynchronize(s));
  //@ assert g[7] == 8;
  h[0] = 1;
""")

  // Only cudaGetLastError reports that a launch has failed
  vercors should fail withCode "assertFailed:false" using silicon in "A launch that may have failed" cuda failingProgram("""  // vercors-only: the launch succeeds on a GPU
  check(cudaMemcpyAsync(a, h, 128 * sizeof(int), cudaMemcpyHostToDevice, s));
  inc<<<4, 32, 0, s>>>(a, b);
  check(cudaMemcpyAsync(g, b, 128 * sizeof(int), cudaMemcpyDeviceToHost, s));
  check(cudaStreamSynchronize(s));
  //@ assert g[7] == 8;
""")

  vercors should fail withCode "assignFieldFailed" using silicon in "Synchronisation that may have failed" cuda failingProgram("""  cudaMemcpyAsync(a, h, 128 * sizeof(int), cudaMemcpyHostToDevice, s);
  inc<<<4, 32, 0, s>>>(a, b);
  cudaMemcpyAsync(g, b, 128 * sizeof(int), cudaMemcpyDeviceToHost, s);
  cudaStreamSynchronize(s);
  h[0] = 1;
""")

  // The host may read the source of a copy (see above), but not write it
  vercors should fail withCode "assignFieldFailed" using silicon in "Writing the source of a copy that is not done" cuda program("""  cudaMemcpyAsync(a, h, 128 * sizeof(int), cudaMemcpyHostToDevice, s);
  h[0] = 1;
  cudaStreamSynchronize(s);
""")

  // What later work does not need stays with the stream
  vercors should fail withCode "assignFieldFailed" using silicon in "Writing the source of a copy after later work" cuda program("""  cudaMemcpyAsync(a, h, 128 * sizeof(int), cudaMemcpyHostToDevice, s);
  inc<<<4, 32, 0, s>>>(a, b);
  h[0] = 1;
  cudaStreamSynchronize(s);
""")

  vercors should fail withCode "ptrPerm" using silicon in "Reading a result without synchronisation" cuda program("""  cudaMemcpyAsync(a, h, 128 * sizeof(int), cudaMemcpyHostToDevice, s);
  inc<<<4, 32, 0, s>>>(a, b);
  cudaMemcpyAsync(g, b, 128 * sizeof(int), cudaMemcpyDeviceToHost, s);
  int x = g[0];
""")

  vercors should fail withCode "ptrPerm" using silicon in "Synchronisation with another stream" cuda program("""  cudaMemcpyAsync(a, h, 128 * sizeof(int), cudaMemcpyHostToDevice, s);
  inc<<<4, 32, 0, s>>>(a, b);
  cudaMemcpyAsync(g, b, 128 * sizeof(int), cudaMemcpyDeviceToHost, s);
  cudaStreamSynchronize(t);
  int x = g[0];
""")

  // The kernel runs before the copy that gives it its input
  vercors should fail withCode "assertFailed:false" using silicon in "Work in the wrong order" cuda program("""  inc<<<4, 32, 0, s>>>(a, b);
  cudaMemcpyAsync(a, h, 128 * sizeof(int), cudaMemcpyHostToDevice, s);
  cudaMemcpyAsync(g, b, 128 * sizeof(int), cudaMemcpyDeviceToHost, s);
  cudaStreamSynchronize(s);
  //@ assert g[7] == 8;
  assert(g[7] == 8);
""")

  vercors should fail withCode "preFailed:perm" using silicon in "Two streams that use the same memory" cuda program("""  cudaMemcpyAsync(a, h, 128 * sizeof(int), cudaMemcpyHostToDevice, s);
  inc<<<4, 32, 0, t>>>(a, b);
""")

  vercors should verify using silicon in "Two streams that use the same memory, with synchronisation" cuda program("""  cudaMemcpyAsync(a, h, 128 * sizeof(int), cudaMemcpyHostToDevice, s);
  cudaStreamSynchronize(s);
  inc<<<4, 32, 0, t>>>(a, b);
  h[0] = 9;
  cudaDeviceSynchronize();
  //@ assert b[7] == 8;
""")

  vercors should verify using silicon in "Two streams that read the same memory" cuda program("""  cudaMemcpyAsync(a, h, 128 * sizeof(int), cudaMemcpyHostToDevice, s);
  cudaStreamSynchronize(s);
  inc<<<4, 32, 0, s>>>(a, b);
  cudaMemcpyAsync(g, a, 128 * sizeof(int), cudaMemcpyDeviceToHost, t);
  cudaStreamSynchronize(t);
  //@ assert g[7] == 7;
  cudaStreamSynchronize(s);
  //@ assert b[7] == 8;
""")

  vercors should verify using silicon in "Two streams that each use a half of an array" cuda program("""  bump_half<<<2, 32, 0, s>>>(a);
  bump_half<<<2, 32, 0, t>>>(a + 64);
  cudaStreamSynchronize(s);
  cudaStreamSynchronize(t);
  cudaFree(a);
""")

  vercors should fail withCode "preFailed:perm" using silicon in "Two streams that use overlapping parts of an array" cuda program("""  bump_half<<<2, 32, 0, s>>>(a);
  bump_half<<<2, 32, 0, t>>>(a + 32);
""")

  // \stream_view(s, a) is a as the stream has it
  vercors should verify using silicon in "Launches in a loop" cuda program("""  cudaMemcpyAsync(a, h, 128 * sizeof(int), cudaMemcpyHostToDevice, s);
  /*@
    loop_invariant 0 <= k && k <= 10;
    loop_invariant Perm(s, write) ** Perm(t, write) ** cuda_stream(s);
    loop_invariant (\forall* int j; 0 <= j && j < 128; Perm({:\stream_view(s, a)[j]:}, write));
    loop_invariant (\forall int j; 0 <= j && j < 128; {:\stream_view(s, a)[j]:} == j + k);
  @*/
  for (int k = 0; k < 10; k++) bump<<<4, 32, 0, s>>>(a);
  check(cudaStreamSynchronize(s));
  //@ assert a[3] == 13;
""")

  vercors should fail withCode "ptrFreePerm" using silicon in "Freeing memory that a stream uses" cuda program("""  cudaMemcpyAsync(a, h, 128 * sizeof(int), cudaMemcpyHostToDevice, s);
  cudaFreeHost(h);
""")

  vercors should fail withCode "preFailed:perm" using silicon in "A launch on a stream that is destroyed" cuda program("""  cudaMemcpyAsync(a, h, 128 * sizeof(int), cudaMemcpyHostToDevice, s);
  cudaStreamDestroy(s);
  bump<<<4, 32, 0, s>>>(a);
""")

  // The host cannot wait for the stream any more
  vercors should fail withCode "assignFieldFailed" using silicon in "Destroying a stream does not synchronise" cuda program("""  cudaMemcpyAsync(a, h, 128 * sizeof(int), cudaMemcpyHostToDevice, s);
  cudaStreamDestroy(s);
  h[0] = 1;
""")

  vercors should fail withCode "streamUsesLocal" using silicon in "A local array that goes out of scope while a stream uses it" cuda program("""  {
    int l[128];
    cudaMemcpyAsync(l, a, 128 * sizeof(int), cudaMemcpyDeviceToHost, s);
  }
  cudaStreamSynchronize(s);
""")

  vercors should verify using silicon in "A local array that is synchronised before it goes out of scope" cuda program("""  {
    int l[128];
    cudaMemcpyAsync(l, a, 128 * sizeof(int), cudaMemcpyDeviceToHost, s);
    cudaStreamSynchronize(s);
    l[0] = 1;
  }
""")

  vercors should verify using silicon in "Setting memory on a stream, and synchronising with the device" cuda program("""  cudaMemsetAsync(a, 0, 128 * sizeof(int), s);
  bump<<<4, 32, 0, s>>>(a);
  cudaDeviceSynchronize();
  //@ assert a[7] == 1;
""")

  // In a program with streams, the default stream is asynchronous too. A
  // cudaMemcpy is work of the default stream, that the host waits for
  vercors should verify using silicon in "Work on the default stream" cuda program("""  cudaMemcpyAsync(a, h, 128 * sizeof(int), cudaMemcpyHostToDevice);
  inc<<<4, 32>>>(a, b);
  cudaMemcpy(g, b, 128 * sizeof(int), cudaMemcpyDeviceToHost);
  //@ assert g[7] == 8;
  h[0] = 3;
""")

  vercors should fail withCode "assignFieldFailed" using silicon in "Work on the default stream without synchronisation" cuda program("""  cudaMemcpyAsync(a, h, 128 * sizeof(int), cudaMemcpyHostToDevice);
  inc<<<4, 32>>>(a, b);
  h[0] = 3;
""")

  // Events: the host waits for the work before the event, and the stream goes on
  vercors should verify using silicon in "Waiting for an event" cuda program("""  cudaEvent_t e;
  check(cudaEventCreate(&e));
  cudaMemcpyAsync(a, h, 128 * sizeof(int), cudaMemcpyHostToDevice, s);
  cudaEventRecord(e, s);
  bump<<<4, 32, 0, s>>>(a);
  cudaEventSynchronize(e);
  h[0] = 1;
  cudaStreamSynchronize(s);
  //@ assert a[7] == 8;
""")

  vercors should fail withCode "assignFieldFailed" using silicon in "Waiting for an event that was recorded too early" cuda program("""  cudaEvent_t e;
  check(cudaEventCreate(&e));
  cudaEventRecord(e, s);
  cudaMemcpyAsync(a, h, 128 * sizeof(int), cudaMemcpyHostToDevice, s);
  cudaEventSynchronize(e);
  h[0] = 1;
""")

  vercors should fail withCode "preFailed:perm" using silicon in "An event does not wait for later work" cuda program("""  cudaEvent_t e;
  check(cudaEventCreate(&e));
  cudaMemcpyAsync(a, h, 128 * sizeof(int), cudaMemcpyHostToDevice, s);
  cudaEventRecord(e, s);
  bump<<<4, 32, 0, s>>>(a);
  cudaEventSynchronize(e);
  bump<<<4, 32, 0, t>>>(a);
""")

  vercors should verify using silicon in "A stream that waits for an event of another stream" cuda program("""  cudaEvent_t e;
  check(cudaEventCreate(&e));
  cudaMemcpyAsync(a, h, 128 * sizeof(int), cudaMemcpyHostToDevice, s);
  cudaEventRecord(e, s);
  cudaStreamWaitEvent(t, e);
  inc<<<4, 32, 0, t>>>(a, b);
  cudaStreamSynchronize(t);
  //@ assert b[7] == 8;
""")

  vercors should fail withCode "preFailed:perm" using silicon in "A stream that does not wait for the event of another stream" cuda program("""  cudaEvent_t e;
  check(cudaEventCreate(&e));
  cudaMemcpyAsync(a, h, 128 * sizeof(int), cudaMemcpyHostToDevice, s);
  cudaEventRecord(e, s);
  inc<<<4, 32, 0, t>>>(a, b);
""")

  vercors should verify using silicon in "An event that is done" cuda program("""  cudaEvent_t e;
  check(cudaEventCreate(&e));
  cudaMemcpyAsync(a, h, 128 * sizeof(int), cudaMemcpyHostToDevice, s);
  cudaEventRecord(e, s);
  if (cudaEventQuery(e) == cudaSuccess) {
    h[0] = 1;
  }
""")

  vercors should fail withCode "assignFieldFailed" using silicon in "An event that is not done" cuda program("""  cudaEvent_t e;
  check(cudaEventCreate(&e));
  cudaMemcpyAsync(a, h, 128 * sizeof(int), cudaMemcpyHostToDevice, s);
  cudaEventRecord(e, s);
  if (cudaEventQuery(e) == cudaErrorNotReady) {
    h[0] = 1;
  }
""")

  // The permissions are divided when the streams need them
  // (with its default time limit, the backend explores impossible branches)
  vercors should verify using silicon flag "--backend-option=--checkTimeout=100" in "Two streams that wait for one event and read the same memory" cuda program("""  cudaEvent_t e;
  check(cudaEventCreate(&e));
  cudaMemcpyAsync(a, h, 128 * sizeof(int), cudaMemcpyHostToDevice, s);
  cudaEventRecord(e, s);
  cudaStreamWaitEvent(t, e);
  inc<<<4, 32, 0, t>>>(a, b);
  cudaMemcpyAsync(g, a, 128 * sizeof(int), cudaMemcpyDeviceToHost, s);
  cudaStreamSynchronize(t);
  cudaStreamSynchronize(s);
  //@ assert b[7] == 8 && g[7] == 7;
""")

  // Work of the default stream waits for earlier work of blocking streams
  vercors should verify using silicon in "A synchronous copy after work of a blocking stream" cuda program("""  cudaMemcpyAsync(a, h, 128 * sizeof(int), cudaMemcpyHostToDevice, s);
  inc<<<4, 32, 0, s>>>(a, b);
  cudaMemcpy(g, b, 128 * sizeof(int), cudaMemcpyDeviceToHost);
  //@ assert g[7] == 8;
""")

  // The host then also has the other memory of the device again
  vercors should verify using silicon in "Freeing memory after a synchronous copy" cuda program("""  inc<<<4, 32, 0, s>>>(a, b);
  cudaMemcpy(g, b, 128 * sizeof(int), cudaMemcpyDeviceToHost);
  cudaFree(a);
  cudaFree(b);
""")

  vercors should verify using silicon in "A launch on the default stream after work of a blocking stream" cuda program("""  cudaMemcpyAsync(a, h, 128 * sizeof(int), cudaMemcpyHostToDevice, s);
  inc<<<4, 32>>>(a, b);
  cudaMemcpy(g, b, 128 * sizeof(int), cudaMemcpyDeviceToHost);
  //@ assert g[7] == 8;
""")

  vercors should verify using silicon in "A synchronous copy after an event of a blocking stream" cuda program("""  cudaEvent_t e;
  check(cudaEventCreate(&e));
  inc<<<4, 32, 0, s>>>(a, b);
  cudaEventRecord(e, s);
  cudaMemcpyAsync(a, h, 128 * sizeof(int), cudaMemcpyHostToDevice, s);
  cudaMemcpy(g, b, 128 * sizeof(int), cudaMemcpyDeviceToHost);
""")

  // The copy only waits: the host does not get the other memory of the stream
  vercors should fail withCode "assignFieldFailed" using silicon in "Writing the source of a copy after a synchronous copy" cuda program("""  cudaMemcpyAsync(a, h, 128 * sizeof(int), cudaMemcpyHostToDevice, s);
  inc<<<4, 32, 0, s>>>(a, b);
  cudaMemcpy(g, b, 128 * sizeof(int), cudaMemcpyDeviceToHost);
  h[0] = 1;
""")

  // Synchronising with the default stream does not wait for other streams
  vercors should fail withCode "preFailed:perm" using silicon in "Synchronising with the default stream after work of a blocking stream" cuda program("""  inc<<<4, 32, 0, s>>>(a, b);
  cudaStreamSynchronize(0);
  bump<<<4, 32, 0, t>>>(a);
""")

  // An empty copy does not wait
  vercors should fail withCode "preFailed:perm" using silicon in "An empty copy after work of a blocking stream" cuda program("""  bump<<<4, 32, 0, s>>>(a);
  cudaMemcpy(g, a, 0 * sizeof(int), cudaMemcpyDeviceToHost);
  bump<<<4, 32, 0, t>>>(a);
""")

  // A small copy may read memory of the host too early, see the test above
  vercors should fail withCode "preFailed:perm" using silicon in "A copy on the default stream of memory of the host that a blocking stream writes" cuda program("""  cudaMemcpyAsync(h, a, 128 * sizeof(int), cudaMemcpyDeviceToHost, s);
  cudaMemcpyAsync(b, h, 128 * sizeof(int), cudaMemcpyHostToDevice);
""")

  vercors should fail withCode "preFailed:perm" using silicon in "A synchronous copy after work of a non-blocking stream" cuda program("""  cudaStream_t n;
  check(cudaStreamCreateWithFlags(&n, cudaStreamNonBlocking));
  inc<<<4, 32, 0, n>>>(a, b);
  cudaMemcpy(g, b, 128 * sizeof(int), cudaMemcpyDeviceToHost);
""")

  // Annotations that say where the permissions of the next work come from
  vercors should verify using silicon in "Annotations that say where permissions come from" cuda program("""  cudaEvent_t e;
  check(cudaEventCreate(&e));
  //@ ghost cuda_from_host(a);
  //@ ghost cuda_from_host(h);
  cudaMemcpyAsync(a, h, 128 * sizeof(int), cudaMemcpyHostToDevice, s);
  cudaEventRecord(e, s);
  cudaStreamWaitEvent(t, e);
  //@ ghost cuda_from_event(a);
  //@ ghost cuda_from_host(b);
  inc<<<4, 32, 0, t>>>(a, b);
  //@ ghost cuda_from_stream(b);
  cudaMemcpyAsync(g, b, 128 * sizeof(int), cudaMemcpyDeviceToHost, t);
  cudaStreamSynchronize(t);
  //@ assert g[7] == 8;
""")

  // A wrong annotation is not used as a fact: the work is rejected
  vercors should fail withCode "preFailed:perm" using silicon in "An annotation that the host has what a stream has" cuda program("""  cudaMemcpyAsync(a, h, 128 * sizeof(int), cudaMemcpyHostToDevice, s);
  //@ ghost cuda_from_host(a);
  inc<<<4, 32, 0, s>>>(a, b);
""")

  vercors should fail withCode "preFailed:perm" using silicon in "An annotation that a stream has what the host has" cuda program("""  //@ ghost cuda_from_stream(a);
  inc<<<4, 32, 0, s>>>(a, b);
""")

  vercors should fail withCode "preFailed:perm" using silicon in "An annotation that an event has what the host has" cuda program("""  cudaEvent_t e;
  check(cudaEventCreate(&e));
  cudaMemsetAsync(b, 0, 128 * sizeof(int), s);
  cudaEventRecord(e, s);
  cudaStreamWaitEvent(t, e);
  //@ ghost cuda_from_event(a);
  inc<<<4, 32, 0, t>>>(a, b);
""")

  vercors should error withCode "streamAnnotationUnused" in "An annotation about a pointer that the work does not have" cuda program("""  // vercors-only: an error in a specification
  //@ ghost cuda_from_host(g);
  inc<<<4, 32, 0, s>>>(a, b);
""")

  vercors should error withCode "streamWithoutEvent" in "An annotation about an event when there is none" cuda program("""  // vercors-only: an error in a specification
  //@ ghost cuda_from_event(a);
  inc<<<4, 32, 0, s>>>(a, b);
""")

  // The synchronisation may have failed: then the stream still has the memory,
  // and otherwise the host has it. In both cases the kernel can use it.
  vercors should verify using silicon in "Work after a synchronisation that may have failed" cuda failingProgram("""  check(cudaMemcpyAsync(a, h, 128 * sizeof(int), cudaMemcpyHostToDevice, s));
  cudaStreamSynchronize(s);
  inc<<<4, 32, 0, s>>>(a, b);
""")

  // The two halves of an array are given to one stream one by one
  vercors should verify using silicon in "Memory of which a stream has a part" cuda program("""  bump_half<<<2, 32, 0, s>>>(a);
  bump<<<4, 32, 0, s>>>(a);
""")

  vercors should verify using silicon in "Memory that a stream keeps in a branch" cuda program("""  if (h[3] == 3) {
    bump<<<4, 32, 0, s>>>(a);
  }
  bump<<<4, 32, 0, s>>>(a);
""")

  // The wait is not needed, but does no harm
  vercors should verify using silicon in "A stream that waits for an event but does not use the memory" cuda program("""  cudaEvent_t e;
  check(cudaEventCreate(&e));
  cudaMemcpyAsync(a, h, 128 * sizeof(int), cudaMemcpyHostToDevice, s);
  cudaEventRecord(e, s);
  cudaStreamWaitEvent(t, e);
  bump<<<4, 32, 0, s>>>(a);
  cudaStreamSynchronize(s);
  //@ assert a[7] == 8;
""")

  vercors should fail withCode "preFailed:perm" using silicon in "Two streams that wait for one event and write the same memory" cuda program("""  cudaEvent_t e;
  check(cudaEventCreate(&e));
  cudaMemcpyAsync(a, h, 128 * sizeof(int), cudaMemcpyHostToDevice, s);
  cudaEventRecord(e, s);
  cudaStreamWaitEvent(t, e);
  bump<<<4, 32, 0, t>>>(a);
  bump<<<4, 32, 0, s>>>(a);
""")

  // The event now marks a point in t, so the copy need not be done
  vercors should fail withCode "assignFieldFailed" using silicon in "Waiting for an event that another stream recorded again" cuda program("""  cudaEvent_t e;
  check(cudaEventCreate(&e));
  cudaMemcpyAsync(a, h, 128 * sizeof(int), cudaMemcpyHostToDevice, s);
  cudaEventRecord(e, s);
  cudaEventRecord(e, t);
  cudaEventSynchronize(e);
  h[0] = 1;
""")

  vercors should verify using silicon in "An event that is recorded again by another stream" cuda program("""  cudaEvent_t e;
  check(cudaEventCreate(&e));
  cudaMemcpyAsync(a, h, 128 * sizeof(int), cudaMemcpyHostToDevice, s);
  cudaEventRecord(e, s);
  cudaStreamWaitEvent(t, e);
  cudaEventRecord(e, t);
  cudaEventSynchronize(e);
  cudaStreamSynchronize(s);
  h[0] = 1;
""")

  // The stream only waits for the first record, so not for the kernel
  vercors should fail withCode "preFailed:perm" using silicon in "A stream that waited for an earlier record of an event" cuda program("""  cudaEvent_t e;
  check(cudaEventCreate(&e));
  cudaMemcpyAsync(a, h, 128 * sizeof(int), cudaMemcpyHostToDevice, s);
  cudaEventRecord(e, s);
  cudaStreamWaitEvent(t, e);
  bump<<<4, 32, 0, s>>>(a);
  cudaEventRecord(e, s);
  bump<<<4, 32, 0, t>>>(a);
""")

  vercors should verify using silicon in "A stream that waits for both records of an event" cuda program("""  cudaEvent_t e;
  check(cudaEventCreate(&e));
  cudaMemcpyAsync(a, h, 128 * sizeof(int), cudaMemcpyHostToDevice, s);
  cudaEventRecord(e, s);
  cudaStreamWaitEvent(t, e);
  bump<<<4, 32, 0, s>>>(a);
  cudaEventRecord(e, s);
  cudaStreamWaitEvent(t, e);
  bump<<<4, 32, 0, t>>>(a);
""")

  // A GPU can read the source of a small copy before the earlier work of the
  // default stream is done, also when s is a blocking stream
  vercors should fail withCode "preFailed:perm" using silicon in "A copy from memory that the default stream still writes" cuda program("""  cudaMemcpyAsync(a, h, 128 * sizeof(int), cudaMemcpyHostToDevice, s);
  cudaStreamSynchronize(s);
  cudaMemcpyAsync(h, a, 128 * sizeof(int), cudaMemcpyDeviceToHost, 0);
  cudaMemcpyAsync(a, h, 128 * sizeof(int), cudaMemcpyHostToDevice, s);
""")

  vercors should verify using silicon in "A copy from memory that the default stream wrote" cuda program("""  cudaMemcpyAsync(a, h, 128 * sizeof(int), cudaMemcpyHostToDevice, s);
  cudaStreamSynchronize(s);
  cudaMemcpyAsync(h, a, 128 * sizeof(int), cudaMemcpyDeviceToHost, 0);
  cudaStreamSynchronize(0);
  cudaMemcpyAsync(a, h, 128 * sizeof(int), cudaMemcpyHostToDevice, s);
""")

  // Another pointer to the array is given to the stream
  vercors should fail withCode "streamUsesLocal" using silicon in "A local array that a stream uses through another pointer" cuda program("""  {
    int l[128];
    int *p = l;
    cudaMemcpyAsync(p, a, 128 * sizeof(int), cudaMemcpyDeviceToHost, s);
  }
""")

  // cudaMemcpy to the device may return before the device memory is written, and
  // a non-blocking stream does not wait for that
  vercors should fail withCode "preFailed:perm" using silicon in "Work on a non-blocking stream after a synchronous copy" cuda program("""  cudaStream_t n;
  check(cudaStreamCreateWithFlags(&n, cudaStreamNonBlocking));
  cudaMemcpy(a, h, 128 * sizeof(int), cudaMemcpyHostToDevice);
  inc<<<4, 32, 0, n>>>(a, b);
""")

  vercors should verify using silicon in "Work on a non-blocking stream after a synchronous copy and synchronisation" cuda program("""  cudaStream_t n;
  check(cudaStreamCreateWithFlags(&n, cudaStreamNonBlocking));
  cudaMemcpy(a, h, 128 * sizeof(int), cudaMemcpyHostToDevice);
  h[0] = 3; // the source is read
  cudaDeviceSynchronize();
  inc<<<4, 32, 0, n>>>(a, b);
  cudaStreamSynchronize(n);
  //@ assert b[7] == 8;
""")

  // The host can access managed memory, so a launch is asynchronous
  vercors should verify using silicon in "Managed memory" cuda program("""  /*@unique<1>*/ int *m;
  check(cudaMallocManaged(&m, 128 * sizeof(int)));
  m[5] = 1;
  bump<<<4, 32>>>(m);
  cudaDeviceSynchronize();
  //@ assert m[5] == 2;
  m[5] = 3;
""")

  vercors should fail withCode "assignFieldFailed" using silicon in "Managed memory without synchronisation" cuda program("""  /*@unique<1>*/ int *m;
  check(cudaMallocManaged(&m, 128 * sizeof(int)));
  bump<<<4, 32>>>(m);
  m[5] = 3;
""")

  // Transfer-compute overlap: the GPU computes on one buffer while the next
  // chunk is copied to the other
  vercors should verify using silicon example "concepts/gpgpu/cuda_double_buffer.cu"
  // The same, with the copy of a chunk in a function of its own
  vercors should verify using silicon example "concepts/gpgpu/cuda_double_buffer_functions.cu"

  private lazy val doubleBuffer: String = Files
    .readString(Paths.get("examples/concepts/gpgpu/cuda_double_buffer.cu"))

  private def changed(from: String, to: String): String = {
    assert(doubleBuffer.contains(from))
    doubleBuffer.replace(from, to)
  }

  vercors should fail withCode "preFailed:perm" using silicon in "Double buffering that copies to the buffer in use" cuda
    changed("cudaMemcpyAsync(next,", "cudaMemcpyAsync(current,")

  vercors should fail withCode "notMaintained:perm" using silicon in "Double buffering that does not wait for the copy" cuda
    changed("    check(cudaStreamSynchronize(copy));\n", "")

  vercors should fail withCode "notMaintained:perm" using silicon in "Double buffering that does not wait for the kernel" cuda
    changed("    check(cudaStreamSynchronize(compute));\n", "")

  // The kind of a stream from elsewhere is unknown: it may be a non-blocking one
  vercors should fail withCode "preFailed:perm" using silicon in "Work on an unknown stream after a synchronous copy" cuda
"""
#include <cuda_runtime.h>
#include <stdlib.h>
/*@
  kernel_dim 1;
  context_everywhere a != NULL && \pointer_length(a) == 32;
  context blockDim.x == 32 && gridDim.x == 1;
  context Perm({:a[\gtid]:}, write);
@*/
__global__ void k(int* a) { a[threadIdx.x] = 1; }

/*@
  requires cuda_assume_copies_succeed() && cuda_assume_launch_succeeds();
  requires s > 0 ** cuda_stream(s);
  requires d != NULL && \pointer_length(d) == 32 && h != NULL && \pointer_length(h) == 32;
  requires (\forall* int i; 0 <= i && i < 32; Perm({:d[i]:}, write));
  requires (\forall* int i; 0 <= i && i < 32; Perm({:h[i]:}, write));
@*/
void f(cudaStream_t s, /*@ device @*/ int* d, int* h) {
  cudaMemcpy(d, h, 32 * sizeof(int), cudaMemcpyHostToDevice);
  k<<<1, 32, 0, s>>>(d);
}
"""

  // Without the synchronisation, the host reads memory that the kernel writes
  vercors should fail withCode "ptrPerm" using silicon in "Mapped memory that is not always synchronised" cuda
"""
#include <cuda_runtime.h>
#include <stdlib.h>
/*@
  kernel_dim 1;
  context_everywhere a != NULL && \pointer_length(a) == 32;
  context blockDim.x == 32 && gridDim.x == 1;
  context Perm({:a[\gtid]:}, write);
@*/
__global__ void k(int* a) { a[threadIdx.x] = 1; }
//@ requires cuda_assume_alloc_succeeds() && cuda_assume_mapped_memory() && cuda_assume_launch_succeeds() && cuda_assume_streams_succeed();
int main(int argc, char** argv) {
  int* h;
  int* d;
  cudaHostAlloc((void**)&h, 32 * sizeof(int), cudaHostAllocMapped);
  cudaHostGetDevicePointer((void**)&d, (void*)h, 0);
  k<<<1, 32>>>(d);
  if (argc > 1) cudaDeviceSynchronize();
  int x = h[7];
  return 0;
}
"""

  vercors should verify using silicon in "Mapped memory with synchronisation" cuda
"""
#include <cuda_runtime.h>
#include <stdlib.h>
/*@
  kernel_dim 1;
  context_everywhere a != NULL && \pointer_length(a) == 32;
  context blockDim.x == 32 && gridDim.x == 1;
  context Perm({:a[\gtid]:}, write);
@*/
__global__ void k(int* a) { a[threadIdx.x] = 1; }
//@ requires cuda_assume_alloc_succeeds() && cuda_assume_mapped_memory() && cuda_assume_launch_succeeds() && cuda_assume_streams_succeed();
int main(int argc, char** argv) {
  int* h;
  int* d;
  cudaHostAlloc((void**)&h, 32 * sizeof(int), cudaHostAllocMapped);
  cudaHostGetDevicePointer((void**)&d, (void*)h, 0);
  k<<<1, 32>>>(d);
  cudaDeviceSynchronize();
  int x = h[7];
  return 0;
}
"""

  vercors should fail withCode "ptrPerm" using silicon in "A synchronous copy within managed memory" cuda
"""
#include <cuda_runtime.h>
#include <stdlib.h>
/*@
  kernel_dim 1;
  context_everywhere a != NULL && \pointer_length(a) == 32;
  context blockDim.x == 32 && gridDim.x == 1;
  context Perm({:a[\gtid]:}, write);
@*/
__global__ void k(int* a) { a[threadIdx.x] = 1; }

//@ requires cuda_assume_alloc_succeeds() && cuda_assume_copies_succeed();
int main() {
  int* m;
  cudaMallocManaged(&m, 64 * sizeof(int));
  cudaMemcpy(m, m + 32, 32 * sizeof(int), cudaMemcpyHostToDevice);
  int x = m[0];
  return 0;
}
"""

  // The caller cannot keep what it knew about the event
  vercors should fail withCode "assignFieldFailed" using silicon in "An event that a called function records again" cuda
"""
#include <cuda_runtime.h>
#include <stdlib.h>
/*@
  requires cuda_assume_copies_succeed() && cuda_assume_streams_succeed();
  context t > 0 ** cuda_stream(t) ** e > 0;
  context Perm(cuda_event_record(e)[0], write);
@*/
void again(cudaEvent_t e, cudaStream_t t) {
  cudaEventRecord(e, t);
}

/*@
  requires cuda_assume_alloc_succeeds() && cuda_assume_copies_succeed() && cuda_assume_streams_succeed();
@*/
int main() {
  int* h;
  /*@unique<1>*/ int* a;
  cudaMallocHost(&h, 32 * sizeof(int));
  cudaMalloc(&a, 32 * sizeof(int));
  h[0] = 1;
  cudaStream_t s;
  cudaStreamCreate(&s);
  cudaStream_t t;
  cudaStreamCreate(&t);
  cudaEvent_t e;
  cudaEventCreate(&e);
  cudaMemcpyAsync(a, h, 32 * sizeof(int), cudaMemcpyHostToDevice, s);
  cudaEventRecord(e, s);
  again(e, t);
  cudaEventSynchronize(e);
  h[0] = 1;
  return 0;
}
"""

  // More than write must not become an inconsistent state, where all verifies
  vercors should fail withCode "preFailed:false" using silicon in "A launch that needs more than there can be" cuda
"""
#include <cuda_runtime.h>
/*@
  kernel_dim 1;
  context blockDim.x == 32 && gridDim.x == 1;
  context_everywhere a != NULL && \pointer_length(a) == 32;
  context_everywhere f > 0;
  context Perm({:a[\gtid]:}, f * write);
@*/
__global__ void k(/*@unique<1>*/ int* a, int f) { }

/*@
  requires cuda_assume_alloc_succeeds() && cuda_assume_launch_succeeds() && cuda_assume_streams_succeed();
@*/
int main() {
  /*@unique<1>*/ int* a;
  cudaMalloc(&a, 32 * sizeof(int));
  cudaStream_t s;
  cudaStreamCreate(&s);
  k<<<1, 32, 0, s>>>(a, 2);
  return 0;
}
"""

  // The host uses the postcondition before the kernel is done, so launched
  // kernels must terminate
  vercors should fail withCode "loopTerminationFailed" using silicon in "A launched kernel with a loop that may not terminate" cuda
"""
#include <cuda_runtime.h>
/*@
  kernel_dim 1;
  context blockDim.x == 32 && gridDim.x == 1;
  context_everywhere a != NULL && \pointer_length(a) == 32;
  context Perm({:a[\gtid]:}, write);
@*/
__global__ void k(int* a) {
  /*@
    loop_invariant 0 <= i && i <= 10;
    loop_invariant Perm(a[\gtid], write);
  @*/
  for (int i = 0; i < 10; i++) a[threadIdx.x] = i;
}

/*@
  requires cuda_assume_alloc_succeeds() && cuda_assume_launch_succeeds() && cuda_assume_streams_succeed();
@*/
int main() {
  int* a;
  cudaMalloc(&a, 32 * sizeof(int));
  cudaStream_t s;
  cudaStreamCreate(&s);
  k<<<1, 32, 0, s>>>(a);
  return 0;
}
"""

  vercors should verify using silicon in "A launched kernel with a loop that terminates" cuda
"""
#include <cuda_runtime.h>
/*@
  kernel_dim 1;
  context blockDim.x == 32 && gridDim.x == 1;
  context_everywhere a != NULL && \pointer_length(a) == 32;
  context Perm({:a[\gtid]:}, write);
@*/
__global__ void k(int* a) {
  /*@
    loop_invariant 0 <= i && i <= 10;
    loop_invariant Perm(a[\gtid], write);
    decreases 10 - i;
  @*/
  for (int i = 0; i < 10; i++) a[threadIdx.x] = i;
}

/*@
  requires cuda_assume_alloc_succeeds() && cuda_assume_launch_succeeds() && cuda_assume_streams_succeed();
@*/
int main() {
  int* a;
  cudaMalloc(&a, 32 * sizeof(int));
  cudaStream_t s;
  cudaStreamCreate(&s);
  k<<<1, 32, 0, s>>>(a);
  return 0;
}
"""

  vercors should verify using silicon in "A kernel that is not launched does not have to terminate" cuda
"""
#include <cuda_runtime.h>
/*@
  kernel_dim 1;
  context blockDim.x == 32 && gridDim.x == 1;
  context_everywhere a != NULL && \pointer_length(a) == 32;
  context Perm({:a[\gtid]:}, write);
@*/
__global__ void k(int* a) {
  /*@
    loop_invariant 0 <= i && i <= 10;
    loop_invariant Perm(a[\gtid], write);
  @*/
  for (int i = 0; i < 10; i++) a[threadIdx.x] = i;
}
"""

  vercors should error withCode "streamUsesLocal" in "The address of a parameter that is given to a stream" cuda
"""
// vercors-only: nvcc does not see that the copy may read v too late
#include <cuda_runtime.h>
#include <stdlib.h>
/*@
  kernel_dim 1;
  context_everywhere a != NULL && \pointer_length(a) == 32;
  context blockDim.x == 32 && gridDim.x == 1;
  context Perm({:a[\gtid]:}, write);
@*/
__global__ void k(int* a) { a[threadIdx.x] = 1; }

/*@
  requires cuda_assume_copies_succeed();
  requires s > 0 ** cuda_stream(s);
  requires d != NULL && \pointer_length(d) == 32;
  requires (\forall* int i; 0 <= i && i < 32; Perm({:d[i]:}, write));
@*/
void f(cudaStream_t s, /*@ device @*/ int* d, int v) {
  cudaMemcpyAsync(d, &v, 1 * sizeof(int), cudaMemcpyHostToDevice, s);
}
"""

  // The locations are only different because of the sizes of the blocks
  vercors should verify using silicon in "A kernel with two dimensions on a stream" cuda """
#include <cuda_runtime.h>
/*@
  kernel_dim 2;
  context blockDim.x == 8 && blockDim.y == 8 && gridDim.x == 4 && gridDim.y == 2;
  context_everywhere a != NULL && \pointer_length(a) == 512;
  context Perm({:a[(blockIdx.y * 8 + threadIdx.y) * 32 + blockIdx.x * 8 + threadIdx.x]:}, write);
@*/
__global__ void fill(int *a) {
  int x = blockIdx.x * 8 + threadIdx.x;
  int y = blockIdx.y * 8 + threadIdx.y;
  a[y * 32 + x] = 0;
}

/*@
  requires cuda_assume_alloc_succeeds() && cuda_assume_copies_succeed();
  requires cuda_assume_launch_succeeds() && cuda_assume_streams_succeed();
@*/
int main() {
  int *a;
  cudaStream_t s;
  cudaMalloc(&a, 512 * sizeof(int));
  cudaStreamCreate(&s);
  dim3 threads(8, 8);
  dim3 grid(4, 2);
  fill<<<grid, threads, 0, s>>>(a);
  fill<<<grid, threads, 0, s>>>(a);
  cudaStreamSynchronize(s);
  cudaFree(a);
  return 0;
}
"""

  // A copy or a memset that fails may have changed a part of the memory
  vercors should fail withCode "preFailed:false" using silicon in "The destination of a copy that failed is unknown" cuda """
// vercors-only: the call does not fail on a GPU
#include <cuda_runtime.h>
#include <stdlib.h>
#include <assert.h>
//@ requires cuda_assume_alloc_succeeds();
int main() {
  /*@unique<1>*/ int *h;
  /*@unique<2>*/ int *d;
  cudaMallocHost(&h, 32 * sizeof(int));
  cudaMalloc(&d, 32 * sizeof(int));
  if (cudaMemset(d, 0, 32 * sizeof(int)) != cudaSuccess) return 1;
  h[7] = 5;
  if (cudaMemcpy(h, d, 32 * sizeof(int), cudaMemcpyDeviceToHost) != cudaSuccess) {
    assert(h[7] == 5);
  }
  return 0;
}
"""

  vercors should fail withCode "assertFailed:false" using silicon in "Memory after a memset that failed is unknown" cuda """
// vercors-only: the call does not fail on a GPU
#include <cuda_runtime.h>
#include <stdlib.h>
#include <assert.h>
//@ requires cuda_assume_alloc_succeeds();
int main() {
  /*@unique<1>*/ int *h;
  /*@unique<2>*/ int *d;
  cudaMallocHost(&h, 32 * sizeof(int));
  cudaMalloc(&d, 32 * sizeof(int));
  if (cudaMemset(d, 0, 32 * sizeof(int)) != cudaSuccess) return 1;
  h[7] = 5;
  if (cudaMemset(d, 0, 32 * sizeof(int)) != cudaSuccess) {
    //@ assert d[7] == 0;
  }
  return 0;
}
"""

  vercors should verify using silicon in "After a copy that failed, the source is the same and all memory can be freed" cuda """
#include <cuda_runtime.h>
#include <stdlib.h>
#include <assert.h>
//@ requires cuda_assume_alloc_succeeds();
int main() {
  /*@unique<1>*/ int *h;
  /*@unique<2>*/ int *d;
  cudaMallocHost(&h, 32 * sizeof(int));
  cudaMalloc(&d, 32 * sizeof(int));
  if (cudaMemset(d, 0, 32 * sizeof(int)) != cudaSuccess) return 1;
  h[7] = 5;
  if (cudaMemcpy(d, h, 32 * sizeof(int), cudaMemcpyHostToDevice) != cudaSuccess) {
    assert(h[7] == 5);
    cudaFree(d);
    cudaFreeHost(h);
    return 1;
  }
  return 0;
}
"""

  vercors should verify using silicon in "A copy that fails when it is given to a stream does not start" cuda """
#include <cuda_runtime.h>
#include <stdlib.h>
#include <assert.h>
//@ requires cuda_assume_alloc_succeeds();
int main() {
  /*@unique<1>*/ int *h;
  /*@unique<2>*/ int *d;
  cudaMallocHost(&h, 32 * sizeof(int));
  cudaMalloc(&d, 32 * sizeof(int));
  if (cudaMemset(d, 0, 32 * sizeof(int)) != cudaSuccess) return 1;
  h[7] = 5;
  cudaStream_t s;
  if (cudaStreamCreate(&s) != cudaSuccess) return 1;
  if (cudaDeviceSynchronize() != cudaSuccess) return 1;
  if (cudaMemcpyAsync(h, d, 32 * sizeof(int), cudaMemcpyDeviceToHost, s) != cudaSuccess) {
    assert(h[7] == 5);
    return 1;
  }
  if (cudaStreamSynchronize(s) != cudaSuccess) return 1;
  assert(h[7] == 0);
  return 0;
}
"""

  // The synchronisation only fails because the copy failed
  vercors should fail withCode "ptrPerm" using silicon in "The destination of a copy that fails on a stream stays with the stream" cuda """
// vercors-only: the call does not fail on a GPU
#include <cuda_runtime.h>
#include <stdlib.h>
#include <assert.h>
//@ requires cuda_assume_alloc_succeeds() && cuda_assume_streams_succeed();
int main() {
  /*@unique<1>*/ int *h;
  /*@unique<2>*/ int *d;
  cudaMallocHost(&h, 32 * sizeof(int));
  cudaMalloc(&d, 32 * sizeof(int));
  h[7] = 5;
  cudaStream_t s;
  cudaStreamCreate(&s);
  cudaDeviceSynchronize();
  cudaError_t given = cudaMemcpyAsync(h, d, 32 * sizeof(int), cudaMemcpyDeviceToHost, s);
  cudaError_t done = cudaStreamSynchronize(s);
  if (given == cudaSuccess && done != cudaSuccess) {
    assert(h[7] == 5);
  }
  return 0;
}
"""

  vercors should fail withCode "preFailed:false" using silicon in "A copy in a direction that does not exist" cuda """
// vercors-only: the copy fails at run time
#include <cuda_runtime.h>
#include <stdlib.h>
#include <assert.h>
//@ requires cuda_assume_alloc_succeeds();
int main() {
  /*@unique<1>*/ int *h;
  /*@unique<2>*/ int *d;
  cudaMallocHost(&h, 32 * sizeof(int));
  cudaMalloc(&d, 32 * sizeof(int));
  if (cudaMemset(d, 0, 32 * sizeof(int)) != cudaSuccess) return 1;
  h[7] = 5;
  cudaMemcpy(d, h, 32 * sizeof(int), (cudaMemcpyKind) 7);
  return 0;
}
"""

  vercors should verify using silicon in "A program can compare with any error code" cuda """
#include <cuda_runtime.h>
#include <stdlib.h>
#include <assert.h>
//@ requires cuda_assume_alloc_succeeds();
int main() {
  /*@unique<1>*/ int *h;
  /*@unique<2>*/ int *d;
  cudaMallocHost(&h, 32 * sizeof(int));
  cudaMalloc(&d, 32 * sizeof(int));
  if (cudaMemset(d, 0, 32 * sizeof(int)) != cudaSuccess) return 1;
  h[7] = 5;
  cudaError_t e = cudaMemcpy(d, h, 32 * sizeof(int), cudaMemcpyHostToDevice);
  if (e == cudaErrorNoDevice || e == cudaErrorIllegalAddress) return 2;
  return 0;
}
"""

  vercors should fail withCode "ptrPerm" using silicon in "A synchronous copy within the device does not wait for the default stream" cuda """
// vercors-only: has a race
#include <cuda_runtime.h>
#include <stdlib.h>
#include <assert.h>
//@ ensures status == 0;
//@ exits \exit_status == 1;
void check(cudaError_t status) { if (status != cudaSuccess) exit(1); }

/*@ requires n > 0 && n <= 1000 && z >= 0 && z <= n; @*/
//@ exits \exit_status == 1;
void run(int n, int z) {
  /*@unique<3>*/ int *h;
  /*@unique<5>*/ int *p;
  /*@unique<6>*/ int *q;
  /*@unique<1>*/ int *a;
  /*@unique<2>*/ int *b;
  /*@unique<4>*/ int *c;
  cudaStream_t s;
  check(cudaStreamCreate(&s));
  check(cudaMallocHost(&h, n * sizeof(int)));
  check(cudaMallocHost(&p, n * sizeof(int)));
  check(cudaMallocHost(&q, n * sizeof(int)));
  check(cudaMalloc(&a, n * sizeof(int)));
  check(cudaMalloc(&b, n * sizeof(int)));
  check(cudaMalloc(&c, n * sizeof(int)));
  check(cudaMemset(a, 0, n * sizeof(int)));
  check(cudaMemcpyAsync(h, a, n * sizeof(int), cudaMemcpyDeviceToHost, 0));
  check(cudaMemcpy(c, b, n * sizeof(int), cudaMemcpyDeviceToDevice));
  assert(h[0] == 0);
}
//@ exits \exit_status == 1;
int main() { run(4, 0); return 0; }
"""

  vercors should fail withCode "ptrPerm" using silicon in "A synchronous copy that may be empty does not wait for the default stream" cuda """
// vercors-only: has a race
#include <cuda_runtime.h>
#include <stdlib.h>
#include <assert.h>
//@ ensures status == 0;
//@ exits \exit_status == 1;
void check(cudaError_t status) { if (status != cudaSuccess) exit(1); }

/*@ requires n > 0 && n <= 1000 && z >= 0 && z <= n; @*/
//@ exits \exit_status == 1;
void run(int n, int z) {
  /*@unique<3>*/ int *h;
  /*@unique<5>*/ int *p;
  /*@unique<6>*/ int *q;
  /*@unique<1>*/ int *a;
  /*@unique<2>*/ int *b;
  /*@unique<4>*/ int *c;
  cudaStream_t s;
  check(cudaStreamCreate(&s));
  check(cudaMallocHost(&h, n * sizeof(int)));
  check(cudaMallocHost(&p, n * sizeof(int)));
  check(cudaMallocHost(&q, n * sizeof(int)));
  check(cudaMalloc(&a, n * sizeof(int)));
  check(cudaMalloc(&b, n * sizeof(int)));
  check(cudaMalloc(&c, n * sizeof(int)));
  check(cudaMemset(a, 0, n * sizeof(int)));
  check(cudaMemcpyAsync(h, a, n * sizeof(int), cudaMemcpyDeviceToHost, 0));
  check(cudaMemcpy(p, b, z * sizeof(int), cudaMemcpyDeviceToHost));
  assert(h[0] == 0);
}
//@ exits \exit_status == 1;
int main() { run(4, 0); return 0; }
"""

  vercors should verify using silicon in "A synchronous copy to the host waits for the default stream" cuda """
#include <cuda_runtime.h>
#include <stdlib.h>
#include <assert.h>
//@ ensures status == 0;
//@ exits \exit_status == 1;
void check(cudaError_t status) { if (status != cudaSuccess) exit(1); }

/*@ requires n > 0 && n <= 1000 && z >= 0 && z <= n; @*/
//@ exits \exit_status == 1;
void run(int n, int z) {
  /*@unique<3>*/ int *h;
  /*@unique<5>*/ int *p;
  /*@unique<6>*/ int *q;
  /*@unique<1>*/ int *a;
  /*@unique<2>*/ int *b;
  /*@unique<4>*/ int *c;
  cudaStream_t s;
  check(cudaStreamCreate(&s));
  check(cudaMallocHost(&h, n * sizeof(int)));
  check(cudaMallocHost(&p, n * sizeof(int)));
  check(cudaMallocHost(&q, n * sizeof(int)));
  check(cudaMalloc(&a, n * sizeof(int)));
  check(cudaMalloc(&b, n * sizeof(int)));
  check(cudaMalloc(&c, n * sizeof(int)));
  check(cudaMemset(a, 0, n * sizeof(int)));
  check(cudaMemcpyAsync(h, a, n * sizeof(int), cudaMemcpyDeviceToHost, 0));
  check(cudaMemcpy(p, b, n * sizeof(int), cudaMemcpyDeviceToHost));
  assert(h[0] == 0);
}
//@ exits \exit_status == 1;
int main() { run(4, 0); return 0; }
"""

  vercors should verify using silicon in "A synchronous copy between host memory waits for the default stream" cuda """
#include <cuda_runtime.h>
#include <stdlib.h>
#include <assert.h>
//@ ensures status == 0;
//@ exits \exit_status == 1;
void check(cudaError_t status) { if (status != cudaSuccess) exit(1); }

/*@ requires n > 0 && n <= 1000 && z >= 0 && z <= n; @*/
//@ exits \exit_status == 1;
void run(int n, int z) {
  /*@unique<3>*/ int *h;
  /*@unique<5>*/ int *p;
  /*@unique<6>*/ int *q;
  /*@unique<1>*/ int *a;
  /*@unique<2>*/ int *b;
  /*@unique<4>*/ int *c;
  cudaStream_t s;
  check(cudaStreamCreate(&s));
  check(cudaMallocHost(&h, n * sizeof(int)));
  check(cudaMallocHost(&p, n * sizeof(int)));
  check(cudaMallocHost(&q, n * sizeof(int)));
  check(cudaMalloc(&a, n * sizeof(int)));
  check(cudaMalloc(&b, n * sizeof(int)));
  check(cudaMalloc(&c, n * sizeof(int)));
  check(cudaMemset(a, 0, n * sizeof(int)));
  check(cudaMemcpyAsync(h, a, n * sizeof(int), cudaMemcpyDeviceToHost, 0));
  check(cudaMemcpy(p, q, n * sizeof(int), cudaMemcpyHostToHost));
  assert(h[0] == 0);
}
//@ exits \exit_status == 1;
int main() { run(4, 0); return 0; }
"""

  vercors should verify using silicon in "Work of a blocking stream after work of the default stream" cuda """
#include <cuda_runtime.h>
#include <stdlib.h>
//@ ensures status == 0;
//@ exits \exit_status == 1;
void check(cudaError_t status) { if (status != cudaSuccess) exit(1); }
/*@
  extract_body
  kernel_dim 1;
  context blockDim.x == 32 && n == 32 * gridDim.x;
  context_everywhere a != NULL && \pointer_length(a) == n;
  context Perm({:a[\gtid]:}, write);
@*/
__global__ void k(/*@unique<1>*/ int *a, int n) {
  a[blockIdx.x * blockDim.x + threadIdx.x] = 1;
}
/*@ requires blocks > 0 && blocks <= 1000; @*/
//@ exits \exit_status == 1;
void run(int blocks) {
  int n = 32 * blocks;
  /*@unique<1>*/ int *a;
  cudaStream_t s; cudaStream_t t;
  check(cudaStreamCreate(&s));
  check(cudaStreamCreate(&t));
  check(cudaMalloc(&a, n * sizeof(int)));
  k<<<blocks, 32, 0, s>>>(a, n);
  check(cudaGetLastError());
  k<<<blocks, 32>>>(a, n);
  check(cudaGetLastError());
  k<<<blocks, 32, 0, t>>>(a, n);
}
//@ exits \exit_status == 1;
int main() { run(4); return 0; }
"""

  vercors should fail withCode "preFailed:perm" using silicon in "Work of a blocking stream after a launch on the default stream that may fail" cuda """
#include <cuda_runtime.h>
#include <stdlib.h>
//@ ensures status == 0;
//@ exits \exit_status == 1;
void check(cudaError_t status) { if (status != cudaSuccess) exit(1); }
/*@
  extract_body
  kernel_dim 1;
  context blockDim.x == 32 && n == 32 * gridDim.x;
  context_everywhere a != NULL && \pointer_length(a) == n;
  context Perm({:a[\gtid]:}, write);
@*/
__global__ void k(/*@unique<1>*/ int *a, int n) {
  a[blockIdx.x * blockDim.x + threadIdx.x] = 1;
}
/*@ requires blocks > 0 && blocks <= 1000; @*/
//@ exits \exit_status == 1;
void run(int blocks) {
  int n = 32 * blocks;
  /*@unique<1>*/ int *a;
  cudaStream_t s; cudaStream_t t;
  check(cudaStreamCreate(&s));
  check(cudaStreamCreate(&t));
  check(cudaMalloc(&a, n * sizeof(int)));
  k<<<blocks, 32, 0, s>>>(a, n);
  check(cudaGetLastError());
  k<<<blocks, 32>>>(a, n);
  
  k<<<blocks, 32, 0, t>>>(a, n);
}
//@ exits \exit_status == 1;
int main() { run(4); return 0; }
"""

  vercors should verify using silicon in "A kernel on a blocking stream after a memset" cuda """
#include <cuda_runtime.h>
#include <stdlib.h>
//@ ensures status == 0;
//@ exits \exit_status == 1;
void check(cudaError_t status) { if (status != cudaSuccess) exit(1); }
/*@
  extract_body
  kernel_dim 1;
  context blockDim.x == 32 && n == 32 * gridDim.x;
  context_everywhere a != NULL && \pointer_length(a) == n;
  context Perm({:a[\gtid]:}, write);
@*/
__global__ void k(/*@unique<1>*/ int *a, int n) {
  a[blockIdx.x * blockDim.x + threadIdx.x] = 1;
}
/*@ requires blocks > 0 && blocks <= 1000; @*/
//@ exits \exit_status == 1;
void run(int blocks) {
  int n = 32 * blocks;
  /*@unique<1>*/ int *a;
  cudaStream_t s; cudaStream_t t;
  check(cudaStreamCreate(&s));
  check(cudaStreamCreate(&t));
  check(cudaMalloc(&a, n * sizeof(int)));
  check(cudaMemset(a, 0, n * sizeof(int)));
  check(cudaGetLastError());
  k<<<blocks, 32, 0, t>>>(a, n);
}
//@ exits \exit_status == 1;
int main() { run(4); return 0; }
"""

  vercors should fail withCode "ptrPerm" using silicon in "A copy to the device of zero bytes does not wait, with a non-blocking stream" cuda """
// vercors-only: fails at run time
#include <cuda_runtime.h>
#include <stdlib.h>
#include <string.h>
#include <assert.h>
//@ ensures status == 0;
//@ exits \exit_status == 1;
void check(cudaError_t status) { if (status != cudaSuccess) exit(1); }
/*@ requires n > 0 && n <= 50000000 && z >= 0 && z <= n; @*/
//@ exits \exit_status == 1;
void run(int n, int z) {
  /*@unique<3>*/ int *h;
  /*@unique<1>*/ int *a;
  /*@unique<2>*/ int *c;
  cudaStream_t s;
  check(cudaStreamCreateWithFlags(&s, cudaStreamNonBlocking));
  check(cudaMallocHost(&h, n * sizeof(int)));
  check(cudaMalloc(&a, n * sizeof(int)));
  check(cudaMalloc(&c, n * sizeof(int)));
  h[0] = 5;
  check(cudaMemset(a, 0, n * sizeof(int)));
  check(cudaMemcpyAsync(h, a, n * sizeof(int), cudaMemcpyDeviceToHost, 0));
  check(cudaMemcpy(c, h, z * sizeof(int), cudaMemcpyHostToDevice));
  assert(h[0] == 0);
}
//@ exits \exit_status == 1;
int main() { run(50000000, 0); return 0; }
"""

  vercors should fail withCode "preFailed:perm" using silicon in "A copy of kind cudaMemcpyDefault does not give back host memory" cuda """
// vercors-only: fails at run time
#include <cuda_runtime.h>
#include <stdlib.h>
#include <string.h>
#include <assert.h>
//@ ensures status == 0;
//@ exits \exit_status == 1;
void check(cudaError_t status) { if (status != cudaSuccess) exit(1); }
/*@ requires n > 0 && n <= 50000000 && z >= 0 && z <= n; @*/
//@ exits \exit_status == 1;
void run(int n, int z) {
  /*@unique<3>*/ int *h;
  /*@unique<1>*/ int *a;
  /*@unique<2>*/ int *c;
  cudaStream_t s;
  check(cudaStreamCreate(&s));
  check(cudaMallocHost(&h, n * sizeof(int)));
  check(cudaMalloc(&a, n * sizeof(int)));
  check(cudaMalloc(&c, n * sizeof(int)));
  h[0] = 5;
  check(cudaMemset(a, 0, n * sizeof(int)));
  check(cudaMemcpyAsync(h, a, n * sizeof(int), cudaMemcpyDeviceToHost, 0));
  check(cudaMemcpy(c, h, z * sizeof(int), cudaMemcpyDefault));
  assert(h[0] == 0);
}
//@ exits \exit_status == 1;
int main() { run(50000000, 0); return 0; }
"""

  vercors should fail withCode "preFailed:false" using silicon in "A copy that ends within an element" cuda """
// vercors-only: fails at run time
#include <cuda_runtime.h>
#include <stdlib.h>
#include <string.h>
#include <assert.h>
//@ ensures status == 0;
//@ exits \exit_status == 1;
void check(cudaError_t status) { if (status != cudaSuccess) exit(1); }
//@ exits \exit_status == 1;
int main() {
  /*@unique<1>*/ int *h;
  /*@unique<2>*/ int *a;
  check(cudaMallocHost(&h, 32 * sizeof(int)));
  check(cudaMalloc(&a, 32 * sizeof(int)));
  check(cudaMemset(a, 0, 32 * sizeof(int)));
  h[1] = 5;
  check(cudaMemcpy(h, a, 6, cudaMemcpyDeviceToHost));
  assert(h[1] == 5);
  return 0;
}
"""

  vercors should fail withCode "preFailed:perm" using silicon in "Work in a function that is declared first and defined later" cuda """
// vercors-only: fails at run time
#include <cuda_runtime.h>
#include <stdlib.h>
#include <string.h>
#include <assert.h>
//@ ensures status == 0;
//@ exits \exit_status == 1;
void check(cudaError_t status) { if (status != cudaSuccess) exit(1); }
/*@
  extract_body
  kernel_dim 1;
  context blockDim.x == 32 && gridDim.x == 4;
  context_everywhere a != NULL && \pointer_length(a) == 128;
  context Perm({:a[\gtid]:}, write);
  ensures {:a[\gtid]:} == \old(a[\gtid]) + 1;
@*/
__global__ void bump(/*@unique<1>*/ int *a) {
  int i = blockIdx.x * blockDim.x + threadIdx.x;
  a[i] = a[i] + 1;
}

void again(/*@ device @*/ /*@unique<1>*/ int *a, int *g, cudaStream_t s);

/*@
  requires cuda_assume_alloc_succeeds() && cuda_assume_copies_succeed();
  requires cuda_assume_launch_succeeds() && cuda_assume_streams_succeed();
@*/
int main() {
  int *g;
  /*@unique<1>*/ int *a;
  cudaMallocHost(&g, 128 * sizeof(int));
  cudaMalloc(&a, 128 * sizeof(int));
  cudaStream_t s;
  cudaStreamCreate(&s);
  cudaEvent_t e;
  cudaEventCreate(&e);
  cudaMemsetAsync(a, 0, 128 * sizeof(int), s);
  cudaMemcpyAsync(g, a, 128 * sizeof(int), cudaMemcpyDeviceToHost, s);
  cudaEventRecord(e, s);
  again(a, g, s);
  cudaEventSynchronize(e);
  assert(g[7] == 1);
  return 0;
}

/*@
  requires cuda_assume_copies_succeed() && cuda_assume_launch_succeeds();
  context s > 0 ** cuda_stream(s);
  context a != NULL && \pointer_length(a) == 128 && g != NULL && \pointer_length(g) == 128;
  context (\forall* int j; 0 <= j && j < 128; Perm({:\stream_view(s, a)[j]:}, write));
  context (\forall* int j; 0 <= j && j < 128; Perm({:\stream_view(s, g)[j]:}, write));
  requires (\forall int j; 0 <= j && j < 128; {:\stream_view(s, a)[j]:} == 0);
  ensures (\forall int j; 0 <= j && j < 128; {:\stream_view(s, g)[j]:} == 1);
@*/
void again(/*@ device @*/ /*@unique<1>*/ int *a, int *g, cudaStream_t s) {
  bump<<<4, 32, 0, s>>>(a);
  cudaMemcpyAsync(g, a, 128 * sizeof(int), cudaMemcpyDeviceToHost, s);
}
"""

  vercors should error withCode "wrongMemoryKind" in "memset on memory of the device" cuda """
// vercors-only: fails at run time
#include <cuda_runtime.h>
#include <stdlib.h>
#include <string.h>
#include <assert.h>
//@ ensures status == 0;
//@ exits \exit_status == 1;
void check(cudaError_t status) { if (status != cudaSuccess) exit(1); }
//@ exits \exit_status == 1;
int main() {
  int *a;
  check(cudaMalloc(&a, 32 * sizeof(int)));
  memset(a, 0, 32 * sizeof(int));
  return 0;
}
"""

  vercors should error withCode "wrongMemoryKind" in "Memory of the device for a function that is defined later" cuda """
// vercors-only: fails at run time
#include <cuda_runtime.h>
#include <stdlib.h>
#include <string.h>
#include <assert.h>
//@ ensures status == 0;
//@ exits \exit_status == 1;
void check(cudaError_t status) { if (status != cudaSuccess) exit(1); }
void set(int *p);
//@ exits \exit_status == 1;
int main() {
  int *a;
  check(cudaMalloc(&a, 32 * sizeof(int)));
  set(a);
  return 0;
}
//@ context p != NULL ** \pointer_length(p) >= 1 ** Perm(p[0], write);
void set(int *p) { p[0] = 1; }
"""

  vercors should error withCode "wrongMemoryKind" in "Memory of the device for a function for the host and the device" cuda """
// vercors-only: fails at run time
#include <cuda_runtime.h>
#include <stdlib.h>
#include <string.h>
#include <assert.h>
//@ ensures status == 0;
//@ exits \exit_status == 1;
void check(cudaError_t status) { if (status != cudaSuccess) exit(1); }
//@ context p != NULL ** \pointer_length(p) >= 1 ** Perm(p[0], write);
__host__ __device__ void set(int *p) { p[0] = 1; }
//@ exits \exit_status == 1;
int main() {
  int *a;
  check(cudaMalloc(&a, 32 * sizeof(int)));
  set(a);
  return 0;
}
"""

  vercors should error withCode "wrongMemoryKind" in "cudaFreeHost on memory of the device" cuda """
// vercors-only: fails at run time
#include <cuda_runtime.h>
#include <stdlib.h>
#include <string.h>
#include <assert.h>
//@ ensures status == 0;
//@ exits \exit_status == 1;
void check(cudaError_t status) { if (status != cudaSuccess) exit(1); }
//@ exits \exit_status == 1;
int main() {
  int *a;
  check(cudaMalloc(&a, 32 * sizeof(int)));
  cudaFreeHost(a);
  return 0;
}
"""

  vercors should fail withCode "ptrPerm" using silicon in "A kernel that writes pinned memory from a struct" cuda """
// vercors-only: fails at run time
#include <cuda_runtime.h>
#include <stdlib.h>
#include <string.h>
#include <assert.h>
//@ ensures status == 0;
//@ exits \exit_status == 1;
void check(cudaError_t status) { if (status != cudaSuccess) exit(1); }
/*@
  extract_body
  kernel_dim 1;
  context blockDim.x == 32 && gridDim.x == 1;
  context_everywhere a != NULL && \pointer_length(a) == 32;
  context Perm({:a[\gtid]:}, write);
  ensures {:a[\gtid]:} == 1;
@*/
__global__ void fill(int *a) { a[threadIdx.x] = 1; }
struct Buffer { int *data; };
//@ exits \exit_status == 1;
int main() {
  Buffer b;
  check(cudaMallocHost(&b.data, 32 * sizeof(int)));
  b.data[7] = 0;
  fill<<<1, 32>>>(b.data);
  check(cudaGetLastError());
  assert(b.data[7] == 1);
  return 0;
}
"""

  vercors should fail withCode "preFailed:perm" using silicon in "A stream from a function of another file may be non-blocking" cuda """
// vercors-only: fails at run time
#include <cuda_runtime.h>
#include <stdlib.h>
#include <string.h>
#include <assert.h>
//@ ensures status == 0;
//@ exits \exit_status == 1;
void check(cudaError_t status) { if (status != cudaSuccess) exit(1); }
/*@
  extract_body
  kernel_dim 1;
  context blockDim.x == 32 && n == 32 * gridDim.x;
  context_everywhere a != NULL && \pointer_length(a) == n;
  context Perm({:a[\gtid]:}, write);
  ensures {:a[\gtid]:} == 1;
@*/
__global__ void one(/*@unique<1>*/ int *a, int n) { a[blockIdx.x * blockDim.x + threadIdx.x] = 1; }

//@ ensures \result > 0 ** cuda_stream(\result);
cudaStream_t make_stream();

/*@ requires blocks > 0 && blocks <= 60000; @*/
//@ exits \exit_status == 1;
void run(int blocks) {
  int n = 32 * blocks;
  /*@unique<1>*/ int *a;
  /*@unique<2>*/ int *g;
  check(cudaMallocHost(&g, n * sizeof(int)));
  check(cudaMalloc(&a, n * sizeof(int)));
  cudaStream_t s = make_stream();
  check(cudaMemset(a, 0, n * sizeof(int)));
  one<<<blocks, 32, 0, s>>>(a, n);
  check(cudaGetLastError());
  check(cudaStreamSynchronize(s));
  check(cudaMemcpy(g, a, n * sizeof(int), cudaMemcpyDeviceToHost));
  assert(g[n - 1] == 1);
}
//@ exits \exit_status == 1;
int main() { run(20000); return 0; }
"""

  vercors should fail withCode "preFailed:false" using silicon in "The error of cudaSetDevice stays for cudaGetLastError" cuda """
// vercors-only: fails at run time
#include <cuda_runtime.h>
#include <stdlib.h>
#include <string.h>
#include <assert.h>
//@ ensures status == 0;
//@ exits \exit_status == 1;
void check(cudaError_t status) { if (status != cudaSuccess) exit(1); }
int main() {
  cudaSetDevice(99);
  cudaError_t e = cudaGetLastError();
  assert(e == cudaSuccess);
  return 0;
}
"""

  vercors should error withCode "divergentBarrier" in "A return before a barrier that depends on a local array" cuda """
// vercors-only: fails at run time
#include <cuda_runtime.h>
#include <stdlib.h>
#include <string.h>
#include <assert.h>
//@ ensures status == 0;
//@ exits \exit_status == 1;
void check(cudaError_t status) { if (status != cudaSuccess) exit(1); }
/*@
  kernel_dim 1;
  context blockDim.x == 32 && gridDim.x == 1;
  context_everywhere a != NULL && \pointer_length(a) == 32;
  context Perm({:a[\gtid]:}, write);
  requires threadIdx.x == 0 ==> Perm(s[0], write);
  ensures {:a[\gtid]:} == 1;
@*/
__global__ void k(int *a) {
  __shared__ int s[1];
  int x[1];
  x[0] = threadIdx.x;
  a[threadIdx.x] = 1;
  if (threadIdx.x == 0) s[0] = 0;
  if (x[0] == 0) return;
  /*@
    requires threadIdx.x == 0 ==> Perm(s[0], write);
    requires threadIdx.x == 0 ==> s[0] == 1;
    ensures Perm(s[0], write \ blockDim.x);
    ensures s[0] == 1;
  @*/
  __syncthreads();
  a[threadIdx.x] = s[0];
}
//@ exits \exit_status == 1;
int main() {
  int *a; int *g;
  check(cudaMalloc(&a, 32 * sizeof(int)));
  check(cudaMallocHost(&g, 32 * sizeof(int)));
  k<<<1, 32>>>(a);
  check(cudaGetLastError());
  check(cudaMemcpy(g, a, 32 * sizeof(int), cudaMemcpyDeviceToHost));
  assert(g[5] == 1);
  return 0;
}
"""

  vercors should error withCode "barrierContractUsesLocal" in "A barrier contract that uses a local array" cuda """
// vercors-only: fails at run time
#include <cuda_runtime.h>
#include <stdlib.h>
#include <string.h>
#include <assert.h>
//@ ensures status == 0;
//@ exits \exit_status == 1;
void check(cudaError_t status) { if (status != cudaSuccess) exit(1); }
/*@
  kernel_dim 1;
  context blockDim.x == 2 && gridDim.x == 1;
  context_everywhere a != NULL && \pointer_length(a) == 2;
  context Perm({:a[\gtid]:}, write);
  requires Perm(s[threadIdx.x], write);
  ensures {:a[\gtid]:} == \gtid;
@*/
__global__ void k(int *a) {
  __shared__ int s[2];
  int x[1];
  x[0] = threadIdx.x;
  s[threadIdx.x] = threadIdx.x;
  /*@
    context Perm(x[0], 1\2);
    requires Perm(s[threadIdx.x], write);
    requires s[threadIdx.x] == x[0];
    ensures Perm(s[1 - threadIdx.x], write);
    ensures s[1 - threadIdx.x] == x[0];
  @*/
  __syncthreads();
  a[threadIdx.x] = s[1 - threadIdx.x];
}
//@ exits \exit_status == 1;
int main() {
  int *a; int *g;
  check(cudaMalloc(&a, 2 * sizeof(int)));
  check(cudaMallocHost(&g, 2 * sizeof(int)));
  k<<<1, 2>>>(a);
  check(cudaGetLastError());
  check(cudaMemcpy(g, a, 2 * sizeof(int), cudaMemcpyDeviceToHost));
  assert(g[0] == 0);
  return 0;
}
"""

  vercors should fail withCode "ptrPerm" using silicon in "A kernel that writes pinned memory through a field that is assigned" cuda """
// vercors-only: fails at run time
#include <cuda_runtime.h>
#include <stdlib.h>
#include <string.h>
#include <assert.h>
//@ ensures status == 0;
//@ exits \exit_status == 1;
void check(cudaError_t status) { if (status != cudaSuccess) exit(1); }
/*@
  extract_body
  kernel_dim 1;
  context blockDim.x == 32 && gridDim.x == 1;
  context_everywhere a != NULL && \pointer_length(a) == 32;
  context Perm({:a[\gtid]:}, write);
  ensures {:a[\gtid]:} == 1;
@*/
__global__ void fill(int *a) { a[threadIdx.x] = 1; }
struct Buffer { int *data; };
//@ exits \exit_status == 1;
int main() {
  int *h;
  Buffer b;
  check(cudaMallocHost(&h, 32 * sizeof(int)));
  b.data = h;
  h[7] = 0;
  fill<<<1, 32>>>(b.data);
  check(cudaGetLastError());
  assert(h[7] == 1);
  return 0;
}
"""

  vercors should fail withCode "preFailed:false" using silicon in "The error of cudaSetDevice in a called function" cuda """
// vercors-only: fails at run time
#include <cuda_runtime.h>
#include <stdlib.h>
#include <string.h>
#include <assert.h>
//@ ensures status == 0;
//@ exits \exit_status == 1;
void check(cudaError_t status) { if (status != cudaSuccess) exit(1); }
void init() { cudaSetDevice(99); }
int main() {
  init();
  cudaError_t e = cudaGetLastError();
  assert(e == cudaSuccess);
  return 0;
}
"""

  vercors should error withCode "cudaArgumentAssigns" in "The size of a copy changes a variable" cuda """
// vercors-only: fails at run time
#include <cuda_runtime.h>
#include <stdlib.h>
#include <string.h>
#include <assert.h>
//@ ensures status == 0;
//@ exits \exit_status == 1;
void check(cudaError_t status) { if (status != cudaSuccess) exit(1); }
//@ exits \exit_status == 1;
int main() {
  int *h; int *a;
  check(cudaMallocHost(&h, 32 * sizeof(int)));
  check(cudaMalloc(&a, 32 * sizeof(int)));
  check(cudaMemset(a, 0, 32 * sizeof(int)));
  h[1] = 5;
  int k = 0;
  check(cudaMemcpy(h, a, k += 4, cudaMemcpyDeviceToHost));
  assert(h[1] == 0);
  return 0;
}
"""

  vercors should error withCode "wrongMemoryKind" in "Free of pinned memory" cuda """
// vercors-only: fails at run time
#include <cuda_runtime.h>
#include <stdlib.h>
#include <string.h>
#include <assert.h>
//@ ensures status == 0;
//@ exits \exit_status == 1;
void check(cudaError_t status) { if (status != cudaSuccess) exit(1); }
//@ exits \exit_status == 1;
int main() {
  int *h;
  check(cudaMallocHost(&h, 32 * sizeof(int)));
  h[0] = 1;
  free(h);
  return 0;
}
"""

  vercors should error withCode "deviceMemoryOnHost" in "Host access to device memory of a function that is defined later" cuda """
// vercors-only: fails at run time
#include <cuda_runtime.h>
#include <stdlib.h>
#include <string.h>
#include <assert.h>
//@ ensures status == 0;
//@ exits \exit_status == 1;
void check(cudaError_t status) { if (status != cudaSuccess) exit(1); }
int *make();
//@ exits \exit_status == 1;
int main() {
  int *a = make();
  a[0] = 1;
  return 0;
}
//@ ensures \result != NULL ** \pointer_length(\result) == 32;
//@ ensures (\forall* int i; 0 <= i && i < 32; Perm(\result[i], write));
//@ exits \exit_status == 1;
int *make() {
  int *d;
  check(cudaMalloc(&d, 32 * sizeof(int)));
  return d;
}
"""

  // cudaMallocAsync and cudaFreeAsync: the memory belongs to the stream
  vercors should verify using silicon in "Stream ordered allocation" cuda
"""
#include <cuda_runtime.h>
/*@ kernel_dim 1;
  context blockDim.x == 32;
  context_everywhere a != NULL && \pointer_length(a) == 32 * gridDim.x;
  context Perm({:a[\gtid]:}, write);
  ensures {:a[\gtid]:} == 1;
@*/
__global__ void one(/*@unique<1>*/ int* a) { a[blockIdx.x * 32 + threadIdx.x] = 1; }

//@ requires cuda_assume_launch_succeeds() && cuda_assume_streams_succeed() && cuda_assume_alloc_succeeds() && cuda_assume_copies_succeed();
void host() {
  cudaStream_t s;
  cudaStream_t t;
  cudaStreamCreate(&s);
  cudaStreamCreate(&t);
  /*@unique<1>*/ int* a;
  int h[1];
  cudaMallocAsync(&a, 320 * sizeof(int), s);
  one<<<10, 32, 0, s>>>(a);
  cudaMemcpyAsync(h, a, sizeof(int), cudaMemcpyDeviceToHost, s);
  cudaFreeAsync(a, s);
  cudaStreamSynchronize(s);
  //@ assert h[0] == 1;
  cudaStreamDestroy(s);
}
"""

  vercors should verify using silicon in "Memory of a stream is used by another stream after a synchronisation" cuda
"""
#include <cuda_runtime.h>
/*@ kernel_dim 1;
  context blockDim.x == 32;
  context_everywhere a != NULL && \pointer_length(a) == 32 * gridDim.x;
  context Perm({:a[\gtid]:}, write);
  ensures {:a[\gtid]:} == 1;
@*/
__global__ void one(/*@unique<1>*/ int* a) { a[blockIdx.x * 32 + threadIdx.x] = 1; }

//@ requires cuda_assume_launch_succeeds() && cuda_assume_streams_succeed() && cuda_assume_alloc_succeeds() && cuda_assume_copies_succeed();
void host() {
  cudaStream_t s;
  cudaStream_t t;
  cudaStreamCreate(&s);
  cudaStreamCreate(&t);
  /*@unique<1>*/ int* a;
  int h[1];
  cudaMallocAsync(&a, 320 * sizeof(int), s);
  cudaStreamSynchronize(s);
  one<<<10, 32, 0, t>>>(a);
  cudaDeviceSynchronize();
  cudaFree(a);
}
"""

  vercors should fail withCode "preFailed:perm" using silicon in "Memory of a stream is used by another stream too early" cuda
"""
#include <cuda_runtime.h>
/*@ kernel_dim 1;
  context blockDim.x == 32;
  context_everywhere a != NULL && \pointer_length(a) == 32 * gridDim.x;
  context Perm({:a[\gtid]:}, write);
  ensures {:a[\gtid]:} == 1;
@*/
__global__ void one(/*@unique<1>*/ int* a) { a[blockIdx.x * 32 + threadIdx.x] = 1; }

//@ requires cuda_assume_launch_succeeds() && cuda_assume_streams_succeed() && cuda_assume_alloc_succeeds() && cuda_assume_copies_succeed();
void host() {
  cudaStream_t s;
  cudaStream_t t;
  cudaStreamCreate(&s);
  cudaStreamCreate(&t);
  /*@unique<1>*/ int* a;
  int h[1];
  cudaMallocAsync(&a, 320 * sizeof(int), s);
  one<<<10, 32, 0, t>>>(a);
  cudaDeviceSynchronize();
}
"""

  vercors should fail withCode "preFailed:perm" using silicon in "Memory is used after cudaFreeAsync" cuda
"""
#include <cuda_runtime.h>
/*@ kernel_dim 1;
  context blockDim.x == 32;
  context_everywhere a != NULL && \pointer_length(a) == 32 * gridDim.x;
  context Perm({:a[\gtid]:}, write);
  ensures {:a[\gtid]:} == 1;
@*/
__global__ void one(/*@unique<1>*/ int* a) { a[blockIdx.x * 32 + threadIdx.x] = 1; }

//@ requires cuda_assume_launch_succeeds() && cuda_assume_streams_succeed() && cuda_assume_alloc_succeeds() && cuda_assume_copies_succeed();
void host() {
  cudaStream_t s;
  cudaStream_t t;
  cudaStreamCreate(&s);
  cudaStreamCreate(&t);
  /*@unique<1>*/ int* a;
  int h[1];
  cudaMallocAsync(&a, 320 * sizeof(int), s);
  cudaFreeAsync(a, s);
  one<<<10, 32, 0, s>>>(a);
  cudaDeviceSynchronize();
}
"""

  vercors should fail withCode "preFailed:perm" using silicon in "cudaFreeAsync in another stream does not wait" cuda
"""
#include <cuda_runtime.h>
/*@ kernel_dim 1;
  context blockDim.x == 32;
  context_everywhere a != NULL && \pointer_length(a) == 32 * gridDim.x;
  context Perm({:a[\gtid]:}, write);
  ensures {:a[\gtid]:} == 1;
@*/
__global__ void one(/*@unique<1>*/ int* a) { a[blockIdx.x * 32 + threadIdx.x] = 1; }

//@ requires cuda_assume_launch_succeeds() && cuda_assume_streams_succeed() && cuda_assume_alloc_succeeds() && cuda_assume_copies_succeed();
void host() {
  cudaStream_t s;
  cudaStream_t t;
  cudaStreamCreate(&s);
  cudaStreamCreate(&t);
  /*@unique<1>*/ int* a;
  int h[1];
  cudaMallocAsync(&a, 320 * sizeof(int), s);
  one<<<10, 32, 0, s>>>(a);
  cudaFreeAsync(a, t);
  cudaDeviceSynchronize();
}
"""

  vercors should fail withCode "ptrFreePerm" using silicon in "Memory is freed twice, with cudaFreeAsync and cudaFree" cuda
"""
#include <cuda_runtime.h>
/*@ kernel_dim 1;
  context blockDim.x == 32;
  context_everywhere a != NULL && \pointer_length(a) == 32 * gridDim.x;
  context Perm({:a[\gtid]:}, write);
  ensures {:a[\gtid]:} == 1;
@*/
__global__ void one(/*@unique<1>*/ int* a) { a[blockIdx.x * 32 + threadIdx.x] = 1; }

//@ requires cuda_assume_launch_succeeds() && cuda_assume_streams_succeed() && cuda_assume_alloc_succeeds() && cuda_assume_copies_succeed();
void host() {
  cudaStream_t s;
  cudaStream_t t;
  cudaStreamCreate(&s);
  cudaStreamCreate(&t);
  /*@unique<1>*/ int* a;
  int h[1];
  cudaMallocAsync(&a, 320 * sizeof(int), s);
  cudaFreeAsync(a, s);
  cudaDeviceSynchronize();
  cudaFree(a);
}
"""

  // Constant memory (__constant__) is given to a stream as other memory
  vercors should verify using silicon in "Constant memory is copied to after the stream is done" cuda
"""
#include <cuda_runtime.h>
__constant__ int c[4];
/*@
  extract_body
  kernel_dim 1;
  context blockDim.x == 32;
  context_everywhere out != NULL && \pointer_length(out) == 32 * gridDim.x;
  context (\forall* int k; 0 <= k && k < 4; Perm({:c[k]:}, 1\1024));
  context Perm({:out[\gtid]:}, write);
  ensures {:out[\gtid]:} == c[3];
@*/
__global__ void use(/*@unique<1>*/ int *out) {
  out[blockIdx.x * blockDim.x + threadIdx.x] = c[3];
}
//@ requires cuda_assume_launch_succeeds() && cuda_assume_alloc_succeeds() && cuda_assume_copies_succeed() && cuda_assume_streams_succeed();
int main() {
  /*@unique<1>*/ int *d;
  int h[4];
  int r[320];
  cudaMalloc(&d, 320 * sizeof(int));
  h[3] = 5;
  cudaStream_t s;
  cudaStreamCreateWithFlags(&s, cudaStreamNonBlocking);
  cudaMemcpyToSymbol(c, h, 4 * sizeof(int));
  cudaDeviceSynchronize();
  use<<<10, 32, 0, s>>>(d);
  cudaStreamSynchronize(s);
  cudaMemcpyToSymbol(c, h, 4 * sizeof(int));
  cudaDeviceSynchronize();
  return 0;
}
"""

  vercors should fail withCode "preFailed:perm" using silicon in "Constant memory is copied to while a stream reads it" cuda
"""
#include <cuda_runtime.h>
__constant__ int c[4];
/*@
  extract_body
  kernel_dim 1;
  context blockDim.x == 32;
  context_everywhere out != NULL && \pointer_length(out) == 32 * gridDim.x;
  context (\forall* int k; 0 <= k && k < 4; Perm({:c[k]:}, 1\1024));
  context Perm({:out[\gtid]:}, write);
  ensures {:out[\gtid]:} == c[3];
@*/
__global__ void use(/*@unique<1>*/ int *out) {
  out[blockIdx.x * blockDim.x + threadIdx.x] = c[3];
}
//@ requires cuda_assume_launch_succeeds() && cuda_assume_alloc_succeeds() && cuda_assume_copies_succeed() && cuda_assume_streams_succeed();
int main() {
  /*@unique<1>*/ int *d;
  int h[4];
  int r[320];
  cudaMalloc(&d, 320 * sizeof(int));
  h[3] = 5;
  cudaStream_t s;
  cudaStreamCreateWithFlags(&s, cudaStreamNonBlocking);
  cudaMemcpyToSymbol(c, h, 4 * sizeof(int));
  cudaDeviceSynchronize();
  use<<<10, 32, 0, s>>>(d);
  cudaMemcpyToSymbol(c, h, 4 * sizeof(int));
  cudaDeviceSynchronize();
  return 0;
}
"""

  vercors should error withCode "streamUnsupportedContract" in "An array of structs on a stream" cuda
"""
// vercors-only: correct, but not supported
#include <cuda_runtime.h>
#include <assert.h>
struct particle { float pos; int id; };
/*@
  extract_body
  kernel_dim 1;
  context blockDim.x == 32;
  context_everywhere d != NULL && \pointer_length(d) == 32 * gridDim.x;
  context Perm({:d[\gtid].pos:}, write) ** Perm({:d[\gtid].id:}, 1\2);
  ensures {:d[\gtid].pos:} == d[\gtid].id;
@*/
__global__ void move(particle *d) {
  int i = blockIdx.x * blockDim.x + threadIdx.x;
  d[i].pos = d[i].id;
}
//@ requires cuda_assume_launch_succeeds() && cuda_assume_copies_succeed() && cuda_assume_streams_succeed();
int main() {
  particle *d;
  particle h[64];
  h[5].id = 7;
  if (cudaMalloc(&d, 64 * sizeof(particle)) != cudaSuccess) return 1;
  if (cudaMemcpy(d, h, 64 * sizeof(particle), cudaMemcpyHostToDevice) != cudaSuccess) return 1;
  cudaStream_t s;
  if (cudaStreamCreate(&s) != cudaSuccess) return 1;
  move<<<2, 32, 0, s>>>(d);
  cudaMemcpyAsync(h, d, 64 * sizeof(particle), cudaMemcpyDeviceToHost, s);
  cudaStreamSynchronize(s);
  assert(h[5].pos == 7);
  assert(h[5].id == 7);
  cudaFree(d);
  return 0;
}
"""

  vercors should fail withCode "preFailed:false, ptrBlock" using silicon in "A kernel that needs more memory than is allocated" cuda
"""
#include <cuda_runtime.h>
#include <stdlib.h>
/*@
  extract_body
  kernel_dim 1;
  context_everywhere p != NULL && \pointer_length(p) >= blockDim.x * gridDim.x;
  context Perm({:p[\gtid]:}, write);
@*/
__global__ void k(int *p) { p[blockIdx.x * blockDim.x + threadIdx.x] = 7; }
//@ requires cuda_assume_alloc_succeeds() && cuda_assume_launch_succeeds();
int main() {
  int *d;
  if (cudaMalloc((void**)&d, 63 * sizeof(int)) != cudaSuccess) return 1;
  k<<<2, 32>>>(d);
  return 0;
}
"""

  vercors should fail withCode "assertFailed:false" using silicon in "cudaMalloc of zero elements does not imply false" cuda
"""
// vercors-only: the wrong claim is in a specification
#include <cuda_runtime.h>
//@ requires cuda_assume_alloc_succeeds();
int main() {
  int *d;
  cudaMalloc((void**)&d, 0 * sizeof(int));
  //@ assert false;
  return 0;
}
"""
}
