#include <cuda.h>
#include <vector_types.h>
#include <vector_functions.h>

/*@
  extract_body
  kernel_dim 1;
  context blockDim.x == 32;
  context a != NULL && b != NULL && c != NULL;
  context \pointer_length(a) >= size && \pointer_length(b) >= size && \pointer_length(c) >= size;

  context (\forall* int i; 0<=i && i<2 && \gtid*2+i < size;
    Perm({:a[\gtid*2+i]:}, 1\2) ** Perm({:1:b[\gtid*2+i]:}, 1\2) ** Perm({:2:c[\gtid*2+i]:}, 1\1));

  ensures (\forall int i; 0<=i && i<2 && \gtid*2+i < size;
    {:c[\gtid*2+i]:} == a[\gtid*2+i] + b[\gtid*2+i]);
@*/
__global__ void addArrays(/*@unique<1>*/ int* a, /*@unique<2>*/ int* b, /*@unique<3>*/ int* c, int size) {
    int tid = blockIdx.x * blockDim.x + threadIdx.x;
    if (2*tid+1 < size) {
        int2 a2 = make_int2(a[2*tid], a[2*tid+1]);
        int2 b2 = make_int2(b[2*tid], b[2*tid+1]);
        int2 c2 = make_int2(a2.x+b2.x, a2.y+b2.y);
        c[2*tid] = c2.x;
        c[2*tid+1] = c2.y;
    } else if(2*tid+1 == size) {
        c[2*tid] = a[2*tid] + b[2*tid];
    }
}

