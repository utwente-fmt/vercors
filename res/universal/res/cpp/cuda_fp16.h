#ifndef CUDA_FP16_H
#define CUDA_FP16_H

// Half precision. A half is a float here: like for the other types of floating
// point numbers, rounding is not part of the model. What the operations on
// half2 compute is not specified, only that they do not change their arguments.
#define half float
struct half2 {
  half x;
  half y;
};

//@ ensures Perm(\result.x, write) ** Perm(\result.y, write);
//@ ensures \result.x == a && \result.y == a;
__host__ __device__ half2 __float2half2_rn(float a);

/*@
  context Perm(a.x, write) ** Perm(a.y, write);
  ensures \result == a.x;
@*/
__host__ __device__ float __low2float(half2 a);
/*@
  context Perm(a.x, write) ** Perm(a.y, write);
  ensures \result == a.y;
@*/
__host__ __device__ float __high2float(half2 a);

/*@
  context Perm(a.x, write) ** Perm(a.y, write) ** Perm(b.x, write) ** Perm(b.y, write);
  ensures Perm(\result.x, write) ** Perm(\result.y, write);
@*/
__device__ half2 __hadd2(half2 a, half2 b);
/*@
  context Perm(a.x, write) ** Perm(a.y, write) ** Perm(b.x, write) ** Perm(b.y, write);
  ensures Perm(\result.x, write) ** Perm(\result.y, write);
@*/
__device__ half2 __hmul2(half2 a, half2 b);
/*@
  context Perm(a.x, write) ** Perm(a.y, write) ** Perm(b.x, write) ** Perm(b.y, write);
  context Perm(c.x, write) ** Perm(c.y, write);
  ensures Perm(\result.x, write) ** Perm(\result.y, write);
@*/
__device__ half2 __hfma2(half2 a, half2 b, half2 c);

#endif
