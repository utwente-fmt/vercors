package vct.test.integration.examples

import vct.test.integration.helper.VercorsSpec

class CSpec extends VercorsSpec {
  // A failing assert from assert.h used to crash VerCors (its precondition is just a parameter)
  vercors should fail withCode "preFailed:false" using silicon in "Failing assert" c
"""
#include <assert.h>
void f(int x) {
  assert(x == 1);
}
"""

  vercors should verify using silicon example "concepts/c/casts.c"
  vercors should verify using silicon example "concepts/c/floats.c"
  vercors should verify using silicon example "concepts/c/malloc_free.c"
  vercors should verify using silicon example "concepts/c/math.c"
  vercors should verify using silicon example "concepts/c/mod_div.c"
  vercors should verify using silicon flags("--backend-option", "--exhaleModeQP=0") example "concepts/c/structs.c"
  vercors should verify using silicon example "concepts/c/vector_add.c"
  vercors should verify using silicon example "concepts/c/vector_type.c"
  vercors should verify using silicon example "concepts/c/pointer_casts.c"
  vercors should verify using silicon example "concepts/c/pointer_tests.c"
  vercors should verify using silicon example "concepts/c/pointer_relations.c"
  vercors should verify using silicon flags("--no-smoke-checks", "--prover-config:smt.arith.solver=6") example "concepts/c/pointer_array.c"
  vercors should verify using silicon flags("--backend-option", "--exhaleMode=2") example "concepts/c/tagged_struct.c"
  vercors should verify using silicon example "concepts/c/void.c"

  vercors should error withCode "resolutionError:type" in "float should not be demoted" c
  """
  int main(){
int x = 4.0 % 1;
  }
  """
  vercors should fail withCode "assignFieldFailed" using silicon flag "--no-dead-code-check" in "cannot access field of struct after freeing" c
"""
#include <stdlib.h>

struct d{
  int x;
};

struct e{
  struct d s;
  int x;
};

int main(){
  struct e* a = (struct e*) malloc(1*sizeof(struct e));
  if (a == NULL) return 1;

  a->s.x = 1;
  struct d* b = &(a->s);
  free(a);
  b->x = 2;
}
"""

  vercors should fail withCode "ptrNull" using silicon in "use malloc result without null check" c
"""
  #include <stdlib.h>
  int main(){
      int* xs = (int*) malloc(1*sizeof(int));
      *xs = 12;
      free(xs);
  }
"""

  vercors should verify using silicon in "free null pointer" c
"""
  #include <stdlib.h>
  int main(){
      int* xs = NULL;
      free(xs);
      free(xs);
      free(xs);
  }
"""

  vercors should fail withCode "ptrOffsetNonZero" using silicon in "free stack garbage pointer" c
"""
  #include <stdlib.h>
  int main(){
      int* xs;
      free(xs);
  }
"""

  vercors should fail withCode "ptrOffsetNonZero" using silicon in "free offset 1 pointer" c
"""
  #include <stdlib.h>
  int main(){
      int* xs = (int*) malloc(sizeof(int)*3);
      free(xs+1);
  }
"""

  vercors should fail withCode "ptrFreePerm" using silicon in "free pointer with insufficient permission" c
"""
  #include <stdlib.h>
  int main(){
      int* xs = (int*) malloc(sizeof(int)*3);
      //@ exhale Perm(xs[0], 1\2);
      free(xs);
  }
"""
  vercors should fail withCode "ptrFreeFieldError" using silicon in "free pointer with insufficient permission for field" c
"""
#include <stdlib.h>
struct d{
  int x;
};
int main(){
  struct d* xs = (struct d*) malloc(sizeof(struct d)*3);
  struct d* ys = (struct d*) malloc(sizeof(struct d)*3);
  //@ exhale Perm(xs[0].x, 1\2);
  free(xs);
}
"""
  vercors should fail withCode "ptrNull" using silicon in "Deref field of null ptr" c
"""
struct d{
  int x;
};
int main(){
  struct d* s;
  s->x = 1;
}
"""

  vercors should fail withCode "assignFieldFailed" using silicon in "Deref field of zero perm ptr" c
"""
struct d{
  int x;
};
int main(){
  struct d s1;
  struct d* s2 = &s1;
  //@ exhale Perm(s2->x, 1\1);
  s2->x = 1;
}
"""

  vercors should fail withCode "assignFieldFailed" using silicon in "Deref field of zero perm field" c
"""
struct d{
  int x;
};
int main(){
  struct d s1;
  struct d* s2 = &s1;
  //@ exhale Perm(s2->x, 1\1);
  s2->x = 1;
}
"""

  vercors should fail withCode "assignFieldFailed" using silicon in "Access field of zero perm ptr" c
"""
struct d{
  int x;
};
int main(){
  struct d s;
  //@ exhale Perm(s.x, 1\1);
  s.x = 1;
}
"""
  vercors should fail withCode "perm" using silicon in "Read field of zero perm ptr" c
"""
struct d{
  int x;
};
int main(){
  struct d s;
  s.x = 1;
  //@ exhale Perm(s.x, 1\1);
  int x = s.x;
}
"""

  vercors should verify using silicon in "Cast ptr struct to int" c
"""
struct d{
  int x;
};
int main(){
  struct d *s;
  int* ss;
  ss = (int *) s;
}
"""

  vercors should error withCode "unsupportedCast" in "Cast struct to int" c
"""
struct d{
  int x;
};
int main(){
  struct d s;
  int ss;
  ss = (int ) s;
}
"""

  vercors should error withCode "unsupportedCast" in "Cast int to struct" c
"""
struct d{
  int x;
};
int main(){
  struct d s;
  int ss = 5;
  s = (struct d) ss;
}
"""

  vercors should verify using silicon flag "--target" flag "x86_64-linux-unknown" in "Supported malloc without sizeof" c
"""
#include <stdlib.h>
int main(){
  int size = 5 * sizeof(int);
  int *x = (int*) malloc(size);
  //@ assert x == NULL || \pointer_block_length(x) == 5;
}
"""

  vercors should verify using silicon flag "--target" flag "x86_64-linux-unknown" in "Malloc with wrong cast" c
"""
#include <stdlib.h>
int main(){
  float *x = (float*) malloc(sizeof(int)*4);
  //@ assert x == NULL || \pointer_block_length(x) == 4;
}
"""

  vercors should verify using silicon flag "--target" flag "x86_64-linux-unknown" in "Use of sizeof with a target" c
"""
int main(){
  int x = sizeof(int);
  //@ assert x == 4;
}
"""

  vercors should fail withCode "assertFailed:false" using silicon in "Use of sizeof without a target" c
"""
int main(){
  int x = sizeof(int);
  //@ assert x == 4;
}
"""

  vercors should fail withCode "divByZero" using silicon in "Truncated div divide zero" c
"""
int test(int a, int b){
  return a/b;
}
"""

  vercors should fail withCode "divByZero" using silicon in "Truncated mod divide zero" c
"""
int test(int a, int b){
  return a%b;
}
"""

  vercors should fail withCode "divByZero" using silicon in "Eucl div divide zero" c
"""
int test(int a, int b){
  return a/b;
}
"""

  vercors should fail withCode "divByZero" using silicon in "Eucl mod divide zero" c
"""
int test(int a, int b){
  return a%b;
}
"""

  vercors should error withCode "noSuchName" in "No struct found" c
"""
struct d {
    int x;
};

int main(){
    struct y x;
}
"""

  vercors should verify using silicon in "Pure function in c" c
"""
#include <stdlib.h>
#include <assert.h>

/*@ pure @*/ int plusOne(int x){
    return x+1;
}

//@ ensures \result == plusOne(x);
int test(int x){
    return x+1;
}

int main(){
    assert(test(1) == 2);
}
"""
  vercors should error withCode "cyclicStruct" in "cylic struct" c
"""
struct d {
  int x;
  struct d y;
};

//@ requires Perm(s, write);
void test (struct d s) {
  int x;
}

int main () {
  struct d s;
}
"""

  vercors should error withCode "notAValue" in "struct type is no value" c
"""
struct d {
    int x;
};

int main(){
    struct d s = d;
}
"""

  vercors should error withCode "resolutionError:type" in "struct type is again no value" c
"""
struct d {
    int x;
};

int main(){
    struct d s;
    s = d;
}
"""

  vercors should error withCode "typeUsedAsValue" in "Struct deref type is used as value" c
"""
struct d {
    int x;
};

int main(){
    struct d s;
    //@ exhale Perm(d.x, 1\1);
}
"""

  vercors should fail withCode "copyClassFailedBeforeCall" using silicon in "Insufficient permission for field x to copy struct before call" c
"""
struct d {
    int x;
};

int test(struct d t){
    return 1;
}

int main(){
    struct d s;
    //@ exhale Perm(s.x, 1\1);
    test(s);
}
"""

  vercors should error withCode "copyClassFailed" in "Insufficient permission to copy a parameter of a struct type" c
    """struct S { int a; };
void f(struct S s) {
    struct S t;
    t = s;
}
"""

  vercors should error withCode "unsupportedArrayCopy" in "Copy of a struct with an array inside" c
    """struct S { int a[4]; };
void f(struct S s) {
    struct S t;
    t = s;
}
"""

  vercors should fail withCode "copyClassFailed" using silicon in "Insufficient permission for field x to copy struct" c
"""
struct d {
    int x;
};

int test(struct d t){
    return 1;
}

int main(){
    struct d s, t;
    //@ exhale Perm(s.x, 1\1);
    t = s;
}
"""

vercors should error withCode "preprocessorError" in "Source file with preprocessor error" c
"""
#define foo(
"""

vercors should verify using silicon in "Parallel omp loop with declarations inside" c
"""
#include <omp.h>
#include <assert.h>

int main(){
    int sum[3] = {0, 0, 0};

    #pragma omp parallel for
    for(int i=0;i<3;i++)
    /*@
        context 0 <= i && i <3;
        context Perm(sum[i], write);
        requires sum[i] == 0;
        ensures sum[i] == i;
    @*/
    {
        int xs[1] = {i};
        sum[i] += xs[0];
    }
    assert(sum[0] == 0);
    assert(sum[1] == 1);
    assert(sum[2] == 2);
}
"""

vercors should verify using silicon in "Casting null to pointers" c
"""
#include <stdlib.h>

struct nested {
  struct nested *inner;
};

void main() {
  int *ip = NULL;
  double *dp = NULL;
  struct nested *np = NULL;
  np = (struct nested*) NULL;
  np = (struct nested*) malloc(sizeof(struct nested));
  if (np == NULL) return;
  np->inner = NULL;
  np->inner = (struct nested*) NULL;
}
"""

vercors should error withCode "wrongCType" in "Vector initialized with to much arguments" c
"""
// wrongCType
#include <immintrin.h>

void test(){
    __m128i x = {0,1,2,3};
}
"""

vercors should error withCode "resolutionError:type" in "Vector literal with wrong types" c
"""
// type
#include <immintrin.h>

void test(){
    __m128i x = {0.1, 0.1};
}
"""

vercors should error withCode "resolutionError:type" in "Vector initialized with wrong type" c
"""
// type
#include <immintrin.h>

void test(){
    __m128i x = {0.1, 0.1};
}
"""

vercors should error withCode "wrongVectorType" in "Vector type wrong declaration" c
"""
typedef int v4si __attribute__ ((vector_size (sizeof(float)*4)));

void test(){
    v4si x = {0, 1, 2, 3};
}
"""

vercors should error withCode "wrongVectorType" in "Vector type wrong declaration 2" c
"""
typedef int v4si __attribute__ ((vector_size (16)));

void test(){
    v4si x = {0, 1, 2, 3};
}
"""

vercors should fail withCode "vecIndexExceedsLength" using silicon in "Vector index exceeds length" c
"""
// vecIndexExceedsLength
typedef int v4si __attribute__ ((vector_size (sizeof(int)*4)));

void test(){
    v4si x = {0, 1, 2, 3};
    x[5] = 3;
}
"""

vercors should fail withCode "vecIndexNegative" using silicon in "Vector negative indexed" c
"""
// vecIndexNegative
typedef int v4si __attribute__ ((vector_size (sizeof(int)*4)));

void test(){
    v4si x = {0, 1, 2, 3};
    x[-1] = 3;
}
"""

vercors should fail withCode "vecIndexNegative" using silicon in "Vector value negative indexed" c
"""
// vecIndexNegative
typedef int v4si __attribute__ ((vector_size (sizeof(int)*4)));

void test(){
    v4si x = {0, 1, 2, 3};
    int y = x[-1];
}
"""

vercors should fail withCode "vectorDivByZero" using silicon in "Vector divide by zero" c
"""
// vecIndexNegative
typedef int v4si __attribute__ ((vector_size (sizeof(int)*4)));

void test(){
    v4si x = {0, 1, 2, 3};
    v4si y = {1, 0, 1, 1};
    y = x / y;
}
"""

  vercors should error withCode "resolutionError:type" in "OpenCL Vector wrong type initializer" opencl
"""
// type

/*@ kernel_dim 1; @*/
__kernel void test(__global bool* a) {
    int2 x = (int4)(0, 0, 0, 0);
    return;
}
"""

  vercors should error withCode "noSuchName" in "OpenCL Vector wrong field name" opencl
"""
// field not found

/*@ kernel_dim 1; @*/
__kernel void test(__global bool* a) {
    int4 x = (int4)(0, 0, 0, 0);
    int y = x.s5;
    return;
}
"""

  vercors should error withCode "noSuchName" in "OpenCL Vector wrong field name letter" opencl
"""
// field not found

/*@ kernel_dim 1; @*/
__kernel void test(__global bool* a) {
    int2 x = (int2)(0, 0);
    int y = x.w;
    return;
}
"""

  vercors should error withCode "wrongOpenCLLiteralVector" in "OpenCL Vector field assign" opencl
"""
// wrongOpenCLLiteralVector

/*@ kernel_dim 1; @*/
__kernel void test(__global bool* a) {
    int2 x = (int2)(0, 0);
    x.xx = x;
    return;
}
"""

  vercors should error withCode "wrongOpenCLLiteralVector" in "OpenCL Vector initialize wrong type" opencl
"""
// vercors-only: clang converts the float implicitly; VerCors is stricter
// wrongOpenCLLiteralVector

/*@ kernel_dim 1; @*/
__kernel void test(__global bool* a) {
    int4 x = (int4)((int2)(0,1), 0.0f, 0);
    return;
}
"""

  vercors should verify using silicon in "OpenCL vector initializer correctly uses stateful function" opencl
"""
   // pass

/*@ context y != NULL && \pointer_length(y) == 1 ** Perm(*y, write);
  ensures \old(*y)+1 == *y && \result.x == *y && \result.y == *y;
@*/
int2 alter_state(int* y){
    *y = *y+1;
    return (int2)(*y,*y);
}

/*@ kernel_dim 1; @*/
__kernel void test(__global bool* a) {
    int y[1] = {0};
    int4 x = (int4)(alter_state(y), alter_state(y));
    //@ assert x.x == 1 && x.y == 1 && x.z == 2 && x.w == 2;
    return;
}
"""

  vercors should error withCode "unsupportedCast" in "Casting struct pointers only works for the first element" c
"""
#include <stdbool.h>
struct C {
    int whatever;
};
struct A {
    int integer;
    struct C structure;
};

struct B {
    struct A struct_a;
};
void cannotCastToBoolean() {
    struct B struct_b;
    struct C *pointer_to_struct = (struct C *)&struct_b;
}
"""
  vercors should verify using silicon example "concepts/c/mismatched_provenance.c"
  vercors should verify using silicon example "concepts/c/ptr_comparisons.c"
  vercors should verify using silicon flags("--target", "x86_64-linux-unknown", "--no-smoke-checks") example "concepts/c/pointer_tag.c"
  vercors should verify using silicon flags("--target", "x86_64-linux-unknown", "--no-smoke-checks", "--opaque-bitwise-operators") example "concepts/c/xor_linked_list.c"
  vercors should verify using silicon in "Pointer address correctly offset based on type size" c
"""
#include <stdint.h>
#include <stdlib.h>

void main(){
    int *array = (int *)malloc(sizeof(int) * 10);
    if (array == NULL) return;
    uintptr_t a0 = (uintptr_t)array;
    uintptr_t a1 = (uintptr_t)&array[1];
    //@ assert a0 + sizeof(int) == a1;
}
"""

  vercors should verify using silicon in "Taking sizeof of typedef" c
"""
#include <stdlib.h>
typedef int test;
int main(){
    test* x = (test *) malloc(sizeof ( test ) );
    int y = (test) 5.0;
}
"""

  vercors should verify using silicon in "Trigger specified for pointer with helper function" c
  """
/*@
ghost
  requires nx > 0 && ny > 0;
  requires 0 <= x && x<nx;
  requires 0 <= y && y<ny;
  ensures \euclidean_mod(x + nx*y, nx) == x;
  ensures \euclidean_div(x + nx*y, nx) == y;
  ensures \result;
  ensures 0 <= x + nx*y && x + nx*y < nx*ny;
  decreases;
pure bool get_facts(int x, int y, int nx, int ny);
@*/

/*@
  requires nx > 0 && ny > 0;
  requires 0 <= x && x<nx;
  requires 0 <= y && y<ny;
  ensures get_facts(x, y, nx, ny);
  ensures 0 <= x + y*nx && x + y*nx < nx*ny;
  decreases;
@*/
/*@ pure @*/ int a2d(int x, int y, int nx, int ny) {
  return x + nx*y;
}

/*@
  context_everywhere nx>0 && ny>0;
  context_everywhere xs != NULL ** \pointer_length(xs) == nx*ny;
  context_everywhere (\forall* int x, int y;
0 <= x && x < nx && 0 <= y && y < ny;
Perm({:xs[a2d(x, y, nx, ny)]:}, 1\1));
  ensures (\forall int x, int y;
0 <= x && x < nx && 0 <= y && y < ny;
{:xs[a2d(x, y, nx, ny)]:} == x + y);
@*/
void test(int* xs, int nx, int ny){
  /*@
  loop_invariant 0 <= y && y <= ny;
  loop_invariant (\forall int x, int yf;
0 <= x && x < nx && 0 <= yf && yf < y;
{:xs[a2d(x, yf, nx, ny)]:} == x + yf);
  @*/
  for(int y = 0; y < ny; y++){
/*@
loop_invariant 0 <= x && x <= nx;
loop_invariant (\forall int x, int yf;
  0 <= x && x < nx && 0 <= yf && yf < y;
  {:xs[a2d(x, yf, nx, ny)]:} == x + yf);
loop_invariant (\forall int xf;
  0 <= xf && xf < x;
  {:xs[a2d(xf, y, nx, ny)]:} == xf + y);
@*/
for(int x = 0; x < nx; x++){
  xs[a2d(x, y, nx, ny)] = x + y;
}
//@ assert (\forall int x; 0 <= x && x < nx; {:xs[a2d(x, y, nx, ny)]:} == x + y);
  }
}
  """
  vercors should verify using silicon in "Struct from pointer subscript passed by value" c
  """
#include <assert.h>

struct s {int x; int y;};

/*@
 requires Perm(v, write);
 //ensures v.x == \old(v.x);
 ensures Perm(\result, write);
 ensures \result.x == x;
*/
struct s set_x(struct s v, int x) {
  v.x = x;
  return v;
}

/*@
 requires p != NULL ** \pointer_length(p) == 1 ** Perm(p->x, read);
 ensures \result == p->x;
*/
/*@ pure */int get_x(struct s *p) {
return p->x;
}

void main(){
struct s p[1];
p[0].x = 5;
p[0].y = 10;
int x = get_x(p);
// Gets the correct value
assert(x == 5);
struct s v2 = set_x(p[0], 3);
// Since p[0] is passed by value, it is not changed
//@ assert(p[0].x == 5);
assert(p[0].x == 5);
assert(p[0].y == 10);
// But the returned valued is changed
assert(v2.x == 3 && p[0].y == 10);
}
  """
  vercors should verify using silicon flags("--check-integer-bounds", "--target", "i686-linux-unknown") example "concepts/c/integer_bounds.c"
  vercors should fail withCode "overflow" using silicon flags("--check-integer-bounds", "--target", "i686-linux-unknown") in "signed integer overflow should fail" c
  """
void foo(int a) {
  int b = a + 1;
}
  """
  vercors should fail withCode "underflow" using silicon flags("--check-integer-bounds", "--target", "i686-linux-unknown") in "signed integer underflow should fail" c
  """
void foo(int a) {
  int b = a - 1;
}
  """
  vercors should verify using silicon flags("--check-integer-bounds", "--target", "i686-linux-unknown") in "unsigned integer overflow should succeed" c
  """
void foo(int a) {
  unsigned int b = a + 1;
}
  """
  vercors should verify using silicon flags("--check-integer-bounds", "--target", "i686-linux-unknown") in "signed integer overflow should succeed" c
  """
void foo(int a) {
  unsigned int b = a + 1;
}
  """
  vercors should error withCode "implementationDefinedConversion" flags("--check-integer-bounds", "--target", "i686-linux-unknown") in "implicit conversion to smaller signed integer" c
  """
void foo(unsigned int a) {
  int b = a;
}
  """
  vercors should verify using silicon flags("--check-integer-bounds", "--target", "i686-linux-unknown") in "implicit conversion to larger signed integer" c
  """
void foo(unsigned int a) {
  signed long long b = a;
}
  """

  vercors should error withCode "implementationDefinedConversion" flags("--check-integer-bounds", "--target", "i686-linux-unknown") in "explicit conversion to smaller signed integer" c
  """
void foo(unsigned int a) {
  (int)a;
}
  """
  vercors should verify using silicon flags("--check-integer-bounds", "--target", "i686-linux-unknown") in "explicit conversion to larger signed integer" c
  """
void foo(unsigned int a) {
  (signed long long)a;
}
  """
  vercors should verify using silicon in "implicit integer conversion to boolean in if" c
  """
#include <stdbool.h>
bool foo(int a) {
  if (a) { return true; } else { return false; }
}
  """
  vercors should verify using silicon in "implicit integer conversion to boolean in ternary" c
  """
#include <stdbool.h>
bool foo(int a) {
  return a ? true : false;
}
  """
  vercors should verify using silicon in "implicit integer conversion to boolean in expression" c
  """
#include <stdbool.h>
bool foo(int a) {
  return true && a;
}
  """
  vercors should verify using silicon in "implicit integer conversion to boolean in return" c
  """
#include <stdbool.h>
bool foo(int a) {
  return a;
}
  """
  vercors should verify using silicon in "implicit boolean conversion to integer in expression" c
  """
#include <stdbool.h>
int foo(bool a) {
  return a + 1;
}
  """
  vercors should verify using silicon in "implicit boolean conversion to integer in return" c
  """
#include <stdbool.h>
int foo(bool a) {
  return a;
}
  """

  vercors should verify using silicon in "implicit pointer conversion to boolean in if" c
  """
#include <stdbool.h>
bool foo(int *a) {
  if (a) { return true; } else { return false; }
}
  """
  vercors should verify using silicon in "implicit pointer conversion to boolean in ternary" c
  """
#include <stdbool.h>
bool foo(int *a) {
  return a ? true : false;
}
  """
  vercors should verify using silicon in "implicit pointer conversion to boolean in expression" c
  """
#include <stdbool.h>
bool foo(int *a) {
  return true && a;
}
  """
  vercors should verify using silicon in "implicit pointer conversion to boolean in return" c
  """
#include <stdbool.h>
bool foo(int *a) {
  return a;
}
  """

  vercors should verify using silicon in "implicit conversion to integer in call" c
  """
#include <stdbool.h>
int bar(int a);

int foo(bool a) {
  return bar(a);
}
  """
  vercors should verify using silicon in "explicit integer conversion to boolean in if" c
  """
#include <stdbool.h>
bool foo(int a) {
  if ((bool)a) { return true; } else { return false; }
}
  """
  vercors should verify using silicon in "explicit integer conversion to boolean in ternary" c
  """
#include <stdbool.h>
bool foo(int a) {
  return ((bool)a) ? true : false;
}
  """
  vercors should verify using silicon in "explicit integer conversion to boolean in expression" c
  """
#include <stdbool.h>
bool foo(int a) {
  return true && (bool)a;
}
  """
  vercors should verify using silicon in "explicit boolean conversion to integer in expression" c
  """
#include <stdbool.h>
int foo(bool a) {
  return (int)a + 1;
}
  """
  vercors should verify using silicon in "explicit pointer conversion to boolean in if" c
  """
#include <stdbool.h>
bool foo(int *a) {
  if ((bool)a) { return true; } else { return false; }
}
  """
  vercors should verify using silicon in "explicit pointer conversion to boolean in ternary" c
  """
#include <stdbool.h>
bool foo(int *a) {
  return ((bool)a) ? true : false;
}
  """
  vercors should verify using silicon in "explicit pointer conversion to boolean in expression" c
  """
#include <stdbool.h>
bool foo(int *a) {
  return true && (bool)a;
}
  """
  vercors should verify using silicon in "explicit conversion to integer in call" c
  """
#include <stdbool.h>
int bar(int a);

int foo(bool a) {
  return bar((int)a);
}
  """


  // Only a comment whose first non-blank character is @ is a specification
  vercors should verify using silicon in "Doxygen comment with @param" c
"""
//! Doubles x
//! @param x the value, see also me@example.com
int twice(int x) { return 2 * x; }
"""

  // A local whose address is taken is on the heap: a loop invariant can keep
  // its permission with Perm(x, write)
  vercors should verify using silicon in "Loop with a local whose address is taken" c
"""
//@ context p != NULL ** \pointer_length(p) >= 1 ** Perm(p[0], write);
void set(int *p) { p[0] = 1; }

void f() {
  int x = 0;
  set(&x);
  int i = 0;
  //@ loop_invariant 0 <= i && i <= 3;
  //@ loop_invariant Perm(x, write);
  while (i < 3) {
    x = x + i;
    i++;
  }
}
"""

  vercors should verify using silicon in "typedef of a struct without a name" c
    """typedef struct {
  int x;
  int y;
} S;

//@ context s != NULL ** Perm(s->x, write);
//@ ensures s->x == 1;
void f(S *s) {
  s->x = 1;
}

int g() {
  S t;
  t.x = 3;
  t.y = 4;
  f(&t);
  //@ assert t.x == 1 && t.y == 4;
  return t.x;
}
"""

  vercors should fail withCode "assertFailed:false" using silicon in "typedef of a struct without a name, wrong value" c
    """typedef struct {
  int x;
  int y;
} S;

//@ context s != NULL ** Perm(s->x, write);
//@ ensures s->x == 1;
void f(S *s) {
  s->x = 1;
}

int g() {
  S t;
  t.x = 3;
  t.y = 4;
  f(&t);
  //@ assert t.x == 1 && t.y == 5;
  return t.x;
}
"""

  vercors should verify using silicon in "A function that calls a function that may exit, may exit too" c
"""
#include <stdlib.h>

/*@ requires p != NULL ** Perm(*p, 1\2);
    ensures Perm(*p, 1\2) ** *p > 0;
    exits \exit_status == 3; @*/
void positive(int *p) { if (*p <= 0) exit(3); }
/*@ requires p != NULL ** Perm(*p, write);
    ensures Perm(*p, write) ** \result == 10 ** *p > 0;
    exits \exit_status == 3 || \exit_status == n; @*/
int twice(int *p, int n) {
  int r = 0;
  /*@ loop_invariant 0 <= i && i <= 10 && r == i; loop_invariant Perm(*p, write) ** (i > 0 ==> *p > 0);
      loop_invariant n == \old(n); @*/
  for (int i = 0; i < 10; i++) { positive(p); r = r + 1; if (*p > 100) exit(n); }
  return r;
}
//@ ensures \result == 0;
//@ exits \exit_status == 3 || \exit_status == 4;
int main() { int x = 5; int r = twice(&x, 4); return r - 10; }
"""

  vercors should verify using silicon in "What holds when the program stops can be about memory" c
"""
#include <stdlib.h>
/*@
  requires p != NULL ** Perm(*p, write);
  ensures Perm(*p, write) ** *p == \old(*p) + 1 ** \result == *p;
  exits Perm(*p, write) ** *p == \old(*p) + 1 ** \exit_status == n ** n > 0;
@*/
int next(int *p, int n) {
  *p = *p + 1;
  if (n > 0 && *p > 100) exit(n);
  return *p;
}
/*@
  requires p != NULL ** Perm(*p, write);
  ensures Perm(*p, write) ** \result == 2 * \old(*p) + 3;
  exits Perm(*p, write) ** \exit_status == 3 ** *p == \old(*p) + 2;
@*/
int twice(int *p) { return next(p, 0) + next(p, 3); }
"""

  vercors should fail withCode "exitsFailed:false" using silicon in "Another value in memory when the program stops" c
"""
#include <stdlib.h>
/*@
  requires p != NULL ** Perm(*p, write);
  ensures Perm(*p, write) ** *p == \old(*p) + 1 ** \result == *p;
  exits Perm(*p, write) ** *p == \old(*p) ** \exit_status == n;
@*/
int next(int *p, int n) {
  *p = *p + 1;
  if (n > 0 && *p > 100) exit(n);
  return *p;
}
/*@
  requires p != NULL ** Perm(*p, write);
  ensures Perm(*p, write) ** \result == 2 * \old(*p) + 3;
  exits Perm(*p, write) ** \exit_status == 3 ** *p == \old(*p) + 2;
@*/
int twice(int *p) { return next(p, 0) + next(p, 3); }
"""

  vercors should fail withCode "exitsFailed:false" using silicon in "A function stops the program with another status" c
"""
#include <stdlib.h>

//@ exits \exit_status == 0;
void f(int x) { if (x > 0) exit(1); }
"""

  vercors should fail withCode "exitsFailed:false" using silicon in "The program stops with another status in a call" c
"""
#include <stdlib.h>

//@ ensures x <= 0;
//@ exits x > 0 && \exit_status == 1;
void f(int x) { if (x > 0) exit(1); }
//@ exits \exit_status == 0;
void g(int x) { f(x); }
"""

  vercors should fail withCode "postFailed:false" using silicon in "After a call that may exit, only its ensures clauses hold" c
"""
#include <stdlib.h>

//@ ensures x <= 0;
//@ exits true;
void f(int x) { if (x > 0) exit(1); }
//@ exits true;
void g(int x) { f(x); }
//@ ensures y == 0;
//@ exits true;
void h(int y) { f(y); }
"""

  vercors should error withCode "exitNotSpecified" in "A call of exit without an exits clause" c
"""
#include <stdlib.h>

void f(int x) { if (x > 0) exit(1); }
"""

  vercors should error withCode "exitNotSpecified" in "A call of a function that may exit without an exits clause" c
"""
#include <stdlib.h>

//@ exits \exit_status == 1;
void f(int x) { if (x > 0) exit(1); }
void g(int x) { f(x); }
"""

  vercors should verify using silicon in "An exits clause is about the original value of an argument" c
"""
#include <stdlib.h>
//@ exits \exit_status == n + 1;
void f(int n) { n = n + 1; exit(n); }
//@ exits \exit_status == m + 1;
int g(int m) { f(m); return 1; }
"""

  vercors should fail withCode "exitsFailed:false" using silicon in "An exits clause is not about a changed argument" c
"""
#include <stdlib.h>
//@ exits \exit_status == n;
void f(int n) { n = n + 1; exit(n); }
"""

  vercors should verify using silicon in "Casts to an integer round towards zero, and the target of a compound assignment is evaluated once" c
"""
#include <math.h>
#include <assert.h>
void f1() { int a = (int)(-1.5); assert(a == -1); int b = (int) 1.5; assert(b == 1); int c = (int)(-2.0); assert(c == -2); }
void f2() { assert(floor(-1.5) == -2.0); assert(ceil(-1.5) == -1.0); assert(round(-2.5) == -3.0); assert(round(2.5) == 3.0); assert(floor(2.5) == 2.0); assert(ceil(2.5) == 3.0); assert(floor(-2.0) == -2.0); assert(roundf(-0.4f) == 0.0f); }
void f3() { int a[4] = {0, 0, 0, 0}; int i = 0; a[i++] += 1; assert(i == 1); assert(a[0] == 1); a[i++]++; assert(i == 2); assert(a[1] == 1); ++a[i++]; assert(i == 3 && a[2] == 1); int k = a[--i] *= 5; assert(k == 5 && i == 2 && a[2] == 5); }
/*@ context p != NULL ** Perm(*p, write); ensures *p == \old(*p) + 1; ensures \result == \old(*p); @*/
int next(int *p) { *p = *p + 1; return *p - 1; }
void f4() { int a[4] = {0, 0, 0, 0}; int i = 0; a[next(&i)] += 2; assert(i == 1); assert(a[0] == 2); a[next(&i)] = a[next(&i)] + 1; assert(i == 3); }
void f5(int c) { int a[4] = {0, 0, 0, 0}; int i = 0; if (c > 0 && (a[i++] += 1) > 0) { assert(i == 1); } else { assert(c > 0 || i == 0); } assert(i <= 1); }
"""

  vercors should fail withCode "assertFailed:false" using silicon in "A cast of a negative number does not round down" c
"""
void f() {
  int a = (int) (-1.5);
  //@ assert a == -2;
}
"""

  vercors should fail withCode "assertFailed:false" using silicon in "An index with a side effect is not evaluated twice" c
"""
void f() {
  int a[4] = {0, 0, 0, 0};
  int i = 0;
  a[i++] += 1;
  //@ assert i == 2;
}
"""

  vercors should fail withCode "assertFailed:false" using silicon in "malloc of zero elements does not imply false" c
"""
#include <stdlib.h>
void f() { int *p = (int*) malloc(0 * sizeof(int)); if (p != NULL) { /*@ assert false; @*/ } }
"""

  vercors should verify using silicon in "malloc of possibly zero elements" c
"""
#include <stdlib.h>
//@ requires n >= 0;
void f(int n) {
  int *p = (int*) malloc(n * sizeof(int));
  if (p != NULL) {
    //@ assert n > 0 ==> \pointer_length(p) == n;
    if (n > 3) p[3] = 1;
    free(p);
  }
}
"""

  vercors should fail withCode "ptrBlock" using silicon in "malloc with the size of a smaller integer type" c
"""
#include <stdlib.h>
void f() { long long *p = (long long*) malloc(16 * sizeof(int)); if (p != NULL) { p[10] = 1; } }
"""

  vercors should error withCode "unsupportedCast" in "Cast of a pointer to int to a pointer to long long" c
"""
#include <stdlib.h>
void f() { int *q = (int*) malloc(16 * sizeof(int)); if (q != NULL) { long long *p = (long long*) q; p[10] = 1; } }
"""

  vercors should error withCode "unsupportedCast" in "Cast of a pointer to float to a pointer to double" c
"""
#include <stdlib.h>
void f() { float *q = (float*) malloc(16 * sizeof(float)); if (q != NULL) { double *p = (double*) q; p[10] = 1; } }
"""

  vercors should fail withCode "ptrBlock" using silicon in "Cast of a pointer to int to a pointer to long long by way of void" c
"""
#include <stdlib.h>
void f() { int *q = (int*) malloc(16 * sizeof(int)); if (q != NULL) { void *v = (void*) q; long long *p = (long long*) v; p[10] = 1; } }
"""

  vercors should verify using silicon in "Cast of a pointer to void and back" c
"""
#include <stdlib.h>
void f() {
  int *q = (int*) malloc(16 * sizeof(int));
  if (q != NULL) {
    void *v = (void*) q;
    int *p = (int*) v;
    p[10] = 1;
    //@ assert q[10] == 1;
  }
}
"""

  vercors should fail withCode "assertFailed:false" using silicon in "int and long long may have different sizes" c
"""
void f() { /*@ assert sizeof(int) == sizeof(long long); @*/ }
"""

  // A local array is gone at the end of its block
  vercors should verify using silicon in "local arrays with jumps out of their block" c """
#include <stdbool.h>
//@ ensures c ==> \result == 3;
int ret(bool c) {
  int x[4];
  x[0] = 3;
  if (c) { return x[0]; }
  int y[2] = {1, 2}, z[2][3];
  z[0][0] = y[1];
  return y[0];
}
//@ requires n > 0;
//@ ensures \result == 5;
int loop(int n) {
  int r = 5;
  //@ loop_invariant 0 <= i && i <= n && r == 5;
  for (int i = 0; i < n; i++) {
    int t[3];
    t[1] = 5;
    if (i == 7) { r = t[1]; break; }
    if (i == 5) { continue; }
    r = t[1];
  }
  return r;
}
//@ requires n > 0;
void sized(int n) {
  int x[n];
  //@ loop_invariant 0 <= i && i <= n;
  //@ loop_invariant (\forall* int j; 0 <= j && j < n; Perm({:x[j]:}, write));
  for (int i = 0; i < n; i++) { x[i] = i; }
}
"""

  vercors should fail withCode "assignFieldFailed" using silicon in "a local array that is used after its block" c """
void f() {
  int *p;
  {
    int x[8];
    p = x;
  }
  p[0] = 1;
}
"""

  vercors should fail withCode "postFailed:perm" using silicon in "a function that returns its local array" c """
//@ ensures \result != NULL ** \pointer_length(\result) == 8 ** Perm(\result[0], write);
int *f() {
  int x[8];
  return x;
}
"""

  vercors should fail withCode "localArrayInUse" using silicon in "a local array whose permission does not come back" c """
//@ requires n > 0 && n < 8;
//@ requires x != NULL ** \pointer_length(x) == 8 ** (\forall* int j; 0 <= j && j < 8; Perm({:x[j]:}, write));
void take(int n, int *x);
void g(int n) {
  int x[8];
  if (n > 0 && n < 8) take(n, x);
}
"""

  vercors should fail withCode "assignFieldFailed" using silicon in "a local whose address is used after its block" c
"""
void f() {
  int *p;
  {
    int x = 1;
    p = &x;
  }
  *p = 2;
}
"""

  vercors should fail withCode "assignFieldFailed" using silicon in "a struct whose address is used after its block" c
"""
struct S { int a; };
void f() {
  struct S *p;
  {
    struct S s;
    p = &s;
  }
  p->a = 2;
}
"""

  vercors should fail withCode "postFailed:perm" using silicon in "a function that returns the address of its parameter" c
"""
//@ ensures \result != NULL ** Perm(*\result, write);
int *f(int x) { return &x; }
"""

  vercors should error withCode "localInUse" in "a local whose permission does not come back" c
"""
//@ requires p != NULL ** Perm(*p, write);
void take(int *p);
void f() { int x = 1; take(&x); }
"""

  vercors should verify using silicon in "locals whose address is taken, with jumps out of their block" c
"""
#include <stdlib.h>
struct S { int a; };
//@ context p != NULL ** Perm(*p, write); ensures *p == 1;
void callee(int *p) { *p = 1; }
void ok1() { int x = 0; callee(&x); /*@ assert x == 1; @*/ }
//@ ensures \result == 1;
int ok2(int c) { int x = 0; callee(&x); if (c) { int y[3]; y[0] = 1; return y[0]; } return x; }
int ok3(int n) { int r = 0; for (int i = 0; i < 3; i++) { int x = 0; int t[2]; if (i == 2) break; t[0] = i; callee(&x); if (n > 5) continue; if (n == 4) return t[0]; r = x; } return r; }
//@ context p != NULL ** Perm(p->a, write); ensures p->a == 3;
void setS(struct S *p) { p->a = 3; }
//@ ensures \result == 3;
int ok4() { struct S s; setS(&s); return s.a; }
//@ requires x > 0; ensures \result == 1;
int ok5(int x) { callee(&x); return x; }
void ok6(int n) { if (n <= 0) return; int x[4]; x[0] = 1; }
//@ ensures Perm(\result.a, write) ** \result.a == 3;
struct S ok7() { struct S s; setS(&s); return s; }
"""
}
