package vct.test.integration.examples

import vct.test.integration.helper.VercorsSpec

class CPPSpec extends VercorsSpec {
  // A failing precondition that is just a boolean parameter used to crash VerCors
  vercors should fail withCode "preFailed:false" using silicon in "Failing precondition that is a boolean parameter" cpp
"""
//@ requires b;
void check(bool b);

void f(int* p) {
  check(p != nullptr);
}
"""

  // int was taken to be unsigned, and negating it looped forever
  vercors should verify using silicon in "Negation of an int" cpp
"""
//@ requires -100 < b && b < 100;
//@ ensures \result == -b;
int f(int b) {
  return -b;
}
"""

  vercors should verify using silicon in "Negation of an unsigned int" cpp
"""
unsigned int g(unsigned int b) {
  return -b;
}
"""

  vercors should verify using silicon example "concepts/cpp/Arrays.cpp"
  vercors should verify using silicon example "concepts/cpp/Conditionals.cpp"
  vercors should verify using silicon example "concepts/cpp/Loops.cpp"
  vercors should verify using silicon example "concepts/cpp/Namespaces.cpp"
  vercors should error withCode "noSuchName" example "concepts/cpp/NamespacesDoNotFindWithoutNamespacePrefix.cpp"
  vercors should verify using silicon example "concepts/cpp/Operators.cpp"
  vercors should verify using silicon example "concepts/cpp/Pointers.cpp"
  vercors should verify using silicon example "concepts/cpp/Scoping.cpp"
  vercors should verify using silicon example "concepts/cpp/Types.cpp"

  vercors should verify using silicon example "concepts/cpp/methods/AbstractMethod.cpp"
  vercors should verify using silicon example "concepts/cpp/methods/ContextAndContextEverywhere.cpp"
  vercors should verify using silicon example "concepts/cpp/methods/Decreases.cpp"
  vercors should verify using silicon example "concepts/cpp/methods/GhostMethodsAndVariables.cpp"
  vercors should verify using silicon example "concepts/cpp/methods/GhostParamsAndResults.cpp"
  vercors should verify using silicon example "concepts/cpp/methods/InlineFunction.cpp"
  vercors should verify using silicon example "concepts/cpp/methods/Overloading.cpp"
  vercors should verify using silicon example "concepts/cpp/methods/Permissions.cpp"
  vercors should verify using silicon example "concepts/cpp/methods/Predicates.cpp"
  vercors should verify using silicon example "concepts/cpp/methods/PureGhostMethod.cpp"

  // Structs and classes
  vercors should verify using silicon example "concepts/cpp/Structs.cpp"

  // Constructors
  vercors should verify using silicon in "Constructor with member initializer list" cpp
"""
struct P {
  int x;
  int y;

  //@ ensures x == a && y == b;
  P(int a, int b) : x(a), y(b) {}
};

//@ ensures \result == 3;
int f() {
  P p(1, 2);
  return p.x + p.y;
}
"""

  vercors should verify using silicon in "Constructor assigning fields in its body, called as P(5)" cpp
"""
struct P {
  int x;
  int y;

  //@ ensures x == a && y == 0;
  P(int a) {
    x = a;
    y = 0;
  }
};

//@ ensures \result == 5;
int f() {
  P p = P(5);
  return p.x + p.y;
}
"""

  vercors should fail withCode "postFailed:false" using silicon in "Wrong postcondition after a constructor" cpp
"""
struct P {
  int x;

  //@ ensures x == a;
  P(int a) : x(a) {}
};

//@ ensures \result == 2;
int f() {
  P p(1);
  return p.x;
}
"""

  // Member functions
  vercors should verify using silicon in "Member functions called on a struct value" cpp
"""
struct Counter {
  int count;

  //@ context Perm(count, write);
  //@ ensures count == \old(count) + 1;
  void inc() {
    count = count + 1;
  }

  //@ context Perm(this->count, 1\2);
  //@ ensures \result == this->count;
  int get() {
    return this->count;
  }
};

//@ ensures \result == 2;
int f() {
  Counter c;
  c.count = 0;
  c.inc();
  c.inc();
  return c.get();
}
"""

  vercors should verify using silicon in "Member functions calling each other, called through a pointer" cpp
"""
struct Counter {
  int count;

  //@ context Perm(count, write);
  //@ ensures count == \old(count) + 1;
  void inc() {
    count = count + 1;
  }

  //@ context Perm(count, write);
  //@ ensures count == \old(count) + 2;
  void inc2() {
    inc();
    inc();
  }
};

//@ context p != NULL ** Perm(p->count, write);
//@ ensures p->count == \old(p->count) + 2;
void f(Counter* p) {
  p->inc2();
}
"""

  vercors should verify using silicon in "Member functions and a constructor defined outside of the class" cpp
"""
class Counter {
public:
  int count;
  Counter(int start);
  void inc();
  int get();
};

//@ ensures count == start;
Counter::Counter(int start) {
  count = start;
}

//@ context Perm(count, write);
//@ ensures count == \old(count) + 1;
void Counter::inc() {
  count = count + 1;
}

//@ context Perm(count, 1\2);
//@ ensures \result == count;
int Counter::get() {
  return this->count;
}

//@ ensures \result == 6;
int f() {
  Counter c(4);
  c.inc();
  c.inc();
  return c.get();
}
"""

  vercors should fail withCode "postFailed:false" using silicon in "Member function defined outside of the class with a wrong postcondition" cpp
"""
struct Counter {
  int count;
  void inc();
};

//@ context Perm(count, write);
//@ ensures count == \old(count) + 2;
void Counter::inc() {
  count = count + 1;
}
"""

  // const only restricts writes, which the compiler checks; VerCors ignores it
  vercors should verify using silicon in "Const qualifiers" cpp
"""
struct Counter {
  int count;

  //@ context Perm(count, 1\2);
  //@ ensures \result == count;
  int get() const {
    return count;
  }
};

//@ context p != NULL ** \pointer_length(p) == 2 ** Perm(p[0], 1\2) ** Perm(p[1], 1\2);
//@ ensures \result == p[0] + p[1];
int sum(const int* const p) {
  const int a = p[0];
  return a + p[1];
}
"""

  vercors should verify using silicon in "Calls to functions with a variable number of arguments" cpp
"""
#include <stdio.h>

//@ ensures \result == x;
int first(int x, ...);

//@ requires x == 3;
void f(int x) {
  printf("%d and %d\n", x, x + 1);
  int y = first(x, 1, 2);
  //@ assert y == 3;
}
"""

  vercors should verify using silicon in "Nothing after exit is executed" cpp
"""
#include <stdlib.h>

//@ exits \exit_status == 1;
void f(int x) {
  if (x < 0) {
    exit(EXIT_FAILURE);
  }
  //@ assert x >= 0;
}
"""

  vercors should verify using silicon in "Unique pointer types" cpp
"""
//@ context x != NULL ** \pointer_length(x) == 1 ** Perm(x[0], write);
//@ context y != NULL ** \pointer_length(y) == 1 ** Perm(y[0], write);
void f(/*@ unique<1> @*/ int* x, /*@ unique<2> @*/ int* y) {
  x[0] = 1;
  y[0] = 2;
  //@ assert x[0] == 1;
}
"""

  vercors should error withCode "disallowedQualifiedCoercion" in "Assigning between different unique pointer types" cpp
"""
void f(/*@ unique<1> @*/ int* x, /*@ unique<2> @*/ int* y) {
  y = x;
}
"""

  // The linkage does not matter for verification
  vercors should verify using silicon in "Declarations with C linkage" cpp
"""
extern "C" {
//@ ensures \result == x * 2;
int twice(int x) {
  return x + x;
}
}

extern "C" /*@ ensures \result == 8; @*/ int eight() {
  return twice(4);
}
"""

  // Other preprocessor directives used to be taken for line markers
  vercors should verify using silicon in "Loop with a pragma" cpp
"""
//@ ensures \result == 4;
int count() {
  int s = 0;
  //@ loop_invariant 0 <= i && i <= 4 && s == i;
  #pragma unroll
  for (int i = 0; i < 4; i++) {
    s = s + 1;
  }
  return s;
}
"""

  // A global constant is its value, and needs no permission
  vercors should verify using silicon in "Global constant" cpp
"""
const int N = 64;

//@ ensures \result == N + 1;
int f() {
  return N + 1;
}
"""

  vercors should fail withCode "memberFunctionOnNull" using silicon in "Calling a member function on a possibly null pointer" cpp
"""
struct Counter {
  int count;

  //@ context Perm(count, write);
  void inc() {
    count = count + 1;
  }
};

void f(Counter* p) {
  p->inc();
}
"""

  vercors should fail withCode "assertFailed:false" using silicon in "Member function of a class with private fields" cpp
"""
class Counter {
private:
  int count;
public:
  //@ context Perm(count, write);
  //@ ensures count == 0;
  void reset() {
    count = 0;
  }
};

//@ ensures true;
void f() {
  Counter c;
  c.reset();
  //@ assert false;
}
"""

  vercors should verify using silicon in "malloc and free" cpp
"""
#include <stdlib.h>

//@ ensures \result == 3;
int f() {
  int* a = (int*) malloc(4 * sizeof(int));
  //@ assume a != NULL;
  a[0] = 1;
  a[3] = 2;
  int r = a[0] + a[3];
  free(a);
  return r;
}
"""

  vercors should fail withCode "ptrBlock" using silicon in "Access beyond a malloc-ed block" cpp
"""
#include <stdlib.h>

void f() {
  int* a = (int*) malloc(4 * sizeof(int));
  //@ assume a != NULL;
  a[4] = 1;
}
"""

  vercors should verify using silicon in "C-style casts between numbers" cpp
"""
//@ ensures \result == 2;
int f(float x) {
  int i = (int) 2.5f;
  float y = (float) i;
  return i;
}
"""

  vercors should verify using silicon in "Struct with fields" cpp
"""
struct P {
  int x;
  int y;
};

//@ ensures \result == 3;
int f() {
  P p;
  p.x = 1;
  p.y = 2;
  return p.x + p.y;
}
"""

  vercors should verify using silicon in "Class with access specifiers" cpp
"""
class P {
public:
  int x;
private:
  int y;
};

//@ ensures \result == 1;
int f() {
  P p;
  p.x = 1;
  return p.x;
}
"""

  vercors should verify using silicon in "Struct fields through a pointer" cpp
"""
struct P {
  int x;
  int y;
};

//@ context p != NULL ** Perm(p->x, write) ** Perm(p->y, 1\2);
//@ ensures p->x == \old(p->x) + p->y;
void add(P* p) {
  p->x = p->x + p->y;
}
"""

  vercors should verify using silicon in "Struct passed by value" cpp
"""
struct P {
  int x;
  int y;
};

//@ context Perm(p.x, read) ** Perm(p.y, read);
//@ ensures \result == p.x + p.y;
int sum(P p) {
  return p.x + p.y;
}
"""

  vercors should fail withCode "postFailed:false" using silicon in "Wrong postcondition about a struct field" cpp
"""
struct P {
  int x;
};

//@ ensures \result == 2;
int f() {
  P p;
  p.x = 1;
  return p.x;
}
"""

  vercors should verify using silicon in "Declaring a pointer to a struct is not a multiplication" cpp
"""
struct P { int x; };
void f() {
  P p;
  P *q;
  q = &p;
}
"""

  vercors should verify using silicon in "Declaring a pointer to a typedef or a type parameter is not a multiplication" cpp
"""
typedef int number;
template <class T>
//@ context p != NULL ** \pointer_length(p) >= 1 ** Perm(p[0], 1\2);
//@ ensures \result == p[0];
T first(T *p) {
  T *q;
  q = p;
  return q[0];
}
//@ context p != NULL ** \pointer_length(p) >= 1 ** Perm(p[0], 1\2);
unsigned int g(unsigned int *p) {
  number *n;
  return first<unsigned int>(p);
}
"""

  vercors should verify using silicon in "Elaborated struct type names" cpp
"""
struct P { int x; };
void f() {
  struct P p;
  struct P *q;
  q = &p;
  q->x = 1;
}
"""

  vercors should verify using silicon in "Two structs with the same field names" cpp
"""
struct A { int x; };
struct B { int x; };
//@ ensures \result == 3;
int f() {
  A a;
  B b;
  a.x = 1;
  b.x = 2;
  return a.x + b.x;
}
"""

  vercors should error withCode "preprocessorError" in "Source file with preprocessor error" cpp
  """
  #define foo(
  """

  vercors should verify using silicon in "Character literal" cpp
  """
  char a = 'a';
  char b = '\u0062';
  """

  vercors should error withCode "parseError" in "Multicharacter literal" cpp
  """
  char c = 'bad!';
  """

  vercors should error withCode "parseError" in "Unrepresentable character literal" cpp
  """
  char d = 'é';
  """

  // Only a comment whose first non-blank character is @ is a specification
  vercors should verify using silicon in "Doxygen comment with @param" cpp
"""
//! Doubles x
//! @param x the value, see also me@example.com
int twice(int x) { return 2 * x; }
"""

  vercors should fail withCode "assertFailed:false" using silicon in "Line specification with a space before @" cpp
"""
void f() {
  // @ assert false;
}
"""

  vercors should error withCode "parseError" in "Contract before extern \"C\" with a block" cpp
"""
/*@ requires true; @*/
extern "C" {
  void f() {}
}
"""

  // Adjacent string literals are one string
  vercors should verify using silicon in "Adjacent string literals" cpp
"""
#include <stdio.h>
void f() {
  printf("a, " "b\n");
}
"""

  // A string literal as a char *: a non-null pointer whose characters cannot
  // be read in verified code
  vercors should verify using silicon in "String literal as a char pointer" cpp
"""
const char *name = "sample";
void f() {
  const char *s = "abc";
  //@ assert s != NULL;
}
"""

  vercors should fail withCode "ptrPerm" using silicon in "Reading a character of a string literal" cpp
"""
void f() {
  const char *s = "abc";
  char c = s[0];
}
"""

  // `T x(a, b);` in a function body calls the constructor of T
  vercors should verify using silicon in "Constructor call with variables as arguments" cpp
"""
class P {
public:
  int x;
  int y;
  P(int a, int b) { x = a; y = b; }
};

void f() {
  int a = 1;
  int b = 2;
  P p(a, b);
}
"""

  // Spec keywords are names outside specifications
  vercors should verify using silicon in "Variables named like spec keywords" cpp
"""
int f() {
  int vector = 1;
  int unique = 2;
  int reveal = 3;
  return vector + unique + reveal;
}
"""

  // A call may leave out parameters with a default argument
  vercors should verify using silicon in "Default argument" cpp
"""
//@ ensures \result == x + y;
int add(int x, int y = 2) { return x + y; }

void f() {
  int a = add(1);
  int b = add(1, 3);
  //@ assert a == 3 && b == 4;
}
"""

  vercors should error withCode "notApplicable" in "Too few arguments without a default" cpp
"""
int add(int x, int y) { return x + y; }
void f() { int a = add(1); }
"""

  // `{}` as an argument for a pointer parameter is null
  vercors should verify using silicon in "Empty braces for a pointer argument" cpp
"""
#include <ctime>
void f() {
  std::time({});
}
"""

  // Integer literals: hexadecimal, octal, binary, digit separators, suffixes
  vercors should verify using silicon in "Integer literals in other bases" cpp
"""
void f() {
  int a = 0x1F;
  int b = 017;
  int c = 0b101;
  long d = 1'000'000L;
  unsigned int e = 10u;
  //@ assert a == 31 && b == 15 && c == 5 && d == 1000000 && e == 10;
}
"""

  // Bitwise operations on local variables (int is 32 bits)
  vercors should verify using silicon in "Bitwise and on a local variable" cpp
"""
void f() {
  int a = 6;
  int b = a & 3;
  //@ assert b == 2;
}
"""

  // *(p + 1) is a dereference (it used to be read as a call of the
  // specification value *)
  vercors should verify using silicon in "Dereference of pointer arithmetic" cpp
"""
//@ context p != NULL ** \pointer_length(p) >= 2 ** Perm(p[1], write);
//@ ensures p[1] == 3;
void g(int *p) {
  *(p + 1) = 3;
}
"""

  vercors should verify using silicon in "switch with case and default" cpp
"""
//@ ensures \result == (x == 0 ? 10 : x == 1 ? 20 : 30);
int f(int x) {
  int r;
  switch (x) {
  case 0:
    r = 10;
    break;
  case 1:
    r = 20;
    break;
  default:
    r = 30;
  }
  return r;
}
"""

  vercors should verify using silicon in "static_cast and reinterpret_cast" cpp
"""
#include <stdlib.h>
void f() {
  int x = static_cast<int>(3);
  int *p = reinterpret_cast<int *>(calloc(4, sizeof(int)));
  if (p != NULL) {
    p[3] = x;
    free(p);
  }
}
"""

  // static on a global only gives it internal linkage
  vercors should verify using silicon in "Static global variable" cpp
"""
static int counter = 0;
//@ context Perm(counter, write);
void f() { counter = counter + 1; }
"""

  vercors should error withCode "parseError" in "Static local variable" cpp
"""
void f() { static int counter = 0; }
"""

  // do ... while: the body runs at least once; continue checks the condition
  vercors should verify using silicon in "do-while loop" cpp
"""
//@ ensures \result == 1;
int f() {
  int i = 0;
  //@ loop_invariant i >= 0 && i <= 1;
  do {
    i = i + 1;
  } while (i < 1);
  return i;
}
"""

  vercors should error withCode "parseError" in "continue in a do-while loop" cpp
"""
void f() {
  int i = 0;
  do {
    i = i + 1;
    continue;
  } while (i < 3);
}
"""

  // Function templates: each use with arguments is an instance
  vercors should verify using silicon in "Function template with a value and a type parameter" cpp
"""
template <int N, typename T>
//@ ensures \result == x * N;
T scale(T x) {
  return x * N;
}

void f() {
  int a = scale<2, int>(3);
  int b = scale<3, int>(3);
  //@ assert a == 6 && b == 9;
}
"""

  vercors should error withCode "parseError" in "Template argument that is not a literal" cpp
"""
template <int N>
int scale(int x) { return x * N; }

void f(int n) {
  int a = scale<n>(3);
}
"""

  // A const reference parameter is passed like a value
  vercors should verify using silicon in "const reference parameter" cpp
"""
struct P {
  int x;
};

//@ context Perm(p.x, 1\2);
//@ ensures \result == p.x + 1;
int next(const P &p) {
  return p.x + 1;
}
"""

  // The argument changes at the caller too
  vercors should verify using silicon in "Non-const reference parameter" cpp
"""
//@ context Perm(x, write);
//@ ensures x == \old(x) + 1;
void inc(int &x) { x = x + 1; }
void f() {
  int y = 3;
  inc(y);
  //@ assert y == 4;
}
"""

  // float arithmetic has a float type, which is promoted to double
  vercors should verify using silicon in "float arithmetic passed to a double parameter" cpp
"""
#include <math.h>
void f() {
  float a = 1.0f;
  float b = 2.0f;
  double d = fabs(a - b);
  //@ assert d >= 0;
}
"""

  // A for loop with two variables
  vercors should verify using silicon in "for loop with two variables" cpp
"""
//@ ensures \result == 10;
int f() {
  int b = 0;
  //@ loop_invariant 0 <= a && a <= 5 && b == 2 * a;
  for (int a = 0, c = 0; a < 5; a++, c++) {
    b = b + 2;
  }
  return b;
}
"""

  // A local whose address is taken is on the heap: a loop invariant can keep
  // its permission with Perm(x, write)
  vercors should verify using silicon in "Loop with a local whose address is taken" cpp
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

  // The literal 0 is the null pointer
  vercors should verify using silicon in "Pointer initialized with 0" cpp
"""
void f() {
  int *p = 0;
  //@ assert p == NULL;
}
"""

  vercors should verify using silicon in "memset to zero" cpp
"""
#include <string.h>
#include <stdlib.h>
void f() {
  int *p = (int *) malloc(4 * sizeof(int));
  if (p != NULL) {
    memset(p, 0, 4 * sizeof(int));
    //@ assert p[3] == 0;
    free(p);
  }
}
"""

  vercors should verify using silicon in "A function that calls a function that may exit, may exit too" cpp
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

  vercors should verify using silicon in "What holds when the program stops can be about memory" cpp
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

  vercors should fail withCode "exitsFailed:false" using silicon in "Another value in memory when the program stops" cpp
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

  vercors should fail withCode "exitsFailed:false" using silicon in "A function stops the program with another status" cpp
"""
#include <stdlib.h>

//@ exits \exit_status == 0;
void f(int x) { if (x > 0) exit(1); }
"""

  vercors should fail withCode "exitsFailed:false" using silicon in "The program stops with another status in a call" cpp
"""
#include <stdlib.h>

//@ ensures x <= 0;
//@ exits x > 0 && \exit_status == 1;
void f(int x) { if (x > 0) exit(1); }
//@ exits \exit_status == 0;
void g(int x) { f(x); }
"""

  vercors should fail withCode "postFailed:false" using silicon in "After a call that may exit, only its ensures clauses hold" cpp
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

  vercors should error withCode "exitNotSpecified" in "A call of exit without an exits clause" cpp
"""
#include <stdlib.h>

void f(int x) { if (x > 0) exit(1); }
"""

  vercors should error withCode "exitNotSpecified" in "A call of a function that may exit without an exits clause" cpp
"""
#include <stdlib.h>

//@ exits \exit_status == 1;
void f(int x) { if (x > 0) exit(1); }
void g(int x) { f(x); }
"""

  vercors should verify using silicon in "An exits clause is about the original value of an argument" cpp
"""
#include <stdlib.h>
//@ exits \exit_status == n + 1;
void f(int n) { n = n + 1; exit(n); }
//@ exits \exit_status == m + 1;
int g(int m) { f(m); return 1; }
"""

  vercors should fail withCode "exitsFailed:false" using silicon in "An exits clause is not about a changed argument" cpp
"""
#include <stdlib.h>
//@ exits \exit_status == n;
void f(int n) { n = n + 1; exit(n); }
"""

  vercors should verify using silicon in "Casts to an integer round towards zero, and the target of a compound assignment is evaluated once" cpp
"""
#include <assert.h>
void f1() { int a = (int)(-1.5); assert(a == -1); int b = (int) 1.5; assert(b == 1); int c = (int)(-2.0); assert(c == -2); }
void f3() { int a[4] = {0, 0, 0, 0}; int i = 0; a[i++] += 1; assert(i == 1); assert(a[0] == 1); a[i++]++; assert(i == 2); assert(a[1] == 1); ++a[i++]; assert(i == 3 && a[2] == 1); int k = a[--i] *= 5; assert(k == 5 && i == 2 && a[2] == 5); }
/*@ context p != NULL ** Perm(*p, write); ensures *p == \old(*p) + 1; ensures \result == \old(*p); @*/
int next(int *p) { *p = *p + 1; return *p - 1; }
void f4() { int a[4] = {0, 0, 0, 0}; int i = 0; a[next(&i)] += 2; assert(i == 1); assert(a[0] == 2); a[next(&i)] = a[next(&i)] + 1; assert(i == 3); }
void f5(int c) { int a[4] = {0, 0, 0, 0}; int i = 0; if (c > 0 && (a[i++] += 1) > 0) { assert(i == 1); } else { assert(c > 0 || i == 0); } assert(i <= 1); }
"""

  vercors should fail withCode "assertFailed:false" using silicon in "A cast of a negative number does not round down" cpp
"""
void f() {
  int a = (int) (-1.5);
  //@ assert a == -2;
}
"""

  vercors should fail withCode "assertFailed:false" using silicon in "An index with a side effect is not evaluated twice" cpp
"""
void f() {
  int a[4] = {0, 0, 0, 0};
  int i = 0;
  a[i++] += 1;
  //@ assert i == 2;
}
"""

  vercors should fail withCode "assertFailed:false" using silicon in "malloc of zero elements does not imply false" cpp
"""
#include <stdlib.h>
void f() { int *p = (int*) malloc(0 * sizeof(int)); if (p != NULL) { /*@ assert false; @*/ } }
"""

  vercors should verify using silicon in "malloc of possibly zero elements" cpp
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

  vercors should fail withCode "ptrBlock" using silicon in "malloc with the size of a smaller integer type" cpp
"""
#include <stdlib.h>
void f() { long long *p = (long long*) malloc(16 * sizeof(int)); if (p != NULL) { p[10] = 1; } }
"""

  vercors should error withCode "unsupportedCast" in "Cast of a pointer to int to a pointer to long long" cpp
"""
#include <stdlib.h>
void f() { int *q = (int*) malloc(16 * sizeof(int)); if (q != NULL) { long long *p = (long long*) q; p[10] = 1; } }
"""

  vercors should error withCode "unsupportedCast" in "Cast of a pointer to float to a pointer to double" cpp
"""
#include <stdlib.h>
void f() { float *q = (float*) malloc(16 * sizeof(float)); if (q != NULL) { double *p = (double*) q; p[10] = 1; } }
"""

  vercors should fail withCode "ptrBlock" using silicon in "Cast of a pointer to int to a pointer to long long by way of void" cpp
"""
#include <stdlib.h>
void f() { int *q = (int*) malloc(16 * sizeof(int)); if (q != NULL) { void *v = (void*) q; long long *p = (long long*) v; p[10] = 1; } }
"""

  vercors should verify using silicon in "Cast of a pointer to void and back" cpp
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

  vercors should fail withCode "assertFailed:false" using silicon flags("--check-integer-bounds", "--target", "x86_64-linux-unknown") in "Cast of a negative int to unsigned int" cpp
"""
void f() { int x = -1; bool b = (unsigned int) x > 5; /*@ assert !b; @*/ }
"""

  vercors should fail withCode "assertFailed:false" using silicon flags("--check-integer-bounds", "--target", "x86_64-linux-unknown") in "Division of a negative int by an unsigned int" cpp
"""
void f() { int x = -8; unsigned int u = 2; unsigned int q = x / u; /*@ assert q == -4; @*/ }
"""

  vercors should verify using silicon flags("--check-integer-bounds", "--target", "x86_64-linux-unknown") in "Comparison of a long long with an unsigned int" cpp
"""
void f() { long long x = -1; unsigned int u = 5; bool b = x < u; /*@ assert b; @*/ }
"""

  vercors should fail withCode "assignFieldFailed" using silicon in "a local whose address is used after its block" cpp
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

  vercors should fail withCode "assignFieldFailed" using silicon in "a struct whose address is used after its block" cpp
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

  vercors should fail withCode "postFailed:perm" using silicon in "a function that returns the address of its parameter" cpp
"""
//@ ensures \result != NULL ** Perm(*\result, write);
int *f(int x) { return &x; }
"""

  vercors should error withCode "localInUse" in "a local whose permission does not come back" cpp
"""
//@ requires p != NULL ** Perm(*p, write);
void take(int *p);
void f() { int x = 1; take(&x); }
"""

  vercors should verify using silicon in "locals whose address is taken, with jumps out of their block" cpp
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

  vercors should fail withCode "assignFieldFailed" using silicon in "a local array that is used after its block" cpp
"""
void f() {
  int *p;
  {
    int x[8];
    p = x;
  }
  p[0] = 1;
}
"""

  // A declaration belongs to the definition with the same parameters
  vercors should verify using silicon in "declarations and definitions of overloads" cpp
"""
//@ ensures \result == 1;
int f(int x);
//@ ensures \result == 2;
int f(bool x) { return 2; }
//@ ensures \result == 3;
int f(int x, int y) { return 3; }
void g() {
  int a = f(3);
  int b = f(true);
  int c = f(3, 4);
  //@ assert a == 1 && b == 2 && c == 3;
}
"""

  vercors should fail withCode "postFailed:false" using silicon in "a definition after the definition of an overload" cpp
"""
//@ ensures \result == 1;
int f(int x);
//@ ensures \result == 2;
int f(bool x) { return 2; }
int f(int y) { return 3; }
"""

  vercors should fail withCode "postFailed:false" using silicon in "a definition with its parameters written in another way" cpp
"""
typedef unsigned int uint;
//@ ensures \result == 1;
int f(const uint x, int p[]);
int f(unsigned int y, int *q) { return 3; }
"""

  vercors should verify using silicon in "a contract of a declaration about its parameters" cpp
"""
//@ requires x > 0;
//@ ensures \result == x + 1;
int f(int x);
int f(int y) { return y + 1; }
void g() {
  int a = f(3);
  //@ assert a == 4;
}
"""

  vercors should fail withCode "postFailed:false" using silicon in "a wrong contract of a declaration about its parameters" cpp
"""
//@ requires x > 0;
//@ ensures \result == x + 1;
int f(int x);
int f(int y) { return y + 2; }
"""

  vercors should fail withCode "assertFailed:false" using silicon in "the overload without conversions is called" cpp
"""
//@ ensures \result == 1;
int f(long long x) { return 1; }
//@ ensures \result == 2;
int f(int x) { return 2; }
//@ ensures \result == 3;
int f(bool x) { return 3; }
void g(long long l) {
  int a = f(l);
  int b = f(3);
  int c = f(true);
  //@ assert a == 1;
  //@ assert b == 2;
  //@ assert c == 1 || c == 2;
}
"""
}
