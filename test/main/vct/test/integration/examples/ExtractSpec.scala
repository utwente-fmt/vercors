package vct.test.integration.examples

import vct.test.integration.helper.VercorsSpec

class ExtractSpec extends VercorsSpec {
  // An example of extract and frame in each language
  vercors should verify using anyBackend example "concepts/extract/knowledge-framing.pvl"
  vercors should verify using silicon example "concepts/extract/knowledge-framing.c"
  vercors should verify using silicon example "concepts/extract/knowledge-framing.cpp"
  vercors should verify using silicon example "concepts/extract/KnowledgeFraming.java"

  // The forms of frame: contract in the same comment as the opening brace, or
  // in separate comments before it; with or without extract
  vercors should verify using silicon in "Frame with its contract in the same comment" c
"""
//@ context a != NULL ** \pointer_length(a) == 1 ** Perm(a[0], write);
void f(int* a) {
  /*@ frame context a != NULL ** \pointer_length(a) == 1 ** Perm(a[0], write);
      ensures a[0] == \old(a[0]) + 1; { @*/
  a[0] = a[0] + 1;
  /*@ } @*/
}
"""

  vercors should verify using silicon in "Extract frame with its contract in the same comment" c
"""
//@ context a != NULL ** \pointer_length(a) == 1 ** Perm(a[0], write);
void f(int* a) {
  int x = 1;
  /*@ extract frame
    context a != NULL ** \pointer_length(a) == 1 ** Perm(a[0], write);
    ensures a[0] == \old(a[0]) + 1; { @*/
  a[0] = a[0] + 1;
  /*@ } @*/
}
"""

  vercors should verify using silicon in "Extract frame with its contract in a separate comment" c
"""
//@ context a != NULL ** \pointer_length(a) == 1 ** Perm(a[0], write);
void f(int* a) {
  /*@ extract frame @*/
  /*@ context a != NULL ** \pointer_length(a) == 1 ** Perm(a[0], write);
      ensures a[0] == \old(a[0]) + 1; @*/
  /*@ { @*/
  a[0] = a[0] + 1;
  /*@ } @*/
}
"""

  // extract_body is only for GPU kernels; before a loop it used to be ignored
  vercors should error withCode "parseError" in "extract_body before a loop" c
"""
/*@ context a != NULL;
    context Perm(a[0], write);*/
void f(int* a) {

  int j = 0;
  /*@ extract_body
   loop_invariant Perm(a[0], write); */
  while (j < 4) {
    a[0] = a[0] + 1;
  }
}
"""

  // Contract clauses after extract belong to the loop that follows
  vercors should verify using silicon in "Extract with the loop invariant in the same comment" c
"""
//@ context a != NULL ** \pointer_length(a) == 1 ** Perm(a[0], write);
//@ requires a[0] == 0;
//@ ensures a[0] == 4;
void f(int* a) {
  /*@ extract
    loop_invariant 0 <= j && j <= 4;
    loop_invariant a != NULL ** \pointer_length(a) == 1 ** Perm(a[0], write);
    loop_invariant a[0] == j; @*/
  for (int j = 0; j < 4; j++) {
    a[0] = a[0] + 1;
  }
}
"""

  vercors should verify using silicon in "Extract with decreases, and the loop contract in a separate comment" c
"""
//@ context a != NULL ** \pointer_length(a) == 1 ** Perm(a[0], write);
//@ requires a[0] == 0;
//@ ensures a[0] == 4;
void f(int* a) {
  /*@ extract(decreases)
    loop_invariant a != NULL ** \pointer_length(a) == 1 ** Perm(a[0], write); @*/
  /*@ loop_invariant 0 <= j && j <= 4;
      loop_invariant a[0] == j;
      decreases 4 - j; @*/
  for (int j = 0; j < 4; j++) {
    a[0] = a[0] + 1;
  }
}
"""

  vercors should error withCode "parseError" in "Contract clauses after extract before something that is not a loop" c
"""
void f(int* a) {
  /*@ extract loop_invariant true; @*/
  int x = 1;
}
"""

  vercors should error withCode "parseError" in "Contract clauses after extract before a block that contains a loop" c
"""
void f() {
  int x;
  /*@ extract loop_invariant true; @*/
  {
    x = 1;
    while (x < 4) { x = x + 1; }
  }
}
"""

  // An extracted part only knows its own contract; \old used to crash
  vercors should error withCode "extractUsesOld" in "Extracted loop invariant with old" c
"""
//@ context a != NULL ** \pointer_length(a) == 1 ** Perm(a[0], write);
//@ ensures a[0] == \old(a[0]) + 4;
void f(int* a) {
  /*@ extract
    loop_invariant 0 <= j && j <= 4;
    loop_invariant a != NULL ** \pointer_length(a) == 1 ** Perm(a[0], write);
    loop_invariant a[0] == \old(a[0]) + j; @*/
  for (int j = 0; j < 4; j++) {
    a[0] = a[0] + 1;
  }
}
"""

  // An extracted loop only knows its loop invariant. The smoke check used to
  // crash on its (then unsatisfiable) postcondition.
  vercors should fail withCode "ptrNull,extractPostUnsatisfiable" using silicon in "Extracted loop without the facts it needs" c
"""
void f(int* a) {
  //@ extract
  //@ loop_invariant Perm(a[0], write);
  for (int j = 0; j < 4; j++) {}
}
"""

  // extract_body is only for GPU kernels; before a loop it used to be ignored
  vercors should error withCode "parseError" in "extract_body before a loop (C++)" cpp
"""
/*@ context a != nullptr;
    context Perm(a[0], write);*/
void f(int* a) {

  int j = 0;
  /*@ extract_body
   loop_invariant Perm(a[0], write); */
  while (j < 4) {
    a[0] = a[0] + 1;
  }
}
"""

  // Contract clauses after extract belong to the loop that follows
  vercors should verify using silicon in "Extract with the loop invariant in the same comment (C++)" cpp
"""
//@ context a != nullptr ** \pointer_length(a) == 1 ** Perm(a[0], write);
//@ requires a[0] == 0;
//@ ensures a[0] == 4;
void f(int* a) {
  /*@ extract
    loop_invariant 0 <= j && j <= 4;
    loop_invariant a != nullptr ** \pointer_length(a) == 1 ** Perm(a[0], write);
    loop_invariant a[0] == j; @*/
  for (int j = 0; j < 4; j++) {
    a[0] = a[0] + 1;
  }
}
"""
}
