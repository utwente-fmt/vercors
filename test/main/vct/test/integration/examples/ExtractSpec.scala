package vct.test.integration.examples

import hre.io.LiteralReadable
import vct.main.modes.Verify
import vct.options.Options
import vct.test.integration.helper.VercorsSpec

class ExtractSpec extends VercorsSpec {
  it should "report the failing pointer occurrence in an extracted invariant" in {
    val input = LiteralReadable("test.c", """void f(int* a) {
  //@ extract
  /*@ loop_invariant a != NULL ||
                     a[0] == 1; @*/
  for (int j = 0; j < 1; j++) {}
}
""")
    val options = Options.parse(Array("--backend", "silicon", "--no-smoke-checks", "--debug-mode")).get
    Verify.verifyWithOptions(options, Seq(input)) match {
      case Right((failures, _)) =>
        assert(failures.nonEmpty)
        assert(failures.forall(_.code == "ptrNull"))
        assert(failures.forall(_.position.contains("test.c:4")), failures.map(_.position))
      case Left(error) => assert(false, s"Verification failed unexpectedly: $error")
    }
  }

  it should "report the failing pointer occurrence for a written extracted local" in {
    val input = LiteralReadable("test.c", """void f(int* a) {
  int *p = a;
  /*@ extract frame
    requires p != NULL ||
             p[0] == 1;
    ensures true;
  { @*/
    p = NULL;
  /*@ } @*/
}
""")
    val options = Options.parse(Array("--backend", "silicon", "--no-smoke-checks", "--debug-mode")).get
    Verify.verifyWithOptions(options, Seq(input)) match {
      case Right((failures, _)) =>
        assert(failures.nonEmpty)
        assert(failures.forall(_.code == "ptrNull"))
        assert(failures.forall(_.position.contains("test.c:5")), failures.map(_.position))
      case Left(error) => assert(false, s"Verification failed unexpectedly: $error")
    }
  }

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

  vercors should verify using silicon in "Labeled extracted while loop with an invariant" c
"""
//@ ensures \result == 4;
int f() {
  int x = 0;
  /*@ extract loop_invariant 0 <= x && x <= 4; @*/
  outer: while (x < 4) {
    x = x + 1;
  }
  return x;
}
"""

  vercors should verify using silicon in "Labeled while loop with an invariant after the label" c
"""
//@ ensures \result == 4;
int f() {
  int x = 0;
  outer:
  /*@ loop_invariant 0 <= x && x <= 4; @*/
  while (x < 4) {
    x = x + 1;
  }
  return x;
}
"""

  vercors should verify using silicon in "Labeled while loop with an invariant before the label" c
"""
//@ ensures \result == 4;
int f() {
  int x = 0;
  /*@ loop_invariant 0 <= x && x <= 4; @*/
  outer: while (x < 4) {
    x = x + 1;
  }
  return x;
}
"""

  vercors should verify using silicon in "Labeled while loop with split invariants" c
"""
//@ ensures \result == 4;
int f() {
  int x = 0;
  /*@ loop_invariant 0 <= x; @*/
  outer:
  /*@ loop_invariant x <= 4; @*/
  inner: while (x < 4) {
    x = x + 1;
  }
  return x;
}
"""

  vercors should fail withCode "notMaintained:false" using silicon in "Labeled while loop with an invalid preceding invariant" c
"""
void f() {
  int x = 0;
  /*@ loop_invariant x == 0; @*/
  outer: while (x < 4) {
    x = x + 1;
  }
}
"""

  vercors should verify using silicon flag "--no-smoke-checks" in "Labeled extracted while loop without smoke checks" c
"""
//@ ensures \result == 4;
int f() {
  int x = 0;
  /*@ extract loop_invariant 0 <= x && x <= 4; @*/
  outer: while (x < 4) {
    x = x + 1;
  }
  return x;
}
"""

  vercors should error withCode "parseError" in "Labeled non-loop after extract with an invariant" c
"""
void f() {
  int x;
  /*@ extract loop_invariant true; @*/
  outer: x = 1;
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

  // The smoke check of the postcondition of an extracted part used to crash
  vercors should fail withCode "framePost:false,extractPostUnsatisfiable" using silicon in "Extracted part with an unsatisfiable postcondition" c
"""
void f(int x) {
  /*@ extract frame
    ensures x > 0 && x < 0;
  { @*/
  /*@ } @*/
}
"""

  // A precondition that is not well-formed (here: a may be null) is reported
  // as such; the smoke check of the postcondition used to report it as an
  // unsatisfiable postcondition as well.
  vercors should fail withCode "ptrNull" using silicon in "Extracted loop whose invariant is not well-formed" c
"""
void f(int* a) {
  //@ extract
  //@ loop_invariant Perm(a[0], write);
  for (int j = 0; j < 4; j++) {}
}
"""

  vercors should fail withCode "ptrNull" using silicon in "Extracted frame whose precondition is not well-formed" c
"""
//@ context a != NULL ** Perm(a[0], write);
void f(int* a) {
  /*@ extract frame
    requires Perm(a[0], write);
    ensures a != NULL ** Perm(a[0], write);
  { @*/
    a[0] = a[0] + 1;
  /*@ } @*/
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
