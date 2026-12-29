package vct.test.integration.examples

import vct.test.integration.helper.VercorsSpec

class PointerSpec extends VercorsSpec {
  vercors should verify using anyBackend example "concepts/pointerArithmetic/pointerSubtract.c"

  vercors should error withCode "addressedVariablePerm" in "Loop that reads an addressed variable without permission" c
    """void f(int n) {
    int s = 3;
    int *p = &s;
    int t = 0;
    //@ loop_invariant 0 <= i;
    for (int i = 0; i < n; i++) {
        t = s;
    }
}
"""

  vercors should verify using silicon in "Loop that reads an addressed variable with permission" c
    """void f(int n) {
    int s = 3;
    int *p = &s;
    int t = 0;
    //@ loop_invariant 0 <= i;
    //@ loop_invariant Perm(s, write);
    for (int i = 0; i < n; i++) {
        t = s;
    }
}
"""
}
