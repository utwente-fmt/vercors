package vct.test.integration.examples

import vct.test.integration.helper.VercorsSpec

class BitVectorSpec extends VercorsSpec {
  vercors should verify using silicon flag "--target" flag "x86_64-linux-unknown" example "concepts/bitvectors/basic.c"
  vercors should verify using silicon flag "--target" flag "x86_64-windows-unknown" example "concepts/bitvectors/basic.c"
  vercors should verify using silicon flag "--target" flag "i686-unknown-unknown" example "concepts/bitvectors/basic.c"

  vercors should verify using silicon flag "--target" flag "x86_64-linux-unknown" in "bit operation on an unsigned and a negative number, and exit" c
    """#include <stdlib.h>
//@ exits \exit_status == 1;
void f() {
  int *s = (int*) malloc(4 * sizeof(int));
  if (s == NULL) exit(EXIT_FAILURE);
  s[0] = 1;
  unsigned int x = 12;
  int m = -8;
  unsigned int y = x | m;
  //@ assert y == 4294967292;
}
"""

  vercors should fail withCode "assertFailed:false" using silicon flag "--target" flag "x86_64-linux-unknown" in "bit operation on an unsigned and a negative number, wrong value" c
    """#include <stdlib.h>
//@ exits \exit_status == 1;
void f() {
  int *s = (int*) malloc(4 * sizeof(int));
  if (s == NULL) exit(EXIT_FAILURE);
  s[0] = 1;
  unsigned int x = 12;
  int m = -8;
  unsigned int y = x | m;
  //@ assert y == -4;
}
"""
}
