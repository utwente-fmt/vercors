// extract verifies a loop or a block separately: it only knows its own
// contract, not what is known before it. This shows that the contract is
// complete, and can speed up verification. See also knowledge-framing.pvl and knowledge-framing.c.

// An extracted loop, with its loop contract in the same comment
//@ requires a != nullptr ** \pointer_length(a) == 1 ** Perm(a[0], write) ** a[0] == 0;
//@ ensures a != nullptr ** \pointer_length(a) == 1 ** Perm(a[0], write) ** a[0] == 10;
void count(int* a) {
  /*@ extract
    loop_invariant 0 <= i && i <= 10;
    loop_invariant a != nullptr ** \pointer_length(a) == 1 ** Perm(a[0], write);
    loop_invariant a[0] == i; @*/
  for (int i = 0; i < 10; i++) {
    a[0] = a[0] + 1;
  }
}

// With decreases, VerCors also proves that the extracted loop terminates
//@ decreases;
//@ ensures \result == 12;
int terminating() {
  int x = 2;
  /*@ extract(decreases)
    loop_invariant 0 <= i && i <= 10;
    loop_invariant x == 2 + i;
    decreases 10 - i; @*/
  for (int i = 0; i < 10; i++) {
    x = x + 1;
  }
  return x;
}

// A block with its own contract
//@ ensures \result == 4;
int framed() {
  int x = 2;
  /*@ extract frame
    requires x == 2;
    ensures x == 4; { @*/
  x = x * 2;
  /*@ } @*/
  return x;
}
