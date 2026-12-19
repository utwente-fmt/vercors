// extract verifies a loop or a block separately: it only knows its own
// contract, not what is known before it. This shows that the contract is
// complete, and can speed up verification. See also knowledge-framing.pvl.
class KnowledgeFraming {
  // An extracted loop, with its loop contract in the same comment
  //@ ensures \result == 10;
  int count() {
    int x = 0;
    /*@ extract
      loop_invariant 0 <= i && i <= 10;
      loop_invariant x == i; @*/
    for (int i = 0; i < 10; i++) {
      x = x + 1;
    }
    return x;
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
}
