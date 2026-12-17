//@ context a != NULL ** \pointer_length(a) == 1 ** Perm(a[0], write);
//@ requires a[0] == 0;
//@ ensures a[0] == 4;
//@ decreases;
void f(int* a) {
  /*@ extract
    loop_invariant a != NULL ** \pointer_length(a) == 1 ** Perm(a[0], write); @*/
  /*@ loop_invariant 0 <= j && j <= 4;
      loop_invariant a[0] == j;
      decreases 4-j;
      @*/
  for (int j = 0; j < 4; j++) {
    a[0] = a[0] + 1;
  }
}