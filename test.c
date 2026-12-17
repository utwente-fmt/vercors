/*@ context a != NULL; 
    context Perm(a[0], write);*/
void f(int* a) {
  a[0] = a[0] + 1;
  /*@ extract frame 
    context a != NULL ** Perm(a[0], write);
    ensures a[0] == \old(a[0]);
    {*/
      
  //@ }

  int j = 0;
  /*@ extract
   loop_invariant j >= 0 && j <= 4;
   loop_invariant Perm(a[0], write);
   loop_invariant a[0] == \old(a[0]) + j + 1;
   */
  while (j < 4) {
    a[0] = a[0] + 1;
    j++;
  }
}