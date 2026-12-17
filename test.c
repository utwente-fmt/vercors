/*@ context a != NULL; 
    context Perm(a[0], write);*/
void f(int* a) {

  //@ extract frame {
  
  //@ }

  int j = 0;
  /*@ //extract
   loop_invariant j >= 0 && j <= 4;
   loop_invariant Perm(a[0], write);
   loop_invariant a[0] == \old(a[0]) + j;
   */
  while (j < 4) {
    a[0] = a[0] + 1;
  }
}