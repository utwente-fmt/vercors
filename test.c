/*@ context a != NULL; 
    context Perm(a[0], write);*/
void f(int* a) {

  int j = 0;
  /*@ extract
   loop_invariant Perm(a[0], write); */
  while (j < 4) {
    a[0] = a[0] + 1;
  }
}