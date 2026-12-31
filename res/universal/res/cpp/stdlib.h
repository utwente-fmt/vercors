#ifndef STDLIB_H
#define STDLIB_H

#include <stddef.h>

#define malloc __vercors_malloc
#define free __vercors_free

void *__vercors_malloc(size_t size);

// Contract is generated: free removes all permission to the freed memory.
void __vercors_free(void *ptr);
// calloc(n, size): as malloc(n * size). VerCors does not model that the
// memory is zero, so its values are unknown.
#define calloc(n, size) __vercors_malloc((n) * (size))

// Random numbers are unknown values in [0, RAND_MAX].
#define RAND_MAX 2147483647
//@ ensures 0 <= \result && \result <= 2147483647;
int rand();
void srand(unsigned int seed);
// The value of a string is not modelled.
int atoi(const char* str);

namespace std {
  //@ ensures 0 <= \result && \result <= 2147483647;
  int rand();
  void srand(unsigned int seed);
  int atoi(const char* str);
}

#define EXIT_SUCCESS 0
#define EXIT_FAILURE 1

// The program stops, so exit does not return. A function that calls exit, or another
// function that may exit, needs an exits clause: what holds when the program stops.
/*@
  ensures false;
  exits \exit_status == status;
@*/
void exit(int status);

#endif
