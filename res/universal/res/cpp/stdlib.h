#ifndef STDLIB_H
#define STDLIB_H

#include <stddef.h>

#define malloc __vercors_malloc
#define free __vercors_free

void *__vercors_malloc(size_t size);

// Contract is generated: free removes all permission to the freed memory.
void __vercors_free(void *ptr);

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

// The program stops, so nothing after a call to exit is executed.
//@ ensures false;
void exit(int status);

#endif
