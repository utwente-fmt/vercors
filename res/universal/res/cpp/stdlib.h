#ifndef STDLIB_H
#define STDLIB_H

#include <stddef.h>

#define malloc __vercors_malloc
#define free __vercors_free

void *__vercors_malloc(size_t size);

// Contract is generated: free removes all permission to the freed memory.
void __vercors_free(void *ptr);

#define EXIT_SUCCESS 0
#define EXIT_FAILURE 1

// The program stops, so nothing after a call to exit is executed.
//@ ensures false;
void exit(int status);

#endif
