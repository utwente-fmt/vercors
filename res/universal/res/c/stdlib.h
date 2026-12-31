#ifndef STDLIB_H
#define STDLIB_H

#include <stddef.h>

#define malloc __vercors_malloc
#define free __vercors_free

void *__vercors_malloc(size_t size);

// Contract is generated, and make sure to completely remove write permission to all the malloced data.
void __vercors_free(void *ptr);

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


