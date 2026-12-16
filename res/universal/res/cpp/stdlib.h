#ifndef STDLIB_H
#define STDLIB_H

#include <stddef.h>

#define malloc __vercors_malloc
#define free __vercors_free

void *__vercors_malloc(size_t size);

// Contract is generated: free removes all permission to the freed memory.
void __vercors_free(void *ptr);

#endif
