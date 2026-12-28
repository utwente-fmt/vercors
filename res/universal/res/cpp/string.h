#ifndef STRING_H
#define STRING_H
#include <stddef.h>
// memset(p, value, n * sizeof(T)) sets n elements of p, as cudaMemset: only
// setting to 0 says something about the values (every element is 0).
void *memset(void *ptr, int value, size_t count);
// memcpy(dst, src, n * sizeof(T)) copies n elements of host memory. (Its result,
// the pointer dst, is not modelled.)
void *memcpy(void *dst, void *src, size_t count);
#endif
