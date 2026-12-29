#ifndef STDIO_H
#define STDIO_H

// Output has no effect on verification. The arguments after the format are
// still evaluated, so reading memory for them needs permission. The format is
// not checked.
int printf(...);

// The stream is only evaluated, like the other arguments.
#define stdout 1
#define stderr 2
int fprintf(...);
int fflush(int stream);

#endif
