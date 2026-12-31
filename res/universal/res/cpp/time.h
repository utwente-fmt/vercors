#ifndef CTIME_H
#define CTIME_H
// Time is not modelled: it is an unknown value.
#include <stddef.h>
#define time_t long
#define clock_t long

namespace std {
  //@ requires arg == NULL;
  time_t time(time_t* arg);
}
//@ requires arg == NULL;
time_t time(time_t* arg);
#endif
