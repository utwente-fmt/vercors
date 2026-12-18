#ifndef CTIME_H
#define CTIME_H
// Time is not modelled: it is an unknown value.
#include <stddef.h>
#define time_t long
#define clock_t long

namespace std {
  time_t time(time_t* arg);
}
time_t time(time_t* arg);
#endif
