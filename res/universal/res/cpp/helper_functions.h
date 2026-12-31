#ifndef HELPER_FUNCTIONS_H
#define HELPER_FUNCTIONS_H
// The helpers of the CUDA samples (cuda-samples/Common/helper_functions.h).
// Only what the samples use so far is modelled.
#include <assert.h>
#include <math.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

// Command-line arguments (helper_string.h) are not modelled: a flag may or
// may not be given, and its value is unknown.
bool checkCmdLineFlag(const int argc, const char **argv, const char *string_ref);
int getCmdLineArgumentInt(const int argc, const char **argv, const char *string_ref);
float getCmdLineArgumentFloat(const int argc, const char **argv, const char *string_ref);
//@ context string_retval != NULL ** \pointer_length(string_retval) >= 1 ** Perm(string_retval[0], write);
bool getCmdLineArgumentString(const int argc, const char **argv, const char *string_ref, char **string_retval);

// Exit codes
#ifndef MIN
#define MIN(a, b) ((a < b) ? a : b)
#endif
#ifndef MAX
#define MAX(a, b) ((a > b) ? a : b)
#endif

// Timers (helper_timer.h) measure time, which is not modelled: the timer is
// an opaque handle and its value is unknown.
#define StopWatchInterface int
//@ context timer != NULL ** \pointer_length(timer) >= 1 ** Perm(timer[0], write);
void sdkCreateTimer(StopWatchInterface **timer);
//@ context timer != NULL ** \pointer_length(timer) >= 1 ** Perm(timer[0], write);
void sdkDeleteTimer(StopWatchInterface **timer);
void sdkResetTimer(StopWatchInterface **timer);
void sdkStartTimer(StopWatchInterface **timer);
void sdkStopTimer(StopWatchInterface **timer);
float sdkGetTimerValue(StopWatchInterface **timer);
float sdkGetAverageTimerValue(StopWatchInterface **timer);
#endif
