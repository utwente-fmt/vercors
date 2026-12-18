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

// Timers (helper_timer.h) measure time, which is not modelled: the timer is
// an opaque handle and its value is unknown.
#define StopWatchInterface int
void sdkCreateTimer(StopWatchInterface **timer);
void sdkDeleteTimer(StopWatchInterface **timer);
void sdkResetTimer(StopWatchInterface **timer);
void sdkStartTimer(StopWatchInterface **timer);
void sdkStopTimer(StopWatchInterface **timer);
float sdkGetTimerValue(StopWatchInterface **timer);
float sdkGetAverageTimerValue(StopWatchInterface **timer);
#endif
