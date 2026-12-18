#ifndef CUDA_PROFILER_API_H
#define CUDA_PROFILER_API_H
// Profiling does not change the program.
#include <cuda_runtime.h>
cudaError_t cudaProfilerStart();
cudaError_t cudaProfilerStop();
#endif
