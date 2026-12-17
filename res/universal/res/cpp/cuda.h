#ifndef CUDA_H
#define CUDA_H

// CUDA support for the C++ frontend of VerCors.

#include <cuda_runtime.h>

#define cudaEvent_t int
cudaEvent_t cudaEventCreate();
void cudaEventDestroy(cudaEvent_t e);
void cudaEventRecord(cudaEvent_t e, int i);
void cudaEventSynchronize(cudaEvent_t e);
int cudaEventElapsedTime(cudaEvent_t begin, cudaEvent_t end);

#endif
