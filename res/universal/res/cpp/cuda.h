#ifndef CUDA_H
#define CUDA_H

// CUDA support for the C++ frontend of VerCors.

#include <vector_types.h>
#include <vector_functions.h>

#define __global__ __cuda_kernel__
#define __shared__ __vercors_local_memory__

#define __syncthreads() __vercors_barrier__(__vercors_local_mem_fence__ | __vercors_global_mem_fence__)

#define atomicMin(tgt, val) __vercors_atomic__ { (tgt)[0] = (tgt)[0] < (val) ? (tgt)[0] : (val); }
#define atomicAdd(tgt, val) __vercors_atomic__ { (tgt)[0] += (val); }

// Host API (minimal; extended as needed)
#define cudaMemcpyHostToDevice 0
#define cudaMemcpyDeviceToHost 1

#define cudaEvent_t int
cudaEvent_t cudaEventCreate();
void cudaEventDestroy(cudaEvent_t e);
void cudaEventRecord(cudaEvent_t e, int i);
void cudaEventSynchronize(cudaEvent_t e);
int cudaEventElapsedTime(cudaEvent_t begin, cudaEvent_t end);

#endif
