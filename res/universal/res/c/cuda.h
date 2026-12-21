#ifndef CUDA_H
#define CUDA_H

#include <stdint.h>
typedef uint32_t cuuint32_t;
typedef uint64_t cuuint64_t;

#define __global__ __cuda_kernel__
#define __shared__ __vercors_local_memory__

#define bool _Bool

#define cudaEvent_t int
#define cudaMemcpyHostToDevice 0
#define cudaMemcpyDeviceToHost 1

#define atomicMin(tgt, val) __vercors_atomic__ { (tgt)[0] = (tgt)[0] < (val) ? (tgt)[0] : (val); }
#define atomicAdd(tgt, val) __vercors_atomic__ { (tgt)[0] += (val); }
#define atomicRelax(tgt, w, s) __vercors_atomic__ { (tgt)[0] = (s != -1 && ((tgt)[0] == -1 || s+w <= (tgt)[0])) ? s+w : (tgt)[0]; }

#define __syncthreads() __vercors_barrier__(__vercors_local_mem_fence__ | __vercors_global_mem_fence__)


cudaEvent_t cudaEventCreate();
void cudaEventDestroy(cudaEvent_t e);
void cudaEventRecord(cudaEvent_t e, int i);
void cudaEventSynchronize(cudaEvent_t e);
int cudaEventElapsedTime(cudaEvent_t begin, cudaEvent_t end);

#endif