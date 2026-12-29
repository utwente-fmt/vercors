#ifndef HELPER_CUDA_H
#define HELPER_CUDA_H
// The helpers of the CUDA samples (cuda-samples/Common/helper_cuda.h), as
// VerCors models them. They stop the program when a CUDA call fails, so
// after them the call succeeded.
#include <cuda_runtime.h>

//@ ensures status == 0;
void __vercors_check_cuda(int status);

#define checkCudaErrors(val) __vercors_check_cuda(val)
#define getLastCudaError(msg) __vercors_check_cuda(cudaGetLastError())

#ifndef EXIT_WAIVED
#define EXIT_WAIVED 2
#endif

// Selects device ID, or stops the program when it does not exist
//@ ensures \result >= 0;
int gpuDeviceInit(int ID);
int gpuGetMaxGflopsDeviceId();

// Selects a device (the -device=n argument, or the best one). It stops the
// program when there is no device, so it may not return.
//@ ensures \result >= 0;
int findCudaDevice(int argc, const char **argv);

// Whether the device has at least the given compute capability (unknown)
bool checkCudaCapabilities(int major_version, int minor_version);

// The number of cores per multiprocessor (unknown)
//@ ensures \result >= 64;
int _ConvertSMVer2Cores(int major, int minor);
#endif
