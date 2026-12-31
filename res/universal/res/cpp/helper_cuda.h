#ifndef HELPER_CUDA_H
#define HELPER_CUDA_H
// The helpers of the CUDA samples (cuda-samples/Common/helper_cuda.h), as
// VerCors models them. They stop the program with status 1 when a CUDA
// call fails, so after them the call succeeded. A function that uses them needs
// an exits clause: what holds when the program stops.
#include <cuda_runtime.h>

/*@
  ensures status == 0;
  exits status != 0 && \exit_status == 1;
@*/
void __vercors_check_cuda(int status);

#define checkCudaErrors(val) __vercors_check_cuda(val)
#define getLastCudaError(msg) __vercors_check_cuda(cudaGetLastError())

#ifndef EXIT_WAIVED
#define EXIT_WAIVED 2
#endif

// Selects device ID. Stops the program when there is no device, and returns a
// negative number when it cannot use this one.
//@ exits \exit_status == 1;
int gpuDeviceInit(int ID);
//@ exits \exit_status == 1;
int gpuGetMaxGflopsDeviceId();

// Selects a device (the -device=n argument, or the best one). It stops the
// program when there is no device, so it may not return.
/*@
  ensures \result >= 0;
  exits \exit_status == 1;
@*/
int findCudaDevice(int argc, const char **argv);

// Whether the device has at least the given compute capability (unknown)
bool checkCudaCapabilities(int major_version, int minor_version);

// The number of cores per multiprocessor (unknown)
//@ ensures \result >= 64;
int _ConvertSMVer2Cores(int major, int minor);
#endif
