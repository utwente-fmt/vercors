lexer grammar LangGPGPULexer;

GPGPU_BARRIER: '__vercors_barrier__';
GPGPU_LOCAL_MEMORY_FENCE: '__vercors_local_mem_fence__';
GPGPU_GLOBAL_MEMORY_FENCE: '__vercors_global_mem_fence__';
OPENCL_KERNEL: '__opencl_kernel__';
CUDA_KERNEL: '__cuda_kernel__';
CUDA_DEVICE_FUNCTION: '__vercors_device_function__';
CUDA_HOST_FUNCTION: '__vercors_host_function__';
GPGPU_ATOMIC: '__vercors_atomic__';
GPGPU_ATOMIC_UPDATE: '__vercors_atomic_update__';
GPGPU_GLOBAL_MEMORY: '__vercors_global_memory__';
GPGPU_LOCAL_MEMORY: '__vercors_local_memory__';
GPGPU_CONSTANT_MEMORY: '__vercors_constant_memory__';

GPGPU_CUDA_OPEN_EXEC_CONFIG: '<<<';
GPGPU_CUDA_CLOSE_EXEC_CONFIG: '>>>';

OPENCL_VECTOR_TYPE: '__opencl_vector_type__';