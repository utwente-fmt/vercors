// Cooperative groups. VerCors only supports the threads of a block,
//   namespace cg = cooperative_groups;
//   cg::thread_block threadBlock = cg::this_thread_block();
// where threadBlock.sync() and cg::sync(threadBlock) are __syncthreads(), with
// the contract of a barrier in front of it, and threadBlock.thread_rank() is
// \ltid.
#include <cuda_runtime.h>
