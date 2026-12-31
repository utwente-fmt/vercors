# NVIDIA's CUDA samples in VerCors

The C++ samples of [NVIDIA/cuda-samples](https://github.com/NVIDIA/cuda-samples) (`cpp/`, commit 0ec046d), and what VerCors can do with them. There are 170 samples:

| | Samples |
|---|---|
| Verified, the whole program or its main part | 42 |
| Only the kernel verified | 2 |
| In scope, not verified yet | 4 |
| Out of scope | 122 |

"Verified" means memory safety and freedom of data races, and more where the table says so. The files in this directory have the annotations, and list what was changed. To verify one of them, run for example `examples/concepts/cuda-samples/verify.sh vectorAdd`, which uses the right flags. To compare one with the original of NVIDIA in a diff tool, run `examples/concepts/cuda-samples/compare.py vectorAdd`, or with `--code` to leave out the annotations. The reasons for the samples that are not verified come from reading the code, and for some of them from trying it.

The samples stop with `exit` when a CUDA call fails. A function that may stop the program says so in its contract, for example `//@ exits \exit_status == 1;`, and so do the functions that call it. The `ensures` clauses only hold when a function returns.

The contract of the kernel of dxtc is an assumption: the kernel is verified in parts (`dxtc_load.cu`, `dxtc_colorSums.cu`, `dxtc_errors.cu`), and the contract in `dxtc_host.cu` for the whole kernel is not checked against these.

## Verified (42)

| Sample | What |
|---|---|
| vectorAdd_nvrtc | the kernel and the host, also that the result is right; without the compilation at run time, and with the runtime API instead of the driver API |
| vectorAddDrv | the kernel and the host, also that the result is right; with the runtime API instead of the driver API |
| cudaCompressibleMemory | both kernels and the host; with cudaMalloc instead of the driver API, and a fixed number of blocks. That saxpy computes the right result is in `saxpy_kernels.cu` |
| simpleDrvRuntime | the kernel and the host, also that the result is right; with an ordinary launch instead of one through the driver API |
| histogram | the 256-bin half: both kernels and the host |
| LargeKernelParameter | the whole program; the structs with arrays are kernel parameters |
| UnifiedMemoryPerf | the kernel, and the host for the four kinds of memory with explicit copies |
| interval | main part: the host with the default kernel (`interval_kernel.cu`), without the comparison with the CPU |
| SobolQRNG | main part: 100000 vectors and 100 dimensions, on a GPU with at most 25 multiprocessors; the function that computes the direction numbers has its own file (`SobolQRNG_directions.cu`) |
| dwtHaar1D | main part: the decomposition of a signal of 4096 values, in two steps; the functions that read, write and compare files have only a contract |
| alignedTypes | main part: three of the twelve types, each with its own memory; the bytes of one element, which the sample fills and compares, are assumed |
| scan | main part: the whole program for one short and one large array length; the kernels have arrays of `uint` instead of `uint4` (`scan_kernels.cu` has the original types) |
| BlackScholes | whole program, for the sizes of the sample; the kernel has arrays of `float` instead of `float2` (`BlackScholes_kernel.cu` has the original types) |
| FDTD3d | main part: the function that runs the steps and swaps the buffers, for one size, with the kernel in its own file (`FDTD3d_kernel.cu`) |
| transpose | whole program with all eight kernels (`transpose_kernels.cu`, `transpose_diagonal.cu`); two of them also have the right result |
| globalToShmemAsyncCopy | main part: the host with one of the eight kernels (`globalToShmem_pipeline.cu`), after repair; another repaired kernel verifies too (`globalToShmem_fixed.cu`). **Five kernels compute wrong products** for matrices that are not constant, which the sample does not notice. VerCors reports both causes: a wrong index (`globalToShmem_index.cu`), and 5 stages in 4 buffers (`globalToShmem_pipeline_original.cu`). It also rejects the obvious repair of the second (`globalToShmem_pipeline_four.cu`), which is a data race |
| binomialOptions | whole program, with its input in constant memory and its output in a global array of the device |
| fp16ScalarProduct | whole program, with both kernels in their own files; the operators on `half2` are written as functions, and what these compute is not specified |
| quasirandomGenerator | whole program with both kernels; functions that compute one number have only a contract |
| sortingNetworks | whole program with the bitonic sort, with all six kernels in their own files (`sortingNetworks_*.cu`): at every barrier the threads exchange elements in shared memory, in a pattern that depends on the stride; not that the result is sorted |
| fastWalshTransform | whole program, with the kernels in their own files (`fastWalshTransform_shared.cu`, `fastWalshTransform_global.cu`): radix-4 stages with a different ownership for every stride |
| convolutionSeparable | whole program, with the offset added to the index instead of the pointer: the sample makes a pointer to before the array |
| scalarProd | whole program |
| simpleAttributes | whole program, with atomic operations where the sample has a data race on purpose, which VerCors reports (`simpleAttributes_race.cu`) |
| StreamPriorities | whole program, also that the copies are right, after one synchronisation is added. Without it, VerCors rejects the program (`StreamPriorities_race.cu`): the kernels may start before their input is on the GPU |
| simpleCallback | whole program, also that the result is right: a stream copies, runs a kernel, copies back, and calls a function on the host; with local variables instead of a struct, and a function call instead of the worker thread |
| simpleMultiCopy | the main loop with one stream, and with an array of four streams (`simpleMultiCopy_streams.cu`, `simpleMultiCopy_cycle.cu`), with its optional input and output. VerCors rejects the order of the sample (`simpleMultiCopy_race.cu`, `simpleMultiCopy_cycle_race.cu`): the host uses buffers before it waits for the GPU. A repaired version verifies |
| sharedCtx | the function that runs a kernel on a non-blocking stream, without freeing memory on its error path: there, a copy may still use it |
| asyncAPI | whole program |
| clock | whole program; the CUB reduction is a function with a contract |
| inlinePTX | whole program; the assembly is a function with a contract |
| matrixMul | whole program, for the default sizes |
| simpleAssert | whole program; the assertion of the sample fails on purpose, and VerCors reports that |
| simpleAtomicIntrinsics | the kernels with intrinsics: the atomic ones verify, and VerCors reports the data races of the others |
| simpleMPI | the GPU part, without MPI |
| simplePrintf | whole program |
| simpleStreams | whole program, with one stream, and with an array of four streams (`simpleStreams_multi.cu`), also that the result is right |
| simpleVoteIntrinsics | whole program; what the votes return is only partly modelled |
| simpleZeroCopy | whole program for its default options; the kernel computes the sum |
| streamOrderedAllocation | whole program for any size, also that the result is the sum; without the events that measure time |
| systemWideAtomics | whole program with managed memory, but the host waits for the GPU before it does its own atomic operations |
| vectorAdd | whole program for the default size; the kernel computes the sum |

## Only the kernel (2)

| Sample | What |
|---|---|
| dxtc | the kernel in three parts (`dxtc_load.cu`, `dxtc_colorSums.cu`, `dxtc_errors.cu`), with a block of 16 threads instead of a tile, and without one statement that is only safe if all ranks of a sort are different. **colorSums has a data race** (`dxtc_colorSums_race.cu`), so it is repaired. The host is verified against the contract of the kernel (`dxtc_host.cu`). **It allocates too little memory when the width or height of the image is not a multiple of 4** (`dxtc_host_size.cu`) |
| vectorAddMMAP | the kernel (`vectorAdd_kernel.cu`); the host spreads the memory over several GPUs with the driver API |

## In scope, not verified yet (4)

| Sample | What is missing or hard |
|---|---|
| simpleAWBarrier | `cuda::barrier`, but also warp primitives, tiles and a barrier for the whole grid |
| eigenvalues | only the host for small matrices (`eigenvalues_host.cu`), against a contract of the kernel. The kernels are large; the bounds of their arrays depend on the number of eigenvalues in every interval, and all threads write the same flag without an atomic |
| threadFenceReduction | the option `--multipass` is verified (`threadFenceReduction_multipass.cu`), with barriers of the block instead of a tile; the default kernel needs fences, which are not supported. With other sizes that option has two mistakes, see `threadFenceReduction_shared.cu` and `threadFenceReduction_inplace.cu` |
| newdelete | `new`, `delete` and virtual functions in kernels |

## Out of scope (122)

A sample can have several reasons; it is listed under one.

| Reason | Number | Samples |
|---|---|---|
| Graphics, textures and image formats | 44 | simpleCubemapTexture, simpleCUDA2GL, simpleLayeredTexture, simplePitchLinearTexture, simpleSurfaceWrite, simpleTexture, simpleTexture3D, simpleTextureDrv, boxFilter, convolutionTexture, dct8x8, EGLStream_CUDA_CrossGPU, EGLStream_CUDA_Interop, FunctionPointers, imageDenoising, particles, bindlessTexture, dmabufInterop, cudaNvSci, oceanFFT, randomFog, lineOfSight, bicubicTexture, bilateralFilter, fluidsGL, HSOpticalFlow, Mandelbrot, marchingCubes, nbody, NV12toBGRandResize, postProcessGL, recursiveGaussian, simpleD3D11, simpleD3D11Texture, simpleD3D12, simpleGL, simpleVulkan, simpleVulkanMMAP, smokeParticles, SobelFilter, stereoDisparity, volumeFiltering, volumeRender, vulkanImageCUDA |
| Libraries (Thrust, CUB, cuBLAS, cuFFT, cuRAND, libcu++) | 16 | radixSortThrust, segmentationTreeThrust, MC_EstimatePiInlineP, MC_EstimatePiInlineQ, MC_EstimatePiP, MC_EstimatePiQ, MC_SingleAsianOptionP, conjugateGradientCudaGraphs, cubDeviceFind, cubDeviceSegmentedScan, cubDeviceTransform, libcuxxMdspan, libcuxxRandom, jitLto, convolutionFFT2D, UnifiedMemoryStreams |
| Driver API, compilation at run time, libNVVM, or no kernel | 15 | matrixMulDrv, matrixMulDynlinkJIT, deviceQuery, deviceQueryDrv, topologyQuery, ptxjit, utils, uvmlite, common, syscalls, device-side-launch, cuda-shared-memory, cuda-c-linking, simple, ptxgen |
| Several GPUs or processes, host threads that share a GPU | 13 | simpleIPC, simpleMultiGPU, simpleP2P, cudaOpenMP, streamOrderedAllocationIPC, streamOrderedAllocationP2P, threadMigration, cftUnicastPut, memMapIPCDrv, localityDomains, localityDomainsDrv, conjugateGradientMultiDeviceCG, MonteCarloMultiGPU |
| Warp primitives, tiled partitions, grid groups, tensor cores | 12 | simpleCooperativeGroups, reduction, reductionMultiBlockCG, shfl_scan, bf16TensorCoreGemm, binaryPartitionCG, cudaTensorCoreGemm, dmmaTensorCoreGemm, immaTensorCoreGemm, tf32TensorCoreGemm, warpAggregatedAtomicsCG, conjugateGradientMultiBlockCG |
| CUDA Tile | 10 | helloTile, tileBmm, tileSpMV, tileRope, tileLayerNorm, tileVectorAdd, tileMatmul, tileTranspose, Benchmark_Common, tileMatmulAutotuner |
| CUDA graphs | 6 | graphConditionalNodes, graphMemoryFootprint, graphMemoryNodes, jacobiCudaGraphs, simpleCudaGraphs, cudaGraphsPerfScaling |
| Kernels that launch kernels | 5 | cdpAdvancedQuicksort, cdpBezierTessellation, cdpQuadtree, cdpSimplePrint, cdpSimpleQuicksort |
| Tegra | 1 | Tegra |
