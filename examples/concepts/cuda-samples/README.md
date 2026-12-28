# NVIDIA's CUDA samples in VerCors

The C++ samples of [NVIDIA/cuda-samples](https://github.com/NVIDIA/cuda-samples) (`cpp/`, commit 0ec046d), and what VerCors can do with them. There are 170 samples:

| | Samples |
|---|---|
| Verified, the whole program or its main part | 14 |
| Only the kernel verified | 7 |
| In scope, not verified yet | 27 |
| Out of scope | 122 |

"Verified" means memory safety and freedom of data races, and more where the table says so. The files in this directory have the annotations, and list what was changed. The reasons for the samples that are not verified come from reading the code, and for some of them from trying it.

## Verified (14)

| Sample | What |
|---|---|
| asyncAPI | whole program |
| clock | whole program; the CUB reduction is a function with a contract |
| inlinePTX | whole program; the assembly is a function with a contract |
| matrixMul | whole program without its time measurement, for the default sizes |
| simpleAssert | whole program; the assertion of the sample fails on purpose, and VerCors reports that |
| simpleAtomicIntrinsics | the kernels with intrinsics: the atomic ones verify, and VerCors reports the data races of the others |
| simpleMPI | the GPU part, without MPI |
| simplePrintf | whole program |
| simpleStreams | the part with one stream; an array of four streams needs more than 8 GB |
| simpleVoteIntrinsics | whole program; what the votes return is only partly modelled |
| simpleZeroCopy | whole program for its default options; the kernel computes the sum |
| streamOrderedAllocation | whole program for any size, also that the result is the sum; without the events that measure time |
| systemWideAtomics | the arithmetic atomics on the GPU, with managed memory |
| vectorAdd | whole program for the default size; the kernel computes the sum |

## Only the kernel (7)

| Sample | What |
|---|---|
| BlackScholes | the kernel (`BlackScholes_kernel.cu`); the host uses arrays of float as arrays of float2 |
| binomialOptions | the kernel (`binomialOptions_kernel.cu`), for floats |
| vectorAddDrv | the kernel (`vectorAdd_kernel.cu`); the host uses the driver API |
| vectorAddMMAP | the same kernel; the host uses the driver API |
| vectorAdd_nvrtc | the same kernel; the host compiles it at run time |
| simpleDrvRuntime | the same kernel; the host mixes the driver and the runtime API |
| StreamPriorities | the kernel; the host code takes more than 28 minutes |

## In scope, not verified yet (27)

| Sample | What is missing or hard |
|---|---|
| fp16ScalarProduct | half precision floats |
| simpleAttributes | has a data race on purpose, so it can only be a failing test |
| simpleAWBarrier | `cuda::barrier`, a barrier that threads arrive at and wait for separately |
| simpleCallback | host functions in a stream (`cudaLaunchHostFunc`) and host threads |
| simpleMultiCopy | arrays of streams and events in global variables; needs too much memory now, as simpleStreams |
| sharedCtx | host code of the driver context; the kernel is simple |
| convolutionSeparable | constant memory is supported now; the kernels make a pointer to before the start of the array, which VerCors does not allow |
| eigenvalues | large; no single missing feature known yet |
| histogram | reads bytes as words, and barriers in device functions |
| interval | C++ operators and templates in device code |
| scalarProd | sizes that are products of two unknowns |
| scan | barriers in device functions |
| sortingNetworks | device functions with reference parameters are supported now; the invariant of the sort is the work |
| threadFenceReduction | templates with a bool argument, and fences |
| cudaCompressibleMemory | the block and the grid size are both unknown (nonlinear) |
| globalToShmemAsyncCopy | `cuda::pipeline` and asynchronous copies to shared memory |
| newdelete | `new`, `delete` and virtual functions in kernels |
| dwtHaar1D | no single missing feature known yet |
| dxtc | constant memory with structs (`float3`) |
| fastWalshTransform | strides that are powers of two (nonlinear) |
| FDTD3d | constant memory is supported now; not tried yet |
| quasirandomGenerator | constant memory with two dimensions |
| SobolQRNG | bit tricks (`__ffs`, Gray codes), a table of direction vectors |
| alignedTypes | templates over struct types |
| LargeKernelParameter | structs with an array as kernel parameter |
| transpose | no single missing feature known yet; tiled kernels as in our own transpose example |
| UnifiedMemoryPerf | host code with many kinds of memory; the kernel is that of matrixMul |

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
