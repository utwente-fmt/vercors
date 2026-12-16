package vct.col.ast.lang.gpgpu

import vct.col.ast.{GpuSharedMemory, Variable}
import vct.col.ast.ops.GpuSharedMemoryFamilyOps

trait GpuSharedMemoryImpl[G] extends GpuSharedMemoryFamilyOps[G] {
  this: GpuSharedMemory[G] =>
  def variable: Variable[G]
}
