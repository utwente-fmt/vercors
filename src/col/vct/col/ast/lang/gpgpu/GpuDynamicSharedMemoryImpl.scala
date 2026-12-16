package vct.col.ast.lang.gpgpu

import vct.col.ast.GpuDynamicSharedMemory
import vct.col.print.{Ctx, Doc, Text}
import vct.col.ast.ops.GpuDynamicSharedMemoryOps

trait GpuDynamicSharedMemoryImpl[G] extends GpuDynamicSharedMemoryOps[G] {
  this: GpuDynamicSharedMemory[G] =>
  override def layout(implicit ctx: Ctx): Doc =
    Text("extern __shared__") <+> variable.t <+> ctx.name(variable) <> "[];"
}
