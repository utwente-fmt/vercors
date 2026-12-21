package vct.col.ast.lang.gpgpu

import vct.col.ast.GpuStaticSharedMemory
import vct.col.print.{Ctx, Doc, Text}
import vct.col.ast.ops.GpuStaticSharedMemoryOps

trait GpuStaticSharedMemoryImpl[G] extends GpuStaticSharedMemoryOps[G] {
  this: GpuStaticSharedMemory[G] =>
  override def layout(implicit ctx: Ctx): Doc =
    Text("__shared__") <+> variable.t <+> ctx.name(variable) <+> "=" <+> init <>
      ";"
}
