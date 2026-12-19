package vct.col.ast.lang.gpgpu

import vct.col.ast.GpuSharedMemSize
import vct.col.print.{Ctx, Doc, Precedence, Text}
import vct.col.ast.ops.GpuSharedMemSizeOps

trait GpuSharedMemSizeImpl[G] extends GpuSharedMemSizeOps[G] {
  this: GpuSharedMemSize[G] =>
  override def precedence: Int = Precedence.POSTFIX
  override def layout(implicit ctx: Ctx): Doc =
    Text("\\shared_mem_size(") <> Text(ctx.name(memory)) <> ")"
}
