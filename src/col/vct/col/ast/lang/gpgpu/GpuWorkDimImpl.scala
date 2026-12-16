package vct.col.ast.lang.gpgpu

import vct.col.ast.GpuWorkDim
import vct.col.print.{Ctx, Doc, Precedence, Text}
import vct.col.ast.ops.GpuWorkDimOps

trait GpuWorkDimImpl[G] extends GpuWorkDimOps[G] {
  this: GpuWorkDim[G] =>
  override def precedence: Int = Precedence.POSTFIX
  override def layout(implicit ctx: Ctx): Doc = Text("get_work_dim()")
}
