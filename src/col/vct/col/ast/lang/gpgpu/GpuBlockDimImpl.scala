package vct.col.ast.lang.gpgpu

import vct.col.ast.GpuBlockDim
import vct.col.print.{Ctx, Doc, Precedence, Text}
import vct.col.ast.ops.GpuBlockDimOps

trait GpuBlockDimImpl[G] extends GpuBlockDimOps[G] {
  this: GpuBlockDim[G] =>
  override def precedence: Int = Precedence.POSTFIX
  override def layout(implicit ctx: Ctx): Doc =
    Text("blockDim.") <>
      Text(Seq("x", "y", "z").lift(dim).getOrElse(dim.toString))
}
