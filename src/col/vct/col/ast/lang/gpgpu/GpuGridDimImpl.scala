package vct.col.ast.lang.gpgpu

import vct.col.ast.GpuGridDim
import vct.col.print.{Ctx, Doc, Precedence, Text}
import vct.col.ast.ops.GpuGridDimOps

trait GpuGridDimImpl[G] extends GpuGridDimOps[G] {
  this: GpuGridDim[G] =>
  override def precedence: Int = Precedence.POSTFIX
  override def layout(implicit ctx: Ctx): Doc =
    Text("gridDim.") <>
      Text(Seq("x", "y", "z").lift(dim).getOrElse(dim.toString))
}
