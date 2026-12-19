package vct.col.ast.lang.gpgpu

import vct.col.ast.GpuBlockIdx
import vct.col.print.{Ctx, Doc, Precedence, Text}
import vct.col.ast.ops.GpuBlockIdxOps

trait GpuBlockIdxImpl[G] extends GpuBlockIdxOps[G] {
  this: GpuBlockIdx[G] =>
  override def precedence: Int = Precedence.POSTFIX
  override def layout(implicit ctx: Ctx): Doc =
    Text("blockIdx.") <>
      Text(Seq("x", "y", "z").lift(dim).getOrElse(dim.toString))
}
