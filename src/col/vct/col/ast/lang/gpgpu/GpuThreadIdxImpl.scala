package vct.col.ast.lang.gpgpu

import vct.col.ast.GpuThreadIdx
import vct.col.print.{Ctx, Doc, Precedence, Text}
import vct.col.ast.ops.GpuThreadIdxOps

trait GpuThreadIdxImpl[G] extends GpuThreadIdxOps[G] {
  this: GpuThreadIdx[G] =>
  override def precedence: Int = Precedence.POSTFIX
  override def layout(implicit ctx: Ctx): Doc =
    Text("threadIdx.") <>
      Text(Seq("x", "y", "z").lift(dim).getOrElse(dim.toString))
}
