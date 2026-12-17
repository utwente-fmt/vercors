package vct.col.ast.lang.gpgpu

import vct.col.ast.GpuLinearId
import vct.col.print.{Ctx, Doc, Precedence, Text}
import vct.col.ast.ops.GpuLinearIdOps

trait GpuLinearIdImpl[G] extends GpuLinearIdOps[G] {
  this: GpuLinearId[G] =>
  override def precedence: Int = Precedence.ATOMIC
  override def layout(implicit ctx: Ctx): Doc =
    Text(
      if (global)
        "\\gtid"
      else
        "\\ltid"
    )
}
