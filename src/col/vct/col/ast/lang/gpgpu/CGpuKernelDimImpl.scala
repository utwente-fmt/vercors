package vct.col.ast.lang.gpgpu

import vct.col.ast.CGpuKernelDim
import vct.col.ast.ops.CGpuKernelDimOps
import vct.col.print.{Ctx, Doc, Text}

trait CGpuKernelDimImpl[G] extends CGpuKernelDimOps[G] {
  this: CGpuKernelDim[G] =>
  override def layout(implicit ctx: Ctx): Doc =
    Doc.inlineSpec(Text("kernel_dim") <+> dim.toString <> ";")
}
