package vct.col.ast.lang.cpp

import vct.col.ast.CPPGpuKernelDim
import vct.col.print.{Ctx, Doc, Text}
import vct.col.ast.ops.CPPGpuKernelDimOps

trait CPPGpuKernelDimImpl[G] extends CPPGpuKernelDimOps[G] {
  this: CPPGpuKernelDim[G] =>
  override def layout(implicit ctx: Ctx): Doc =
    Doc.inlineSpec(Text("kernel_dim") <+> dim.toString <> ";")
}
