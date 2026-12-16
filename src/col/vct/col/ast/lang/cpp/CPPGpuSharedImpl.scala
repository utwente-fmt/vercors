package vct.col.ast.lang.cpp

import vct.col.ast.CPPGpuShared
import vct.col.print.{Ctx, Doc, Text}
import vct.col.ast.ops.CPPGpuSharedOps

trait CPPGpuSharedImpl[G] extends CPPGpuSharedOps[G] {
  this: CPPGpuShared[G] =>
  override def layout(implicit ctx: Ctx): Doc = Text("__shared__")
}
