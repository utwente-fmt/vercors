package vct.col.ast.lang.cpp

import vct.col.ast.CPPGpuConstant
import vct.col.print.{Ctx, Doc, Text}
import vct.col.ast.ops.CPPGpuConstantOps

trait CPPGpuConstantImpl[G] extends CPPGpuConstantOps[G] {
  this: CPPGpuConstant[G] =>
  override def layout(implicit ctx: Ctx): Doc = Text("__constant__")
}
