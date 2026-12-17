package vct.col.ast.lang.cpp

import vct.col.ast.CPPConst
import vct.col.print.{Ctx, Doc, Text}
import vct.col.ast.ops.CPPConstOps

trait CPPConstImpl[G] extends CPPConstOps[G] {
  this: CPPConst[G] =>
  override def layout(implicit ctx: Ctx): Doc = Text("const")
}
