package vct.col.ast.lang.cpp

import vct.col.ast.CPPExtern
import vct.col.print.{Ctx, Doc, Text}
import vct.col.ast.ops.CPPExternOps

trait CPPExternImpl[G] extends CPPExternOps[G] {
  this: CPPExtern[G] =>
  override def layout(implicit ctx: Ctx): Doc = Text("extern")
}
