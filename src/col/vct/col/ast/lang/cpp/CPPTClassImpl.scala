package vct.col.ast.lang.cpp

import vct.col.ast.CPPTClass
import vct.col.print.{Ctx, Doc, Text}
import vct.col.ast.ops.CPPTClassOps

trait CPPTClassImpl[G] extends CPPTClassOps[G] {
  this: CPPTClass[G] =>
  override def layout(implicit ctx: Ctx): Doc = Text(ctx.name(ref))
}
