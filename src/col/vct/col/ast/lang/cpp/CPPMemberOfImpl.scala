package vct.col.ast.lang.cpp

import vct.col.ast.CPPMemberOf
import vct.col.print.{Ctx, Doc, Text}
import vct.col.ast.ops.CPPMemberOfOps

trait CPPMemberOfImpl[G] extends CPPMemberOfOps[G] {
  this: CPPMemberOf[G] =>
  override def layout(implicit ctx: Ctx): Doc =
    Text("/* member of") <+> className <+> "*/"
}
