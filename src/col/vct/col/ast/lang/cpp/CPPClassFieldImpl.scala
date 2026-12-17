package vct.col.ast.lang.cpp

import vct.col.ast.CPPClassField
import vct.col.print._
import vct.col.ast.ops.{CPPClassFieldOps, CPPClassFieldFamilyOps}

trait CPPClassFieldImpl[G]
    extends CPPClassFieldOps[G] with CPPClassFieldFamilyOps[G] {
  this: CPPClassField[G] =>
  override def layout(implicit ctx: Ctx): Doc =
    Text(access) <> ":" <+> Doc.spread(specs) <+> declarator <> ";"
}
