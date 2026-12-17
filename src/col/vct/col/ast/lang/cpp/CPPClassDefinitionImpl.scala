package vct.col.ast.lang.cpp

import vct.col.ast.CPPClassDefinition
import vct.col.print._
import vct.col.ast.ops.CPPClassDefinitionOps

trait CPPClassDefinitionImpl[G] extends CPPClassDefinitionOps[G] {
  this: CPPClassDefinition[G] =>
  override def layout(implicit ctx: Ctx): Doc =
    Group(
      Text(
        if (isStruct)
          "struct"
        else
          "class"
      ) <+> name <+> "{" <> Doc.arg(Doc.stack(members.map(_.show))) <> "}"
    )
}
