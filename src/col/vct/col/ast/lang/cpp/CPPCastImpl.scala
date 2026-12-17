package vct.col.ast.lang.cpp

import vct.col.ast.{CPPCast, Type}
import vct.col.print._
import vct.col.ast.ops.CPPCastOps

trait CPPCastImpl[G] extends CPPCastOps[G] {
  this: CPPCast[G] =>
  override def t: Type[G] = castType
  override def precedence: Int = Precedence.PREFIX
  override def layout(implicit ctx: Ctx): Doc =
    Text("(") <> castType <> ")" <> assoc(expr)
}
