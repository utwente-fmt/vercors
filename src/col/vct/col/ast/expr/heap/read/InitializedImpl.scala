package vct.col.ast.expr.heap.read

import vct.col.ast.{Initialized, TBool, Type}
import vct.col.ast.ops.InitializedOps
import vct.col.print.{Ctx, Doc, Precedence, Text}

trait InitializedImpl[G] extends InitializedOps[G] {
  this: Initialized[G] =>
  override def t: Type[G] = TBool()

  override def precedence: Int = Precedence.ATOMIC
  override def layout(implicit ctx: Ctx): Doc =
    Text("\\initialized(") <> value <> ")"
}
