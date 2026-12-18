package vct.col.ast.expr.literal.constant

import vct.col.ast.StringPointer
import vct.col.print.{Ctx, Doc, Precedence, Text}
import vct.col.ast.ops.StringPointerOps

trait StringPointerImpl[G] extends StringPointerOps[G] {
  this: StringPointer[G] =>
  override def precedence: Int = Precedence.ATOMIC
  override def layout(implicit ctx: Ctx): Doc = Text("\"" + value + "\"")
}
