package vct.col.ast.lang.gpgpu

import vct.col.ast.{StreamInvocation, Type}
import vct.col.ast.ops.StreamInvocationOps
import vct.col.print._

trait StreamInvocationImpl[G] extends StreamInvocationOps[G] {
  this: StreamInvocation[G] =>
  override def t: Type[G] = inv.t

  override def precedence: Int = Precedence.ATOMIC
  override def layout(implicit ctx: Ctx): Doc =
    Text("\\on_stream(") <> Doc.args((stream +: sources) :+ inv) <> ")"
}
