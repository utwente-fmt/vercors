package vct.col.ast.lang.gpgpu

import vct.col.ast.StreamFromEvent
import vct.col.ast.ops.StreamFromEventOps
import vct.col.print._

trait StreamFromEventImpl[G] extends StreamFromEventOps[G] {
  this: StreamFromEvent[G] =>
  override def layout(implicit ctx: Ctx): Doc = Text("event")
}
