package vct.col.ast.lang.gpgpu

import vct.col.ast.StreamFromStream
import vct.col.ast.ops.StreamFromStreamOps
import vct.col.print._

trait StreamFromStreamImpl[G] extends StreamFromStreamOps[G] {
  this: StreamFromStream[G] =>
  override def layout(implicit ctx: Ctx): Doc = Text("stream")
}
