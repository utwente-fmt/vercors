package vct.col.ast.lang.gpgpu

import vct.col.ast.StreamFromHost
import vct.col.ast.ops.StreamFromHostOps
import vct.col.print._

trait StreamFromHostImpl[G] extends StreamFromHostOps[G] {
  this: StreamFromHost[G] =>
  override def layout(implicit ctx: Ctx): Doc = Text("host")
}
