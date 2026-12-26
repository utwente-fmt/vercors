package vct.col.ast.lang.gpgpu

import vct.col.ast.StreamTakeFrom
import vct.col.ast.ops.StreamTakeFromOps
import vct.col.print._

trait StreamTakeFromImpl[G] extends StreamTakeFromOps[G] {
  this: StreamTakeFrom[G] =>
  override def layout(implicit ctx: Ctx): Doc =
    Text("take") <+> pointer <+> "from" <+> place <> ";"
}
