package vct.col.ast.lang.gpgpu

import vct.col.ast.StreamTransfer
import vct.col.ast.ops.StreamTransferOps
import vct.col.print._

trait StreamTransferImpl[G] extends StreamTransferOps[G] {
  this: StreamTransfer[G] =>
  override def layout(implicit ctx: Ctx): Doc =
    Text("transfer stream") <+> from <+> "to" <+> to <> ";"
}
