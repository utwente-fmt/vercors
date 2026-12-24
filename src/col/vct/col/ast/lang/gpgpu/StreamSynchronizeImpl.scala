package vct.col.ast.lang.gpgpu

import vct.col.ast.StreamSynchronize
import vct.col.ast.ops.StreamSynchronizeOps
import vct.col.print._

trait StreamSynchronizeImpl[G] extends StreamSynchronizeOps[G] {
  this: StreamSynchronize[G] =>
  override def layout(implicit ctx: Ctx): Doc =
    Text(
      if (giveBack)
        "synchronize stream"
      else
        "destroy stream"
    ) <+> stream <> ";"
}
