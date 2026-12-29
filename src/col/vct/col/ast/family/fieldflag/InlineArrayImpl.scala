package vct.col.ast.family.fieldflag

import vct.col.ast.InlineArray
import vct.col.ast.ops.InlineArrayOps
import vct.col.print.{Ctx, Doc, Text}

trait InlineArrayImpl[G] extends InlineArrayOps[G] {
  this: InlineArray[G] =>

  override def layout(implicit ctx: Ctx): Doc =
    Text(s"/* array of ${size.map(_.toString).getOrElse("?")} */")
}
