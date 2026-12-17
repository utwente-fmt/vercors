package vct.col.ast.lang.cpp

import vct.col.ast.CPPDevice
import vct.col.print.{Ctx, Doc, Text}
import vct.col.ast.ops.CPPDeviceOps

trait CPPDeviceImpl[G] extends CPPDeviceOps[G] {
  this: CPPDevice[G] =>
  override def layout(implicit ctx: Ctx): Doc = Doc.inlineSpec(Text("device"))
}
