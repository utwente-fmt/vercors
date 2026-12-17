package vct.col.ast.lang.cpp

import vct.col.ast.CPPGpuExtractBody
import vct.col.print.{Ctx, Doc, Text}
import vct.col.ast.ops.CPPGpuExtractBodyOps

trait CPPGpuExtractBodyImpl[G] extends CPPGpuExtractBodyOps[G] {
  this: CPPGpuExtractBody[G] =>
  override def layout(implicit ctx: Ctx): Doc =
    Doc.inlineSpec(Text("extract_body"))
}
