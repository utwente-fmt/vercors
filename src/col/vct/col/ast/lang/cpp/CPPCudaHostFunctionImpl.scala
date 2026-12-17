package vct.col.ast.lang.cpp

import vct.col.ast.CPPCudaHostFunction
import vct.col.print.{Ctx, Doc, Text}
import vct.col.ast.ops.CPPCudaHostFunctionOps

trait CPPCudaHostFunctionImpl[G] extends CPPCudaHostFunctionOps[G] {
  this: CPPCudaHostFunction[G] =>
  override def layout(implicit ctx: Ctx): Doc = Text("__host__")
}
