package vct.col.ast.lang.cpp

import vct.col.ast.CPPCudaKernel
import vct.col.print.{Ctx, Doc, Text}
import vct.col.ast.ops.CPPCudaKernelOps

trait CPPCudaKernelImpl[G] extends CPPCudaKernelOps[G] {
  this: CPPCudaKernel[G] =>
  override def layout(implicit ctx: Ctx): Doc = Text("__global__")
}
