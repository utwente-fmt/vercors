package vct.col.ast.lang.cpp

import vct.col.ast.CPPCudaDeviceFunction
import vct.col.print.{Ctx, Doc, Text}
import vct.col.ast.ops.CPPCudaDeviceFunctionOps

trait CPPCudaDeviceFunctionImpl[G] extends CPPCudaDeviceFunctionOps[G] {
  this: CPPCudaDeviceFunction[G] =>
  override def layout(implicit ctx: Ctx): Doc = Text("__device__")
}
