package vct.col.ast.lang.cpp

import vct.col.ast.{CPPCudaKernelLaunch, TCInt, TVoid, Type}
import vct.col.print._
import vct.col.ast.ops.CPPCudaKernelLaunchOps

trait CPPCudaKernelLaunchImpl[G] extends CPPCudaKernelLaunchOps[G] {
  this: CPPCudaKernelLaunch[G] =>
  override def t: Type[G] =
    if (hostFunction)
      TCInt()
    else
      TVoid()
  override def precedence: Int = Precedence.POSTFIX
  override def layout(implicit ctx: Ctx): Doc =
    if (hostFunction)
      Group(
        Text("cudaLaunchHostFunc(") <>
          Doc.args(stream.toSeq ++ (kernel +: args)) <> ")" <>
          DocUtil.givenYields(givenArgs, yields)
      )
    else
      Group(
        kernel.show <> "<<<" <>
          Doc.args(Seq(blocks, threads) ++ sharedMemBytes.toSeq ++ stream) <>
          ">>>" <> "(" <> Doc.args(args) <> ")" <>
          DocUtil.givenYields(givenArgs, yields)
      )
}
