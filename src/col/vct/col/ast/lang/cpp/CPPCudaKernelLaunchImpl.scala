package vct.col.ast.lang.cpp

import vct.col.ast.{CPPCudaKernelLaunch, TVoid, Type}
import vct.col.print._
import vct.col.ast.ops.CPPCudaKernelLaunchOps

trait CPPCudaKernelLaunchImpl[G] extends CPPCudaKernelLaunchOps[G] {
  this: CPPCudaKernelLaunch[G] =>
  override def t: Type[G] = TVoid()
  override def precedence: Int = Precedence.POSTFIX
  override def layout(implicit ctx: Ctx): Doc =
    Group(
      kernel.show <> "<<<" <>
        Doc.args(Seq(blocks, threads) ++ sharedMemBytes.toSeq ++ stream) <>
        ">>>" <> "(" <> Doc.args(args) <> ")" <>
        DocUtil.givenYields(givenArgs, yields)
    )
}
