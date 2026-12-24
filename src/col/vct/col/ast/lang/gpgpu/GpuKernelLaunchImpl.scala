package vct.col.ast.lang.gpgpu

import vct.col.ast.{GpuKernelLaunch, TVoid, Type}
import vct.col.print._
import vct.col.ast.ops.GpuKernelLaunchOps

trait GpuKernelLaunchImpl[G] extends GpuKernelLaunchOps[G] {
  this: GpuKernelLaunch[G] =>
  override def t: Type[G] = TVoid()
  override def precedence: Int = Precedence.POSTFIX

  override def layout(implicit ctx: Ctx): Doc =
    Group(
      Text(ctx.name(kernel)) <> "<<<" <> "dim3(" <> Doc.args(gridDims) <>
        "), dim3(" <> Doc.args(blockDims) <> ")" <>
        (if (sharedSizes.nonEmpty)
           Text(", ") <> Doc.args(sharedSizes)
         else
           Empty) <>
        stream.map(s => Text(", stream = ") <> s).getOrElse(Empty) <> ">>>(" <>
        Doc.args(args) <> ")" <> DocUtil.givenYields(givenArgs, yields)
    )
}
