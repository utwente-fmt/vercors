package vct.col.ast.lang.gpgpu

import vct.col.ast.{Declaration, GpuKernel}
import vct.col.ast.util.Declarator
import vct.col.print._
import vct.col.ast.ops.GpuKernelOps

trait GpuKernelImpl[G] extends GpuKernelOps[G] with Declarator[G] {
  this: GpuKernel[G] =>
  override def declarations: Seq[Declaration[G]] =
    params ++ sharedMemory.map(_.variable) ++ contract.givenArgs ++
      contract.yieldsArgs

  override def layout(implicit ctx: Ctx): Doc =
    Doc.stack(Seq(
      Doc.inlineSpec(Text("kernel_dim") <+> kernelDim.toString <> ";"),
      contract,
      Group(
        (if (extractBody)
           Text("/*@ extract_body @*/ ")
         else
           Empty) <> Text("__global__ void") <+> ctx.name(this) <> "(" <>
          Doc.args(params) <> ")"
      ) <>
        body.map(b => Text(" ") <> Doc.stack(sharedMemory) <> b.layoutAsBlock)
          .getOrElse(Text(";")),
    ))
}
