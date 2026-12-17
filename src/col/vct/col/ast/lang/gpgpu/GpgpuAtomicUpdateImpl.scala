package vct.col.ast.lang.gpgpu

import vct.col.ast.{Block, GpgpuAtomicUpdate, Type}
import vct.col.print.{Ctx, Doc, Empty, Group, Precedence, Show, Text}
import vct.col.ast.ops.GpgpuAtomicUpdateOps

trait GpgpuAtomicUpdateImpl[G] extends GpgpuAtomicUpdateOps[G] {
  this: GpgpuAtomicUpdate[G] =>
  override def t: Type[G] = location.t

  def layoutWith(implicit ctx: Ctx): Doc =
    Group(Text("with") <+> before.layoutAsBlock)

  def layoutThen(implicit ctx: Ctx): Doc =
    Group(Text("then") <+> after.layoutAsBlock)

  override def precedence: Int = Precedence.POSTFIX
  override def layout(implicit ctx: Ctx): Doc =
    (if (before == Block[G](Nil))
       Empty
     else
       Doc.inlineSpec(Show.lazily(layoutWith(_)))) <>
      Text("__vercors_atomic_update__(") <> location <> ", " <> value <> ")" <>
      (if (after == Block[G](Nil))
         Empty
       else
         Doc.inlineSpec(Show.lazily(layoutThen(_))))
}
