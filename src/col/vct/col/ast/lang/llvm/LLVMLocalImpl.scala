package vct.col.ast.lang.llvm

import vct.col.ast.{LLVMLocal, Type}
import vct.col.print.{Ctx, Doc, Text}
import vct.col.ast.ops.LLVMLocalOps
import vct.col.resolve.NoSuchNameError

trait LLVMLocalImpl[G] extends LLVMLocalOps[G] {
  this: LLVMLocal[G] =>
  override lazy val t: Type[G] =
    ref match {
      case Some(variable) => variable.decl.t
      case None => throw NoSuchNameError("local", name, this)
    }

  override def layout(implicit ctx: Ctx): Doc = Text(name)
}
