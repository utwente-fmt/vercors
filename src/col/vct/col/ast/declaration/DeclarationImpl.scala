package vct.col.ast.declaration

import vct.col.ast.node.NodeImpl
import vct.col.ast.{AbstractRewriter, Declaration}
import vct.col.check.{
  CheckContext,
  CheckError,
  TypeError,
  TypeErrorExplanation,
  TypeErrorText,
}
import vct.col.debug.{DebugRewriteState, Dropped, NotProcessed}
import vct.col.ref.{DirectRef, Ref}
import vct.col.rewrite.InitialGeneration
import vct.col.typerules.{CoercingRewriter, NopCoercingRewriter}

import scala.reflect.ClassTag

trait DeclarationImpl[G] extends NodeImpl[G] {
  this: Declaration[G] =>
  var debugRewriteState: DebugRewriteState = NotProcessed

  def drop(): Unit = debugRewriteState = Dropped

  def rewriteDefault[G1]()(
      implicit rw: AbstractRewriter[G, G1]
  ): Declaration[G1]

  /** Create a Ref to this declaration. This is often useful in a place where
    * the type of the ref can be directly inferred, e.g.
    * `FunctionInvocation(func.ref, ...)`. The witness to `this.type <:< T`
    * demands that the inferred T at least supports the type of this
    * declaration.
    */
  def ref[Decl <: Declaration[G]](
      implicit tag: ClassTag[Decl],
      witness: this.type <:< Decl,
  ): Ref[G, Decl] = new DirectRef[G, Decl](this)

  override def check(context: CheckContext[G]): Seq[CheckError] =
    try {
      NopCoercingRewriter.forChecking
        .coerce(this.asInstanceOf[Declaration[InitialGeneration]])
      Nil
    } catch {
      case CoercingRewriter.Incoercible(e, t) => Seq(TypeError(e, t))
      case CoercingRewriter.IncoercibleText(e, m) => Seq(TypeErrorText(e, m))
      case CoercingRewriter.IncoercibleExplanation(e, m) =>
        Seq(TypeErrorExplanation(e, m))
    }

  override def enterCheckContextDeclarationStack(
      context: CheckContext[G]
  ): Seq[Declaration[G]] = this +: context.declarationStack
}
