package vct.col.rewrite

import vct.col.ast
import vct.col.ast.{
  Function,
  FunctionInvocation,
  Null,
  Result,
  StringPointer,
  UnitAccountedPredicate,
  Variable,
  CharValue,
  Concat,
  Expr,
  LiteralSeq,
  StringConcat,
  StringValue,
  TChar,
  TInt,
  TSeq,
  TString,
  Type,
}
import vct.col.rewrite.{Generation, Rewriter, RewriterBuilder}
import vct.col.ast.RewriteHelpers._
import vct.col.rewrite.EncodeString.toCodepoints
import vct.col.origin.{Origin, PanicBlame, UnsafeDontCare}
import vct.col.util.AstBuildHelpers._

import scala.collection.mutable
import scala.collection.mutable.ArrayBuffer

case object EncodeString extends RewriterBuilder {
  override def key: String = "encodeString"
  override def desc: String = "Encodes spec string using seq<char>."

  def toCodepoints(str: String): Seq[Int] = {
    val all = ArrayBuffer[Int]()
    var offset = 0
    while (offset < str.length) {
      val codepoint = str.codePointAt(offset)
      all.addOne(codepoint)
      offset += Character.charCount(codepoint)
    }
    all.toSeq
  }
}

case class EncodeString[Pre <: Generation]() extends Rewriter[Pre] {
  private val stringPointerFunctions: mutable.Map[Type[Post], Function[Post]] =
    mutable.Map()
  private var stringPointerCount: Int = 0

  /** A string literal used as a `char *` (C, C++):
    * `__vercors_string_literal(id)`, a function without body that gives a
    * non-null pointer. No one has permission for its memory, so the characters
    * cannot be read in verified code; that is sound, as nothing is known about
    * them. Each literal gets its own id, so different literals need not be the
    * same pointer.
    */
  private def stringPointer(sp: StringPointer[Pre]): Expr[Post] = {
    implicit val o: Origin = sp.o
    val t = dispatch(sp.t)
    val f = stringPointerFunctions.getOrElseUpdate(
      t, {
        val id = new Variable[Post](TInt())(o.where(name = "id"))
        globalDeclarations.declare(withResult((result: Result[Post]) =>
          function[Post](
            blame = PanicBlame("A string literal has no body."),
            contractBlame = UnsafeDontCare
              .Satisfiability("a non-null pointer exists"),
            returnType = t,
            args = Seq(id),
            ensures = UnitAccountedPredicate(result !== Null[Post]()),
          )(o.where(name = "__vercors_string_literal"))
        ))
      },
    )
    stringPointerCount += 1
    FunctionInvocation[Post](
      f.ref,
      Seq(const[Post](stringPointerCount)),
      Nil,
      Nil,
      Nil,
    )(PanicBlame("A string literal has no precondition."))
  }

  override def dispatch(expr: Expr[Pre]): Expr[Post] =
    expr match {
      case sp: StringPointer[Pre] => stringPointer(sp)
      case StringValue(data) =>
        LiteralSeq[Post](TChar(), toCodepoints(data).map(CharValue(_)(expr.o)))(
          expr.o
        )
      case StringConcat(l, r) => Concat(dispatch(l), dispatch(r))(expr.o)
      case e => rewriteDefault(e)
    }

  override def dispatch(t: Type[Pre]): Type[Post] =
    t match {
      case TString() => TSeq[Post](TChar[Post]()(t.o))(t.o)
      case t => rewriteDefault(t)
    }
}
