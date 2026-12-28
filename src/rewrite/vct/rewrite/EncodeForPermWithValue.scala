package vct.col.rewrite
import hre.util.ScopedStack
import vct.col.ast._
import vct.col.origin.{LabelContext, Origin, PanicBlame, PreferredName}
import vct.col.util.AstBuildHelpers._
import vct.col.util.Substitute

case object EncodeForPermWithValue extends RewriterBuilder {
  override def key: String = "encodeForPermWithValue"
  override def desc: String =
    "Expand \\forperm_with_value over all declared fields"
}

case class EncodeForPermWithValue[Pre <: Generation]() extends Rewriter[Pre] {
  val currentFields: ScopedStack[Seq[SilverField[Pre]]] = ScopedStack()

  override def dispatch(program: Program[Pre]): Program[Post] =
    currentFields.having(program.declarations.collect {
      case field: SilverField[Pre] => field
    }) { rewriteDefault(program) }

  override def dispatch(e: Expr[Pre]): Expr[Post] =
    e match {
      case ForPermWithValue(binding, body) =>
        // Fields with a number or a boolean come last: where these are may
        // depend on the value of another field, such as a pointer in a struct
        val (values, references) = currentFields.top.partition(_.t match {
          case _: IntType[Pre] | _: FloatType[Pre] | TBool() | TRational() =>
            true
          case _ => false
        })
        foldAnd((references ++ values).map { field =>
          implicit val o: Origin = e.o
          val obj =
            new Variable[Pre](TRef())(
              Origin(Seq(LabelContext("\\forperm_with_value")))
                .where(name = "obj")
            )
          val newBody = Substitute[Pre](Map(
            binding.get ->
              SilverDeref[Pre](obj.get, field.ref)(PanicBlame("schematic"))
          )).dispatch(body)
          dispatch(ForPerm(
            Seq(obj),
            SilverFieldLocation[Pre](obj.get, field.ref),
            newBody,
          ))
        })(e.o)

      case other => rewriteDefault(other)
    }
}
