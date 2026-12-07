package vct.col.ast.`type`.typeclass

import vct.col.ast._
import vct.col.check.{CheckContext, CheckError}
import vct.col.ref.Ref
import vct.col.rewrite.NonLatchingRewriter
import vct.col.typerules.{CoercionUtils, TypeSize}
import vct.col.print._
import vct.col.ast.ops.TypeFamilyOps
import vct.col.ast.rewrite.TypeCoercionVisitor
import vct.col.util.IdentitySuccessorsProvider

trait TypeImpl[G] extends TypeFamilyOps[G] {
  this: Type[G] =>

  /** Dispatches to the visitor method for this type (generated per node). */
  def anyCoercionVisit(
      v: TypeCoercionVisitor,
      target: Type[G],
      otherwise: => Option[Coercion[G]],
  ): Option[Coercion[G]]

  var storedBits: TypeSize = TypeSize.Unknown()

  def bits: TypeSize = storedBits

  def superTypeOf(other: Type[G]): Boolean =
    CoercionUtils.getCoercion(other, this).isDefined

  override def check(context: CheckContext[G]): Seq[CheckError] = Nil

  def asSeq: Option[TSeq[G]] = CoercionUtils.getAnySeqCoercion(this).map(_._2)
  def asSet: Option[TSet[G]] = CoercionUtils.getAnySetCoercion(this).map(_._2)
  def asVector: Option[TVector[G]] =
    CoercionUtils.getAnyVectorCoercion(this).map(_._2)
  def asBag: Option[TBag[G]] = CoercionUtils.getAnyBagCoercion(this).map(_._2)
  def asPointer: Option[PointerType[G]] =
    CoercionUtils.getAnyPointerCoercion(this).map(_._2)
  def asArray: Option[TArray[G]] =
    CoercionUtils.getAnyArrayCoercion(this).map(_._2)
  def asCArray: Option[CTArray[G]] =
    CoercionUtils.getAnyCArrayCoercion(this).map(_._2)
  def asCPPArray: Option[CPPTArray[G]] =
    CoercionUtils.getAnyCPPArrayCoercion(this).map(_._2)
  def asPointerArray: Option[PointerArrayType[G]] =
    this match {
      case p: PointerArrayType[G] => Some(p)
      case _ => None
    }
  def asOption: Option[TOption[G]] =
    CoercionUtils.getAnyOptionCoercion(this).map(_._2)
  def asMap: Option[TMap[G]] = CoercionUtils.getAnyMapCoercion(this).map(_._2)
  def asTuple: Option[TTuple[G]] =
    CoercionUtils.getAnyTupleCoercion(this).map(_._2)
  def asMatrix: Option[TMatrix[G]] =
    CoercionUtils.getAnyMatrixCoercion(this).map(_._2)
  def asModel: Option[TModel[G]] =
    CoercionUtils.getAnyModelCoercion(this).map(_._2)
  def asClass: Option[TClass[G]] =
    CoercionUtils.getAnyClassCoercion(this).map(_._2)
  def asEither: Option[TEither[G]] =
    CoercionUtils.getAnyEitherCoercion(this).map(_._2)
  def asBitvec: Option[TSmtlibBitVector[G]] =
    CoercionUtils.getAnyBitvecCoercion(this).map(_._2)
  def asSmtlibFloat: Option[TSmtlibFloatingPoint[G]] =
    CoercionUtils.getAnySmtlibFloatCoercion(this).map(_._2)
  def asSmtlibArray: Option[TSmtlibArray[G]] =
    CoercionUtils.getAnySmtlibArrayCoercion(this).map(_._2)
  def asSmtlibSeq: Option[TSmtlibSeq[G]] =
    CoercionUtils.getAnySmtlibSeqCoercion(this).map(_._2)
  def asByReferenceClass: Option[TByReferenceClass[G]] =
    this match {
      // TODO: Check uses should this be a coercion to also catch null and the like?
      case cls: TByReferenceClass[G] => Some(cls)
      case _ => None
    }
  def asByValueClass: Option[TByValueClass[G]] =
    this match {
      case cls: TByValueClass[G] => Some(cls)
      case _ => None
    }
  /*def asVector: Option[TVector] = optMatch(this) { case vec: TVector => vec }*/

  def particularize(substitutions: Map[Variable[G], Type[G]]): Type[G] = {
    case object Particularize extends NonLatchingRewriter[G, G] {
      override val succProvider: SuccessorsProvider[G, G] =
        new IdentitySuccessorsProvider

      override def dispatch(t: Type[G]): Type[G] =
        t match {
          case TVar(Ref(v)) => substitutions(v)
          case old @ TCInt() =>
            val cint = TCInt[G]()
            cint.storedBits = old.storedBits
            cint.signed = old.signed
            cint.rank = old.rank
            cint
          case other => super.dispatch(other)
        }
    }
    Particularize.dispatch(this)
  }

  def layoutSplitDeclarator(implicit ctx: Ctx): (Doc, Doc) =
    (show, vct.col.print.Empty)

  protected def open(implicit ctx: Ctx): Doc =
    Text(ctx.syntax match {
      case Ctx.Silver => "["
      case Ctx.Isar => "("
      case _ => "<"
    })

  protected def close(implicit ctx: Ctx): Doc =
    Text(ctx.syntax match {
      case Ctx.Silver => "]"
      case Ctx.Isar => ")"
      case _ => ">"
    })
}
