package vct.col.ast.expr.op

import vct.col.ast.`type`.typeclass.TFloats.getFloatMax
import vct.col.ast.{
  BinExpr,
  BitwiseType,
  CPPPrimitiveType,
  CPrimitiveType,
  CSpecificationType,
  Expr,
  IntType,
  LLVMTInt,
  TAnyValue,
  TBool,
  TCInt,
  TCheckedInt,
  TConst,
  TInt,
  TProcess,
  TRational,
  TString,
  TUnique,
  TVector,
  Type,
}
import vct.col.origin.Origin
import vct.col.resolve.lang.{C, CPP}
import vct.col.typerules.{CoercionUtils, TypeSize, Types}
import vct.result.VerificationError
import vct.result.VerificationError.Unreachable

import scala.annotation.tailrec

object BinOperatorTypes {
  def isCIntOp[G](lt: Type[G], rt: Type[G]): Boolean =
    CoercionUtils.getCoercion(lt, TCInt()).isDefined &&
      CoercionUtils.getCoercion(rt, TCInt()).isDefined

  def isIntOp[G](lt: Type[G], rt: Type[G]): Boolean =
    CoercionUtils.getCoercion(lt, TInt()).isDefined &&
      CoercionUtils.getCoercion(rt, TInt()).isDefined

  def isRationalOp[G](lt: Type[G], rt: Type[G]): Boolean =
    CoercionUtils.getCoercion(lt, TRational()).isDefined &&
      CoercionUtils.getCoercion(rt, TRational()).isDefined

  def isBoolOp[G](lt: Type[G], rt: Type[G]): Boolean =
    CoercionUtils.getCoercion(lt, TBool()).isDefined &&
      CoercionUtils.getCoercion(rt, TBool()).isDefined

  /** Both types are bool itself, and not a type that can become a bool. */
  def isOnlyBoolOp[G](lt: Type[G], rt: Type[G]): Boolean = {
    def isBool(t: Type[G]): Boolean =
      stripTypeAnnotations(t) match {
        case TBool() => true
        case CPPPrimitiveType(specs) =>
          stripTypeAnnotations(CPP.getBaseTypeFromSpecs(specs)) == TBool[G]()
        case _ => false
      }
    isBool(lt) && isBool(rt)
  }

  def isLLVMIntOp[G](lt: Type[G], rt: Type[G]): Boolean =
    (lt, rt) match {
      case (LLVMTInt(_), LLVMTInt(_)) => true
      case _ => false
    }

  def isStringOp[G](lt: Type[G], rt: Type[G]): Boolean =
    CoercionUtils.getCoercion(lt, TString()).isDefined

  def isBagOp[G](lt: Type[G], rt: Type[G]): Boolean =
    CoercionUtils.getAnyBagCoercion(lt).isDefined
  def isMapOp[G](lt: Type[G], rt: Type[G]): Boolean =
    CoercionUtils.getAnyMapCoercion(lt).isDefined
  def isPointerOp[G](lt: Type[G], rt: Type[G]): Boolean =
    CoercionUtils.getAnyPointerCoercion(lt).isDefined
  def isProcessOp[G](lt: Type[G], rt: Type[G]): Boolean =
    CoercionUtils.getCoercion(lt, TProcess()).isDefined
  def isSeqOp[G](lt: Type[G], rt: Type[G]): Boolean =
    CoercionUtils.getAnySeqCoercion(lt).isDefined
  def isSetOp[G](lt: Type[G], rt: Type[G]): Boolean =
    CoercionUtils.getAnySetCoercion(lt).isDefined
  def isVectorOp[G](lt: Type[G], rt: Type[G]): Boolean =
    CoercionUtils.getAnyVectorCoercion(lt).isDefined

  def isVectorIntOp[G](lt: Type[G], rt: Type[G]): Boolean = {
    (for {
      (_, TVector(sizeL, eL)) <- CoercionUtils.getAnyVectorCoercion(lt)
      (_, TVector(sizeR, eR)) <- CoercionUtils.getAnyVectorCoercion(rt)
    } yield
      if (sizeL != sizeR)
        ???
      else
        isIntOp(eL, eR)).getOrElse(false)
  }

  def getVectorType[G](lt: Type[G], rt: Type[G], o: Origin): TVector[G] = {
    (for {
      (_, TVector(sizeL, eL)) <- CoercionUtils.getAnyVectorCoercion(lt)
      (_, TVector(sizeR, eR)) <- CoercionUtils.getAnyVectorCoercion(rt)
    } yield
      if (sizeL != sizeR)
        ???
      else
        TVector[G](sizeL, getNumericType(eL, eR, o))).get
  }

  case class NumericBinError(lt: Type[_], rt: Type[_], o: Origin)
      extends VerificationError.UserError {
    override def text: String =
      o.messageInContext(
        f"Expected types to be numeric, but got: ${lt} and ${rt}"
      )
    override def code: String = "numericBinError"
  }

  def getBits[G](t: Type[G]): Int =
    t.bits match {
      case TypeSize.Unknown() => 0
      case TypeSize.Exact(size) => size.intValue
      case TypeSize.Minimally(_) => 0
    }

  @tailrec
  def stripTypeAnnotations[G](t: Type[G]): Type[G] =
    t match {
      case TConst(it) => stripTypeAnnotations(it)
      case TUnique(it, _) => stripTypeAnnotations(it)
      case _ => t
    }

  def getNumericType[G](ltt: Type[G], rtt: Type[G], o: Origin): Type[G] = {
    val lt = stripTypeAnnotations(ltt)
    val rt = stripTypeAnnotations(rtt)
    if (isCIntOp(lt, rt))
      (lt, rt) match {
        case (l: BitwiseType[G], r: BitwiseType[G])
            if l.signed == r.signed && getBits(l) != 0 &&
              getBits(l) >= getBits(r) =>
          l
        case (TUnique(l: BitwiseType[G], _), TUnique(r: BitwiseType[G], _))
            if l.signed == r.signed && getBits(l) != 0 &&
              getBits(l) >= getBits(r) =>
          l
        case (l: BitwiseType[G], TUnique(r: BitwiseType[G], _))
            if l.signed == r.signed && getBits(l) != 0 &&
              getBits(l) >= getBits(r) =>
          l
        case (TUnique(l: BitwiseType[G], _), r: BitwiseType[G])
            if l.signed == r.signed && getBits(l) != 0 &&
              getBits(l) >= getBits(r) =>
          l
        case (l: BitwiseType[G], r: BitwiseType[G])
            if l.signed == r.signed && getBits(r) != 0 &&
              getBits(r) >= getBits(l) =>
          r
        case (TUnique(l: BitwiseType[G], _), TUnique(r: BitwiseType[G], _))
            if l.signed == r.signed && getBits(r) != 0 &&
              getBits(r) >= getBits(l) =>
          r
        case (l: BitwiseType[G], TUnique(r: BitwiseType[G], _))
            if l.signed == r.signed && getBits(r) != 0 &&
              getBits(r) >= getBits(l) =>
          r
        case (TUnique(l: BitwiseType[G], _), r: BitwiseType[G])
            if l.signed == r.signed && getBits(r) != 0 &&
              getBits(r) >= getBits(l) =>
          r
        case _ => TCInt[G]()
      }
    else if (isLLVMIntOp(lt, rt))
      Types.leastCommonSuperType(lt, rt).asInstanceOf[LLVMTInt[G]]
    else if (isIntOp(lt, rt)) {
      (lt, rt) match {
        case (l @ TCheckedInt(gteL, ltL), TCheckedInt(gteR, ltR)) =>
          if (gteL == gteR && ltL == ltR)
            TCheckedInt[G](gteL, ltL)(l.blame)
          // Refer to section 6.3.1 of the C standard for discussion on integer type rankings and type promotions
          else
            throw Unreachable("What to do when the checked ints conflict?")
        case (TCheckedInt(_, _), _) | (_, TCheckedInt(_, _)) =>
          // If one int is not a checked int, then it is a mathematical integer
          TInt[G]()
        case _ => TInt[G]()
      }
    }
    // TODO (AS): This TAnyValue check is because we do not yet have the correct types for pointer variables during
    //            LangLLVMToCol therefore querying the type of a binary operator which has operands whose values derive
    //            from the type of these pointers will yield the NumericBinError below. By making the dereference of
    //            these pointers return TAnyValue() and checking for it here we delay this check until a later pass.
    else if (lt == TAnyValue[G]() || rt == TAnyValue[G]())
      TAnyValue[G]()
    else {

      getFloatMax[G](lt, rt) getOrElse
        (if (isRationalOp(lt, rt))
           TRational[G]()
         else
           throw NumericBinError(lt, rt, o))
    }
  }
}

trait BinExprImpl[G] {
  this: BinExpr[G] =>
  def left: Expr[G]
  def right: Expr[G]

  def isCIntOp: Boolean = BinOperatorTypes.isCIntOp(left.t, right.t)

  def isIntOp: Boolean = BinOperatorTypes.isIntOp(left.t, right.t)

  def isRationalOp: Boolean = BinOperatorTypes.isRationalOp(left.t, right.t)

  def isLLVMIntOp: Boolean = BinOperatorTypes.isLLVMIntOp(left.t, right.t)

  def isBoolOp: Boolean = BinOperatorTypes.isBoolOp(left.t, right.t)

  def isOnlyBoolOp: Boolean = BinOperatorTypes.isOnlyBoolOp(left.t, right.t)
  def isStringOp: Boolean = BinOperatorTypes.isStringOp(left.t, right.t)

  def isBagOp: Boolean = BinOperatorTypes.isBagOp(left.t, right.t)
  def isMapOp: Boolean = BinOperatorTypes.isMapOp(left.t, right.t)
  def isPointerOp: Boolean = BinOperatorTypes.isPointerOp(left.t, right.t)
  def isProcessOp: Boolean = BinOperatorTypes.isProcessOp(left.t, right.t)
  def isSeqOp: Boolean = BinOperatorTypes.isSeqOp(left.t, right.t)
  def isSetOp: Boolean = BinOperatorTypes.isSetOp(left.t, right.t)
  def isVectorOp: Boolean = BinOperatorTypes.isVectorOp(left.t, right.t)
  def isVectorIntOp: Boolean = BinOperatorTypes.isVectorIntOp(left.t, right.t)

  lazy val getNumericType: Type[G] = BinOperatorTypes
    .getNumericType(left.t, right.t, o)

  lazy val getVectorType: TVector[G] = BinOperatorTypes
    .getVectorType(left.t, right.t, o)
}
