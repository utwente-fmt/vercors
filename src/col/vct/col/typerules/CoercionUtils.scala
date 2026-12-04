package vct.col.typerules

import hre.util.FuncTools
import vct.col.ast._
import vct.col.origin.{DiagnosticOrigin, Origin}
import vct.col.ref.Ref
import vct.col.resolve.lang.{C, CPP}
import vct.col.resolve.lang.CPP.getBaseTypeFromSpecs

import scala.annotation.tailrec

case object CoercionUtils extends vct.col.ast.rewrite.TypeCoercionVisitor {
  private implicit val o: Origin = DiagnosticOrigin

  // We only want Coercions that are promoting in C
  def getCoercion[G](source: Type[G], target: Type[G]): Option[Coercion[G]] =
    getAnyCoercion(source, target).filter(_.isCPromoting)

  // We don't want pointers to coerce just between anything, just some things we allow
  def getPointerCoercion[G](
      source: Type[G],
      target: Type[G],
      innerSource: Type[G],
      innerTarget: Type[G],
  ): Option[Coercion[G]] = {
    Some((innerSource, innerTarget) match {
      case (l, r) if l == r => CoerceIdentity(source)
      case (TCInt(), TInt()) => CoerceCIntInt(source)
      case (TCheckedInt(_, _), TInt()) => CoerceCheckedIntInt()
      case (CPrimitiveType(specs), r) =>
        specs.collectFirst { case spec: CSpecificationType[G] => spec } match {
          case Some(CSpecificationType(t)) =>
            return getPointerCoercion(source, target, t, r)
          case None => return None
        }
      case (l, CPrimitiveType(specs)) =>
        specs.collectFirst { case spec: CSpecificationType[G] => spec } match {
          case Some(CSpecificationType(t)) =>
            return getPointerCoercion(source, target, l, t)
          case None => return None
        }
      case (TUnique(l, _), TUnique(r, _)) =>
        if (l == r)
          CoerceBetweenUniquePointer(source, target)
        else
          return None
      case (TUnique(l, _), r) =>
        if (l == r)
          CoerceFromUniquePointer(source, target)
        else
          return None
      case (l, TUnique(r, _)) =>
        if (l == r)
          CoerceToUniquePointer(source, target)
        else
          return None
      case (t: CTStructUnique[G], s)
          if C.stripUniqueType(t) == C.stripUniqueType(s) =>
        CoerceBetweenUniqueStruct(source, target)
      case (t, s: CTStructUnique[G])
          if C.stripUniqueType(t) == C.stripUniqueType(s) =>
        CoerceBetweenUniqueStruct(source, target)
      case (s: TClass[G], TClassUnique(innerClass, _)) if s == innerClass =>
        CoerceBetweenUniqueClass(source, target)
      case (TClassUnique(innerClass, _), t: TClass[G]) if innerClass == t =>
        CoerceBetweenUniqueClass(source, target)
      case (TClassUnique(clsS, _), TClassUnique(clsT, _)) if clsS == clsT =>
        CoerceBetweenUniqueClass(source, target)
      case _ => return None
    })
  }

  // Coercions are looked up per source type: the source type dispatches (one virtual call, through the
  // generated TypeCoercionVisitor) to a method that tries, in the original order, only the rules that can
  // apply to that type. Each rule is a method that returns null if its pattern does not match.
  def getAnyCoercion[G](source: Type[G], target: Type[G]): Option[Coercion[G]] =
    source.anyCoercionVisit(this, target)

  // format: off

  override def anyCoercionFromAnyType[G](source: Type[G], target: Type[G]): Option[Coercion[G]] = {
    var r: Option[Coercion[G]] = null
    r = anyCoercionRule1(source, target); if (r ne null) return r // (_, _: TNotAValue[_])
    r = anyCoercionRule2(source, target); if (r ne null) return r // (source, target) if source == target
    r = anyCoercionRule4(source, target); if (r ne null) return r // (_, TAny())
    r = anyCoercionRule7(source, target); if (r ne null) return r // (source, TUnique(target, ti))
    r = anyCoercionRule9(source, target); if (r ne null) return r // (t, s: CTStructUnique[G]) if C.stripUniqueType(t) == C.stripUniqueT...
    r = anyCoercionRule11(source, target); if (r ne null) return r // (source, TConst(target))
    r = anyCoercionRule18(source, target); if (r ne null) return r // (_, TAnyValue())
    r = anyCoercionRule107(source, target); if (r ne null) return r // (source, target @ TUnion(ts))
    r = anyCoercionRule114(source, target); if (r ne null) return r // (source, target @ CPrimitiveType(specs))
    r = anyCoercionRule116(source, target); if (r ne null) return r // (source, target @ CPPPrimitiveType(specs))
    r = anyCoercionRule122(source, target); if (r ne null) return r // (_, _)
    throw new MatchError((source, target))
  }

  override def anyCoercionFromCPPPrimitiveType[G](source: CPPPrimitiveType[G], target: Type[G]): Option[Coercion[G]] = {
    var r: Option[Coercion[G]] = null
    r = anyCoercionRule1(source, target); if (r ne null) return r // (_, _: TNotAValue[_])
    r = anyCoercionRule2(source, target); if (r ne null) return r // (source, target) if source == target
    r = anyCoercionRule4(source, target); if (r ne null) return r // (_, TAny())
    r = anyCoercionRule7(source, target); if (r ne null) return r // (source, TUnique(target, ti))
    r = anyCoercionRule9(source, target); if (r ne null) return r // (t, s: CTStructUnique[G]) if C.stripUniqueType(t) == C.stripUniqueT...
    r = anyCoercionRule11(source, target); if (r ne null) return r // (source, TConst(target))
    r = anyCoercionRule18(source, target); if (r ne null) return r // (_, TAnyValue())
    r = anyCoercionRule107(source, target); if (r ne null) return r // (source, target @ TUnion(ts))
    r = anyCoercionRule114(source, target); if (r ne null) return r // (source, target @ CPrimitiveType(specs))
    r = anyCoercionRule115(source, target); if (r ne null) return r // (source @ CPPPrimitiveType(specs), target)
    r = anyCoercionRule116(source, target); if (r ne null) return r // (source, target @ CPPPrimitiveType(specs))
    r = anyCoercionRule122(source, target); if (r ne null) return r // (_, _)
    throw new MatchError((source, target))
  }

  override def anyCoercionFromCPPTArray[G](source: CPPTArray[G], target: Type[G]): Option[Coercion[G]] = {
    var r: Option[Coercion[G]] = null
    r = anyCoercionRule1(source, target); if (r ne null) return r // (_, _: TNotAValue[_])
    r = anyCoercionRule2(source, target); if (r ne null) return r // (source, target) if source == target
    r = anyCoercionRule4(source, target); if (r ne null) return r // (_, TAny())
    r = anyCoercionRule7(source, target); if (r ne null) return r // (source, TUnique(target, ti))
    r = anyCoercionRule9(source, target); if (r ne null) return r // (t, s: CTStructUnique[G]) if C.stripUniqueType(t) == C.stripUniqueT...
    r = anyCoercionRule11(source, target); if (r ne null) return r // (source, TConst(target))
    r = anyCoercionRule18(source, target); if (r ne null) return r // (_, TAnyValue())
    r = anyCoercionRule44(source, target); if (r ne null) return r // (CPPTArray(_, innerType), TArray(element)) if element == innerType
    r = anyCoercionRule71(source, target); if (r ne null) return r // (CPPTArray(_, innerType), TPointer(element, None))
    r = anyCoercionRule107(source, target); if (r ne null) return r // (source, target @ TUnion(ts))
    r = anyCoercionRule114(source, target); if (r ne null) return r // (source, target @ CPrimitiveType(specs))
    r = anyCoercionRule116(source, target); if (r ne null) return r // (source, target @ CPPPrimitiveType(specs))
    r = anyCoercionRule122(source, target); if (r ne null) return r // (_, _)
    throw new MatchError((source, target))
  }

  override def anyCoercionFromCPrimitiveType[G](source: CPrimitiveType[G], target: Type[G]): Option[Coercion[G]] = {
    var r: Option[Coercion[G]] = null
    r = anyCoercionRule1(source, target); if (r ne null) return r // (_, _: TNotAValue[_])
    r = anyCoercionRule2(source, target); if (r ne null) return r // (source, target) if source == target
    r = anyCoercionRule4(source, target); if (r ne null) return r // (_, TAny())
    r = anyCoercionRule7(source, target); if (r ne null) return r // (source, TUnique(target, ti))
    r = anyCoercionRule9(source, target); if (r ne null) return r // (t, s: CTStructUnique[G]) if C.stripUniqueType(t) == C.stripUniqueT...
    r = anyCoercionRule11(source, target); if (r ne null) return r // (source, TConst(target))
    r = anyCoercionRule18(source, target); if (r ne null) return r // (_, TAnyValue())
    r = anyCoercionRule107(source, target); if (r ne null) return r // (source, target @ TUnion(ts))
    r = anyCoercionRule113(source, target); if (r ne null) return r // (source @ CPrimitiveType(specs), target)
    r = anyCoercionRule114(source, target); if (r ne null) return r // (source, target @ CPrimitiveType(specs))
    r = anyCoercionRule116(source, target); if (r ne null) return r // (source, target @ CPPPrimitiveType(specs))
    r = anyCoercionRule122(source, target); if (r ne null) return r // (_, _)
    throw new MatchError((source, target))
  }

  override def anyCoercionFromCTArray[G](source: CTArray[G], target: Type[G]): Option[Coercion[G]] = {
    var r: Option[Coercion[G]] = null
    r = anyCoercionRule1(source, target); if (r ne null) return r // (_, _: TNotAValue[_])
    r = anyCoercionRule2(source, target); if (r ne null) return r // (source, target) if source == target
    r = anyCoercionRule4(source, target); if (r ne null) return r // (_, TAny())
    r = anyCoercionRule7(source, target); if (r ne null) return r // (source, TUnique(target, ti))
    r = anyCoercionRule9(source, target); if (r ne null) return r // (t, s: CTStructUnique[G]) if C.stripUniqueType(t) == C.stripUniqueT...
    r = anyCoercionRule11(source, target); if (r ne null) return r // (source, TConst(target))
    r = anyCoercionRule18(source, target); if (r ne null) return r // (_, TAnyValue())
    r = anyCoercionRule43(source, target); if (r ne null) return r // (t: CTArray[G], TArray(element)) if element == t.innerMostType
    r = anyCoercionRule59(source, target); if (r ne null) return r // (CTArray(_, elementL), pt: PointerType[G])
    r = anyCoercionRule70(source, target); if (r ne null) return r // (at: CTArray[G], t @ CTPointer(element))
    r = anyCoercionRule107(source, target); if (r ne null) return r // (source, target @ TUnion(ts))
    r = anyCoercionRule114(source, target); if (r ne null) return r // (source, target @ CPrimitiveType(specs))
    r = anyCoercionRule116(source, target); if (r ne null) return r // (source, target @ CPPPrimitiveType(specs))
    r = anyCoercionRule122(source, target); if (r ne null) return r // (_, _)
    throw new MatchError((source, target))
  }

  override def anyCoercionFromCTFunction[G](source: CTFunction[G], target: Type[G]): Option[Coercion[G]] = {
    var r: Option[Coercion[G]] = null
    r = anyCoercionRule1(source, target); if (r ne null) return r // (_, _: TNotAValue[_])
    r = anyCoercionRule2(source, target); if (r ne null) return r // (source, target) if source == target
    r = anyCoercionRule4(source, target); if (r ne null) return r // (_, TAny())
    r = anyCoercionRule7(source, target); if (r ne null) return r // (source, TUnique(target, ti))
    r = anyCoercionRule9(source, target); if (r ne null) return r // (t, s: CTStructUnique[G]) if C.stripUniqueType(t) == C.stripUniqueT...
    r = anyCoercionRule11(source, target); if (r ne null) return r // (source, TConst(target))
    r = anyCoercionRule18(source, target); if (r ne null) return r // (_, TAnyValue())
    r = anyCoercionRule107(source, target); if (r ne null) return r // (source, target @ TUnion(ts))
    r = anyCoercionRule112(source, target); if (r ne null) return r // (CTFunction(_, _) | TVoid(), CTFunction(_, _) | TVoid())
    r = anyCoercionRule114(source, target); if (r ne null) return r // (source, target @ CPrimitiveType(specs))
    r = anyCoercionRule116(source, target); if (r ne null) return r // (source, target @ CPPPrimitiveType(specs))
    r = anyCoercionRule122(source, target); if (r ne null) return r // (_, _)
    throw new MatchError((source, target))
  }

  override def anyCoercionFromCTPointer[G](source: CTPointer[G], target: Type[G]): Option[Coercion[G]] = {
    var r: Option[Coercion[G]] = null
    r = anyCoercionRule1(source, target); if (r ne null) return r // (_, _: TNotAValue[_])
    r = anyCoercionRule2(source, target); if (r ne null) return r // (source, target) if source == target
    r = anyCoercionRule4(source, target); if (r ne null) return r // (_, TAny())
    r = anyCoercionRule7(source, target); if (r ne null) return r // (source, TUnique(target, ti))
    r = anyCoercionRule9(source, target); if (r ne null) return r // (t, s: CTStructUnique[G]) if C.stripUniqueType(t) == C.stripUniqueT...
    r = anyCoercionRule11(source, target); if (r ne null) return r // (source, TConst(target))
    r = anyCoercionRule18(source, target); if (r ne null) return r // (_, TAnyValue())
    r = anyCoercionRule40(source, target); if (r ne null) return r // (CTPointer(_), TBool())
    r = anyCoercionRule47(source, target); if (r ne null) return r // (s @ CTPointer(innerLeft), t @ CTPointer(innerRight))
    r = anyCoercionRule48(source, target); if (r ne null) return r // (s @ CTPointer(innerLeft), t @ CTPointer(innerRight))
    r = anyCoercionRule50(source, target); if (r ne null) return r // (s @ CTPointer(innerLeft), t @ TPointer(innerRight, None))
    r = anyCoercionRule107(source, target); if (r ne null) return r // (source, target @ TUnion(ts))
    r = anyCoercionRule114(source, target); if (r ne null) return r // (source, target @ CPrimitiveType(specs))
    r = anyCoercionRule116(source, target); if (r ne null) return r // (source, target @ CPPPrimitiveType(specs))
    r = anyCoercionRule122(source, target); if (r ne null) return r // (_, _)
    throw new MatchError((source, target))
  }

  override def anyCoercionFromCTStructUnique[G](source: CTStructUnique[G], target: Type[G]): Option[Coercion[G]] = {
    var r: Option[Coercion[G]] = null
    r = anyCoercionRule1(source, target); if (r ne null) return r // (_, _: TNotAValue[_])
    r = anyCoercionRule2(source, target); if (r ne null) return r // (source, target) if source == target
    r = anyCoercionRule4(source, target); if (r ne null) return r // (_, TAny())
    r = anyCoercionRule7(source, target); if (r ne null) return r // (source, TUnique(target, ti))
    r = anyCoercionRule8(source, target); if (r ne null) return r // (t: CTStructUnique[G], s) if C.stripUniqueType(t) == C.stripUniqueT...
    r = anyCoercionRule9(source, target); if (r ne null) return r // (t, s: CTStructUnique[G]) if C.stripUniqueType(t) == C.stripUniqueT...
    r = anyCoercionRule11(source, target); if (r ne null) return r // (source, TConst(target))
    r = anyCoercionRule18(source, target); if (r ne null) return r // (_, TAnyValue())
    r = anyCoercionRule107(source, target); if (r ne null) return r // (source, target @ TUnion(ts))
    r = anyCoercionRule114(source, target); if (r ne null) return r // (source, target @ CPrimitiveType(specs))
    r = anyCoercionRule116(source, target); if (r ne null) return r // (source, target @ CPPPrimitiveType(specs))
    r = anyCoercionRule122(source, target); if (r ne null) return r // (_, _)
    throw new MatchError((source, target))
  }

  override def anyCoercionFromCTVector[G](source: CTVector[G], target: Type[G]): Option[Coercion[G]] = {
    var r: Option[Coercion[G]] = null
    r = anyCoercionRule1(source, target); if (r ne null) return r // (_, _: TNotAValue[_])
    r = anyCoercionRule2(source, target); if (r ne null) return r // (source, target) if source == target
    r = anyCoercionRule4(source, target); if (r ne null) return r // (_, TAny())
    r = anyCoercionRule7(source, target); if (r ne null) return r // (source, TUnique(target, ti))
    r = anyCoercionRule9(source, target); if (r ne null) return r // (t, s: CTStructUnique[G]) if C.stripUniqueType(t) == C.stripUniqueT...
    r = anyCoercionRule11(source, target); if (r ne null) return r // (source, TConst(target))
    r = anyCoercionRule18(source, target); if (r ne null) return r // (_, TAnyValue())
    r = anyCoercionRule45(source, target); if (r ne null) return r // (source @ CTVector(_, innerType), TVector(rSize, element)) if eleme...
    r = anyCoercionRule107(source, target); if (r ne null) return r // (source, target @ TUnion(ts))
    r = anyCoercionRule114(source, target); if (r ne null) return r // (source, target @ CPrimitiveType(specs))
    r = anyCoercionRule116(source, target); if (r ne null) return r // (source, target @ CPPPrimitiveType(specs))
    r = anyCoercionRule122(source, target); if (r ne null) return r // (_, _)
    throw new MatchError((source, target))
  }

  override def anyCoercionFromJavaTClass[G](source: JavaTClass[G], target: Type[G]): Option[Coercion[G]] = {
    var r: Option[Coercion[G]] = null
    r = anyCoercionRule1(source, target); if (r ne null) return r // (_, _: TNotAValue[_])
    r = anyCoercionRule2(source, target); if (r ne null) return r // (source, target) if source == target
    r = anyCoercionRule4(source, target); if (r ne null) return r // (_, TAny())
    r = anyCoercionRule7(source, target); if (r ne null) return r // (source, TUnique(target, ti))
    r = anyCoercionRule9(source, target); if (r ne null) return r // (t, s: CTStructUnique[G]) if C.stripUniqueType(t) == C.stripUniqueT...
    r = anyCoercionRule11(source, target); if (r ne null) return r // (source, TConst(target))
    r = anyCoercionRule18(source, target); if (r ne null) return r // (_, TAnyValue())
    r = anyCoercionRule104(source, target); if (r ne null) return r // (source @ JavaTClass(sourceClass, Nil), target @ JavaTClass(targetC...
    r = anyCoercionRule105(source, target); if (r ne null) return r // (source @ JavaTClass(sourceClass, Nil), TAnyClass())
    r = anyCoercionRule107(source, target); if (r ne null) return r // (source, target @ TUnion(ts))
    r = anyCoercionRule114(source, target); if (r ne null) return r // (source, target @ CPrimitiveType(specs))
    r = anyCoercionRule116(source, target); if (r ne null) return r // (source, target @ CPPPrimitiveType(specs))
    r = anyCoercionRule122(source, target); if (r ne null) return r // (_, _)
    throw new MatchError((source, target))
  }

  override def anyCoercionFromLLVMTFloat[G](source: LLVMTFloat[G], target: Type[G]): Option[Coercion[G]] = {
    var r: Option[Coercion[G]] = null
    r = anyCoercionRule1(source, target); if (r ne null) return r // (_, _: TNotAValue[_])
    r = anyCoercionRule2(source, target); if (r ne null) return r // (source, target) if source == target
    r = anyCoercionRule4(source, target); if (r ne null) return r // (_, TAny())
    r = anyCoercionRule7(source, target); if (r ne null) return r // (source, TUnique(target, ti))
    r = anyCoercionRule9(source, target); if (r ne null) return r // (t, s: CTStructUnique[G]) if C.stripUniqueType(t) == C.stripUniqueT...
    r = anyCoercionRule11(source, target); if (r ne null) return r // (source, TConst(target))
    r = anyCoercionRule18(source, target); if (r ne null) return r // (_, TAnyValue())
    r = anyCoercionRule76(source, target); if (r ne null) return r // (source: FloatType[G], TRational())
    r = anyCoercionRule90(source, target); if (r ne null) return r // (l @ LLVMTFloat(_), TFloat(mantissa, exponent)) if l.mantissa == ma...
    r = anyCoercionRule107(source, target); if (r ne null) return r // (source, target @ TUnion(ts))
    r = anyCoercionRule114(source, target); if (r ne null) return r // (source, target @ CPrimitiveType(specs))
    r = anyCoercionRule116(source, target); if (r ne null) return r // (source, target @ CPPPrimitiveType(specs))
    r = anyCoercionRule122(source, target); if (r ne null) return r // (_, _)
    throw new MatchError((source, target))
  }

  override def anyCoercionFromLLVMTInt[G](source: LLVMTInt[G], target: Type[G]): Option[Coercion[G]] = {
    var r: Option[Coercion[G]] = null
    r = anyCoercionRule1(source, target); if (r ne null) return r // (_, _: TNotAValue[_])
    r = anyCoercionRule2(source, target); if (r ne null) return r // (source, target) if source == target
    r = anyCoercionRule4(source, target); if (r ne null) return r // (_, TAny())
    r = anyCoercionRule7(source, target); if (r ne null) return r // (source, TUnique(target, ti))
    r = anyCoercionRule9(source, target); if (r ne null) return r // (t, s: CTStructUnique[G]) if C.stripUniqueType(t) == C.stripUniqueT...
    r = anyCoercionRule11(source, target); if (r ne null) return r // (source, TConst(target))
    r = anyCoercionRule18(source, target); if (r ne null) return r // (_, TAnyValue())
    r = anyCoercionRule87(source, target); if (r ne null) return r // (LLVMTInt(_), TInt())
    r = anyCoercionRule89(source, target); if (r ne null) return r // (LLVMTInt(_), TBool())
    r = anyCoercionRule98(source, target); if (r ne null) return r // (_: IntType[G], TRational())
    r = anyCoercionRule107(source, target); if (r ne null) return r // (source, target @ TUnion(ts))
    r = anyCoercionRule114(source, target); if (r ne null) return r // (source, target @ CPrimitiveType(specs))
    r = anyCoercionRule116(source, target); if (r ne null) return r // (source, target @ CPPPrimitiveType(specs))
    r = anyCoercionRule122(source, target); if (r ne null) return r // (_, _)
    throw new MatchError((source, target))
  }

  override def anyCoercionFromLLVMTPointer[G](source: LLVMTPointer[G], target: Type[G]): Option[Coercion[G]] = {
    var r: Option[Coercion[G]] = null
    r = anyCoercionRule1(source, target); if (r ne null) return r // (_, _: TNotAValue[_])
    r = anyCoercionRule2(source, target); if (r ne null) return r // (source, target) if source == target
    r = anyCoercionRule4(source, target); if (r ne null) return r // (_, TAny())
    r = anyCoercionRule7(source, target); if (r ne null) return r // (source, TUnique(target, ti))
    r = anyCoercionRule9(source, target); if (r ne null) return r // (t, s: CTStructUnique[G]) if C.stripUniqueType(t) == C.stripUniqueT...
    r = anyCoercionRule11(source, target); if (r ne null) return r // (source, TConst(target))
    r = anyCoercionRule18(source, target); if (r ne null) return r // (_, TAnyValue())
    r = anyCoercionRule72(source, target); if (r ne null) return r // (LLVMTPointer(_), LLVMTPointer(_))
    r = anyCoercionRule107(source, target); if (r ne null) return r // (source, target @ TUnion(ts))
    r = anyCoercionRule114(source, target); if (r ne null) return r // (source, target @ CPrimitiveType(specs))
    r = anyCoercionRule116(source, target); if (r ne null) return r // (source, target @ CPPPrimitiveType(specs))
    r = anyCoercionRule122(source, target); if (r ne null) return r // (_, _)
    throw new MatchError((source, target))
  }

  override def anyCoercionFromTBag[G](source: TBag[G], target: Type[G]): Option[Coercion[G]] = {
    var r: Option[Coercion[G]] = null
    r = anyCoercionRule1(source, target); if (r ne null) return r // (_, _: TNotAValue[_])
    r = anyCoercionRule2(source, target); if (r ne null) return r // (source, target) if source == target
    r = anyCoercionRule4(source, target); if (r ne null) return r // (_, TAny())
    r = anyCoercionRule7(source, target); if (r ne null) return r // (source, TUnique(target, ti))
    r = anyCoercionRule9(source, target); if (r ne null) return r // (t, s: CTStructUnique[G]) if C.stripUniqueType(t) == C.stripUniqueT...
    r = anyCoercionRule11(source, target); if (r ne null) return r // (source, TConst(target))
    r = anyCoercionRule18(source, target); if (r ne null) return r // (_, TAnyValue())
    r = anyCoercionRule25(source, target); if (r ne null) return r // (TBag(innerSource), TBag(innerTarget))
    r = anyCoercionRule107(source, target); if (r ne null) return r // (source, target @ TUnion(ts))
    r = anyCoercionRule114(source, target); if (r ne null) return r // (source, target @ CPrimitiveType(specs))
    r = anyCoercionRule116(source, target); if (r ne null) return r // (source, target @ CPPPrimitiveType(specs))
    r = anyCoercionRule122(source, target); if (r ne null) return r // (_, _)
    throw new MatchError((source, target))
  }

  override def anyCoercionFromTBool[G](source: TBool[G], target: Type[G]): Option[Coercion[G]] = {
    var r: Option[Coercion[G]] = null
    r = anyCoercionRule1(source, target); if (r ne null) return r // (_, _: TNotAValue[_])
    r = anyCoercionRule2(source, target); if (r ne null) return r // (source, target) if source == target
    r = anyCoercionRule4(source, target); if (r ne null) return r // (_, TAny())
    r = anyCoercionRule7(source, target); if (r ne null) return r // (source, TUnique(target, ti))
    r = anyCoercionRule9(source, target); if (r ne null) return r // (t, s: CTStructUnique[G]) if C.stripUniqueType(t) == C.stripUniqueT...
    r = anyCoercionRule11(source, target); if (r ne null) return r // (source, TConst(target))
    r = anyCoercionRule16(source, target); if (r ne null) return r // (TBool(), TResource())
    r = anyCoercionRule17(source, target); if (r ne null) return r // (TBool(), TResourceVal())
    r = anyCoercionRule18(source, target); if (r ne null) return r // (_, TAnyValue())
    r = anyCoercionRule85(source, target); if (r ne null) return r // (TBool(), TCInt())
    r = anyCoercionRule107(source, target); if (r ne null) return r // (source, target @ TUnion(ts))
    r = anyCoercionRule114(source, target); if (r ne null) return r // (source, target @ CPrimitiveType(specs))
    r = anyCoercionRule116(source, target); if (r ne null) return r // (source, target @ CPPPrimitiveType(specs))
    r = anyCoercionRule122(source, target); if (r ne null) return r // (_, _)
    throw new MatchError((source, target))
  }

  override def anyCoercionFromTBoundedInt[G](source: TBoundedInt[G], target: Type[G]): Option[Coercion[G]] = {
    var r: Option[Coercion[G]] = null
    r = anyCoercionRule1(source, target); if (r ne null) return r // (_, _: TNotAValue[_])
    r = anyCoercionRule2(source, target); if (r ne null) return r // (source, target) if source == target
    r = anyCoercionRule4(source, target); if (r ne null) return r // (_, TAny())
    r = anyCoercionRule7(source, target); if (r ne null) return r // (source, TUnique(target, ti))
    r = anyCoercionRule9(source, target); if (r ne null) return r // (t, s: CTStructUnique[G]) if C.stripUniqueType(t) == C.stripUniqueT...
    r = anyCoercionRule11(source, target); if (r ne null) return r // (source, TConst(target))
    r = anyCoercionRule18(source, target); if (r ne null) return r // (_, TAnyValue())
    r = anyCoercionRule92(source, target); if (r ne null) return r // (TBoundedInt(gte, lt), TFraction()) if gte >= 1 && lt <= 2
    r = anyCoercionRule93(source, target); if (r ne null) return r // (source @ TBoundedInt(gte, lt), TZFraction()) if gte >= 0 && lt <= 2
    r = anyCoercionRule94(source, target); if (r ne null) return r // (source @ TBoundedInt(_, _), target: TFloat[G])
    r = anyCoercionRule95(source, target); if (r ne null) return r // (source @ TBoundedInt(gte, lt), target @ TBoundedInt(t_gte, t_lt)) ...
    r = anyCoercionRule96(source, target); if (r ne null) return r // (source: TBoundedInt[G], target: TInt[G])
    r = anyCoercionRule97(source, target); if (r ne null) return r // (source: TBoundedInt[G], TRational())
    r = anyCoercionRule98(source, target); if (r ne null) return r // (_: IntType[G], TRational())
    r = anyCoercionRule107(source, target); if (r ne null) return r // (source, target @ TUnion(ts))
    r = anyCoercionRule114(source, target); if (r ne null) return r // (source, target @ CPrimitiveType(specs))
    r = anyCoercionRule116(source, target); if (r ne null) return r // (source, target @ CPPPrimitiveType(specs))
    r = anyCoercionRule122(source, target); if (r ne null) return r // (_, _)
    throw new MatchError((source, target))
  }

  override def anyCoercionFromTByReferenceClass[G](source: TByReferenceClass[G], target: Type[G]): Option[Coercion[G]] = {
    var r: Option[Coercion[G]] = null
    r = anyCoercionRule1(source, target); if (r ne null) return r // (_, _: TNotAValue[_])
    r = anyCoercionRule2(source, target); if (r ne null) return r // (source, target) if source == target
    r = anyCoercionRule4(source, target); if (r ne null) return r // (_, TAny())
    r = anyCoercionRule7(source, target); if (r ne null) return r // (source, TUnique(target, ti))
    r = anyCoercionRule9(source, target); if (r ne null) return r // (t, s: CTStructUnique[G]) if C.stripUniqueType(t) == C.stripUniqueT...
    r = anyCoercionRule11(source, target); if (r ne null) return r // (source, TConst(target))
    r = anyCoercionRule18(source, target); if (r ne null) return r // (_, TAnyValue())
    r = anyCoercionRule99(source, target); if (r ne null) return r // (source: TClass[G], target: TClassUnique[G]) if source.cls == targe...
    r = anyCoercionRule101(source, target); if (r ne null) return r // (source: TClass[G], target: TClass[G]) if source.typeArgs.isEmpty &...
    r = anyCoercionRule102(source, target); if (r ne null) return r // (source: TClass[G], TAnyClass())
    r = anyCoercionRule107(source, target); if (r ne null) return r // (source, target @ TUnion(ts))
    r = anyCoercionRule114(source, target); if (r ne null) return r // (source, target @ CPrimitiveType(specs))
    r = anyCoercionRule116(source, target); if (r ne null) return r // (source, target @ CPPPrimitiveType(specs))
    r = anyCoercionRule122(source, target); if (r ne null) return r // (_, _)
    throw new MatchError((source, target))
  }

  override def anyCoercionFromTByValueClass[G](source: TByValueClass[G], target: Type[G]): Option[Coercion[G]] = {
    var r: Option[Coercion[G]] = null
    r = anyCoercionRule1(source, target); if (r ne null) return r // (_, _: TNotAValue[_])
    r = anyCoercionRule2(source, target); if (r ne null) return r // (source, target) if source == target
    r = anyCoercionRule4(source, target); if (r ne null) return r // (_, TAny())
    r = anyCoercionRule7(source, target); if (r ne null) return r // (source, TUnique(target, ti))
    r = anyCoercionRule9(source, target); if (r ne null) return r // (t, s: CTStructUnique[G]) if C.stripUniqueType(t) == C.stripUniqueT...
    r = anyCoercionRule11(source, target); if (r ne null) return r // (source, TConst(target))
    r = anyCoercionRule18(source, target); if (r ne null) return r // (_, TAnyValue())
    r = anyCoercionRule99(source, target); if (r ne null) return r // (source: TClass[G], target: TClassUnique[G]) if source.cls == targe...
    r = anyCoercionRule101(source, target); if (r ne null) return r // (source: TClass[G], target: TClass[G]) if source.typeArgs.isEmpty &...
    r = anyCoercionRule102(source, target); if (r ne null) return r // (source: TClass[G], TAnyClass())
    r = anyCoercionRule107(source, target); if (r ne null) return r // (source, target @ TUnion(ts))
    r = anyCoercionRule114(source, target); if (r ne null) return r // (source, target @ CPrimitiveType(specs))
    r = anyCoercionRule116(source, target); if (r ne null) return r // (source, target @ CPPPrimitiveType(specs))
    r = anyCoercionRule122(source, target); if (r ne null) return r // (_, _)
    throw new MatchError((source, target))
  }

  override def anyCoercionFromTCFloat[G](source: TCFloat[G], target: Type[G]): Option[Coercion[G]] = {
    var r: Option[Coercion[G]] = null
    r = anyCoercionRule1(source, target); if (r ne null) return r // (_, _: TNotAValue[_])
    r = anyCoercionRule2(source, target); if (r ne null) return r // (source, target) if source == target
    r = anyCoercionRule4(source, target); if (r ne null) return r // (_, TAny())
    r = anyCoercionRule7(source, target); if (r ne null) return r // (source, TUnique(target, ti))
    r = anyCoercionRule9(source, target); if (r ne null) return r // (t, s: CTStructUnique[G]) if C.stripUniqueType(t) == C.stripUniqueT...
    r = anyCoercionRule11(source, target); if (r ne null) return r // (source, TConst(target))
    r = anyCoercionRule18(source, target); if (r ne null) return r // (_, TAnyValue())
    r = anyCoercionRule76(source, target); if (r ne null) return r // (source: FloatType[G], TRational())
    r = anyCoercionRule78(source, target); if (r ne null) return r // (source @ TCFloat(exponentL, mantissaL), target @ TCFloat(exponentR...
    r = anyCoercionRule79(source, target); if (r ne null) return r // (source @ TCFloat(_, _), target @ TCFloat(_, _))
    r = anyCoercionRule80(source, target); if (r ne null) return r // (source @ TCFloat(exponentL, mantissaL), target @ TFloat(exponentR,...
    r = anyCoercionRule81(source, target); if (r ne null) return r // (source @ TCFloat(exponentL, mantissaL), target @ TFloat(exponentR,...
    r = anyCoercionRule82(source, target); if (r ne null) return r // (source @ TCFloat(_, _), target @ TFloat(exponentR, mantissaR))
    r = anyCoercionRule107(source, target); if (r ne null) return r // (source, target @ TUnion(ts))
    r = anyCoercionRule108(source, target); if (r ne null) return r // (source @ TCFloat(_, _), TCInt())
    r = anyCoercionRule110(source, target); if (r ne null) return r // (source @ TCFloat(_, _), TInt())
    r = anyCoercionRule114(source, target); if (r ne null) return r // (source, target @ CPrimitiveType(specs))
    r = anyCoercionRule116(source, target); if (r ne null) return r // (source, target @ CPPPrimitiveType(specs))
    r = anyCoercionRule122(source, target); if (r ne null) return r // (_, _)
    throw new MatchError((source, target))
  }

  override def anyCoercionFromTCInt[G](source: TCInt[G], target: Type[G]): Option[Coercion[G]] = {
    var r: Option[Coercion[G]] = null
    r = anyCoercionRule1(source, target); if (r ne null) return r // (_, _: TNotAValue[_])
    r = anyCoercionRule2(source, target); if (r ne null) return r // (source, target) if source == target
    r = anyCoercionRule4(source, target); if (r ne null) return r // (_, TAny())
    r = anyCoercionRule7(source, target); if (r ne null) return r // (source, TUnique(target, ti))
    r = anyCoercionRule9(source, target); if (r ne null) return r // (t, s: CTStructUnique[G]) if C.stripUniqueType(t) == C.stripUniqueT...
    r = anyCoercionRule11(source, target); if (r ne null) return r // (source, TConst(target))
    r = anyCoercionRule18(source, target); if (r ne null) return r // (_, TAnyValue())
    r = anyCoercionRule83(source, target); if (r ne null) return r // (TCInt(), TInt())
    r = anyCoercionRule84(source, target); if (r ne null) return r // (l @ TCInt(), TBool())
    r = anyCoercionRule98(source, target); if (r ne null) return r // (_: IntType[G], TRational())
    r = anyCoercionRule107(source, target); if (r ne null) return r // (source, target @ TUnion(ts))
    r = anyCoercionRule109(source, target); if (r ne null) return r // (TCInt(), target @ TCFloat(_, _))
    r = anyCoercionRule111(source, target); if (r ne null) return r // (TCInt(), target @ TFloat(exponent, mantissa))
    r = anyCoercionRule114(source, target); if (r ne null) return r // (source, target @ CPrimitiveType(specs))
    r = anyCoercionRule116(source, target); if (r ne null) return r // (source, target @ CPPPrimitiveType(specs))
    r = anyCoercionRule122(source, target); if (r ne null) return r // (_, _)
    throw new MatchError((source, target))
  }

  override def anyCoercionFromTCheckedInt[G](source: TCheckedInt[G], target: Type[G]): Option[Coercion[G]] = {
    var r: Option[Coercion[G]] = null
    r = anyCoercionRule1(source, target); if (r ne null) return r // (_, _: TNotAValue[_])
    r = anyCoercionRule2(source, target); if (r ne null) return r // (source, target) if source == target
    r = anyCoercionRule4(source, target); if (r ne null) return r // (_, TAny())
    r = anyCoercionRule7(source, target); if (r ne null) return r // (source, TUnique(target, ti))
    r = anyCoercionRule9(source, target); if (r ne null) return r // (t, s: CTStructUnique[G]) if C.stripUniqueType(t) == C.stripUniqueT...
    r = anyCoercionRule11(source, target); if (r ne null) return r // (source, TConst(target))
    r = anyCoercionRule18(source, target); if (r ne null) return r // (_, TAnyValue())
    r = anyCoercionRule86(source, target); if (r ne null) return r // (TCheckedInt(_, _), TInt())
    r = anyCoercionRule98(source, target); if (r ne null) return r // (_: IntType[G], TRational())
    r = anyCoercionRule107(source, target); if (r ne null) return r // (source, target @ TUnion(ts))
    r = anyCoercionRule114(source, target); if (r ne null) return r // (source, target @ CPrimitiveType(specs))
    r = anyCoercionRule116(source, target); if (r ne null) return r // (source, target @ CPPPrimitiveType(specs))
    r = anyCoercionRule122(source, target); if (r ne null) return r // (_, _)
    throw new MatchError((source, target))
  }

  override def anyCoercionFromTClassUnique[G](source: TClassUnique[G], target: Type[G]): Option[Coercion[G]] = {
    var r: Option[Coercion[G]] = null
    r = anyCoercionRule1(source, target); if (r ne null) return r // (_, _: TNotAValue[_])
    r = anyCoercionRule2(source, target); if (r ne null) return r // (source, target) if source == target
    r = anyCoercionRule4(source, target); if (r ne null) return r // (_, TAny())
    r = anyCoercionRule7(source, target); if (r ne null) return r // (source, TUnique(target, ti))
    r = anyCoercionRule9(source, target); if (r ne null) return r // (t, s: CTStructUnique[G]) if C.stripUniqueType(t) == C.stripUniqueT...
    r = anyCoercionRule11(source, target); if (r ne null) return r // (source, TConst(target))
    r = anyCoercionRule18(source, target); if (r ne null) return r // (_, TAnyValue())
    r = anyCoercionRule99(source, target); if (r ne null) return r // (source: TClass[G], target: TClassUnique[G]) if source.cls == targe...
    r = anyCoercionRule100(source, target); if (r ne null) return r // (source: TClassUnique[G], target: TClass[G]) if source.cls == targe...
    r = anyCoercionRule101(source, target); if (r ne null) return r // (source: TClass[G], target: TClass[G]) if source.typeArgs.isEmpty &...
    r = anyCoercionRule102(source, target); if (r ne null) return r // (source: TClass[G], TAnyClass())
    r = anyCoercionRule103(source, target); if (r ne null) return r // (source: TClassUnique[G], TAnyClass())
    r = anyCoercionRule107(source, target); if (r ne null) return r // (source, target @ TUnion(ts))
    r = anyCoercionRule114(source, target); if (r ne null) return r // (source, target @ CPrimitiveType(specs))
    r = anyCoercionRule116(source, target); if (r ne null) return r // (source, target @ CPPPrimitiveType(specs))
    r = anyCoercionRule122(source, target); if (r ne null) return r // (_, _)
    throw new MatchError((source, target))
  }

  override def anyCoercionFromTConst[G](source: TConst[G], target: Type[G]): Option[Coercion[G]] = {
    var r: Option[Coercion[G]] = null
    r = anyCoercionRule1(source, target); if (r ne null) return r // (_, _: TNotAValue[_])
    r = anyCoercionRule2(source, target); if (r ne null) return r // (source, target) if source == target
    r = anyCoercionRule4(source, target); if (r ne null) return r // (_, TAny())
    r = anyCoercionRule7(source, target); if (r ne null) return r // (source, TUnique(target, ti))
    r = anyCoercionRule9(source, target); if (r ne null) return r // (t, s: CTStructUnique[G]) if C.stripUniqueType(t) == C.stripUniqueT...
    r = anyCoercionRule10(source, target); if (r ne null) return r // (TConst(source), TConst(target))
    r = anyCoercionRule11(source, target); if (r ne null) return r // (source, TConst(target))
    r = anyCoercionRule12(source, target); if (r ne null) return r // (TConst(source), target)
    r = anyCoercionRule18(source, target); if (r ne null) return r // (_, TAnyValue())
    r = anyCoercionRule107(source, target); if (r ne null) return r // (source, target @ TUnion(ts))
    r = anyCoercionRule114(source, target); if (r ne null) return r // (source, target @ CPrimitiveType(specs))
    r = anyCoercionRule116(source, target); if (r ne null) return r // (source, target @ CPPPrimitiveType(specs))
    r = anyCoercionRule122(source, target); if (r ne null) return r // (_, _)
    throw new MatchError((source, target))
  }

  override def anyCoercionFromTConstPointer[G](source: TConstPointer[G], target: Type[G]): Option[Coercion[G]] = {
    var r: Option[Coercion[G]] = null
    r = anyCoercionRule1(source, target); if (r ne null) return r // (_, _: TNotAValue[_])
    r = anyCoercionRule2(source, target); if (r ne null) return r // (source, target) if source == target
    r = anyCoercionRule4(source, target); if (r ne null) return r // (_, TAny())
    r = anyCoercionRule7(source, target); if (r ne null) return r // (source, TUnique(target, ti))
    r = anyCoercionRule9(source, target); if (r ne null) return r // (t, s: CTStructUnique[G]) if C.stripUniqueType(t) == C.stripUniqueT...
    r = anyCoercionRule11(source, target); if (r ne null) return r // (source, TConst(target))
    r = anyCoercionRule18(source, target); if (r ne null) return r // (_, TAnyValue())
    r = anyCoercionRule41(source, target); if (r ne null) return r // (_: PointerType[G], TBool())
    r = anyCoercionRule60(source, target); if (r ne null) return r // (pt: PointerType[G], CTArray(_, elementR))
    r = anyCoercionRule64(source, target); if (r ne null) return r // (l: PointerType[G], r: PointerArrayType[G]) if l.isConst == r.isCon...
    r = anyCoercionRule65(source, target); if (r ne null) return r // (l: PointerType[G], r: PointerArrayType[G]) if l.isConst == r.isCon...
    r = anyCoercionRule107(source, target); if (r ne null) return r // (source, target @ TUnion(ts))
    r = anyCoercionRule114(source, target); if (r ne null) return r // (source, target @ CPrimitiveType(specs))
    r = anyCoercionRule116(source, target); if (r ne null) return r // (source, target @ CPPPrimitiveType(specs))
    r = anyCoercionRule122(source, target); if (r ne null) return r // (_, _)
    throw new MatchError((source, target))
  }

  override def anyCoercionFromTConstPointerArray[G](source: TConstPointerArray[G], target: Type[G]): Option[Coercion[G]] = {
    var r: Option[Coercion[G]] = null
    r = anyCoercionRule1(source, target); if (r ne null) return r // (_, _: TNotAValue[_])
    r = anyCoercionRule2(source, target); if (r ne null) return r // (source, target) if source == target
    r = anyCoercionRule4(source, target); if (r ne null) return r // (_, TAny())
    r = anyCoercionRule7(source, target); if (r ne null) return r // (source, TUnique(target, ti))
    r = anyCoercionRule9(source, target); if (r ne null) return r // (t, s: CTStructUnique[G]) if C.stripUniqueType(t) == C.stripUniqueT...
    r = anyCoercionRule11(source, target); if (r ne null) return r // (source, TConst(target))
    r = anyCoercionRule18(source, target); if (r ne null) return r // (_, TAnyValue())
    r = anyCoercionRule42(source, target); if (r ne null) return r // (_: PointerArrayType[G], TBool())
    r = anyCoercionRule57(source, target); if (r ne null) return r // (l: PointerArrayType[G], r: PointerArrayType[G]) if (l.isNonNull &&...
    r = anyCoercionRule58(source, target); if (r ne null) return r // (l: PointerArrayType[G], r: PointerArrayType[G]) if (l.isNonNull &&...
    r = anyCoercionRule66(source, target); if (r ne null) return r // (TConstPointerArray(elementL, dimensions), TConstPointer(elementR))
    r = anyCoercionRule107(source, target); if (r ne null) return r // (source, target @ TUnion(ts))
    r = anyCoercionRule114(source, target); if (r ne null) return r // (source, target @ CPrimitiveType(specs))
    r = anyCoercionRule116(source, target); if (r ne null) return r // (source, target @ CPPPrimitiveType(specs))
    r = anyCoercionRule122(source, target); if (r ne null) return r // (_, _)
    throw new MatchError((source, target))
  }

  override def anyCoercionFromTEither[G](source: TEither[G], target: Type[G]): Option[Coercion[G]] = {
    var r: Option[Coercion[G]] = null
    r = anyCoercionRule1(source, target); if (r ne null) return r // (_, _: TNotAValue[_])
    r = anyCoercionRule2(source, target); if (r ne null) return r // (source, target) if source == target
    r = anyCoercionRule4(source, target); if (r ne null) return r // (_, TAny())
    r = anyCoercionRule7(source, target); if (r ne null) return r // (source, TUnique(target, ti))
    r = anyCoercionRule9(source, target); if (r ne null) return r // (t, s: CTStructUnique[G]) if C.stripUniqueType(t) == C.stripUniqueT...
    r = anyCoercionRule11(source, target); if (r ne null) return r // (source, TConst(target))
    r = anyCoercionRule18(source, target); if (r ne null) return r // (_, TAnyValue())
    r = anyCoercionRule21(source, target); if (r ne null) return r // (source @ TEither(leftSource, rightSource), target @ TEither(leftTa...
    r = anyCoercionRule107(source, target); if (r ne null) return r // (source, target @ TUnion(ts))
    r = anyCoercionRule114(source, target); if (r ne null) return r // (source, target @ CPrimitiveType(specs))
    r = anyCoercionRule116(source, target); if (r ne null) return r // (source, target @ CPPPrimitiveType(specs))
    r = anyCoercionRule122(source, target); if (r ne null) return r // (_, _)
    throw new MatchError((source, target))
  }

  override def anyCoercionFromTFloat[G](source: TFloat[G], target: Type[G]): Option[Coercion[G]] = {
    var r: Option[Coercion[G]] = null
    r = anyCoercionRule1(source, target); if (r ne null) return r // (_, _: TNotAValue[_])
    r = anyCoercionRule2(source, target); if (r ne null) return r // (source, target) if source == target
    r = anyCoercionRule4(source, target); if (r ne null) return r // (_, TAny())
    r = anyCoercionRule7(source, target); if (r ne null) return r // (source, TUnique(target, ti))
    r = anyCoercionRule9(source, target); if (r ne null) return r // (t, s: CTStructUnique[G]) if C.stripUniqueType(t) == C.stripUniqueT...
    r = anyCoercionRule11(source, target); if (r ne null) return r // (source, TConst(target))
    r = anyCoercionRule18(source, target); if (r ne null) return r // (_, TAnyValue())
    r = anyCoercionRule76(source, target); if (r ne null) return r // (source: FloatType[G], TRational())
    r = anyCoercionRule77(source, target); if (r ne null) return r // (source @ TFloat(exponentL, mantissaL), target @ TFloat(exponentR, ...
    r = anyCoercionRule91(source, target); if (r ne null) return r // (TFloat(mantissa, exponent), r @ LLVMTFloat(_)) if r.mantissa == ma...
    r = anyCoercionRule107(source, target); if (r ne null) return r // (source, target @ TUnion(ts))
    r = anyCoercionRule114(source, target); if (r ne null) return r // (source, target @ CPrimitiveType(specs))
    r = anyCoercionRule116(source, target); if (r ne null) return r // (source, target @ CPPPrimitiveType(specs))
    r = anyCoercionRule122(source, target); if (r ne null) return r // (_, _)
    throw new MatchError((source, target))
  }

  override def anyCoercionFromTFraction[G](source: TFraction[G], target: Type[G]): Option[Coercion[G]] = {
    var r: Option[Coercion[G]] = null
    r = anyCoercionRule1(source, target); if (r ne null) return r // (_, _: TNotAValue[_])
    r = anyCoercionRule2(source, target); if (r ne null) return r // (source, target) if source == target
    r = anyCoercionRule4(source, target); if (r ne null) return r // (_, TAny())
    r = anyCoercionRule7(source, target); if (r ne null) return r // (source, TUnique(target, ti))
    r = anyCoercionRule9(source, target); if (r ne null) return r // (t, s: CTStructUnique[G]) if C.stripUniqueType(t) == C.stripUniqueT...
    r = anyCoercionRule11(source, target); if (r ne null) return r // (source, TConst(target))
    r = anyCoercionRule18(source, target); if (r ne null) return r // (_, TAnyValue())
    r = anyCoercionRule73(source, target); if (r ne null) return r // (TFraction(), TZFraction())
    r = anyCoercionRule74(source, target); if (r ne null) return r // (TFraction(), TRational())
    r = anyCoercionRule107(source, target); if (r ne null) return r // (source, target @ TUnion(ts))
    r = anyCoercionRule114(source, target); if (r ne null) return r // (source, target @ CPrimitiveType(specs))
    r = anyCoercionRule116(source, target); if (r ne null) return r // (source, target @ CPPPrimitiveType(specs))
    r = anyCoercionRule122(source, target); if (r ne null) return r // (_, _)
    throw new MatchError((source, target))
  }

  override def anyCoercionFromTInt[G](source: TInt[G], target: Type[G]): Option[Coercion[G]] = {
    var r: Option[Coercion[G]] = null
    r = anyCoercionRule1(source, target); if (r ne null) return r // (_, _: TNotAValue[_])
    r = anyCoercionRule2(source, target); if (r ne null) return r // (source, target) if source == target
    r = anyCoercionRule4(source, target); if (r ne null) return r // (_, TAny())
    r = anyCoercionRule7(source, target); if (r ne null) return r // (source, TUnique(target, ti))
    r = anyCoercionRule9(source, target); if (r ne null) return r // (t, s: CTStructUnique[G]) if C.stripUniqueType(t) == C.stripUniqueT...
    r = anyCoercionRule11(source, target); if (r ne null) return r // (source, TConst(target))
    r = anyCoercionRule18(source, target); if (r ne null) return r // (_, TAnyValue())
    r = anyCoercionRule88(source, target); if (r ne null) return r // (TInt(), LLVMTInt(_))
    r = anyCoercionRule98(source, target); if (r ne null) return r // (_: IntType[G], TRational())
    r = anyCoercionRule107(source, target); if (r ne null) return r // (source, target @ TUnion(ts))
    r = anyCoercionRule114(source, target); if (r ne null) return r // (source, target @ CPrimitiveType(specs))
    r = anyCoercionRule116(source, target); if (r ne null) return r // (source, target @ CPPPrimitiveType(specs))
    r = anyCoercionRule122(source, target); if (r ne null) return r // (_, _)
    throw new MatchError((source, target))
  }

  override def anyCoercionFromTMap[G](source: TMap[G], target: Type[G]): Option[Coercion[G]] = {
    var r: Option[Coercion[G]] = null
    r = anyCoercionRule1(source, target); if (r ne null) return r // (_, _: TNotAValue[_])
    r = anyCoercionRule2(source, target); if (r ne null) return r // (source, target) if source == target
    r = anyCoercionRule4(source, target); if (r ne null) return r // (_, TAny())
    r = anyCoercionRule7(source, target); if (r ne null) return r // (source, TUnique(target, ti))
    r = anyCoercionRule9(source, target); if (r ne null) return r // (t, s: CTStructUnique[G]) if C.stripUniqueType(t) == C.stripUniqueT...
    r = anyCoercionRule11(source, target); if (r ne null) return r // (source, TConst(target))
    r = anyCoercionRule18(source, target); if (r ne null) return r // (_, TAnyValue())
    r = anyCoercionRule27(source, target); if (r ne null) return r // (TMap(sourceKey, innerSource), TMap(targetKey, innerTarget)) if sou...
    r = anyCoercionRule107(source, target); if (r ne null) return r // (source, target @ TUnion(ts))
    r = anyCoercionRule114(source, target); if (r ne null) return r // (source, target @ CPrimitiveType(specs))
    r = anyCoercionRule116(source, target); if (r ne null) return r // (source, target @ CPPPrimitiveType(specs))
    r = anyCoercionRule122(source, target); if (r ne null) return r // (_, _)
    throw new MatchError((source, target))
  }

  override def anyCoercionFromTMatrix[G](source: TMatrix[G], target: Type[G]): Option[Coercion[G]] = {
    var r: Option[Coercion[G]] = null
    r = anyCoercionRule1(source, target); if (r ne null) return r // (_, _: TNotAValue[_])
    r = anyCoercionRule2(source, target); if (r ne null) return r // (source, target) if source == target
    r = anyCoercionRule4(source, target); if (r ne null) return r // (_, TAny())
    r = anyCoercionRule7(source, target); if (r ne null) return r // (source, TUnique(target, ti))
    r = anyCoercionRule9(source, target); if (r ne null) return r // (t, s: CTStructUnique[G]) if C.stripUniqueType(t) == C.stripUniqueT...
    r = anyCoercionRule11(source, target); if (r ne null) return r // (source, TConst(target))
    r = anyCoercionRule18(source, target); if (r ne null) return r // (_, TAnyValue())
    r = anyCoercionRule26(source, target); if (r ne null) return r // (TMatrix(innerSource), TMatrix(innerTarget))
    r = anyCoercionRule107(source, target); if (r ne null) return r // (source, target @ TUnion(ts))
    r = anyCoercionRule114(source, target); if (r ne null) return r // (source, target @ CPrimitiveType(specs))
    r = anyCoercionRule116(source, target); if (r ne null) return r // (source, target @ CPPPrimitiveType(specs))
    r = anyCoercionRule122(source, target); if (r ne null) return r // (_, _)
    throw new MatchError((source, target))
  }

  override def anyCoercionFromTNonNullConstPointer[G](source: TNonNullConstPointer[G], target: Type[G]): Option[Coercion[G]] = {
    var r: Option[Coercion[G]] = null
    r = anyCoercionRule1(source, target); if (r ne null) return r // (_, _: TNotAValue[_])
    r = anyCoercionRule2(source, target); if (r ne null) return r // (source, target) if source == target
    r = anyCoercionRule4(source, target); if (r ne null) return r // (_, TAny())
    r = anyCoercionRule7(source, target); if (r ne null) return r // (source, TUnique(target, ti))
    r = anyCoercionRule9(source, target); if (r ne null) return r // (t, s: CTStructUnique[G]) if C.stripUniqueType(t) == C.stripUniqueT...
    r = anyCoercionRule11(source, target); if (r ne null) return r // (source, TConst(target))
    r = anyCoercionRule18(source, target); if (r ne null) return r // (_, TAnyValue())
    r = anyCoercionRule41(source, target); if (r ne null) return r // (_: PointerType[G], TBool())
    r = anyCoercionRule53(source, target); if (r ne null) return r // (TNonNullConstPointer(innerType), TConstPointer(element)) if innerT...
    r = anyCoercionRule60(source, target); if (r ne null) return r // (pt: PointerType[G], CTArray(_, elementR))
    r = anyCoercionRule64(source, target); if (r ne null) return r // (l: PointerType[G], r: PointerArrayType[G]) if l.isConst == r.isCon...
    r = anyCoercionRule65(source, target); if (r ne null) return r // (l: PointerType[G], r: PointerArrayType[G]) if l.isConst == r.isCon...
    r = anyCoercionRule107(source, target); if (r ne null) return r // (source, target @ TUnion(ts))
    r = anyCoercionRule114(source, target); if (r ne null) return r // (source, target @ CPrimitiveType(specs))
    r = anyCoercionRule116(source, target); if (r ne null) return r // (source, target @ CPPPrimitiveType(specs))
    r = anyCoercionRule122(source, target); if (r ne null) return r // (_, _)
    throw new MatchError((source, target))
  }

  override def anyCoercionFromTNonNullConstPointerArray[G](source: TNonNullConstPointerArray[G], target: Type[G]): Option[Coercion[G]] = {
    var r: Option[Coercion[G]] = null
    r = anyCoercionRule1(source, target); if (r ne null) return r // (_, _: TNotAValue[_])
    r = anyCoercionRule2(source, target); if (r ne null) return r // (source, target) if source == target
    r = anyCoercionRule4(source, target); if (r ne null) return r // (_, TAny())
    r = anyCoercionRule7(source, target); if (r ne null) return r // (source, TUnique(target, ti))
    r = anyCoercionRule9(source, target); if (r ne null) return r // (t, s: CTStructUnique[G]) if C.stripUniqueType(t) == C.stripUniqueT...
    r = anyCoercionRule11(source, target); if (r ne null) return r // (source, TConst(target))
    r = anyCoercionRule18(source, target); if (r ne null) return r // (_, TAnyValue())
    r = anyCoercionRule42(source, target); if (r ne null) return r // (_: PointerArrayType[G], TBool())
    r = anyCoercionRule57(source, target); if (r ne null) return r // (l: PointerArrayType[G], r: PointerArrayType[G]) if (l.isNonNull &&...
    r = anyCoercionRule58(source, target); if (r ne null) return r // (l: PointerArrayType[G], r: PointerArrayType[G]) if (l.isNonNull &&...
    r = anyCoercionRule67(source, target); if (r ne null) return r // (TNonNullConstPointerArray(elementL, dimensions), TConstPointer(ele...
    r = anyCoercionRule107(source, target); if (r ne null) return r // (source, target @ TUnion(ts))
    r = anyCoercionRule114(source, target); if (r ne null) return r // (source, target @ CPrimitiveType(specs))
    r = anyCoercionRule116(source, target); if (r ne null) return r // (source, target @ CPPPrimitiveType(specs))
    r = anyCoercionRule122(source, target); if (r ne null) return r // (_, _)
    throw new MatchError((source, target))
  }

  override def anyCoercionFromTNonNullPointer[G](source: TNonNullPointer[G], target: Type[G]): Option[Coercion[G]] = {
    var r: Option[Coercion[G]] = null
    r = anyCoercionRule1(source, target); if (r ne null) return r // (_, _: TNotAValue[_])
    r = anyCoercionRule2(source, target); if (r ne null) return r // (source, target) if source == target
    r = anyCoercionRule4(source, target); if (r ne null) return r // (_, TAny())
    r = anyCoercionRule7(source, target); if (r ne null) return r // (source, TUnique(target, ti))
    r = anyCoercionRule9(source, target); if (r ne null) return r // (t, s: CTStructUnique[G]) if C.stripUniqueType(t) == C.stripUniqueT...
    r = anyCoercionRule11(source, target); if (r ne null) return r // (source, TConst(target))
    r = anyCoercionRule18(source, target); if (r ne null) return r // (_, TAnyValue())
    r = anyCoercionRule41(source, target); if (r ne null) return r // (_: PointerType[G], TBool())
    r = anyCoercionRule52(source, target); if (r ne null) return r // (TNonNullPointer(innerType, uniqueL), TPointer(element, uniqueR)) i...
    r = anyCoercionRule54(source, target); if (r ne null) return r // (TNonNullPointer(a, uniqueL), TNonNullPointer(b, uniqueR)) if uniqu...
    r = anyCoercionRule55(source, target); if (r ne null) return r // (TNonNullPointer(_, _), TNonNullPointer(TVoid(), _))
    r = anyCoercionRule56(source, target); if (r ne null) return r // (TNonNullPointer(TVoid(), _), TNonNullPointer(_, _))
    r = anyCoercionRule60(source, target); if (r ne null) return r // (pt: PointerType[G], CTArray(_, elementR))
    r = anyCoercionRule64(source, target); if (r ne null) return r // (l: PointerType[G], r: PointerArrayType[G]) if l.isConst == r.isCon...
    r = anyCoercionRule65(source, target); if (r ne null) return r // (l: PointerType[G], r: PointerArrayType[G]) if l.isConst == r.isCon...
    r = anyCoercionRule68(source, target); if (r ne null) return r // (s @ TNonNullPointer(a, Some(uniqueA)), t @ TPointer(TUnique(b, uni...
    r = anyCoercionRule69(source, target); if (r ne null) return r // (s @ TNonNullPointer(a, Some(uniqueA)), t @ CTPointer(TUnique(b, un...
    r = anyCoercionRule107(source, target); if (r ne null) return r // (source, target @ TUnion(ts))
    r = anyCoercionRule114(source, target); if (r ne null) return r // (source, target @ CPrimitiveType(specs))
    r = anyCoercionRule116(source, target); if (r ne null) return r // (source, target @ CPPPrimitiveType(specs))
    r = anyCoercionRule122(source, target); if (r ne null) return r // (_, _)
    throw new MatchError((source, target))
  }

  override def anyCoercionFromTNonNullPointerArray[G](source: TNonNullPointerArray[G], target: Type[G]): Option[Coercion[G]] = {
    var r: Option[Coercion[G]] = null
    r = anyCoercionRule1(source, target); if (r ne null) return r // (_, _: TNotAValue[_])
    r = anyCoercionRule2(source, target); if (r ne null) return r // (source, target) if source == target
    r = anyCoercionRule4(source, target); if (r ne null) return r // (_, TAny())
    r = anyCoercionRule7(source, target); if (r ne null) return r // (source, TUnique(target, ti))
    r = anyCoercionRule9(source, target); if (r ne null) return r // (t, s: CTStructUnique[G]) if C.stripUniqueType(t) == C.stripUniqueT...
    r = anyCoercionRule11(source, target); if (r ne null) return r // (source, TConst(target))
    r = anyCoercionRule18(source, target); if (r ne null) return r // (_, TAnyValue())
    r = anyCoercionRule42(source, target); if (r ne null) return r // (_: PointerArrayType[G], TBool())
    r = anyCoercionRule57(source, target); if (r ne null) return r // (l: PointerArrayType[G], r: PointerArrayType[G]) if (l.isNonNull &&...
    r = anyCoercionRule58(source, target); if (r ne null) return r // (l: PointerArrayType[G], r: PointerArrayType[G]) if (l.isNonNull &&...
    r = anyCoercionRule62(source, target); if (r ne null) return r // (TNonNullPointerArray(elementL, dimensions, uniqueL), TPointer(elem...
    r = anyCoercionRule107(source, target); if (r ne null) return r // (source, target @ TUnion(ts))
    r = anyCoercionRule114(source, target); if (r ne null) return r // (source, target @ CPrimitiveType(specs))
    r = anyCoercionRule116(source, target); if (r ne null) return r // (source, target @ CPPPrimitiveType(specs))
    r = anyCoercionRule122(source, target); if (r ne null) return r // (_, _)
    throw new MatchError((source, target))
  }

  override def anyCoercionFromTNotAValue[G](source: TNotAValue[G], target: Type[G]): Option[Coercion[G]] = {
    var r: Option[Coercion[G]] = null
    r = anyCoercionRule0(source, target); if (r ne null) return r // (_: TNotAValue[_], _)
    r = anyCoercionRule1(source, target); if (r ne null) return r // (_, _: TNotAValue[_])
    r = anyCoercionRule2(source, target); if (r ne null) return r // (source, target) if source == target
    r = anyCoercionRule4(source, target); if (r ne null) return r // (_, TAny())
    r = anyCoercionRule7(source, target); if (r ne null) return r // (source, TUnique(target, ti))
    r = anyCoercionRule9(source, target); if (r ne null) return r // (t, s: CTStructUnique[G]) if C.stripUniqueType(t) == C.stripUniqueT...
    r = anyCoercionRule11(source, target); if (r ne null) return r // (source, TConst(target))
    r = anyCoercionRule18(source, target); if (r ne null) return r // (_, TAnyValue())
    r = anyCoercionRule107(source, target); if (r ne null) return r // (source, target @ TUnion(ts))
    r = anyCoercionRule114(source, target); if (r ne null) return r // (source, target @ CPrimitiveType(specs))
    r = anyCoercionRule116(source, target); if (r ne null) return r // (source, target @ CPPPrimitiveType(specs))
    r = anyCoercionRule122(source, target); if (r ne null) return r // (_, _)
    throw new MatchError((source, target))
  }

  override def anyCoercionFromTNothing[G](source: TNothing[G], target: Type[G]): Option[Coercion[G]] = {
    var r: Option[Coercion[G]] = null
    r = anyCoercionRule1(source, target); if (r ne null) return r // (_, _: TNotAValue[_])
    r = anyCoercionRule2(source, target); if (r ne null) return r // (source, target) if source == target
    r = anyCoercionRule3(source, target); if (r ne null) return r // (TNothing(), _)
    r = anyCoercionRule4(source, target); if (r ne null) return r // (_, TAny())
    r = anyCoercionRule7(source, target); if (r ne null) return r // (source, TUnique(target, ti))
    r = anyCoercionRule9(source, target); if (r ne null) return r // (t, s: CTStructUnique[G]) if C.stripUniqueType(t) == C.stripUniqueT...
    r = anyCoercionRule11(source, target); if (r ne null) return r // (source, TConst(target))
    r = anyCoercionRule18(source, target); if (r ne null) return r // (_, TAnyValue())
    r = anyCoercionRule107(source, target); if (r ne null) return r // (source, target @ TUnion(ts))
    r = anyCoercionRule114(source, target); if (r ne null) return r // (source, target @ CPrimitiveType(specs))
    r = anyCoercionRule116(source, target); if (r ne null) return r // (source, target @ CPPPrimitiveType(specs))
    r = anyCoercionRule122(source, target); if (r ne null) return r // (_, _)
    throw new MatchError((source, target))
  }

  override def anyCoercionFromTNull[G](source: TNull[G], target: Type[G]): Option[Coercion[G]] = {
    var r: Option[Coercion[G]] = null
    r = anyCoercionRule1(source, target); if (r ne null) return r // (_, _: TNotAValue[_])
    r = anyCoercionRule2(source, target); if (r ne null) return r // (source, target) if source == target
    r = anyCoercionRule4(source, target); if (r ne null) return r // (_, TAny())
    r = anyCoercionRule7(source, target); if (r ne null) return r // (source, TUnique(target, ti))
    r = anyCoercionRule9(source, target); if (r ne null) return r // (t, s: CTStructUnique[G]) if C.stripUniqueType(t) == C.stripUniqueT...
    r = anyCoercionRule11(source, target); if (r ne null) return r // (source, TConst(target))
    r = anyCoercionRule18(source, target); if (r ne null) return r // (_, TAnyValue())
    r = anyCoercionRule29(source, target); if (r ne null) return r // (TNull(), TRef())
    r = anyCoercionRule30(source, target); if (r ne null) return r // (TNull(), TArray(target))
    r = anyCoercionRule31(source, target); if (r ne null) return r // (TNull(), TByReferenceClass(target, typeArgs))
    r = anyCoercionRule32(source, target); if (r ne null) return r // (TNull(), target @ TClassUnique(_, _))
    r = anyCoercionRule33(source, target); if (r ne null) return r // (TNull(), JavaTClass(target, _))
    r = anyCoercionRule34(source, target); if (r ne null) return r // (TNull(), TAnyClass())
    r = anyCoercionRule35(source, target); if (r ne null) return r // (TNull(), target: PointerType[G]) if !target.isNonNull
    r = anyCoercionRule36(source, target); if (r ne null) return r // (TNull(), target: CPointerType[G])
    r = anyCoercionRule37(source, target); if (r ne null) return r // (TNull(), target: PointerArrayType[G]) if !target.isNonNull
    r = anyCoercionRule38(source, target); if (r ne null) return r // (TNull(), TEnum(target))
    r = anyCoercionRule39(source, target); if (r ne null) return r // (TNull(), LLVMTPointer(target))
    r = anyCoercionRule107(source, target); if (r ne null) return r // (source, target @ TUnion(ts))
    r = anyCoercionRule114(source, target); if (r ne null) return r // (source, target @ CPrimitiveType(specs))
    r = anyCoercionRule116(source, target); if (r ne null) return r // (source, target @ CPPPrimitiveType(specs))
    r = anyCoercionRule122(source, target); if (r ne null) return r // (_, _)
    throw new MatchError((source, target))
  }

  override def anyCoercionFromTOpenCLVector[G](source: TOpenCLVector[G], target: Type[G]): Option[Coercion[G]] = {
    var r: Option[Coercion[G]] = null
    r = anyCoercionRule1(source, target); if (r ne null) return r // (_, _: TNotAValue[_])
    r = anyCoercionRule2(source, target); if (r ne null) return r // (source, target) if source == target
    r = anyCoercionRule4(source, target); if (r ne null) return r // (_, TAny())
    r = anyCoercionRule7(source, target); if (r ne null) return r // (source, TUnique(target, ti))
    r = anyCoercionRule9(source, target); if (r ne null) return r // (t, s: CTStructUnique[G]) if C.stripUniqueType(t) == C.stripUniqueT...
    r = anyCoercionRule11(source, target); if (r ne null) return r // (source, TConst(target))
    r = anyCoercionRule18(source, target); if (r ne null) return r // (_, TAnyValue())
    r = anyCoercionRule46(source, target); if (r ne null) return r // (source @ TOpenCLVector(lSize, innerType), TVector(rSize, element))...
    r = anyCoercionRule107(source, target); if (r ne null) return r // (source, target @ TUnion(ts))
    r = anyCoercionRule114(source, target); if (r ne null) return r // (source, target @ CPrimitiveType(specs))
    r = anyCoercionRule116(source, target); if (r ne null) return r // (source, target @ CPPPrimitiveType(specs))
    r = anyCoercionRule122(source, target); if (r ne null) return r // (_, _)
    throw new MatchError((source, target))
  }

  override def anyCoercionFromTOption[G](source: TOption[G], target: Type[G]): Option[Coercion[G]] = {
    var r: Option[Coercion[G]] = null
    r = anyCoercionRule1(source, target); if (r ne null) return r // (_, _: TNotAValue[_])
    r = anyCoercionRule2(source, target); if (r ne null) return r // (source, target) if source == target
    r = anyCoercionRule4(source, target); if (r ne null) return r // (_, TAny())
    r = anyCoercionRule7(source, target); if (r ne null) return r // (source, TUnique(target, ti))
    r = anyCoercionRule9(source, target); if (r ne null) return r // (t, s: CTStructUnique[G]) if C.stripUniqueType(t) == C.stripUniqueT...
    r = anyCoercionRule11(source, target); if (r ne null) return r // (source, TConst(target))
    r = anyCoercionRule18(source, target); if (r ne null) return r // (_, TAnyValue())
    r = anyCoercionRule19(source, target); if (r ne null) return r // (source @ TOption(innerSource), target @ TOption(innerTarget))
    r = anyCoercionRule107(source, target); if (r ne null) return r // (source, target @ TUnion(ts))
    r = anyCoercionRule114(source, target); if (r ne null) return r // (source, target @ CPrimitiveType(specs))
    r = anyCoercionRule116(source, target); if (r ne null) return r // (source, target @ CPPPrimitiveType(specs))
    r = anyCoercionRule122(source, target); if (r ne null) return r // (_, _)
    throw new MatchError((source, target))
  }

  override def anyCoercionFromTPointer[G](source: TPointer[G], target: Type[G]): Option[Coercion[G]] = {
    var r: Option[Coercion[G]] = null
    r = anyCoercionRule1(source, target); if (r ne null) return r // (_, _: TNotAValue[_])
    r = anyCoercionRule2(source, target); if (r ne null) return r // (source, target) if source == target
    r = anyCoercionRule4(source, target); if (r ne null) return r // (_, TAny())
    r = anyCoercionRule7(source, target); if (r ne null) return r // (source, TUnique(target, ti))
    r = anyCoercionRule9(source, target); if (r ne null) return r // (t, s: CTStructUnique[G]) if C.stripUniqueType(t) == C.stripUniqueT...
    r = anyCoercionRule11(source, target); if (r ne null) return r // (source, TConst(target))
    r = anyCoercionRule18(source, target); if (r ne null) return r // (_, TAnyValue())
    r = anyCoercionRule41(source, target); if (r ne null) return r // (_: PointerType[G], TBool())
    r = anyCoercionRule49(source, target); if (r ne null) return r // (s @ TPointer(innerLeft, uniqueL), t @ TPointer(innerRight, uniqueR...
    r = anyCoercionRule51(source, target); if (r ne null) return r // (s @ TPointer(innerLeft, None), t @ CTPointer(innerRight))
    r = anyCoercionRule60(source, target); if (r ne null) return r // (pt: PointerType[G], CTArray(_, elementR))
    r = anyCoercionRule63(source, target); if (r ne null) return r // (TPointer(elementL, uniqueL), TPointerArray(elementR, dimensions, u...
    r = anyCoercionRule64(source, target); if (r ne null) return r // (l: PointerType[G], r: PointerArrayType[G]) if l.isConst == r.isCon...
    r = anyCoercionRule65(source, target); if (r ne null) return r // (l: PointerType[G], r: PointerArrayType[G]) if l.isConst == r.isCon...
    r = anyCoercionRule107(source, target); if (r ne null) return r // (source, target @ TUnion(ts))
    r = anyCoercionRule114(source, target); if (r ne null) return r // (source, target @ CPrimitiveType(specs))
    r = anyCoercionRule116(source, target); if (r ne null) return r // (source, target @ CPPPrimitiveType(specs))
    r = anyCoercionRule117(source, target); if (r ne null) return r // (TPointer(TAny(), uniqueL), TPointer(any, uniqueR)) if uniqueL == u...
    r = anyCoercionRule118(source, target); if (r ne null) return r // (TPointer(any, uniqueL), TPointer(TAny(), uniqueR)) if uniqueL == u...
    r = anyCoercionRule122(source, target); if (r ne null) return r // (_, _)
    throw new MatchError((source, target))
  }

  override def anyCoercionFromTPointerArray[G](source: TPointerArray[G], target: Type[G]): Option[Coercion[G]] = {
    var r: Option[Coercion[G]] = null
    r = anyCoercionRule1(source, target); if (r ne null) return r // (_, _: TNotAValue[_])
    r = anyCoercionRule2(source, target); if (r ne null) return r // (source, target) if source == target
    r = anyCoercionRule4(source, target); if (r ne null) return r // (_, TAny())
    r = anyCoercionRule7(source, target); if (r ne null) return r // (source, TUnique(target, ti))
    r = anyCoercionRule9(source, target); if (r ne null) return r // (t, s: CTStructUnique[G]) if C.stripUniqueType(t) == C.stripUniqueT...
    r = anyCoercionRule11(source, target); if (r ne null) return r // (source, TConst(target))
    r = anyCoercionRule18(source, target); if (r ne null) return r // (_, TAnyValue())
    r = anyCoercionRule42(source, target); if (r ne null) return r // (_: PointerArrayType[G], TBool())
    r = anyCoercionRule57(source, target); if (r ne null) return r // (l: PointerArrayType[G], r: PointerArrayType[G]) if (l.isNonNull &&...
    r = anyCoercionRule58(source, target); if (r ne null) return r // (l: PointerArrayType[G], r: PointerArrayType[G]) if (l.isNonNull &&...
    r = anyCoercionRule61(source, target); if (r ne null) return r // (TPointerArray(elementL, dimensions, uniqueL), TPointer(elementR, u...
    r = anyCoercionRule107(source, target); if (r ne null) return r // (source, target @ TUnion(ts))
    r = anyCoercionRule114(source, target); if (r ne null) return r // (source, target @ CPrimitiveType(specs))
    r = anyCoercionRule116(source, target); if (r ne null) return r // (source, target @ CPPPrimitiveType(specs))
    r = anyCoercionRule122(source, target); if (r ne null) return r // (_, _)
    throw new MatchError((source, target))
  }

  override def anyCoercionFromTRational[G](source: TRational[G], target: Type[G]): Option[Coercion[G]] = {
    var r: Option[Coercion[G]] = null
    r = anyCoercionRule1(source, target); if (r ne null) return r // (_, _: TNotAValue[_])
    r = anyCoercionRule2(source, target); if (r ne null) return r // (source, target) if source == target
    r = anyCoercionRule4(source, target); if (r ne null) return r // (_, TAny())
    r = anyCoercionRule7(source, target); if (r ne null) return r // (source, TUnique(target, ti))
    r = anyCoercionRule9(source, target); if (r ne null) return r // (t, s: CTStructUnique[G]) if C.stripUniqueType(t) == C.stripUniqueT...
    r = anyCoercionRule11(source, target); if (r ne null) return r // (source, TConst(target))
    r = anyCoercionRule18(source, target); if (r ne null) return r // (_, TAnyValue())
    r = anyCoercionRule107(source, target); if (r ne null) return r // (source, target @ TUnion(ts))
    r = anyCoercionRule114(source, target); if (r ne null) return r // (source, target @ CPrimitiveType(specs))
    r = anyCoercionRule116(source, target); if (r ne null) return r // (source, target @ CPPPrimitiveType(specs))
    r = anyCoercionRule119(source, target); if (r ne null) return r // e (TRational(), TZFraction())
    r = anyCoercionRule120(source, target); if (r ne null) return r // (TRational(), TFraction())
    r = anyCoercionRule122(source, target); if (r ne null) return r // (_, _)
    throw new MatchError((source, target))
  }

  override def anyCoercionFromTResource[G](source: TResource[G], target: Type[G]): Option[Coercion[G]] = {
    var r: Option[Coercion[G]] = null
    r = anyCoercionRule1(source, target); if (r ne null) return r // (_, _: TNotAValue[_])
    r = anyCoercionRule2(source, target); if (r ne null) return r // (source, target) if source == target
    r = anyCoercionRule4(source, target); if (r ne null) return r // (_, TAny())
    r = anyCoercionRule7(source, target); if (r ne null) return r // (source, TUnique(target, ti))
    r = anyCoercionRule9(source, target); if (r ne null) return r // (t, s: CTStructUnique[G]) if C.stripUniqueType(t) == C.stripUniqueT...
    r = anyCoercionRule11(source, target); if (r ne null) return r // (source, TConst(target))
    r = anyCoercionRule13(source, target); if (r ne null) return r // (TResource(), TAnyValue())
    r = anyCoercionRule14(source, target); if (r ne null) return r // (TResource(), TResourceVal())
    r = anyCoercionRule18(source, target); if (r ne null) return r // (_, TAnyValue())
    r = anyCoercionRule107(source, target); if (r ne null) return r // (source, target @ TUnion(ts))
    r = anyCoercionRule114(source, target); if (r ne null) return r // (source, target @ CPrimitiveType(specs))
    r = anyCoercionRule116(source, target); if (r ne null) return r // (source, target @ CPPPrimitiveType(specs))
    r = anyCoercionRule122(source, target); if (r ne null) return r // (_, _)
    throw new MatchError((source, target))
  }

  override def anyCoercionFromTResourceVal[G](source: TResourceVal[G], target: Type[G]): Option[Coercion[G]] = {
    var r: Option[Coercion[G]] = null
    r = anyCoercionRule1(source, target); if (r ne null) return r // (_, _: TNotAValue[_])
    r = anyCoercionRule2(source, target); if (r ne null) return r // (source, target) if source == target
    r = anyCoercionRule4(source, target); if (r ne null) return r // (_, TAny())
    r = anyCoercionRule7(source, target); if (r ne null) return r // (source, TUnique(target, ti))
    r = anyCoercionRule9(source, target); if (r ne null) return r // (t, s: CTStructUnique[G]) if C.stripUniqueType(t) == C.stripUniqueT...
    r = anyCoercionRule11(source, target); if (r ne null) return r // (source, TConst(target))
    r = anyCoercionRule15(source, target); if (r ne null) return r // (TResourceVal(), TResource())
    r = anyCoercionRule18(source, target); if (r ne null) return r // (_, TAnyValue())
    r = anyCoercionRule107(source, target); if (r ne null) return r // (source, target @ TUnion(ts))
    r = anyCoercionRule114(source, target); if (r ne null) return r // (source, target @ CPrimitiveType(specs))
    r = anyCoercionRule116(source, target); if (r ne null) return r // (source, target @ CPPPrimitiveType(specs))
    r = anyCoercionRule122(source, target); if (r ne null) return r // (_, _)
    throw new MatchError((source, target))
  }

  override def anyCoercionFromTSeq[G](source: TSeq[G], target: Type[G]): Option[Coercion[G]] = {
    var r: Option[Coercion[G]] = null
    r = anyCoercionRule1(source, target); if (r ne null) return r // (_, _: TNotAValue[_])
    r = anyCoercionRule2(source, target); if (r ne null) return r // (source, target) if source == target
    r = anyCoercionRule4(source, target); if (r ne null) return r // (_, TAny())
    r = anyCoercionRule7(source, target); if (r ne null) return r // (source, TUnique(target, ti))
    r = anyCoercionRule9(source, target); if (r ne null) return r // (t, s: CTStructUnique[G]) if C.stripUniqueType(t) == C.stripUniqueT...
    r = anyCoercionRule11(source, target); if (r ne null) return r // (source, TConst(target))
    r = anyCoercionRule18(source, target); if (r ne null) return r // (_, TAnyValue())
    r = anyCoercionRule22(source, target); if (r ne null) return r // (TSeq(innerSource), TSeq(innerTarget))
    r = anyCoercionRule107(source, target); if (r ne null) return r // (source, target @ TUnion(ts))
    r = anyCoercionRule114(source, target); if (r ne null) return r // (source, target @ CPrimitiveType(specs))
    r = anyCoercionRule116(source, target); if (r ne null) return r // (source, target @ CPPPrimitiveType(specs))
    r = anyCoercionRule122(source, target); if (r ne null) return r // (_, _)
    throw new MatchError((source, target))
  }

  override def anyCoercionFromTSet[G](source: TSet[G], target: Type[G]): Option[Coercion[G]] = {
    var r: Option[Coercion[G]] = null
    r = anyCoercionRule1(source, target); if (r ne null) return r // (_, _: TNotAValue[_])
    r = anyCoercionRule2(source, target); if (r ne null) return r // (source, target) if source == target
    r = anyCoercionRule4(source, target); if (r ne null) return r // (_, TAny())
    r = anyCoercionRule7(source, target); if (r ne null) return r // (source, TUnique(target, ti))
    r = anyCoercionRule9(source, target); if (r ne null) return r // (t, s: CTStructUnique[G]) if C.stripUniqueType(t) == C.stripUniqueT...
    r = anyCoercionRule11(source, target); if (r ne null) return r // (source, TConst(target))
    r = anyCoercionRule18(source, target); if (r ne null) return r // (_, TAnyValue())
    r = anyCoercionRule23(source, target); if (r ne null) return r // (TSet(innerSource), TSet(innerTarget))
    r = anyCoercionRule107(source, target); if (r ne null) return r // (source, target @ TUnion(ts))
    r = anyCoercionRule114(source, target); if (r ne null) return r // (source, target @ CPrimitiveType(specs))
    r = anyCoercionRule116(source, target); if (r ne null) return r // (source, target @ CPPPrimitiveType(specs))
    r = anyCoercionRule122(source, target); if (r ne null) return r // (_, _)
    throw new MatchError((source, target))
  }

  override def anyCoercionFromTTuple[G](source: TTuple[G], target: Type[G]): Option[Coercion[G]] = {
    var r: Option[Coercion[G]] = null
    r = anyCoercionRule1(source, target); if (r ne null) return r // (_, _: TNotAValue[_])
    r = anyCoercionRule2(source, target); if (r ne null) return r // (source, target) if source == target
    r = anyCoercionRule4(source, target); if (r ne null) return r // (_, TAny())
    r = anyCoercionRule7(source, target); if (r ne null) return r // (source, TUnique(target, ti))
    r = anyCoercionRule9(source, target); if (r ne null) return r // (t, s: CTStructUnique[G]) if C.stripUniqueType(t) == C.stripUniqueT...
    r = anyCoercionRule11(source, target); if (r ne null) return r // (source, TConst(target))
    r = anyCoercionRule18(source, target); if (r ne null) return r // (_, TAnyValue())
    r = anyCoercionRule20(source, target); if (r ne null) return r // (source @ TTuple(Seq(leftSource, rightSource)), target @ TTuple(Seq...
    r = anyCoercionRule107(source, target); if (r ne null) return r // (source, target @ TUnion(ts))
    r = anyCoercionRule114(source, target); if (r ne null) return r // (source, target @ CPrimitiveType(specs))
    r = anyCoercionRule116(source, target); if (r ne null) return r // (source, target @ CPPPrimitiveType(specs))
    r = anyCoercionRule122(source, target); if (r ne null) return r // (_, _)
    throw new MatchError((source, target))
  }

  override def anyCoercionFromTType[G](source: TType[G], target: Type[G]): Option[Coercion[G]] = {
    var r: Option[Coercion[G]] = null
    r = anyCoercionRule1(source, target); if (r ne null) return r // (_, _: TNotAValue[_])
    r = anyCoercionRule2(source, target); if (r ne null) return r // (source, target) if source == target
    r = anyCoercionRule4(source, target); if (r ne null) return r // (_, TAny())
    r = anyCoercionRule7(source, target); if (r ne null) return r // (source, TUnique(target, ti))
    r = anyCoercionRule9(source, target); if (r ne null) return r // (t, s: CTStructUnique[G]) if C.stripUniqueType(t) == C.stripUniqueT...
    r = anyCoercionRule11(source, target); if (r ne null) return r // (source, TConst(target))
    r = anyCoercionRule18(source, target); if (r ne null) return r // (_, TAnyValue())
    r = anyCoercionRule28(source, target); if (r ne null) return r // (TType(innerSource), TType(innerTarget))
    r = anyCoercionRule107(source, target); if (r ne null) return r // (source, target @ TUnion(ts))
    r = anyCoercionRule114(source, target); if (r ne null) return r // (source, target @ CPrimitiveType(specs))
    r = anyCoercionRule116(source, target); if (r ne null) return r // (source, target @ CPPPrimitiveType(specs))
    r = anyCoercionRule122(source, target); if (r ne null) return r // (_, _)
    throw new MatchError((source, target))
  }

  override def anyCoercionFromTUnion[G](source: TUnion[G], target: Type[G]): Option[Coercion[G]] = {
    var r: Option[Coercion[G]] = null
    r = anyCoercionRule1(source, target); if (r ne null) return r // (_, _: TNotAValue[_])
    r = anyCoercionRule2(source, target); if (r ne null) return r // (source, target) if source == target
    r = anyCoercionRule4(source, target); if (r ne null) return r // (_, TAny())
    r = anyCoercionRule7(source, target); if (r ne null) return r // (source, TUnique(target, ti))
    r = anyCoercionRule9(source, target); if (r ne null) return r // (t, s: CTStructUnique[G]) if C.stripUniqueType(t) == C.stripUniqueT...
    r = anyCoercionRule11(source, target); if (r ne null) return r // (source, TConst(target))
    r = anyCoercionRule18(source, target); if (r ne null) return r // (_, TAnyValue())
    r = anyCoercionRule106(source, target); if (r ne null) return r // (source @ TUnion(ts), target)
    r = anyCoercionRule107(source, target); if (r ne null) return r // (source, target @ TUnion(ts))
    r = anyCoercionRule114(source, target); if (r ne null) return r // (source, target @ CPrimitiveType(specs))
    r = anyCoercionRule116(source, target); if (r ne null) return r // (source, target @ CPPPrimitiveType(specs))
    r = anyCoercionRule122(source, target); if (r ne null) return r // (_, _)
    throw new MatchError((source, target))
  }

  override def anyCoercionFromTUnique[G](source: TUnique[G], target: Type[G]): Option[Coercion[G]] = {
    var r: Option[Coercion[G]] = null
    r = anyCoercionRule1(source, target); if (r ne null) return r // (_, _: TNotAValue[_])
    r = anyCoercionRule2(source, target); if (r ne null) return r // (source, target) if source == target
    r = anyCoercionRule4(source, target); if (r ne null) return r // (_, TAny())
    r = anyCoercionRule5(source, target); if (r ne null) return r // (TUnique(source, si), TUnique(target, ti))
    r = anyCoercionRule6(source, target); if (r ne null) return r // (TUnique(source, si), target)
    r = anyCoercionRule7(source, target); if (r ne null) return r // (source, TUnique(target, ti))
    r = anyCoercionRule9(source, target); if (r ne null) return r // (t, s: CTStructUnique[G]) if C.stripUniqueType(t) == C.stripUniqueT...
    r = anyCoercionRule11(source, target); if (r ne null) return r // (source, TConst(target))
    r = anyCoercionRule18(source, target); if (r ne null) return r // (_, TAnyValue())
    r = anyCoercionRule107(source, target); if (r ne null) return r // (source, target @ TUnion(ts))
    r = anyCoercionRule114(source, target); if (r ne null) return r // (source, target @ CPrimitiveType(specs))
    r = anyCoercionRule116(source, target); if (r ne null) return r // (source, target @ CPPPrimitiveType(specs))
    r = anyCoercionRule122(source, target); if (r ne null) return r // (_, _)
    throw new MatchError((source, target))
  }

  override def anyCoercionFromTVector[G](source: TVector[G], target: Type[G]): Option[Coercion[G]] = {
    var r: Option[Coercion[G]] = null
    r = anyCoercionRule1(source, target); if (r ne null) return r // (_, _: TNotAValue[_])
    r = anyCoercionRule2(source, target); if (r ne null) return r // (source, target) if source == target
    r = anyCoercionRule4(source, target); if (r ne null) return r // (_, TAny())
    r = anyCoercionRule7(source, target); if (r ne null) return r // (source, TUnique(target, ti))
    r = anyCoercionRule9(source, target); if (r ne null) return r // (t, s: CTStructUnique[G]) if C.stripUniqueType(t) == C.stripUniqueT...
    r = anyCoercionRule11(source, target); if (r ne null) return r // (source, TConst(target))
    r = anyCoercionRule18(source, target); if (r ne null) return r // (_, TAnyValue())
    r = anyCoercionRule24(source, target); if (r ne null) return r // (TVector(sizeSource, innerSource), TVector(sizeTarget, innerTarget)...
    r = anyCoercionRule107(source, target); if (r ne null) return r // (source, target @ TUnion(ts))
    r = anyCoercionRule114(source, target); if (r ne null) return r // (source, target @ CPrimitiveType(specs))
    r = anyCoercionRule116(source, target); if (r ne null) return r // (source, target @ CPPPrimitiveType(specs))
    r = anyCoercionRule122(source, target); if (r ne null) return r // (_, _)
    throw new MatchError((source, target))
  }

  override def anyCoercionFromTVoid[G](source: TVoid[G], target: Type[G]): Option[Coercion[G]] = {
    var r: Option[Coercion[G]] = null
    r = anyCoercionRule1(source, target); if (r ne null) return r // (_, _: TNotAValue[_])
    r = anyCoercionRule2(source, target); if (r ne null) return r // (source, target) if source == target
    r = anyCoercionRule4(source, target); if (r ne null) return r // (_, TAny())
    r = anyCoercionRule7(source, target); if (r ne null) return r // (source, TUnique(target, ti))
    r = anyCoercionRule9(source, target); if (r ne null) return r // (t, s: CTStructUnique[G]) if C.stripUniqueType(t) == C.stripUniqueT...
    r = anyCoercionRule11(source, target); if (r ne null) return r // (source, TConst(target))
    r = anyCoercionRule18(source, target); if (r ne null) return r // (_, TAnyValue())
    r = anyCoercionRule107(source, target); if (r ne null) return r // (source, target @ TUnion(ts))
    r = anyCoercionRule112(source, target); if (r ne null) return r // (CTFunction(_, _) | TVoid(), CTFunction(_, _) | TVoid())
    r = anyCoercionRule114(source, target); if (r ne null) return r // (source, target @ CPrimitiveType(specs))
    r = anyCoercionRule116(source, target); if (r ne null) return r // (source, target @ CPPPrimitiveType(specs))
    r = anyCoercionRule122(source, target); if (r ne null) return r // (_, _)
    throw new MatchError((source, target))
  }

  override def anyCoercionFromTZFraction[G](source: TZFraction[G], target: Type[G]): Option[Coercion[G]] = {
    var r: Option[Coercion[G]] = null
    r = anyCoercionRule1(source, target); if (r ne null) return r // (_, _: TNotAValue[_])
    r = anyCoercionRule2(source, target); if (r ne null) return r // (source, target) if source == target
    r = anyCoercionRule4(source, target); if (r ne null) return r // (_, TAny())
    r = anyCoercionRule7(source, target); if (r ne null) return r // (source, TUnique(target, ti))
    r = anyCoercionRule9(source, target); if (r ne null) return r // (t, s: CTStructUnique[G]) if C.stripUniqueType(t) == C.stripUniqueT...
    r = anyCoercionRule11(source, target); if (r ne null) return r // (source, TConst(target))
    r = anyCoercionRule18(source, target); if (r ne null) return r // (_, TAnyValue())
    r = anyCoercionRule75(source, target); if (r ne null) return r // (TZFraction(), TRational())
    r = anyCoercionRule107(source, target); if (r ne null) return r // (source, target @ TUnion(ts))
    r = anyCoercionRule114(source, target); if (r ne null) return r // (source, target @ CPrimitiveType(specs))
    r = anyCoercionRule116(source, target); if (r ne null) return r // (source, target @ CPPPrimitiveType(specs))
    r = anyCoercionRule121(source, target); if (r ne null) return r // (TZFraction(), TFraction())
    r = anyCoercionRule122(source, target); if (r ne null) return r // (_, _)
    throw new MatchError((source, target))
  }
  // format: on

  private def anyCoercionRule0[G](
      source: Type[G],
      target: Type[G],
  ): Option[Coercion[G]] =
    Some((source, target) match {
      case (_: TNotAValue[_], _) => return None
      case _ => return null
    })

  private def anyCoercionRule1[G](
      source: Type[G],
      target: Type[G],
  ): Option[Coercion[G]] =
    Some((source, target) match {
      case (_, _: TNotAValue[_]) => return None
      case _ => return null
    })

  private def anyCoercionRule2[G](
      source: Type[G],
      target: Type[G],
  ): Option[Coercion[G]] =
    Some((source, target) match {
      case (source, target) if source == target =>
        return Some(CoerceIdentity(source))
      case _ => return null
    })

  private def anyCoercionRule3[G](
      source: Type[G],
      target: Type[G],
  ): Option[Coercion[G]] =
    Some((source, target) match {
      case (TNothing(), _) => CoerceNothingSomething(target)
      case _ => return null
    })

  private def anyCoercionRule4[G](
      source: Type[G],
      target: Type[G],
  ): Option[Coercion[G]] =
    Some((source, target) match {
      case (_, TAny()) => CoerceSomethingAny(source)
      case _ => return null
    })

  private def anyCoercionRule5[G](
      source: Type[G],
      target: Type[G],
  ): Option[Coercion[G]] =
    Some((source, target) match {
      case (TUnique(source, si), TUnique(target, ti)) =>
        val coercion = getAnyCoercion(source, target).getOrElse(return None)
        if (si == ti) { coercion }
        else { CoerceBetweenUnique(si, ti, coercion) }
      case _ => return null
    })

  private def anyCoercionRule6[G](
      source: Type[G],
      target: Type[G],
  ): Option[Coercion[G]] =
    Some((source, target) match {
      case (TUnique(source, si), target) =>
        if (source == target) { CoerceFromUnique(source, si) }
        else {
          val inner = getAnyCoercion(source, target).getOrElse(return None)
          CoercionSequence(Seq(CoerceFromUnique(source, si), inner))
        }
      case _ => return null
    })

  private def anyCoercionRule7[G](
      source: Type[G],
      target: Type[G],
  ): Option[Coercion[G]] =
    Some((source, target) match {
      case (source, TUnique(target, ti)) =>
        if (source == target) { CoerceToUnique(target, ti) }
        else {
          val inner = getAnyCoercion(source, target).getOrElse(return None)
          CoercionSequence(Seq(inner, CoerceToUnique(target, ti)))
        }
      case _ => return null
    })

  private def anyCoercionRule8[G](
      source: Type[G],
      target: Type[G],
  ): Option[Coercion[G]] =
    Some((source, target) match {
      case (t: CTStructUnique[G], s)
          if C.stripUniqueType(t) == C.stripUniqueType(s) =>
        CoerceBetweenUniqueStruct(t, s)
      case _ => return null
    })

  private def anyCoercionRule9[G](
      source: Type[G],
      target: Type[G],
  ): Option[Coercion[G]] =
    Some((source, target) match {
      case (t, s: CTStructUnique[G])
          if C.stripUniqueType(t) == C.stripUniqueType(s) =>
        CoerceBetweenUniqueStruct(t, s)
      case _ => return null
    })

  private def anyCoercionRule10[G](
      source: Type[G],
      target: Type[G],
  ): Option[Coercion[G]] =
    Some((source, target) match {
      case (TConst(source), TConst(target)) =>
        getAnyCoercion(source, target).getOrElse(return None)
      case _ => return null
    })

  private def anyCoercionRule11[G](
      source: Type[G],
      target: Type[G],
  ): Option[Coercion[G]] =
    Some((source, target) match {
      case (source, TConst(target)) =>
        if (source == target) {
          source match {
            case _: TRef[G] => return None
            case _: PrimitiveType[G] =>
            case _: CompositeType[G] =>
            case _ => return None
          }
          CoerceToConst(target)
        } else {
          val inner = getAnyCoercion(source, target).getOrElse(return None)
          CoercionSequence(Seq(inner, CoerceToConst(target)))
        }
      case _ => return null
    })

  private def anyCoercionRule12[G](
      source: Type[G],
      target: Type[G],
  ): Option[Coercion[G]] =
    Some((source, target) match {
      case (TConst(source), target) =>
        if (source == target) {
          source match {
            case _: TRef[G] => return None
            case _: PrimitiveType[G] =>
            case _: CompositeType[G] =>
            case _ => return None
          }
          CoerceFromConst(source)
        } else {
          val inner = getAnyCoercion(source, target).getOrElse(return None)
          CoercionSequence(Seq(CoerceFromConst(source), inner))
        }
      case _ => return null
    })

  private def anyCoercionRule13[G](
      source: Type[G],
      target: Type[G],
  ): Option[Coercion[G]] =
    Some((source, target) match {
      case (TResource(), TAnyValue()) =>
        CoercionSequence(Seq(
          CoerceResourceResourceVal(),
          CoerceSomethingAnyValue(TResourceVal()),
        ))
      case _ => return null
    })

  private def anyCoercionRule14[G](
      source: Type[G],
      target: Type[G],
  ): Option[Coercion[G]] =
    Some((source, target) match {
      case (TResource(), TResourceVal()) => CoerceResourceResourceVal()
      case _ => return null
    })

  private def anyCoercionRule15[G](
      source: Type[G],
      target: Type[G],
  ): Option[Coercion[G]] =
    Some((source, target) match {
      case (TResourceVal(), TResource()) => CoerceResourceValResource()
      case _ => return null
    })

  private def anyCoercionRule16[G](
      source: Type[G],
      target: Type[G],
  ): Option[Coercion[G]] =
    Some((source, target) match {
      case (TBool(), TResource()) => CoerceBoolResource()
      case _ => return null
    })

  private def anyCoercionRule17[G](
      source: Type[G],
      target: Type[G],
  ): Option[Coercion[G]] =
    Some((source, target) match {
      case (TBool(), TResourceVal()) =>
        CoercionSequence(Seq(CoerceBoolResource(), CoerceResourceResourceVal()))
      case _ => return null
    })

  private def anyCoercionRule18[G](
      source: Type[G],
      target: Type[G],
  ): Option[Coercion[G]] =
    Some((source, target) match {
      case (_, TAnyValue()) => CoerceSomethingAnyValue(source)
      case _ => return null
    })

  private def anyCoercionRule19[G](
      source: Type[G],
      target: Type[G],
  ): Option[Coercion[G]] =
    Some((source, target) match {
      case (source @ TOption(innerSource), target @ TOption(innerTarget)) =>
        CoerceMapOption(
          getAnyCoercion(innerSource, innerTarget).getOrElse(return None),
          innerSource,
          innerTarget,
        )
      case _ => return null
    })

  private def anyCoercionRule20[G](
      source: Type[G],
      target: Type[G],
  ): Option[Coercion[G]] =
    Some((source, target) match {
      case (
            source @ TTuple(Seq(leftSource, rightSource)),
            target @ TTuple(Seq(leftTarget, rightTarget)),
          ) =>
        CoerceMapTuple(
          inner = Seq(
            getAnyCoercion(leftSource, leftTarget).getOrElse(return None),
            getAnyCoercion(rightSource, rightTarget).getOrElse(return None),
          ),
          sourceTypes = Seq(leftSource, rightSource),
          targetTypes = Seq(leftTarget, rightTarget),
        )
      case _ => return null
    })

  private def anyCoercionRule21[G](
      source: Type[G],
      target: Type[G],
  ): Option[Coercion[G]] =
    Some((source, target) match {
      case (
            source @ TEither(leftSource, rightSource),
            target @ TEither(leftTarget, rightTarget),
          ) =>
        CoerceMapEither(
          (
            getAnyCoercion(leftSource, leftTarget).getOrElse(return None),
            getAnyCoercion(rightSource, rightTarget).getOrElse(return None),
          ),
          (leftSource, rightSource),
          (leftTarget, rightTarget),
        )
      case _ => return null
    })

  private def anyCoercionRule22[G](
      source: Type[G],
      target: Type[G],
  ): Option[Coercion[G]] =
    Some((source, target) match {
      case (TSeq(innerSource), TSeq(innerTarget)) =>
        CoerceMapSeq(
          getAnyCoercion(innerSource, innerTarget).getOrElse(return None),
          innerSource,
          innerTarget,
        )
      case _ => return null
    })

  private def anyCoercionRule23[G](
      source: Type[G],
      target: Type[G],
  ): Option[Coercion[G]] =
    Some((source, target) match {
      case (TSet(innerSource), TSet(innerTarget)) =>
        CoerceMapSet(
          getPromotion(innerSource, innerTarget).getOrElse(return None),
          innerSource,
          innerTarget,
        )
      case _ => return null
    })

  private def anyCoercionRule24[G](
      source: Type[G],
      target: Type[G],
  ): Option[Coercion[G]] =
    Some((source, target) match {
      case (TVector(sizeSource, innerSource), TVector(sizeTarget, innerTarget))
          if sizeSource == sizeTarget =>
        CoerceMapVector(
          getPromotion(innerSource, innerTarget).getOrElse(return None),
          innerSource,
          innerTarget,
          sizeTarget,
        )
      case _ => return null
    })

  private def anyCoercionRule25[G](
      source: Type[G],
      target: Type[G],
  ): Option[Coercion[G]] =
    Some((source, target) match {
      case (TBag(innerSource), TBag(innerTarget)) =>
        CoerceMapBag(
          getPromotion(innerSource, innerTarget).getOrElse(return None),
          innerSource,
          innerTarget,
        )
      case _ => return null
    })

  private def anyCoercionRule26[G](
      source: Type[G],
      target: Type[G],
  ): Option[Coercion[G]] =
    Some((source, target) match {
      case (TMatrix(innerSource), TMatrix(innerTarget)) =>
        CoerceMapMatrix(
          getAnyCoercion(innerSource, innerTarget).getOrElse(return None),
          innerSource,
          innerTarget,
        )
      case _ => return null
    })

  private def anyCoercionRule27[G](
      source: Type[G],
      target: Type[G],
  ): Option[Coercion[G]] =
    Some((source, target) match {
      case (TMap(sourceKey, innerSource), TMap(targetKey, innerTarget))
          if sourceKey == targetKey =>
        CoerceMapMap(
          getAnyCoercion(innerSource, innerTarget).getOrElse(return None),
          (sourceKey, innerSource),
          (sourceKey, innerTarget),
        )
      case _ => return null
    })

  private def anyCoercionRule28[G](
      source: Type[G],
      target: Type[G],
  ): Option[Coercion[G]] =
    Some((source, target) match {
      case (TType(innerSource), TType(innerTarget)) =>
        CoerceMapType(
          getAnyCoercion(innerSource, innerTarget).getOrElse(return None),
          innerSource,
          innerTarget,
        )
      case _ => return null
    })

  private def anyCoercionRule29[G](
      source: Type[G],
      target: Type[G],
  ): Option[Coercion[G]] =
    Some((source, target) match {
      case (TNull(), TRef()) => CoerceNullRef()
      case _ => return null
    })

  private def anyCoercionRule30[G](
      source: Type[G],
      target: Type[G],
  ): Option[Coercion[G]] =
    Some((source, target) match {
      case (TNull(), TArray(target)) => CoerceNullArray(target)
      case _ => return null
    })

  private def anyCoercionRule31[G](
      source: Type[G],
      target: Type[G],
  ): Option[Coercion[G]] =
    Some((source, target) match {
      case (TNull(), TByReferenceClass(target, typeArgs)) =>
        CoerceNullClass(target, typeArgs)
      case _ => return null
    })

  private def anyCoercionRule32[G](
      source: Type[G],
      target: Type[G],
  ): Option[Coercion[G]] =
    Some((source, target) match {
      case (TNull(), target @ TClassUnique(_, _)) =>
        getAnyCoercion(TNull(), target.inner).getOrElse(return None)
      case _ => return null
    })

  private def anyCoercionRule33[G](
      source: Type[G],
      target: Type[G],
  ): Option[Coercion[G]] =
    Some((source, target) match {
      case (TNull(), JavaTClass(target, _)) => CoerceNullJavaClass(target)
      case _ => return null
    })

  private def anyCoercionRule34[G](
      source: Type[G],
      target: Type[G],
  ): Option[Coercion[G]] =
    Some((source, target) match {
      case (TNull(), TAnyClass()) => CoerceNullAnyClass()
      case _ => return null
    })

  private def anyCoercionRule35[G](
      source: Type[G],
      target: Type[G],
  ): Option[Coercion[G]] =
    Some((source, target) match {
      case (TNull(), target: PointerType[G]) if !target.isNonNull =>
        CoerceNullPointer(target)
      case _ => return null
    })

  private def anyCoercionRule36[G](
      source: Type[G],
      target: Type[G],
  ): Option[Coercion[G]] =
    Some((source, target) match {
      case (TNull(), target: CPointerType[G]) => CoerceNullPointer(target)
      case _ => return null
    })

  private def anyCoercionRule37[G](
      source: Type[G],
      target: Type[G],
  ): Option[Coercion[G]] =
    Some((source, target) match {
      case (TNull(), target: PointerArrayType[G]) if !target.isNonNull =>
        CoerceNullPointerArray(target)
      case _ => return null
    })

  private def anyCoercionRule38[G](
      source: Type[G],
      target: Type[G],
  ): Option[Coercion[G]] =
    Some((source, target) match {
      case (TNull(), TEnum(target)) => CoerceNullEnum(target)
      case _ => return null
    })

  private def anyCoercionRule39[G](
      source: Type[G],
      target: Type[G],
  ): Option[Coercion[G]] =
    Some((source, target) match {
      case (TNull(), LLVMTPointer(target)) => CoerceNullLLVMPointer(target)
      case _ => return null
    })

  private def anyCoercionRule40[G](
      source: Type[G],
      target: Type[G],
  ): Option[Coercion[G]] =
    Some((source, target) match {
      case (CTPointer(_), TBool()) => CoercePointerBool(source)
      case _ => return null
    })

  private def anyCoercionRule41[G](
      source: Type[G],
      target: Type[G],
  ): Option[Coercion[G]] =
    Some((source, target) match {
      case (_: PointerType[G], TBool()) => CoercePointerBool(source)
      case _ => return null
    })

  private def anyCoercionRule42[G](
      source: Type[G],
      target: Type[G],
  ): Option[Coercion[G]] =
    Some((source, target) match {
      case (_: PointerArrayType[G], TBool()) => CoercePointerBool(source)
      case _ => return null
    })

  private def anyCoercionRule43[G](
      source: Type[G],
      target: Type[G],
  ): Option[Coercion[G]] =
    Some((source, target) match {
      case (t: CTArray[G], TArray(element)) if element == t.innerMostType =>
        CoerceCArrayPointer(element)
      case _ => return null
    })

  private def anyCoercionRule44[G](
      source: Type[G],
      target: Type[G],
  ): Option[Coercion[G]] =
    Some((source, target) match {
      case (CPPTArray(_, innerType), TArray(element)) if element == innerType =>
        CoerceCPPArrayPointer(element)
      case _ => return null
    })

  private def anyCoercionRule45[G](
      source: Type[G],
      target: Type[G],
  ): Option[Coercion[G]] =
    Some((source, target) match {
      case (source @ CTVector(_, innerType), TVector(rSize, element))
          if element == innerType && source.intSize == rSize =>
        CoerceCVectorVector(rSize, element)
      case _ => return null
    })

  private def anyCoercionRule46[G](
      source: Type[G],
      target: Type[G],
  ): Option[Coercion[G]] =
    Some((source, target) match {
      case (source @ TOpenCLVector(lSize, innerType), TVector(rSize, element))
          if element == innerType && lSize == rSize =>
        CoerceCVectorVector(rSize, element)
      case _ => return null
    })

  private def anyCoercionRule47[G](
      source: Type[G],
      target: Type[G],
  ): Option[Coercion[G]] =
    Some((source, target) match {
      case (s @ CTPointer(innerLeft), t @ CTPointer(innerRight)) =>
        getPointerCoercion(s, t, innerLeft, innerRight).getOrElse(return None)
      case _ => return null
    })

  private def anyCoercionRule48[G](
      source: Type[G],
      target: Type[G],
  ): Option[Coercion[G]] =
    Some((source, target) match {
      case (s @ CTPointer(innerLeft), t @ CTPointer(innerRight)) =>
        getPointerCoercion(s, t, innerLeft, innerRight).getOrElse(return None)
      case _ => return null
    })

  private def anyCoercionRule49[G](
      source: Type[G],
      target: Type[G],
  ): Option[Coercion[G]] =
    Some((source, target) match {
      case (s @ TPointer(innerLeft, uniqueL), t @ TPointer(innerRight, uniqueR))
          if uniqueL == uniqueR =>
        getPointerCoercion(s, t, innerLeft, innerRight).getOrElse(return None)
      case _ => return null
    })

  private def anyCoercionRule50[G](
      source: Type[G],
      target: Type[G],
  ): Option[Coercion[G]] =
    Some((source, target) match {
      case (s @ CTPointer(innerLeft), t @ TPointer(innerRight, None)) =>
        getPointerCoercion(s, t, innerLeft, innerRight).getOrElse(return None)
      case _ => return null
    })

  private def anyCoercionRule51[G](
      source: Type[G],
      target: Type[G],
  ): Option[Coercion[G]] =
    Some((source, target) match {
      case (s @ TPointer(innerLeft, None), t @ CTPointer(innerRight)) =>
        getPointerCoercion(s, t, innerLeft, innerRight).getOrElse(return None)
      case _ => return null
    })

  private def anyCoercionRule52[G](
      source: Type[G],
      target: Type[G],
  ): Option[Coercion[G]] =
    Some((source, target) match {
      case (TNonNullPointer(innerType, uniqueL), TPointer(element, uniqueR))
          if uniqueL == uniqueR && innerType == element =>
        CoerceNonNullPointer(target)
      case _ => return null
    })

  private def anyCoercionRule53[G](
      source: Type[G],
      target: Type[G],
  ): Option[Coercion[G]] =
    Some((source, target) match {
      case (TNonNullConstPointer(innerType), TConstPointer(element))
          if innerType == element =>
        CoerceNonNullPointer(target)
      case _ => return null
    })

  private def anyCoercionRule54[G](
      source: Type[G],
      target: Type[G],
  ): Option[Coercion[G]] =
    Some((source, target) match {
      case (TNonNullPointer(a, uniqueL), TNonNullPointer(b, uniqueR))
          if uniqueL == uniqueR && getAnyCoercion(a, b).isDefined =>
        CoerceIdentity(target)
      case _ => return null
    })

  private def anyCoercionRule55[G](
      source: Type[G],
      target: Type[G],
  ): Option[Coercion[G]] =
    Some((source, target) match {
      case (TNonNullPointer(_, _), TNonNullPointer(TVoid(), _)) =>
        CoerceIdentity(target)
      case _ => return null
    })

  private def anyCoercionRule56[G](
      source: Type[G],
      target: Type[G],
  ): Option[Coercion[G]] =
    Some((source, target) match {
      case (TNonNullPointer(TVoid(), _), TNonNullPointer(_, _)) =>
        CoerceIdentity(target)
      case _ => return null
    })

  private def anyCoercionRule57[G](
      source: Type[G],
      target: Type[G],
  ): Option[Coercion[G]] =
    Some((source, target) match {
      case (l: PointerArrayType[G], r: PointerArrayType[G])
          if (l.isNonNull && !r.isNonNull) && l.isConst == r.isConst &&
            l.unique == r.unique &&
            l.dimensions.length == r.dimensions.length =>
        CoercionSequence(Seq(
          getPointerCoercion(source, target, l.element, r.element)
            .getOrElse(return None),
          CoerceNonNullPointerArray(target),
        ))
      case _ => return null
    })

  private def anyCoercionRule58[G](
      source: Type[G],
      target: Type[G],
  ): Option[Coercion[G]] =
    Some((source, target) match {
      case (l: PointerArrayType[G], r: PointerArrayType[G])
          if (l.isNonNull && r.isNonNull) && l.isConst == r.isConst &&
            l.unique == r.unique &&
            l.dimensions.length == r.dimensions.length =>
        getPointerCoercion(source, target, l.element, r.element)
          .getOrElse(return None)
      case _ => return null
    })

  private def anyCoercionRule59[G](
      source: Type[G],
      target: Type[G],
  ): Option[Coercion[G]] =
    Some((source, target) match {
      case (CTArray(_, elementL), pt: PointerType[G]) =>
        getPointerCoercion(source, target, unwrapCArray(elementL), pt.element)
          .getOrElse(return None)
      case _ => return null
    })

  private def anyCoercionRule60[G](
      source: Type[G],
      target: Type[G],
  ): Option[Coercion[G]] =
    Some((source, target) match {
      case (pt: PointerType[G], CTArray(_, elementR)) =>
        getPointerCoercion(source, target, pt.element, unwrapCArray(elementR))
          .getOrElse(return None)
      case _ => return null
    })

  private def anyCoercionRule61[G](
      source: Type[G],
      target: Type[G],
  ): Option[Coercion[G]] =
    Some((source, target) match {
      case (
            TPointerArray(elementL, dimensions, uniqueL),
            TPointer(elementR, uniqueR),
          ) if uniqueL == uniqueR =>
        CoercionSequence(Seq(
          CoercePointerArrayPointer(elementL, dimensions.length, uniqueL),
          getPointerCoercion(source, target, elementL, elementR)
            .getOrElse(return None),
        ))
      case _ => return null
    })

  private def anyCoercionRule62[G](
      source: Type[G],
      target: Type[G],
  ): Option[Coercion[G]] =
    Some((source, target) match {
      case (
            TNonNullPointerArray(elementL, dimensions, uniqueL),
            TPointer(elementR, uniqueR),
          ) if uniqueL == uniqueR =>
        CoercionSequence(Seq(
          CoercePointerArrayPointer(elementL, dimensions.length, uniqueL),
          CoerceNonNullPointer(TPointer(elementL, uniqueL)),
          getPointerCoercion(source, target, elementL, elementR)
            .getOrElse(return None),
        ))
      case _ => return null
    })

  private def anyCoercionRule63[G](
      source: Type[G],
      target: Type[G],
  ): Option[Coercion[G]] =
    Some((source, target) match {
      case (
            TPointer(elementL, uniqueL),
            TPointerArray(elementR, dimensions, uniqueR),
          ) if uniqueL == uniqueR && dimensions.length == 1 =>
        CoercionSequence(Seq(
          getPointerCoercion(source, target, elementL, elementR)
            .getOrElse(return None),
          CoercePointerPointerArray(elementL, dimensions, uniqueL),
        ))
      case _ => return null
    })

  private def anyCoercionRule64[G](
      source: Type[G],
      target: Type[G],
  ): Option[Coercion[G]] =
    Some((source, target) match {
      case (l: PointerType[G], r: PointerArrayType[G])
          if l.isConst == r.isConst && !r.isNonNull && l.unique == r.unique &&
            r.dimensions.length == 1 =>
        CoercionSequence(Seq(
          getPointerCoercion(source, target, l.element, r.element)
            .getOrElse(return None),
          CoercePointerPointerArray(r.element, r.dimensions, r.unique),
        ))
      case _ => return null
    })

  private def anyCoercionRule65[G](
      source: Type[G],
      target: Type[G],
  ): Option[Coercion[G]] =
    Some((source, target) match {
      case (l: PointerType[G], r: PointerArrayType[G])
          if l.isConst == r.isConst && r.isNonNull && l.unique == r.unique &&
            r.dimensions.length == 1 =>
        CoercionSequence(Seq(
          getPointerCoercion(source, target, l.element, r.element)
            .getOrElse(return None),
          CoercePointerNonNullPointerArray(r.element, r.dimensions, r.unique),
        ))
      case _ => return null
    })

  private def anyCoercionRule66[G](
      source: Type[G],
      target: Type[G],
  ): Option[Coercion[G]] =
    Some((source, target) match {
      case (
            TConstPointerArray(elementL, dimensions),
            TConstPointer(elementR),
          ) =>
        CoercionSequence(Seq(
          CoerceConstPointerArrayPointer(elementL, dimensions.length),
          getPointerCoercion(source, target, elementL, elementR)
            .getOrElse(return None),
        ))
      case _ => return null
    })

  private def anyCoercionRule67[G](
      source: Type[G],
      target: Type[G],
  ): Option[Coercion[G]] =
    Some((source, target) match {
      case (
            TNonNullConstPointerArray(elementL, dimensions),
            TConstPointer(elementR),
          ) =>
        CoercionSequence(Seq(
          CoerceConstPointerArrayPointer(elementL, dimensions.length),
          getPointerCoercion(source, target, elementL, elementR)
            .getOrElse(return None),
        ))
      case _ => return null
    })

  private def anyCoercionRule68[G](
      source: Type[G],
      target: Type[G],
  ): Option[Coercion[G]] =
    Some((source, target) match {
      // Below two cases are for AddrOf struct fields which return unique non-null pointers before the TUnique qualifier is removed by the TypeQualifierCoercion
      case (
            s @ TNonNullPointer(a, Some(uniqueA)),
            t @ TPointer(TUnique(b, uniqueB), None),
          ) if uniqueA == uniqueB =>
        getPointerCoercion(s, t, a, b).getOrElse(return None)
      case _ => return null
    })

  private def anyCoercionRule69[G](
      source: Type[G],
      target: Type[G],
  ): Option[Coercion[G]] =
    Some((source, target) match {
      case (
            s @ TNonNullPointer(a, Some(uniqueA)),
            t @ CTPointer(TUnique(b, uniqueB)),
          ) if uniqueA == uniqueB =>
        getPointerCoercion(s, t, a, b).getOrElse(return None)
      case _ => return null
    })

  private def anyCoercionRule70[G](
      source: Type[G],
      target: Type[G],
  ): Option[Coercion[G]] =
    Some((source, target) match {
      case (at: CTArray[G], t @ CTPointer(element)) =>
        val innerType = at.innerMostType
        if (element == innerType) { CoerceCArrayPointer(innerType) }
        else {
          CoercionSequence(Seq(
            CoerceCArrayPointer(element),
            getPointerCoercion(CTPointer(innerType), t, innerType, element)
              .getOrElse(return None),
          ))
        }
      case _ => return null
    })

  private def anyCoercionRule71[G](
      source: Type[G],
      target: Type[G],
  ): Option[Coercion[G]] =
    Some((source, target) match {
      case (CPPTArray(_, innerType), TPointer(element, None)) =>
        if (element == innerType) { CoerceCPPArrayPointer(innerType) }
        else {
          CoercionSequence(Seq(
            CoerceCPPArrayPointer(element),
            getAnyCoercion(element, innerType).getOrElse(return None),
          ))
        }
      case _ => return null
    })

  private def anyCoercionRule72[G](
      source: Type[G],
      target: Type[G],
  ): Option[Coercion[G]] =
    Some((source, target) match {
      // We do not check correct typing on the LLVMTPointers yet, leaving this for after type inference
      case (LLVMTPointer(_), LLVMTPointer(_)) => CoerceIdentity(source)
      case _ => return null
    })

  private def anyCoercionRule73[G](
      source: Type[G],
      target: Type[G],
  ): Option[Coercion[G]] =
    Some((source, target) match {
      case (TFraction(), TZFraction()) => CoerceFracZFrac()
      case _ => return null
    })

  private def anyCoercionRule74[G](
      source: Type[G],
      target: Type[G],
  ): Option[Coercion[G]] =
    Some((source, target) match {
      case (TFraction(), TRational()) =>
        CoercionSequence(Seq(CoerceFracZFrac(), CoerceZFracRat()))
      case _ => return null
    })

  private def anyCoercionRule75[G](
      source: Type[G],
      target: Type[G],
  ): Option[Coercion[G]] =
    Some((source, target) match {
      case (TZFraction(), TRational()) => CoerceZFracRat()
      case _ => return null
    })

  private def anyCoercionRule76[G](
      source: Type[G],
      target: Type[G],
  ): Option[Coercion[G]] =
    Some((source, target) match {
      case (source: FloatType[G], TRational()) => CoerceFloatRat(source)
      case _ => return null
    })

  private def anyCoercionRule77[G](
      source: Type[G],
      target: Type[G],
  ): Option[Coercion[G]] =
    Some((source, target) match {
      case (
            source @ TFloat(exponentL, mantissaL),
            target @ TFloat(exponentR, mantissaR),
          ) if exponentL <= exponentR && mantissaL <= mantissaR =>
        CoerceIncreasePrecision(source, target)
      case _ => return null
    })

  private def anyCoercionRule78[G](
      source: Type[G],
      target: Type[G],
  ): Option[Coercion[G]] =
    Some((source, target) match {
      case (
            source @ TCFloat(exponentL, mantissaL),
            target @ TCFloat(exponentR, mantissaR),
          ) if exponentL <= exponentR && mantissaL <= mantissaR =>
        CoerceIncreasePrecision(source, target)
      case _ => return null
    })

  private def anyCoercionRule79[G](
      source: Type[G],
      target: Type[G],
  ): Option[Coercion[G]] =
    Some((source, target) match {
      case (source @ TCFloat(_, _), target @ TCFloat(_, _)) =>
        CoerceDecreasePrecision(source, target)
      case _ => return null
    })

  private def anyCoercionRule80[G](
      source: Type[G],
      target: Type[G],
  ): Option[Coercion[G]] =
    Some((source, target) match {
      // Allow to go from C float to normal float and C Int to Int
      case (
            source @ TCFloat(exponentL, mantissaL),
            target @ TFloat(exponentR, mantissaR),
          ) if exponentL == exponentR && mantissaL == mantissaR =>
        CoerceCFloatFloat(source, target)
      case _ => return null
    })

  private def anyCoercionRule81[G](
      source: Type[G],
      target: Type[G],
  ): Option[Coercion[G]] =
    Some((source, target) match {
      case (
            source @ TCFloat(exponentL, mantissaL),
            target @ TFloat(exponentR, mantissaR),
          ) if exponentL < exponentR && mantissaL < mantissaR =>
        val coercedCFloat = TCFloat[G](exponentR, mantissaR)
        CoercionSequence(Seq(
          CoerceIncreasePrecision(source, coercedCFloat),
          CoerceCFloatFloat(coercedCFloat, target),
        ))
      case _ => return null
    })

  private def anyCoercionRule82[G](
      source: Type[G],
      target: Type[G],
  ): Option[Coercion[G]] =
    Some((source, target) match {
      case (source @ TCFloat(_, _), target @ TFloat(exponentR, mantissaR)) =>
        val coercedCFloat = TCFloat[G](exponentR, mantissaR)
        CoercionSequence(Seq(
          CoerceDecreasePrecision(source, coercedCFloat),
          CoerceCFloatFloat(coercedCFloat, target),
        ))
      case _ => return null
    })

  private def anyCoercionRule83[G](
      source: Type[G],
      target: Type[G],
  ): Option[Coercion[G]] =
    Some((source, target) match {
      case (TCInt(), TInt()) => CoerceCIntInt(source)
      case _ => return null
    })

  private def anyCoercionRule84[G](
      source: Type[G],
      target: Type[G],
  ): Option[Coercion[G]] =
    Some((source, target) match {
      case (l @ TCInt(), TBool()) => CoerceCIntBool()
      case _ => return null
    })

  private def anyCoercionRule85[G](
      source: Type[G],
      target: Type[G],
  ): Option[Coercion[G]] =
    Some((source, target) match {
      case (TBool(), TCInt()) => CoerceBoolCInt(target)
      case _ => return null
    })

  private def anyCoercionRule86[G](
      source: Type[G],
      target: Type[G],
  ): Option[Coercion[G]] =
    Some((source, target) match {
      case (TCheckedInt(_, _), TInt()) => CoerceCheckedIntInt()
      case _ => return null
    })

  private def anyCoercionRule87[G](
      source: Type[G],
      target: Type[G],
  ): Option[Coercion[G]] =
    Some((source, target) match {
      case (LLVMTInt(_), TInt()) => CoerceLLVMIntInt()
      case _ => return null
    })

  private def anyCoercionRule88[G](
      source: Type[G],
      target: Type[G],
  ): Option[Coercion[G]] =
    Some((source, target) match {
      case (TInt(), LLVMTInt(_)) => CoerceIdentity(target)
      case _ => return null
    })

  private def anyCoercionRule89[G](
      source: Type[G],
      target: Type[G],
  ): Option[Coercion[G]] =
    Some((source, target) match {
      case (LLVMTInt(_), TBool()) => CoerceLLVMIntBool()
      case _ => return null
    })

  private def anyCoercionRule90[G](
      source: Type[G],
      target: Type[G],
  ): Option[Coercion[G]] =
    Some((source, target) match {
      case (l @ LLVMTFloat(_), TFloat(mantissa, exponent))
          if l.mantissa == mantissa && l.exponent == exponent =>
        CoerceIdentity(target)
      case _ => return null
    })

  private def anyCoercionRule91[G](
      source: Type[G],
      target: Type[G],
  ): Option[Coercion[G]] =
    Some((source, target) match {
      case (TFloat(mantissa, exponent), r @ LLVMTFloat(_))
          if r.mantissa == mantissa && r.exponent == exponent =>
        CoerceIdentity(target)
      case _ => return null
    })

  private def anyCoercionRule92[G](
      source: Type[G],
      target: Type[G],
  ): Option[Coercion[G]] =
    Some((source, target) match {
      case (TBoundedInt(gte, lt), TFraction()) if gte >= 1 && lt <= 2 =>
        CoerceBoundIntFrac()
      case _ => return null
    })

  private def anyCoercionRule93[G](
      source: Type[G],
      target: Type[G],
  ): Option[Coercion[G]] =
    Some((source, target) match {
      case (source @ TBoundedInt(gte, lt), TZFraction())
          if gte >= 0 && lt <= 2 =>
        CoerceBoundIntZFrac(source)
      case _ => return null
    })

  private def anyCoercionRule94[G](
      source: Type[G],
      target: Type[G],
  ): Option[Coercion[G]] =
    Some((source, target) match {
      case (source @ TBoundedInt(_, _), target: TFloat[G]) =>
        CoerceBoundIntFloat(source, target)
      case _ => return null
    })

  private def anyCoercionRule95[G](
      source: Type[G],
      target: Type[G],
  ): Option[Coercion[G]] =
    Some((source, target) match {
      case (source @ TBoundedInt(gte, lt), target @ TBoundedInt(t_gte, t_lt))
          if t_gte <= gte && t_lt >= lt =>
        CoerceWidenBound(source, target)
      case _ => return null
    })

  private def anyCoercionRule96[G](
      source: Type[G],
      target: Type[G],
  ): Option[Coercion[G]] =
    Some((source, target) match {
      case (source: TBoundedInt[G], target: TInt[G]) =>
        CoerceUnboundInt(source, target)
      case _ => return null
    })

  private def anyCoercionRule97[G](
      source: Type[G],
      target: Type[G],
  ): Option[Coercion[G]] =
    Some((source, target) match {
      case (source: TBoundedInt[G], TRational()) =>
        CoercionSequence(Seq(CoerceUnboundInt(source, TInt()), CoerceIntRat()))
      case _ => return null
    })

  private def anyCoercionRule98[G](
      source: Type[G],
      target: Type[G],
  ): Option[Coercion[G]] =
    Some((source, target) match {
      case (_: IntType[G], TRational()) => CoerceIntRat()
      case _ => return null
    })

  private def anyCoercionRule99[G](
      source: Type[G],
      target: Type[G],
  ): Option[Coercion[G]] =
    Some((source, target) match {
      case (source: TClass[G], target: TClassUnique[G])
          if source.cls == target.cls =>
        CoerceBetweenUniqueClass(source, target)
      case _ => return null
    })

  private def anyCoercionRule100[G](
      source: Type[G],
      target: Type[G],
  ): Option[Coercion[G]] =
    Some((source, target) match {
      case (source: TClassUnique[G], target: TClass[G])
          if source.cls == target.cls =>
        CoerceBetweenUniqueClass(source, target)
      case _ => return null
    })

  private def anyCoercionRule101[G](
      source: Type[G],
      target: Type[G],
  ): Option[Coercion[G]] =
    Some((source, target) match {
      case (source: TClass[G], target: TClass[G])
          if source.typeArgs.isEmpty && target.typeArgs.isEmpty &&
            source.transSupportArrows()
              .exists { case (_, supp) => supp.cls.decl == target.cls.decl } =>
        CoerceSupports(source.cls, target.cls)
      case _ => return null
    })

  private def anyCoercionRule102[G](
      source: Type[G],
      target: Type[G],
  ): Option[Coercion[G]] =
    Some((source, target) match {
      case (source: TClass[G], TAnyClass()) =>
        CoerceClassAnyClass(source.cls, source.typeArgs)
      case _ => return null
    })

  private def anyCoercionRule103[G](
      source: Type[G],
      target: Type[G],
  ): Option[Coercion[G]] =
    Some((source, target) match {
      case (source: TClassUnique[G], TAnyClass()) =>
        CoerceClassAnyClass(source.cls, Seq())
      case _ => return null
    })

  private def anyCoercionRule104[G](
      source: Type[G],
      target: Type[G],
  ): Option[Coercion[G]] =
    Some((source, target) match {
      case (
            source @ JavaTClass(sourceClass, Nil),
            target @ JavaTClass(targetClass, Nil),
          ) if sourceClass.decl.transSupportArrows(Set.empty).exists {
            case (_, supp) => supp == targetClass.decl
          } =>
        CoerceJavaSupports(sourceClass, targetClass)
      case _ => return null
    })

  private def anyCoercionRule105[G](
      source: Type[G],
      target: Type[G],
  ): Option[Coercion[G]] =
    Some((source, target) match {
      case (source @ JavaTClass(sourceClass, Nil), TAnyClass()) =>
        CoerceJavaClassAnyClass(sourceClass)
      case _ => return null
    })

  private def anyCoercionRule106[G](
      source: Type[G],
      target: Type[G],
  ): Option[Coercion[G]] =
    Some((source, target) match {
      case (source @ TUnion(ts), target) =>
        CoerceJoinUnion(
          ts.map(getAnyCoercion(_, target)).map {
            case Some(coercion) => coercion
            case None => return None
          },
          source.types,
          target,
        )
      case _ => return null
    })

  private def anyCoercionRule107[G](
      source: Type[G],
      target: Type[G],
  ): Option[Coercion[G]] =
    Some((source, target) match {
      case (source, target @ TUnion(ts)) =>
        return ts.map(getAnyCoercion(source, _)).zipWithIndex
          .collectFirst { case (Some(coercion), index) =>
            CoerceSelectUnion(coercion, source, target.types, index)
          }
      case _ => return null
    })

  private def anyCoercionRule108[G](
      source: Type[G],
      target: Type[G],
  ): Option[Coercion[G]] =
    Some((source, target) match {
      case (source @ TCFloat(_, _), TCInt()) => CoerceCFloatCInt(source)
      case _ => return null
    })

  private def anyCoercionRule109[G](
      source: Type[G],
      target: Type[G],
  ): Option[Coercion[G]] =
    Some((source, target) match {
      case (TCInt(), target @ TCFloat(_, _)) => CoerceCIntCFloat(target)
      case _ => return null
    })

  private def anyCoercionRule110[G](
      source: Type[G],
      target: Type[G],
  ): Option[Coercion[G]] =
    Some((source, target) match {
      case (source @ TCFloat(_, _), TInt()) =>
        CoercionSequence(Seq(CoerceCFloatCInt(source), CoerceCIntInt(TCInt())))
      case _ => return null
    })

  private def anyCoercionRule111[G](
      source: Type[G],
      target: Type[G],
  ): Option[Coercion[G]] =
    Some((source, target) match {
      case (TCInt(), target @ TFloat(exponent, mantissa)) =>
        val coercedCFloat = TCFloat[G](exponent, mantissa)
        CoercionSequence(Seq(
          CoerceCIntCFloat(coercedCFloat),
          CoerceCFloatFloat(coercedCFloat, target),
        ))
      case _ => return null
    })

  private def anyCoercionRule112[G](
      source: Type[G],
      target: Type[G],
  ): Option[Coercion[G]] =
    Some((source, target) match {
      case (CTFunction(_, _) | TVoid(), CTFunction(_, _) | TVoid()) =>
        // Function compatibility left unchecked
        CoerceIdentity(target)
      case _ => return null
    })

  private def anyCoercionRule113[G](
      source: Type[G],
      target: Type[G],
  ): Option[Coercion[G]] =
    Some((source, target) match {
      case (source @ CPrimitiveType(specs), target) =>
        specs.collectFirst { case spec: CSpecificationType[G] => spec } match {
          case Some(CSpecificationType(t)) =>
            CoercionSequence(Seq(
              CoerceCPrimitiveToCol(source, t),
              getAnyCoercion(t, target).getOrElse(return None),
            ))
          case None => return None
        }
      case _ => return null
    })

  private def anyCoercionRule114[G](
      source: Type[G],
      target: Type[G],
  ): Option[Coercion[G]] =
    Some((source, target) match {
      case (source, target @ CPrimitiveType(specs)) =>
        specs.collectFirst { case spec: CSpecificationType[G] => spec } match {
          case Some(CSpecificationType(t)) =>
            CoercionSequence(Seq(
              getAnyCoercion(source, t).getOrElse(return None),
              CoerceColToCPrimitive(t, target),
            ))
          case None => return None
        }
      case _ => return null
    })

  private def anyCoercionRule115[G](
      source: Type[G],
      target: Type[G],
  ): Option[Coercion[G]] =
    Some((source, target) match {
      case (source @ CPPPrimitiveType(specs), target) =>
        specs
          .collectFirst { case spec: CPPSpecificationType[G] => spec } match {
          case Some(CPPSpecificationType(t)) =>
            CoercionSequence(Seq(
              CoerceCPPPrimitiveToCol(source, t),
              getAnyCoercion(t, target).getOrElse(return None),
            ))
          case None => return None
        }
      case _ => return null
    })

  private def anyCoercionRule116[G](
      source: Type[G],
      target: Type[G],
  ): Option[Coercion[G]] =
    Some((source, target) match {
      case (source, target @ CPPPrimitiveType(specs)) =>
        specs
          .collectFirst { case spec: CPPSpecificationType[G] => spec } match {
          case Some(CPPSpecificationType(t)) =>
            CoercionSequence(Seq(
              getAnyCoercion(source, t).getOrElse(return None),
              CoerceColToCPPPrimitive(t, target),
            ))
          case None => return None
        }
      case _ => return null
    })

  private def anyCoercionRule117[G](
      source: Type[G],
      target: Type[G],
  ): Option[Coercion[G]] =
    Some((source, target) match {
      case (TPointer(TAny(), uniqueL), TPointer(any, uniqueR))
          if uniqueL == uniqueR =>
        CoerceIdentity(TPointer(any, uniqueR))
      case _ => return null
    })

  private def anyCoercionRule118[G](
      source: Type[G],
      target: Type[G],
  ): Option[Coercion[G]] =
    Some((source, target) match {
      case (TPointer(any, uniqueL), TPointer(TAny(), uniqueR))
          if uniqueL == uniqueR =>
        CoerceIdentity(TPointer(any, uniqueR))
      case _ => return null
    })

  private def anyCoercionRule119[G](
      source: Type[G],
      target: Type[G],
  ): Option[Coercion[G]] =
    Some((source, target) match {
      // Something with TVar?

      // Unsafe coercions
      case (TRational(), TZFraction()) => CoerceRatZFrac()
      case _ => return null
    })

  private def anyCoercionRule120[G](
      source: Type[G],
      target: Type[G],
  ): Option[Coercion[G]] =
    Some((source, target) match {
      case (TRational(), TFraction()) =>
        CoercionSequence(Seq(CoerceRatZFrac(), CoerceZFracFrac()))
      case _ => return null
    })

  private def anyCoercionRule121[G](
      source: Type[G],
      target: Type[G],
  ): Option[Coercion[G]] =
    Some((source, target) match {
      case (TZFraction(), TFraction()) => CoerceZFracFrac()
      case _ => return null
    })

  private def anyCoercionRule122[G](
      source: Type[G],
      target: Type[G],
  ): Option[Coercion[G]] =
    Some((source, target) match {
      case (_, _) => return None
      case _ => return null
    })

  def getPromotion[G](source: Type[G], target: Type[G]): Option[Coercion[G]] =
    getCoercion(source, target) match {
      case Some(coercion) if coercion.isPromoting => Some(coercion)
      case _ => None
    }

  def getAnyCCoercion[G](source: Type[G]): Option[(Coercion[G], Type[G])] =
    source match {
      case t: CPrimitiveType[G] =>
        t.specifiers.collectFirst { case spec: CSpecificationType[G] => spec }
          .map { case CSpecificationType(inner) =>
            (CoerceCPrimitiveToCol(t, inner), inner)
          }
      case _ => None
    }

  def chainCCoercion[G, T](
      source: CPrimitiveType[G],
      next: Type[G] => Option[(Coercion[G], T)],
  ): Option[(Coercion[G], T)] =
    getAnyCCoercion(source) match {
      case Some(inner) =>
        next(inner._2) match {
          case Some((coercion, finalType)) =>
            Some((CoercionSequence(Seq(coercion, inner._1)), finalType))
          case None => None
        }
      case None => None
    }

  def getAnyCPPCoercion[G](source: Type[G]): Option[(Coercion[G], Type[G])] =
    source match {
      case t: CPPPrimitiveType[G] =>
        t.specifiers.collectFirst { case spec: CPPSpecificationType[G] => spec }
          .map { case CPPSpecificationType(inner) =>
            (CoerceCPPPrimitiveToCol(t, inner), inner)
          }
      case _ => None
    }

  def chainCPPCoercion[G, T](
      source: CPPPrimitiveType[G],
      next: Type[G] => Option[(Coercion[G], T)],
  ): Option[(Coercion[G], T)] =
    getAnyCPPCoercion(source) match {
      case Some(inner) =>
        next(inner._2) match {
          case Some((coercion, finalType)) =>
            Some((CoercionSequence(Seq(coercion, inner._1)), finalType))
          case None => None
        }
      case None => None
    }

  def getAnySeqCoercion[G](source: Type[G]): Option[(Coercion[G], TSeq[G])] =
    source match {
      case t: CPrimitiveType[G] => chainCCoercion(t, getAnySeqCoercion)
      case t: CPPPrimitiveType[G] => chainCPPCoercion(t, getAnySeqCoercion)
      case t: TConst[G] =>
        getAnySeqCoercion(t.inner).map { case (c, res) =>
          (CoercionSequence(Seq(CoerceFromConst(t.inner), c)), res)
        }
      case t: TSeq[G] => Some((CoerceIdentity(source), t))
      case _ => None
    }

  def getAnySetCoercion[G](source: Type[G]): Option[(Coercion[G], TSet[G])] =
    source match {
      case t: CPrimitiveType[G] => chainCCoercion(t, getAnySetCoercion)
      case t: CPPPrimitiveType[G] => chainCPPCoercion(t, getAnySetCoercion)
      case t: TConst[G] =>
        getAnySetCoercion(t.inner).map { case (c, res) =>
          (CoercionSequence(Seq(CoerceFromConst(t.inner), c)), res)
        }
      case t: TSet[G] => Some((CoerceIdentity(source), t))
      case _ => None
    }

  def getAnyVectorCoercion[G](
      source: Type[G]
  ): Option[(Coercion[G], TVector[G])] =
    source match {
      case t: CPrimitiveType[G] => chainCCoercion(t, getAnyVectorCoercion)
      case t: CPPPrimitiveType[G] => chainCPPCoercion(t, getAnyVectorCoercion)
      case t: TConst[G] =>
        getAnyVectorCoercion(t.inner).map { case (c, res) =>
          (CoercionSequence(Seq(CoerceFromConst(t.inner), c)), res)
        }
      case t: CTVector[G] =>
        Some((
          CoerceCVectorVector(t.intSize, t.innerType),
          TVector(t.intSize, t.innerType)(),
        ))
      case t: TOpenCLVector[G] =>
        Some((
          CoerceCVectorVector(t.size, t.innerType),
          TVector(t.size, t.innerType)(),
        ))
      case t: TVector[G] => Some((CoerceIdentity(source), t))
      case _ => None
    }

  def getAnyBagCoercion[G](source: Type[G]): Option[(Coercion[G], TBag[G])] =
    source match {
      case t: CPrimitiveType[G] => chainCCoercion(t, getAnyBagCoercion)
      case t: CPPPrimitiveType[G] => chainCPPCoercion(t, getAnyBagCoercion)
      case t: TConst[G] =>
        getAnyBagCoercion(t.inner).map { case (c, res) =>
          (CoercionSequence(Seq(CoerceFromConst(t.inner), c)), res)
        }
      case t: TBag[G] => Some((CoerceIdentity(source), t))
      case _ => None
    }

  def getAnySizedCoercion[G](
      source: Type[G]
  ): Option[(Coercion[G], SizedType[G])] =
    source match {
      case t: CPrimitiveType[G] => chainCCoercion(t, getAnySizedCoercion)
      case t: CPPPrimitiveType[G] => chainCPPCoercion(t, getAnySizedCoercion)
      case t: TConst[G] =>
        getAnySizedCoercion(t.inner).map { case (c, res) =>
          (CoercionSequence(Seq(CoerceFromConst(t.inner), c)), res)
        }
      case t: TSeq[G] => Some((CoerceIdentity(source), t))
      case t: TSet[G] => Some((CoerceIdentity(source), t))
      case t: TBag[G] => Some((CoerceIdentity(source), t))
      case t: TMap[G] => Some((CoerceIdentity(source), t))
      case _ => None
    }

  def getAnyPointerCoercion[G](
      source: Type[G]
  ): Option[(Coercion[G], PointerType[G])] =
    source match {
      case t: TConst[G] =>
        getAnyPointerCoercion(t.inner).map { case (c, res) =>
          (CoercionSequence(Seq(CoerceFromConst(t.inner), c)), res)
        }
      case t: TUnique[G] =>
        getAnyPointerCoercion(t.inner).map { case (c, res) =>
          (CoercionSequence(Seq(CoerceFromUnique(t.inner, t.unique), c)), res)
        }
      case t: CPrimitiveType[G] => chainCCoercion(t, getAnyPointerCoercion)
      case t: PointerType[G] => Some((CoerceIdentity(source), t))
      case t: CTPointer[G] =>
        Some((CoerceIdentity(source), TPointer(t.innerType, None)))
      case t: CTArray[G] =>
        Some((
          CoerceCArrayPointer(t.innerMostType),
          TPointer(t.innerMostType, None),
        ))
      case t: CPPPrimitiveType[G] => chainCPPCoercion(t, getAnyPointerCoercion)
      case t: CPPTArray[G] =>
        Some((CoerceCPPArrayPointer(t.innerType), TPointer(t.innerType, None)))
      case LLVMTPointer(None) =>
        Some((CoerceIdentity(source), TPointer[G](TVoid(), None)))
      case LLVMTPointer(Some(innerType)) =>
        Some((CoerceIdentity(source), TPointer(innerType, None)))
      case LLVMTArray(numElements, innerType) if numElements > 0 =>
        Some((CoerceIdentity(source), TPointer(innerType, None)))
      case TPointerArray(element, dimensions, unique) =>
        Some((
          CoercePointerArrayPointer(element, dimensions.length, unique),
          TPointer(element, unique),
        ))
      case TConstPointerArray(element, dimensions) =>
        Some((
          CoerceConstPointerArrayPointer(element, dimensions.length),
          TConstPointer(element),
        ))
      case TNonNullPointerArray(element, dimensions, unique) =>
        Some((
          CoercePointerArrayPointer(element, dimensions.length, unique),
          TPointer(element, unique),
        ))
      case TNonNullConstPointerArray(element, dimensions) =>
        Some((
          CoerceConstPointerArrayPointer(element, dimensions.length),
          TConstPointer(element),
        ))
      case _: TNull[G] =>
        val t = TPointer[G](TAnyValue(), None)
        Some((CoerceNullPointer(t), t))
      case _ => None
    }

  def firstElementIsType[G](aggregate: Type[G], innerType: Type[G]): Boolean =
    aggregate match {
      case aggregate if getAnyCoercion(aggregate, innerType).isDefined => true
      case clazz: TByValueClass[G] =>
        clazz.cls.decl.decls.collectFirst { case field: InstanceField[G] =>
          firstElementIsType(field.t, innerType)
        }.getOrElse(false)
      case TArray(element) => firstElementIsType(element, innerType)
      case sType: LLVMTStruct[G] =>
        firstElementIsType(sType.ref.decl.elements.head.t, innerType)
      case LLVMTArray(numElements, elementType) =>
        numElements > 0 && firstElementIsType(elementType, innerType)
      case LLVMTVector(_, _) => false // TODO: Should this be possible?
      case _ => false
    }

  def getAnyCArrayCoercion[G](
      source: Type[G]
  ): Option[(Coercion[G], CTArray[G])] =
    source match {
      case t: CPrimitiveType[G] => chainCCoercion(t, getAnyCArrayCoercion)
      case t: TConst[G] =>
        getAnyCArrayCoercion(t.inner).map { case (c, res) =>
          (CoercionSequence(Seq(CoerceFromConst(t.inner), c)), res)
        }
      case t: CTArray[G] => Some((CoerceIdentity(source), t))
      case _ => None
    }

  def getAnyCPPArrayCoercion[G](
      source: Type[G]
  ): Option[(Coercion[G], CPPTArray[G])] =
    source match {
      case t: CPPPrimitiveType[G] => chainCPPCoercion(t, getAnyCPPArrayCoercion)
      case t: TConst[G] =>
        getAnyCPPArrayCoercion(t.inner).map { case (c, res) =>
          (CoercionSequence(Seq(CoerceFromConst(t.inner), c)), res)
        }
      case t: CPPTArray[G] => Some((CoerceIdentity(source), t))
      case _ => None
    }

  def getAnyArrayCoercion[G](
      source: Type[G]
  ): Option[(Coercion[G], TArray[G])] =
    source match {
      case t: CPrimitiveType[G] => chainCCoercion(t, getAnyArrayCoercion)
      case t: CPPPrimitiveType[G] => chainCPPCoercion(t, getAnyArrayCoercion)
      case t: TConst[G] =>
        getAnyArrayCoercion(t.inner).map { case (c, res) =>
          (CoercionSequence(Seq(CoerceFromConst(t.inner), c)), res)
        }
      case acc: SYCLTAccessor[G] =>
        Some((
          CoerceIdentity(source),
          FuncTools.repeat(TArray[G](_), acc.dimCount, acc.typ)
            .asInstanceOf[TArray[G]],
        ))
      case acc: SYCLTLocalAccessor[G] =>
        Some((
          CoerceIdentity(source),
          FuncTools.repeat(TArray[G](_), acc.dimCount, acc.typ)
            .asInstanceOf[TArray[G]],
        ))
      case t: TArray[G] => Some((CoerceIdentity(source), t))
      case _: TNull[G] =>
        val t = TArray[G](TAnyValue())
        Some((CoerceNullArray(t), t))
      case _ => None
    }

  def getAnyMatrixArrayCoercion[G](
      source: Type[G]
  ): Option[(Coercion[G], TArray[G])] =
    source match {
      case t: CPrimitiveType[G] => chainCCoercion(t, getAnyMatrixArrayCoercion)
      case t: TConst[G] =>
        getAnyMatrixArrayCoercion(t.inner).map { case (c, res) =>
          (CoercionSequence(Seq(CoerceFromConst(t.inner), c)), res)
        }
      case t: CPPPrimitiveType[G] =>
        chainCPPCoercion(t, getAnyMatrixArrayCoercion)
      case acc: SYCLTAccessor[G] if acc.dimCount >= 2 =>
        Some((
          CoerceIdentity(source),
          FuncTools.repeat(TArray[G](_), acc.dimCount, acc.typ)
            .asInstanceOf[TArray[G]],
        ))
      case acc: SYCLTLocalAccessor[G] if acc.dimCount >= 2 =>
        Some((
          CoerceIdentity(source),
          FuncTools.repeat(TArray[G](_), acc.dimCount, acc.typ)
            .asInstanceOf[TArray[G]],
        ))
      case t @ TArray(TArray(_)) => Some((CoerceIdentity(source), t))
      case TArray(TNull()) => Some(???)
      case TNull() =>
        val t = TArray[G](TArray[G](TAnyValue()))
        Some((CoerceNullArray(t), t))
      case _ => None
    }

  def getAnyOptionCoercion[G](
      source: Type[G]
  ): Option[(Coercion[G], TOption[G])] =
    source match {
      case t: CPrimitiveType[G] => chainCCoercion(t, getAnyOptionCoercion)
      case t: CPPPrimitiveType[G] => chainCPPCoercion(t, getAnyOptionCoercion)
      case t: TConst[G] =>
        getAnyOptionCoercion(t.inner).map { case (c, res) =>
          (CoercionSequence(Seq(CoerceFromConst(t.inner), c)), res)
        }
      case t: TOption[G] => Some((CoerceIdentity(source), t))
      case _ => None
    }

  def getAnyMapCoercion[G](source: Type[G]): Option[(Coercion[G], TMap[G])] =
    source match {
      case t: CPrimitiveType[G] => chainCCoercion(t, getAnyMapCoercion)
      case t: CPPPrimitiveType[G] => chainCPPCoercion(t, getAnyMapCoercion)
      case t: TConst[G] =>
        getAnyMapCoercion(t.inner).map { case (c, res) =>
          (CoercionSequence(Seq(CoerceFromConst(t.inner), c)), res)
        }
      case t: TMap[G] => Some((CoerceIdentity(source), t))
      case _ => None
    }

  def getAnyTupleCoercion[G](
      source: Type[G]
  ): Option[(Coercion[G], TTuple[G])] =
    source match {
      case t: CPrimitiveType[G] => chainCCoercion(t, getAnyTupleCoercion)
      case t: CPPPrimitiveType[G] => chainCPPCoercion(t, getAnyTupleCoercion)
      case t: TConst[G] =>
        getAnyTupleCoercion(t.inner).map { case (c, res) =>
          (CoercionSequence(Seq(CoerceFromConst(t.inner), c)), res)
        }
      case t: TTuple[G] => Some((CoerceIdentity(source), t))
      case _ => None
    }

  def getAnyMatrixCoercion[G](
      source: Type[G]
  ): Option[(Coercion[G], TMatrix[G])] =
    source match {
      case t: CPrimitiveType[G] => chainCCoercion(t, getAnyMatrixCoercion)
      case t: CPPPrimitiveType[G] => chainCPPCoercion(t, getAnyMatrixCoercion)
      case t: TConst[G] =>
        getAnyMatrixCoercion(t.inner).map { case (c, res) =>
          (CoercionSequence(Seq(CoerceFromConst(t.inner), c)), res)
        }
      case t: TMatrix[G] => Some((CoerceIdentity(source), t))
      case _ => None
    }

  def getAnyModelCoercion[G](
      source: Type[G]
  ): Option[(Coercion[G], TModel[G])] =
    source match {
      case t: CPrimitiveType[G] => chainCCoercion(t, getAnyModelCoercion)
      case t: CPPPrimitiveType[G] => chainCPPCoercion(t, getAnyModelCoercion)
      case t: TConst[G] =>
        getAnyModelCoercion(t.inner).map { case (c, res) =>
          (CoercionSequence(Seq(CoerceFromConst(t.inner), c)), res)
        }
      case t: TModel[G] => Some((CoerceIdentity(source), t))
      case _ => None
    }

  def getAnyClassCoercion[G](
      source: Type[G]
  ): Option[(Coercion[G], TClass[G])] =
    source match {
      case t: CPrimitiveType[G] => chainCCoercion(t, getAnyClassCoercion)
      case t: CPPPrimitiveType[G] => chainCPPCoercion(t, getAnyClassCoercion)
      case t: TConst[G] =>
        getAnyClassCoercion(t.inner).map { case (c, res) =>
          (CoercionSequence(Seq(CoerceFromConst(t.inner), c)), res)
        }
      case t: TClass[G] => Some((CoerceIdentity(source), t))
      case t: TClassUnique[G] => Some((CoerceIdentity(source), t.innerT))
      case t: TUnion[G] =>
        val superType = Types.leastCommonSuperType(t.types)
        getAnyClassCoercion(superType) match {
          case Some((coercion, target)) =>
            val joinedCoercion = CoercionSequence(Seq(
              CoerceJoinUnion(
                t.types.map(getCoercion(_, superType).get),
                t.types,
                superType,
              ),
              coercion,
            ))
            Some((joinedCoercion, target))
          case None => None
        }

      case _ => None
    }

  def getAnyEitherCoercion[G](
      source: Type[G]
  ): Option[(Coercion[G], TEither[G])] =
    source match {
      case t: CPrimitiveType[G] => chainCCoercion(t, getAnyEitherCoercion)
      case t: CPPPrimitiveType[G] => chainCPPCoercion(t, getAnyEitherCoercion)
      case t: TConst[G] =>
        getAnyEitherCoercion(t.inner).map { case (c, res) =>
          (CoercionSequence(Seq(CoerceFromConst(t.inner), c)), res)
        }
      case t: TEither[G] => Some((CoerceIdentity(source), t))
      case _ => None
    }

  def getAnyBitvecCoercion[G](
      source: Type[G]
  ): Option[(Coercion[G], TSmtlibBitVector[G])] =
    source match {
      case t: CPrimitiveType[G] => chainCCoercion(t, getAnyBitvecCoercion)
      case t: CPPPrimitiveType[G] => chainCPPCoercion(t, getAnyBitvecCoercion)
      case t: TConst[G] =>
        getAnyBitvecCoercion(t.inner).map { case (c, res) =>
          (CoercionSequence(Seq(CoerceFromConst(t.inner), c)), res)
        }
      case t: TSmtlibBitVector[G] => Some((CoerceIdentity(source), t))
      case _ => None
    }

  def getAnySmtlibFloatCoercion[G](
      source: Type[G]
  ): Option[(Coercion[G], TSmtlibFloatingPoint[G])] =
    source match {
      case t: CPrimitiveType[G] => chainCCoercion(t, getAnySmtlibFloatCoercion)
      case t: CPPPrimitiveType[G] =>
        chainCPPCoercion(t, getAnySmtlibFloatCoercion)
      case t: TConst[G] =>
        getAnySmtlibFloatCoercion(t.inner).map { case (c, res) =>
          (CoercionSequence(Seq(CoerceFromConst(t.inner), c)), res)
        }
      case t: TSmtlibFloatingPoint[G] => Some((CoerceIdentity(source), t))
      case _ => None
    }

  def getAnySmtlibArrayCoercion[G](
      source: Type[G]
  ): Option[(Coercion[G], TSmtlibArray[G])] =
    source match {
      case t: CPrimitiveType[G] => chainCCoercion(t, getAnySmtlibArrayCoercion)
      case t: CPPPrimitiveType[G] =>
        chainCPPCoercion(t, getAnySmtlibArrayCoercion)
      case t: TConst[G] =>
        getAnySmtlibArrayCoercion(t.inner).map { case (c, res) =>
          (CoercionSequence(Seq(CoerceFromConst(t.inner), c)), res)
        }
      case t: TSmtlibArray[G] => Some((CoerceIdentity(source), t))
      case _ => None
    }

  def getAnySmtlibSeqCoercion[G](
      source: Type[G]
  ): Option[(Coercion[G], TSmtlibSeq[G])] =
    source match {
      case t: CPrimitiveType[G] => chainCCoercion(t, getAnySmtlibSeqCoercion)
      case t: CPPPrimitiveType[G] =>
        chainCPPCoercion(t, getAnySmtlibSeqCoercion)
      case t: TConst[G] =>
        getAnySmtlibSeqCoercion(t.inner).map { case (c, res) =>
          (CoercionSequence(Seq(CoerceFromConst(t.inner), c)), res)
        }
      case t: TSmtlibSeq[G] => Some((CoerceIdentity(source), t))
      case _ => None
    }

  @tailrec
  private def unwrapCArray[G](element: Type[G]): Type[G] =
    element match {
      case CTArray(_, element) => unwrapCArray(element)
      case _ => element
    }
}
