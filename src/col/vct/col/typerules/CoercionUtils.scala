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

  // Coercions are looked up in three steps: firstCoercions (the rules that come before everything
  // else), then the rules for the specific source type (the source type dispatches, with one virtual call
  // through the generated TypeCoercionVisitor, to its method below), then lastCoercions (the rules that
  // apply to every source type). Each step returns null when none of its rules match.
  def getAnyCoercion[G](
      source: Type[G],
      target: Type[G],
  ): Option[Coercion[G]] = {
    val first = firstCoercions(source, target)
    if (first ne null)
      return first
    val specific = source.anyCoercionVisit(this, target)
    if (specific ne null)
      return specific
    lastCoercions(source, target)
  }

  private def firstCoercions[G](
      source: Type[G],
      target: Type[G],
  ): Option[Coercion[G]] =
    Some((source, target) match {
      case (_, _: TNotAValue[_]) => return None
      case (source, target) if source == target =>
        return Some(CoerceIdentity(source))
      case (TNothing(), _) => CoerceNothingSomething(target)
      case (_, TAny()) if !source.isInstanceOf[TNotAValue[_]] =>
        CoerceSomethingAny(source)
      case _ => return null
    })

  // The rules that apply to every source type. The last one matches everything.
  private def lastCoercions[G](
      source: Type[G],
      target: Type[G],
  ): Option[Coercion[G]] =
    Some((source, target) match {
      case (source, TUnique(inner, unique)) =>
        return uniqueCoercion(inner, unique, source, toUnique = true)
      case (t, s: CTStructUnique[G])
          if C.stripUniqueType(t) == C.stripUniqueType(s) =>
        CoerceBetweenUniqueStruct(t, s)
      case (source, TConst(inner)) =>
        return constCoercion(inner, source, toConst = true)
      case (_, TAnyValue()) => CoerceSomethingAnyValue(source)
      case (source, target: TUnion[G]) =>
        return unionCoercion(target, source, toUnion = true)
      case (source, target: CPrimitiveType[G]) =>
        return cPrimitiveCoercion(target, source, toPrimitive = true)
      case (source, target: CPPPrimitiveType[G]) =>
        return cppPrimitiveCoercion(target, source, toPrimitive = true)
      case (_, _) => return None
    })

  // Coercions to and from a type that wraps another (unique, const, union, C/C++ primitive): one
  // method per wrapper, where `to...` says whether the wrapper is the target (true) or the source.

  /** The coercion between `other` and `inner` (in the direction given by toWrapper), followed or
    * preceded by `step`, the coercion that adds or removes the wrapper.
    */
  private def throughWrapper[G](
      inner: Type[G],
      other: Type[G],
      step: Coercion[G],
      toWrapper: Boolean,
  ): Option[Coercion[G]] =
    if (inner == other)
      Some(step)
    else if (toWrapper)
      getAnyCoercion(other, inner).map(c => CoercionSequence(Seq(c, step)))
    else
      getAnyCoercion(inner, other).map(c => CoercionSequence(Seq(step, c)))

  private def uniqueCoercion[G](
      inner: Type[G],
      unique: BigInt,
      other: Type[G],
      toUnique: Boolean,
  ): Option[Coercion[G]] =
    throughWrapper(
      inner,
      other,
      if (toUnique) CoerceToUnique(inner, unique) else CoerceFromUnique(inner, unique),
      toUnique,
    )

  private def constCoercion[G](
      inner: Type[G],
      other: Type[G],
      toConst: Boolean,
  ): Option[Coercion[G]] = {
    if (inner == other)
      inner match {
        case _: TRef[G] => return None
        case _: PrimitiveType[G] =>
        case _: CompositeType[G] =>
        case _ => return None
      }
    throughWrapper(
      inner,
      other,
      if (toConst) CoerceToConst(inner) else CoerceFromConst(inner),
      toConst,
    )
  }

  private def unionCoercion[G](
      union: TUnion[G],
      other: Type[G],
      toUnion: Boolean,
  ): Option[Coercion[G]] =
    if (toUnion)
      union.types.map(getAnyCoercion(other, _)).zipWithIndex.collectFirst {
        case (Some(coercion), index) =>
          CoerceSelectUnion(coercion, other, union.types, index)
      }
    else
      Some(CoerceJoinUnion(
        union.types.map(getAnyCoercion(_, other)).map {
          case Some(coercion) => coercion
          case None => return None
        },
        union.types,
        other,
      ))

  private def cPrimitiveCoercion[G](
      primitive: CPrimitiveType[G],
      other: Type[G],
      toPrimitive: Boolean,
  ): Option[Coercion[G]] =
    primitive.specifiers.collectFirst { case spec: CSpecificationType[G] => spec } match {
      case Some(CSpecificationType(t)) =>
        if (toPrimitive)
          getAnyCoercion(other, t)
            .map(c => CoercionSequence(Seq(c, CoerceColToCPrimitive(t, primitive))))
        else
          getAnyCoercion(t, other)
            .map(c => CoercionSequence(Seq(CoerceCPrimitiveToCol(primitive, t), c)))
      case None => None
    }

  private def cppPrimitiveCoercion[G](
      primitive: CPPPrimitiveType[G],
      other: Type[G],
      toPrimitive: Boolean,
  ): Option[Coercion[G]] =
    primitive.specifiers.collectFirst { case spec: CPPSpecificationType[G] => spec } match {
      case Some(CPPSpecificationType(t)) =>
        if (toPrimitive)
          getAnyCoercion(other, t)
            .map(c => CoercionSequence(Seq(c, CoerceColToCPPPrimitive(t, primitive))))
        else
          getAnyCoercion(t, other)
            .map(c => CoercionSequence(Seq(CoerceCPPPrimitiveToCol(primitive, t), c)))
      case None => None
    }

  // Rules for one source type are written directly in the method for that type; rules that apply to
  // several source types are the methods below, called from those types' methods.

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

  private def anyCoercionRule76[G](
      source: Type[G],
      target: Type[G],
  ): Option[Coercion[G]] =
    Some((source, target) match {
      case (source: FloatType[G], TRational()) => CoerceFloatRat(source)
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

  override def anyCoercionFromTNotAValue[G](
      source: TNotAValue[G],
      target: Type[G],
  ): Option[Coercion[G]] = {
    Some((source, target) match {
      case (_: TNotAValue[_], _) => return None
      case _ => return null
    })
  }

  override def anyCoercionFromTUnion[G](
      source: TUnion[G],
      target: Type[G],
  ): Option[Coercion[G]] = {
    Some((source, target) match {
      case (source: TUnion[G], target) =>
        return unionCoercion(source, target, toUnion = false)
      case _ => return null
    })
  }

  override def anyCoercionFromTArray[G](
      source: TArray[G],
      target: Type[G],
  ): Option[Coercion[G]] = null

  override def anyCoercionFromTPointerArray[G](
      source: TPointerArray[G],
      target: Type[G],
  ): Option[Coercion[G]] = {
    var r: Option[Coercion[G]] = null
    Some((source, target) match {
      case _ if { r = anyCoercionRule42(source, target); r ne null } => return r
      case _ if { r = anyCoercionRule57(source, target); r ne null } => return r
      case _ if { r = anyCoercionRule58(source, target); r ne null } => return r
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
  }

  override def anyCoercionFromTNonNullPointerArray[G](
      source: TNonNullPointerArray[G],
      target: Type[G],
  ): Option[Coercion[G]] = {
    var r: Option[Coercion[G]] = null
    Some((source, target) match {
      case _ if { r = anyCoercionRule42(source, target); r ne null } => return r
      case _ if { r = anyCoercionRule57(source, target); r ne null } => return r
      case _ if { r = anyCoercionRule58(source, target); r ne null } => return r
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
  }

  override def anyCoercionFromTConstPointerArray[G](
      source: TConstPointerArray[G],
      target: Type[G],
  ): Option[Coercion[G]] = {
    var r: Option[Coercion[G]] = null
    Some((source, target) match {
      case _ if { r = anyCoercionRule42(source, target); r ne null } => return r
      case _ if { r = anyCoercionRule57(source, target); r ne null } => return r
      case _ if { r = anyCoercionRule58(source, target); r ne null } => return r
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
  }

  override def anyCoercionFromTNonNullConstPointerArray[G](
      source: TNonNullConstPointerArray[G],
      target: Type[G],
  ): Option[Coercion[G]] = {
    var r: Option[Coercion[G]] = null
    Some((source, target) match {
      case _ if { r = anyCoercionRule42(source, target); r ne null } => return r
      case _ if { r = anyCoercionRule57(source, target); r ne null } => return r
      case _ if { r = anyCoercionRule58(source, target); r ne null } => return r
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
  }

  override def anyCoercionFromTPointerBlock[G](
      source: TPointerBlock[G],
      target: Type[G],
  ): Option[Coercion[G]] = null

  override def anyCoercionFromTType[G](
      source: TType[G],
      target: Type[G],
  ): Option[Coercion[G]] = {
    Some((source, target) match {
      case (TType(innerSource), TType(innerTarget)) =>
        CoerceMapType(
          getAnyCoercion(innerSource, innerTarget).getOrElse(return None),
          innerSource,
          innerTarget,
        )
      case _ => return null
    })
  }

  override def anyCoercionFromTVar[G](
      source: TVar[G],
      target: Type[G],
  ): Option[Coercion[G]] = null

  override def anyCoercionFromTConst[G](
      source: TConst[G],
      target: Type[G],
  ): Option[Coercion[G]] = {
    Some((source, target) match {
      case (TConst(source), TConst(target)) =>
        getAnyCoercion(source, target).getOrElse(return None)
      case (TConst(inner), target) =>
        return constCoercion(inner, target, toConst = false)
      case _ => return null
    })
  }

  override def anyCoercionFromTUnique[G](
      source: TUnique[G],
      target: Type[G],
  ): Option[Coercion[G]] = {
    Some((source, target) match {
      case (TUnique(source, si), TUnique(target, ti)) =>
        val coercion = getAnyCoercion(source, target).getOrElse(return None)
        if (si == ti) { coercion }
        else { CoerceBetweenUnique(si, ti, coercion) }
      case (TUnique(inner, unique), target) =>
        return uniqueCoercion(inner, unique, target, toUnique = false)
      case _ => return null
    })
  }

  override def anyCoercionFromCTStructUnique[G](
      source: CTStructUnique[G],
      target: Type[G],
  ): Option[Coercion[G]] = {
    Some((source, target) match {
      case (t: CTStructUnique[G], s)
          if C.stripUniqueType(t) == C.stripUniqueType(s) =>
        CoerceBetweenUniqueStruct(t, s)
      case _ => return null
    })
  }

  override def anyCoercionFromTPointer[G](
      source: TPointer[G],
      target: Type[G],
  ): Option[Coercion[G]] = {
    var r: Option[Coercion[G]] = null
    Some((source, target) match {
      case _ if { r = anyCoercionRule41(source, target); r ne null } => return r
      case (s @ TPointer(innerLeft, uniqueL), t @ TPointer(innerRight, uniqueR))
          if uniqueL == uniqueR =>
        getPointerCoercion(s, t, innerLeft, innerRight).getOrElse(return None)
      case (s @ TPointer(innerLeft, None), t @ CTPointer(innerRight)) =>
        getPointerCoercion(s, t, innerLeft, innerRight).getOrElse(return None)
      case _ if { r = anyCoercionRule60(source, target); r ne null } => return r
      case (
            TPointer(elementL, uniqueL),
            TPointerArray(elementR, dimensions, uniqueR),
          ) if uniqueL == uniqueR && dimensions.length == 1 =>
        CoercionSequence(Seq(
          getPointerCoercion(source, target, elementL, elementR)
            .getOrElse(return None),
          CoercePointerPointerArray(elementL, dimensions, uniqueL),
        ))
      case _ if { r = anyCoercionRule64(source, target); r ne null } => return r
      case _ if { r = anyCoercionRule65(source, target); r ne null } => return r
      case (TPointer(TAny(), uniqueL), TPointer(any, uniqueR))
          if uniqueL == uniqueR =>
        CoerceIdentity(TPointer(any, uniqueR))
      case (TPointer(any, uniqueL), TPointer(TAny(), uniqueR))
          if uniqueL == uniqueR =>
        CoerceIdentity(TPointer(any, uniqueR))
      case _ => return null
    })
  }

  override def anyCoercionFromTNonNullPointer[G](
      source: TNonNullPointer[G],
      target: Type[G],
  ): Option[Coercion[G]] = {
    var r: Option[Coercion[G]] = null
    Some((source, target) match {
      case _ if { r = anyCoercionRule41(source, target); r ne null } => return r
      case (TNonNullPointer(innerType, uniqueL), TPointer(element, uniqueR))
          if uniqueL == uniqueR && innerType == element =>
        CoerceNonNullPointer(target)
      case (TNonNullPointer(a, uniqueL), TNonNullPointer(b, uniqueR))
          if uniqueL == uniqueR && getAnyCoercion(a, b).isDefined =>
        CoerceIdentity(target)
      case (TNonNullPointer(_, _), TNonNullPointer(TVoid(), _)) =>
        CoerceIdentity(target)
      case (TNonNullPointer(TVoid(), _), TNonNullPointer(_, _)) =>
        CoerceIdentity(target)
      case _ if { r = anyCoercionRule60(source, target); r ne null } => return r
      case _ if { r = anyCoercionRule64(source, target); r ne null } => return r
      case _ if { r = anyCoercionRule65(source, target); r ne null } => return r
      // Below two cases are for AddrOf struct fields which return unique non-null pointers before the TUnique qualifier is removed by the TypeQualifierCoercion
      case (
            s @ TNonNullPointer(a, Some(uniqueA)),
            t @ TPointer(TUnique(b, uniqueB), None),
          ) if uniqueA == uniqueB =>
        getPointerCoercion(s, t, a, b).getOrElse(return None)
      case (
            s @ TNonNullPointer(a, Some(uniqueA)),
            t @ CTPointer(TUnique(b, uniqueB)),
          ) if uniqueA == uniqueB =>
        getPointerCoercion(s, t, a, b).getOrElse(return None)
      case _ => return null
    })
  }

  override def anyCoercionFromTConstPointer[G](
      source: TConstPointer[G],
      target: Type[G],
  ): Option[Coercion[G]] = {
    var r: Option[Coercion[G]] = null
    Some((source, target) match {
      case _ if { r = anyCoercionRule41(source, target); r ne null } => return r
      case _ if { r = anyCoercionRule60(source, target); r ne null } => return r
      case _ if { r = anyCoercionRule64(source, target); r ne null } => return r
      case _ if { r = anyCoercionRule65(source, target); r ne null } => return r
      case _ => return null
    })
  }

  override def anyCoercionFromTNonNullConstPointer[G](
      source: TNonNullConstPointer[G],
      target: Type[G],
  ): Option[Coercion[G]] = {
    var r: Option[Coercion[G]] = null
    Some((source, target) match {
      case _ if { r = anyCoercionRule41(source, target); r ne null } => return r
      case (TNonNullConstPointer(innerType), TConstPointer(element))
          if innerType == element =>
        CoerceNonNullPointer(target)
      case _ if { r = anyCoercionRule60(source, target); r ne null } => return r
      case _ if { r = anyCoercionRule64(source, target); r ne null } => return r
      case _ if { r = anyCoercionRule65(source, target); r ne null } => return r
      case _ => return null
    })
  }

  override def anyCoercionFromTSeq[G](
      source: TSeq[G],
      target: Type[G],
  ): Option[Coercion[G]] = {
    Some((source, target) match {
      case (TSeq(innerSource), TSeq(innerTarget)) =>
        CoerceMapSeq(
          getAnyCoercion(innerSource, innerTarget).getOrElse(return None),
          innerSource,
          innerTarget,
        )
      case _ => return null
    })
  }

  override def anyCoercionFromTSet[G](
      source: TSet[G],
      target: Type[G],
  ): Option[Coercion[G]] = {
    Some((source, target) match {
      case (TSet(innerSource), TSet(innerTarget)) =>
        CoerceMapSet(
          getPromotion(innerSource, innerTarget).getOrElse(return None),
          innerSource,
          innerTarget,
        )
      case _ => return null
    })
  }

  override def anyCoercionFromTBag[G](
      source: TBag[G],
      target: Type[G],
  ): Option[Coercion[G]] = {
    Some((source, target) match {
      case (TBag(innerSource), TBag(innerTarget)) =>
        CoerceMapBag(
          getPromotion(innerSource, innerTarget).getOrElse(return None),
          innerSource,
          innerTarget,
        )
      case _ => return null
    })
  }

  override def anyCoercionFromTMap[G](
      source: TMap[G],
      target: Type[G],
  ): Option[Coercion[G]] = {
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
  }

  override def anyCoercionFromTOption[G](
      source: TOption[G],
      target: Type[G],
  ): Option[Coercion[G]] = {
    Some((source, target) match {
      case (source @ TOption(innerSource), target @ TOption(innerTarget)) =>
        CoerceMapOption(
          getAnyCoercion(innerSource, innerTarget).getOrElse(return None),
          innerSource,
          innerTarget,
        )
      case _ => return null
    })
  }

  override def anyCoercionFromTTuple[G](
      source: TTuple[G],
      target: Type[G],
  ): Option[Coercion[G]] = {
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
  }

  override def anyCoercionFromTEither[G](
      source: TEither[G],
      target: Type[G],
  ): Option[Coercion[G]] = {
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
  }

  override def anyCoercionFromTMatrix[G](
      source: TMatrix[G],
      target: Type[G],
  ): Option[Coercion[G]] = {
    Some((source, target) match {
      case (TMatrix(innerSource), TMatrix(innerTarget)) =>
        CoerceMapMatrix(
          getAnyCoercion(innerSource, innerTarget).getOrElse(return None),
          innerSource,
          innerTarget,
        )
      case _ => return null
    })
  }

  override def anyCoercionFromTVector[G](
      source: TVector[G],
      target: Type[G],
  ): Option[Coercion[G]] = {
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
  }

  override def anyCoercionFromTAny[G](
      source: TAny[G],
      target: Type[G],
  ): Option[Coercion[G]] = null

  override def anyCoercionFromTNothing[G](
      source: TNothing[G],
      target: Type[G],
  ): Option[Coercion[G]] = null

  override def anyCoercionFromTAnyValue[G](
      source: TAnyValue[G],
      target: Type[G],
  ): Option[Coercion[G]] = null

  override def anyCoercionFromTVoid[G](
      source: TVoid[G],
      target: Type[G],
  ): Option[Coercion[G]] = {
    var r: Option[Coercion[G]] = null
    Some((source, target) match {
      case _ if { r = anyCoercionRule112(source, target); r ne null } => return r
      case _ => return null
    })
  }

  override def anyCoercionFromTNull[G](
      source: TNull[G],
      target: Type[G],
  ): Option[Coercion[G]] = {
    Some((source, target) match {
      case (TNull(), TRef()) => CoerceNullRef()
      case (TNull(), TArray(target)) => CoerceNullArray(target)
      case (TNull(), TByReferenceClass(target, typeArgs)) =>
        CoerceNullClass(target, typeArgs)
      case (TNull(), target @ TClassUnique(_, _)) =>
        getAnyCoercion(TNull(), target.inner).getOrElse(return None)
      case (TNull(), JavaTClass(target, _)) => CoerceNullJavaClass(target)
      case (TNull(), TAnyClass()) => CoerceNullAnyClass()
      case (TNull(), target: PointerType[G]) if !target.isNonNull =>
        CoerceNullPointer(target)
      case (TNull(), target: CPointerType[G]) => CoerceNullPointer(target)
      case (TNull(), target: PointerArrayType[G]) if !target.isNonNull =>
        CoerceNullPointerArray(target)
      case (TNull(), TEnum(target)) => CoerceNullEnum(target)
      case (TNull(), LLVMTPointer(target)) => CoerceNullLLVMPointer(target)
      case _ => return null
    })
  }

  override def anyCoercionFromTBool[G](
      source: TBool[G],
      target: Type[G],
  ): Option[Coercion[G]] = {
    Some((source, target) match {
      case (TBool(), TResource()) => CoerceBoolResource()
      case (TBool(), TResourceVal()) =>
        CoercionSequence(Seq(CoerceBoolResource(), CoerceResourceResourceVal()))
      case (TBool(), TCInt()) => CoerceBoolCInt(target)
      case _ => return null
    })
  }

  override def anyCoercionFromTResource[G](
      source: TResource[G],
      target: Type[G],
  ): Option[Coercion[G]] = {
    Some((source, target) match {
      case (TResource(), TAnyValue()) =>
        CoercionSequence(Seq(
          CoerceResourceResourceVal(),
          CoerceSomethingAnyValue(TResourceVal()),
        ))
      case (TResource(), TResourceVal()) => CoerceResourceResourceVal()
      case _ => return null
    })
  }

  override def anyCoercionFromTResourceVal[G](
      source: TResourceVal[G],
      target: Type[G],
  ): Option[Coercion[G]] = {
    Some((source, target) match {
      case (TResourceVal(), TResource()) => CoerceResourceValResource()
      case _ => return null
    })
  }

  override def anyCoercionFromTChar[G](
      source: TChar[G],
      target: Type[G],
  ): Option[Coercion[G]] = null

  override def anyCoercionFromTString[G](
      source: TString[G],
      target: Type[G],
  ): Option[Coercion[G]] = null

  override def anyCoercionFromTRef[G](
      source: TRef[G],
      target: Type[G],
  ): Option[Coercion[G]] = null

  override def anyCoercionFromTProcess[G](
      source: TProcess[G],
      target: Type[G],
  ): Option[Coercion[G]] = null

  override def anyCoercionFromTInt[G](
      source: TInt[G],
      target: Type[G],
  ): Option[Coercion[G]] = {
    var r: Option[Coercion[G]] = null
    Some((source, target) match {
      case (TInt(), LLVMTInt(_)) => CoerceIdentity(target)
      case _ if { r = anyCoercionRule98(source, target); r ne null } => return r
      case _ => return null
    })
  }

  override def anyCoercionFromTCheckedInt[G](
      source: TCheckedInt[G],
      target: Type[G],
  ): Option[Coercion[G]] = {
    var r: Option[Coercion[G]] = null
    Some((source, target) match {
      case (TCheckedInt(_, _), TInt()) => CoerceCheckedIntInt()
      case _ if { r = anyCoercionRule98(source, target); r ne null } => return r
      case _ => return null
    })
  }

  override def anyCoercionFromTBoundedInt[G](
      source: TBoundedInt[G],
      target: Type[G],
  ): Option[Coercion[G]] = {
    var r: Option[Coercion[G]] = null
    Some((source, target) match {
      case (TBoundedInt(gte, lt), TFraction()) if gte >= 1 && lt <= 2 =>
        CoerceBoundIntFrac()
      case (source @ TBoundedInt(gte, lt), TZFraction())
          if gte >= 0 && lt <= 2 =>
        CoerceBoundIntZFrac(source)
      case (source @ TBoundedInt(_, _), target: TFloat[G]) =>
        CoerceBoundIntFloat(source, target)
      case (source @ TBoundedInt(gte, lt), target @ TBoundedInt(t_gte, t_lt))
          if t_gte <= gte && t_lt >= lt =>
        CoerceWidenBound(source, target)
      case (source: TBoundedInt[G], target: TInt[G]) =>
        CoerceUnboundInt(source, target)
      case (source: TBoundedInt[G], TRational()) =>
        CoercionSequence(Seq(CoerceUnboundInt(source, TInt()), CoerceIntRat()))
      case _ if { r = anyCoercionRule98(source, target); r ne null } => return r
      case _ => return null
    })
  }

  override def anyCoercionFromTFloat[G](
      source: TFloat[G],
      target: Type[G],
  ): Option[Coercion[G]] = {
    var r: Option[Coercion[G]] = null
    Some((source, target) match {
      case _ if { r = anyCoercionRule76(source, target); r ne null } => return r
      case (
            source @ TFloat(exponentL, mantissaL),
            target @ TFloat(exponentR, mantissaR),
          ) if exponentL <= exponentR && mantissaL <= mantissaR =>
        CoerceIncreasePrecision(source, target)
      case (TFloat(mantissa, exponent), r @ LLVMTFloat(_))
          if r.mantissa == mantissa && r.exponent == exponent =>
        CoerceIdentity(target)
      case _ => return null
    })
  }

  override def anyCoercionFromTRational[G](
      source: TRational[G],
      target: Type[G],
  ): Option[Coercion[G]] = {
    Some((source, target) match {
      // Something with TVar?

      // Unsafe coercions
      case (TRational(), TZFraction()) => CoerceRatZFrac()
      case (TRational(), TFraction()) =>
        CoercionSequence(Seq(CoerceRatZFrac(), CoerceZFracFrac()))
      case _ => return null
    })
  }

  override def anyCoercionFromTFraction[G](
      source: TFraction[G],
      target: Type[G],
  ): Option[Coercion[G]] = {
    Some((source, target) match {
      case (TFraction(), TZFraction()) => CoerceFracZFrac()
      case (TFraction(), TRational()) =>
        CoercionSequence(Seq(CoerceFracZFrac(), CoerceZFracRat()))
      case _ => return null
    })
  }

  override def anyCoercionFromTZFraction[G](
      source: TZFraction[G],
      target: Type[G],
  ): Option[Coercion[G]] = {
    Some((source, target) match {
      case (TZFraction(), TRational()) => CoerceZFracRat()
      case (TZFraction(), TFraction()) => CoerceZFracFrac()
      case _ => return null
    })
  }

  override def anyCoercionFromTModel[G](
      source: TModel[G],
      target: Type[G],
  ): Option[Coercion[G]] = null

  override def anyCoercionFromTByReferenceClass[G](
      source: TByReferenceClass[G],
      target: Type[G],
  ): Option[Coercion[G]] = {
    var r: Option[Coercion[G]] = null
    Some((source, target) match {
      case _ if { r = anyCoercionRule99(source, target); r ne null } => return r
      case _ if { r = anyCoercionRule101(source, target); r ne null } => return r
      case _ if { r = anyCoercionRule102(source, target); r ne null } => return r
      case _ => return null
    })
  }

  override def anyCoercionFromTByValueClass[G](
      source: TByValueClass[G],
      target: Type[G],
  ): Option[Coercion[G]] = {
    var r: Option[Coercion[G]] = null
    Some((source, target) match {
      case _ if { r = anyCoercionRule99(source, target); r ne null } => return r
      case _ if { r = anyCoercionRule101(source, target); r ne null } => return r
      case _ if { r = anyCoercionRule102(source, target); r ne null } => return r
      case _ => return null
    })
  }

  override def anyCoercionFromTClassUnique[G](
      source: TClassUnique[G],
      target: Type[G],
  ): Option[Coercion[G]] = {
    var r: Option[Coercion[G]] = null
    Some((source, target) match {
      case _ if { r = anyCoercionRule99(source, target); r ne null } => return r
      case (source: TClassUnique[G], target: TClass[G])
          if source.cls == target.cls =>
        CoerceBetweenUniqueClass(source, target)
      case _ if { r = anyCoercionRule101(source, target); r ne null } => return r
      case _ if { r = anyCoercionRule102(source, target); r ne null } => return r
      case (source: TClassUnique[G], TAnyClass()) =>
        CoerceClassAnyClass(source.cls, Seq())
      case _ => return null
    })
  }

  override def anyCoercionFromTAnyClass[G](
      source: TAnyClass[G],
      target: Type[G],
  ): Option[Coercion[G]] = null

  override def anyCoercionFromTAxiomatic[G](
      source: TAxiomatic[G],
      target: Type[G],
  ): Option[Coercion[G]] = null

  override def anyCoercionFromTEnum[G](
      source: TEnum[G],
      target: Type[G],
  ): Option[Coercion[G]] = null

  override def anyCoercionFromTProverType[G](
      source: TProverType[G],
      target: Type[G],
  ): Option[Coercion[G]] = null

  override def anyCoercionFromTVeyMontChannel[G](
      source: TVeyMontChannel[G],
      target: Type[G],
  ): Option[Coercion[G]] = null

  override def anyCoercionFromTSmtlibArray[G](
      source: TSmtlibArray[G],
      target: Type[G],
  ): Option[Coercion[G]] = null

  override def anyCoercionFromTSmtlibBitVector[G](
      source: TSmtlibBitVector[G],
      target: Type[G],
  ): Option[Coercion[G]] = null

  override def anyCoercionFromTSmtlibRoundingMode[G](
      source: TSmtlibRoundingMode[G],
      target: Type[G],
  ): Option[Coercion[G]] = null

  override def anyCoercionFromTSmtlibFloatingPoint[G](
      source: TSmtlibFloatingPoint[G],
      target: Type[G],
  ): Option[Coercion[G]] = null

  override def anyCoercionFromTSmtlibString[G](
      source: TSmtlibString[G],
      target: Type[G],
  ): Option[Coercion[G]] = null

  override def anyCoercionFromTSmtlibRegLan[G](
      source: TSmtlibRegLan[G],
      target: Type[G],
  ): Option[Coercion[G]] = null

  override def anyCoercionFromTSmtlibSeq[G](
      source: TSmtlibSeq[G],
      target: Type[G],
  ): Option[Coercion[G]] = null

  override def anyCoercionFromTCInt[G](
      source: TCInt[G],
      target: Type[G],
  ): Option[Coercion[G]] = {
    var r: Option[Coercion[G]] = null
    Some((source, target) match {
      case (TCInt(), TInt()) => CoerceCIntInt(source)
      case (l @ TCInt(), TBool()) => CoerceCIntBool()
      case _ if { r = anyCoercionRule98(source, target); r ne null } => return r
      case (TCInt(), target @ TCFloat(_, _)) => CoerceCIntCFloat(target)
      case (TCInt(), target @ TFloat(exponent, mantissa)) =>
        val coercedCFloat = TCFloat[G](exponent, mantissa)
        CoercionSequence(Seq(
          CoerceCIntCFloat(coercedCFloat),
          CoerceCFloatFloat(coercedCFloat, target),
        ))
      case _ => return null
    })
  }

  override def anyCoercionFromTCFloat[G](
      source: TCFloat[G],
      target: Type[G],
  ): Option[Coercion[G]] = {
    var r: Option[Coercion[G]] = null
    Some((source, target) match {
      case _ if { r = anyCoercionRule76(source, target); r ne null } => return r
      case (
            source @ TCFloat(exponentL, mantissaL),
            target @ TCFloat(exponentR, mantissaR),
          ) if exponentL <= exponentR && mantissaL <= mantissaR =>
        CoerceIncreasePrecision(source, target)
      case (source @ TCFloat(_, _), target @ TCFloat(_, _)) =>
        CoerceDecreasePrecision(source, target)
      // Allow to go from C float to normal float and C Int to Int
      case (
            source @ TCFloat(exponentL, mantissaL),
            target @ TFloat(exponentR, mantissaR),
          ) if exponentL == exponentR && mantissaL == mantissaR =>
        CoerceCFloatFloat(source, target)
      case (
            source @ TCFloat(exponentL, mantissaL),
            target @ TFloat(exponentR, mantissaR),
          ) if exponentL < exponentR && mantissaL < mantissaR =>
        val coercedCFloat = TCFloat[G](exponentR, mantissaR)
        CoercionSequence(Seq(
          CoerceIncreasePrecision(source, coercedCFloat),
          CoerceCFloatFloat(coercedCFloat, target),
        ))
      case (source @ TCFloat(_, _), target @ TFloat(exponentR, mantissaR)) =>
        val coercedCFloat = TCFloat[G](exponentR, mantissaR)
        CoercionSequence(Seq(
          CoerceDecreasePrecision(source, coercedCFloat),
          CoerceCFloatFloat(coercedCFloat, target),
        ))
      case (source @ TCFloat(_, _), TCInt()) => CoerceCFloatCInt(source)
      case (source @ TCFloat(_, _), TInt()) =>
        CoercionSequence(Seq(CoerceCFloatCInt(source), CoerceCIntInt(TCInt())))
      case _ => return null
    })
  }

  override def anyCoercionFromCPrimitiveType[G](
      source: CPrimitiveType[G],
      target: Type[G],
  ): Option[Coercion[G]] = {
    Some((source, target) match {
      case (source: CPrimitiveType[G], target) =>
        return cPrimitiveCoercion(source, target, toPrimitive = false)
      case _ => return null
    })
  }

  override def anyCoercionFromCTPointer[G](
      source: CTPointer[G],
      target: Type[G],
  ): Option[Coercion[G]] = {
    Some((source, target) match {
      case (CTPointer(_), TBool()) => CoercePointerBool(source)
      case (s @ CTPointer(innerLeft), t @ CTPointer(innerRight)) =>
        getPointerCoercion(s, t, innerLeft, innerRight).getOrElse(return None)
      case (s @ CTPointer(innerLeft), t @ CTPointer(innerRight)) =>
        getPointerCoercion(s, t, innerLeft, innerRight).getOrElse(return None)
      case (s @ CTPointer(innerLeft), t @ TPointer(innerRight, None)) =>
        getPointerCoercion(s, t, innerLeft, innerRight).getOrElse(return None)
      case _ => return null
    })
  }

  override def anyCoercionFromCTFunction[G](
      source: CTFunction[G],
      target: Type[G],
  ): Option[Coercion[G]] = {
    var r: Option[Coercion[G]] = null
    Some((source, target) match {
      case _ if { r = anyCoercionRule112(source, target); r ne null } => return r
      case _ => return null
    })
  }

  override def anyCoercionFromCTArray[G](
      source: CTArray[G],
      target: Type[G],
  ): Option[Coercion[G]] = {
    Some((source, target) match {
      case (t: CTArray[G], TArray(element)) if element == t.innerMostType =>
        CoerceCArrayPointer(element)
      case (CTArray(_, elementL), pt: PointerType[G]) =>
        getPointerCoercion(source, target, unwrapCArray(elementL), pt.element)
          .getOrElse(return None)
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
  }

  override def anyCoercionFromCTStruct[G](
      source: CTStruct[G],
      target: Type[G],
  ): Option[Coercion[G]] = null

  override def anyCoercionFromCTVector[G](
      source: CTVector[G],
      target: Type[G],
  ): Option[Coercion[G]] = {
    Some((source, target) match {
      case (source @ CTVector(_, innerType), TVector(rSize, element))
          if element == innerType && source.intSize == rSize =>
        CoerceCVectorVector(rSize, element)
      case _ => return null
    })
  }

  override def anyCoercionFromTOpenCLVector[G](
      source: TOpenCLVector[G],
      target: Type[G],
  ): Option[Coercion[G]] = {
    Some((source, target) match {
      case (source @ TOpenCLVector(lSize, innerType), TVector(rSize, element))
          if element == innerType && lSize == rSize =>
        CoerceCVectorVector(rSize, element)
      case _ => return null
    })
  }

  override def anyCoercionFromCTCudaVec[G](
      source: CTCudaVec[G],
      target: Type[G],
  ): Option[Coercion[G]] = null

  override def anyCoercionFromCPPPrimitiveType[G](
      source: CPPPrimitiveType[G],
      target: Type[G],
  ): Option[Coercion[G]] = {
    Some((source, target) match {
      case (source: CPPPrimitiveType[G], target) =>
        return cppPrimitiveCoercion(source, target, toPrimitive = false)
      case _ => return null
    })
  }

  override def anyCoercionFromCPPTArray[G](
      source: CPPTArray[G],
      target: Type[G],
  ): Option[Coercion[G]] = {
    Some((source, target) match {
      case (CPPTArray(_, innerType), TArray(element)) if element == innerType =>
        CoerceCPPArrayPointer(element)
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
  }

  override def anyCoercionFromCPPTLambda[G](
      source: CPPTLambda[G],
      target: Type[G],
  ): Option[Coercion[G]] = null

  override def anyCoercionFromSYCLTEvent[G](
      source: SYCLTEvent[G],
      target: Type[G],
  ): Option[Coercion[G]] = null

  override def anyCoercionFromSYCLTHandler[G](
      source: SYCLTHandler[G],
      target: Type[G],
  ): Option[Coercion[G]] = null

  override def anyCoercionFromSYCLTQueue[G](
      source: SYCLTQueue[G],
      target: Type[G],
  ): Option[Coercion[G]] = null

  override def anyCoercionFromSYCLTItem[G](
      source: SYCLTItem[G],
      target: Type[G],
  ): Option[Coercion[G]] = null

  override def anyCoercionFromSYCLTNDItem[G](
      source: SYCLTNDItem[G],
      target: Type[G],
  ): Option[Coercion[G]] = null

  override def anyCoercionFromSYCLTRange[G](
      source: SYCLTRange[G],
      target: Type[G],
  ): Option[Coercion[G]] = null

  override def anyCoercionFromSYCLTNDRange[G](
      source: SYCLTNDRange[G],
      target: Type[G],
  ): Option[Coercion[G]] = null

  override def anyCoercionFromSYCLTBuffer[G](
      source: SYCLTBuffer[G],
      target: Type[G],
  ): Option[Coercion[G]] = null

  override def anyCoercionFromSYCLTAccessor[G](
      source: SYCLTAccessor[G],
      target: Type[G],
  ): Option[Coercion[G]] = null

  override def anyCoercionFromSYCLTLocalAccessor[G](
      source: SYCLTLocalAccessor[G],
      target: Type[G],
  ): Option[Coercion[G]] = null

  override def anyCoercionFromSYCLTAccessMode[G](
      source: SYCLTAccessMode[G],
      target: Type[G],
  ): Option[Coercion[G]] = null

  override def anyCoercionFromJavaNamedType[G](
      source: JavaNamedType[G],
      target: Type[G],
  ): Option[Coercion[G]] = null

  override def anyCoercionFromJavaTClass[G](
      source: JavaTClass[G],
      target: Type[G],
  ): Option[Coercion[G]] = {
    Some((source, target) match {
      case (
            source @ JavaTClass(sourceClass, Nil),
            target @ JavaTClass(targetClass, Nil),
          ) if sourceClass.decl.transSupportArrows(Set.empty).exists {
            case (_, supp) => supp == targetClass.decl
          } =>
        CoerceJavaSupports(sourceClass, targetClass)
      case (source @ JavaTClass(sourceClass, Nil), TAnyClass()) =>
        CoerceJavaClassAnyClass(sourceClass)
      case _ => return null
    })
  }

  override def anyCoercionFromJavaWildcard[G](
      source: JavaWildcard[G],
      target: Type[G],
  ): Option[Coercion[G]] = null

  override def anyCoercionFromLLVMTInt[G](
      source: LLVMTInt[G],
      target: Type[G],
  ): Option[Coercion[G]] = {
    var r: Option[Coercion[G]] = null
    Some((source, target) match {
      case (LLVMTInt(_), TInt()) => CoerceLLVMIntInt()
      case (LLVMTInt(_), TBool()) => CoerceLLVMIntBool()
      case _ if { r = anyCoercionRule98(source, target); r ne null } => return r
      case _ => return null
    })
  }

  override def anyCoercionFromLLVMTFloat[G](
      source: LLVMTFloat[G],
      target: Type[G],
  ): Option[Coercion[G]] = {
    var r: Option[Coercion[G]] = null
    Some((source, target) match {
      case _ if { r = anyCoercionRule76(source, target); r ne null } => return r
      case (l @ LLVMTFloat(_), TFloat(mantissa, exponent))
          if l.mantissa == mantissa && l.exponent == exponent =>
        CoerceIdentity(target)
      case _ => return null
    })
  }

  override def anyCoercionFromLLVMTFunction[G](
      source: LLVMTFunction[G],
      target: Type[G],
  ): Option[Coercion[G]] = null

  override def anyCoercionFromLLVMTPointer[G](
      source: LLVMTPointer[G],
      target: Type[G],
  ): Option[Coercion[G]] = {
    Some((source, target) match {
      // We do not check correct typing on the LLVMTPointers yet, leaving this for after type inference
      case (LLVMTPointer(_), LLVMTPointer(_)) => CoerceIdentity(source)
      case _ => return null
    })
  }

  override def anyCoercionFromLLVMTMetadata[G](
      source: LLVMTMetadata[G],
      target: Type[G],
  ): Option[Coercion[G]] = null

  override def anyCoercionFromLLVMTStruct[G](
      source: LLVMTStruct[G],
      target: Type[G],
  ): Option[Coercion[G]] = null

  override def anyCoercionFromLLVMTArray[G](
      source: LLVMTArray[G],
      target: Type[G],
  ): Option[Coercion[G]] = null

  override def anyCoercionFromLLVMTVector[G](
      source: LLVMTVector[G],
      target: Type[G],
  ): Option[Coercion[G]] = null

  override def anyCoercionFromPVLNamedType[G](
      source: PVLNamedType[G],
      target: Type[G],
  ): Option[Coercion[G]] = null

  override def anyCoercionFromTChoreography[G](
      source: TChoreography[G],
      target: Type[G],
  ): Option[Coercion[G]] = null

  override def anyCoercionFromTPVLChoreography[G](
      source: TPVLChoreography[G],
      target: Type[G],
  ): Option[Coercion[G]] = null

  override def anyCoercionFromTEndpoint[G](
      source: TEndpoint[G],
      target: Type[G],
  ): Option[Coercion[G]] = null

  override def anyCoercionFromSilverPartialTAxiomatic[G](
      source: SilverPartialTAxiomatic[G],
      target: Type[G],
  ): Option[Coercion[G]] = null

  override def anyCoercionFromTIsarType[G](
      source: TIsarType[G],
      target: Type[G],
  ): Option[Coercion[G]] = null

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
