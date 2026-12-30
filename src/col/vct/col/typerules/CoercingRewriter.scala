package vct.col.typerules

import com.typesafe.scalalogging.LazyLogging
import hre.util.{FuncTools, ScopedStack}
import vct.col.ast._
import vct.col.ast.rewrite.{BaseCoercingRewriter, CoerceExprVisitor}
import vct.col.ast.`type`.typeclass.TFloats
import vct.col.origin._
import vct.col.ref.Ref
import vct.col.rewrite.{Generation, Rewritten}
import vct.col.util.AstBuildHelpers._
import vct.col.util.SuccessionMap
import vct.result.VerificationError.{SystemError, Unreachable}

case class NopCoercingRewriter[Pre <: Generation]()
    extends CoercingRewriter[Pre]() {
  override def applyCoercion(e: => Expr[Post], coercion: Coercion[Pre])(
      implicit o: Origin
  ): Expr[Post] = e
}

/** Set -Dvct.coercionStackTraces=true to get stack traces for CoercionErrors
  * (e.g. when one escapes as an internal error).
  */
object CoercionStackTraces {
  val enabled: Boolean = java.lang.Boolean.getBoolean("vct.coercionStackTraces")
}

case object CoercingRewriter {
  sealed trait CoercionError extends SystemError {
    // CoercionErrors are thrown and caught very often while trying alternative
    // coercions (firstOk), at very deep stacks: capturing the stack trace was
    // most of their cost.
    override def fillInStackTrace(): Throwable =
      if (CoercionStackTraces.enabled)
        super.fillInStackTrace()
      else
        this

    override def text: String =
      messageContext(
        "Internal type error: CoercionErrors must not bubble. " +
          (this match {
            case IncoercibleDummy => "(No alternative matched, see stack trace)"
            case Incoercible(e, target) =>
              s"Expression `$e` could not be coerced to `$target``"
            case IncoercibleText(e, target) =>
              s"Expression `$e` could not be coerced to $target."
            case IncoercibleExplanation(e, message) => s"At `$e`: $message"
          })
      )
  }

  case object IncoercibleDummy extends CoercionError

  case class Incoercible(e: Expr[_], target: Type[_]) extends CoercionError

  case class IncoercibleText(e: Expr[_], targetText: String)
      extends CoercionError

  case class IncoercibleExplanation(blame: Node[_], message: String)
      extends CoercionError

  private def coercionOrigin(of: Expr[_]): Origin = of.o.where(name = "unknown")
}

abstract class CoercingRewriter[Pre <: Generation]()
    extends BaseCoercingRewriter[Pre, Rewritten[Pre]]
    with CoerceExprVisitor[Pre]
    with LazyLogging {
  import CoercingRewriter._

  type Post = Rewritten[Pre]
  val resultType: ScopedStack[Type[Pre]] = ScopedStack()

  val coercedDeclaration: SuccessionMap[Declaration[Pre], Declaration[Pre]] =
    SuccessionMap()

  class CoercedSuccessorsProvider
      extends SuccessorsProviderTrafo[Pre, Pre](new SuccessorsProviderNothing(
        throw Unreachable("Always preTransformed")
      )) {
    override def preTransform[I <: Declaration[Pre], O <: Declaration[Pre]](
        pre: I
    ): Option[O] = Some(coercedDeclaration(pre).asInstanceOf[O])
  }

  override def succProvider: SuccessorsProvider[Pre, Post] =
    SuccessorsProviderChain(new CoercedSuccessorsProvider, allScopes)

  /** Apply a particular coercion to an expression. SAFETY: all promoting
    * coercions must be injective; otherwise the default mapping coercion of
    * sets is unsound.
    * @param e
    *   the expression to coerce
    * @param coercion
    *   the coercion
    * @return
    *   the coerced expression
    */
  def applyCoercion(e: => Expr[Post], coercion: Coercion[Pre])(
      implicit o: Origin
  ): Expr[Post] = {
    coercion match {
      case CoerceIdentity(_) => e
      case CoercionSequence(cs) =>
        cs.foldLeft(e) { case (e, c) => applyCoercion(e, c) }
      case CoerceNothingSomething(_) => e
      case CoerceSomethingAny(_) => e
      case CoerceSomethingAnyValue(_) => e
      case CoerceMapOption(inner, _, target) =>
        Select(
          OptEmpty(e),
          OptNoneTyped(dispatch(target)),
          OptSomeTyped(
            dispatch(target),
            applyCoercion(OptGet(e)(NeverNone), inner),
          ),
        )
      case CoerceMapEither((innerLeft, innerRight), _, _) =>
        Select(
          IsRight(e),
          EitherRight(applyCoercion(GetRight(e)(FramedGetRight), innerRight)),
          EitherLeft(applyCoercion(GetLeft(e)(FramedGetLeft), innerLeft)),
        )
      case CoerceMapSeq(inner, source, target) =>
        val f: Function[Post] = withResult((result: Result[Post]) => {
          val v = new Variable[Post](TSeq(dispatch(source)))
          val i = new Variable[Post](TInt())
          val result_i = SeqSubscript(result, i.get)(FramedSeqIndex)
          val v_i = SeqSubscript(v.get, i.get)(FramedSeqIndex)

          function(
            blame = AbstractApplicable,
            contractBlame = TrueSatisfiable,
            returnType = TSeq(dispatch(target)),
            args = Seq(v),
            ensures = UnitAccountedPredicate(
              Eq(Size(v.get), Size(result)) && Forall(
                Seq(i),
                Seq(Seq(result_i)),
                (const[Post](0) <= i.get && i.get < Size(result)) ==>
                  (result_i === applyCoercion(v_i, inner)),
              )
            ),
          )
        })

        globalDeclarations.declare(f)
        FunctionInvocation[Post](f.ref, Seq(e), Nil, Nil, Nil)(PanicBlame(
          "default coercion for seq<_> requires nothing."
        ))
      case CoerceMapSet(inner, source, target) =>
        val f: Function[Post] = withResult((result: Result[Post]) => {
          val v = new Variable(TSet(dispatch(source)))
          val elem = new Variable(dispatch(source))

          function(
            blame = AbstractApplicable,
            contractBlame = TrueSatisfiable,
            returnType = TSet(dispatch(target)),
            args = Seq(v),
            ensures = UnitAccountedPredicate(
              Eq(Size(result), Size(v.get)) && Forall(
                Seq(elem),
                Seq(Seq(SetMember(elem.get, result))),
                Eq(
                  SetMember(applyCoercion(elem.get, inner), result),
                  SetMember(elem.get, v.get),
                ),
              )
            ),
          )
        })

        globalDeclarations.declare(f)
        FunctionInvocation[Post](f.ref, Seq(e), Nil, Nil, Nil)(PanicBlame(
          "Default coercion for set<_> requires nothing."
        ))
      case CoerceMapBag(inner, source, target) =>
        val f: Function[Post] = withResult((result: Result[Post]) => {
          val v = new Variable(TBag(dispatch(source)))
          val elem = new Variable(dispatch(source))

          function(
            blame = AbstractApplicable,
            contractBlame = TrueSatisfiable,
            returnType = TBag(dispatch(target)),
            args = Seq(v),
            ensures = UnitAccountedPredicate(
              Eq(Size(result), Size(v.get)) && Forall(
                Seq(elem),
                Seq(Seq(BagMemberCount(elem.get, result))),
                Eq(
                  BagMemberCount(applyCoercion(elem.get, inner), result),
                  BagMemberCount(elem.get, v.get),
                ),
              )
            ),
          )
        })

        globalDeclarations.declare(f)
        FunctionInvocation[Post](f.ref, Seq(e), Nil, Nil, Nil)(PanicBlame(
          "Default coercion for bag<_> requires nothing."
        ))
      case CoerceMapMatrix(inner, source, target) => ???
      case CoerceMapMap(
            inner,
            (sourceKey, sourceValue),
            (targetKey, targetValue),
          ) =>
        val f: Function[Post] = withResult((result: Result[Post]) => {
          val v = new Variable(TMap(dispatch(sourceKey), dispatch(sourceValue)))
          val k = new Variable(dispatch(sourceKey))

          function(
            blame = AbstractApplicable,
            contractBlame = TrueSatisfiable,
            returnType = TMap(dispatch(targetKey), dispatch(targetValue)),
            args = Seq(v),
            ensures = UnitAccountedPredicate(
              Eq(MapKeySet(result), MapKeySet(v.get)) && Forall(
                Seq(k),
                Seq(Seq(MapGet(result, k.get)(TriggerPatternBlame))),
                SetMember(k.get, MapKeySet(result)) ==> Eq(
                  MapGet(result, k.get)(FramedMapGet),
                  MapGet(v.get, k.get)(FramedMapGet),
                ),
              )
            ),
          )
        })

        globalDeclarations.declare(f)
        FunctionInvocation[Post](f.ref, Seq(e), Nil, Nil, Nil)(PanicBlame(
          "Default coercion for map<_, _> requires nothing."
        ))
      case CoerceMapTuple(inner, sourceTypes, targetTypes) =>
        LiteralTuple(
          targetTypes.map(dispatch),
          inner.zipWithIndex.map { case (c, i) =>
            applyCoercion(TupGet(e, i), c)
          },
        )
      case CoerceMapType(inner, source, target) => ???
      case CoerceMapVector(
            inner,
            sourceVectorElement,
            targetVectorElement,
            size,
          ) =>
        val f: Function[Post] = withResult((result: Result[Post]) => {
          val v =
            new Variable[Post](TVector(size, dispatch(sourceVectorElement)))
          val i = new Variable[Post](TInt())
          val result_i = VectorSubscript(result, i.get)(FramedVectorIndex)
          val v_i = VectorSubscript(v.get, i.get)(FramedVectorIndex)

          function(
            blame = AbstractApplicable,
            contractBlame = TrueSatisfiable,
            returnType = TVector(size, dispatch(targetVectorElement)),
            args = Seq(v),
            ensures = UnitAccountedPredicate(Forall(
              Seq(i),
              Seq(Seq(result_i)),
              (const[Post](0) <= i.get && i.get < const(size)) ==>
                (result_i === applyCoercion(v_i, inner)),
            )),
          )(o.where(name =
            "CoerceMapVector<" + sourceVectorElement.toString + "," +
              targetVectorElement.toString + ">"
          ))
        })

        globalDeclarations.declare(f)
        FunctionInvocation[Post](f.ref, Seq(e), Nil, Nil, Nil)(PanicBlame(
          "default coercion for vector<_> requires nothing."
        ))

      case CoerceBoolResource() => e
      case CoerceResourceResourceVal() => e
      case CoerceResourceValResource() => e
      case CoerceFromConst(_) => e
      case CoerceToConst(_) => e
      case CoerceFromUnique(_, _) => e
      case CoerceToUnique(_, _) => e
      case CoerceBetweenUnique(_, _, _) => e
      case CoerceBoundIntFrac() => e
      case CoerceBoundIntZFrac(_) => e
      case CoerceBoundIntFloat(_, _) => e
      case CoerceJoinUnion(_, _, _) => e
      case CoerceSelectUnion(inner, _, _, _) => applyCoercion(e, inner)

      case CoerceFromUniquePointer(_, _) => e
      case CoerceToUniquePointer(_, _) => e
      case CoerceBetweenUniquePointer(_, _) => e
      case CoerceBetweenUniqueStruct(_, _) => e
      case CoerceBetweenUniqueClass(_, _) => e

      case CoerceSupports(_, _) => e
      case CoerceClassAnyClass(_, _) => e
      case CoerceJavaSupports(_, _) => e
      case CoerceJavaClassAnyClass(_) => e
      case CoerceCPrimitiveToCol(_, _) => e
      case CoerceColToCPrimitive(_, _) => e
      case CoerceCPPPrimitiveToCol(_, _) => e
      case CoerceColToCPPPrimitive(_, _) => e
      case CoerceNullRef() => e
      case CoerceNullArray(_) => e
      case CoerceNullClass(_, _) => e
      case CoerceNullJavaClass(_) => e
      case CoerceNullAnyClass() => e
      case CoerceNullPointer(_) => e
      case CoerceStringPointer(t) =>
        e match {
          case s: StringValue[Post] => StringPointer[Post](s.value, dispatch(t))
          case other => other
        }
      case CoerceNullPointerArray(_) => e
      case CoerceNonNullPointer(_) => e
      case CoercePointerNonNull(_) => e
      case CoerceFracZFrac() => e
      case CoerceZFracRat() => e
      case CoerceFloatRat(_) => e
      case CoerceIncreasePrecision(_, _) => e
      case CoerceWidenBound(_, _) => e
      case CoerceUnboundInt(_, _) => e
      case CoerceCArrayPointer(_) => e
      case CoerceCPPArrayPointer(_) => e
      case CoerceCVectorVector(_, _) => e
      case CoerceNullLLVMPointer(_) => e
      case CoerceNonNullPointerArray(_) => e
      case CoercePointerArrayPointer(_, _, _) => e
      case CoerceConstPointerArrayPointer(_, _) => e
      case CoercePointerPointerArray(_, _, _) => e
      case CoercePointerNonNullPointerArray(_, _, _) => e
      case CoerceNullEnum(_) => e

      case CoerceIntRat() => e
      case CoerceRatZFrac() => e
      case CoerceZFracFrac() => e

      case CoerceDecreasePrecision(_, _) => e
      case CoerceCFloatCInt(_) => e
      case CoerceCIntCFloat(_) => e
      case CoerceBoolCInt(_) => e
      case CoerceCIntBool() => e
      case CoerceCIntInt(_) => e
      case CoerceCheckedIntInt() => e
      case CoerceCFloatFloat(_, _) => e

      case CoerceLLVMIntInt() => e
    }
  }

  def coerceAny(node: NodeFamily[Pre]): NodeFamily[Pre] =
    node match {
      case node: Verification[Pre] => node
      case node: VerificationContext[Pre] => node
      case node: Program[Pre] => node
      case node: Statement[Pre] => coerce(node)
      case node: Expr[Pre] => coerce(node)
      case node: Type[Pre] => node
      case node: DecreasesClause[Pre] => node
      case node: AccountedPredicate[Pre] => node
      case node: ApplicableContract[Pre] => node
      case node: LoopContract[Pre] => node
      case node: ParRegion[Pre] => coerce(node)
      case node: CatchClause[Pre] => node
      case node: SignalsClause[Pre] => node
      case node: FieldFlag[Pre] => node
      case node: IterVariable[Pre] => node
      case node: CDeclaration[Pre] => node
      case node: CDeclarator[Pre] => node
      case node: CDeclarationSpecifier[Pre] => node
      case node: CTypeExtensions[Pre] => node
      case node: CTypeQualifier[Pre] => node
      case node: CPointer[Pre] => node
      case node: CInit[Pre] => node
      case node: CPPDeclarator[Pre] => node
      case node: CPPDeclarationSpecifier[Pre] => node
      case node: CPPDeclaration[Pre] => node
      case node: CPPAddressing[Pre] => node
      case node: CPPInit[Pre] => node
      case node: CPPExprOrTypeSpecifier[Pre] => node
      case node: GpuMemoryFence[Pre] => node
      case node: StreamPlace[Pre] => node
      case node: GpuSharedMemory[Pre] => coerce(node)
      case node: JavaModifier[Pre] => node
      case node: JavaImport[Pre] => node
      case node: JavaName[Pre] => node
      case node: JavaVariableDeclaration[Pre] => node
      case node: Coercion[Pre] => node
      case node: Location[Pre] => node
      case node: Operator[Pre] => node
      case node: BipPortType[Pre] => node
      case node: JavaBipGlueName[Pre] => node
      case node: JavaBipGlueElement[Pre] => node
      case node: BipGlueRequires[Pre] => node
      case node: BipGlueAccepts[Pre] => node
      case node: BipGlueDataWire[Pre] => node
      case node: BipTransitionSignature[Pre] => node
      case node: LLVMFunctionContract[Pre] => node
      case node: LLVMLoop[Pre] => node
      case node: LLVMMemoryOrdering[Pre] => node
      case node: LLVMFloatType[Pre] => node
      case node: LLVMFieldDefinition[Pre] => node
      case node: LLVMFunctionType[Pre] => node
      case node: LLVMArgAttribute[Pre] => node
      case node: LLVMFunctionArgument[Pre] => node
      case node: ProverLanguage[Pre] => node
      case node: SmtlibFunctionSymbol[Pre] => node
      case node: ChorRun[Pre] => node
      case node: PVLEndpointName[Pre] => coerce(node)
      case node: EndpointName[Pre] => coerce(node)
      case node: ApplyAnyPredicate[Pre] => coerce(node)
      case node: FoldTarget[Pre] => coerce(node)
    }

  def preCoerce(decl: Declaration[Pre]): Declaration[Pre] = decl
  def postCoerce(decl: Declaration[Pre]): Unit =
    allScopes.anySucceed(decl, decl.rewriteDefault())
  override final def dispatch(decl: Declaration[Pre]): Unit = {
    def rewrite(): Unit = {
      val coercedDecl = coerce(preCoerce(decl))
      coercedDeclaration(decl) = coercedDecl
      postCoerce(coercedDecl)
    }
    decl match {
      case m: AbstractMethod[Pre] =>
        resultType.having(m.returnType)({ rewrite() })
      case _ => rewrite()
    }
  }

  def coerce(node: Coercion[Pre]): Coercion[Pre] = {
    throw Unreachable("Coercions are rewritten by the Expr dispatch")
  }

  def coerce(
      value: Expr[Pre],
      target: Type[Pre],
      canCDemote: Boolean = false,
  ): Expr[Pre] =
    ApplyCoercion(
      value,
      CoercionUtils.getAnyCoercion(value.t, target) match {
        case Some(coercion) if canCDemote || coercion.isCPromoting => coercion
        case _ => throw Incoercible(value, target)
      },
    )(coercionOrigin(value))

  def coerceArgs(args: Seq[Expr[Pre]], app: Applicable[Pre]): Seq[Expr[Pre]] =
    args.zip(app.args).map { case (value, arg) => coerce(value, arg.t) }

  def coerceArgs(
      args: Seq[Expr[Pre]],
      app: ContractApplicable[Pre],
      typeEnv: Map[Variable[Pre], Type[Pre]] = Map.empty,
      canCDemote: Boolean = false,
  ): Seq[Expr[Pre]] =
    args.zip(app.args).map { case (value, arg) =>
      coerce(value, arg.t.particularize(typeEnv), canCDemote)
    }

  def coerceGiven(
      givenMap: Seq[(Ref[Pre, Variable[Pre]], Expr[Pre])],
      canCDemote: Boolean = false,
  ): Seq[(Ref[Pre, Variable[Pre]], Expr[Pre])] =
    givenMap.map { case (Ref(v), e) => (v.ref, coerce(e, v.t, canCDemote)) }

  def coerceYields(
      yields: Seq[(Expr[Pre], Ref[Pre, Variable[Pre]])],
      blame: => Expr[_],
  ): Seq[(Expr[Pre], Ref[Pre, Variable[Pre]])] =
    yields.map { case (target, Ref(yieldArg)) =>
      CoercionUtils.getCoercion[Pre](yieldArg.t, target.t) match {
        case None =>
          throw IncoercibleExplanation(
            blame,
            "The target for a yielded argument does not exactly match the yields type.",
          )
        case Some(CoerceIdentity(_)) => (target, yieldArg.ref)
        case Some(_) =>
          throw IncoercibleExplanation(
            blame,
            "The target for a yielded argument does not exactly match the yields type.",
          )
      }
    }

  def rat(e: Expr[Pre]): Expr[Pre] = coerce(e, TRational[Pre]())
  def bool(e: Expr[Pre]): Expr[Pre] = coerce(e, TBool[Pre]())
  def res(e: Expr[Pre]): Expr[Pre] = coerce(e, TResource[Pre]())
  def int(e: Expr[Pre]): Expr[Pre] = coerce(e, TInt[Pre]())
  // TODO: This is a bit of a hack and using this actually allows you to do things which should not be allowed in non-C languages
  def boolAndCInt(e: Expr[Pre]): Expr[Pre] =
    e.t match {
      case TCInt() => coerce(e, TCInt())
      case TBool() => coerce(e, TCInt())
      case _ => throw IncoercibleText(e, "C integer")
    }
  // In C, a boolean operand of a bitwise operation with a number is 0 or 1
  def bitOperand(e: Expr[Pre], isCIntOp: Boolean): Expr[Pre] =
    e.t match {
      case TBool() if isCIntOp => coerce(e, TCInt())
      case _ => int(e)
    }
  def string(e: Expr[Pre]): Expr[Pre] = coerce(e, TString[Pre]())
  def float(e: Expr[Pre]): Expr[Pre] =
    firstOk(
      e,
      "Expected float",
      coerce(e, TFloats.ieee754_32bit[Pre]),
      coerce(e, TFloats.ieee754_64bit[Pre]),
    )
  def floatOp2[T](e: BinExpr[Pre], f: (Expr[Pre], Expr[Pre]) => T): T = {
    val max = TFloats.getFloatMax(e.left.t, e.right.t)
      .getOrElse(TFloats.ieee754_64bit[Pre])
    f(coerce(e.left, max), coerce(e.right, max))
  }
  def process(e: Expr[Pre]): Expr[Pre] = coerce(e, TProcess[Pre]())
  def ref(e: Expr[Pre]): Expr[Pre] = coerce(e, TRef[Pre]())
  def cls(e: Expr[Pre]): Expr[Pre] = coerce(e, TAnyClass[Pre]())
  def option(e: Expr[Pre]): (Expr[Pre], TOption[Pre]) =
    CoercionUtils.getAnyOptionCoercion(e.t) match {
      case Some((coercion, t)) =>
        (ApplyCoercion(e, coercion)(coercionOrigin(e)), t)
      case None => throw IncoercibleText(e, s"option")
    }
  def tuple(e: Expr[Pre]): (Expr[Pre], TTuple[Pre]) =
    CoercionUtils.getAnyTupleCoercion(e.t) match {
      case Some((coercion, t)) =>
        (ApplyCoercion(e, coercion)(coercionOrigin(e)), t)
      case None => throw IncoercibleText(e, s"tuple")
    }
  def seq(e: Expr[Pre]): (Expr[Pre], TSeq[Pre]) =
    CoercionUtils.getAnySeqCoercion(e.t) match {
      case Some((coercion, t)) =>
        (ApplyCoercion(e, coercion)(coercionOrigin(e)), t)
      case None => throw IncoercibleText(e, s"sequence")
    }
  def set(e: Expr[Pre]): (Expr[Pre], TSet[Pre]) =
    CoercionUtils.getAnySetCoercion(e.t) match {
      case Some((coercion, t)) =>
        (ApplyCoercion(e, coercion)(coercionOrigin(e)), t)
      case None => throw IncoercibleText(e, s"set")
    }
  def vector(e: Expr[Pre]): (Expr[Pre], TVector[Pre]) =
    CoercionUtils.getAnyVectorCoercion(e.t) match {
      case Some((coercion, t)) =>
        (ApplyCoercion(e, coercion)(coercionOrigin(e)), t)
      case None => throw IncoercibleText(e, s"vector")
    }
  def vectorType(
      e: Expr[Pre],
      elementType: Type[Pre],
      typeName: String,
  ): (Expr[Pre], TVector[Pre]) =
    CoercionUtils.getAnyVectorCoercion(e.t) match {
      case Some((coercionOuter, t)) =>
        CoercionUtils.getCoercion(t.element, elementType) match {
          case Some(CoerceIdentity(_)) => (e, TVector(t.size, elementType))
          case Some(coercionInner) =>
            val c =
              CoerceMapVector(coercionInner, t.element, elementType, t.size)(
                coercionOrigin(e)
              )
            (
              ApplyCoercion(e, c)(coercionOrigin(e)),
              TVector(t.size, elementType),
            )
          case None => throw IncoercibleText(e, s"$typeName vector")
        }
      case None => throw IncoercibleText(e, s"$typeName vector")
    }
  def vectorInt(e: Expr[Pre]): (Expr[Pre], TVector[Pre]) =
    vectorType(e, TInt(), "int")
  def vectorFloat(e: Expr[Pre]): (Expr[Pre], TVector[Pre]) =
    firstOk(
      e,
      "Expected float vector",
      vectorType(e, TFloats.ieee754_32bit[Pre], "float"),
      vectorType(e, TFloats.ieee754_64bit[Pre], "float"),
    )
  def vectorRational(e: Expr[Pre]): (Expr[Pre], TVector[Pre]) =
    vectorType(e, TRational(), "rational")
  def bag(e: Expr[Pre]): (Expr[Pre], TBag[Pre]) =
    CoercionUtils.getAnyBagCoercion(e.t) match {
      case Some((coercion, t)) =>
        (ApplyCoercion(e, coercion)(coercionOrigin(e)), t)
      case None => throw IncoercibleText(e, s"bag")
    }
  def map(e: Expr[Pre]): (Expr[Pre], TMap[Pre]) =
    CoercionUtils.getAnyMapCoercion(e.t) match {
      case Some((coercion, t)) =>
        (ApplyCoercion(e, coercion)(coercionOrigin(e)), t)
      case None => throw IncoercibleText(e, s"map")
    }
  def sized(e: Expr[Pre]): (Expr[Pre], SizedType[Pre]) =
    CoercionUtils.getAnySizedCoercion(e.t) match {
      case Some((coercion, t)) =>
        (ApplyCoercion(e, coercion)(coercionOrigin(e)), t)
      case None => throw IncoercibleText(e, s"collection type")
    }
  def array(e: Expr[Pre]): (Expr[Pre], TArray[Pre]) =
    CoercionUtils.getAnyArrayCoercion(e.t) match {
      case Some((coercion, t)) =>
        (ApplyCoercion(e, coercion)(coercionOrigin(e)), t)
      case None => throw IncoercibleText(e, s"array")
    }
  def arrayMatrix(e: Expr[Pre]): (Expr[Pre], TArray[Pre]) =
    CoercionUtils.getAnyMatrixArrayCoercion(e.t) match {
      case Some((coercion, t)) =>
        (ApplyCoercion(e, coercion)(coercionOrigin(e)), t)
      case None => throw IncoercibleText(e, s"two-dimensional array")
    }
  def pointer(e: Expr[Pre]): (Expr[Pre], PointerType[Pre]) =
    CoercionUtils.getAnyPointerCoercion(e.t) match {
      case Some((coercion, t)) =>
        (ApplyCoercion(e, coercion)(coercionOrigin(e)), t)
      case None => throw IncoercibleText(e, s"pointer")
    }
  def matrix(e: Expr[Pre]): (Expr[Pre], TMatrix[Pre]) =
    CoercionUtils.getAnyMatrixCoercion(e.t) match {
      case Some((coercion, t)) =>
        (ApplyCoercion(e, coercion)(coercionOrigin(e)), t)
      case None => throw IncoercibleText(e, s"matrix")
    }
  def model(e: Expr[Pre]): (Expr[Pre], TModel[Pre]) =
    CoercionUtils.getAnyModelCoercion(e.t) match {
      case Some((coercion, t)) =>
        (ApplyCoercion(e, coercion)(coercionOrigin(e)), t)
      case None => throw IncoercibleText(e, s"model")
    }
  def either(e: Expr[Pre]): (Expr[Pre], TEither[Pre]) =
    CoercionUtils.getAnyEitherCoercion(e.t) match {
      case Some((coercion, t)) =>
        (ApplyCoercion(e, coercion)(coercionOrigin(e)), t)
      case None => throw IncoercibleText(e, s"either")
    }
  def bitvec(e: Expr[Pre]): (Expr[Pre], TSmtlibBitVector[Pre]) =
    CoercionUtils.getAnyBitvecCoercion(e.t) match {
      case Some((coercion, t)) =>
        (ApplyCoercion(e, coercion)(coercionOrigin(e)), t)
      case None => throw IncoercibleText(e, s"(_ BitVec ?)")
    }
  def bitvec2[T](
      e1: Expr[Pre],
      e2: Expr[Pre],
      f: (Expr[Pre], Expr[Pre]) => T,
  ): T = {
    val (e1c, t) = bitvec(e1)
    val e2c = coerce(e2, t)
    f(e1c, e2c)
  }
  def vectorIntOp2[T](e: BinExpr[Pre], f: (Expr[Pre], Expr[Pre]) => T): T = {
    implicit val o: Origin = e.o
    val (left, right) = (vectorInt(e.left), vectorInt(e.right))
    if (left._2.size != right._2.size)
      throw IncoercibleText(
        e,
        "This expression does not have a matching vector lengths",
      )
    f(left._1, right._1)
  }
  def vectorFloatOp2[T](e: BinExpr[Pre], f: (Expr[Pre], Expr[Pre]) => T): T = {
    implicit val o: Origin = e.o
    val (left, right) = (vectorFloat(e.left), vectorFloat(e.right))
    if (left._2.size != right._2.size)
      throw IncoercibleText(
        e,
        "This expression does not have a matching vector lengths",
      )
    f(left._1, right._1)
  }
  def vectorOp2[T](e: BinExpr[Pre], f: (Expr[Pre], Expr[Pre]) => T): T = {
    implicit val o: Origin = e.o
    val (left, right) = firstOk(
      e,
      s"Expected both operands to be of type vector[integer or float or rational], but got ${e
          .left.t} and ${e.right.t}.",
      (vectorInt(e.left), vectorInt(e.right)),
      (vectorFloat(e.left), vectorFloat(e.right)),
      (vectorRational(e.left), vectorRational(e.right)),
    )
    if (left._2.size != right._2.size)
      throw IncoercibleText(
        e,
        "This expression does not have a matching vector lengths",
      )
    f(left._1, right._1)
  }
  def fp(e: Expr[Pre]): (Expr[Pre], TSmtlibFloatingPoint[Pre]) =
    CoercionUtils.getAnySmtlibFloatCoercion(e.t) match {
      case Some((coercion, t)) =>
        (ApplyCoercion(e, coercion)(coercionOrigin(e)), t)
      case None => throw IncoercibleText(e, s"(_ FloatingPoint ? ?)")
    }
  def fp2[T](
      e1: Expr[Pre],
      e2: Expr[Pre],
      f: (Expr[Pre], Expr[Pre]) => T,
  ): T = {
    val (e1c, t) = fp(e1)
    val e2c = coerce(e2, t)
    f(e1c, e2c)
  }
  def reglan(e: Expr[Pre]): Expr[Pre] = coerce(e, TSmtlibRegLan())
  def smtstr(e: Expr[Pre]): Expr[Pre] = coerce(e, TSmtlibString())
  def smtarr(e: Expr[Pre]): (Expr[Pre], TSmtlibArray[Pre]) =
    CoercionUtils.getAnySmtlibArrayCoercion(e.t) match {
      case Some((coercion, t)) =>
        (ApplyCoercion(e, coercion)(coercionOrigin(e)), t)
      case None => throw IncoercibleText(e, s"(Array ? ?)")
    }
  def z3seq(e: Expr[Pre]): (Expr[Pre], TSmtlibSeq[Pre]) =
    CoercionUtils.getAnySmtlibSeqCoercion(e.t) match {
      case Some((coercion, t)) =>
        (ApplyCoercion(e, coercion)(coercionOrigin(e)), t)
      case None => throw IncoercibleText(e, s"(Seq ?)")
    }

  def arity(t: TClass[Pre]): TClass[Pre] =
    if (t.cls.decl.typeArgs.length == t.typeArgs.length)
      t
    else
      throw IncoercibleExplanation(
        t,
        s"type has ${t.typeArgs.length} type arguments, but class definition has ${t
            .cls.decl.typeArgs.length} type arguments",
      )

  def arity(inv: Invocation[Pre]): Invocation[Pre] = {
    if (inv.ref.decl.typeArgs.length != inv.typeArgs.length) {
      throw IncoercibleExplanation(
        inv,
        s"expected ${inv.ref.decl.typeArgs.length} type arguments, got ${inv.typeArgs.length} type arguments",
      )
    }
    if (inv.ref.decl.args.length != inv.args.length) {
      throw IncoercibleExplanation(
        inv,
        s"expected ${inv.ref.decl.args.length} arguments, got ${inv.args.length} arguments",
      )
    }
    inv
  }

  def firstOkHelper[T](
      thing: Either[Seq[CoercionError], T],
      onError: => T,
  ): Either[Seq[CoercionError], T] =
    thing match {
      case Left(errs) =>
        try { Right(onError) }
        catch { case err: CoercionError => Left(errs :+ err) }
      case Right(value) => Right(value)
    }

  implicit class FirstOkHelper[T](res: Either[Seq[CoercionError], T]) {
    def onCoercionError(f: => T): Either[Seq[CoercionError], T] =
      res match {
        case Left(errs) =>
          try { Right(f) }
          catch { case err: CoercionError => Left(errs :+ err) }
        case Right(value) => Right(value)
      }
  }

  def firstOk[T](
      expr: Expr[Pre],
      message: => String,
      alt1: => T = throw IncoercibleDummy,
      alt2: => T = throw IncoercibleDummy,
      alt3: => T = throw IncoercibleDummy,
      alt4: => T = throw IncoercibleDummy,
      alt5: => T = throw IncoercibleDummy,
      alt6: => T = throw IncoercibleDummy,
      alt7: => T = throw IncoercibleDummy,
      alt8: => T = throw IncoercibleDummy,
      alt9: => T = throw IncoercibleDummy,
      alt10: => T = throw IncoercibleDummy,
      alt11: => T = throw IncoercibleDummy,
      alt12: => T = throw IncoercibleDummy,
      alt13: => T = throw IncoercibleDummy,
  ): T = {
    Left(Nil).onCoercionError(alt1).onCoercionError(alt2).onCoercionError(alt3)
      .onCoercionError(alt4).onCoercionError(alt5).onCoercionError(alt6)
      .onCoercionError(alt7).onCoercionError(alt8).onCoercionError(alt9)
      .onCoercionError(alt10).onCoercionError(alt11).onCoercionError(alt12)
      .onCoercionError(alt13) match {
      case Left(errs) =>
        for (err <- errs) { logger.debug(err.text) }
        throw IncoercibleExplanation(expr, message)
      case Right(value) => value
    }
  }

  def nonAny(
      e: Expr[Pre],
      left: Expr[Pre],
      right: Expr[Pre],
      cons: (Expr[Pre], Expr[Pre]) => Expr[Pre],
  ): Expr[Pre] =
    (left.t, right.t) match {
      case (TAnyValue(), _) | (_, TAnyValue()) =>
        cons(coerce(left, TAnyValue()), coerce(right, TAnyValue()))
      case (lt, rt) =>
        val sharedType = Types.leastCommonSuperType(lt, rt)
        if (sharedType == TAnyValue[Pre]()) {
          throw IncoercibleExplanation(
            e,
            "Coercion of the two operands of this operator yielded the `any` type, this is likely unintended and therefore disallowed. To use this operator with two differently-typed operands make sure one of the operands is already of the `any` type.",
          )
        } else { cons(coerce(left, sharedType), coerce(right, sharedType)) }
    }

  override def postCoerce(e: Expr[Pre]): Expr[Post] =
    e match {
      case ApplyCoercion(e, coercion) =>
        applyCoercion(dispatch(e), coercion)(e.o)
      case e => e.rewriteDefault()
    }

  // Each expression node dispatches to its own method below (one virtual call through the generated
  // CoerceExprVisitor), instead of one match over every kind of expression.
  def coerce(e: Expr[Pre]): Expr[Pre] = e.coerceVisit(this)

  override def coerceApplyCoercion(e: ApplyCoercion[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case ApplyCoercion(_, _) => e }
  }

  override def coerceActionApply(e: ActionApply[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case ActionApply(action, args) =>
        ActionApply(action, coerceArgs(args, action.decl))
    }
  }

  override def coerceActionPerm(e: ActionPerm[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case ActionPerm(loc, perm) => ActionPerm(loc, rat(perm)) }
  }

  override def coerceAddrOf(e: AddrOf[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case AddrOf(e) => AddrOf(e) }
  }

  override def coerceAddrOfConstCast(e: AddrOfConstCast[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case AddrOfConstCast(e) => AddrOfConstCast(e) }
  }

  override def coerceAddrOfUniqueCast(e: AddrOfUniqueCast[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case AddrOfUniqueCast(e, unique) => AddrOfUniqueCast(e, unique) }
  }

  override def coerceADTFunctionInvocation(
      e: ADTFunctionInvocation[Pre]
  ): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case ADTFunctionInvocation(typeArgs, ref, args) =>
        typeArgs match {
          case Some((adt, typeArgs)) =>
            ADTFunctionInvocation(
              Some((adt, typeArgs)),
              ref,
              args.zip(ref.decl.args).map { case (value, arg) =>
                try {
                  coerce(
                    value,
                    arg.t.particularize(adt.decl.typeArgs.zip(typeArgs).toMap),
                  )
                } catch {
                  case x: CoercionError =>
                    println(x.text)
                    ???
                }
              },
            )
          case None =>
            ADTFunctionInvocation(None, ref, coerceArgs(args, ref.decl))
        }
    }
  }

  override def coerceAmbiguousComputationalAnd(
      e: AmbiguousComputationalAnd[Pre]
  ): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case AmbiguousComputationalAnd(left, right) =>
        firstOk(
          e,
          s"Expected both operands to be of type integer or boolean, but got ${left
              .t} and ${right.t}.",
          AmbiguousComputationalAnd(int(left), int(right)),
          AmbiguousComputationalAnd(bool(left), bool(right)),
        )
    }
  }

  override def coerceAmbiguousComputationalOr(
      e: AmbiguousComputationalOr[Pre]
  ): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case AmbiguousComputationalOr(left, right) =>
        firstOk(
          e,
          s"Expected both operands to be of type integer or boolean, but got ${left
              .t} and ${right.t}.",
          AmbiguousComputationalOr(int(left), int(right)),
          AmbiguousComputationalOr(bool(left), bool(right)),
        )
    }
  }

  override def coerceAmbiguousComputationalXor(
      e: AmbiguousComputationalXor[Pre]
  ): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case AmbiguousComputationalXor(left, right) =>
        firstOk(
          e,
          s"Expected both operands to be of type integer or boolean, but got ${left
              .t} and ${right.t}.",
          AmbiguousComputationalXor(int(left), int(right)),
          AmbiguousComputationalXor(bool(left), bool(right)),
        )
    }
  }

  override def coerceAmbiguousDiv(e: AmbiguousDiv[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case div @ AmbiguousDiv(left, right) =>
        firstOk(
          e,
          s"Expected both operands to be int, float, vector[int] or vector[float], but got ${left
              .t} and ${right.t}.",
          AmbiguousDiv(int(left), int(right))(div.blame),
          AmbiguousDiv(boolAndCInt(left), boolAndCInt(right))(div.blame),
          floatOp2(div, (l, r) => AmbiguousDiv(l, r)(div.blame)),
          vectorIntOp2(div, (l, r) => AmbiguousDiv(l, r)(div.blame)),
          vectorFloatOp2(div, (l, r) => AmbiguousDiv(l, r)(div.blame)),
        )
    }
  }

  override def coerceAmbiguousEq(e: AmbiguousEq[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case AmbiguousEq(left, right, vectorInnerType, elementSize) =>
        nonAny(e, left, right, AmbiguousEq(_, _, vectorInnerType, elementSize))
    }
  }

  override def coerceAmbiguousGreater(e: AmbiguousGreater[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case g @ AmbiguousGreater(left, right, elementSize) =>
        firstOk(
          e,
          s"Expected both operands to be numeric, a set, a bag, or a pointer but got ${left
              .t} and ${right.t}.",
          AmbiguousGreater(int(left), int(right), elementSize),
          AmbiguousGreater(boolAndCInt(left), boolAndCInt(right), elementSize),
          floatOp2(g, (l, r) => AmbiguousGreater(l, r, elementSize)),
          AmbiguousGreater(rat(left), rat(right), elementSize), {
            val (coercedLeft, leftSet) = set(left)
            val (coercedRight, rightSet) = set(right)
            val sharedType = Types
              .leastCommonSuperType(leftSet.element, rightSet.element)
            AmbiguousGreater(
              coerce(coercedLeft, TSet(sharedType)),
              coerce(coercedRight, TSet(sharedType)),
              elementSize,
            )
          }, {
            val (coercedLeft, leftBag) = bag(left)
            val (coercedRight, rightBag) = bag(right)
            val sharedType = Types
              .leastCommonSuperType(leftBag.element, rightBag.element)
            AmbiguousGreater(
              coerce(coercedLeft, TBag(sharedType)),
              coerce(coercedRight, TBag(sharedType)),
              elementSize,
            )
          },
          AmbiguousGreater(pointer(left)._1, pointer(right)._1, elementSize),
        )
    }
  }

  override def coerceAmbiguousGreaterEq(
      e: AmbiguousGreaterEq[Pre]
  ): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case g @ AmbiguousGreaterEq(left, right, elementSize) =>
        firstOk(
          e,
          s"Expected both operands to be numeric, a set, a bag, or a pointer but got ${left
              .t} and ${right.t}.",
          AmbiguousGreaterEq(int(left), int(right), elementSize),
          AmbiguousGreaterEq(
            boolAndCInt(left),
            boolAndCInt(right),
            elementSize,
          ),
          floatOp2(g, (l, r) => AmbiguousGreaterEq(l, r, elementSize)),
          AmbiguousGreaterEq(rat(left), rat(right), elementSize), {
            val (coercedLeft, leftSet) = set(left)
            val (coercedRight, rightSet) = set(right)
            val sharedType = Types
              .leastCommonSuperType(leftSet.element, rightSet.element)
            AmbiguousGreaterEq(
              coerce(coercedLeft, TSet(sharedType)),
              coerce(coercedRight, TSet(sharedType)),
              elementSize,
            )
          }, {
            val (coercedLeft, leftBag) = bag(left)
            val (coercedRight, rightBag) = bag(right)
            val sharedType = Types
              .leastCommonSuperType(leftBag.element, rightBag.element)
            AmbiguousGreaterEq(
              coerce(coercedLeft, TBag(sharedType)),
              coerce(coercedRight, TBag(sharedType)),
              elementSize,
            )
          },
          AmbiguousGreaterEq(pointer(left)._1, pointer(right)._1, elementSize),
        )
    }
  }

  override def coerceAmbiguousLess(e: AmbiguousLess[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case less @ AmbiguousLess(left, right, elementSize) =>
        firstOk(
          e,
          s"Expected both operands to be numeric, a set, a bag, or a pointer but got ${left
              .t} and ${right.t}.",
          AmbiguousLess(int(left), int(right), elementSize),
          AmbiguousLess(boolAndCInt(left), boolAndCInt(right), elementSize),
          floatOp2(less, (l, r) => AmbiguousLess(l, r, elementSize)),
          AmbiguousLess(rat(left), rat(right), elementSize), {
            val (coercedLeft, leftSet) = set(left)
            val (coercedRight, rightSet) = set(right)
            val sharedType = Types
              .leastCommonSuperType(leftSet.element, rightSet.element)
            AmbiguousLess(
              coerce(coercedLeft, TSet(sharedType)),
              coerce(coercedRight, TSet(sharedType)),
              elementSize,
            )
          }, {
            val (coercedLeft, leftBag) = bag(left)
            val (coercedRight, rightBag) = bag(right)
            val sharedType = Types
              .leastCommonSuperType(leftBag.element, rightBag.element)
            AmbiguousLess(
              coerce(coercedLeft, TBag(sharedType)),
              coerce(coercedRight, TBag(sharedType)),
              elementSize,
            )
          },
          AmbiguousLess(pointer(left)._1, pointer(right)._1, elementSize),
        )
    }
  }

  override def coerceAmbiguousLessEq(e: AmbiguousLessEq[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case less @ AmbiguousLessEq(left, right, elementSize) =>
        firstOk(
          e,
          s"Expected both operands to be numeric, a set, a bag, or a pointer but got ${left
              .t} and ${right.t}.",
          AmbiguousLessEq(int(left), int(right), elementSize),
          AmbiguousLessEq(boolAndCInt(left), boolAndCInt(right), elementSize),
          floatOp2(less, (l, r) => AmbiguousLessEq(l, r, elementSize)),
          AmbiguousLessEq(rat(left), rat(right), elementSize), {
            val (coercedLeft, leftSet) = set(left)
            val (coercedRight, rightSet) = set(right)
            val sharedType = Types
              .leastCommonSuperType(leftSet.element, rightSet.element)
            AmbiguousLessEq(
              coerce(coercedLeft, TSet(sharedType)),
              coerce(coercedRight, TSet(sharedType)),
              elementSize,
            )
          }, {
            val (coercedLeft, leftBag) = bag(left)
            val (coercedRight, rightBag) = bag(right)
            val sharedType = Types
              .leastCommonSuperType(leftBag.element, rightBag.element)
            AmbiguousLessEq(
              coerce(coercedLeft, TBag(sharedType)),
              coerce(coercedRight, TBag(sharedType)),
              elementSize,
            )
          },
          AmbiguousLessEq(pointer(left)._1, pointer(right)._1, elementSize),
        )
    }
  }

  override def coerceAmbiguousMinus(e: AmbiguousMinus[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case minus @ AmbiguousMinus(left, right) =>
        firstOk(
          e,
          s"Expected both operands to be numeric, a numeric vector, a set or a bag; or a pointer and integer, but got ${left
              .t} and ${right.t}.",
          Minus(int(left), int(right)),
          AmbiguousMinus(boolAndCInt(left), boolAndCInt(right))(minus.blame),
          floatOp2(minus, (l, r) => Minus(l, r)),
          Minus(rat(left), rat(right)),
          { vectorOp2(minus, (l, r) => AmbiguousMinus(l, r)(minus.blame)) },
          AmbiguousMinus(pointer(left)._1, int(right))(minus.blame), {
            val (coercedLeft, TSet(elementLeft)) = set(left)
            val (coercedRight, TSet(elementRight)) = set(right)
            val sharedType = Types
              .leastCommonSuperType(elementLeft, elementRight)
            AmbiguousMinus(
              coerce(coercedLeft, TSet(sharedType)),
              coerce(coercedRight, TSet(sharedType)),
            )(minus.blame)
          }, {
            val (coercedLeft, TBag(elementLeft)) = bag(left)
            val (coercedRight, TBag(elementRight)) = bag(right)
            val sharedType = Types
              .leastCommonSuperType(elementLeft, elementRight)
            AmbiguousMinus(
              coerce(coercedLeft, TBag(sharedType)),
              coerce(coercedRight, TBag(sharedType)),
            )(minus.blame)
          },
        )
    }
  }

  override def coerceAmbiguousMember(e: AmbiguousMember[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case AmbiguousMember(x, xs) =>
        firstOk(
          xs,
          s"Expected collection to be a sequence, set, bag or map, but got ${xs.t}.", {
            val (coercedXs, TSeq(element)) = seq(xs)
            val sharedType = Types.leastCommonSuperType(x.t, element)
            AmbiguousMember(
              coerce(x, sharedType),
              coerce(coercedXs, TSeq(sharedType)),
            )
          }, {
            val (coercedXs, TSet(element)) = set(xs)
            val sharedType = Types.leastCommonSuperType(x.t, element)
            AmbiguousMember(
              coerce(x, sharedType),
              coerce(coercedXs, TSet(sharedType)),
            )
          }, {
            val (coercedXs, TBag(element)) = bag(xs)
            val sharedType = Types.leastCommonSuperType(x.t, element)
            AmbiguousMember(
              coerce(x, sharedType),
              coerce(coercedXs, TBag(sharedType)),
            )
          }, {
            val (coercedXs, TMap(element, _)) = map(xs)
            AmbiguousMember(coerce(x, element), coercedXs)
          },
        )
    }
  }

  override def coerceAmbiguousMod(e: AmbiguousMod[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case mod @ AmbiguousMod(left, right) =>
        firstOk(
          e,
          s"Expected both operands to be ints or vector[int], but got ${left
              .t} and ${right.t}.",
          AmbiguousMod(int(left), int(right))(mod.blame),
          AmbiguousMod(boolAndCInt(left), boolAndCInt(right))(mod.blame),
          vectorIntOp2(mod, (l, r) => AmbiguousMod(l, r)(mod.blame)),
        )
    }
  }

  override def coerceAmbiguousMult(e: AmbiguousMult[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case mult @ AmbiguousMult(left, right) =>
        firstOk(
          e,
          s"Expected both operands to be numeric, a numeric vector, a process, a set or a bag but got ${left
              .t} and ${right.t}.",
          AmbiguousMult(int(left), int(right)),
          AmbiguousMult(boolAndCInt(left), boolAndCInt(right)),
          floatOp2(mult, (l, r) => AmbiguousMult(l, r)),
          AmbiguousMult(rat(left), rat(right)),
          { vectorOp2(mult, (l, r) => AmbiguousMult(l, r)) },
          AmbiguousMult(process(left), process(right)), {
            val (coercedLeft, TSet(elementLeft)) = set(left)
            val (coercedRight, TSet(elementRight)) = set(right)
            val sharedType = Types
              .leastCommonSuperType(elementLeft, elementRight)
            AmbiguousMult(
              coerce(coercedLeft, TSet(sharedType)),
              coerce(coercedRight, TSet(sharedType)),
            )
          }, {
            val (coercedLeft, TBag(elementLeft)) = bag(left)
            val (coercedRight, TBag(elementRight)) = bag(right)
            val sharedType = Types
              .leastCommonSuperType(elementLeft, elementRight)
            AmbiguousMult(
              coerce(coercedLeft, TBag(sharedType)),
              coerce(coercedRight, TBag(sharedType)),
            )
          },
        )
    }
  }

  override def coerceAmbiguousNeq(e: AmbiguousNeq[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case AmbiguousNeq(left, right, vectorInnerType, elementSize) =>
        nonAny(e, left, right, AmbiguousNeq(_, _, vectorInnerType, elementSize))
    }
  }

  override def coerceAmbiguousOr(e: AmbiguousOr[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case AmbiguousOr(left, right) =>
        firstOk(
          e,
          s"Expected both operands to be boolean or a process, but got ${left
              .t} and ${right.t}.",
          AmbiguousOr(bool(left), bool(right)),
          AmbiguousOr(process(left), process(right)),
        )
    }
  }

  override def coerceAmbiguousPlus(e: AmbiguousPlus[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case plus @ AmbiguousPlus(left, right) =>
        firstOk(
          e,
          s"Expected both operands to be numeric, a process, a sequence, set, bag, numeric vector, or string; or a pointer and integer, but got ${left
              .t} and ${right.t}.",
          AmbiguousPlus(int(left), int(right))(plus.blame),
          AmbiguousPlus(boolAndCInt(left), boolAndCInt(right))(plus.blame),
          floatOp2(plus, (l, r) => AmbiguousPlus(l, r)(plus.blame)),
          AmbiguousPlus(rat(left), rat(right))(plus.blame),
          AmbiguousPlus(process(left), process(right))(plus.blame),
          AmbiguousPlus(string(left), string(right))(plus.blame),
          AmbiguousPlus(pointer(left)._1, int(right))(plus.blame), {
            val (coercedLeft, TSeq(elementLeft)) = seq(left)
            val (coercedRight, TSeq(elementRight)) = seq(right)
            val sharedType = Types
              .leastCommonSuperType(elementLeft, elementRight)
            AmbiguousPlus(
              coerce(coercedLeft, TSeq(sharedType)),
              coerce(coercedRight, TSeq(sharedType)),
            )(plus.blame)
          }, {
            val (coercedLeft, TSet(elementLeft)) = set(left)
            val (coercedRight, TSet(elementRight)) = set(right)
            val sharedType = Types
              .leastCommonSuperType(elementLeft, elementRight)
            AmbiguousPlus(
              coerce(coercedLeft, TSet(sharedType)),
              coerce(coercedRight, TSet(sharedType)),
            )(plus.blame)
          }, {
            val (coercedLeft, TBag(elementLeft)) = bag(left)
            val (coercedRight, TBag(elementRight)) = bag(right)
            val sharedType = Types
              .leastCommonSuperType(elementLeft, elementRight)
            AmbiguousPlus(
              coerce(coercedLeft, TBag(sharedType)),
              coerce(coercedRight, TBag(sharedType)),
            )(plus.blame)
          },
          { vectorOp2(plus, (l, r) => AmbiguousPlus(l, r)(plus.blame)) }, {
            val validOperators = plus.getValidOperatorsOf(OperatorLeftPlus())
            validOperators match {
              case Some(Seq(op)) =>
                AmbiguousPlus(cls(left), coerce(right, op.args.head.t))(
                  plus.blame
                )
              case _ =>
                throw IncoercibleText(
                  left,
                  "This expression does not have a matching custom plus operator",
                )
            }
          }, {
            // TODO: Definition of operators should be type checked for arity
            val validOperators = plus.getValidOperatorsOf(OperatorRightPlus())
            validOperators match {
              case Some(Seq(op)) =>
                AmbiguousPlus(cls(right), coerce(left, op.args.head.t))(
                  plus.blame
                )
              case _ =>
                throw IncoercibleText(
                  right,
                  "This expression does not have a matching custom right plus operator",
                )
            }
          },
        )
    }
  }

  override def coerceAmbiguousResult(e: AmbiguousResult[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case AmbiguousResult() => e }
  }

  override def coerceAmbiguousSubscript(
      e: AmbiguousSubscript[Pre]
  ): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case sub @ AmbiguousSubscript(collection, index) =>
        firstOk(
          e,
          s"Expected collection to be a sequence, vector, array, pointer or map, but got ${collection.t}.",
          AmbiguousSubscript(seq(collection)._1, int(index))(sub.blame),
          AmbiguousSubscript(vector(collection)._1, int(index))(sub.blame),
          AmbiguousSubscript(vector(collection)._1, boolAndCInt(index))(
            sub.blame
          ),
          AmbiguousSubscript(array(collection)._1, int(index))(sub.blame),
          AmbiguousSubscript(pointer(collection)._1, int(index))(sub.blame),
          AmbiguousSubscript(pointer(collection)._1, boolAndCInt(index))(
            sub.blame
          ),
          AmbiguousSubscript(
            map(collection)._1,
            coerce(index, map(collection)._2.key),
          )(sub.blame),
        )
    }
  }

  override def coerceAmbiguousThis(e: AmbiguousThis[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case AmbiguousThis() => e }
  }

  override def coerceAmbiguousTruncDiv(e: AmbiguousTruncDiv[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case div @ AmbiguousTruncDiv(left, right) =>
        firstOk(
          e,
          s"Expected both operands to be int, float, vector[int] or vector[float], but got ${left
              .t} and ${right.t}.",
          AmbiguousTruncDiv(int(left), int(right))(div.blame),
          AmbiguousTruncDiv(boolAndCInt(left), boolAndCInt(right))(div.blame),
          floatOp2(div, (l, r) => AmbiguousTruncDiv(l, r)(div.blame)),
          vectorIntOp2(div, (l, r) => AmbiguousTruncDiv(l, r)(div.blame)),
          vectorFloatOp2(div, (l, r) => AmbiguousTruncDiv(l, r)(div.blame)),
        )
    }
  }

  override def coerceAmbiguousTruncMod(e: AmbiguousTruncMod[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case mod @ AmbiguousTruncMod(left, right) =>
        firstOk(
          e,
          s"Expected both operands to be ints or vector[int], but got ${left
              .t} and ${right.t}.",
          AmbiguousTruncMod(int(left), int(right))(mod.blame),
          AmbiguousTruncMod(boolAndCInt(left), boolAndCInt(right))(mod.blame),
          vectorIntOp2(mod, (l, r) => AmbiguousTruncMod(l, r)(mod.blame)),
        )
    }
  }

  override def coerceAnd(e: And[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case And(left, right) => And(bool(left), bool(right)) }
  }

  override def coerceAny(e: Any[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case any @ Any() => Any()(any.blame) }
  }

  override def coerceArraySubscript(e: ArraySubscript[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case a @ ArraySubscript(arr, index) =>
        ArraySubscript(array(arr)._1, int(index))(a.blame)
    }
  }

  override def coerceBagAdd(e: BagAdd[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case BagAdd(xs, ys) =>
        val (left, TBag(leftT)) = bag(xs)
        val (right, TBag(rightT)) = bag(ys)
        val sharedElement = Types.leastCommonSuperType(leftT, rightT)
        BagAdd(
          coerce(left, TBag(sharedElement)),
          coerce(right, TBag(sharedElement)),
        )
    }
  }

  override def coerceBagLargestCommon(e: BagLargestCommon[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case BagLargestCommon(xs, ys) =>
        val (left, TBag(leftT)) = bag(xs)
        val (right, TBag(rightT)) = bag(ys)
        val sharedElement = Types.leastCommonSuperType(leftT, rightT)
        BagLargestCommon(
          coerce(left, TBag(sharedElement)),
          coerce(right, TBag(sharedElement)),
        )
    }
  }

  override def coerceBagMemberCount(e: BagMemberCount[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case BagMemberCount(x, xs) =>
        val (coercedBag, TBag(element)) = bag(xs)
        val sharedType = Types.leastCommonSuperType(x.t, element)
        BagMemberCount(
          coerce(x, sharedType),
          coerce(coercedBag, TBag(sharedType)),
        )
    }
  }

  override def coerceBagMinus(e: BagMinus[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case BagMinus(xs, ys) =>
        val (left, TBag(leftT)) = bag(xs)
        val (right, TBag(rightT)) = bag(ys)
        val sharedElement = Types.leastCommonSuperType(leftT, rightT)
        BagMinus(
          coerce(left, TBag(sharedElement)),
          coerce(right, TBag(sharedElement)),
        )
    }
  }

  override def coerceBipGuardInvocation(
      e: BipGuardInvocation[Pre]
  ): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case bgi @ BipGuardInvocation(obj, ref) =>
        BipGuardInvocation(cls(obj), ref)
    }
  }

  override def coerceBitAnd(e: BitAnd[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case op @ BitAnd(left, right, bits, signed) if op.isOnlyBoolOp =>
        BitAnd(bool(left), bool(right), bits, signed)(op.blame)
      case op @ BitAnd(left, right, bits, signed) =>
        BitAnd(
          bitOperand(left, op.isCIntOp),
          bitOperand(right, op.isCIntOp),
          bits,
          signed,
        )(op.blame)
    }
  }

  override def coerceBitNot(e: BitNot[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case op @ BitNot(arg, bits, signed) =>
        BitNot(int(arg), bits, signed)(op.blame)
    }
  }

  override def coerceBitOr(e: BitOr[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case op @ BitOr(left, right, bits, signed) if op.isOnlyBoolOp =>
        BitOr(bool(left), bool(right), bits, signed)(op.blame)
      case op @ BitOr(left, right, bits, signed) =>
        BitOr(
          bitOperand(left, op.isCIntOp),
          bitOperand(right, op.isCIntOp),
          bits,
          signed,
        )(op.blame)
    }
  }

  override def coerceBitShl(e: BitShl[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case op @ BitShl(left, right, bits, signed) =>
        BitShl(int(left), int(right), bits, signed)(op.blame)
    }
  }

  override def coerceAmbiguousBitShr(e: AmbiguousBitShr[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case op @ AmbiguousBitShr(left, right) =>
        AmbiguousBitShr(int(left), int(right))(op.blame)
    }
  }

  override def coerceBitShr(e: BitShr[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case op @ BitShr(left, right, bits) =>
        BitShr(int(left), int(right), bits)(op.blame)
    }
  }

  override def coerceBitUShr(e: BitUShr[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case op @ BitUShr(left, right, bits, signed) =>
        BitUShr(int(left), int(right), bits, signed)(op.blame)
    }
  }

  override def coerceBitXor(e: BitXor[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case op @ BitXor(left, right, bits, signed) if op.isOnlyBoolOp =>
        BitXor(bool(left), bool(right), bits, signed)(op.blame)
      case op @ BitXor(left, right, bits, signed) =>
        BitXor(
          bitOperand(left, op.isCIntOp),
          bitOperand(right, op.isCIntOp),
          bits,
          signed,
        )(op.blame)
    }
  }

  override def coerceCast(e: Cast[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case Cast(value, typeValue) => Cast(value, typeValue) }
  }

  override def coerceToNonNull(e: ToNonNull[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case t @ ToNonNull(value) => ToNonNull(pointer(value)._1)(t.blame)
    }
  }

  override def coercePointerCast(e: PointerCast[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case PointerCast(value, typeValue, fromSize, toSize) =>
        PointerCast(pointer(value)._1, typeValue, fromSize, toSize)
    }
  }

  override def coerceIntegerPointerCast(
      e: IntegerPointerCast[Pre]
  ): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case IntegerPointerCast(value, typeValue, elementSize) =>
        IntegerPointerCast(value, typeValue, elementSize)
    }
  }

  override def coerceCastFloat(e: CastFloat[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case CastFloat(e, t) =>
        firstOk(
          e,
          s"Can only cast between integer and float or float and float.",
          CastFloat(float(e), t),
          CastFloat(int(e), t),
        )
    }
  }

  override def coerceCCast(e: CCast[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case CCast(e, t) => CCast(e, t) }
  }

  override def coerceCharValue(e: CharValue[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case c @ CharValue(_) => c }
  }

  override def coerceCInvocation(e: CInvocation[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case inv @ CInvocation(applicable, args, givenArgs, yields, reveal) =>
        CInvocation(applicable, args, givenArgs, yields, reveal)(inv.blame)
    }
  }

  override def coerceChoose(e: Choose[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case choose @ Choose(xs) => Choose(set(xs)._1)(choose.blame) }
  }

  override def coerceChooseFresh(e: ChooseFresh[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case choose @ ChooseFresh(xs) => ChooseFresh(set(xs)._1)(choose.blame)
    }
  }

  override def coerceCLiteralArray(e: CLiteralArray[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case CLiteralArray(exprs) => CLiteralArray(exprs) }
  }

  override def coerceCLocal(e: CLocal[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case CLocal(name) => e }
  }

  override def coerceCommitted(e: Committed[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case c @ Committed(obj) => Committed(cls(obj))(c.blame) }
  }

  override def coerceComputationalAnd(e: ComputationalAnd[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case ComputationalAnd(left, right) =>
        ComputationalAnd(bool(left), bool(right))
    }
  }

  override def coerceComputationalOr(e: ComputationalOr[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case ComputationalOr(left, right) =>
        ComputationalOr(bool(left), bool(right))
    }
  }

  override def coerceComputationalXor(e: ComputationalXor[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case ComputationalXor(left, right) =>
        ComputationalXor(bool(left), bool(right))
    }
  }

  override def coerceConcat(e: Concat[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case Concat(xs, ys) =>
        val (coercedXs, TSeq(xElement)) = seq(xs)
        val (coercedYs, TSeq(yElement)) = seq(ys)
        val sharedType = Types.leastCommonSuperType(xElement, yElement)
        Concat(coerce(xs, TSeq(sharedType)), coerce(ys, TSeq(sharedType)))
    }
  }

  override def coerceCons(e: Cons[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case Cons(x, xs) =>
        val (coercedXs, TSeq(element)) = seq(xs)
        val sharedType = Types.leastCommonSuperType(x.t, element)
        Cons(coerce(x, sharedType), coerce(xs, TSeq(sharedType)))
    }
  }

  override def coerceCPPClassMethodOrFieldAccess(
      e: CPPClassMethodOrFieldAccess[Pre]
  ): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case cfa @ CPPClassMethodOrFieldAccess(
            classInstance,
            methodOrFieldName,
          ) =>
        CPPClassMethodOrFieldAccess(classInstance, methodOrFieldName)(cfa.blame)
    }
  }

  override def coerceCPPLambdaDefinition(
      e: CPPLambdaDefinition[Pre]
  ): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case defn @ CPPLambdaDefinition(contract, declarator, body) =>
        CPPLambdaDefinition(contract, declarator, body)(defn.blame)
    }
  }

  override def coerceCPPLambdaRef(e: CPPLambdaRef[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case CPPLambdaRef() => e }
  }

  override def coerceCPPInvocation(e: CPPInvocation[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case inv @ CPPInvocation(applicable, args, givenArgs, yields) =>
        CPPInvocation(applicable, args, givenArgs, yields)(inv.blame)
    }
  }

  override def coerceCPPLiteralArray(e: CPPLiteralArray[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case CPPLiteralArray(exprs) => CPPLiteralArray(exprs) }
  }

  override def coerceCPPLocal(e: CPPLocal[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case CPPLocal(_, _) => e }
  }

  override def coerceSYCLReadWriteAccess(
      e: SYCLReadWriteAccess[Pre]
  ): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case SYCLReadWriteAccess() => e }
  }

  override def coerceSYCLReadOnlyAccess(
      e: SYCLReadOnlyAccess[Pre]
  ): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case SYCLReadOnlyAccess() => e }
  }

  override def coerceSYCLRange(e: SYCLRange[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case SYCLRange(dims) => SYCLRange(dims) }
  }

  override def coerceSYCLNDRange(e: SYCLNDRange[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case SYCLNDRange(globalRange, localRange) =>
        SYCLNDRange(globalRange, localRange)
    }
  }

  override def coerceStringConcat(e: StringConcat[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case StringConcat(left, right) =>
        StringConcat(string(left), string(right))
    }
  }

  override def coerceConstructorInvocation(
      e: ConstructorInvocation[Pre]
  ): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case inv @ ConstructorInvocation(
            ref,
            classTypeArgs,
            args,
            outArgs,
            typeArgs,
            givenMap,
            yields,
          ) =>
        arity(
          ConstructorInvocation(
            ref,
            classTypeArgs,
            coerceArgs(args, ref.decl, inv.typeEnv, canCDemote = true),
            outArgs,
            typeArgs,
            coerceGiven(givenMap, canCDemote = true),
            coerceYields(yields, args.head),
          )(inv.blame)
        )
    }
  }

  override def coerceCFieldAccess(e: CFieldAccess[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case acc @ CFieldAccess(struct, field) =>
        CFieldAccess(struct, field)(acc.blame)
    }
  }

  override def coerceCStructDeref(e: CStructDeref[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case deref @ CStructDeref(struct, field) =>
        CStructDeref(struct, field)(deref.blame)
    }
  }

  override def coerceCurPerm(e: CurPerm[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case CurPerm(loc) => CurPerm(loc) }
  }

  override def coerceCurrentThreadId(e: CurrentThreadId[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case CurrentThreadId() => CurrentThreadId() }
  }

  override def coerceDeref(e: Deref[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      // case deref @ DerefVeyMontThread(ref) =>
      // DerefVeyMontThread( TVeyMontThread[Pre](ref))
      case deref @ Deref(obj, ref) => Deref(cls(obj), ref)(deref.blame)
    }
  }

  override def coerceDerefHeapVariable(e: DerefHeapVariable[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case deref @ DerefHeapVariable(ref) => DerefHeapVariable(ref)(deref.blame)
    }
  }

  override def coerceDerefPointer(e: DerefPointer[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case deref @ DerefPointer(p) => DerefPointer(pointer(p)._1)(deref.blame)
    }
  }

  override def coerceDrop(e: Drop[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case Drop(xs, count) => Drop(seq(xs)._1, int(count)) }
  }

  override def coerceEmpty(e: Empty[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case Empty(obj) => Empty(sized(obj)._1) }
  }

  override def coerceEmptyProcess(e: EmptyProcess[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case EmptyProcess() => EmptyProcess() }
  }

  override def coerceEnumUse(e: EnumUse[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case use @ EnumUse(enum, const) => use }
  }

  override def coerceEq(e: Eq[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case Eq(left, right) => nonAny(e, left, right, Eq(_, _)) }
  }

  override def coerceEitherLeft(e: EitherLeft[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case EitherLeft(e) => EitherLeft(e) }
  }

  override def coerceEitherRight(e: EitherRight[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case EitherRight(e) => EitherRight(e) }
  }

  override def coerceEndpointName(e: EndpointName[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case EndpointName(ref) => EndpointName(ref) }
  }

  override def coerceExists(e: Exists[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case Exists(bindings, triggers, body) =>
        Exists(bindings, triggers, bool(body))
    }
  }

  override def coerceExp(e: Exp[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case exp @ Exp(left, right) =>
        firstOk(
          e,
          s"Expected both operands to be numeric, but got ${left.t} and ${right.t}.",
          Exp(int(left), int(right)),
          floatOp2(exp, (l, r) => Exp(l, r)),
          Exp(rat(left), rat(right)),
        )
    }
  }

  override def coerceFloatDiv(e: FloatDiv[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case div @ FloatDiv(left, right) =>
        floatOp2(div, (l, r) => FloatDiv(l, r)(div.blame))
    }
  }

  override def coerceFloorDiv(e: FloorDiv[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case div @ FloorDiv(left, right) =>
        FloorDiv(int(left), int(right))(div.blame)
    }
  }

  override def coerceForall(e: Forall[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case Forall(bindings, triggers, body) =>
        Forall(bindings, triggers, bool(body))
    }
  }

  override def coerceForPerm(e: ForPerm[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case ForPerm(bindings, loc, body) => ForPerm(bindings, loc, bool(body))
    }
  }

  override def coerceForPermWithValue(e: ForPermWithValue[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case ForPermWithValue(binding, body) =>
        ForPermWithValue(binding, bool(body))(e.blame)
    }
  }

  override def coerceFunctionInvocation(
      e: FunctionInvocation[Pre]
  ): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case inv @ FunctionInvocation(
            ref,
            args,
            typeArgs,
            givenMap,
            yields,
            reveal,
          ) =>
        arity(
          FunctionInvocation(
            ref,
            coerceArgs(args, ref.decl, inv.typeEnv, canCDemote = true),
            typeArgs,
            coerceGiven(givenMap, canCDemote = true),
            coerceYields(yields, inv),
            reveal,
          )(inv.blame)
        )
    }
  }

  override def coerceGetLeft(e: GetLeft[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case get @ GetLeft(e) => GetLeft(either(e)._1)(get.blame) }
  }

  override def coerceGetRight(e: GetRight[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case get @ GetRight(e) => GetRight(either(e)._1)(get.blame) }
  }

  override def coerceGlobalThreadId(e: GlobalThreadId[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case GlobalThreadId() => GlobalThreadId() }
  }

  override def coerceGpgpuCudaKernelInvocation(
      e: GpgpuCudaKernelInvocation[Pre]
  ): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case e @ GpgpuCudaKernelInvocation(
            kernel,
            blocks,
            threads,
            sharedMemBytes,
            args,
            givenArgs,
            yields,
          ) =>
        GpgpuCudaKernelInvocation(
          kernel,
          int(blocks),
          int(threads),
          sharedMemBytes.map(int),
          args,
          givenArgs,
          yields,
        )(e.blame)
    }
  }

  override def coerceGreater(e: Greater[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case g @ Greater(left, right) =>
        firstOk(
          e,
          s"Expected both operands to be numeric, but got ${left.t} and ${right.t}.",
          Greater(int(left), int(right)),
          floatOp2(g, (l, r) => Greater(l, r)),
          Greater(rat(left), rat(right)),
        )
    }
  }

  override def coerceGreaterEq(e: GreaterEq[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case g @ GreaterEq(left, right) =>
        firstOk(
          e,
          s"Expected both operands to be numeric, but got ${left.t} and ${right.t}.",
          GreaterEq(int(left), int(right)),
          floatOp2(g, (l, r) => GreaterEq(l, r)),
          GreaterEq(rat(left), rat(right)),
        )
    }
  }

  override def coerceHead(e: Head[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case head @ Head(xs) => Head(seq(xs)._1)(head.blame) }
  }

  override def coerceHeld(e: Held[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case Held(obj) => Held(cls(obj)) }
  }

  override def coerceIdleToken(e: IdleToken[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case IdleToken(thread) => IdleToken(cls(thread)) }
  }

  override def coerceImplies(e: Implies[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case Implies(left, right) => Implies(bool(left), res(right)) }
  }

  override def coerceFunctionOf(e: FunctionOf[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case FunctionOf(e, ref) => FunctionOf(e, ref) }
  }

  override def coerceFreePointer(e: FreePointer[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case f @ FreePointer(p) => FreePointer(pointer(p)._1)(f.blame) }
  }

  override def coerceInlinePattern(e: InlinePattern[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case InlinePattern(inner, parent, group) =>
        InlinePattern(inner, parent, group)
    }
  }

  override def coerceInstanceFunctionInvocation(
      e: InstanceFunctionInvocation[Pre]
  ): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case inv @ InstanceFunctionInvocation(
            obj,
            ref,
            args,
            typeArgs,
            givenMap,
            yields,
          ) =>
        arity(
          InstanceFunctionInvocation(
            cls(obj),
            ref,
            coerceArgs(args, ref.decl, inv.typeEnv, canCDemote = true),
            typeArgs,
            coerceGiven(givenMap, canCDemote = true),
            coerceYields(yields, inv),
          )(inv.blame)
        )
    }
  }

  override def coerceInstanceOf(e: InstanceOf[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case InstanceOf(value, typeValue) => InstanceOf(value, typeValue)
    }
  }

  override def coerceIsLeft(e: IsLeft[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case IsLeft(e) => IsLeft(either(e)._1) }
  }

  override def coerceIsRight(e: IsRight[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case IsRight(e) => IsRight(either(e)._1) }
  }

  override def coerceJavaDeref(e: JavaDeref[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case deref @ JavaDeref(obj, field) => e }
  }

  override def coerceJavaInvocation(e: JavaInvocation[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case inv @ JavaInvocation(
            obj,
            typeParams,
            method,
            arguments,
            givenArgs,
            yields,
          ) =>
        e
    }
  }

  override def coerceJavaLiteralArray(e: JavaLiteralArray[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case JavaLiteralArray(exprs) => JavaLiteralArray(exprs) }
  }

  override def coerceJavaLocal(e: JavaLocal[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case JavaLocal(name) => e }
  }

  override def coerceJavaNewClass(e: JavaNewClass[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case JavaNewClass(args, typeArgs, name, givenMap, yields) => e }
  }

  override def coerceJavaNewDefaultArray(
      e: JavaNewDefaultArray[Pre]
  ): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case JavaNewDefaultArray(baseType, specifiedDims, moreDims) => e }
  }

  override def coerceJavaNewLiteralArray(
      e: JavaNewLiteralArray[Pre]
  ): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case JavaNewLiteralArray(baseType, dims, initializer) => e }
  }

  override def coerceJavaStringValue(e: JavaStringValue[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case str @ JavaStringValue(_, _) => str }
  }

  override def coerceSizeOf(e: SizeOf[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case sizeof @ SizeOf(_) => sizeof }
  }

  override def coerceStringValue(e: StringValue[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case str @ StringValue(_) => str }
  }

  override def coerceJoinToken(e: JoinToken[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case JoinToken(thread) => JoinToken(cls(thread)) }
  }

  override def coerceLength(e: Length[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case length @ Length(arr) => Length(array(arr)._1)(length.blame) }
  }

  override def coerceLess(e: Less[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case Less(left, right) =>
        firstOk(
          e,
          s"Expected both operands to be numeric, but got ${left.t} and ${right.t}.",
          Less(int(left), int(right)),
          Less(rat(left), rat(right)),
        )
    }
  }

  override def coerceLessEq(e: LessEq[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case l @ LessEq(left, right) =>
        firstOk(
          e,
          s"Expected both operands to be numeric, but got ${left.t} and ${right.t}.",
          LessEq(int(left), int(right)),
          floatOp2(l, (l, r) => LessEq(l, r)),
          LessEq(rat(left), rat(right)),
        )
    }
  }

  override def coerceLet(e: Let[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case Let(binding, value, main) =>
        Let(binding, coerce(value, binding.t), main)
    }
  }

  override def coerceLetSuchThat(e: LetSuchThat[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case let @ LetSuchThat(binding, condition, main) =>
        LetSuchThat(binding, bool(condition), main)(let.blame)
    }
  }

  override def coerceLiteralBag(e: LiteralBag[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case LiteralBag(element, values) =>
        LiteralBag(element, values.map(coerce(_, element)))
    }
  }

  override def coerceLiteralMap(e: LiteralMap[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case LiteralMap(k, v, values) =>
        LiteralMap(
          k,
          v,
          values.map { case (valueK, valueV) =>
            (coerce(valueK, k), coerce(valueV, v))
          },
        )
    }
  }

  override def coerceLiteralSeq(e: LiteralSeq[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case LiteralSeq(element, values) =>
        LiteralSeq(element, values.map(coerce(_, element)))
    }
  }

  override def coerceLiteralSet(e: LiteralSet[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case LiteralSet(element, values) =>
        LiteralSet(element, values.map(coerce(_, element)))
    }
  }

  override def coerceLiteralVector(e: LiteralVector[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case LiteralVector(element, values) =>
        LiteralVector(element, values.map(coerce(_, element)))
    }
  }

  override def coerceLiteralTuple(e: LiteralTuple[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case LiteralTuple(ts, values) =>
        LiteralTuple(ts, values.zip(ts).map { case (v, t) => coerce(v, t) })
    }
  }

  // DummyConstant is only used for type inference and must not appear in the
  // AST after a rewrite, so coercing it is an error.
  override def coerceDummyConstant(e: DummyConstant[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    throw new MatchError(e)
  }

  override def coerceLocal(e: Local[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case Local(ref) => Local(ref) }
  }

  override def coerceHeapLocal(e: HeapLocal[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case HeapLocal(ref) => HeapLocal(ref) }
  }

  override def coerceGpuThreadIdx(e: GpuThreadIdx[Pre]): Expr[Pre] = e
  override def coerceGpuBlockIdx(e: GpuBlockIdx[Pre]): Expr[Pre] = e
  override def coerceGpuBlockDim(e: GpuBlockDim[Pre]): Expr[Pre] = e
  override def coerceGpuGridDim(e: GpuGridDim[Pre]): Expr[Pre] = e
  override def coerceGpuWorkDim(e: GpuWorkDim[Pre]): Expr[Pre] = e
  override def coerceCPPCast(e: CPPCast[Pre]): Expr[Pre] = e

  override def coerceCPPCudaKernelLaunch(
      e: CPPCudaKernelLaunch[Pre]
  ): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case launch @ CPPCudaKernelLaunch(
            kernel,
            blocks,
            threads,
            sharedMemBytes,
            stream,
            args,
            givenArgs,
            yields,
            hostFunction,
          ) =>
        // A launch dimension is an integer or a dim3
        def dim(e: Expr[Pre]): Expr[Pre] =
          vct.col.resolve.lang.CPP.unwrappedType(e.t) match {
            case _: CPPTClass[Pre] => e
            case _ => int(e)
          }
        CPPCudaKernelLaunch(
          kernel,
          dim(blocks),
          dim(threads),
          sharedMemBytes.map(int),
          stream.map(int),
          args,
          givenArgs,
          yields,
          hostFunction,
        )(launch.blame)
    }
  }
  override def coerceGpuLinearId(e: GpuLinearId[Pre]): Expr[Pre] = e
  override def coerceGpuSharedMemSize(e: GpuSharedMemSize[Pre]): Expr[Pre] = e

  override def coerceGpuKernelLaunch(e: GpuKernelLaunch[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case launch @ GpuKernelLaunch(
            kernel,
            gridDims,
            blockDims,
            args,
            sharedSizes,
            givenArgs,
            yields,
            stream,
            streamSources,
          ) =>
        GpuKernelLaunch(
          kernel,
          gridDims.map(int),
          blockDims.map(int),
          args.zip(kernel.decl.params).map { case (value, param) =>
            coerce(value, param.t, canCDemote = true)
          },
          sharedSizes.map(int),
          coerceGiven(givenArgs, canCDemote = true),
          coerceYields(yields, launch),
          stream.map(int),
          streamSources.map(int),
        )(launch.blame)
    }
  }

  override def coerceStreamView(e: StreamView[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case view @ StreamView(stream, p) =>
        StreamView(int(stream), pointer(p)._1)(view.blame)
    }
  }
  override def coerceStreamInvocation(e: StreamInvocation[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case StreamInvocation(stream, sources, inv) =>
        StreamInvocation(int(stream), sources.map(int), inv)
    }
  }
  override def coerceLocalThreadId(e: LocalThreadId[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case LocalThreadId() => LocalThreadId() }
  }

  override def coerceMapCons(e: MapCons[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case MapCons(m, k, v) =>
        val (coercedMap, mapType) = map(m)
        val sharedType = Types.leastCommonSuperType(mapType.value, v.t)
        MapCons(
          coerce(coercedMap, TMap(mapType.key, sharedType)),
          coerce(k, mapType.key),
          coerce(v, sharedType),
        )
    }
  }

  override def coerceMapDisjoint(e: MapDisjoint[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case MapDisjoint(left, right) =>
        val (coercedLeft, leftType) = map(left)
        val (coercedRight, rightType) = map(right)

        if (leftType.key != rightType.key)
          throw IncoercibleExplanation(
            e,
            s"Expected both operands to have a map type of which the key type is equal, " +
              s"but got ${leftType.key} and ${rightType.key}",
          )

        val sharedType = Types
          .leastCommonSuperType(leftType.value, rightType.value)
        val mapType = TMap(leftType.key, sharedType)
        MapDisjoint(coerce(coercedLeft, mapType), coerce(coercedRight, mapType))
    }
  }

  override def coerceMapEq(e: MapEq[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case MapEq(left, right) =>
        val (coercedLeft, leftType) = map(left)
        val (coercedRight, rightType) = map(right)

        if (leftType.key != rightType.key)
          throw IncoercibleExplanation(
            e,
            s"Expected both operands to have a map type of which the key type is equal, " +
              s"but got ${leftType.key} and ${rightType.key}",
          )

        val sharedType = Types
          .leastCommonSuperType(leftType.value, rightType.value)
        val mapType = TMap(leftType.key, sharedType)
        MapEq(coerce(coercedLeft, mapType), coerce(coercedRight, mapType))
    }
  }

  override def coerceMapGet(e: MapGet[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case get @ MapGet(m, k) =>
        val (coercedMap, mapType) = map(m)
        MapGet(coercedMap, coerce(k, mapType.key))(get.blame)
    }
  }

  override def coerceMapItemSet(e: MapItemSet[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case MapItemSet(m) => MapItemSet(map(m)._1) }
  }

  override def coerceMapKeySet(e: MapKeySet[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case MapKeySet(m) => MapKeySet(map(m)._1) }
  }

  override def coerceMapMember(e: MapMember[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case MapMember(x, xs) =>
        val (coercedMap, mapType) = map(xs)
        MapMember(coerce(x, mapType.key), coercedMap)
    }
  }

  override def coerceMapRemove(e: MapRemove[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case MapRemove(m, k) =>
        val (coercedMap, mapType) = map(m)
        MapRemove(coercedMap, coerce(k, mapType.key))
    }
  }

  override def coerceMapValueSet(e: MapValueSet[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case MapValueSet(m) => MapValueSet(map(m)._1) }
  }

  override def coerceMatrixCompare(e: MatrixCompare[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case MatrixCompare(left, right) =>
        val (coercedLeft, leftType) = matrix(left)
        val (coercedRight, rightType) = matrix(right)
        val sharedType = Types
          .leastCommonSuperType(leftType.element, rightType.element)
        MatrixCompare(
          coerce(coercedLeft, TMatrix(sharedType)),
          coerce(coercedRight, TMatrix(sharedType)),
        )
    }
  }

  override def coerceMatrixRepeat(e: MatrixRepeat[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case MatrixRepeat(e) => MatrixRepeat(e) }
  }

  override def coerceMatrixSum(e: MatrixSum[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case MatrixSum(indices, mat) =>
        MatrixSum(
          coerce(indices, TSeq[Pre](TInt())),
          coerce(mat, TSeq[Pre](TRational())),
        )
    }
  }

  override def coerceMethodInvocation(e: MethodInvocation[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case inv @ MethodInvocation(
            obj,
            ref,
            args,
            outArgs,
            typeArgs,
            givenMap,
            yields,
          ) =>
        arity(
          MethodInvocation(
            obj,
            ref,
            coerceArgs(args, ref.decl, inv.typeEnv, canCDemote = true),
            outArgs,
            typeArgs,
            coerceGiven(givenMap, canCDemote = true),
            coerceYields(yields, inv),
          )(inv.blame)
        )
    }
  }

  override def coerceMinus(e: Minus[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case minus @ Minus(left, right) =>
        firstOk(
          e,
          s"Expected both operands to be numeric, but got ${left.t} and ${right.t}.",
          Minus(int(left), int(right)),
          floatOp2(minus, (l, r) => Minus(l, r)),
          Minus(rat(left), rat(right)),
        )
    }
  }

  override def coerceMod(e: Mod[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case div @ Mod(left, right) => Mod(int(left), int(right))(div.blame)
    }
  }

  override def coerceModelAbstractState(
      e: ModelAbstractState[Pre]
  ): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case ModelAbstractState(m, state) =>
        ModelAbstractState(model(m)._1, bool(state))
    }
  }

  override def coerceModelChoose(e: ModelChoose[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case ModelChoose(m, perm, totalProcess, choice) =>
        ModelChoose(
          model(m)._1,
          rat(perm),
          process(totalProcess),
          process(choice),
        )
    }
  }

  override def coerceModelCreate(e: ModelCreate[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case ModelCreate(m, init) => ModelCreate(model(m)._1, process(init))
    }
  }

  override def coerceModelDeref(e: ModelDeref[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case deref @ ModelDeref(obj, ref) =>
        ModelDeref(model(obj)._1, ref)(deref.blame)
    }
  }

  override def coerceModelDestroy(e: ModelDestroy[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case ModelDestroy(m) => ModelDestroy(model(m)._1) }
  }

  override def coerceModelMerge(e: ModelMerge[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case ModelMerge(m, leftPerm, leftProcess, rightPerm, rightProcess) =>
        ModelMerge(
          model(m)._1,
          rat(leftPerm),
          process(leftProcess),
          rat(rightPerm),
          process(rightProcess),
        )
    }
  }

  override def coerceModelNew(e: ModelNew[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case ModelNew(ref) => ModelNew(ref) }
  }

  override def coerceModelPerm(e: ModelPerm[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case ModelPerm(loc, perm) => ModelPerm(loc, rat(perm)) }
  }

  override def coerceModelSplit(e: ModelSplit[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case ModelSplit(m, leftPerm, leftProcess, rightPerm, rightProcess) =>
        ModelSplit(
          model(m)._1,
          rat(leftPerm),
          process(leftProcess),
          rat(rightPerm),
          process(rightProcess),
        )
    }
  }

  override def coerceModelState(e: ModelState[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case ModelState(m, perm, state) =>
        ModelState(model(m)._1, rat(perm), process(state))
    }
  }

  override def coerceMult(e: Mult[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case mult @ Mult(left, right) =>
        firstOk(
          e,
          s"Expected both operands to be numeric, but got ${left.t} and ${right.t}.",
          Mult(int(left), int(right)),
          floatOp2(mult, (l, r) => Mult(l, r)),
          Mult(rat(left), rat(right)),
        )
    }
  }

  override def coerceNdIndex(e: NdIndex[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case NdIndex(indices, dimensions) =>
        NdIndex(indices.map(int), dimensions.map(int))
    }
  }

  override def coerceNdLength(e: NdLength[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case NdLength(dimensions) => NdLength(dimensions.map(int)) }
  }

  override def coerceNdPartialIndex(e: NdPartialIndex[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case NdPartialIndex(indices, linearIndex, dimensions) =>
        NdPartialIndex(indices.map(int), int(linearIndex), dimensions.map(int))
    }
  }

  override def coerceNeq(e: Neq[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case Neq(left, right) => nonAny(e, left, right, Neq(_, _)) }
  }

  override def coerceNewArray(e: NewArray[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case na @ NewArray(element, dims, moreDims, initialize) =>
        NewArray(element, dims.map(int), moreDims, initialize)(na.blame)
    }
  }

  override def coerceNewPointer(e: NewPointer[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case na @ NewPointer(element, size, unique) =>
        NewPointer(element, size, unique)(na.blame)
    }
  }

  override def coerceNewConstPointer(e: NewConstPointer[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case nca @ NewConstPointer(element, size) =>
        NewConstPointer(element, size)(nca.blame)
    }
  }

  override def coerceNewNonNullPointer(e: NewNonNullPointer[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case na @ NewNonNullPointer(element, size, unique) =>
        NewNonNullPointer(element, size, unique)(na.blame)
    }
  }

  override def coerceNewNonNullConstPointer(
      e: NewNonNullConstPointer[Pre]
  ): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case nca @ NewNonNullConstPointer(element, size) =>
        NewNonNullConstPointer(element, size)(nca.blame)
    }
  }

  override def coerceNewPointerArray(e: NewPointerArray[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case npa @ NewPointerArray(element, dimensions, unique) =>
        NewPointerArray(element, dimensions, unique)(npa.blame)
    }
  }

  override def coerceNewConstPointerArray(
      e: NewConstPointerArray[Pre]
  ): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case npa @ NewConstPointerArray(element, dimensions) =>
        NewConstPointerArray(element, dimensions)(npa.blame)
    }
  }

  override def coerceNewObject(e: NewObject[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case NewObject(cls) => NewObject(cls) }
  }

  override def coerceNewObjectUnique(e: NewObjectUnique[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case NewObjectUnique(cls, m) => NewObjectUnique(cls, m) }
  }

  override def coerceNoPerm(e: NoPerm[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case NoPerm() => NoPerm() }
  }

  override def coerceNot(e: Not[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case Not(arg) => Not(bool(arg)) }
  }

  override def coerceNull(e: Null[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case Null() => Null() }
  }

  override def coerceOld(e: Old[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case old @ Old(expr, at) => Old(expr, at)(old.blame) }
  }

  override def coerceOptEmpty(e: OptEmpty[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case OptEmpty(opt) => OptEmpty(option(opt)._1) }
  }

  override def coerceOptGet(e: OptGet[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case get @ OptGet(opt) => OptGet(option(opt)._1)(get.blame) }
  }

  override def coerceOptGetOrElse(e: OptGetOrElse[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case OptGetOrElse(opt, alt) =>
        val (coercedOpt, optType) = option(opt)
        val sharedType = Types.leastCommonSuperType(alt.t, optType.element)
        OptGetOrElse(
          coerce(coercedOpt, TOption(sharedType)),
          coerce(alt, sharedType),
        )
    }
  }

  override def coerceOptNone(e: OptNone[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case OptNone() => OptNone() }
  }

  override def coerceOptNoneTyped(e: OptNoneTyped[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case OptNoneTyped(t) => OptNoneTyped(t) }
  }

  override def coerceOptSome(e: OptSome[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case OptSome(e) => OptSome(e) }
  }

  override def coerceOptSomeTyped(e: OptSomeTyped[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case OptSomeTyped(t, e) => OptSomeTyped(t, coerce(e, t)) }
  }

  override def coerceOr(e: Or[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case Or(left, right) => Or(bool(left), bool(right)) }
  }

  override def coercePerm(e: Perm[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case Perm(loc, perm) => Perm(loc, rat(perm)) }
  }

  override def coercePermPointer(e: PermPointer[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case PermPointer(p, len, perm) =>
        PermPointer(pointer(p)._1, int(len), rat(perm))
    }
  }

  override def coercePermPointerIndex(e: PermPointerIndex[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case PermPointerIndex(p, idx, perm) =>
        PermPointerIndex(pointer(p)._1, int(idx), rat(perm))
    }
  }

  override def coercePermutation(e: Permutation[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case Permutation(left, right) =>
        val (coercedLeft, leftType) = seq(left)
        val (coercedRight, rightType) = seq(right)
        val sharedType = Types
          .leastCommonSuperType(leftType.element, rightType.element)
        Permutation(
          coerce(left, TSeq(sharedType)),
          coerce(right, TSeq(sharedType)),
        )
    }
  }

  override def coercePlus(e: Plus[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case plus @ Plus(left, right) =>
        firstOk(
          e,
          s"Expected both operands to be numeric, but got ${left.t} and ${right.t}.",
          Plus(int(left), int(right)),
          floatOp2(plus, (l, r) => Plus(l, r)),
          Plus(rat(left), rat(right)),
        )
    }
  }

  override def coercePointerAdd(e: PointerAdd[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case add @ PointerAdd(p, offset) =>
        PointerAdd(pointer(p)._1, int(offset))(add.blame)
    }
  }

  override def coercePointerToAdt(e: PointerToAdt[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case to @ PointerToAdt(p, t) => PointerToAdt(pointer(p)._1, t)(to.blame)
    }
  }

  override def coercePointerBlock(e: PointerBlock[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case blck @ PointerBlock(p) => PointerBlock(pointer(p)._1)(blck.blame)
    }
  }

  override def coercePointerAddress(e: PointerAddress[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case addr @ PointerAddress(p, elementSize) =>
        PointerAddress(pointer(p)._1, elementSize)(addr.blame)
    }
  }

  override def coercePointerBlockLength(
      e: PointerBlockLength[Pre]
  ): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case len @ PointerBlockLength(p) =>
        PointerBlockLength(pointer(p)._1)(len.blame)
    }
  }

  override def coerceInitialized(e: Initialized[Pre]): Expr[Pre] = e

  override def coercePointerBlockOffset(
      e: PointerBlockOffset[Pre]
  ): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case off @ PointerBlockOffset(p) =>
        PointerBlockOffset(pointer(p)._1)(off.blame)
    }
  }

  override def coercePointerLength(e: PointerLength[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case len @ PointerLength(p) => PointerLength(pointer(p)._1)(len.blame)
    }
  }

  override def coercePointerArraySubscript(
      e: PointerArraySubscript[Pre]
  ): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case get @ PointerArraySubscript(a, index) =>
        if (a.t.asPointerArray.isDefined)
          PointerArraySubscript(a, int(index))(get.blame)
        else
          throw IncoercibleText(a, s"pointer array")
    }
  }

  override def coercePointerSubscript(e: PointerSubscript[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case get @ PointerSubscript(p, index) =>
        PointerSubscript(pointer(p)._1, int(index))(get.blame)
    }
  }

  override def coercePointerEq(e: PointerEq[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case PointerEq(l, r, elementSize) =>
        PointerEq(pointer(l)._1, pointer(r)._1, elementSize)
    }
  }

  override def coercePointerNeq(e: PointerNeq[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case PointerNeq(l, r, elementSize) =>
        PointerNeq(pointer(l)._1, pointer(r)._1, elementSize)
    }
  }

  override def coercePointerGreater(e: PointerGreater[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case PointerGreater(l, r, elementSize) =>
        PointerGreater(pointer(l)._1, pointer(r)._1, elementSize)
    }
  }

  override def coercePointerLess(e: PointerLess[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case PointerLess(l, r, elementSize) =>
        PointerLess(pointer(l)._1, pointer(r)._1, elementSize)
    }
  }

  override def coercePointerGreaterEq(e: PointerGreaterEq[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case PointerGreaterEq(l, r, elementSize) =>
        PointerGreaterEq(pointer(l)._1, pointer(r)._1, elementSize)
    }
  }

  override def coercePointerLessEq(e: PointerLessEq[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case PointerLessEq(l, r, elementSize) =>
        PointerLessEq(pointer(l)._1, pointer(r)._1, elementSize)
    }
  }

  override def coercePointsTo(e: PointsTo[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case PointsTo(loc, perm, value) =>
        PointsTo(loc, rat(perm), coerce(value, loc.t))
    }
  }

  override def coercePolarityDependent(e: PolarityDependent[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case PolarityDependent(onInhale, onExhale) =>
        PolarityDependent(res(onInhale), res(onExhale))
    }
  }

  override def coercePostAssignExpression(
      e: PostAssignExpression[Pre]
  ): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case ass @ PostAssignExpression(target, value) =>
        PostAssignExpression(
          target,
          coerce(value, target.t, canCDemote = true),
        )(ass.blame)
    }
  }

  override def coercePreAssignExpression(
      e: PreAssignExpression[Pre]
  ): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case ass @ PreAssignExpression(target, value) =>
        PreAssignExpression(target, coerce(value, target.t, canCDemote = true))(
          ass.blame
        )
    }
  }

  override def coercePredicateApplyExpr(
      e: PredicateApplyExpr[Pre]
  ): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case PredicateApplyExpr(apply) => PredicateApplyExpr(apply) }
  }

  override def coerceProcedureInvocation(
      e: ProcedureInvocation[Pre]
  ): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case inv @ ProcedureInvocation(
            ref,
            args,
            outArgs,
            typeArgs,
            givenMap,
            yields,
            reveal,
          ) =>
        arity(
          ProcedureInvocation(
            ref,
            coerceArgs(args, ref.decl, inv.typeEnv, canCDemote = true),
            outArgs,
            typeArgs,
            coerceGiven(givenMap, canCDemote = true),
            coerceYields(yields, inv),
            reveal,
          )(inv.blame)
        )
    }
  }

  override def coerceLLVMFunctionInvocation(
      e: LLVMFunctionInvocation[Pre]
  ): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case inv @ LLVMFunctionInvocation(ref, args, givenMap, yields) =>
        LLVMFunctionInvocation(ref, args, givenMap, yields)(inv.blame)
    }
  }

  override def coerceLLVMWrapperInvocation(
      e: LLVMWrapperInvocation[Pre]
  ): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case inv @ LLVMWrapperInvocation(ref, callArgs) =>
        LLVMWrapperInvocation(ref, callArgs)(inv.blame)
    }
  }

  override def coerceLLVMAmbiguousFunctionInvocation(
      e: LLVMAmbiguousFunctionInvocation[Pre]
  ): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case inv @ LLVMAmbiguousFunctionInvocation(
            name,
            args,
            givenMap,
            yields,
          ) =>
        LLVMAmbiguousFunctionInvocation(name, args, givenMap, yields)(inv.blame)
    }
  }

  override def coerceProcessApply(e: ProcessApply[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case ProcessApply(process, args) =>
        ProcessApply(process, coerceArgs(args, process.decl))
    }
  }

  override def coerceProcessChoice(e: ProcessChoice[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case ProcessChoice(left, right) =>
        ProcessChoice(process(left), process(right))
    }
  }

  override def coerceProcessPar(e: ProcessPar[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case ProcessPar(left, right) => ProcessPar(process(left), process(right))
    }
  }

  override def coerceProcessSelect(e: ProcessSelect[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case ProcessSelect(cond, whenTrue, whenFalse) =>
        ProcessSelect(bool(cond), process(whenTrue), process(whenFalse))
    }
  }

  override def coerceProcessSeq(e: ProcessSeq[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case ProcessSeq(left, right) => ProcessSeq(process(left), process(right))
    }
  }

  override def coerceProduct(e: Product[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case Product(bindings, condition, main) =>
        Product(bindings, bool(condition), int(main))
    }
  }

  override def coerceProverFunctionInvocation(
      e: ProverFunctionInvocation[Pre]
  ): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case ProverFunctionInvocation(ref, args) =>
        ProverFunctionInvocation(ref, coerceArgs(args, ref.decl))
    }
  }

  override def coercePVLChorPerm(e: PVLChorPerm[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case p @ PVLChorPerm(endpoint, loc, perm) =>
        PVLChorPerm(endpoint, loc, rat(perm))
    }
  }

  override def coercePVLDeref(e: PVLDeref[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case PVLDeref(obj, field) => e }
  }

  override def coercePVLInvocation(e: PVLInvocation[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case PVLInvocation(obj, method, args, typeArgs, givenArgs, yields, _) => e
    }
  }

  override def coercePVLLocal(e: PVLLocal[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case PVLLocal(name) => e }
  }

  override def coercePVLNew(e: PVLNew[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case PVLNew(t, typeArgs, args, givenMap, yields) => e }
  }

  override def coerceRange(e: Range[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case Range(from, to) => Range(int(from), int(to)) }
  }

  override def coerceRangeSet(e: RangeSet[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case RangeSet(from, to) => RangeSet(int(from), int(to)) }
  }

  override def coerceRatDiv(e: RatDiv[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case div @ RatDiv(left, right) =>
        firstOk(
          e,
          s"Expected both operands to be rational.",
          // PB: horrible hack: Div ends up being silver.PermDiv, which expects an integer divisor. In other cases,
          // we just hope the silver type-check doesn't complain, since in z3 it is uniformly `/` for mixed integers
          // and rationals.
          RatDiv(rat(left), int(right))(div.blame),
          RatDiv(rat(left), rat(right))(div.blame),
        )
    }
  }

  override def coerceReadPerm(e: ReadPerm[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case ReadPerm() => ReadPerm() }
  }

  override def coerceRemoveAt(e: RemoveAt[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case RemoveAt(xs, i) => RemoveAt(seq(xs)._1, int(i)) }
  }

  override def coerceResourceOfResourceValue(
      e: ResourceOfResourceValue[Pre]
  ): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case ResourceOfResourceValue(r) =>
        ResourceOfResourceValue(coerce(r, TResourceVal()))
    }
  }

  override def coerceResourceValue(e: ResourceValue[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case ResourceValue(r) => ResourceValue(res(r)) }
  }

  override def coerceResult(e: Result[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case Result(ref) => Result(ref) }
  }

  override def coerceScale(e: Scale[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case s @ Scale(scale, r) => Scale(rat(scale), res(r))(s.blame) }
  }

  override def coerceScaleByParBlock(e: ScaleByParBlock[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case ScaleByParBlock(ref, r) => ScaleByParBlock(ref, res(r)) }
  }

  override def coerceScopedExpr(e: ScopedExpr[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case ScopedExpr(locals, body) => ScopedExpr(locals, body) }
  }

  override def coerceSelect(e: Select[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case Select(condition, whenTrue, whenFalse) =>
        nonAny(e, whenTrue, whenFalse, Select(bool(condition), _, _))
    }
  }

  override def coerceSeqMember(e: SeqMember[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case SeqMember(x, xs) =>
        val (coercedSeq, seqType) = seq(xs)
        val sharedType = Types.leastCommonSuperType(x.t, seqType.element)
        SeqMember(coerce(x, sharedType), coerce(coercedSeq, TSeq(sharedType)))
    }
  }

  override def coerceSeqSubscript(e: SeqSubscript[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case get @ SeqSubscript(xs, index) =>
        SeqSubscript(seq(xs)._1, int(index))(get.blame)
    }
  }

  override def coerceSeqUpdate(e: SeqUpdate[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case update @ SeqUpdate(xs, i, x) =>
        val (coercedSeq, seqType) = seq(xs)
        val sharedType = Types.leastCommonSuperType(x.t, seqType.element)
        SeqUpdate(
          coerce(coercedSeq, TSeq(sharedType)),
          int(i),
          coerce(x, sharedType),
        )
    }
  }

  override def coerceSetIntersection(e: SetIntersection[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case SetIntersection(xs, ys) =>
        val (left, TSet(leftT)) = set(xs)
        val (right, TSet(rightT)) = set(ys)
        val sharedElement = Types.leastCommonSuperType(leftT, rightT)
        SetIntersection(
          coerce(left, TSet(sharedElement)),
          coerce(right, TSet(sharedElement)),
        )
    }
  }

  override def coerceSetMember(e: SetMember[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case SetMember(x, xs) =>
        val (coercedSet, setType) = set(xs)
        val sharedType = Types.leastCommonSuperType(x.t, setType.element)
        SetMember(coerce(x, sharedType), coerce(coercedSet, TSet(sharedType)))
    }
  }

  override def coerceSetMinus(e: SetMinus[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case SetMinus(xs, ys) =>
        val (left, TSet(leftT)) = set(xs)
        val (right, TSet(rightT)) = set(ys)
        val sharedElement = Types.leastCommonSuperType(leftT, rightT)
        SetMinus(
          coerce(left, TSet(sharedElement)),
          coerce(right, TSet(sharedElement)),
        )
    }
  }

  override def coerceSetUnion(e: SetUnion[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case SetUnion(xs, ys) =>
        val (left, TSet(leftT)) = set(xs)
        val (right, TSet(rightT)) = set(ys)
        val sharedElement = Types.leastCommonSuperType(leftT, rightT)
        SetUnion(
          coerce(left, TSet(sharedElement)),
          coerce(right, TSet(sharedElement)),
        )
    }
  }

  override def coerceSharedMemSize(e: SharedMemSize[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case SharedMemSize(xs) =>
        firstOk(
          e,
          s"Expected operand to be a pointer or array, but got ${xs.t}.",
          SharedMemSize(array(xs)._1),
          SharedMemSize(pointer(xs)._1),
        )
    }
  }

  override def coerceSilverBagSize(e: SilverBagSize[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case SilverBagSize(xs) => SilverBagSize(bag(xs)._1) }
  }

  override def coerceSilverCurFieldPerm(
      e: SilverCurFieldPerm[Pre]
  ): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case SilverCurFieldPerm(obj, field) => SilverCurFieldPerm(ref(obj), field)
    }
  }

  override def coerceSilverCurPredPerm(e: SilverCurPredPerm[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case SilverCurPredPerm(ref, args) =>
        SilverCurPredPerm(ref, coerceArgs(args, ref.decl))
    }
  }

  override def coerceSilverDeref(e: SilverDeref[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case deref @ SilverDeref(obj, field) =>
        SilverDeref(ref(obj), field)(deref.blame)
    }
  }

  override def coerceSilverIntToRat(e: SilverIntToRat[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case SilverIntToRat(perm) => SilverIntToRat(int(perm)) }
  }

  override def coerceSilverMapSize(e: SilverMapSize[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case SilverMapSize(xs) => SilverMapSize(map(xs)._1) }
  }

  override def coerceSilverNull(e: SilverNull[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case SilverNull() => SilverNull() }
  }

  override def coerceSilverPartialADTFunctionInvocation(
      e: SilverPartialADTFunctionInvocation[Pre]
  ): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case SilverPartialADTFunctionInvocation(name, args, partialTypeArgs) => e
    }
  }

  override def coerceSilverSetSize(e: SilverSetSize[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case SilverSetSize(xs) => SilverSetSize(set(xs)._1) }
  }

  override def coerceSilverSeqSize(e: SilverSeqSize[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case SilverSeqSize(xs) => SilverSeqSize(seq(xs)._1) }
  }

  override def coerceSilverUntypedNonemptyLiteralMap(
      e: SilverUntypedNonemptyLiteralMap[Pre]
  ): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case SilverUntypedNonemptyLiteralMap(values) =>
        SilverUntypedNonemptyLiteralMap(values)
    }
  }

  override def coerceSize(e: Size[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case Size(obj) => Size(sized(obj)._1) }
  }

  override def coerceSlice(e: Slice[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case Slice(xs, from, to) => Slice(seq(xs)._1, int(from), int(to))
    }
  }

  override def coerceSmtlibBitvecLiteral(
      e: SmtlibBitvecLiteral[Pre]
  ): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case SmtlibBitvecLiteral(data) => SmtlibBitvecLiteral(data) }
  }

  override def coerceSmtlibBvAdd(e: SmtlibBvAdd[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case SmtlibBvAdd(left, right) => bitvec2(left, right, SmtlibBvAdd(_, _))
    }
  }

  override def coerceSmtlibBvAnd(e: SmtlibBvAnd[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case SmtlibBvAnd(left, right) => bitvec2(left, right, SmtlibBvAnd(_, _))
    }
  }

  override def coerceSmtlibBvMul(e: SmtlibBvMul[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case SmtlibBvMul(left, right) => bitvec2(left, right, SmtlibBvMul(_, _))
    }
  }

  override def coerceSmtlibBvNeg(e: SmtlibBvNeg[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case SmtlibBvNeg(bv) => SmtlibBvNeg(bitvec(bv)._1) }
  }

  override def coerceSmtlibBvNot(e: SmtlibBvNot[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case SmtlibBvNot(bv) => SmtlibBvNot(bitvec(bv)._1) }
  }

  override def coerceSmtlibBvOr(e: SmtlibBvOr[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case SmtlibBvOr(left, right) => bitvec2(left, right, SmtlibBvOr(_, _))
    }
  }

  override def coerceSmtlibBvShl(e: SmtlibBvShl[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case SmtlibBvShl(left, right) => bitvec2(left, right, SmtlibBvShl(_, _))
    }
  }

  override def coerceSmtlibBvShr(e: SmtlibBvShr[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case SmtlibBvShr(left, right) => bitvec2(left, right, SmtlibBvShr(_, _))
    }
  }

  override def coerceSmtlibBvUDiv(e: SmtlibBvUDiv[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case SmtlibBvUDiv(left, right) => bitvec2(left, right, SmtlibBvUDiv(_, _))
    }
  }

  override def coerceSmtlibBvULt(e: SmtlibBvULt[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case SmtlibBvULt(left, right) => bitvec2(left, right, SmtlibBvULt(_, _))
    }
  }

  override def coerceSmtlibBvURem(e: SmtlibBvURem[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case SmtlibBvURem(left, right) => bitvec2(left, right, SmtlibBvURem(_, _))
    }
  }

  override def coerceSmtlibBv2Nat(e: SmtlibBv2Nat[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case SmtlibBv2Nat(expr) => SmtlibBv2Nat(bitvec(expr)._1) }
  }

  override def coerceSmtlibInt2Bv(e: SmtlibInt2Bv[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case SmtlibInt2Bv(expr, size) => SmtlibInt2Bv(int(expr), size) }
  }

  override def coerceSmtlibConcat(e: SmtlibConcat[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case SmtlibConcat(left, right) => bitvec2(left, right, SmtlibConcat(_, _))
    }
  }

  override def coerceSmtlibExtract(e: SmtlibExtract[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case SmtlibExtract(inclusiveEndIndexFromRight, startIndexFromRight, bv) =>
        SmtlibExtract(
          inclusiveEndIndexFromRight,
          startIndexFromRight,
          bitvec(bv)._1,
        )
    }
  }

  override def coerceSmtlibFp(e: SmtlibFp[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case SmtlibFp(sign, exponent, mantissa) =>
        SmtlibFp(
          coerce(sign, TSmtlibBitVector(1)),
          bitvec(exponent)._1,
          bitvec(mantissa)._1,
        )
    }
  }

  override def coerceSmtlibFpAbs(e: SmtlibFpAbs[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case SmtlibFpAbs(arg) => SmtlibFpAbs(fp(arg)._1) }
  }

  override def coerceSmtlibFpAdd(e: SmtlibFpAdd[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case SmtlibFpAdd(left, right) => fp2(left, right, SmtlibFpAdd(_, _))
    }
  }

  override def coerceSmtlibFpCast(e: SmtlibFpCast[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case SmtlibFpCast(arg, exponentBits, mantissaAndSignBits) =>
        SmtlibFpCast(fp(arg)._1, exponentBits, mantissaAndSignBits)
    }
  }

  override def coerceSmtlibFpDiv(e: SmtlibFpDiv[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case SmtlibFpDiv(left, right) => fp2(left, right, SmtlibFpDiv(_, _))
    }
  }

  override def coerceSmtlibFpEq(e: SmtlibFpEq[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case SmtlibFpEq(left, right) => fp2(left, right, SmtlibFpEq(_, _))
    }
  }

  override def coerceSmtlibFpFma(e: SmtlibFpFma[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case SmtlibFpFma(left, right, addend) =>
        val (leftc, t) = fp(left)
        SmtlibFpFma(left, coerce(right, t), coerce(addend, t))
    }
  }

  override def coerceSmtlibFpFromReal(e: SmtlibFpFromReal[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case SmtlibFpFromReal(arg, e, m) => SmtlibFpFromReal(rat(arg), e, m)
    }
  }

  override def coerceSmtlibFpFromSInt(e: SmtlibFpFromSInt[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case SmtlibFpFromSInt(bv, e, m) => SmtlibFpFromSInt(bitvec(bv)._1, e, m)
    }
  }

  override def coerceSmtlibFpFromUInt(e: SmtlibFpFromUInt[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case SmtlibFpFromUInt(bv, e, m) => SmtlibFpFromUInt(bitvec(bv)._1, e, m)
    }
  }

  override def coerceSmtlibFpGeq(e: SmtlibFpGeq[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case SmtlibFpGeq(left, right) => fp2(left, right, SmtlibFpGeq(_, _))
    }
  }

  override def coerceSmtlibFpGt(e: SmtlibFpGt[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case SmtlibFpGt(left, right) => fp2(left, right, SmtlibFpGt(_, _))
    }
  }

  override def coerceSmtlibFpIsInfinite(
      e: SmtlibFpIsInfinite[Pre]
  ): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case SmtlibFpIsInfinite(arg) => SmtlibFpIsInfinite(fp(arg)._1) }
  }

  override def coerceSmtlibFpIsNaN(e: SmtlibFpIsNaN[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case SmtlibFpIsNaN(arg) => SmtlibFpIsNaN(fp(arg)._1) }
  }

  override def coerceSmtlibFpIsNegative(
      e: SmtlibFpIsNegative[Pre]
  ): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case SmtlibFpIsNegative(arg) => SmtlibFpIsNegative(fp(arg)._1) }
  }

  override def coerceSmtlibFpIsNormal(e: SmtlibFpIsNormal[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case SmtlibFpIsNormal(arg) => SmtlibFpIsNormal(fp(arg)._1) }
  }

  override def coerceSmtlibFpIsPositive(
      e: SmtlibFpIsPositive[Pre]
  ): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case SmtlibFpIsPositive(arg) => SmtlibFpIsPositive(fp(arg)._1) }
  }

  override def coerceSmtlibFpIsSubnormal(
      e: SmtlibFpIsSubnormal[Pre]
  ): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case SmtlibFpIsSubnormal(arg) => SmtlibFpIsSubnormal(fp(arg)._1) }
  }

  override def coerceSmtlibFpIsZero(e: SmtlibFpIsZero[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case SmtlibFpIsZero(arg) => SmtlibFpIsZero(fp(arg)._1) }
  }

  override def coerceSmtlibFpLeq(e: SmtlibFpLeq[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case SmtlibFpLeq(left, right) => fp2(left, right, SmtlibFpLeq(_, _))
    }
  }

  override def coerceSmtlibFpLt(e: SmtlibFpLt[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case SmtlibFpLt(left, right) => fp2(left, right, SmtlibFpLt(_, _))
    }
  }

  override def coerceSmtlibFpMax(e: SmtlibFpMax[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case SmtlibFpMax(left, right) => fp2(left, right, SmtlibFpMax(_, _))
    }
  }

  override def coerceSmtlibFpMin(e: SmtlibFpMin[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case SmtlibFpMin(left, right) => fp2(left, right, SmtlibFpMin(_, _))
    }
  }

  override def coerceSmtlibFpMul(e: SmtlibFpMul[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case SmtlibFpMul(left, right) => fp2(left, right, SmtlibFpMul(_, _))
    }
  }

  override def coerceSmtlibFpNeg(e: SmtlibFpNeg[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case SmtlibFpNeg(arg) => SmtlibFpNeg(fp(arg)._1) }
  }

  override def coerceSmtlibFpRem(e: SmtlibFpRem[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case SmtlibFpRem(left, right) => fp2(left, right, SmtlibFpRem(_, _))
    }
  }

  override def coerceSmtlibFpRoundToIntegral(
      e: SmtlibFpRoundToIntegral[Pre]
  ): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case SmtlibFpRoundToIntegral(arg) => SmtlibFpRoundToIntegral(fp(arg)._1)
    }
  }

  override def coerceSmtlibFpSqrt(e: SmtlibFpSqrt[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case SmtlibFpSqrt(arg) => SmtlibFpSqrt(fp(arg)._1) }
  }

  override def coerceSmtlibFpSub(e: SmtlibFpSub[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case SmtlibFpSub(left, right) => fp2(left, right, SmtlibFpSub(_, _))
    }
  }

  override def coerceSmtlibFpToReal(e: SmtlibFpToReal[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case SmtlibFpToReal(arg) => SmtlibFpToReal(fp(arg)._1) }
  }

  override def coerceSmtlibFpToSInt(e: SmtlibFpToSInt[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case SmtlibFpToSInt(arg, bits) => SmtlibFpToSInt(fp(arg)._1, bits)
    }
  }

  override def coerceSmtlibFpToUInt(e: SmtlibFpToUInt[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case SmtlibFpToUInt(arg, bits) => SmtlibFpToUInt(fp(arg)._1, bits)
    }
  }

  override def coerceSmtlibIsInt(e: SmtlibIsInt[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case SmtlibIsInt(arg) =>
        firstOk(
          e,
          s"Expected operand to be floating, but got ${arg.t}.",
          SmtlibIsInt(float(arg)),
          SmtlibIsInt(rat(arg)),
        )
    }
  }

  override def coerceSmtlibToInt(e: SmtlibToInt[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case SmtlibToInt(arg) => SmtlibToInt(rat(arg)) }
  }

  override def coerceSmtlibToReal(e: SmtlibToReal[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case SmtlibToReal(arg) => SmtlibToReal(int(arg)) }
  }

  override def coerceSmtlibPow(e: SmtlibPow[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case pow @ SmtlibPow(left, right) =>
        firstOk(
          e,
          s"Expected args to be numerical, but got ${left.t} and ${right.t}.",
          SmtlibPow(int(left), int(right)),
          floatOp2(pow, (l, r) => SmtlibPow(l, r)),
          SmtlibPow(rat(left), rat(right)),
        )
    }
  }

  override def coerceSmtlibLiteralString(
      e: SmtlibLiteralString[Pre]
  ): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case SmtlibLiteralString(data) => SmtlibLiteralString(data) }
  }

  override def coerceSmtlibReAll(e: SmtlibReAll[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case SmtlibReAll() => SmtlibReAll() }
  }

  override def coerceSmtlibReAllChar(e: SmtlibReAllChar[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case SmtlibReAllChar() => SmtlibReAllChar() }
  }

  override def coerceSmtlibReComp(e: SmtlibReComp[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case SmtlibReComp(arg) => SmtlibReComp(reglan(arg)) }
  }

  override def coerceSmtlibReConcat(e: SmtlibReConcat[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case SmtlibReConcat(left, right) =>
        SmtlibReConcat(reglan(left), reglan(right))
    }
  }

  override def coerceSmtlibReContains(e: SmtlibReContains[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case SmtlibReContains(re, str) =>
        SmtlibReContains(reglan(re), smtstr(str))
    }
  }

  override def coerceSmtlibReDiff(e: SmtlibReDiff[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case SmtlibReDiff(left, right) =>
        SmtlibReDiff(reglan(left), reglan(right))
    }
  }

  override def coerceSmtlibReFromStr(e: SmtlibReFromStr[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case SmtlibReFromStr(arg) => SmtlibReFromStr(smtstr(arg)) }
  }

  override def coerceSmtlibReInter(e: SmtlibReInter[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case SmtlibReInter(left, right) =>
        SmtlibReInter(reglan(left), reglan(right))
    }
  }

  override def coerceSmtlibReNone(e: SmtlibReNone[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case SmtlibReNone() => SmtlibReNone() }
  }

  override def coerceSmtlibReOpt(e: SmtlibReOpt[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case SmtlibReOpt(arg) => SmtlibReOpt(reglan(arg)) }
  }

  override def coerceSmtlibRePlus(e: SmtlibRePlus[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case SmtlibRePlus(arg) => SmtlibRePlus(reglan(arg)) }
  }

  override def coerceSmtlibReRange(e: SmtlibReRange[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case SmtlibReRange(left, right) =>
        SmtlibReRange(smtstr(left), smtstr(right))
    }
  }

  override def coerceSmtlibReRepeat(e: SmtlibReRepeat[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case SmtlibReRepeat(count, arg) => SmtlibReRepeat(count, reglan(arg))
    }
  }

  override def coerceSmtlibReRepeatRange(
      e: SmtlibReRepeatRange[Pre]
  ): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case SmtlibReRepeatRange(from, to, arg) =>
        SmtlibReRepeatRange(from, to, reglan(arg))
    }
  }

  override def coerceSmtlibReStar(e: SmtlibReStar[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case SmtlibReStar(arg) => SmtlibReStar(reglan(arg)) }
  }

  override def coerceSmtlibReUnion(e: SmtlibReUnion[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case SmtlibReUnion(left, right) =>
        SmtlibReUnion(reglan(left), reglan(right))
    }
  }

  override def coerceSmtlibRNA(e: SmtlibRNA[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case SmtlibRNA() => SmtlibRNA() }
  }

  override def coerceSmtlibRNE(e: SmtlibRNE[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case SmtlibRNE() => SmtlibRNE() }
  }

  override def coerceSmtlibRTN(e: SmtlibRTN[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case SmtlibRTN() => SmtlibRTN() }
  }

  override def coerceSmtlibRTP(e: SmtlibRTP[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case SmtlibRTP() => SmtlibRTP() }
  }

  override def coerceSmtlibRTZ(e: SmtlibRTZ[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case SmtlibRTZ() => SmtlibRTZ() }
  }

  override def coerceSmtlibSelect(e: SmtlibSelect[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case SmtlibSelect(arr, i) =>
        val (e, t) = smtarr(arr)
        SmtlibSelect(e, i.zip(t.index).map { case (e, t) => coerce(e, t) })
    }
  }

  override def coerceSmtlibStore(e: SmtlibStore[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case SmtlibStore(arr, i, x) =>
        val (e, t) = smtarr(arr)
        SmtlibStore(
          e,
          i.zip(t.index).map { case (e, t) => coerce(e, t) },
          coerce(x, t.value),
        )
    }
  }

  override def coerceSmtlibStrAt(e: SmtlibStrAt[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case SmtlibStrAt(str, i) => SmtlibStrAt(smtstr(str), int(i)) }
  }

  override def coerceSmtlibStrConcat(e: SmtlibStrConcat[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case SmtlibStrConcat(left, right) =>
        SmtlibStrConcat(smtstr(left), smtstr(right))
    }
  }

  override def coerceSmtlibStrContains(e: SmtlibStrContains[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case SmtlibStrContains(left, right) =>
        SmtlibStrContains(smtstr(left), smtstr(right))
    }
  }

  override def coerceSmtlibStrFromCode(e: SmtlibStrFromCode[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case SmtlibStrFromCode(arg) => SmtlibStrFromCode(int(arg)) }
  }

  override def coerceSmtlibStrFromInt(e: SmtlibStrFromInt[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case SmtlibStrFromInt(arg) => SmtlibStrFromInt(int(arg)) }
  }

  override def coerceSmtlibStrIndexOf(e: SmtlibStrIndexOf[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case SmtlibStrIndexOf(haystack, needle, fromIndex) =>
        SmtlibStrIndexOf(smtstr(haystack), smtstr(needle), int(fromIndex))
    }
  }

  override def coerceSmtlibStrIsDigit(e: SmtlibStrIsDigit[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case SmtlibStrIsDigit(arg) => SmtlibStrIsDigit(smtstr(arg)) }
  }

  override def coerceSmtlibStrLen(e: SmtlibStrLen[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case SmtlibStrLen(arg) => SmtlibStrLen(smtstr(arg)) }
  }

  override def coerceSmtlibStrLeq(e: SmtlibStrLeq[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case SmtlibStrLeq(left, right) =>
        SmtlibStrLeq(smtstr(left), smtstr(right))
    }
  }

  override def coerceSmtlibStrLt(e: SmtlibStrLt[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case SmtlibStrLt(left, right) => SmtlibStrLt(smtstr(left), smtstr(right))
    }
  }

  override def coerceSmtlibStrPrefixOf(e: SmtlibStrPrefixOf[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case SmtlibStrPrefixOf(left, right) =>
        SmtlibStrPrefixOf(smtstr(left), smtstr(right))
    }
  }

  override def coerceSmtlibStrReplace(e: SmtlibStrReplace[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case SmtlibStrReplace(haystack, needle, replacement) =>
        SmtlibStrReplace(smtstr(haystack), smtstr(needle), smtstr(replacement))
    }
  }

  override def coerceSmtlibStrReplaceAll(
      e: SmtlibStrReplaceAll[Pre]
  ): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case SmtlibStrReplaceAll(haystack, needle, replacement) =>
        SmtlibStrReplaceAll(
          smtstr(haystack),
          smtstr(needle),
          smtstr(replacement),
        )
    }
  }

  override def coerceSmtlibStrReplaceRe(
      e: SmtlibStrReplaceRe[Pre]
  ): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case SmtlibStrReplaceRe(haystack, re, replacement) =>
        SmtlibStrReplaceRe(smtstr(haystack), reglan(re), smtstr(replacement))
    }
  }

  override def coerceSmtlibStrReplaceReAll(
      e: SmtlibStrReplaceReAll[Pre]
  ): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case SmtlibStrReplaceReAll(haystack, re, replacement) =>
        SmtlibStrReplaceReAll(smtstr(haystack), reglan(re), smtstr(replacement))
    }
  }

  override def coerceSmtlibStrSuffixOf(e: SmtlibStrSuffixOf[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case SmtlibStrSuffixOf(left, right) =>
        SmtlibStrSuffixOf(smtstr(left), smtstr(right))
    }
  }

  override def coerceSmtlibStrToCode(e: SmtlibStrToCode[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case SmtlibStrToCode(arg) => SmtlibStrToCode(smtstr(arg)) }
  }

  override def coerceSmtlibStrToInt(e: SmtlibStrToInt[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case SmtlibStrToInt(arg) => SmtlibStrToInt(smtstr(arg)) }
  }

  override def coerceSmtlibSubstr(e: SmtlibSubstr[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case SmtlibSubstr(str, i, n) => SmtlibSubstr(smtstr(str), int(i), int(n))
    }
  }

  override def coerceSmtlibToFp(e: SmtlibToFp[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case SmtlibToFp(bv, e, m) =>
        SmtlibToFp(coerce(bv, TSmtlibBitVector(e + m)), e, m)
    }
  }

  override def coerceStar(e: Star[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case Star(left, right) => Star(res(left), res(right)) }
  }

  override def coerceStarall(e: Starall[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case starall @ Starall(bindings, triggers, body) =>
        Starall(bindings, triggers, res(body))(starall.blame)
    }
  }

  override def coerceSubBag(e: SubBag[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case SubBag(left, right) =>
        val (coercedLeft, leftBag) = bag(left)
        val (coercedRight, rightBag) = bag(right)
        val sharedType = Types
          .leastCommonSuperType(leftBag.element, rightBag.element)
        SubBag(
          coerce(coercedLeft, TBag(sharedType)),
          coerce(coercedRight, TBag(sharedType)),
        )
    }
  }

  override def coerceSubBagEq(e: SubBagEq[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case SubBagEq(left, right) =>
        val (coercedLeft, leftBag) = bag(left)
        val (coercedRight, rightBag) = bag(right)
        val sharedType = Types
          .leastCommonSuperType(leftBag.element, rightBag.element)
        SubBagEq(
          coerce(coercedLeft, TBag(sharedType)),
          coerce(coercedRight, TBag(sharedType)),
        )
    }
  }

  override def coerceSubSet(e: SubSet[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case SubSet(left, right) =>
        val (coercedLeft, leftSet) = set(left)
        val (coercedRight, rightSet) = set(right)
        val sharedType = Types
          .leastCommonSuperType(leftSet.element, rightSet.element)
        SubSet(
          coerce(coercedLeft, TSet(sharedType)),
          coerce(coercedRight, TSet(sharedType)),
        )
    }
  }

  override def coerceSubSetEq(e: SubSetEq[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case SubSetEq(left, right) =>
        val (coercedLeft, leftSet) = set(left)
        val (coercedRight, rightSet) = set(right)
        val sharedType = Types
          .leastCommonSuperType(leftSet.element, rightSet.element)
        SubSetEq(
          coerce(coercedLeft, TSet(sharedType)),
          coerce(coercedRight, TSet(sharedType)),
        )
    }
  }

  override def coerceSubType(e: SubType[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case SubType(left, right) => SubType(left, right) }
  }

  override def coerceSum(e: Sum[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case Sum(bindings, condition, main) =>
        Sum(bindings, bool(condition), int(main))
    }
  }

  override def coerceSuperType(e: SuperType[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case SuperType(left, right) => SuperType(left, right) }
  }

  override def coerceTail(e: Tail[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case Tail(xs) => Tail(seq(xs)._1) }
  }

  override def coerceTake(e: Take[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case Take(xs, count) => Take(seq(xs)._1, int(count)) }
  }

  override def coerceThen(e: Then[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case Then(value, post) => Then(value, post) }
  }

  override def coerceThisModel(e: ThisModel[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case ThisModel(ref) => ThisModel(ref) }
  }

  override def coerceThisChoreography(e: ThisChoreography[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case ThisChoreography(ref) => ThisChoreography(ref) }
  }

  override def coerceThisObject(e: ThisObject[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case ThisObject(ref) => ThisObject(ref) }
  }

  override def coerceTruncMod(e: TruncMod[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case div @ TruncMod(left, right) =>
        TruncMod(int(left), int(right))(div.blame)
    }
  }

  override def coerceTruncDiv(e: TruncDiv[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case div @ TruncDiv(left, right) =>
        TruncDiv(int(left), int(right))(div.blame)
    }
  }

  override def coerceTupGet(e: TupGet[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case TupGet(tup, index) => TupGet(tuple(tup)._1, index) }
  }

  override def coerceTypeOf(e: TypeOf[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case TypeOf(expr) => TypeOf(expr) }
  }

  override def coerceTypeValue(e: TypeValue[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case TypeValue(value) => TypeValue(value) }
  }

  override def coerceUMinus(e: UMinus[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case UMinus(arg) =>
        firstOk(
          e,
          s"Expected operand to be numeric, but got ${arg.t}.",
          UMinus(int(arg)),
          UMinus(float(arg)),
          UMinus(rat(arg)),
        )
    }
  }

  override def coerceUniquePointerCoercion(
      e: UniquePointerCoercion[Pre]
  ): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case u: UniquePointerCoercion[Pre] => u }
  }

  override def coerceUnfolding(e: Unfolding[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case u @ Unfolding(pred, body) => Unfolding(pred, body)(u.blame) }
  }

  override def coerceAsserting(e: Asserting[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case a @ Asserting(condition, body) =>
        Asserting(res(condition), body)(a.blame)
    }
  }

  override def coerceAssuming(e: Assuming[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case Assuming(assn, inner) => Assuming(bool(assn), inner) }
  }

  override def coerceUntypedLiteralBag(e: UntypedLiteralBag[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case UntypedLiteralBag(values) =>
        val sharedType = Types.leastCommonSuperType(values.map(_.t))
        UntypedLiteralBag(values.map(coerce(_, sharedType)))
    }
  }

  override def coerceUntypedLiteralSeq(e: UntypedLiteralSeq[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case UntypedLiteralSeq(values) =>
        val sharedType = Types.leastCommonSuperType(values.map(_.t))
        UntypedLiteralSeq(values.map(coerce(_, sharedType)))
    }
  }

  override def coerceUntypedLiteralSet(e: UntypedLiteralSet[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case UntypedLiteralSet(values) =>
        val sharedType = Types.leastCommonSuperType(values.map(_.t))
        UntypedLiteralSet(values.map(coerce(_, sharedType)))
    }
  }

  override def coerceValidArray(e: ValidArray[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case ValidArray(arr, len) => ValidArray(array(arr)._1, int(len)) }
  }

  override def coerceValidMatrix(e: ValidMatrix[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case ValidMatrix(mat, w, h) =>
        ValidMatrix(arrayMatrix(mat)._1, int(w), int(h))
    }
  }

  override def coerceBooleanValue(e: BooleanValue[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case value: BooleanValue[Pre] => e }
  }

  override def coerceCIntegerValue(e: CIntegerValue[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case value: CIntegerValue[Pre] => e }
  }

  override def coerceCheckedIntegerValue(
      e: CheckedIntegerValue[Pre]
  ): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case value: CheckedIntegerValue[Pre] => e }
  }

  override def coerceUncheckedMath(e: UncheckedMath[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case _: UncheckedMath[Pre] => e }
  }

  override def coerceIntegerValue(e: IntegerValue[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case value: IntegerValue[Pre] => e }
  }

  override def coerceFloatValue(e: FloatValue[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case value: FloatValue[Pre] => e }
  }

  override def coerceFloatNaN(e: FloatNaN[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case value: FloatNaN[Pre] => e }
  }

  override def coerceFloatInf(e: FloatInf[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case value: FloatInf[Pre] => e }
  }

  override def coerceValue(e: Value[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case value @ Value(loc) => Value(loc) }
  }

  override def coerceAutoValue(e: AutoValue[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case value @ AutoValue(loc) => value }
  }

  override def coerceValues(e: Values[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case values @ Values(arr, from, to) =>
        Values(array(arr)._1, int(from), int(to))(values.blame)
    }
  }

  override def coerceVectorCompare(e: VectorCompare[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case VectorCompare(left, right) =>
        val (coercedLeft, leftType) = seq(left)
        val (coercedRight, rightType) = seq(right)
        val sharedType = Types
          .leastCommonSuperType(leftType.element, rightType.element)
        val seqType = TSeq(sharedType)
        VectorCompare(
          coerce(coercedLeft, seqType),
          coerce(coercedRight, seqType),
        )
    }
  }

  override def coerceVectorEq(e: VectorEq[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case VectorEq(left, right) =>
        val (coercedLeft, leftType) = vector(left)
        val (coercedRight, rightType) = vector(right)

        if (leftType.size != rightType.size)
          throw IncoercibleExplanation(
            e,
            s"Expected both operands to have a vector type of equal size, " +
              s"but got ${leftType} and ${rightType}",
          )

        val sharedType = Types
          .leastCommonSuperType(leftType.element, rightType.element)
        val vectorType = TVector(leftType.size, sharedType)
        VectorEq(coerce(left, vectorType), coerce(right, vectorType))
    }
  }

  override def coerceVectorFloatDiv(e: VectorFloatDiv[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case div @ VectorFloatDiv(_, _) =>
        vectorFloatOp2(div, (l, r) => VectorFloatDiv(l, r)(div.blame))
    }
  }

  override def coerceVectorFloorDiv(e: VectorFloorDiv[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case div @ VectorFloorDiv(_, _) =>
        vectorIntOp2(div, (l, r) => VectorFloorDiv(l, r)(div.blame))
    }
  }

  override def coerceVectorMinus(e: VectorMinus[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case minus @ VectorMinus(_, _) =>
        vectorOp2(minus, (l, r) => VectorMinus(l, r))
    }
  }

  override def coerceVectorMod(e: VectorMod[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case mod @ VectorMod(_, _) =>
        vectorIntOp2(mod, (l, r) => VectorMod(l, r)(mod.blame))
    }
  }

  override def coerceVectorMult(e: VectorMult[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case mult @ VectorMult(_, _) =>
        vectorOp2(mult, (l, r) => VectorMult(l, r))
    }
  }

  override def coerceVectorNeq(e: VectorNeq[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case VectorNeq(left, right) =>
        val sharedType = Types.leastCommonSuperType(left.t, right.t)
        VectorNeq(coerce(left, sharedType), coerce(right, sharedType))
    }
  }

  override def coerceVectorPlus(e: VectorPlus[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case plus @ VectorPlus(_, _) =>
        vectorOp2(plus, (l, r) => VectorPlus(l, r))
    }
  }

  override def coerceVectorRepeat(e: VectorRepeat[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case VectorRepeat(e) => VectorRepeat(e) }
  }

  override def coerceVectorSubscript(e: VectorSubscript[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case get @ VectorSubscript(xs, index) =>
        VectorSubscript(vector(xs)._1, int(index))(get.blame)
    }
  }

  override def coerceVectorSum(e: VectorSum[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case VectorSum(indices, vec) =>
        VectorSum(
          coerce(indices, TSeq[Pre](TInt())),
          coerce(vec, TSeq[Pre](TRational())),
        )
    }
  }

  override def coerceVectorTruncDiv(e: VectorTruncDiv[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case div @ VectorTruncDiv(_, _) =>
        vectorIntOp2(div, (l, r) => VectorTruncDiv(l, r)(div.blame))
    }
  }

  override def coerceVectorTruncMod(e: VectorTruncMod[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case mod @ VectorTruncMod(_, _) =>
        vectorIntOp2(mod, (l, r) => VectorTruncMod(l, r)(mod.blame))
    }
  }

  override def coerceVoid(e: Void[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case Void() => Void() }
  }

  override def coerceWand(e: Wand[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case Wand(left, right) => Wand(res(left), res(right)) }
  }

  override def coerceGpgpuAtomicUpdate(e: GpgpuAtomicUpdate[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case u @ GpgpuAtomicUpdate(location, value, before, after) =>
        GpgpuAtomicUpdate(
          location,
          coerce(value, location.t, canCDemote = true),
          before,
          after,
        )(u.blame)
    }
  }

  override def coerceStringPointer(e: StringPointer[Pre]): Expr[Pre] = e

  override def coerceWith(e: With[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case With(pre, value) => With(pre, value) }
  }

  override def coerceWritePerm(e: WritePerm[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case WritePerm() => WritePerm() }
  }

  override def coerceZ3ArrayConst(e: Z3ArrayConst[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case Z3ArrayConst(domain, codomain, value) =>
        Z3ArrayConst(domain, codomain, coerce(value, codomain))
    }
  }

  override def coerceZ3ArrayMap(e: Z3ArrayMap[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case Z3ArrayMap(ref, arg +: args) =>
        val (_, TSmtlibArray(keyType, _)) = smtarr(arg)
        val ts = ref.ref.decl.args.map(_.t).map(TSmtlibArray(keyType, _))
        Z3ArrayMap(
          ref,
          (arg +: args).zip(ts).map { case (e, t) => coerce(e, t) },
        )
      case Z3ArrayMap(ref, _) => Z3ArrayMap(ref, Nil)
    }
  }

  override def coerceZ3ArrayOfFunction(e: Z3ArrayOfFunction[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case Z3ArrayOfFunction(ref) => Z3ArrayOfFunction(ref) }
  }

  override def coerceZ3BvNand(e: Z3BvNand[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case Z3BvNand(left, right) => bitvec2(left, right, Z3BvNand(_, _))
    }
  }

  override def coerceZ3BvNor(e: Z3BvNor[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case Z3BvNor(left, right) => bitvec2(left, right, Z3BvNor(_, _)) }
  }

  override def coerceZ3BvSMod(e: Z3BvSMod[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case Z3BvSMod(left, right) => bitvec2(left, right, Z3BvSMod(_, _))
    }
  }

  override def coerceZ3BvSRem(e: Z3BvSRem[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case Z3BvSRem(left, right) => bitvec2(left, right, Z3BvSRem(_, _))
    }
  }

  override def coerceZ3BvSShr(e: Z3BvSShr[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case Z3BvSShr(left, right) => bitvec2(left, right, Z3BvSShr(_, _))
    }
  }

  override def coerceZ3BvSub(e: Z3BvSub[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case Z3BvSub(left, right) => bitvec2(left, right, Z3BvSub(_, _)) }
  }

  override def coerceZ3BvXnor(e: Z3BvXnor[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case Z3BvXnor(left, right) => bitvec2(left, right, Z3BvXnor(_, _))
    }
  }

  override def coerceZ3BvXor(e: Z3BvXor[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case Z3BvXor(left, right) => bitvec2(left, right, Z3BvXor(_, _)) }
  }

  override def coerceZ3BvSLt(e: Z3BvSLt[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case Z3BvSLt(left, right) => bitvec2(left, right, Z3BvSLt(_, _)) }
  }

  override def coerceZ3SeqAt(e: Z3SeqAt[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case Z3SeqAt(seq, offset) => Z3SeqAt(z3seq(seq)._1, int(offset)) }
  }

  override def coerceZ3SeqConcat(e: Z3SeqConcat[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case Z3SeqConcat(left, right) =>
        Z3SeqConcat(z3seq(left)._1, z3seq(right)._1)
    }
  }

  override def coerceZ3SeqContains(e: Z3SeqContains[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case Z3SeqContains(seq, subseq) =>
        Z3SeqContains(z3seq(seq)._1, z3seq(subseq)._1)
    }
  }

  override def coerceZ3SeqEmpty(e: Z3SeqEmpty[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case Z3SeqEmpty(elementType) => Z3SeqEmpty(elementType) }
  }

  override def coerceZ3SeqExtract(e: Z3SeqExtract[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case Z3SeqExtract(seq, offset, len) =>
        Z3SeqExtract(z3seq(seq)._1, int(offset), int(len))
    }
  }

  override def coerceZ3SeqFoldl(e: Z3SeqFoldl[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case Z3SeqFoldl(f, base, seq) =>
        val (cseq, seqt) = z3seq(seq)
        Z3SeqFoldl(
          coerce(f, TSmtlibArray(Seq(base.t, seqt.element), base.t)),
          base,
          cseq,
        )
    }
  }

  override def coerceZ3SeqFoldlI(e: Z3SeqFoldlI[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case Z3SeqFoldlI(f, offset, base, seq) =>
        val (cseq, seqt) = z3seq(seq)
        Z3SeqFoldlI(
          coerce(f, TSmtlibArray(Seq(TInt(), base.t, seqt.element), base.t)),
          int(offset),
          base,
          cseq,
        )
    }
  }

  override def coerceZ3SeqLen(e: Z3SeqLen[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case Z3SeqLen(arg) => Z3SeqLen(z3seq(arg)._1) }
  }

  override def coerceZ3SeqMap(e: Z3SeqMap[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case Z3SeqMap(f, seq) =>
        val (cf, arrt) = smtarr(f)
        if (arrt.index.size != 1)
          coerce(f, TSmtlibArray(Seq(TAnyValue()), arrt.value))
        Z3SeqMap(cf, coerce(seq, TSmtlibSeq(arrt.index.head)))
    }
  }

  override def coerceZ3SeqMapI(e: Z3SeqMapI[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case Z3SeqMapI(f, offset, seq) =>
        val (cf, arrt) = smtarr(f)
        if (arrt.index.size != 2)
          coerce(f, TSmtlibArray(Seq(TInt(), TAnyValue()), arrt.value))
        Z3SeqMapI(cf, int(offset), coerce(seq, TSmtlibSeq(arrt.index(1))))
    }
  }

  override def coerceZ3SeqNth(e: Z3SeqNth[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case Z3SeqNth(seq, offset) => Z3SeqNth(z3seq(seq)._1, int(offset))
    }
  }

  override def coerceZ3SeqPrefixOf(e: Z3SeqPrefixOf[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case Z3SeqPrefixOf(pre, subseq) =>
        Z3SeqPrefixOf(z3seq(pre)._1, z3seq(subseq)._1)
    }
  }

  override def coerceZ3SeqReplace(e: Z3SeqReplace[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case Z3SeqReplace(haystack, needle, replacement) =>
        Z3SeqReplace(
          z3seq(haystack)._1,
          z3seq(needle)._1,
          z3seq(replacement)._1,
        )
    }
  }

  override def coerceZ3SeqSuffixOf(e: Z3SeqSuffixOf[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case Z3SeqSuffixOf(post, seq) =>
        Z3SeqSuffixOf(z3seq(post)._1, z3seq(seq)._1)
    }
  }

  override def coerceZ3SeqUnit(e: Z3SeqUnit[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case Z3SeqUnit(arg) => Z3SeqUnit(arg) }
  }

  override def coerceZ3TransitiveClosure(
      e: Z3TransitiveClosure[Pre]
  ): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case Z3TransitiveClosure(ref, args) =>
        Z3TransitiveClosure(ref, coerceArgs(args, ref.ref.decl))
    }
  }

  override def coerceBipLocalIncomingData(
      e: BipLocalIncomingData[Pre]
  ): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case localIncoming: BipLocalIncomingData[Pre] => localIncoming }
  }

  override def coerceJavaBipGlue(e: JavaBipGlue[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case glue: JavaBipGlue[Pre] => glue }
  }

  override def coercePVLSender(e: PVLSender[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case PVLSender() => e }
  }

  override def coercePVLReceiver(e: PVLReceiver[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case PVLReceiver() => e }
  }

  override def coercePVLMessage(e: PVLMessage[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case PVLMessage() => e }
  }

  override def coerceSender(e: Sender[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case Sender(_) => e }
  }

  override def coerceReceiver(e: Receiver[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case Receiver(_) => e }
  }

  override def coerceMessage(e: Message[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case Message(_) => e }
  }

  override def coerceLLVMLocal(e: LLVMLocal[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case LLVMLocal(_) => e }
  }

  override def coerceLLVMGetElementPointer(
      e: LLVMGetElementPointer[Pre]
  ): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case gep @ LLVMGetElementPointer(
            structureType,
            resultType,
            pointer,
            indices,
          ) =>
        LLVMGetElementPointer(structureType, resultType, pointer, indices)(
          gep.blame
        )
    }
  }

  override def coerceLLVMSignExtend(e: LLVMSignExtend[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case LLVMSignExtend(inputType, outputType, value) =>
        LLVMSignExtend(inputType, outputType, coerce(value, inputType))
    }
  }

  override def coerceLLVMZeroExtend(e: LLVMZeroExtend[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case LLVMZeroExtend(inputType, outputType, value) =>
        LLVMZeroExtend(inputType, outputType, coerce(value, inputType))
    }
  }

  override def coerceLLVMTruncate(e: LLVMTruncate[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case LLVMTruncate(inputType, outputType, value) =>
        LLVMTruncate(inputType, outputType, coerce(value, inputType))
    }
  }

  override def coerceLLVMFloatExtend(e: LLVMFloatExtend[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case LLVMFloatExtend(inputType, outputType, value) =>
        LLVMFloatExtend(inputType, outputType, coerce(value, inputType))
    }
  }

  override def coerceLLVMIntegerPointerCast(
      e: LLVMIntegerPointerCast[Pre]
  ): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case LLVMIntegerPointerCast(_, _, _) => e }
  }

  override def coerceLLVMIntegerValue(e: LLVMIntegerValue[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case LLVMIntegerValue(_, _) => e }
  }

  override def coerceLLVMFloatValue(e: LLVMFloatValue[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case LLVMFloatValue(_, _) => e }
  }

  override def coerceLLVMPointerValue(e: LLVMPointerValue[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case LLVMPointerValue(_) => e }
  }

  override def coerceLLVMFunctionPointerValue(
      e: LLVMFunctionPointerValue[Pre]
  ): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case LLVMFunctionPointerValue(_) => e }
  }

  override def coerceLLVMStructValue(e: LLVMStructValue[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case LLVMStructValue(_, _) => e }
  }

  override def coerceLLVMArrayValue(e: LLVMArrayValue[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case LLVMArrayValue(_, _) => e }
  }

  override def coerceLLVMRawArrayValue(e: LLVMRawArrayValue[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case LLVMRawArrayValue(_, _) => e }
  }

  override def coerceLLVMVectorValue(e: LLVMVectorValue[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case LLVMVectorValue(_, _) => e }
  }

  override def coerceLLVMRawVectorValue(
      e: LLVMRawVectorValue[Pre]
  ): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case LLVMRawVectorValue(_, _) => e }
  }

  override def coerceLLVMZeroedAggregateValue(
      e: LLVMZeroedAggregateValue[Pre]
  ): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case LLVMZeroedAggregateValue(_) => e }
  }

  override def coerceLLVMResult(e: LLVMResult[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case LLVMResult(_) => e }
  }

  override def coerceLLVMResultRef(e: LLVMResultRef[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case LLVMResultRef(_) => e }
  }

  override def coerceLLVMIntermediaryResult(
      e: LLVMIntermediaryResult[Pre]
  ): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case LLVMIntermediaryResult(_, _) => e }
  }

  override def coerceLLVMPerm(e: LLVMPerm[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case LLVMPerm(_, _) => e }
  }

  override def coerceLLVMPtrBlockLength(
      e: LLVMPtrBlockLength[Pre]
  ): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case LLVMPtrBlockLength(_) => e }
  }

  override def coerceLLVMPtrBlockOffset(
      e: LLVMPtrBlockOffset[Pre]
  ): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case LLVMPtrBlockOffset(_) => e }
  }

  override def coerceLLVMPtrLength(e: LLVMPtrLength[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case LLVMPtrLength(_) => e }
  }

  override def coerceLLVMImplies(e: LLVMImplies[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case LLVMImplies(_, _) => e }
  }

  override def coerceLLVMAnd(e: LLVMAnd[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case LLVMAnd(_, _) => e }
  }

  override def coerceLLVMOr(e: LLVMOr[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case LLVMOr(_, _) => e }
  }

  override def coerceLLVMStar(e: LLVMStar[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case LLVMStar(_, _) => e }
  }

  override def coerceLLVMOld(e: LLVMOld[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case LLVMOld(_) => e }
  }

  override def coerceLLVMBoundVar(e: LLVMBoundVar[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case LLVMBoundVar(_, _) => e }
  }

  override def coerceLLVMForall(e: LLVMForall[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case LLVMForall(_, _) => e }
  }

  override def coerceLLVMSepForall(e: LLVMSepForall[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case LLVMSepForall(_, _) => e }
  }

  override def coerceLLVMExists(e: LLVMExists[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case LLVMExists(_, _) => e }
  }

  override def coerceLLVMExtractValue(e: LLVMExtractValue[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case LLVMExtractValue(_, _, _, _) => e }
  }

  override def coerceLLVMSeqSize(e: LLVMSeqSize[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case LLVMSeqSize(_) => e }
  }

  override def coerceLLVMSeqEq(e: LLVMSeqEq[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case LLVMSeqEq(_, _) => e }
  }

  override def coerceLLVMSeqGet(e: LLVMSeqGet[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case LLVMSeqGet(_, _, _) => e }
  }

  override def coerceLLVMSeqSlice(e: LLVMSeqSlice[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case LLVMSeqSlice(_, _, _) => e }
  }

  override def coerceLLVMSeqPrepend(e: LLVMSeqPrepend[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case LLVMSeqPrepend(_, _) => e }
  }

  override def coerceLLVMSeqUpdate(e: LLVMSeqUpdate[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case LLVMSeqUpdate(_, _, _) => e }
  }

  override def coercePVLEndpointExpr(e: PVLEndpointExpr[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case PVLEndpointExpr(_, _) => e }
  }

  override def coerceEndpointExpr(e: EndpointExpr[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case EndpointExpr(ref, expr) => e }
  }

  override def coerceChorExpr(e: ChorExpr[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case ChorExpr(expr) => ChorExpr(bool(expr)) }
  }

  override def coerceIsarFunctionInvocation(
      e: IsarFunctionInvocation[Pre]
  ): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match { case IsarFunctionInvocation(_, _, _) => e }
  }

  def coerce(stat: Statement[Pre]): Statement[Pre] = {
    implicit val o: Origin = stat.o
    stat match {
      case a @ Assert(assn) => Assert(res(assn))(a.blame)
      case a @ Assign(target, value) =>
        Assign(target, coerce(value, target.t, canCDemote = true))(a.blame)
      case a @ AssignInitial(target, value) =>
        AssignInitial(target, coerce(value, target.t, canCDemote = true))(
          a.blame
        )
      case a @ AssignSuchThat(target, constraint) =>
        AssignSuchThat(target, bool(constraint))(a.blame)
      case Assume(assn) => Assume(bool(assn))
      case Block(statements) => Block(statements)
      case Branch(branches) =>
        Branch(branches.map { case (cond, effect) => (bool(cond), effect) })
      case Break(label) => Break(label)
      case Case(pattern) => Case(pattern)
      case CDeclarationStatement(decl) => CDeclarationStatement(decl)
      case CGoto(label) => CGoto(label)
      case c @ Commit(obj) => Commit(cls(obj))(c.blame)
      case Continue(label) => Continue(label)
      case CPPDeclarationStatement(decl) => CPPDeclarationStatement(decl)
      case CPPLifetimeScope(body) => CPPLifetimeScope(body)
      case DefaultCase() => DefaultCase()
      case Eval(expr) => Eval(expr)
      case e @ Exhale(assn) => Exhale(res(assn))(e.blame)
      case e @ Extract(body, decreases) => Extract(body, decreases)(e.blame)
      case f @ Fold(assn) => Fold(assn)(f.blame)
      case f @ Fork(obj) => Fork(cls(obj))(f.blame)
      case proof @ FramedProof(pre, body, post) =>
        FramedProof(res(pre), body, res(post))(proof.blame)
      case Goto(lbl) => Goto(lbl)
      case a @ GpgpuAtomic(impl, before, after) =>
        GpgpuAtomic(impl, before, after)(a.blame)
      case b @ GpgpuBarrier(requires, ensures, inv, specifier) =>
        GpgpuBarrier(res(requires), res(ensures), res(inv), specifier)(b.blame)
      case StreamSynchronize(stream, giveBack, pointers, more) =>
        StreamSynchronize(
          int(stream),
          giveBack,
          pointers.map(pointer(_)._1),
          more,
        )
      case StreamTransfer(from, to, pointers, more) =>
        StreamTransfer(int(from), int(to), pointers.map(pointer(_)._1), more)
      case StreamTakeFrom(p, place) => StreamTakeFrom(pointer(p)._1, place)
      case Havoc(loc) => Havoc(loc)
      case IndetBranch(branches) => IndetBranch(branches)
      case Inhale(assn) => Inhale(res(assn))
      case Instantiate(cls, dest) => Instantiate(cls, dest)
      case inv @ InvokeConstructor(
            ref,
            classTypeArgs,
            out,
            args,
            outArgs,
            typeArgs,
            givenMap,
            yields,
          ) =>
        InvokeConstructor(
          ref,
          classTypeArgs,
          out,
          coerceArgs(args, ref.decl, inv.typeEnv, canCDemote = true),
          outArgs,
          typeArgs,
          coerceGiven(givenMap, canCDemote = true),
          coerceYields(yields, args.head),
        )(inv.blame)
      case inv @ InvokeProcedure(
            ref,
            args,
            outArgs,
            typeArgs,
            givenMap,
            yields,
          ) =>
        InvokeProcedure(
          ref,
          coerceArgs(args, ref.decl, inv.typeEnv, canCDemote = true),
          outArgs,
          typeArgs,
          coerceGiven(givenMap, canCDemote = true),
          coerceYields(yields, args.head),
        )(inv.blame)
      case inv @ InvokeMethod(
            obj,
            ref,
            args,
            outArgs,
            typeArgs,
            givenMap,
            yields,
          ) =>
        InvokeMethod(
          cls(obj),
          ref,
          coerceArgs(args, ref.decl, inv.typeEnv, canCDemote = true),
          outArgs,
          typeArgs,
          coerceGiven(givenMap, canCDemote = true),
          coerceYields(yields, args.head),
        )(inv.blame)
      case JavaLocalDeclarationStatement(decl) =>
        JavaLocalDeclarationStatement(decl)
      case j @ Join(obj) => Join(cls(obj))(j.blame)
      case Label(decl, stat, contract) => Label(decl, stat, contract)
      case LocalDecl(local) => LocalDecl(local)
      case HeapLocalDecl(local) => HeapLocalDecl(local)
      case l @ Lock(obj) => Lock(cls(obj))(l.blame)
      case Loop(init, cond, update, contract, body) =>
        Loop(init, bool(cond), update, contract, body)
      case block: LLVMBasicBlock[Pre] => block
      case LLVMAllocA(variable, returnType, numElements) =>
        LLVMAllocA(variable, returnType, int(numElements))
      case load @ LLVMLoad(variable, loadType, p, ordering) =>
        LLVMLoad(variable, loadType, p, ordering)(load.blame)
      case store @ LLVMStore(value, p, ordering) =>
        LLVMStore(value, p, ordering)(store.blame)
      case fracOf: LLVMFracOf[Pre] => fracOf
      case unreachable: LLVMBranchUnreachable[Pre] => unreachable
      case add: LLVMAddWithOverflow[Pre] => add
      case sub: LLVMSubWithOverflow[Pre] => sub
      case mult: LLVMMultWithOverflow[Pre] => mult
      case memset: LLVMMemset[Pre] => memset
      case memcpy: LLVMMemcpy[Pre] => memcpy
      case seqNew: LLVMSeqNew[Pre] => seqNew
      case llvmRet: LLVMReturn[Pre] => llvmRet
      case llvmGAssign: LLVMGhostAssign[Pre] => llvmGAssign
      case llvmEval: LLVMEval[Pre] => llvmEval
      case ModelDo(model, perm, after, action, impl) =>
        ModelDo(model, rat(perm), after, action, impl)
      case n @ Notify(obj) => Notify(cls(obj))(n.blame)
      case at @ ParAtomic(inv, content) => ParAtomic(inv, content)(at.blame)
      case bar @ ParBarrier(block, invs, requires, ensures, content) =>
        ParBarrier(block, invs, res(requires), res(ensures), content)(bar.blame)
      case p @ ParInvariant(decl, inv, content) =>
        ParInvariant(decl, res(inv), content)(p.blame)
      case ParStatement(impl) => ParStatement(impl)
      case RangedFor(iter, contract, body) => RangedFor(iter, contract, body)
      case Recv(ref) => Recv(ref)
      case r @ Refute(assn) => Refute(res(assn))(r.blame)
      case Return(result) =>
        if (resultType.nonEmpty) {
          Return(
            coerce(result, resultType.top)
          ) // TODO coerce return, make AmbiguousReturn?
        } else { Return(result) }
      case Scope(locals, body) => Scope(locals, body)
      case send @ Send(decl, offset, resource) =>
        Send(decl, offset, res(resource))(send.blame)
      case ass @ SilverFieldAssign(obj, field, value) =>
        SilverFieldAssign(ref(obj), field, coerce(value, field.decl.t))(
          ass.blame
        )
      case SilverLocalAssign(v, value) =>
        SilverLocalAssign(v, coerce(value, v.decl.t))
      case SilverNewRef(v, fields) => SilverNewRef(v, fields)
      case SpecIgnoreEnd() => SpecIgnoreEnd()
      case SpecIgnoreStart() => SpecIgnoreStart()
      case Switch(expr, body) => Switch(expr, body)
      case s @ Synchronized(obj, body) => Synchronized(cls(obj), body)(s.blame)
      case t @ Throw(obj) => Throw(cls(obj))(t.blame)
      case TryCatchFinally(body, after, catches) =>
        TryCatchFinally(body, after, catches)
      case u @ Unfold(assn) => Unfold(assn)(u.blame)
      case u @ Unlock(obj) => Unlock(cls(obj))(u.blame)
      case VecBlock(iters, requires, ensures, content) =>
        VecBlock(iters, res(requires), res(ensures), content)
      case w @ Wait(obj) => Wait(cls(obj))(w.blame)
      case w @ WandApply(assn) => WandApply(res(assn))(w.blame)
      case w @ WandPackage(expr, stat) => WandPackage(res(expr), stat)(w.blame)
      case VeyMontAssignExpression(t, a) => VeyMontAssignExpression(t, a)
      case CommunicateX(r, s, t, a) => CommunicateX(r, s, t, a)
      case PVLCommunicateStatement(comm, inv) =>
        PVLCommunicateStatement(comm, inv.map(res))
      case s: PVLEndpointStatement[Pre] => s
      case c: EndpointStatement[Pre] => c
      case c: CommunicateStatement[Pre] => c
      case c @ ChorStatement(inner) => ChorStatement(inner)(c.blame)
      case branch @ PVLBranch(branches) =>
        PVLBranch(branches.map { case (cond, effect) => (bool(cond), effect) })(
          branch.blame
        )
      case loop @ PVLLoop(init, cond, update, contract, body) =>
        PVLLoop(init, bool(cond), update, contract, body)(loop.blame)
    }
  }

  def coerce(decl: Declaration[Pre]): Declaration[Pre] = {
    implicit val o: Origin = decl.o
    decl match {
      case unit: CTranslationUnit[Pre] =>
        new CTranslationUnit(unit.declarations)
      case unit: CPPTranslationUnit[Pre] =>
        new CPPTranslationUnit(unit.declarations)
      case variable: HeapVariable[Pre] =>
        new HeapVariable(
          variable.t,
          variable.init.map(i => coerce(i, variable.t)),
        )
      case rule: SimplificationRule[Pre] =>
        new SimplificationRule[Pre](bool(rule.axiom))
      case dataType: AxiomaticDataType[Pre] => dataType
      case clazz: ByReferenceClass[Pre] =>
        new ByReferenceClass[Pre](
          clazz.typeArgs,
          clazz.decls,
          clazz.supports,
          res(clazz.intrinsicLockInvariant),
        )
      case clazz: ByValueClass[Pre] => clazz
      case enum: Enum[Pre] => enum
      case enumConstant: EnumConstant[Pre] => enumConstant
      case model: Model[Pre] => model
      case function: Function[Pre] =>
        new Function[Pre](
          function.returnType,
          function.args,
          function.typeArgs,
          function.body.map(coerce(_, function.returnType)),
          function.contract,
          inline = function.inline,
          threadLocal = function.threadLocal,
          opaque = function.opaque,
        )(function.blame)
      case procedure: Procedure[Pre] => procedure
      case kernel: GpuKernel[Pre] => kernel
      case main_method: VeSUVMainMethod[Pre] => main_method
      case predicate: Predicate[Pre] =>
        new Predicate[Pre](
          predicate.args,
          predicate.body.map(res),
          predicate.threadLocal,
          predicate.inline,
        )
      case definition: CFunctionDefinition[Pre] => definition
      case declaration: CGlobalDeclaration[Pre] => declaration
      case declaration: CStructMemberDeclarator[Pre] => declaration
      case declaration: CPPClassField[Pre] => declaration
      case cons: Constructor[Pre] => cons
      case definition: CPPFunctionDefinition[Pre] => definition
      case declaration: CPPGlobalDeclaration[Pre] => declaration
      case namespace: JavaNamespace[Pre] => namespace
      case clazz: JavaClass[Pre] =>
        new JavaClass[Pre](
          clazz.name,
          clazz.modifiers,
          clazz.typeParams,
          res(clazz.intrinsicLockInvariant),
          clazz.ext,
          clazz.imp,
          clazz.decls,
        )(clazz.blame)
      case interface: JavaInterface[Pre] => interface
      case interface: JavaAnnotationInterface[Pre] => interface
      case field: SilverField[Pre] => field
      case function: InstanceFunction[Pre] =>
        new InstanceFunction[Pre](
          function.returnType,
          function.args,
          function.typeArgs,
          function.body.map(coerce(_, function.returnType)),
          function.contract,
          function.inline,
          function.threadLocal,
        )(function.blame)
      case method: InstanceMethod[Pre] => method
      case predicate: InstancePredicate[Pre] =>
        new InstancePredicate[Pre](
          predicate.args,
          predicate.body.map(res),
          predicate.threadLocal,
          predicate.inline,
        )
      case field: InstanceField[Pre] => field
      case method: RunMethod[Pre] => method
      case method: InstanceOperatorMethod[Pre] => method
      case function: InstanceOperatorFunction[Pre] =>
        new InstanceOperatorFunction[Pre](
          function.returnType,
          function.operator,
          function.args,
          function.body.map(coerce(_, function.returnType)),
          function.contract,
          function.inline,
          function.threadLocal,
        )(function.o)
      case initialization: JavaSharedInitialization[Pre] => initialization
      case fields: JavaFields[Pre] =>
        new JavaFields[Pre](
          fields.modifiers,
          fields.t,
          fields.decls.map {
            case JavaVariableDeclaration(name, dims, None) =>
              JavaVariableDeclaration(name, dims, None)
            case JavaVariableDeclaration(name, dims, Some(v)) =>
              JavaVariableDeclaration(
                name,
                dims,
                Some(coerce(
                  v,
                  FuncTools.repeat[Type[Pre]](TArray(_), dims, fields.t),
                )),
              )
          },
        )
      case constructor: JavaConstructor[Pre] => constructor
      case method: JavaMethod[Pre] => method
      case param: JavaParam[Pre] => param
      case method: JavaAnnotationMethod[Pre] => method
      case constructor: PVLConstructor[Pre] => constructor
      case field: ModelField[Pre] => field
      case proc: ModelProcess[Pre] =>
        new ModelProcess[Pre](
          proc.args,
          process(proc.impl),
          bool(proc.requires),
          bool(proc.ensures),
          proc.modifies,
          proc.accessible,
        )(proc.blame)
      case action: ModelAction[Pre] =>
        new ModelAction[Pre](
          action.args,
          bool(action.requires),
          bool(action.ensures),
          action.modifies,
          action.accessible,
        )
      case axiom: ADTAxiom[Pre] => new ADTAxiom[Pre](bool(axiom.axiom))
      case function: ADTFunction[Pre] => function
      case variable: Variable[Pre] => variable
      case variable: LocalHeapVariable[Pre] => variable
      case decl: LabelDecl[Pre] => decl
      case decl: SendDecl[Pre] => decl
      case decl: ParBlockDecl[Pre] => decl
      case decl: ParInvariantDecl[Pre] => decl
      case param: CParam[Pre] => param
      case decl: CLocalDeclaration[Pre] => decl
      case param: CPPParam[Pre] => param
      case decl: CPPLocalDeclaration[Pre] => decl
      case declaration: JavaLocalDeclaration[Pre] =>
        new JavaLocalDeclaration[Pre](
          declaration.modifiers,
          declaration.t,
          declaration.decls.map {
            case JavaVariableDeclaration(name, dims, None) =>
              JavaVariableDeclaration(name, dims, None)
            case JavaVariableDeclaration(name, dims, Some(v)) =>
              JavaVariableDeclaration(
                name,
                dims,
                Some(coerce(
                  v,
                  FuncTools.repeat[Type[Pre]](TArray(_), dims, declaration.t),
                )),
              )
          },
        )
      case chor: Choreography[Pre] => chor
      case endpoint: Endpoint[Pre] =>
        new Endpoint(
          endpoint.cls,
          endpoint.typeArgs,
          coerce(endpoint.init, endpoint.t),
        )
      case bc: BipConstructor[Pre] =>
        new BipConstructor(bc.args, bc.body, bc.requires)(bc.blame)
      case bc: BipComponent[Pre] =>
        new BipComponent(bc.fqn, res(bc.invariant), bc.initial)
      case bsp: BipStatePredicate[Pre] => new BipStatePredicate(bool(bsp.expr))
      case trans: BipTransition[Pre] =>
        new BipTransition(
          trans.signature,
          trans.port,
          trans.source,
          trans.target,
          trans.data,
          trans.guard,
          bool(trans.requires),
          bool(trans.ensures),
          trans.body,
        )(trans.blame)
      case data: BipIncomingData[Pre] => data
      case data: BipOutgoingData[Pre] => data
      case data: BipData[Pre] => data
      case guard: BipGuard[Pre] => guard
      case port: BipPort[Pre] => port
      case glue: JavaBipGlueContainer[Pre] => glue
      case glue: BipGlue[Pre] => glue
      case synchronization: BipPortSynchronization[Pre] => synchronization
      case synchronization: BipTransitionSynchronization[Pre] => synchronization
      case definition: LLVMFunctionDefinition[Pre] => definition
      case llvmPred: LLVMPredicateDefinition[Pre] => llvmPred
      case llvmSDecl: LLVMStructDeclaration[Pre] => llvmSDecl
      case typ: ProverType[Pre] => typ
      case func: ProverFunction[Pre] => func
      case function: LLVMSpecFunction[Pre] =>
        new LLVMSpecFunction[Pre](
          function.name,
          function.returnType,
          function.args,
          function.typeArgs,
          function.body.map(coerce(_, function.returnType)),
          function.contract,
          function.inline,
          function.threadLocal,
        )(function.blame)
      case glob: LLVMGlobalSpecification[Pre] => glob
      case glob: LLVMGlobalVariable[Pre] => glob
      case endpoint: PVLEndpoint[Pre] => endpoint
      case seqProg: PVLChoreography[Pre] => seqProg
      case seqRun: PVLChorRun[Pre] => seqRun
      case c: PVLCommunicate[Pre] if c.target.t == c.msg.t =>
        new PVLCommunicate[Pre](c.receiver, c.target, c.sender, c.msg)(c.blame)
      case c: PVLCommunicate[Pre] =>
        throw IncoercibleExplanation(
          c,
          s"The message should have type ${c.target.t}, but actually has type ${c.msg.t}.",
        )
      case c: Communicate[Pre] if c.target.t == c.msg.t =>
        new Communicate(
          res(c.invariant),
          c.receiver,
          c.target,
          c.sender,
          c.msg,
        )(c.blame)
      case c: Communicate[Pre] =>
        throw IncoercibleExplanation(
          c,
          s"The message should have type ${c.target.t}, but actually has type ${c.msg.t}.",
        )
      case _: IsarTheory[Pre] => decl
      case _: IsarCommand[Pre] => decl
      case _: IsarDataConstructor[Pre] => decl
    }
  }

  def coerce(region: ParRegion[Pre]): ParRegion[Pre] = {
    implicit val o: Origin = region.o
    region match {
      case region @ ParParallel(regions) => ParParallel(regions)(region.blame)
      case region @ ParSequential(regions) =>
        ParSequential(regions)(region.blame)
      case region @ ParBlock(
            decl,
            iters,
            context_everywhere,
            requires,
            ensures,
            content,
          ) =>
        ParBlock(
          decl,
          iters,
          res(context_everywhere),
          res(requires),
          res(ensures),
          content,
        )(region.blame)
    }
  }

  def coerce(node: Verification[Pre]): Verification[Pre] = {
    implicit val o: Origin = node.o
    val Verification(tasks, expectedErrors) = node
    Verification(tasks, expectedErrors)
  }

  def coerce(node: VerificationContext[Pre]): VerificationContext[Pre] = {
    implicit val o: Origin = node.o
    val VerificationContext(program) = node
    VerificationContext(program)
  }

  def coerce(node: Program[Pre]): Program[Pre] = {
    implicit val o: Origin = node.o
    val Program(decl) = node
    Program(decl)(node.blame)
  }

  // PB: types may very well contain expressions eventually, but for now they don't.
  def coerce(node: Type[Pre]): Type[Pre] =
    node match {
      case t @ TByReferenceClass(cls, args) =>
        arity(TByReferenceClass(cls, args))
      case t @ TByValueClass(cls, args) => arity(TByValueClass(cls, args))
      case _ => node
    }

  def coerce(node: LoopContract[Pre]): LoopContract[Pre] = {
    implicit val o: Origin = node.o
    node match {
      case li @ LoopInvariant(invariant, decreases) =>
        LoopInvariant(res(invariant), decreases)(li.blame)
      case ic @ IterationContract(requires, ensures, context_everywhere) =>
        IterationContract(res(requires), res(ensures), res(context_everywhere))(
          ic.blame
        )
      case lc @ LLVMLoopContract(invariant) =>
        LLVMLoopContract(res(invariant))(lc.blame)
    }
  }

  def coerce(node: CatchClause[Pre]): CatchClause[Pre] = {
    implicit val o: Origin = node.o
    val CatchClause(decl, body) = node
    CatchClause(decl, body)
  }

  def coerce(node: IterVariable[Pre]): IterVariable[Pre] = {
    implicit val o: Origin = node.o
    val IterVariable(variable, from, to) = node
    IterVariable(variable, int(from), int(to))
  }

  def coerce(node: SignalsClause[Pre]): SignalsClause[Pre] = {
    implicit val o: Origin = node.o
    val SignalsClause(binding, assn) = node
    SignalsClause(binding, res(assn))
  }

  def coerce(node: DecreasesClause[Pre]): DecreasesClause[Pre] = {
    implicit val o: Origin = node.o
    node match {
      case DecreasesClauseAssume() => DecreasesClauseAssume()
      case DecreasesClauseNoRecursion() => DecreasesClauseNoRecursion()
      case DecreasesClauseTuple(exprs) =>
        DecreasesClauseTuple(
          exprs.map(int)
        ) // Since we currently only support integers
    }
  }

  def coerce(node: ApplicableContract[Pre]): ApplicableContract[Pre] = {
    implicit val o: Origin = node.o
    val ApplicableContract(
      requires,
      ensures,
      context_everywhere,
      kernel_invariant,
      signals,
      givenArgs,
      yieldsArgs,
      decreases,
    ) = node
    ApplicableContract(
      requires,
      ensures,
      res(context_everywhere),
      res(kernel_invariant),
      signals,
      givenArgs,
      yieldsArgs,
      decreases,
    )(node.blame)
  }

  def coerce(node: AccountedPredicate[Pre]): AccountedPredicate[Pre] = {
    implicit val o: Origin = node.o
    node match {
      case UnitAccountedPredicate(pred) => UnitAccountedPredicate(res(pred))
      case SplitAccountedPredicate(left, right) =>
        SplitAccountedPredicate(left, right)
    }
  }

  def coerce(node: FieldFlag[Pre]): FieldFlag[Pre] = {
    implicit val o: Origin = node.o
    node match {
      case value: Final[_] => value
      case value: Unique[_] => value
      case value: InlineArray[_] => value
    }
  }

  def coerce(node: Location[Pre]): Location[Pre] = {
    implicit val o: Origin = node.o
    node match {
      case HeapVariableLocation(ref) => HeapVariableLocation(ref)
      case FieldLocation(obj, field) => FieldLocation(cls(obj), field)
      case ModelLocation(obj, field) => ModelLocation(model(obj)._1, field)
      case SilverFieldLocation(obj, field) =>
        SilverFieldLocation(ref(obj), field)
      case a @ ArrayLocation(arrayObj, subscript) =>
        ArrayLocation(array(arrayObj)._1, int(subscript))(a.blame)
      case p @ PointerLocation(pointerExp) =>
        PointerLocation(pointer(pointerExp)._1)(p.blame)
      case ByValueClassLocation(expr) => node
      case PredicateLocation(inv) => PredicateLocation(inv)
      case al @ AmbiguousLocation(expr) => AmbiguousLocation(expr)
      case patLoc @ InLinePatternLocation(loc, pat) =>
        InLinePatternLocation(loc, pat)
    }
  }

  def coerce(node: CDeclarationSpecifier[Pre]): CDeclarationSpecifier[Pre] = {
    implicit val o: Origin = node.o
    node match {
      case COpaque() => COpaque()
      case CPure() => CPure()
      case CInline() => CInline()
      case CTypedef() => CTypedef()
      case CExtern() => CExtern()
      case CStatic() => CStatic()
      case GPULocal() => GPULocal()
      case GPUGlobal() => GPUGlobal()
      case CVoid() => CVoid()
      case CChar() => CChar()
      case CShort() => CShort()
      case CInt() => CInt()
      case CLong() => CLong()
      case CFloat() => CFloat()
      case CDouble() => CDouble()
      case CSigned() => CSigned()
      case CUnsigned() => CUnsigned()
      case CBool() => CBool()
      case CTypedefName(name) => CTypedefName(name)
      case CSpecificationType(t) => CSpecificationType(t)
      case CTypeQualifierDeclarationSpecifier(typeQual) =>
        CTypeQualifierDeclarationSpecifier(typeQual)
      case specifier: CFunctionSpecifier[Pre] => specifier
      case specifier: CAlignmentSpecifier[Pre] => specifier
      case specifier: CStructDeclaration[Pre] => specifier
      case specifier: CStructSpecifier[Pre] => specifier
      case ck @ CUDAKernel() => CUDAKernel()(ck.blame)
      case ok @ OpenCLKernel() => OpenCLKernel()(ok.blame)
      case specifier: CExtractGPUKernelBody[Pre] => specifier
      case specifier: CGpuKernelDim[Pre] => specifier
    }
  }

  def coerce(node: CTypeQualifier[Pre]): CTypeQualifier[Pre] = {
    implicit val o: Origin = node.o
    node match {
      case CConst() => CConst()
      case CRestrict() => CRestrict()
      case CVolatile() => CVolatile()
      case CAtomic() => CAtomic()
    }
  }

  def coerce(
      node: CStructMemberDeclarator[Pre]
  ): CStructMemberDeclarator[Pre] = {
    implicit val o: Origin = node.o
    val CStructMemberDeclarator(specs, decls) = node
    CStructMemberDeclarator(specs, decls)
  }

  def coerce(node: CPointer[Pre]): CPointer[Pre] = {
    implicit val o: Origin = node.o
    val CPointer(qualifiers) = node
    CPointer(qualifiers)
  }

  def coerce(node: CTypeExtensions[Pre]): CTypeExtensions[Pre] = {
    implicit val o: Origin = node.o
    node match { case CTypeAttribute(name, args) => CTypeAttribute(name, args) }
  }

  def coerce(node: CDeclarator[Pre]): CDeclarator[Pre] = {
    implicit val o: Origin = node.o
    node match {
      case CPointerDeclarator(pointers, inner) =>
        CPointerDeclarator(pointers, inner)
      case c @ CArrayDeclarator(qualifiers, size, inner) =>
        CArrayDeclarator(qualifiers, size.map(int), inner)(c.blame)
      case CTypedFunctionDeclarator(params, varargs, inner) =>
        CTypedFunctionDeclarator(params, varargs, inner)
      case CAnonymousFunctionDeclarator(params, inner) =>
        CAnonymousFunctionDeclarator(params, inner)
      case CName(name) => CName(name)
    }
  }

  def coerce(node: CInit[Pre]): CInit[Pre] = {
    implicit val o: Origin = node.o
    val CInit(decl, init) = node
    CInit(decl, init)
  }

  def coerce(node: CDeclaration[Pre]): CDeclaration[Pre] = {
    implicit val o: Origin = node.o
    val CDeclaration(contract, specs, init) = node
    CDeclaration(contract, specs, init)
  }

  def coerce(node: GpuSharedMemory[Pre]): GpuSharedMemory[Pre] = {
    implicit val o: Origin = node.o
    node match {
      case GpuStaticSharedMemory(variable, init, elementBytes) =>
        GpuStaticSharedMemory(variable, coerce(init, variable.t), elementBytes)
      case mem: GpuDynamicSharedMemory[Pre] => mem
    }
  }

  def coerce(node: StreamPlace[Pre]): StreamPlace[Pre] = {
    implicit val o: Origin = node.o
    node match {
      case StreamFromHost() => StreamFromHost()
      case StreamFromStream() => StreamFromStream()
      case StreamFromEvent() => StreamFromEvent()
    }
  }

  def coerce(node: GpuMemoryFence[Pre]): GpuMemoryFence[Pre] = {
    implicit val o: Origin = node.o
    node match {
      case GpuLocalMemoryFence() => GpuLocalMemoryFence()
      case GpuGlobalMemoryFence() => GpuGlobalMemoryFence()
      case GpuZeroMemoryFence(value) => GpuZeroMemoryFence(value)
    }
  }

  def coerce(node: CPPDeclarator[Pre]): CPPDeclarator[Pre] = {
    implicit val o: Origin = node.o
    node match {
      case CPPAddressingDeclarator(pointers, inner) =>
        CPPAddressingDeclarator(pointers, inner)
      case array @ CPPArrayDeclarator(size, inner) =>
        CPPArrayDeclarator(size.map(int), inner)(array.blame)
      case CPPTypedFunctionDeclarator(params, varargs, inner) =>
        CPPTypedFunctionDeclarator(params, varargs, inner)
      case CPPLambdaDeclarator(params) => CPPLambdaDeclarator(params)
      case CPPName(name) => CPPName(name)
    }
  }

  def coerce(
      node: CPPDeclarationSpecifier[Pre]
  ): CPPDeclarationSpecifier[Pre] = {
    implicit val o: Origin = node.o
    node match {
      case CPPPure() => CPPPure()
      case CPPInline() => CPPInline()
      case CPPVoid() => CPPVoid()
      case CPPChar() => CPPChar()
      case CPPShort() => CPPShort()
      case CPPInt() => CPPInt()
      case CPPLong() => CPPLong()
      case CPPSigned() => CPPSigned()
      case CPPUnsigned() => CPPUnsigned()
      case CPPBool() => CPPBool()
      case CPPTypedefName(name, arg) => CPPTypedefName(name, arg)
      case CPPSpecificationType(t) => CPPSpecificationType(t)
      case SYCLClassDefName(name, arg) => SYCLClassDefName(name, arg)
    }
  }

  def coerce(node: CPPDeclaration[Pre]): CPPDeclaration[Pre] = {
    implicit val o: Origin = node.o
    val CPPDeclaration(contract, specs, init) = node
    CPPDeclaration(contract, specs, init)
  }

  def coerce(node: CPPAddressing[Pre]): CPPAddressing[Pre] = {
    implicit val o: Origin = node.o
    node match {
      case CPPPointer() => CPPPointer()
      case CPPReference() => CPPReference()
    }
  }

  def coerce(node: CPPInit[Pre]): CPPInit[Pre] = {
    implicit val o: Origin = node.o
    val CPPInit(decl, init) = node
    CPPInit(decl, init)
  }

  def coerce(node: CPPExprOrTypeSpecifier[Pre]): CPPExprOrTypeSpecifier[Pre] = {
    implicit val o: Origin = node.o
    val CPPExprOrTypeSpecifier(expr, typeSpec) = node
    CPPExprOrTypeSpecifier(expr, typeSpec)
  }

  def coerce(node: JavaName[Pre]): JavaName[Pre] = {
    implicit val o: Origin = node.o
    val JavaName(names) = node
    JavaName(names)
  }

  def coerce(node: JavaImport[Pre]): JavaImport[Pre] = {
    implicit val o: Origin = node.o
    val JavaImport(isStatic, name, star) = node
    JavaImport(isStatic, name, star)
  }

  def coerce(node: JavaModifier[Pre]): JavaModifier[Pre] = {
    implicit val o: Origin = node.o
    node match {
      case JavaPublic() => JavaPublic()
      case JavaProtected() => JavaProtected()
      case JavaPrivate() => JavaPrivate()
      case JavaStatic() => JavaStatic()
      case JavaAbstract() => JavaAbstract()
      case JavaFinal() => JavaFinal()
      case JavaStrictFP() => JavaStrictFP()
      case JavaNative() => JavaNative()
      case js @ JavaSynchronized() => JavaSynchronized()(js.blame)
      case JavaTransient() => JavaTransient()
      case JavaVolatile() => JavaVolatile()
      case annotation @ JavaAnnotation(name, args) =>
        JavaAnnotation(name, args)(annotation.blame)
      case JavaPure() => JavaPure()
      case JavaInline() => JavaInline()
      case JavaBipAnnotation() => JavaBipAnnotation()
    }
  }

  def coerce(
      node: JavaVariableDeclaration[Pre]
  ): JavaVariableDeclaration[Pre] = {
    implicit val o: Origin = node.o
    val JavaVariableDeclaration(name, dim, init) = node
    JavaVariableDeclaration(name, dim, init)
  }

  def coerce(node: Operator[Pre]): Operator[Pre] = {
    implicit val o: Origin = node.o
    node match {
      case OperatorLeftPlus() => OperatorLeftPlus()
      case OperatorRightPlus() => OperatorRightPlus()
    }
  }

  def coerce(node: ApplyAnyPredicate[Pre]): ApplyAnyPredicate[Pre] =
    node match {
      case InstancePredicateApply(obj, ref, args) =>
        InstancePredicateApply(cls(obj), ref, coerceArgs(args, ref.decl))(
          node.o
        )
      case CoalesceInstancePredicateApply(obj, ref, args) =>
        CoalesceInstancePredicateApply(
          cls(obj),
          ref,
          coerceArgs(args, ref.decl),
        )(node.o)
      case PredicateApply(ref, args) =>
        PredicateApply(ref, coerceArgs(args, ref.decl))(node.o)
      case LLVMPredicateApply(ref, args) =>
        LLVMPredicateApply(ref, coerceArgs(args, ref.decl))(node.o)
    }

  def coerce(node: FoldTarget[Pre]): FoldTarget[Pre] =
    node match {
      case ScaledPredicateApply(apply, perm) =>
        ScaledPredicateApply(apply, rat(perm))(node.o)
      case ValuePredicateApply(apply) => ValuePredicateApply(apply)(node.o)
      case AmbiguousFoldTarget(target) =>
        AmbiguousFoldTarget(res(target))(node.o)
    }

  def coerce(node: BipPortType[Pre]): BipPortType[Pre] = {
    implicit val o: Origin = node.o
    node match {
      case BipEnforceable() => BipEnforceable()
      case BipSpontaneous() => BipSpontaneous()
      case BipInternal() => BipInternal()
    }
  }

  def coerce(node: BipTransitionSignature[Pre]): BipTransitionSignature[Pre] =
    node
  def coerce(node: BipGlueDataWire[Pre]): BipGlueDataWire[Pre] = node
  def coerce(node: BipGlueRequires[Pre]): BipGlueRequires[Pre] = node
  def coerce(node: BipGlueAccepts[Pre]): BipGlueAccepts[Pre] = node

  def coerce(node: JavaBipGlueElement[Pre]): JavaBipGlueElement[Pre] = node
  def coerce(node: JavaBipGlueName[Pre]): JavaBipGlueName[Pre] = node

  def coerce(node: LLVMFunctionContract[Pre]): LLVMFunctionContract[Pre] = node
  def coerce(node: LLVMLoop[Pre]): LLVMLoop[Pre] = node
  def coerce(node: LLVMMemoryOrdering[Pre]): LLVMMemoryOrdering[Pre] = node
  def coerce(node: LLVMFloatType[Pre]): LLVMFloatType[Pre] = node
  def coerce(node: LLVMFunctionType[Pre]): LLVMFunctionType[Pre] = node
  def coerce(node: LLVMArgAttribute[Pre]): LLVMArgAttribute[Pre] = node
  def coerce(node: LLVMFunctionArgument[Pre]): LLVMFunctionArgument[Pre] = node
  def coerce(node: LLVMFieldDefinition[Pre]): LLVMFieldDefinition[Pre] = node

  def coerce(node: ProverLanguage[Pre]): ProverLanguage[Pre] = node
  def coerce(node: SmtlibFunctionSymbol[Pre]): SmtlibFunctionSymbol[Pre] = node

  def coerce(node: ChorRun[Pre]): ChorRun[Pre] = node

  def coerce(node: PVLEndpointName[Pre]): PVLEndpointName[Pre] = node
  def coerce(node: EndpointName[Pre]): EndpointName[Pre] = node

}
