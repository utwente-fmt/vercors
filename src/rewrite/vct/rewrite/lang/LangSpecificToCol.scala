package vct.rewrite.lang

import com.typesafe.scalalogging.LazyLogging
import hre.util.ScopedStack
import vct.col.ast.RewriteHelpers._
import vct.col.ast._
import vct.col.ast.expr.op.BinOperatorTypes
import vct.col.origin._
import vct.col.ref.Ref
import vct.col.resolve.ctx._
import vct.col.resolve.lang.{CPP, Java}
import vct.col.rewrite.{
  Generation,
  Rewriter,
  RewriterBuilderArg,
  RewriterBuilderArg2,
  Rewritten,
}
import vct.col.typerules.TypeSize
import vct.col.util.AstBuildHelpers._
import vct.result.VerificationError.UserError

import scala.collection.mutable

case object LangSpecificToCol extends RewriterBuilderArg[Boolean] {
  override def key: String = "langSpecific"
  override def desc: String =
    "Translate language-specific constructs to a common subset of nodes."

  def ThisVar(): Origin =
    Origin(Seq(PreferredName(Seq("this")), LabelContext("constructor this")))

  case class NotAValue(value: Expr[_]) extends UserError {
    override def code: String = "notAValue"
    override def text: String =
      value.o.messageInContext("Could not resolve this expression to a value.")
  }

  case class NotValidReveal(value: Expr[_]) extends UserError {
    override def code: String = "notValidReveal"
    override def text: String =
      value.o
        .messageInContext("Adding reveal to this invocation is not supported.")
  }

  private case class IndeterminableBitVectorSize(op: Expr[_])
      extends UserError {
    override def code: String = "unknownBVSize"
    override def text: String =
      op.o.messageInContext(
        "Could not determine the size of the bit vector for this bitwise operation"
      )
  }

  private case class IndeterminableBitVectorSign(op: Expr[_])
      extends UserError {
    override def code: String = "unknownBVSign"
    override def text: String =
      op.o.messageInContext(
        "Could not determine the signedness of the bit vector for this bitwise operation"
      )
  }

  private case class UnsignedArithmeticShift(op: Expr[_]) extends UserError {
    override def code: String = "unsignedArithShift"
    override def text: String =
      op.o.messageInContext(
        "It is not possible to perform an arithmetic right-shift on an unsigned value"
      )
  }
  case class InvalidPointerComparison(cmp: Origin) extends UserError {
    override def code: String = "incompatiblePointerComparison"
    override def text: String =
      cmp.messageInContext(
        "Comparison between pointers of different types is not supported"
      )
  }
}

case class LangSpecificToCol[Pre <: Generation](
    generatePermissions: Boolean = false
) extends Rewriter[Pre] with LazyLogging {
  import LangSpecificToCol._

  val java: LangJavaToCol[Pre] = LangJavaToCol(this)
  val bip: LangBipToCol[Pre] = LangBipToCol(this)
  val c: LangCToCol[Pre] = LangCToCol(this)
  val cpp: LangCPPToCol[Pre] = LangCPPToCol(this)
  val pvl: LangPVLToCol[Pre] = LangPVLToCol(this, generatePermissions)
  val veymont: LangVeyMontToCol[Pre] = LangVeyMontToCol(this)
  val silver: LangSilverToCol[Pre] = LangSilverToCol(this)
  val llvm: LangLLVMToCol[Pre] = LangLLVMToCol(this)

  val currentThis: ScopedStack[Expr[Post]] = ScopedStack()
  val currentClass: ScopedStack[Class[Pre]] = ScopedStack()
  // Integers have no bounds in specifications
  private val inSpecification: ScopedStack[Unit] = ScopedStack()

  def specLocal(
      target: SpecNameTarget[Pre],
      e: Expr[Pre],
      blame: Blame[ClassDerefError],
  ): Expr[Post] =
    target match {
      case RefAxiomaticDataType(_) => throw NotAValue(e)
      case RefClass(_) => throw NotAValue(e)
      case RefEnum(_) => throw NotAValue(e)
      case RefEnumConstant(enum, decl) =>
        EnumUse[Post](succ(enum.get), succ(decl))(e.o)
      case RefVariable(decl) => Local[Post](succ(decl))(e.o)
      case RefModelField(decl) =>
        ModelDeref[Post](currentThis.top, succ(decl))(blame)(e.o)
    }

  def specDeref(
      obj: Expr[Pre],
      target: SpecDerefTarget[Pre],
      e: Expr[Pre],
      blame: Blame[ClassDerefError],
  ): Expr[Post] =
    target match {
      case RefEnumConstant(enum, decl) =>
        EnumUse[Post](succ(enum.get), succ(decl))(e.o)
      case RefModelField(decl) =>
        ModelDeref[Post](dispatch(obj), succ(decl))(blame)(e.o)
      case BuiltinField(f) => dispatch(f(obj))
    }

  def specInvocation(
      objPre: Option[Expr[Pre]],
      target: SpecInvocationTarget[Pre],
      typeArgs: Seq[Type[Pre]],
      args: Seq[Expr[Pre]],
      givenArgsPre: Seq[(Ref[Pre, Variable[Pre]], Expr[Pre])],
      yieldsPre: Seq[(Expr[Pre], Ref[Pre, Variable[Pre]])],
      reveal: Boolean,
      e: Expr[Pre],
      blame: Blame[FrontendInvocationError],
  ): Expr[Post] = {
    implicit val o: Origin = e.o
    lazy val obj = objPre.map(dispatch).getOrElse(currentThis.top)
    lazy val givenArgs = givenArgsPre.map { case (Ref(v), e) =>
      (succ[Variable[Post]](v), dispatch(e))
    }
    lazy val yields = yieldsPre.map { case (e, Ref(v)) =>
      (dispatch(e), succ[Variable[Post]](v))
    }

    target match {
      case RefFunction(decl) =>
        FunctionInvocation[Post](
          succ(decl),
          args.map(dispatch),
          typeArgs.map(dispatch),
          givenArgs,
          yields,
          reveal = reveal,
        )(blame)
      case RefProcedure(decl) =>
        ProcedureInvocation[Post](
          succ(decl),
          args.map(dispatch),
          Nil,
          typeArgs.map(dispatch),
          givenArgs,
          yields,
          reveal = reveal,
        )(blame)
      case _ if reveal => throw NotValidReveal(e)
      case RefPredicate(decl) =>
        PredicateApplyExpr(PredicateApply[Post](succ(decl), args.map(dispatch)))
      case RefADTFunction(decl) =>
        ADTFunctionInvocation(None, succ(decl), args.map(dispatch))
      case RefProverFunction(decl) =>
        ProverFunctionInvocation(succ(decl), args.map(dispatch))

      case RefInstanceFunction(decl) =>
        InstanceFunctionInvocation[Post](
          obj,
          succ(decl),
          args.map(dispatch),
          typeArgs.map(dispatch),
          givenArgs,
          yields,
        )(blame)
      case RefInstanceMethod(decl) =>
        MethodInvocation[Post](
          obj,
          succ(decl),
          args.map(dispatch),
          Nil,
          typeArgs.map(dispatch),
          givenArgs,
          yields,
        )(blame)
      case RefInstancePredicate(decl) =>
        PredicateApplyExpr(
          InstancePredicateApply[Post](obj, succ(decl), args.map(dispatch))
        )

      case RefModelProcess(decl) =>
        ProcessApply[Post](succ(decl), args.map(dispatch))
      case RefModelAction(decl) =>
        ActionApply[Post](succ(decl), args.map(dispatch))

      case BuiltinInstanceMethod(f) => dispatch(f(objPre.get)(args))
    }
  }

  override def dispatch(program: Program[Pre]): Program[Post] = {
    llvm.gatherBackEdges(program)
    llvm.gatherWrappersInAssume(program)
    llvm.gatherTypeHints(program)
    llvm.gatherPallasTypeSubst(program)
    llvm.gatherHeapVariables(program)
    llvm.gatherByValArgs(program)
    super.dispatch(program)
  }

  override def dispatch(decl: Declaration[Pre]): Unit =
    decl match {
      case model: Model[Pre] =>
        implicit val o: Origin = model.o
        currentThis.having(ThisModel[Post](succ(model))) {
          globalDeclarations.succeed(model, model.rewrite())
        }

      case ns: JavaNamespace[Pre] => java.rewriteNamespace(ns)
      case cls: JavaClassOrInterface[Pre] => java.rewriteClass(cls)
      case p: JavaParam[Pre] => java.rewriteParameter(p)

      case cons: PVLConstructor[Pre] => pvl.rewriteConstructor(cons)
      case main: VeSUVMainMethod[Pre] => pvl.rewriteMainMethod(main)

      case method: JavaMethod[Pre] => java.rewriteMethod(method)

      case unit: CTranslationUnit[Pre] => c.rewriteUnit(unit)
      case cParam: CParam[Pre] => c.rewriteParam(cParam)
      case func: CFunctionDefinition[Pre] => c.rewriteFunctionDef(func)
      case decl: CGlobalDeclaration[Pre] => c.rewriteGlobalDecl(decl)
      case decl: CLocalDeclaration[Pre] => ???

      case unit: CPPTranslationUnit[Pre] => cpp.rewriteUnit(unit)
      case cppParam: CPPParam[Pre] => cpp.rewriteParam(cppParam)
      case func: CPPFunctionDefinition[Pre] =>
        cpp.inDeviceFunction =
          func.specs.exists(_.isInstanceOf[CPPCudaDeviceFunction[Pre]]) &&
            !func.specs.exists(_.isInstanceOf[CPPCudaHostFunction[Pre]])
        try { cpp.rewriteFunctionDef(func) }
        finally { cpp.inDeviceFunction = false }
      case decl: CPPGlobalDeclaration[Pre] => cpp.rewriteGlobalDecl(decl)
      case decl: CPPLocalDeclaration[Pre] => ???
      case func: Function[Pre] => {
        super.dispatch(func)
        cpp.storeIfSYCLFunction(func)
        cpp.storeIfCudaFunction(func)
      }

      case func: LLVMFunctionDefinition[Pre] => llvm.rewriteFunctionDef(func)
      case sDecl: LLVMStructDeclaration[Pre] => llvm.rewriteStructDecl(sDecl)
      case global: LLVMGlobalSpecification[Pre] => llvm.rewriteGlobal(global)
      case global: LLVMGlobalVariable[Pre] => llvm.rewriteGlobalVariable(global)

      case cls: Class[Pre] =>
        currentClass.having(cls) {
          currentThis.having(ThisObject[Post](succ(cls))(cls.o)) {
            val decls =
              classDeclarations.collect {
                cls.decls.foreach(dispatch)
                pvl.maybeDeclareDefaultConstructor(cls)
              }._1

            globalDeclarations.succeed(
              cls,
              cls match {
                case cls: ByReferenceClass[Pre] => cls.rewrite(decls = decls)
                case cls: ByValueClass[Pre] => cls.rewrite(decls = decls)
              },
            )
          }
        }

      case glue: JavaBipGlueContainer[Pre] => bip.rewriteGlue(glue)

      case chor: PVLChoreography[Pre] => veymont.rewriteChoreography(chor)
      case v: Variable[Pre] => llvm.rewriteLocalVariable(v)

      case other => super.dispatch(other)
    }

  override def dispatch(stat: Statement[Pre]): Statement[Post] =
    stat match {
      case _: Assert[Pre] | _: Assume[Pre] | _: Inhale[Pre] | _: Exhale[Pre] |
          _: Refute[Pre] if inSpecification.isEmpty =>
        inSpecification.having(()) { dispatch(stat) }
      case stmt
          if veymont.currentProg.nonEmpty &&
            !veymont.currentStatement.topOption.contains(stmt) =>
        veymont.rewriteStatement(stmt)
      case scope @ Scope(locals, body) =>
        def scanScope(node: Node[Pre]): Unit =
          node match {
            case Scope(_, _) =>
            case JavaLocalDeclarationStatement(
                  locals: JavaLocalDeclaration[Pre]
                ) =>
              java.declareLocal(locals)
            case other => other.subnodes.foreach(scanScope)
          }

        scope.rewrite(locals =
          variables.collect {
            locals.foreach(dispatch)
            scanScope(body)
          }._1
        )

      case branch: PVLBranch[Pre] => pvl.branch(branch)
      case loop: PVLLoop[Pre] => pvl.loop(loop)

      case JavaLocalDeclarationStatement(locals: JavaLocalDeclaration[Pre]) =>
        java.initLocal(locals)

      case CDeclarationStatement(decl) => c.rewriteLocal(decl)
      case CPPDeclarationStatement(decl) => cpp.rewriteLocalDecl(decl)
      case block: Block[Pre] if cpp.streamLocals(block).nonEmpty =>
        cpp.blockWithStreamLocals(block)
      case scope: CPPLifetimeScope[Pre] => cpp.rewriteLifetimeScope(scope)
      case goto: CGoto[Pre] => c.rewriteGoto(goto)
      case barrier: GpgpuBarrier[Pre]
          if cpp.inCudaKernel || cpp.inDeviceFunction =>
        cpp.gpuBarrier(barrier)
      case barrier: GpgpuBarrier[Pre] => c.gpuBarrier(barrier)
      case atomic: GpgpuAtomic[Pre] => c.gpuAtomic(atomic)

      case eval @ Eval(CPPInvocation(_, _, _, _)) =>
        cpp.invocationStatement(eval)

      case fold: Fold[Pre] =>
        cpp.checkPredicateFoldingAllowed(fold.res)
        fold.rewriteDefault()
      case unfold: Unfold[Pre] =>
        cpp.checkPredicateFoldingAllowed(unfold.res)
        unfold.rewriteDefault()

      case load: LLVMLoad[Pre] => llvm.rewriteLoad(load)
      case store: LLVMStore[Pre] => llvm.rewriteStore(store)
      case alloc: LLVMAllocA[Pre] => llvm.rewriteAllocA(alloc)
      case memset: LLVMMemset[Pre] => llvm.rewriteMemset(memset)
      case memcpy: LLVMMemcpy[Pre] => llvm.rewriteMemcpy(memcpy)
      case block: LLVMBasicBlock[Pre] => llvm.rewriteBasicBlock(block)
      case unreachable: LLVMBranchUnreachable[Pre] =>
        llvm.rewriteUnreachable(unreachable)
      case fracOf: LLVMFracOf[Pre] => llvm.rewriteFracOf(fracOf)
      case add: LLVMAddWithOverflow[Pre] => llvm.rewriteAddWithOverflow(add)
      case sub: LLVMSubWithOverflow[Pre] => llvm.rewriteSubWithOverflow(sub)
      case mult: LLVMMultWithOverflow[Pre] => llvm.rewriteMultWithOverflow(mult)
      case seqNew: LLVMSeqNew[Pre] => llvm.rewriteSeqNew(seqNew)
      case ret: LLVMReturn[Pre] => llvm.rewriteReturn(ret)
      case gAssign: LLVMGhostAssign[Pre] => llvm.rewriteGhostAssign(gAssign);
      case llvmEval: LLVMEval[Pre] => llvm.rewriteLLVMEval(llvmEval);
      case other => other.rewriteDefault()
    }

  override def dispatch(e: Expr[Pre]): Expr[Post] =
    e match {
      case stmt
          if veymont.currentProg.nonEmpty &&
            !veymont.currentExpr.topOption.contains(e) =>
        veymont.rewriteExpr(e)
      case result @ AmbiguousResult() =>
        implicit val o: Origin = result.o
        result.ref.get match {
          case ref: RefCFunctionDefinition[Pre] => c.result(ref)
          case ref: RefCGlobalDeclaration[Pre] => c.result(ref)
          case ref: RefCPPFunctionDefinition[Pre] => cpp.result(ref)
          case ref: RefCPPGlobalDeclaration[Pre] => cpp.result(ref)
          case ref: RefLLVMFunctionDefinition[Pre] => llvm.result(ref)
          case RefFunction(decl) => Result[Post](anySucc(decl))
          case RefProcedure(decl) => Result[Post](anySucc(decl))
          case RefJavaMethod(decl) => Result[Post](java.javaMethod.ref(decl))
          case RefJavaAnnotationMethod(decL) => ???
          case RefInstanceFunction(decl) => Result[Post](anySucc(decl))
          case RefInstanceMethod(decl) => Result[Post](anySucc(decl))
          case RefInstanceOperatorFunction(decl) => Result[Post](anySucc(decl))
          case RefInstanceOperatorMethod(decl) => Result[Post](anySucc(decl))
          case RefLLVMSpecFunction(decl) => Result[Post](anySucc(decl))
        }

      case diz @ AmbiguousThis() if cpp.cppCurrentThis.nonEmpty =>
        Local[Post](cpp.cppCurrentThis.top.ref)(diz.o)
      case diz @ AmbiguousThis() => currentThis.top

      case local: JavaLocal[Pre] => java.local(local)
      case deref: JavaDeref[Pre] => java.deref(deref)
      case inv: JavaInvocation[Pre] => java.invocation(inv)
      case inv: JavaNewClass[Pre] => java.newClass(inv)
      case arr: JavaNewLiteralArray[Pre] => java.newLiteralArray(arr)
      case arr: JavaNewDefaultArray[Pre] => java.newDefaultArray(arr)
      case str: JavaStringValue[Pre] => java.stringValue(str)
      case arr: JavaLiteralArray[Pre] => java.literalArray(arr)

      case Cast(inner, TypeValue(t))
          if t == Java.float[Pre] || t == Java.double[Pre] =>
        CastFloat(dispatch(inner), dispatch(t))(e.o)
      case Cast(inner, TypeValue(t))
          if inner.t.asPointer.isDefined && t.asPointer.isDefined =>
        PointerCast(
          dispatch(inner),
          dispatch(t),
          c.sizeOf(inner.t.asPointer.get.element, e.o),
          c.sizeOf(t.asPointer.get.element, e.o),
        )(e.o)

      case local: PVLLocal[Pre] => pvl.local(local)
      case deref: PVLDeref[Pre] => pvl.deref(deref)
      case inv: PVLNew[Pre] => pvl.newClass(inv)
      case inv: PVLInvocation[Pre] => pvl.invocation(inv)

      case local: CLocal[Pre] => c.local(local)
      case deref: CFieldAccess[Pre] => c.deref(deref)
      case deref: CStructDeref[Pre] => c.deref(deref)
      case inv: CInvocation[Pre] => c.invocation(inv)

      case shared @ SharedMemSize(_: CPPLocal[Pre]) => cpp.sharedSize(shared)
      case shared: SharedMemSize[Pre] => c.sharedSize(shared)
      case launch: CPPCudaKernelLaunch[Pre] => cpp.cudaKernelLaunch(launch)
      case cast: CPPCast[Pre] => cpp.cast(cast)
      case local: LocalThreadId[Pre] =>
        GpuLinearId[Post](global = false, cpp.cudaInt())(local.o)
      case global: GlobalThreadId[Pre] =>
        GpuLinearId[Post](global = true, cpp.cudaInt())(global.o)
      case kernel: GpgpuCudaKernelInvocation[Pre] =>
        c.cudaKernelInvocation(kernel)
      case cast: CCast[Pre] => c.cast(cast)
      case sizeof: SizeOf[Pre] => c.sizeOf(sizeof.tname, sizeof.o)

      case local: CPPLocal[Pre] => cpp.local(local)
      case deref: CPPClassMethodOrFieldAccess[Pre] => cpp.deref(deref)
      case inv: CPPInvocation[Pre] => cpp.invocation(inv)
      case lambda: CPPLambdaDefinition[Pre] =>
        cpp.rewriteLambdaDefinition(lambda)
      case arrSub @ AmbiguousSubscript(_, _) => cpp.rewriteSubscript(arrSub)
      case unfolding: Unfolding[Pre] => {
        cpp.checkPredicateFoldingAllowed(unfolding.res)
        super.dispatch(unfolding)
      }

      case assign: PreAssignExpression[Pre] =>
        assign.target match {
          case AmbiguousSubscript(v, _) =>
            v.t match {
              case _: CTVector[Pre] => return c.assignSubscriptVector(assign)
              case _ =>
            }
          case CFieldAccess(obj, _) =>
            obj.t match {
              case TOpenCLVector(_, _) => return c.assignOpenCLVector(assign)
              case _ =>
            }
          case _ =>
        }
        assign.target.t match {
          case CPPPrimitiveType(_) => cpp.preAssignExpr(assign)
          case _ => super.dispatch(assign)
        }

      case inv: SilverPartialADTFunctionInvocation[Pre] =>
        silver.adtInvocation(inv)
      case map: SilverUntypedNonemptyLiteralMap[Pre] => silver.nonemptyMap(map)

      case inv: LLVMAmbiguousFunctionInvocation[Pre] =>
        llvm.rewriteAmbiguousFunctionInvocation(inv)
      case inv: LLVMFunctionInvocation[Pre] =>
        llvm.rewriteFunctionInvocation(inv)
      case inv: LLVMWrapperInvocation[Pre] => llvm.rewriteWrapperInvocation(inv)
      case local: LLVMLocal[Pre] => llvm.rewriteNamedLocal(local)
      // TODO: This is not great, we will run this even if we're using a language that is not LLVM-IR
      case local: Local[Pre] => llvm.rewriteLocal(local)
      case pointer: LLVMFunctionPointerValue[Pre] =>
        llvm.rewriteFunctionPointer(pointer)
      case pointer: LLVMPointerValue[Pre] => llvm.rewritePointerValue(pointer)
      case gep: LLVMGetElementPointer[Pre] => llvm.rewriteGetElementPointer(gep)
      case extrVal: LLVMExtractValue[Pre] => llvm.rewriteExtractValue(extrVal)
      case int: LLVMIntegerValue[Pre] => llvm.rewriteIntegerValue(int)
      case float: LLVMFloatValue[Pre] =>
        FloatValue(float.bigDecimalValue, dispatch(float.t))(float.o)
      case sext: LLVMSignExtend[Pre] => llvm.rewriteSignExtend(sext)
      case zext: LLVMZeroExtend[Pre] => llvm.rewriteZeroExtend(zext)
      case trunc: LLVMTruncate[Pre] => llvm.rewriteTruncate(trunc)
      case fpext: LLVMFloatExtend[Pre] => llvm.rewriteFloatExtend(fpext)
      case cast: LLVMIntegerPointerCast[Pre] =>
        llvm.rewriteIntegerPointerCast(cast)
      case result: LLVMResult[Pre] => llvm.rewriteResult(result)
      case resultRef: LLVMResultRef[Pre] => llvm.rewriteResultRef(resultRef)
      case llvmPerm: LLVMPerm[Pre] => llvm.rewritePerm(llvmPerm)
      case llvmPBL: LLVMPtrBlockLength[Pre] =>
        llvm.rewritePtrBlockLength(llvmPBL)
      case llvmPBO: LLVMPtrBlockOffset[Pre] =>
        llvm.rewritePtrBlockOffset(llvmPBO)
      case llvmPL: LLVMPtrLength[Pre] => llvm.rewritePtrLength(llvmPL)
      case llvmImply: LLVMImplies[Pre] => llvm.rewriteImplies(llvmImply)
      case llvmAnd: LLVMAnd[Pre] => llvm.rewriteAnd(llvmAnd)
      case llvmOr: LLVMOr[Pre] => llvm.rewriteOr(llvmOr)
      case llvmStar: LLVMStar[Pre] => llvm.rewriteStar(llvmStar)
      case llvmOld: LLVMOld[Pre] => llvm.rewriteOld(llvmOld)
      case llvmSeqSize: LLVMSeqSize[Pre] => llvm.rewriteSeqSize(llvmSeqSize)
      case llvmSeqEq: LLVMSeqEq[Pre] => llvm.rewriteSeqEq(llvmSeqEq)
      case llvmSeqGet: LLVMSeqGet[Pre] => llvm.rewriteSeqGet(llvmSeqGet)
      case llvmSeqSlice: LLVMSeqSlice[Pre] => llvm.rewriteSeqSlice(llvmSeqSlice)
      case llvmSeqPrepend: LLVMSeqPrepend[Pre] =>
        llvm.rewriteSeqPrepend(llvmSeqPrepend)
      case llvmSeqUpdate: LLVMSeqUpdate[Pre] =>
        llvm.rewriteSeqUpdate(llvmSeqUpdate)
      case eq: AmbiguousEq[Pre] =>
        llvm.correctPointerComparison(
          eq.left,
          eq.right,
          AmbiguousEq(_, _, dispatch(eq.vectorInnerType), _)(e.o),
        )(e.o)
      case neq: AmbiguousNeq[Pre] =>
        llvm.correctPointerComparison(
          neq.left,
          neq.right,
          AmbiguousNeq(_, _, dispatch(neq.vectorInnerType), _)(e.o),
        )(e.o)
      case sel: Select[Pre] =>
        llvm.correctPointerComparison(
          sel.whenTrue,
          sel.whenFalse,
          (l, r, _) => Select(dispatch(sel.condition), l, r)(e.o),
        )(e.o)
      // On two booleans. Unlike && and ||, both operands are evaluated
      case b @ BitAnd(left, right, 0, true) if b.isOnlyBoolOp =>
        implicit val o: Origin = e.o
        countTrue(left, right) === c_const[Post](2)
      case b @ BitAnd(left, right, 0, true) =>
        BitAnd(
          bitOperand(left, right),
          bitOperand(right, left),
          determineBitVectorSize(e, left, right),
          determineBitVectorSignedness(e, left, right),
        )(b.blame)(e.o)
      case b @ BitOr(left, right, 0, true) if b.isOnlyBoolOp =>
        implicit val o: Origin = e.o
        countTrue(left, right) >= c_const[Post](1)
      case b @ BitOr(left, right, 0, true) =>
        BitOr(
          bitOperand(left, right),
          bitOperand(right, left),
          determineBitVectorSize(e, left, right),
          determineBitVectorSignedness(e, left, right),
        )(b.blame)(e.o)
      case b @ BitXor(left, right, 0, true) if b.isOnlyBoolOp =>
        Neq(dispatch(left), dispatch(right))(e.o)
      case b @ BitXor(left, right, 0, true) =>
        BitXor(
          bitOperand(left, right),
          bitOperand(right, left),
          determineBitVectorSize(e, left, right),
          determineBitVectorSignedness(e, left, right),
        )(b.blame)(e.o)
      case b @ BitShl(left, right, 0, true) =>
        BitShl(
          dispatch(left),
          dispatch(right),
          determineBitVectorSize(e, left, right),
          isSigned(bitOperandType(left)),
        )(b.blame)(e.o)
      case b @ AmbiguousBitShr(left, right) =>
        if (isSigned(bitOperandType(left))) {
          BitShr(
            dispatch(left),
            dispatch(right),
            determineBitVectorSize(e, left, right),
          )(b.blame)(e.o)
        } else {
          BitUShr(
            dispatch(left),
            dispatch(right),
            determineBitVectorSize(e, left, right),
            signed = false,
          )(b.blame)(e.o)
        }
      case b @ BitShr(left, right, 0) =>
        if (!determineBitVectorSignedness(e, left, right)) {
          throw UnsignedArithmeticShift(b)
        }
        BitShr(
          dispatch(left),
          dispatch(right),
          determineBitVectorSize(e, left, right),
        )(b.blame)(e.o)
      case b @ BitUShr(left, right, 0, true) =>
        BitUShr(
          dispatch(left),
          dispatch(right),
          determineBitVectorSize(e, left, right),
          isSigned(bitOperandType(left)),
        )(b.blame)(e.o)
      // In the program, the negation of an unsigned number x of n bits is
      // 2^n - x, and 0 for 0
      case UMinus(arg)
          if inSpecification.isEmpty && unsignedBits(arg).isDefined =>
        implicit val o: Origin = e.o
        val modulus = const[Post](BigInt(2).pow(unsignedBits(arg).get))
        Cast(
          UncheckedMath(Mod(modulus - dispatch(arg), modulus)(PanicBlame(
            "A power of two is not zero."
          ))),
          TypeValue(dispatch(bitOperandType(arg))),
        )
      case b @ BitNot(arg, 0, true) =>
        BitNot(
          dispatch(arg),
          determineBitVectorSize(e, arg, arg),
          determineBitVectorSignedness(e, arg, arg),
        )(b.blame)(e.o)

      case cmp: AmbiguousComparison[Pre] => c.rewriteComparison(cmp)
      case ord: AmbiguousOrderOp[Pre] => c.rewriteComparison(ord)
      case old: Old[Pre] if c.inRequiresOfKernel => dispatch(old.expr)
      case other => super.dispatch(other)
    }

  // A boolean operand of a bitwise operation with a number is 0 or 1. A signed
  // operand may be converted to the unsigned type of the other one; the pass
  // CTypeConversions computes that value
  private def bitOperand(e: Expr[Pre], other: Expr[Pre]): Expr[Post] = {
    implicit val o: Origin = e.o
    cppBaseType(e.t) match {
      case TBool() => Select(dispatch(e), c_const[Post](1), c_const[Post](0))
      case _ if isNaturalConstant(e) || !convertedToUnsigned(e, other) =>
        dispatch(e)
      case _ => Cast(dispatch(e), TypeValue(dispatch(bitOperandType(other))))
    }
  }

  // The number of bits, if the type of e (after promotion) is unsigned
  private def unsignedBits(e: Expr[Pre]): Option[Int] =
    bitOperandType(e) match {
      case t: TCInt[Pre] if !t.signed =>
        Some(BinOperatorTypes.getBits(t)).filter(_ >= 32)
      case _ => None
    }

  // C converts the signed one of two numbers, unless its type is larger
  private def convertedToUnsigned(e: Expr[Pre], other: Expr[Pre]): Boolean = {
    val (t, otherType) = (bitOperandType(e), bitOperandType(other))
    isSigned(t) && !isSigned(otherType) &&
    BinOperatorTypes.getBits(t) <= BinOperatorTypes.getBits(otherType)
  }

  private def isNaturalConstant(e: Expr[Pre]): Boolean =
    e match {
      case CIntegerValue(v, _) => v >= 0
      case other => cppBaseType(other.t) == TBool[Pre]()
    }

  private def countTrue(left: Expr[Pre], right: Expr[Pre])(
      implicit o: Origin
  ): Expr[Post] = {
    def one(e: Expr[Pre]): Expr[Post] =
      Select(dispatch(e), c_const[Post](1), c_const[Post](0))
    one(left) + one(right)
  }

  private def setSize(t: Type[Post], size: TypeSize): Type[Post] = {
    t.storedBits = size
    t
  }

  private def isSigned(t: Type[Pre]): Boolean =
    t match {
      case t: BitwiseType[Pre] => t.signed
      case TUnique(t: BitwiseType[Pre], _) => t.signed
      case _ => true
    }

  override def dispatch(t: Type[Pre]): Type[Post] = {
    setSize(
      t match {
        case t: JavaTClass[Pre] => java.classType(t)
        case t: CPointerType[Pre] => c.pointerType(t)
        case _: CTFunction[Pre] => TVoid()
        case t: CTVector[Pre] => c.vectorType(t)
        case t: TOpenCLVector[Pre] => c.vectorType(t)
        case t: TCInt[Pre] =>
          val cint = t.rewriteDefault()
          cint.signed = t.signed
          cint.rank = t.rank
          cint
        case t: CTArray[Pre] => c.arrayType(t)
        case t: CTStruct[Pre] => c.structType(t)
        case t: CTStructUnique[Pre] => c.structType(t)
        case t: LLVMTInt[Pre] => llvm.intType(t)
        case t: LLVMTFloat[Pre] => TFloat(t.exponent, t.mantissa)
        case t: LLVMTStruct[Pre] => llvm.structType(t)
        case t: LLVMTPointer[Pre] => llvm.pointerType(t)
        case t: LLVMTArray[Pre] => llvm.arrayType(t)
        case t: LLVMTVector[Pre] => llvm.vectorType(t)
        case t: LLVMTMetadata[Pre] =>
          TInt()(
            t.o
          ) // TODO: Ignore these by just assuming they're integers... or could we do TVoid?
        case t: CPPTArray[Pre] => cpp.arrayType(t)
        case t: CPPTClass[Pre] => cpp.classType(t)
        case other => super.dispatch(other)
      },
      t.storedBits,
    )
  }

  // The type of a C++ local or global is CPPPrimitiveType(specifiers); its
  // size and signedness are those of the type the specifiers stand for
  private def cppBaseType(t: Type[Pre]): Type[Pre] =
    t match {
      case CPPPrimitiveType(specs) => CPP.getBaseTypeFromSpecs(specs)
      case other => other
    }

  // The type of an operand of a bitwise operation. The type of a shift is that
  // of its left operand, whatever the type of the right one is.
  private def bitOperandType(e: Expr[Pre]): Type[Pre] =
    e match {
      case BitShl(left, _, _, _) => bitOperandType(left)
      case BitShr(left, _, _) => bitOperandType(left)
      case BitUShr(left, _, _, _) => bitOperandType(left)
      case AmbiguousBitShr(left, _) => bitOperandType(left)
      case BitAnd(left, right, _, _) => arithmeticType(left, right)
      case BitOr(left, right, _, _) => arithmeticType(left, right)
      case BitXor(left, right, _, _) => arithmeticType(left, right)
      case BitNot(arg, _, _) => bitOperandType(arg)
      case UMinus(arg) => bitOperandType(arg)
      case AmbiguousMinus(left, right) => arithmeticType(left, right)
      case AmbiguousPlus(left, right) => arithmeticType(left, right)
      case AmbiguousMult(left, right) => arithmeticType(left, right)
      case AmbiguousDiv(left, right) => arithmeticType(left, right)
      case AmbiguousMod(left, right) => arithmeticType(left, right)
      case AmbiguousTruncDiv(left, right) => arithmeticType(left, right)
      case AmbiguousTruncMod(left, right) => arithmeticType(left, right)
      // threadIdx and the like are unsigned numbers of 32 bits
      case acc: CPPClassMethodOrFieldAccess[Pre]
          if acc.ref.exists(_.isInstanceOf[RefCudaVecDim[Pre]]) =>
        val t = TCInt[Pre]()
        t.storedBits = TypeSize.Exact(32)
        t.signed = false
        t
      case other =>
        cppBaseType(other.t) match {
          // Promoted to int
          case TBool() =>
            val t = TCInt[Pre]()
            t.storedBits = TypeSize.Exact(32)
            t.signed = true
            t
          case t => t
        }
    }

  /** The usual arithmetic conversions: of two numbers of the same size, the
    * result is unsigned if one of them is.
    */
  private def arithmeticType(left: Expr[Pre], right: Expr[Pre]): Type[Pre] =
    (bitOperandType(left), bitOperandType(right)) match {
      case (l: TCInt[Pre], r: TCInt[Pre]) if l.storedBits == r.storedBits =>
        if (l.signed)
          r
        else
          l
      case (l, _) => l
    }

  private def determineBitVectorSize(
      op: Expr[Pre],
      left: Expr[Pre],
      right: Expr[Pre],
  ): Int = {
    (
      BinOperatorTypes.getBits(bitOperandType(left)),
      BinOperatorTypes.getBits(bitOperandType(right)),
    ) match {
      case (0, _) | (_, 0) => throw IndeterminableBitVectorSize(op)
      case (l, r) if l > r => l
      case (_, r) => r
    }
  }

  private def determineBitVectorSignedness(
      op: Expr[Pre],
      left: Expr[Pre],
      right: Expr[Pre],
  ): Boolean = {
    def signed(t: Type[Pre]): Boolean =
      t match {
        case t: BitwiseType[Pre] => t.signed
        case TUnique(t: BitwiseType[Pre], _) => t.signed
        case _ => throw IndeterminableBitVectorSign(op)
      }
    val (l, r) = (signed(bitOperandType(left)), signed(bitOperandType(right)))
    if (l == r)
      l
    // x & 1 with an unsigned x: C converts the 1, which keeps its value. So
    // does a boolean.
    else if ((l && isNaturalConstant(left)) || (r && isNaturalConstant(right)))
      false
    else
      !convertedToUnsigned(left, right) && !convertedToUnsigned(right, left)
  }

  override def dispatch(node: LoopContract[Pre]): LoopContract[Rewritten[Pre]] =
    inSpecification.having(()) {
      node match {
        case llvmLoopContract: LLVMLoopContract[Pre] =>
          llvm.rewriteLoopContract(llvmLoopContract)
        case inv: LoopInvariant[Pre] => cpp.loopInvariant(inv)
        case other => rewriteDefault(other)
      }
    }

  override def dispatch(
      contract: ApplicableContract[Pre]
  ): ApplicableContract[Post] =
    inSpecification.having(()) { super.dispatch(contract) }
}
