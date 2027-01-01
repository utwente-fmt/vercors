package vct.col.resolve.lang

import hre.util.FuncTools
import vct.col.ast._
import vct.col.origin._
import vct.col.ref.Ref
import vct.col.resolve._
import vct.col.resolve.ctx._
import vct.col.typerules.{CoercionUtils, TypeSize, Types}
import vct.result.VerificationError.UserError

import scala.annotation.tailrec

case object CPP {
  implicit private val o: Origin = DiagnosticOrigin

  case class CPPTypeNotSupported(node: Option[Node[_]]) extends UserError {
    override def code: String = "cppTypeNotSupported"

    override def text: String = {
      (node match {
        case Some(node) => node.o.messageInContext(_)
        case None => (text: String) => text
      })("This type is not supported by VerCors.")
    }
  }

  val NUMBER_LIKE_PREFIXES: Seq[Seq[CPPDeclarationSpecifier[_]]] = Seq(
    Nil,
    Seq(CPPUnsigned()),
    Seq(CPPSigned()),
  )

  val NUMBER_LIKE_TYPES: Seq[Seq[CPPDeclarationSpecifier[_]]] = Seq(
    Seq(CPPInt()),
    Seq(CPPShort()),
    Seq(CPPShort(), CPPInt()),
    Seq(CPPLong()),
    Seq(CPPLong(), CPPInt()),
    Seq(CPPLong(), CPPLong()),
    Seq(CPPLong(), CPPLong(), CPPInt()),
  )

  val NUMBER_LIKE_SPECIFIERS: Seq[Seq[CPPDeclarationSpecifier[_]]] =
    for (prefix <- NUMBER_LIKE_PREFIXES; t <- NUMBER_LIKE_TYPES)
      yield prefix ++ t
  // `unsigned` is `unsigned int`
  private val INT_WITHOUT_TYPE: Seq[Seq[CPPDeclarationSpecifier[_]]] = Seq(
    Seq(CPPUnsigned()),
    Seq(CPPSigned()),
  )

  case class DeclaratorInfo[G](
      params: Option[Seq[CPPParam[G]]],
      typeOrReturnType: Type[G] => Type[G],
      name: String,
      isReference: Boolean = false,
  )

  @tailrec
  def isFunctionDeclarator(declarator: CPPDeclarator[_]): Boolean =
    declarator match {
      case CPPTypedFunctionDeclarator(_, _, _) | CPPLambdaDeclarator(_) => true
      case CPPName(_) => false
      case CPPAddressingDeclarator(_, inner) => isFunctionDeclarator(inner)
      case CPPArrayDeclarator(_, inner) => isFunctionDeclarator(inner)
    }

  def getDeclaratorInfo[G](
      decl: CPPDeclarator[G],
      isParam: Boolean = false,
  ): DeclaratorInfo[G] =
    decl match {
      case CPPAddressingDeclarator(operators, inner) =>
        val innerInfo = getDeclaratorInfo(inner)
        if (
          isParam && operators.size == 1 &&
          operators.head.isInstanceOf[CPPReference[G]]
        ) {
          // Pass by reference parameter, so & can be ignored
          DeclaratorInfo(
            innerInfo.params,
            t => innerInfo.typeOrReturnType(t),
            innerInfo.name,
            isReference = true,
          )
        } else if (
          operators.collectFirst({ case x: CPPReference[G] => x }).isDefined
        ) {
          // Do not support multiple &, or & later in the sequence
          throw CPPTypeNotSupported(Some(decl))
        } else {
          DeclaratorInfo(
            innerInfo.params,
            t =>
              innerInfo.typeOrReturnType(
                FuncTools.repeat[Type[G]](TPointer(_, None), operators.size, t)
              ),
            innerInfo.name,
          )
        }
      case array @ CPPArrayDeclarator(size, inner) =>
        val innerInfo = getDeclaratorInfo(inner)
        DeclaratorInfo(
          innerInfo.params,
          t => innerInfo.typeOrReturnType(CPPTArray(size, t)(array.blame)),
          innerInfo.name,
        )
      case CPPTypedFunctionDeclarator(params, _, inner) =>
        val innerInfo = getDeclaratorInfo(inner)
        DeclaratorInfo(
          params = Some(params),
          typeOrReturnType = t => t,
          innerInfo.name,
        )
      case CPPLambdaDeclarator(params) =>
        DeclaratorInfo(params = Some(params), typeOrReturnType = t => t, "")
      case CPPName(name) =>
        DeclaratorInfo(params = None, typeOrReturnType = t => t, name)
    }

  /** The struct or class defined by a global declaration, if any. */
  def classDefinition[G](
      decl: CPPGlobalDeclaration[G]
  ): Option[CPPClassDefinition[G]] =
    decl.decl.specs.collectFirst { case d: CPPClassDefinition[G] => d }

  /** The class that a member function belongs to, if any. */
  def memberOf[G](
      func: CPPFunctionDefinition[G],
      ctx: ReferenceResolutionContext[G],
  ): Option[CPPGlobalDeclaration[G]] =
    func.specs.collectFirst { case m: CPPMemberOf[G] => m.className }
      .flatMap(name =>
        ctx.stack.flatten.collectFirst {
          case RefCPPClass(decl) if classDefinition(decl).get.name == name =>
            decl
        }
      )

  def findClassMethods[G](
      decl: CPPGlobalDeclaration[G],
      name: String,
      ctx: ReferenceResolutionContext[G],
  ): Seq[RefCPPFunctionDefinition[G]] = {
    val className = classDefinition(decl).get.name
    ctx.stack.flatten.collect {
      case ref @ RefCPPFunctionDefinition(func)
          if ref.name == name && func.specs.exists {
            case CPPMemberOf(`className`, _, false) => true
            case _ => false
          } =>
        ref
    }.distinct
  }

  def findClassField[G](
      decl: CPPGlobalDeclaration[G],
      name: String,
  ): Option[RefCPPClassField[G]] =
    classDefinition(decl).toSeq.flatMap(_.members).map(RefCPPClassField(_))
      .find(_.name == name)

  def getBaseTypeFromSpecs[G](
      specs: Seq[CPPDeclarationSpecifier[G]],
      context: Option[Node[G]] = None,
  ): Type[G] =
    specs.collectFirst { case u: CPPUnique[G] => u } match {
      case Some(u) =>
        getBaseTypeFromSpecs(
          specs.filterNot(_.isInstanceOf[CPPUnique[G]]),
          context,
        ) match {
          // The fields of a struct are in the same heap for every number, so
          // the number has no meaning (it only helps the backend)
          case cls: CPPTClass[G] => cls
          case t => TUnique(t, u.i)(u.o)
        }
      case None =>
        getUnqualifiedTypeFromSpecs(
          specs.filterNot(s =>
            s.isInstanceOf[CPPDevice[G]] || s.isInstanceOf[CPPConst[G]]
          ),
          context,
        )
    }

  private def getUnqualifiedTypeFromSpecs[G](
      specs: Seq[CPPDeclarationSpecifier[G]],
      context: Option[Node[G]],
  ): Type[G] =
    specs.collect { case spec: CPPTypeSpecifier[G] => spec } match {
      case Seq(CPPVoid()) => TVoid()
      case Seq(CPPChar()) => TChar()
      case Seq(CPPSigned() | CPPUnsigned(), CPPChar()) => TChar()
      case t
          if CPP.NUMBER_LIKE_SPECIFIERS.contains(t) ||
            CPP.INT_WITHOUT_TYPE.contains(t) => {
        val cint = TCInt[G]()
        cint.signed = isSigned(specs);
        // The sizes of the usual 64-bit Linux target (LP64), as nvcc uses;
        // needed for bitwise operations
        val longs = t.count(_.isInstanceOf[CPPLong[_]])
        // As in C.INT_TYPE_TO_RANK
        cint.rank =
          if (t.exists(_.isInstanceOf[CPPShort[_]]))
            2
          else
            3 + longs
        cint.storedBits = TypeSize.Exact(
          if (t.exists(_.isInstanceOf[CPPShort[_]]))
            16
          else if (longs > 0)
            64
          else
            32
        )
        cint
      }
      case Seq(CPPSpecificationType(t @ TCFloat(_, _))) => t
      case Seq(CPPBool()) => TBool()
      case Seq(SYCLClassDefName("event", Seq())) => SYCLTEvent()
      case Seq(SYCLClassDefName("handler", Seq())) => SYCLTHandler()
      case Seq(SYCLClassDefName("queue", Seq())) => SYCLTQueue()
      case Seq(
            SYCLClassDefName(
              name,
              Seq(CPPExprOrTypeSpecifier(Some(CIntegerValue(dim, _)), None)),
            )
          ) =>
        name match {
          case "item" => SYCLTItem(dim.intValue)
          case "nd_item" => SYCLTNDItem(dim.intValue)
          case "range" => SYCLTRange(dim.intValue)
          case "nd_range" => SYCLTNDRange(dim.intValue)
          case _ => throw CPPTypeNotSupported(context)
        }
      case Seq(
            SYCLClassDefName(
              name,
              Seq(
                CPPExprOrTypeSpecifier(None, Some(typ)),
                CPPExprOrTypeSpecifier(Some(CIntegerValue(dim, _)), None),
              ),
            )
          ) =>
        val baseType = getBaseTypeFromSpecs(Seq(typ))
        name match {
          case "buffer" => SYCLTBuffer(baseType, dim.intValue)
          case "accessor" => SYCLTAccessor(baseType, dim.intValue)
          case "local_accessor" => SYCLTLocalAccessor(baseType, dim.intValue)
          case _ => throw CPPTypeNotSupported(context)
        }
      case Seq(
            SYCLClassDefName(
              "accessor",
              Seq(
                CPPExprOrTypeSpecifier(None, Some(typ)),
                CPPExprOrTypeSpecifier(Some(CIntegerValue(dim, _)), None),
                CPPExprOrTypeSpecifier(
                  None,
                  Some(SYCLClassDefName(accessMode, Nil)),
                ),
              ),
            )
          ) =>
        val baseType = getBaseTypeFromSpecs(Seq(typ))
        accessMode match {
          case "access_mode::read_write" =>
            SYCLTAccessor(baseType, dim.intValue)
          case "access_mode::read" =>
            SYCLTAccessor(baseType, dim.intValue, readOnly = true)
          case _ => throw CPPTypeNotSupported(context)
        }
      case Seq(CPPTypedefName("VERCORS::LAMBDA", _)) => CPPTLambda()
      case Seq(defn @ CPPTypedefName(_, _)) =>
        defn.ref.get match {
          case RefCPPClass(decl) => CPPTClass(decl.ref)
          case ref => Types.notAValue(ref)
        }
      // Using a struct or class right where it is defined, e.g. `struct P {...} p;`
      case Seq(defn: CPPClassDefinition[G]) => TVoid()
      case Seq(CPPSpecificationType(typ)) => typ
      case spec +: _ => throw CPPTypeNotSupported(context.orElse(Some(spec)))
      case _ => throw CPPTypeNotSupported(context)
    }

  // XXX: We assume that everything's signed unless specified otherwise, this is not actually defined in the spec though
  def isSigned(specs: Seq[CPPDeclarationSpecifier[_]]): Boolean =
    !specs.collect { case t: CPPTypeSpecifier[_] => t }.contains(CPPUnsigned())

  def unwrappedType[G](t: Type[G]): Type[G] =
    t match {
      case CPPPrimitiveType(specs) => getBaseTypeFromSpecs(specs)
      case _ => t
    }

  def nameFromDeclarator(declarator: CPPDeclarator[_]): String =
    getDeclaratorInfo(declarator).name

  def typeOrReturnTypeFromDeclarator[G](
      specs: Seq[CPPDeclarationSpecifier[G]],
      decl: CPPDeclarator[G],
  ): Type[G] = {
    getDeclaratorInfo(decl).typeOrReturnType(CPPPrimitiveType(specs)) match {
      case CPPPrimitiveType(returnedSpecs) =>
        getBaseTypeFromSpecs(returnedSpecs)
      case x => x
    }

  }

  def paramsFromDeclarator[G](declarator: CPPDeclarator[G]): Seq[CPPParam[G]] =
    getDeclaratorInfo(declarator).params.get

  def findCPPTypeName[G](
      name: String,
      ctx: TypeResolutionContext[G],
  ): Option[CPPTypeNameTarget[G]] =
    name match {
      case "VERCORS::LAMBDA" | "VERCORS::ARRAY" => Some(RefCPPCustomType(name))
      case _ =>
        ctx.stack.flatten.collectFirst {
          case target: CPPTypeNameTarget[G] if target.name == name => target
        }
    }

  def findCPPName[G](
      name: String,
      ctx: ReferenceResolutionContext[G],
  ): Seq[CPPNameTarget[G]] = {
    val targets = ctx.stack.flatten.collect {
      case target: CPPNameTarget[G] if target.name == name => target
    }
    if (targets.nonEmpty)
      return targets

    name match {
      case "sycl::read_write" => Seq(RefSYCLAccessMode(SYCLReadWriteAccess()))
      case "sycl::read_only" => Seq(RefSYCLAccessMode(SYCLReadOnlyAccess()))
      case "sycl::range" => Seq(RefSYCLConstructorDefinition(SYCLTRange()))
      case "sycl::nd_range" => Seq(RefSYCLConstructorDefinition(SYCLTNDRange()))
      case "sycl::buffer" => Seq(RefSYCLConstructorDefinition(SYCLTBuffer()))
      case "sycl::accessor" =>
        Seq(RefSYCLConstructorDefinition(SYCLTAccessor()))
      case "sycl::local_accessor" =>
        Seq(RefSYCLConstructorDefinition(SYCLTLocalAccessor()))
      // CUDA built-in variables
      case "threadIdx" => Seq(RefCudaThreadIdx())
      case "blockDim" => Seq(RefCudaBlockDim())
      case "blockIdx" => Seq(RefCudaBlockIdx())
      case "gridDim" => Seq(RefCudaGridDim())
      case _ => Seq()
    }
  }

  def findDeref[G](
      obj: Expr[G],
      name: String,
      ctx: ReferenceResolutionContext[G],
      blame: Blame[BuiltinError],
  ): Seq[CPPDerefTarget[G]] =
    CPP.unwrappedType(obj.t) match {
      case t: TNotAValue[G] =>
        t.decl.get match {
          case RefAxiomaticDataType(decl) =>
            decl.decls.flatMap(Referrable.from).collect {
              case ref: RefADTFunction[G] if ref.name == name => ref
            }
          case _ => Nil
        }
      case CPPTClass(Ref(decl)) =>
        findClassField(decl, name).toSeq ++ findClassMethods(decl, name, ctx)
      case CTCudaVec() =>
        val ref = obj.asInstanceOf[CPPLocal[G]].ref.get
          .asInstanceOf[RefCudaVec[G]]
        name match {
          case "x" => Seq(RefCudaVecX(ref))
          case "y" => Seq(RefCudaVecY(ref))
          case "z" => Seq(RefCudaVecZ(ref))
          case _ => Nil
        }
      case t: SYCLTClass[G] =>
        findCPPName(t.namespacePath + "::" + name, ctx).collect({
          case decl: CPPDerefTarget[G]
              if decl.isInstanceOf[CPPInvocationTarget[G]] =>
            decl
        })
      case _ =>
        Spec.builtinField(CPP.unwrappedType(obj.t), name, blame, obj.o).toSeq
    }

  /** Whether these are certainly different types of a parameter. When in doubt
    * they are not, so that a definition is checked against a declaration.
    */
  private def differentTypes[G](a: Type[G], b: Type[G]): Boolean = {
    def isPointer(t: Type[G]): Boolean =
      t.isInstanceOf[CPPTArray[G]] || t.asPointer.isDefined
    def element(t: Type[G]): Type[G] =
      t match {
        case CPPTArray(_, e) => e
        case other => other.asPointer.get.element
      }
    def isKnown(t: Type[G]): Boolean =
      t match {
        case _: TCInt[G] | _: FloatType[G] | _: TBool[G] | _: TChar[G] |
            _: TVoid[G] | _: CPPTClass[G] =>
          true
        case other => isPointer(other)
      }
    (unwrappedType(a), unwrappedType(b)) match {
      case (a, b) if isPointer(a) && isPointer(b) =>
        differentTypes(element(a), element(b))
      case (a: TCInt[G], b: TCInt[G]) =>
        a.signed != b.signed || a.rank != b.rank
      case (a, b) => isKnown(a) && isKnown(b) && a != b
    }
  }

  /** Whether two declarators with one name are of different overloads */
  private def differentParams[G](
      a: CPPDeclarator[G],
      b: CPPDeclarator[G],
  ): Boolean =
    (getDeclaratorInfo(a).params, getDeclaratorInfo(b).params) match {
      case (Some(as), Some(bs)) =>
        def paramType(p: CPPParam[G]): Type[G] =
          getDeclaratorInfo(p.declarator, isParam = true)
            .typeOrReturnType(CPPPrimitiveType(p.specifiers)) match {
            case CPPPrimitiveType(specs) => getBaseTypeFromSpecs(specs)
            case t => t
          }
        as.size != bs.size || as.zip(bs).exists { case (p, q) =>
          differentTypes(paramType(p), paramType(q))
        }
      case _ => false
    }

  def findForwardDeclaration[G](
      declarator: CPPDeclarator[G],
      ctx: ReferenceResolutionContext[G],
  ): Option[RefCPPGlobalDeclaration[G]] =
    ctx.stack.flatten.collectFirst {
      case target: RefCPPGlobalDeclaration[G]
          if target.name == nameFromDeclarator(declarator) && !differentParams(
            target.decls.decl.inits(target.initIdx).decl,
            declarator,
          ) =>
        target
    }

  def findDefinition[G](
      declarator: CPPDeclarator[G],
      ctx: ReferenceResolutionContext[G],
  ): Option[RefCPPFunctionDefinition[G]] =
    ctx.stack.flatten.collectFirst {
      case target: RefCPPFunctionDefinition[G]
          if target.name == nameFromDeclarator(declarator) &&
            !differentParams(target.decl.declarator, declarator) =>
        target
    }

  def declaratorIsVarargs(decl: CPPDeclarator[_]): Boolean =
    decl match {
      case f: CPPTypedFunctionDeclarator[_] => f.varargs
      case CPPAddressingDeclarator(_, inner) => declaratorIsVarargs(inner)
      case _ => false
    }

  /** Whether the target is a C++ function with a variable number of arguments,
    * like `int printf(const char *format, ...)`.
    */
  def isVarargs[G](ref: CPPInvocationTarget[G]): Boolean =
    ref match {
      case globalDeclRef: RefCPPGlobalDeclaration[G]
          if globalDeclRef.decls.decl.inits.size == 1 =>
        declaratorIsVarargs(globalDeclRef.decls.decl.inits.head.decl)
      case functionDeclRef: RefCPPFunctionDefinition[G] =>
        declaratorIsVarargs(functionDeclRef.decl.declarator)
      case _ => false
    }

  def getParamTypes[G](ref: CPPInvocationTarget[G]): Seq[Type[G]] =
    ref match {
      case globalDeclRef: RefCPPGlobalDeclaration[G]
          if globalDeclRef.decls.decl.inits.size == 1 =>
        paramsFromDeclarator(globalDeclRef.decls.decl.inits.head.decl)
          .map(param => getBaseTypeFromSpecs(param.specifiers))
      case functionDeclRef: RefCPPFunctionDefinition[G] =>
        paramsFromDeclarator(functionDeclRef.decl.declarator)
          .map(param => getBaseTypeFromSpecs(param.specifiers))
      case functionRef: RefFunction[G] =>
        functionRef.decl.args.map(variable => variable.t)
      case procedureRef: RefProcedure[G] =>
        procedureRef.decl.args.map(variable => variable.t)
      case predicateRef: RefPredicate[G] =>
        predicateRef.decl.args.map(variable => variable.t)
      case instanceFunctionRef: RefInstanceFunction[G] =>
        instanceFunctionRef.decl.args.map(variable => variable.t)
      case instanceMethodRef: RefInstanceMethod[G] =>
        instanceMethodRef.decl.args.map(variable => variable.t)
      case instancePredicateRef: RefInstancePredicate[G] =>
        instancePredicateRef.decl.args.map(variable => variable.t)
      case aDTFunctionRef: RefADTFunction[G] =>
        aDTFunctionRef.decl.args.map(variable => variable.t)
      case modelProcessRef: RefModelProcess[G] =>
        modelProcessRef.decl.args.map(variable => variable.t)
      case modelActionRef: RefModelAction[G] =>
        modelActionRef.decl.args.map(variable => variable.t)
      case proverFunctionRef: RefProverFunction[G] =>
        proverFunctionRef.decl.args.map(variable => variable.t)
      case _ => Seq()
    }

  /** Argument compatibility for C++ calls: as for other languages, but any
    * pointer may be passed for a `void*` parameter.
    */
  /** The number of trailing parameters with a default argument. */
  def defaultCount[G](ref: CPPInvocationTarget[G]): Int = {
    val params =
      ref match {
        case globalDeclRef: RefCPPGlobalDeclaration[G]
            if globalDeclRef.decls.decl.inits.size == 1 =>
          paramsFromDeclarator(globalDeclRef.decls.decl.inits.head.decl)
        case functionDeclRef: RefCPPFunctionDefinition[G] =>
          paramsFromDeclarator(functionDeclRef.decl.declarator)
        case _ => Nil
      }
    params.reverse.takeWhile(_.default.isDefined).size
  }

  def compatTypes[G](
      args: Seq[Expr[G]],
      types: Seq[Type[G]],
      varargs: Boolean = false,
      defaults: Int = 0,
  ): Boolean =
    (args.size == types.size || (varargs && args.size > types.size) ||
      (args.size < types.size && args.size >= types.size - defaults)) &&
      types.zip(args).forall { case (t, e) =>
        (unwrappedType(t), unwrappedType(e.t)) match {
          case (TPointer(TVoid(), _), other) if other.asPointer.isDefined =>
            true
          case (TPointer(TPointer(TVoid(), _), _), TPointer(inner, _))
              if unwrappedType(inner).asPointer.isDefined =>
            true
          // float is promoted to double (fabs(f))
          case (tf: FloatType[G], ef: FloatType[G])
              if CoercionUtils.getCoercion(ef, tf).isDefined =>
            true
          case _ => t.superTypeOf(e.t)
        }
      }

  def resolveInvocation[G](
      applicable: Expr[G],
      args: Seq[Expr[G]],
      ctx: ReferenceResolutionContext[G],
  ): CPPInvocationTarget[G] = {
    applicable.t match {
      case t: TNotAValue[G] =>
        (t.decl.get, applicable) match {
          // Do not check arguments for BuiltinInstanceMethods as we do not know the argument types
          case (target: BuiltinInstanceMethod[G], _) => target
          // Resolve the SYCL constructor
          case (RefSYCLConstructorDefinition(typ), CPPLocal(_, genericArgs)) =>
            typ.findConstructor(genericArgs, args) match {
              case Some(constructorRef) => constructorRef
              case None => throw NotApplicable(applicable)
            }
          // The previously found method is already the correct one
          case (target: CPPInvocationTarget[G], _)
              if isCompatible(args, target) && conversions(args, target) == 0 =>
            target
          case (_, local @ CPPLocal(name, genericArgs)) =>
            // Currently linked method does not have correct params
            // So find all declarations with correct name and see if there is
            // an alternative whose parameters do match the arguments
            val allDecls = findCPPName(name, ctx).collect({
              case decl: CPPInvocationTarget[G] => decl
            })
            val foundMatch: CPPInvocationTarget[G] =
              findAlternativeInvocationTarget(
                applicable,
                args,
                // For equally good functions, the one that was found before
                t.decl.toSeq.collect { case d: CPPInvocationTarget[G] => d } ++
                  allDecls,
              )
            local.ref = Some(foundMatch.asInstanceOf[CPPNameTarget[G]])
            t.decl = Some(foundMatch)
            foundMatch
          case (_, deref @ CPPClassMethodOrFieldAccess(classInstance, name)) =>
            // Currently linked method does not have correct params
            // So find all declarations with correct name and see if there is
            // an alternative whose parameters do match the arguments
            val allDecls = findDeref(classInstance, name, ctx, deref.blame)
              .collect({ case target: CPPInvocationTarget[G] => target })
            val foundMatch: CPPInvocationTarget[G] =
              findAlternativeInvocationTarget(
                applicable,
                args,
                // For equally good functions, the one that was found before
                t.decl.toSeq.collect { case d: CPPInvocationTarget[G] => d } ++
                  allDecls,
              )
            deref.ref = Some(foundMatch.asInstanceOf[CPPDerefTarget[G]])
            t.decl = Some(foundMatch)
            foundMatch
          case _ => throw NotApplicable(applicable)
        }
      case _ => throw NotApplicable(applicable)
    }
  }

  private def isCompatible[G](
      args: Seq[Expr[G]],
      target: CPPInvocationTarget[G],
  ): Boolean =
    compatTypes(
      args,
      getParamTypes(target),
      isVarargs(target),
      defaultCount(target),
    )

  /** How much the arguments have to be converted for an overload: nothing for
    * an argument of the same type, and less for a promotion to a larger type of
    * number than for another conversion.
    */
  private def conversions[G](
      args: Seq[Expr[G]],
      target: CPPInvocationTarget[G],
  ): Int =
    getParamTypes(target).zip(args).map { case (t, arg) =>
      (unwrappedType(t), unwrappedType(arg.t)) match {
        case (t, a) if !differentTypes(t, a) => 0
        case (_: TCInt[G], _: TBool[G] | _: TChar[G]) => 1
        case (t: TCInt[G], a: TCInt[G])
            if t.signed && t.rank == 3 && a.rank < 3 =>
          1
        case (_: FloatType[G], _: FloatType[G]) => 1
        case _ => 1000
      }
    }.sum

  private def findAlternativeInvocationTarget[G](
      applicable: Expr[G],
      args: Seq[Expr[G]],
      decls: Seq[CPPInvocationTarget[G]],
  ): CPPInvocationTarget[G] = {
    decls.filter(isCompatible(args, _)).minByOption(conversions(args, _))
      .getOrElse(throw NotApplicable(applicable))
  }
}
