package vct.rewrite

import hre.util.ScopedStack
import vct.col.ast._
import vct.col.ref._
import vct.col.origin._
import vct.col.rewrite.{Generation, Rewriter, RewriterBuilder, Rewritten}
import vct.col.util.AstBuildHelpers._
import vct.col.util.SuccessionMap
import vct.result.VerificationError.UserError
import vct.rewrite.util.InlineArrays

import scala.collection.mutable

case object VariableToPointer extends RewriterBuilder {
  override def key: String = "variableToPointer"

  override def desc: String =
    "Translate locals and globals to a pointer when their addresses are taken"

  case class UnsupportedAddrOf(loc: Expr[_]) extends UserError {
    override def code: String = "unsupportedAddrOf"

    override def text: String =
      loc.o.messageInContext(
        "Taking an address of this expression is not supported"
      )
  }

  private case class CannotTakeAddressInFunction(arg: Variable[_])
      extends UserError {
    override def code: String = "addrOfFuncArg"

    override def text: String =
      arg.o.messageInContext(
        "Taking the address of a pure function's argument is not supported"
      )
  }

  private case class AddressedVariableInsufficientPermission(v: Expr[_])
      extends UserError {
    override def code: String = "addressedVariablePerm"

    override def text: String =
      v.o.messageInContext(
        "There may be insufficient permission to access this variable. Its address is taken, so it needs a permission, " +
          "like memory behind a pointer. Add Perm(<variable>, write) to the invariant of a loop that uses it"
      )
  }

  private case class LocalMayBeInUse(v: Declaration[_]) extends UserError {
    override def code: String = "localInUse"

    override def text: String =
      v.o.messageInContext(
        "This variable is gone at the end of its block, but there may be insufficient permission to it then. Its address is taken, so it may still be in use, or a contract does not give its permission back"
      )
  }

  private case class LocalInUseBlame(v: Declaration[_])
      extends Blame[ExhaleFailed] {
    override def blame(error: ExhaleFailed): Unit = throw LocalMayBeInUse(v)
  }

  /** Says that the memory is of a local of a block, and what to blame when it
    * may still be in use at the end of the block. For an array, this is in the
    * origin of its allocation. Other locals only have it for another blame.
    */
  case class MemoryOfBlock(blame: Blame[ExhaleFailed]) extends OriginContent

  private case class FreeBlame(blame: Blame[ExhaleFailed], v: Expr[_])
      extends Blame[PointerFreeError] {
    override def blame(error: PointerFreeError): Unit =
      blame.blame(
        ExhaleFailed(InsufficientPermissionToExhale(v), Exhale(v)(blame)(v.o))
      )
  }

  private object ReleaseBlame extends PanicBlame("The local is allocated.")

  // A local has no blame of its own, so this is reported as a user error
  private case class AddressedVariableBlame(v: Expr[_])
      extends Blame[PointerDerefError] {
    override def blame(error: PointerDerefError): Unit =
      error match {
        case PointerInsufficientPermission(_) =>
          throw AddressedVariableInsufficientPermission(v)
        case other =>
          PanicBlame("Address of a variable is not null").blame(other)
      }
  }

  object NonNullAlwaysInitialized
      extends PanicBlame(
        "Non-null pointer should always be initialized successfully"
      )
}

case class VariableToPointer[Pre <: Generation]() extends Rewriter[Pre] {

  import VariableToPointer._

  trait PointerSort
  case class Normal(unique: Option[BigInt]) extends PointerSort
  case class Const() extends PointerSort

  val addressedSet: mutable.Map[Node[Pre], PointerSort] =
    new mutable.HashMap[Node[Pre], PointerSort]()
  val variableMap: SuccessionMap[Variable[Pre], Variable[Post]] =
    SuccessionMap()
  val heapVarMap: SuccessionMap[Variable[Pre], LocalHeapVariable[Post]] =
    SuccessionMap()
  val noTransform: ScopedStack[scala.collection.Set[Variable[Pre]]] =
    ScopedStack()

  // The structs that another pointer may point to, by their address or by an
  // array in them
  private val addressedStructs: mutable.Set[LocalHeapVariable[Pre]] = mutable
    .Set()

  /** What a jump may leave */
  private sealed trait Enclosing
  private case class LoopBody() extends Enclosing
  private case class SwitchBody() extends Enclosing

  /** A block, with how to give up the memory of its locals. The locals are
    * added in the order of the program, so a jump only gives up what is
    * declared before it.
    */
  private case class Locals(
      vars: Set[Variable[Pre]],
      labels: Set[LabelDecl[Pre]],
      releases: mutable.ArrayBuffer[() => Statement[Post]] = mutable
        .ArrayBuffer(),
  ) extends Enclosing {
    def release: Seq[Statement[Post]] = releases.toSeq.reverse.map(_())
  }

  private val enclosing: ScopedStack[Enclosing] = ScopedStack()
  private val returnType: ScopedStack[Type[Pre]] = ScopedStack()

  private def blameOf(v: Declaration[Pre]): Blame[ExhaleFailed] =
    v.o.find[MemoryOfBlock].map(_.blame).getOrElse(LocalInUseBlame(v))

  /** Write permission to all memory of a struct */
  private def structPerm(obj: Expr[Post], t: Type[Pre])(
      implicit o: Origin
  ): Expr[Post] =
    foldStar(t.asByValueClass.get.cls.decl.decls.collect {
      case f: InstanceField[Pre]
          if !f.flags.exists(_.isInstanceOf[Final[Pre]]) =>
        val field = Deref[Post](obj, anySucc(f))(ReleaseBlame)
        if (f.t.asByValueClass.isDefined)
          structPerm(field, f.t)
        else {
          val perm = Perm[Post](FieldLocation(obj, anySucc(f)), WritePerm())
          InlineArrays.size(f).map(size =>
            perm &* InlineArrays.elements(field, size, WritePerm[Post]())
          ).getOrElse(perm)
        }
    })

  private def releaseVariable(
      v: Declaration[Pre],
      t: Type[Pre],
      pointer: () => Expr[Post],
  ): () => Statement[Post] =
    () => {
      implicit val o: Origin = v.o
      Exhale[Post](
        if (t.asByValueClass.isDefined)
          structPerm(DerefPointer(pointer())(ReleaseBlame), t)
        else
          Perm(PointerLocation(pointer())(ReleaseBlame), WritePerm())
      )(blameOf(v))
    }

  private def releaseArray(
      v: Variable[Pre],
      blame: Blame[ExhaleFailed],
  ): () => Statement[Post] =
    () => {
      implicit val o: Origin = v.o
      Eval(FreePointer[Post](dispatch(v.get))(FreeBlame(blame, v.get)))
    }

  private def isJump(stat: Statement[Pre]): Boolean =
    stat match {
      case Block(stats) => stats.lastOption.exists(isJump)
      case Scope(_, body) => isJump(body)
      case _: Return[Pre] | _: Break[Pre] | _: Continue[Pre] | _: Goto[Pre] =>
        true
      case _ => false
    }

  /** A local whose address is taken, and a local array, are gone at the end of
    * their block. So all permission to them must be back then, and is given up:
    * at the end of the block and at each jump out of it.
    */
  private def withLocals(locals: Locals, stat: Statement[Pre])(
      body: => Statement[Post]
  ): Statement[Post] =
    enclosing.having(locals) {
      val newBody = body
      if (locals.releases.isEmpty || isJump(stat))
        newBody
      else
        Block(newBody +: locals.release)(stat.o)
    }

  private def localsOf(stat: Statement[Pre], vars: Seq[Variable[Pre]]): Locals =
    Locals(vars.toSet, stat.collect { case l: Label[Pre] => l.decl }.toSet)

  private def releaseUntil(stop: Enclosing => Boolean): Seq[Statement[Post]] =
    enclosing.toSeq.takeWhile(!stop(_)).flatMap {
      case locals: Locals => locals.release
      case _ => Nil
    }

  private def releaseUntilLabel(l: LabelDecl[Pre]): Seq[Statement[Post]] =
    releaseUntil {
      case locals: Locals => locals.labels.contains(l)
      case _ => false
    }

  private def rewriteReturn(ret: Return[Pre]): Statement[Post] = {
    implicit val o: Origin = ret.o
    if (releaseUntil(_ => false).isEmpty)
      return ret.rewriteDefault()
    def releases = releaseUntil(_ => false)
    ret.result match {
      case Void() | _: Constant[Pre] => Block(releases :+ ret.rewriteDefault())
      case Local(Ref(v)) if !addressedSet.contains(v) =>
        Block(releases :+ ret.rewriteDefault())
      case value if returnType.top.asByValueClass.isDefined =>
        val result =
          new LocalHeapVariable[Post](
            TNonNullPointer(dispatch(returnType.top), None)
          )(o.where(name = "result"))
        def get = result.get(NonNullAlwaysInitialized)
        Scope(
          Nil,
          Block(
            Seq(
              HeapLocalDecl(result),
              Assign(get, dispatch(value))(AssignLocalOk),
            ) ++ releases :+ Return(get)
          ),
        )
      case value =>
        val result =
          new Variable[Post](dispatch(returnType.top))(o.where(name = "result"))
        Scope(
          Seq(result),
          Block(
            assignLocal(result.get, dispatch(value)) +: releases :+
              Return(result.get)
          ),
        )
    }
  }

  def getPointerSort(isConst: Boolean, unique: Option[BigInt]): PointerSort =
    if (!isConst)
      Normal(unique)
    else
      Const()

  def makePointer(innerType: Type[Post], pt: PointerSort): PointerType[Post] =
    pt match {
      case Normal(unique) => TNonNullPointer[Post](innerType, unique)
      case Const() => TNonNullConstPointer[Post](innerType)
    }

  def isConstPointer(pt: PointerSort) =
    pt match {
      case Const() => true
      case _ => false
    }

  def makeNewPointer(
      t: Type[Post]
  )(implicit o: Origin): PointerConstructor[Post] =
    t match {
      case TNonNullPointer(innerType, unique) =>
        NewNonNullPointer[Post](innerType, const(1), unique)(PanicBlame(
          "Size is > 0"
        ))
      case TNonNullConstPointer(innerType) =>
        NewNonNullConstPointer[Post](innerType, const(1))(PanicBlame(
          "Size is > 0"
        ))
    }

  def getAddresses(
      e: Node[Pre],
      isConst: Boolean = false,
  ): Option[(Node[Pre], PointerSort)] =
    e match {
      // Nullable PointerArrays (i.e. those in parameters) are not special cased in EncodePointerArrays
      case Local(Ref(v))
          if v.t.asByReferenceClass.isEmpty &&
            (v.t.asPointerArray.isEmpty || !v.t.asPointerArray.get.isNonNull) =>
        Some(v, getPointerSort(isConst, None))
      case AddrOfConstCast(e) => getAddresses(e, isConst = true)
      case AddrOfUniqueCast(Local(Ref(v)), unique) =>
        Some(v, getPointerSort(isConst, Some(unique)))
      case AddrOfUniqueCast(_, _) => ???
      case _ => None
    }

  private def pointedStructs(
      program: Program[Pre]
  ): Seq[LocalHeapVariable[Pre]] = {
    def struct(e: Expr[Pre]): Option[LocalHeapVariable[Pre]] =
      e match {
        case DerefPointer(HeapLocal(Ref(v)))
            if v.t.asPointer.exists(_.element.asByValueClass.isDefined) =>
          Some(v)
        case Deref(obj, _) => struct(obj)
        case _ => None
      }
    // s.a[i] only uses an element
    val elements =
      program.collect { case PointerSubscript(a: Deref[Pre], _) =>
        System.identityHashCode(a)
      }.toSet
    program.collect {
      case AddrOf(e) => struct(e)
      case AddrOf(PointerSubscript(e, _)) => struct(e)
      case a @ Deref(_, Ref(f))
          if InlineArrays.size(f).isDefined &&
            !elements.contains(System.identityHashCode(a)) =>
        struct(a)
      // A method that may return a pointer to its object
      case inv: ProcedureInvocation[Pre]
          if inv.ref.decl.returnType.asPointer.isDefined =>
        inv.args.collectFirst { case HeapLocal(Ref(v)) => v }
    }.flatten
  }

  override def dispatch(program: Program[Pre]): Program[Rewritten[Pre]] = {
    val gArgs = program.flatCollect { case c: ApplicableContract[Pre] =>
      c.givenArgs ++ c.yieldsArgs
    }.toSet[Node[Pre]]
    // Filter out variables of ghost arguments
    addressedSet.addAll(
      program.flatCollect { case AddrOf(e) => getAddresses(e) }
        .filter(a => !gArgs.contains(a._1))
    )
    addressedStructs.addAll(pointedStructs(program))
    super.dispatch(program)
  }

  override def dispatch(decl: Declaration[Pre]): Unit =
    decl match {
      case func: Function[Pre] => {
        val arg = func.args.find(addressedSet.contains(_))
        if (arg.nonEmpty) { throw CannotTakeAddressInFunction(arg.get) }
        globalDeclarations.succeed(func, func.rewriteDefault())
      }
      case proc: Procedure[Pre] => {
        val skipVars = mutable.Set[Variable[Pre]]()
        val argLocals = proc.body.map(localsOf(_, Nil))
        val extraVars = mutable
          .ArrayBuffer[(Variable[Post], LocalHeapVariable[Post], PointerSort)]()
        // Relies on args being evaluated before body
        allScopes.anySucceed(
          proc,
          proc.rewrite(
            args =
              variables.collect {
                proc.args.map { v =>
                  val newV = variables.succeed(v, v.rewriteDefault())
                  if (addressedSet.contains(v)) {
                    // These need to be localHeapVariables, otherwise the encoding of ByValueClasses does not work properly
                    heapVarMap(v) =
                      new LocalHeapVariable[Post](
                        makePointer(dispatch(v.t), addressedSet(v))
                      )(v.o)
                    skipVars += v
                    addressedSet(v) match {
                      case Normal(_) =>
                        argLocals.foreach(
                          _.releases += releaseVariable(
                            v,
                            v.t,
                            () => HeapLocal[Post](heapVarMap.ref(v))(v.o),
                          )
                        )
                      case Const() =>
                    }
                    extraVars += ((newV, heapVarMap(v), addressedSet(v)))
                  }
                }
              }._1,
            body = {
              if (proc.body.isEmpty) { None }
              else {
                def body =
                  returnType.having(proc.returnType) {
                    withLocals(argLocals.get, proc.body.get) {
                      dispatch(proc.body.get)
                    }
                  }
                if (extraVars.isEmpty) { Some(body) }
                else {
                  // Add declarations & assignments for the localHeapVariables to the start of the body
                  localHeapVariables.scope {
                    variables.scope {
                      val localHeapDecls =
                        extraVars.map { case (_, v, _) =>
                          HeapLocalDecl(v)(v.o)
                        }.toSeq
                      val block =
                        Block(localHeapDecls ++ extraVars.map {
                          case (normal, pointer, Normal(_)) =>
                            Assign(
                              pointer.get(NonNullAlwaysInitialized)(normal.o),
                              normal.get(normal.o),
                            )(AssignLocalOk)(proc.o)
                          case (normal, pointer, Const()) =>
                            implicit val o: Origin = normal.o
                            // Const pointers are sequences, so we need to assume their values
                            Assume(
                              pointer
                                .get(NonNullAlwaysInitialized)(pointer.o) ===
                                normal.get
                            )
                        }.toSeq :+ body)(proc.o)
                      Some(Scope(Seq.empty, block)(proc.o))
                    }
                  }
                }
              }
            },
            contract = {
              noTransform.having(skipVars) { dispatch(proc.contract) }
            },
          ),
        )
      }
      case v: Variable[Pre] if addressedSet.contains(v) =>
        variableMap(v) = variables.succeed(
          v,
          new Variable(makePointer(dispatch(v.t), addressedSet(v)))(v.o),
        )
      case method: InstanceMethod[Pre] =>
        returnType.having(method.returnType) {
          allScopes.anySucceed(method, method.rewriteDefault())
        }
      case other => allScopes.anySucceed(other, other.rewriteDefault())
    }

  def assignToConst(target: Expr[Pre]): Boolean =
    target match {
      case Local(v)
          if addressedSet.contains(v.decl) &&
            isConstPointer(addressedSet(v.decl)) =>
        true
      case HeapLocal(v)
          if addressedSet.contains(v.decl) &&
            isConstPointer(addressedSet(v.decl)) =>
        true
      case _ => false
    }

  override def dispatch(stat: Statement[Pre]): Statement[Post] = {
    implicit val o: Origin = stat.o
    stat match {
      case assign @ Assign(target, value) if assignToConst(target) =>
        // We cannot assign towards a const pointer, since it is modelled as sequence. So we have to assume its value
        Assume[Post](dispatch(target) === dispatch(value))
      case s: Scope[Pre] =>
        val locals = localsOf(s, s.locals)
        s.rewrite(
          locals = variables.dispatch(s.locals),
          body =
            withLocals(locals, s.body) {
              Block(s.locals.filter { local => addressedSet.contains(local) }
                .map { local =>
                  implicit val o: Origin = local.o
                  addressedSet(local) match {
                    case Normal(_) =>
                      locals.releases += releaseVariable(
                        local,
                        local.t,
                        () => Local[Post](variableMap.ref(local)),
                      )
                    case Const() =>
                  }
                  Assign(
                    Local[Post](variableMap.ref(local)),
                    makeNewPointer(variableMap(local).t),
                  )(PanicBlame("Initialisation should always succeed"))
                } ++ Seq(dispatch(s.body)))
            },
        )
      case HeapLocalDecl(v) if addressedStructs.contains(v) =>
        enclosing.toSeq.collectFirst { case locals: Locals => locals }.foreach(
          _.releases += releaseVariable(
            v,
            v.t.asPointer.get.element,
            () => HeapLocal[Post](succ(v))(v.o),
          )
        )
        stat.rewriteDefault()
      case Assign(
            Local(Ref(v)),
            array @ (_: NewPointerArray[Pre] | _: NewNonNullPointer[Pre]),
          ) if array.o.find[MemoryOfBlock].isDefined =>
        val result = stat.rewriteDefault()
        enclosing.toSeq.collectFirst {
          case locals: Locals if locals.vars.contains(v) => locals
        }.foreach(
          _.releases += releaseArray(v, array.o.find[MemoryOfBlock].get.blame)
        )
        result
      case loop: Loop[Pre] =>
        enclosing.having(LoopBody()) { loop.rewriteDefault() }
      case switch: Switch[Pre] =>
        enclosing.having(SwitchBody()) { switch.rewriteDefault() }
      case ret: Return[Pre] => rewriteReturn(ret)
      case Break(None) =>
        Block(releaseUntil(!_.isInstanceOf[Locals]) :+ stat.rewriteDefault())
      case Continue(None) =>
        Block(releaseUntil(_.isInstanceOf[LoopBody]) :+ stat.rewriteDefault())
      case Break(Some(Ref(l))) =>
        Block(releaseUntilLabel(l) :+ stat.rewriteDefault())
      case Continue(Some(Ref(l))) =>
        Block(releaseUntilLabel(l) :+ stat.rewriteDefault())
      case Goto(Ref(l)) => Block(releaseUntilLabel(l) :+ stat.rewriteDefault())
      case other => other.rewriteDefault()
    }
  }

  override def dispatch(expr: Expr[Pre]): Expr[Post] = {
    implicit val o: Origin = expr.o
    expr match {
      case Local(Ref(v))
          if addressedSet.contains(v) && !noTransform.exists(_.contains(v)) =>
        val inVarMap = variableMap.contains(v)
        val inHeapVarMap = heapVarMap.contains(v)
        val local =
          if (inVarMap && !inHeapVarMap) { Local[Post](variableMap.ref(v)) }
          else if (inHeapVarMap && !inVarMap) {
            HeapLocal[Post](heapVarMap.ref(v))
          } else {
            ??? // Something is wrong
          }
        DerefPointer(local)(AddressedVariableBlame(expr))
      case newObject @ NewObject(Ref(cls: ByValueClass[Pre])) =>
        val obj = new Variable[Post](TByValueClass(succ(cls), Seq()))
        ScopedExpr(
          Seq(obj),
          With(
            Block(
              Seq(assignLocal(obj.get, newObject.rewriteDefault())) ++
                cls.declarations.flatMap {
                  case f: InstanceField[Pre] =>
                    if (f.t.asClass.isDefined) {
                      Seq(
                        Assign(
                          Deref[Post](obj.get, anySucc(f))(PanicBlame(
                            "Initialisation should always succeed"
                          )),
                          dispatch(NewObject[Pre](f.t.asClass.get.cls)),
                        )(PanicBlame("Initialisation should always succeed"))
                      )
                    } else { Seq() }
                  case _ => Seq()
                }
            ),
            obj.get,
          ),
        )
      case a @ AddrOf(AddrOfConstCast(e)) => a.rewrite(e = dispatch(e))
      case a @ AddrOf(AddrOfUniqueCast(e, _)) => a.rewrite(e = dispatch(e))
      case other => other.rewriteDefault()
    }
  }

  override def dispatch(loc: Location[Pre]): Location[Post] = {
    implicit val o: Origin = loc.o
    loc match {
      // *&x for a local x whose address is taken is the pointer x becomes
      // (Perm(x, write) in a loop invariant, see DisambiguateLocation)
      case PointerLocation(AddrOf(local @ Local(Ref(v))))
          if !addressedSet.contains(v) =>
        throw UnsupportedAddrOf(local)
      case other => other.rewriteDefault()
    }
  }
}
