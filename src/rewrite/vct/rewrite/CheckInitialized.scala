package vct.rewrite

import hre.util.ScopedStack
import vct.col.ast._
import vct.col.origin._
import vct.col.ref.{LazyRef, Ref}
import vct.col.rewrite.{Generation, Rewriter, RewriterBuilderArg}
import vct.col.util.AstBuildHelpers._
import vct.result.VerificationError.UserError

import scala.collection.mutable

/** Checks that variables and memory have a value before they are used.
  *
  * Memory, and the locals that may not have a value, get the type `option<T>`:
  * `none` when there is no value yet. Every use is an `OptGet`, which requires
  * that there is a value, in code and in specifications. So a condition never
  * compares `none`. A write stores `some(v)`. Values themselves, such as
  * arguments and results of functions, always exist. A local of which the
  * address is not used gets a boolean instead.
  *
  * A condition in a contract or invariant, such as `a[i] == 0`, also says that
  * a[i] has a value. When nothing is said about the value, `\initialized(a[i])`
  * says that there is one.
  *
  * A copy of memory by the runtime may copy memory without a value. So in the
  * contract of a function without a body, an equality of two locations compares
  * the options.
  *
  * Fields of structs are memory too. A copy of a struct copies the options.
  *
  * Decision: variables outside functions are not checked.
  */
case object CheckInitialized extends RewriterBuilderArg[Boolean] {
  override def key: String = "checkInitialized"
  override def desc: String =
    "Check that memory is written before it is read, if enabled."

  private case class ReadBlame(read: Expr[_], blame: Blame[PointerDerefError])
      extends Blame[VerificationFailure] {
    override def blame(error: VerificationFailure): Unit =
      blame.blame(PointerUninitialized(read))
  }

  private case class FieldReadBlame(
      read: Expr[_],
      blame: Blame[ClassDerefError],
  ) extends Blame[VerificationFailure] {
    override def blame(error: VerificationFailure): Unit =
      blame.blame(FieldUninitialized(read))
  }

  private case class LocalReadBlame(
      read: Expr[_],
      blame: Blame[LocalUninitialized],
  ) extends Blame[VerificationFailure] {
    override def blame(error: VerificationFailure): Unit =
      blame.blame(LocalUninitialized(read))
  }

  private object NoLocalBlame
      extends PanicBlame(
        "A local that is not initialized is only read in a method."
      )

  private case class InKernel(blame: Blame[KernelFailure])
      extends Blame[LocalUninitialized] {
    override def blame(error: LocalUninitialized): Unit =
      blame.blame(KernelCallableFailure(error))
  }

  /** On an OptGet: that there is a value must be checked, also when the result
    * is only put in an option again. (See ImportOption.)
    */
  case object CheckedGet extends OriginContent

  // Ghost memory of the model of CUDA, which always has a value
  private val ghostMemory = Set("cuda_event_record", "cuda_stream_token")

  case class AddressOfParameter(e: Expr[_]) extends UserError {
    override def code: String = "initializedAddressOfParameter"
    override def text: String =
      e.o.messageInContext(
        "With --check-initialized, the address of a parameter is not supported. Copy the parameter to a local."
      )
  }
}

case class CheckInitialized[Pre <: Generation](enabled: Boolean)
    extends Rewriter[Pre] {
  import CheckInitialized._

  // The fields of structs that may not have a value
  private val structFields: mutable.Set[InstanceField[Pre]] = mutable.Set()

  override def dispatch(program: Program[Pre]): Program[Post] = {
    if (enabled)
      program.declarations.foreach {
        case struct: ByValueClass[Pre] =>
          struct.decls.foreach {
            case f: InstanceField[Pre] if checkedType(f.t).isDefined =>
              structFields += f
            case _ =>
          }
        case _ =>
      }
    super.dispatch(program)
  }

  // Locals that may not have a value: declared without one, or changed through
  // their address
  private val mayLackValue: mutable.Set[Variable[Pre]] = mutable.Set()
  // Those of which the address is not used keep their type, and
  // have a boolean that says whether they have a value. So the permissions for
  // what they point to stay the same.
  private val hasValue: mutable.Map[Variable[Pre], Variable[Post]] = mutable
    .Map()
  // In a specification: the locals that have a value according to the part
  // before it
  private var known: Set[Variable[Pre]] = Set()
  private val localBlame: ScopedStack[Blame[LocalUninitialized]] = ScopedStack()
  private val inAbstractContract: ScopedStack[Unit] = ScopedStack()

  // ---- How memory stores a value of type t

  private def checkedType(t: Type[Pre]): Option[Type[Pre]] =
    t match {
      case TUnique(inner, _) => checkedType(inner)
      case TConst(inner) => checkedType(inner)
      case _: TInt[Pre] | _: TFloat[Pre] | _: TChar[Pre] => Some(t)
      case _: PointerType[Pre] => Some(t)
      case _: TBool[Pre] => Some(t)
      case _ => None
    }

  /** The T of option<T>. Decision: a bool is stored as 0 or 1, as Z3 cannot use
    * a value of type bool in a trigger.
    */
  private def optionOf(t: Type[Pre]): Type[Post] =
    t match {
      case _: TBool[Pre] => TInt()
      case _ => dispatch(t)
    }

  /** The type of memory with elements of type t. */
  private def stored(t: Type[Pre]): Type[Post] =
    checkedType(t) match {
      case Some(inner) =>
        t match {
          case TUnique(_, unique) => TUnique(TOption(optionOf(inner)), unique)
          case TConst(_) => TConst(TOption(optionOf(inner)))
          case _ => TOption(optionOf(inner))
        }
      case _ => dispatch(t)
    }

  private def flagOf(e: Expr[Pre]): Option[Variable[Post]] =
    e match {
      case Local(Ref(v)) => hasValue.get(v)
      case _ => None
    }

  private def isKnown(e: Expr[Pre]): Boolean =
    e match {
      case Local(Ref(v)) => known.contains(v)
      case _ => false
    }

  /** The value that memory holds; it is an error when there is none. */
  private def getValue(e: Expr[Pre], blame: Blame[VerificationFailure])(
      memory: Expr[Post]
  ): Expr[Post] =
    checkedType(e.t) match {
      case Some(_) if flagOf(e).isDefined =>
        if (isKnown(e))
          memory
        else
          Asserting(flagOf(e).get.get(e.o), memory)(blame)(e.o)
      case Some(t) =>
        implicit val o: Origin = e.o
        valueOf(t, OptGet(memory)(blame)(o.withContent(CheckedGet)))
      case None => memory
    }

  private def valueOf(t: Type[Pre], stored: Expr[Post])(
      implicit o: Origin
  ): Expr[Post] =
    t match {
      case _: TBool[Pre] => stored !== const[Post](0)
      case _ => stored
    }

  /** What memory of type t holds after writing the value. */
  private def written(t: Type[Pre], value: Expr[Post]): Expr[Post] =
    checkedType(t) match {
      case Some(inner) =>
        implicit val o: Origin = value.o
        inner match {
          case _: TBool[Pre] =>
            OptSomeTyped(TInt(), Select(value, const[Post](1), const[Post](0)))
          case _ => OptSomeTyped(dispatch(inner), value)
        }
      case None => value
    }

  /** Whether the location e, or an old one, has a value. */
  private def isInitialized(e: Expr[Pre]): Expr[Post] = {
    implicit val o: Origin = e.o
    if (flagOf(e).isDefined)
      return flagOf(e).get.get
    val (locationType, memory) =
      e match {
        case Old(inner, at) =>
          (
            inner.t,
            Old(location(inner), at.map(succ(_: Ref[Pre, LabelDecl[Pre]])))(
              PanicBlame("The value is used too.")
            ),
          )
        case _ => (e.t, location(e))
      }
    checkedType(locationType) match {
      case Some(t) => memory !== OptNoneTyped(optionOf(t))
      case None => tt
    }
  }
  private def succ(ref: Ref[Pre, LabelDecl[Pre]]): Ref[Post, LabelDecl[Post]] =
    succ[LabelDecl[Post]](ref.decl)

  // ---- Locations

  private def isGhostMemory(pointer: Expr[Pre]): Boolean =
    pointer match {
      case inv: Invocation[Pre] =>
        ghostMemory.contains(inv.ref.decl.o.getPreferredNameOrElse().camel) ||
        ghostMemory.contains(inv.ref.decl.o.getPreferredNameOrElse().snake)
      case PointerAdd(p, _) => isGhostMemory(p)
      case _ => false
    }

  /** Whether e is a location that may not have a value. */
  private def isLocation(e: Expr[Pre]): Boolean =
    e match {
      case InlinePattern(inner, _, _) => isLocation(inner)
      case PointerSubscript(p, _) =>
        !isGhostMemory(p) && checkedType(e.t).isDefined
      case DerefPointer(p) => !isGhostMemory(p) && checkedType(e.t).isDefined
      case _: PointerArraySubscript[Pre] => checkedType(e.t).isDefined
      case Deref(_, Ref(field)) => structFields.contains(field)
      case Local(Ref(v)) => mayLackValue.contains(v)
      case _ => false
    }

  private def blameOf(e: Expr[Pre]): Blame[VerificationFailure] =
    e match {
      case InlinePattern(inner, _, _) => blameOf(inner)
      case p: PointerSubscript[Pre] => ReadBlame(p, p.blame)
      case p: DerefPointer[Pre] => ReadBlame(p, p.blame)
      case p: PointerArraySubscript[Pre] => ReadBlame(p, p.blame)
      case d: Deref[Pre] => FieldReadBlame(d, d.blame)
      case _ => LocalReadBlame(e, localBlame.topOption.getOrElse(NoLocalBlame))
    }

  /** The location itself, and not its value: in an assignment, for its address,
    * and in triggers.
    */
  private def location(e: Expr[Pre]): Expr[Post] =
    if (isLocation(e))
      e match {
        case InlinePattern(inner, parent, group) =>
          InlinePattern(location(inner), parent, group)(e.o)
        case _ => e.rewriteDefault()
      }
    else
      dispatch(e)

  // ---- Specifications

  private def isCopy(l: Expr[Pre], r: Expr[Pre]): Boolean = {
    def readsLocation(e: Expr[Pre]): Boolean =
      e match {
        case Old(inner, _) => isLocation(inner)
        case _ => isLocation(e)
      }
    inAbstractContract.nonEmpty && readsLocation(l) && readsLocation(r)
  }

  private def copied(e: Expr[Pre]): Expr[Post] =
    e match {
      case old @ Old(inner, at) =>
        Old(location(inner), at.map(succ(_: Ref[Pre, LabelDecl[Pre]])))(
          old.blame
        )(e.o)
      case _ => location(e)
    }

  /** The locations of which e always uses the value. */
  private def uses(e: Expr[Pre]): Seq[Expr[Pre]] =
    e match {
      // The right side is only evaluated sometimes
      case And(l, _) => uses(l)
      case Or(l, _) => uses(l)
      case Implies(l, _) => uses(l)
      case Select(c, _, _) => uses(c)
      case _: Binder[Pre] | _: Initialized[Pre] | _: Unfolding[Pre] => Nil
      case old @ Old(inner, at) =>
        uses(inner).filter {
          case Old(_, _) => false
          case _ => true
        }.map(Old(_, at)(old.blame)(e.o))
      case AddrOf(inner) if isLocation(inner) => inner.subnodes.flatMap(usesIn)
      case InlinePattern(inner, _, _) if isLocation(e) =>
        inner.subnodes.flatMap(usesIn) :+ inner
      case _ if isLocation(e) => e.subnodes.flatMap(usesIn) :+ e
      case _ => e.subnodes.flatMap(usesIn)
    }
  private def usesIn(node: Node[Pre]): Seq[Expr[Pre]] =
    node match {
      case e: Expr[Pre] => uses(e)
      case InLinePatternLocation(loc, _) => usesIn(loc)
      case _ => node.subnodes.flatMap(usesIn)
    }

  /** The locals that have a value when e holds. */
  private def establish(e: Expr[Pre]): Unit =
    known ++= uses(e).collect {
      case Local(Ref(v)) if hasValue.contains(v) => v
    } ++
      (e match {
        case Initialized(Local(Ref(v))) if hasValue.contains(v) => Seq(v)
        case _ => Nil
      })

  /** What is known in a part of a specification does not hold after it. */
  private def inPart[T](f: => T): T = {
    val before = known
    try { f }
    finally { known = before }
  }

  private def withUses(e: Expr[Pre], makeResult: => Expr[Post]): Expr[Post] = {
    implicit val o: Origin = e.o
    val init = uses(e).distinct.filterNot(isKnown).map(isInitialized)
    establish(e)
    val result = inPart(makeResult)
    if (init.isEmpty)
      result
    else if (e.t == TBool[Pre]())
      // Not a conjunction, which later passes may split over quantifiers: the
      // condition is only well-defined when the locations have a value
      Select(foldAnd(init), result, ff[Post])
    else
      Star(foldAnd(init), result)
  }

  /** A specification, in which the use of a location also says that it has a
    * value. Only where a condition must hold: not in a negation.
    */
  private def claim(e: Expr[Pre]): Expr[Post] = {
    implicit val o: Origin = e.o
    e match {
      case And(l, r) => And(claim(l), claim(r))
      case Star(l, r) => Star(claim(l), claim(r))
      case Or(l, r) => Or(inPart(claim(l)), inPart(claim(r)))
      case Implies(l, r) => withUses(e, Implies(dispatch(l), claim(r)))
      case Select(c, a, b) if e.t == TBool[Pre]() || e.t == TResource[Pre]() =>
        withUses(e, Select(dispatch(c), inPart(claim(a)), inPart(claim(b))))
      case q: Starall[Pre] => inPart(quantifier(q, claim))
      case q: Forall[Pre] => inPart(quantifier(q, claim))
      case Eq(l, r) if isCopy(l, r) => Eq(copied(l), copied(r))
      case AmbiguousEq(l, r, _, _) if isCopy(l, r) => Eq(copied(l), copied(r))
      case _ => withUses(e, dispatch(e))
    }
  }

  private def quantifier(
      e: Expr[Pre],
      body: Expr[Pre] => Expr[Post],
  ): Expr[Post] = {
    def patterns(ts: Seq[Seq[Expr[Pre]]]) = ts.map(_.map(location))
    variables.scope {
      localHeapVariables.scope {
        e match {
          case q: Starall[Pre] =>
            val bindings = variables.dispatch(q.bindings)
            Starall(bindings, patterns(q.triggers), body(q.body))(q.blame)(e.o)
          case q: Forall[Pre] =>
            val bindings = variables.dispatch(q.bindings)
            Forall(bindings, patterns(q.triggers), body(q.body))(e.o)
          case q: Exists[Pre] =>
            val bindings = variables.dispatch(q.bindings)
            Exists(bindings, patterns(q.triggers), body(q.body))(e.o)
          case _ => e.rewriteDefault()
        }
      }
    }
  }

  private def claim(p: AccountedPredicate[Pre]): AccountedPredicate[Post] =
    p match {
      case UnitAccountedPredicate(pred) =>
        UnitAccountedPredicate(claim(pred))(p.o)
      case SplitAccountedPredicate(l, r) =>
        SplitAccountedPredicate(claim(l), claim(r))(p.o)
    }

  // ---- The program

  override def dispatch(t: Type[Pre]): Type[Post] =
    if (enabled)
      t match {
        case TPointer(element, unique) => TPointer(stored(element), unique)(t.o)
        case TNonNullPointer(element, unique) =>
          TNonNullPointer(stored(element), unique)(t.o)
        case TConstPointer(element) => TConstPointer(stored(element))(t.o)
        case arr: TPointerArray[Pre] =>
          arr.rewrite(element = stored(arr.element))
        case arr: TNonNullPointerArray[Pre] =>
          arr.rewrite(element = stored(arr.element))
        case _ => super.dispatch(t)
      }
    else
      super.dispatch(t)

  override def dispatch(e: Expr[Pre]): Expr[Post] =
    e match {
      case _ if !enabled =>
        e match {
          case _: Initialized[Pre] => tt
          case _ => e.rewriteDefault()
        }
      case Initialized(value) => isInitialized(value)
      case _ if isLocation(e) => getValue(e, blameOf(e))(location(e))
      case AddrOf(inner) => AddrOf(location(inner))(e.o)
      case ass: PreAssignExpression[Pre] =>
        val result = assignExpr(ass)
        if (isLocation(ass.target) && flagOf(ass.target).isEmpty)
          getValue(ass.target, PanicBlame("The value was just written."))(
            result
          )
        else
          result
      case ass: PostAssignExpression[Pre] =>
        val result = assignExpr(ass)
        if (isLocation(ass.target) && flagOf(ass.target).isEmpty)
          getValue(ass.target, blameOf(ass.target))(result)
        else
          result
      case update: GpgpuAtomicUpdate[Pre] if isLocation(update.location) =>
        getValue(update.location, blameOf(update.location))(atomic(update))
      case _: Starall[Pre] | _: Forall[Pre] | _: Exists[Pre] =>
        quantifier(e, dispatch)
      case p @ PointsTo(loc, perm, value) =>
        val t =
          loc match {
            case PointerLocation(pointer) => pointer.t.asPointer.map(_.element)
            case _ => None
          }
        PointsTo(
          dispatch(loc),
          dispatch(perm),
          t.map(written(_, dispatch(value))).getOrElse(dispatch(value)),
        )(p.o)
      case n: NewPointer[Pre] => n.rewrite(element = stored(n.element))
      case n: NewNonNullPointer[Pre] => n.rewrite(element = stored(n.element))
      case n: NewPointerArray[Pre] => n.rewrite(element = stored(n.element))
      case _ => e.rewriteDefault()
    }

  private def writtenTo(target: Expr[Pre], value: Expr[Pre]): Expr[Post] =
    if (isLocation(target) && flagOf(target).isEmpty)
      written(target.t, dispatch(value))
    else
      dispatch(value)

  private def assignExpr(e: Expr[Pre]): Expr[Post] = {
    implicit val o: Origin = e.o
    val (target, result) =
      e match {
        case ass @ PreAssignExpression(t, v) =>
          (t, PreAssignExpression(location(t), writtenTo(t, v))(ass.blame))
        case ass @ PostAssignExpression(t, v) =>
          (t, PostAssignExpression(location(t), writtenTo(t, v))(ass.blame))
      }
    flagOf(target).map(flag => Then(result, assignLocal(flag.get, tt[Post])))
      .getOrElse(result)
  }

  private def atomic(update: GpgpuAtomicUpdate[Pre]): Expr[Post] =
    update.rewrite(
      location = location(update.location),
      value = writtenTo(update.location, update.value),
    )

  override def dispatch(loc: Location[Pre]): Location[Post] =
    loc match {
      case InLinePatternLocation(inner, pattern) if enabled =>
        InLinePatternLocation(dispatch(inner), location(pattern))(loc.o)
      case _ => super.dispatch(loc)
    }

  private def withFlag(target: Expr[Pre], assign: Statement[Post])(
      implicit o: Origin
  ): Statement[Post] =
    flagOf(target).map { flag =>
      Block(Seq(assign, assignLocal(flag.get, tt[Post])))
    }.getOrElse(assign)

  override def dispatch(stat: Statement[Pre]): Statement[Post] = {
    implicit val o: Origin = stat.o
    if (!enabled)
      return stat.rewriteDefault()
    stat match {
      case LocalDecl(v) if hasValue.contains(v) =>
        Block(Seq(
          stat.rewriteDefault(),
          LocalDecl(hasValue(v)),
          assignLocal(hasValue(v).get, ff[Post]),
        ))
      case ass @ Assign(t, v) =>
        withFlag(t, Assign(location(t), writtenTo(t, v))(ass.blame))
      case ass @ AssignInitial(t, v) =>
        withFlag(t, AssignInitial(location(t), writtenTo(t, v))(ass.blame))
      // The result is not used
      case Eval(
            e @ (_: PreAssignExpression[Pre] | _: PostAssignExpression[Pre])
          ) =>
        Eval(assignExpr(e))
      case Eval(update: GpgpuAtomicUpdate[Pre]) => Eval(atomic(update))
      case a @ Exhale(e) => inPart(Exhale(claim(e))(a.blame))
      case Inhale(e) => inPart(Inhale(claim(e)))
      case Assume(e) => inPart(Assume(claim(e)))
      case b: GpgpuBarrier[Pre] =>
        b.rewrite(
          requires = inPart(claim(b.requires)),
          ensures = inPart(claim(b.ensures)),
          kernelInvariant = inPart(claim(b.kernelInvariant)),
        )
      case f: FramedProof[Pre] =>
        f.rewrite(pre = inPart(claim(f.pre)), post = inPart(claim(f.post)))
      case _ => stat.rewriteDefault()
    }
  }

  override def dispatch(c: LoopContract[Pre]): LoopContract[Post] =
    c match {
      case inv @ LoopInvariant(e, decreases) if enabled =>
        inPart(LoopInvariant(claim(e), decreases.map(dispatch))(inv.blame)(c.o))
      case it: IterationContract[Pre] if enabled =>
        it.rewrite(
          requires = inPart(claim(it.requires)),
          ensures = inPart(claim(it.ensures)),
          context_everywhere = inPart(claim(it.context_everywhere)),
        )
      case _ => c.rewriteDefault()
    }

  override def dispatch(c: ApplicableContract[Pre]): ApplicableContract[Post] =
    if (enabled)
      c.rewrite(
        requires = claim(c.requires),
        ensures = claim(c.ensures),
        contextEverywhere = claim(c.contextEverywhere),
        kernelInvariant = claim(c.kernelInvariant),
      )
    else
      c.rewriteDefault()

  override def dispatch(decl: Declaration[Pre]): Unit =
    decl match {
      case _ if !enabled => super.dispatch(decl)
      case v: Variable[Pre]
          if mayLackValue.contains(v) && !hasValue.contains(v) =>
        variables.succeed(v, v.rewrite(t = stored(v.t)))
      case f: InstanceField[Pre] if structFields.contains(f) =>
        classDeclarations.succeed(f, f.rewrite(t = stored(f.t)))
      case p: Procedure[Pre] =>
        findLocals(p, p.args)
        localBlame.having(p.blame) {
          if (p.body.isEmpty)
            inAbstractContract.having(()) { super.dispatch(p) }
          else
            super.dispatch(p)
        }
      case k: GpuKernel[Pre] =>
        findLocals(k, k.params)
        localBlame.having(InKernel(k.blame)) { super.dispatch(k) }
      case f: Function[Pre]
          if ghostMemory.contains(f.o.getPreferredNameOrElse().snake) ||
            ghostMemory.contains(f.o.getPreferredNameOrElse().camel) =>
        // Its memory always has a value
        globalDeclarations.succeed(
          f,
          f.rewrite(returnType =
            f.returnType match {
              case TPointer(element, unique) =>
                TPointer(super.dispatch(element), unique)
              case t => dispatch(t)
            }
          ),
        )
      case p: Predicate[Pre] =>
        globalDeclarations.succeed(p, p.rewrite(body = p.body.map(claim)))
      case _ => super.dispatch(decl)
    }

  /** The locals that do not get a value directly after their declaration, and
    * those that are changed through their address: a pointer to them is a
    * pointer to memory.
    */
  private def findLocals(
      decl: Declaration[Pre],
      params: Seq[Variable[Pre]],
  ): Unit = {
    decl.foreach {
      case Block(statements) =>
        statements.zipWithIndex.foreach {
          case (LocalDecl(v), i)
              if checkedType(v.t).isDefined && !statements.lift(i + 1).exists {
                case Assign(Local(ref), _) => ref.decl == v
                case AssignInitial(Local(ref), _) => ref.decl == v
                case _ => false
              } =>
            mayLackValue += v
          case _ =>
        }
      case e @ AddrOf(Local(Ref(v))) if checkedType(v.t).isDefined =>
        if (params.contains(v))
          throw AddressOfParameter(e)
        mayLackValue += v
      case _ =>
    }
    if (enabled) {
      val addressed = decl.collect { case AddrOf(Local(Ref(v))) => v }.toSet
      decl.collect { case LocalDecl(v) => v }
        .filter(v => mayLackValue.contains(v) && !addressed.contains(v))
        .foreach { v =>
          hasValue(v) =
            new Variable[Post](TBool())(
              v.o.where(name = v.o.getPreferredNameOrElse().snake + "_set")
            )
        }
    }
  }
}
