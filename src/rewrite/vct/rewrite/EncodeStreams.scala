package vct.rewrite

import hre.util.ScopedStack
import vct.col.ast._
import vct.col.ast.lang.gpgpu.StreamViews
import vct.col.origin._
import vct.col.ref.Ref
import vct.col.rewrite.{Generation, Rewriter, RewriterBuilder}
import vct.col.util.AstBuildHelpers._
import vct.col.util.Substitute
import vct.result.VerificationError.UserError
import vct.rewrite.lang.LangCPPToCol

import scala.collection.mutable

/** Encodes work that is given to a GPU stream ([[StreamInvocation]]).
  *
  * A stream executes its work in order, but asynchronously from the host and
  * from other streams. The encoding gives every stream its own view of the
  * memory ([[StreamView]]): for a pointer `p` of the host, `\stream_view(s, p)`
  * is another pointer, whose permissions are those that stream `s` holds, and
  * whose values are the values when all work given to `s` until now is done.
  *
  *   - Giving work to a stream executes it on the view of the stream: the
  *     procedure is called (with the contract that it has for the host) on
  *     `\stream_view(s, p)` for every pointer argument `p`. So the work can use
  *     what earlier work of the stream left behind, without synchronisation.
  *   - Before that, the permissions that the work requires and the stream does
  *     not hold yet move from the host to the stream, together with the values.
  *     That is sound because everything the host did before happens before the
  *     work. The host cannot use the memory any more, nor give it to another
  *     stream.
  *   - What is in the view of a record of an event also moves to the stream
  *     when its work requires it, if the stream recorded that record or waits
  *     for it (see giveFromSources).
  *   - Permissions only go back to the host at a synchronisation
  *     ([[StreamSynchronize]], encoded by
  *     [[vct.col.rewrite.adt.ImportPointer]]), after which all work is done.
  *
  * What the moved permissions are does not matter for soundness (they move, and
  * are never duplicated), only for what can be verified: the required
  * permissions are taken from the contract, one at a time.
  *
  * The views have another `unique` than the pointers of the host, so they are
  * other fields in Silver: the host and the streams are kept apart for the
  * backend, and a view cannot end up in a pointer of the program.
  */
case object EncodeStreams extends RewriterBuilder {
  override def key: String = "encodeStreams"
  override def desc: String =
    "Encode work given to GPU streams, on a view of the memory per stream."

  case class StreamUnsupportedContract(
      call: Node[_],
      part: Node[_],
      reason: String,
  ) extends UserError {
    override def code: String = "streamUnsupportedContract"
    override def text: String =
      vct.result.Message.messagesInContext(
        call.o -> "This cannot be given to a stream, ...",
        part.o -> s"... because of this part of its contract: $reason",
      )
  }

  /** The host does not hold permission that the work requires. */
  private case class GiveToStream(call: ProcedureInvocation[_])
      extends Blame[ExhaleFailed] {
    override def blame(error: ExhaleFailed): Unit =
      call.blame.blame(PreconditionFailed(Nil, error.failure, call))
  }
  private case class GivesTooMuch(call: ProcedureInvocation[_])
      extends Blame[AssertFailed] {
    override def blame(error: AssertFailed): Unit =
      call.blame.blame(PreconditionFailed(Nil, error.failure, call))
  }
  private case class ReadForStream(call: ProcedureInvocation[_])
      extends Blame[PointerSubscriptError] {
    override def blame(error: PointerSubscriptError): Unit =
      error match {
        case PointerInsufficientPermission(node) =>
          call.blame.blame(PreconditionFailed(
            Nil,
            InsufficientPermissionToExhale(node.asInstanceOf[Expr[_]]),
            call,
          ))
        case other: PointerNull =>
          call.blame.blame(
            PreconditionFailed(Nil, NotWellDefined(other.node, other), call)
          )
        case other: PointerBounds =>
          call.blame.blame(
            PreconditionFailed(Nil, NotWellDefined(other.node, other), call)
          )
        case other => PanicBlame("Unexpected failure").blame(other)
      }
  }
}

case class EncodeStreams[Pre <: Generation]() extends Rewriter[Pre] {
  import EncodeStreams._

  /** The parameters that are views in the contract being copied. */
  private val viewParams: ScopedStack[Set[Variable[Pre]]] = ScopedStack()
  private val currentCall: ScopedStack[Node[Pre]] = ScopedStack()
  private val ownership: ScopedStack[StreamOwnership[Pre]] = ScopedStack()

  private val streamProcedures: mutable.Map[Procedure[Pre], Procedure[Post]] =
    mutable.Map()
  private val viewFunctions
      : mutable.Map[(Function[Pre], Set[Int]), Function[Post]] = mutable.Map()

  private def isPointer(t: Type[Pre]): Boolean =
    t match {
      case _: TPointer[Pre] | _: TNonNullPointer[Pre] => true
      case _ => false
    }

  private def isView(p: Expr[Pre]): Boolean =
    StreamViews.isView(p.t) ||
      (viewParams.nonEmpty &&
        (p match {
          case Local(Ref(v)) => viewParams.top.contains(v)
          case PointerAdd(inner, _) => isView(inner)
          case InlinePattern(inner, _, _) => isView(inner)
          case AddrOf(DerefPointer(inner)) => isView(inner)
          case AddrOf(PointerSubscript(inner, _)) => isView(inner)
          case _ => false
        }))

  /** The contract of `proc` for work on a stream: an abstract copy, whose
    * pointer parameters are views.
    */
  private def streamProcedure(proc: Procedure[Pre]): Procedure[Post] =
    streamProcedures.getOrElseUpdate(
      proc, {
        val views = proc.args.filter(v => isPointer(v.t)).toSet
        viewParams.having(views) {
          globalDeclarations.declare(variables.scope {
            proc.rewrite(
              body = None,
              blame = AbstractApplicable,
              // The contract of the procedure itself is checked
              contract = proc.contract.rewrite(blame =
                UnsafeDontCare.Satisfiability("copy for work of a stream")
              ),
            )
          })
        }
      },
    )

  private def viewFunction(f: Function[Pre], views: Set[Int]): Function[Post] =
    viewFunctions.getOrElseUpdate(
      (f, views),
      viewParams.having(views.map(f.args)) {
        globalDeclarations.declare(variables.scope { f.rewrite() })
      },
    )

  override def dispatch(decl: Declaration[Pre]): Unit =
    decl match {
      case v: Variable[Pre] if viewParams.topOption.exists(_.contains(v)) =>
        allScopes.anySucceed(
          v,
          new Variable[Post](StreamViews.viewType(dispatch(v.t)))(v.o),
        )
      case proc: Procedure[Pre]
          if viewParams.isEmpty && proc.body.exists(_.exists {
            case _: StreamInvocation[Pre] => true
          }) =>
        ownership.having(StreamOwnership(proc)) { super.dispatch(proc) }
      case other => super.dispatch(other)
    }

  private def unsupported(part: Node[Pre], reason: String): Nothing =
    throw StreamUnsupportedContract(currentCall.top, part, reason)

  private val onlyParams =
    "the contract of work for a stream can only use memory through its pointer parameters."

  /** In the contract of work for a stream, all memory must be memory of the
    * stream: otherwise the host would keep its permission to memory that is
    * still in use.
    */
  private def checkMemory(n: Node[Pre]): Unit =
    if (viewParams.nonEmpty) {
      def view(p: Expr[Pre]): Unit =
        if (!isView(p))
          unsupported(n, onlyParams)
      n match {
        case PointerSubscript(p, _) => view(p)
        case DerefPointer(p) => view(p)
        case PointerLocation(p) => view(p)
        case PermPointer(p, _, _) => view(p)
        case PermPointerIndex(p, _, _) => view(p)
        case _: InLinePatternLocation[Pre] =>
        case _: Location[Pre] => unsupported(n, onlyParams)
        case Deref(obj, _) if obj.t.asByValueClass.isDefined =>
          unsupported(
            n,
            "arrays of structs are not supported on streams yet; use an array for each field.",
          )
        case _: HeapDeref[Pre] => unsupported(n, onlyParams)
        case _: DerefHeapVariable[Pre] | _: ArraySubscript[Pre] =>
          unsupported(n, onlyParams)
        case _: PredicateApplyExpr[Pre] | _: FoldTarget[Pre] =>
          unsupported(n, "predicates are not supported here.")
        case _ =>
      }
    }

  override def dispatch(stat: Statement[Pre]): Statement[Post] =
    stat match {
      // Used by StreamOwnership
      case take: StreamTakeFrom[Pre] => Block[Post](Nil)(take.o)
      case other => other.rewriteDefault()
    }

  override def dispatch(loc: Location[Pre]): Location[Post] = {
    checkMemory(loc)
    loc.rewriteDefault()
  }

  override def dispatch(e: Expr[Pre]): Expr[Post] = {
    implicit val o: Origin = e.o
    checkMemory(e)
    e match {
      case work @ StreamInvocation(
            stream,
            sources,
            inv: ProcedureInvocation[Pre],
          ) =>
        inv.ref.decl.contract.signals.headOption.foreach { clause =>
          throw StreamUnsupportedContract(
            work,
            clause,
            "work of a stream cannot stop the program.",
          )
        }
        val said = ownership.topOption.map(_.annotations(work))
          .getOrElse(Map.empty)
        val fromHost = ownership.topOption.map(_.givenByHost(work))
          .getOrElse(Set.empty)
        currentCall.having(inv) { encode(stream, sources, inv, fromHost, said) }
      case inv: FunctionInvocation[Pre]
          if viewParams.nonEmpty && inv.args.exists(isView) =>
        val views =
          inv.args.zipWithIndex.collect { case (a, i) if isView(a) => i }.toSet
        inv.rewrite(ref = viewFunction(inv.ref.decl, views).ref)
      case inv: ProcedureInvocation[Pre]
          if viewParams.nonEmpty && inv.args.exists(isView) =>
        unsupported(inv, "a pure method with a pointer is not supported here.")
      case other => other.rewriteDefault()
    }
  }

  /** `Perm(loc, amount)` for all values of `bindings` that satisfy `guards`. */
  private case class Need(
      bindings: Seq[Variable[Post]],
      guards: Seq[Expr[Post]],
      loc: Location[Post],
      amount: Expr[Post],
      blame: Blame[ReceiverNotInjective],
  )

  /** The permissions in a precondition. */
  private def needs(
      call: ProcedureInvocation[Pre],
      e: Expr[Post],
  ): Seq[Need] = {
    implicit val o: Origin = e.o
    e match {
      case Star(l, r) => needs(call, l) ++ needs(call, r)
      case Starall(bs, _, body) =>
        val blame = e.asInstanceOf[Starall[Post]].blame
        needs(call, body)
          .map(n => n.copy(bindings = bs ++ n.bindings, blame = blame))
      case Implies(c, body) =>
        needs(call, body).map(n => n.copy(guards = c +: n.guards))
      case Scale(f, body) =>
        needs(call, body).map(n => n.copy(amount = f * n.amount))
      case Perm(_, ReadPerm()) =>
        throw StreamUnsupportedContract(
          call,
          e,
          "use a fraction, such as 1\\2, instead of read.",
        )
      case Perm(loc, amount) =>
        Seq(Need(Nil, Nil, loc, amount, PanicBlame("No quantifier.")))
      case other if other.t != TResource[Post]() => Nil
      case other =>
        throw StreamUnsupportedContract(
          call,
          other,
          "this kind of permission is not supported here.",
        )
    }
  }

  private def conjuncts(e: Expr[Post]): Seq[Expr[Post]] =
    e match {
      case And(l, r) => conjuncts(l) ++ conjuncts(r)
      case other => Seq(other)
    }

  /** An equality between parameters and constants, e.g. blockDim.x == 16. */
  private def isSize(e: Expr[Post]): Boolean =
    (e match {
      case Eq(_, _) => true
      case _ => false
    }) && e.collect { case sub: Expr[Post] => sub }.forall {
      case Local(_) | IntegerValue(_) | Eq(_, _) | Plus(_, _) | Minus(_, _) |
          Mult(_, _) | FloorDiv(_, _) | TruncDiv(_, _) =>
        true
      case inv: FunctionInvocation[Post] => inv.args.isEmpty
      case _ => false
    }

  /** With more than one dimension, the sizes are needed to see that the
    * locations of a quantified permission are different. The quantifiers for
    * the moves are not in the contract, so they get these sizes as conditions.
    * If a size is wrong then nothing moves, and the precondition of the work
    * fails.
    */
  private def withSizes(need: Need, sizes: Seq[Expr[Post]]): Need =
    if (need.bindings.size <= 2)
      need
    else {
      def locals(n: Node[Post]): Set[Variable[Post]] =
        n.collect { case Local(Ref(v)) => v }.toSet
      val used = (need.loc +: need.amount +: need.guards).flatMap(locals(_))
        .toSet
      val relevant = sizes.filter(s => locals(s).intersect(used).nonEmpty)
      // Constants are easier for the backend than variables, e.g. in products
      val values = Substitute[Post](relevant.collect {
        case Eq(l @ Local(_), value) if locals(value).isEmpty =>
          (l: Expr[Post]) -> value
      }.toMap)
      need.copy(
        guards = relevant ++ need.guards.map(values.dispatch),
        loc = values.dispatch(need.loc),
        amount = values.dispatch(need.amount),
      )
    }

  private def pointer(loc: Location[Post]): Expr[Post] =
    loc match {
      case InLinePatternLocation(inner, _) => pointer(inner)
      case PointerLocation(p) => p
    }

  /** The first time that a location of the precondition is used, it may be
    * outside of the memory: then the precondition of the work does not hold.
    */
  private def inCall: Blame[PointerSubscriptError] =
    currentCall.topOption match {
      case Some(call: ProcedureInvocation[Pre]) => ReadForStream(call)
      case _ => PanicBlame("The permission is there.")
    }

  /** The value at a location, as a trigger. */
  private def value(
      loc: Location[Post],
      blame: Blame[PointerSubscriptError] = inCall,
  )(implicit o: Origin): Expr[Post] =
    pointer(loc) match {
      case PointerAdd(p, i) => PointerSubscript[Post](p, i)(blame)
      case AddrOf(PointerSubscript(p, i)) => PointerSubscript[Post](p, i)(blame)
      case AddrOf(DerefPointer(p)) => DerefPointer[Post](p)(blame)
      case p => DerefPointer[Post](p)(blame)
    }

  private def location(
      loc: Location[Post]
  )(implicit o: Origin): Location[Post] =
    PointerLocation[Post](value(loc) match {
      case sub @ PointerSubscript(p, i) =>
        PointerAdd[Post](p, i)(PointerSubscriptToAddBlame(inCall))
      case DerefPointer(p) => p
    })(inCall)

  private def held(loc: Location[Post])(implicit o: Origin): Expr[Post] =
    CurPerm[Post](location(loc))

  /** Quantifies over the bindings of a need. The bindings are made anew, since
    * a need is used several times.
    */
  private def all(need: Need, resource: Boolean)(
      body: Expr[Post]
  )(implicit o: Origin): Expr[Post] = {
    val guarded =
      if (need.guards.isEmpty)
        body
      else
        Implies[Post](foldAnd(need.guards), body)
    if (need.bindings.isEmpty)
      guarded
    else if (resource)
      refresh(Starall[Post](need.bindings, Nil, guarded)(need.blame))
    else
      refresh(Forall[Post](need.bindings, Nil, guarded))
  }

  private def labelStatement(
      label: LabelDecl[Post]
  )(implicit o: Origin): Statement[Post] =
    Label[Post](
      label,
      Block(Nil),
      LoopInvariant(tt, None)(PanicBlame("There is no loop.")),
    )

  private def refresh(e: Expr[Post]): Expr[Post] =
    Substitute[Post](Map.empty[Expr[Post], Expr[Post]]).dispatch(e)

  /** The smallest value of a binding according to the guards (e.g. 32 when
    * these have 32 <= i), or 0 when that is not clear.
    */
  private def smallest(need: Need, binding: Variable[Post])(
      implicit o: Origin
  ): Expr[Post] = {
    def isBinding(e: Expr[Post]): Boolean =
      e match {
        case Local(Ref(v)) => v == binding
        case _ => false
      }
    def isConstant(e: Expr[Post]): Boolean =
      !e.exists { case Local(Ref(v)) => need.bindings.contains(v) }
    need.guards.flatMap(conjuncts).collectFirst {
      case LessEq(low, v) if isBinding(v) && isConstant(low) => low
      case GreaterEq(v, low) if isBinding(v) && isConstant(low) => low
    }.getOrElse(const[Post](0))
  }

  private def atFirst(
      need: Need
  )(e: Expr[Post])(implicit o: Origin): Expr[Post] =
    Substitute[Post](
      need.bindings.map(b => (b.get: Expr[Post]) -> smallest(need, b)).toMap
    ).dispatch(e)

  /** The body for the smallest values of the bindings (when these are in
    * range): the backend needs a witness to see that a quantified condition is
    * false.
    */
  private def witness(
      need: Need
  )(body: Expr[Post])(implicit o: Origin): Expr[Post] =
    atFirst(need)(
      if (need.guards.isEmpty)
        body
      else
        Implies[Post](foldAnd(need.guards), body)
    )

  /** Some of the moves inhale before they exhale, so more than write must be
    * excluded first (for constants, the contract would not be satisfiable).
    */
  private def checkAtMostWrite(view: Need, call: ProcedureInvocation[Post])(
      implicit o: Origin
  ): Seq[Statement[Post]] =
    if (view.amount.exists { case Local(_) => true })
      Seq(
        Assert[Post](
          all(view, resource = false)(view.amount <= WritePerm[Post]())
        )(GivesTooMuch(call))
      )
    else
      Nil

  /** The parameter that a location is an offset from. */
  private def baseParam(loc: Location[Post]): Option[Variable[Post]] = {
    def base(p: Expr[Post]): Option[Variable[Post]] =
      p match {
        case Local(Ref(v)) => Some(v)
        case PointerAdd(inner, _) => base(inner)
        case AddrOf(PointerSubscript(inner, _)) => base(inner)
        case AddrOf(DerefPointer(inner)) => base(inner)
        case InlinePattern(inner, _, _) => base(inner)
        case _ => None
      }
    base(pointer(loc))
  }

  /** Moves all of a need from the host (or from an event) to the stream,
    * without a comparison with what the stream has. When the stream does have a
    * part of it already, the host gives more than is needed, or fails to give
    * it. The host loses its permission first, so this is always sound.
    */
  private def giveAll(
      host: Need,
      view: Need,
      call: ProcedureInvocation[Post],
  ): Statement[Post] = {
    implicit val o: Origin = LangCPPToCol.cudaRuntimeBranch(call.o)
    def perm(n: Need): Expr[Post] =
      all(n, resource = true)(Perm[Post](
        InLinePatternLocation(
          location(n.loc),
          InlinePattern[Post](value(n.loc)),
        ),
        n.amount,
      ))
    val before = new LabelDecl[Post]()(o.where(name = "before_give"))
    Block(
      checkAtMostWrite(view, call) ++ Seq(
        labelStatement(before),
        Exhale(perm(host))(GiveToStream(call)),
        Inhale(perm(view)),
        Inhale(all(view, resource = false)(
          InlinePattern[Post](value(view.loc)) ===
            Old[Post](value(host.loc, ReadForStream(call)), Some(before.ref))(
              PanicBlame("The label is reached.")
            )
        )),
      )
    )
  }

  /** Moves the part of a need that the stream does not have from the host to
    * the stream. `host` and `view` are the same need, for the pointers of the
    * host and for the views of the stream.
    */
  private def give(
      host: Need,
      view: Need,
      sources: Seq[Need],
      call: ProcedureInvocation[Post],
  ): Statement[Post] = {
    // Not user code, so not checked by DetectDeadCode
    implicit val o: Origin = LangCPPToCol.cudaRuntimeBranch(call.o)
    val blame = GiveToStream(call)
    val panic = PanicBlame("This follows from the condition of the branch.")
    val viewValue = InlinePattern[Post](value(view.loc))
    def hostValue(from: Need) = value(from.loc, ReadForStream(call))
    def triggeredLoc(loc: Location[Post]): Location[Post] =
      InLinePatternLocation(location(loc), InlinePattern[Post](value(loc)))
    def cond(n: Need)(c: Expr[Post] => Expr[Post]): Expr[Post] =
      all(n, resource = false)(c(CurPerm(triggeredLoc(n.loc))))
    def check(n: Need)(c: Expr[Post] => Expr[Post]): Statement[Post] =
      Assert(witness(n)(c(held(n.loc))))(panic)
    def holds(p: Expr[Post]): Expr[Post] = GreaterEq[Post](p, view.amount)
    def none(p: Expr[Post]): Expr[Post] = p === NoPerm[Post]()
    def triggered(n: Need, amount: Expr[Post]): Expr[Post] =
      Perm[Post](triggeredLoc(n.loc), amount)
    // The stream has nothing yet: all of it moves
    def whole(from: Need) =
      Block[Post](Seq(
        Inhale(all(view, resource = true)(triggered(view, view.amount))),
        Inhale(all(view, resource = false)(viewValue === hostValue(from))),
        Exhale(all(from, resource = true)(triggered(from, from.amount)))(blame),
      ))
    // The stream has the same part everywhere, e.g. it reads what it now
    // writes: the rest moves
    val have = new Variable[Post](TRational())(o.where(name = "have"))
    val setHave = assignLocal[Post](
      have.get,
      Select[Post](
        atFirst(view)(foldAnd(view.guards)),
        atFirst(view)(held(view.loc)),
        NoPerm[Post](),
      ),
    )
    val rest = new Variable[Post](TRational())(o.where(name = "rest"))
    // (nothing moves when `rest` is none; that is not another branch, since the
    // backend may not see which of the branches is possible)
    val uniform = Block[Post](Seq(
      assignLocal(
        rest.get,
        Select[Post](
          holds(have.get),
          NoPerm[Post](),
          Minus[Post](view.amount, have.get),
        ),
      ),
      Inhale(all(view, resource = true)(triggered(view, rest.get))),
      Inhale(all(view, resource = false)(Implies[Post](
        Greater[Post](rest.get, NoPerm[Post]()),
        viewValue === hostValue(host),
      ))),
      Exhale(all(host, resource = true)(triggered(host, rest.get)))(blame),
    ))
    // The stream has different parts: the rest moves
    val before = new LabelDecl[Post]()(o.where(name = "before_give"))
    val lack =
      Old[Post](
        Select[Post](
          holds(held(view.loc)),
          NoPerm[Post](),
          Minus[Post](view.amount, held(view.loc)),
        ),
        Some(before.ref),
      )(PanicBlame("The label is reached."))
    val part = Block[Post](Seq(
      labelStatement(before),
      Exhale(all(host, resource = true)(triggered(host, lack)))(blame),
      Inhale(all(view, resource = true)(triggered(view, lack))),
      Inhale(all(view, resource = false)(Implies[Post](
        Greater[Post](lack, NoPerm[Post]()),
        viewValue === Old[Post](hostValue(host), Some(before.ref))(PanicBlame(
          "The label is reached."
        )),
      ))),
    ))
    val atMostWrite = checkAtMostWrite(view, call)
    if (sources.nonEmpty)
      return Block(atMostWrite :+ giveFromSources(host, view, sources, call))
    val bindings = view.bindings.toSet
    val oneAmount =
      !view.amount.exists { case Local(Ref(v)) => bindings.contains(v) }
    if (oneAmount)
      return Scope(
        Seq(have, rest),
        Block(
          atMostWrite ++ Seq(
            setHave,
            Branch[Post](Seq[(Expr[Post], Statement[Post])](
              (cond(view)(_ === have.get), uniform),
              (tt, part),
            )),
          )
        ),
      )
    val branches = Branch[Post](Seq[(Expr[Post], Statement[Post])](
      (cond(view)(holds), check(view)(holds)),
      (cond(view)(none), Block(Seq(check(view)(none), whole(host)))),
      (tt, part),
    ))
    Scope(Seq(have), Block(atMostWrite ++ Seq(setHave, branches)))
  }

  /** As give, when what the stream does not have may also be in the views of
    * records of events (`sources`): those that the stream recorded, or that it
    * waits for. Each of them gives what the stream still lacks, as far as it
    * has it, and the host gives the rest.
    */
  private def giveFromSources(
      host: Need,
      view: Need,
      sources: Seq[Need],
      call: ProcedureInvocation[Post],
  ): Statement[Post] = {
    implicit val o: Origin = LangCPPToCol.cudaRuntimeBranch(call.o)
    val blame = GiveToStream(call)
    val panic = PanicBlame("What moves is not more than there is.")
    val none = NoPerm[Post]()
    def min(a: Expr[Post], b: Expr[Post]): Expr[Post] =
      Select[Post](a <= b, a, b)
    def loc(n: Need): Location[Post] =
      InLinePatternLocation(location(n.loc), InlinePattern[Post](value(n.loc)))
    def viewValue = InlinePattern[Post](value(view.loc))
    def hostValue = value(host.loc, ReadForStream(call))
    def first(n: Need): Expr[Post] =
      Select[Post](atFirst(n)(foldAnd(n.guards)), atFirst(n)(held(n.loc)), none)
    def rational(name: String) =
      new Variable[Post](TRational())(o.where(name = name))

    // The same amount for all values of the bindings
    val have = rational("have")
    val available = sources.map(_ => rational("available"))
    val take = rational("take")
    def moveSame(
        from: Need,
        fromValue: => Expr[Post],
        amount: Expr[Post],
        b: Blame[ExhaleFailed],
    ): Seq[Statement[Post]] =
      Seq(
        Inhale(all(view, resource = true)(Perm[Post](loc(view), amount))),
        Inhale(all(view, resource = false)(viewValue === fromValue)),
        Exhale(all(from, resource = true)(Perm[Post](loc(from), amount)))(b),
      )
    val same = Block[Post](
      sources.zip(available).map { case (from, a) =>
        Branch[Post](Seq((
          (a.get > none) && (have.get < view.amount),
          Block(
            Seq[Statement[Post]](assignLocal(
              take.get,
              min(Minus[Post](view.amount, have.get), a.get),
            )) ++ moveSame(from, value(from.loc), take.get, panic) :+
              assignLocal(have.get, Plus[Post](have.get, take.get))
          ),
        )))
      } :+ Branch[Post](Seq((
        have.get < view.amount,
        Block(
          moveSame(host, hostValue, Minus[Post](view.amount, have.get), blame)
        ),
      )))
    )

    // Another amount for each value of the bindings
    val each = Block[Post](
      (sources.map(from => (from, true)) :+ ((host, false)))
        .flatMap { case (from, isSource) =>
          val label = new LabelDecl[Post]()(o.where(name = "before_give"))
          def old(e: Expr[Post]): Expr[Post] =
            Old[Post](e, Some(label.ref))(PanicBlame("The label is reached."))
          def lack: Expr[Post] =
            Select[Post](
              GreaterEq[Post](held(view.loc), view.amount),
              none,
              Minus[Post](view.amount, held(view.loc)),
            )
          def amount: Expr[Post] =
            old(
              if (isSource)
                min(lack, held(from.loc))
              else
                lack
            )
          Seq[Statement[Post]](
            labelStatement(label),
            Exhale(all(from, resource = true)(Perm[Post](loc(from), amount)))(
              if (isSource)
                panic
              else
                blame
            ),
            Inhale(all(view, resource = true)(Perm[Post](loc(view), amount))),
            Inhale(all(view, resource = false)(
              Greater[Post](amount, none) ==>
                (viewValue === old(
                  if (isSource)
                    value(from.loc)
                  else
                    hostValue
                ))
            )),
          )
        }
    )

    val bindings = view.bindings.toSet
    val oneAmount =
      !view.amount.exists { case Local(Ref(v)) => bindings.contains(v) }
    if (oneAmount) {
      val init =
        assignLocal[Post](have.get, first(view)) +: sources.zip(available).map {
          case (n, a) => assignLocal[Post](a.get, first(n))
        }
      val isSame = foldAnd[Post](((view, have) +: sources.zip(available)).map {
        case (n, v) => all(n, resource = false)(CurPerm[Post](loc(n)) === v.get)
      })
      Scope(
        (have +: available) :+ take,
        Block(init :+ Branch[Post](Seq((isSame, same), (tt[Post], each)))),
      )
    } else
      each
  }

  private def dependsOnMemory(need: Need): Boolean = {
    def reads(n: Node[Post]): Boolean =
      n.exists {
        case _: PointerSubscript[Post] | _: DerefPointer[Post] |
            _: HeapDeref[Post] | _: Applicable[Post] | _: Invocation[Post] =>
          true
        case _ => false
      }
    def index(p: Expr[Post]): Boolean =
      p match {
        case PointerAdd(inner, i) => reads(i) || index(inner)
        case AddrOf(PointerSubscript(inner, i)) => reads(i) || index(inner)
        case AddrOf(DerefPointer(inner)) => index(inner)
        case other => reads(other)
      }
    index(pointer(need.loc)) || need.guards.exists(reads) || reads(need.amount)
  }

  /** Work that has less than write permission to a location leaves its value as
    * it was. The host usually knows that because it keeps some permission, but
    * a stream may give all it has. `before` is a label just before the work.
    */
  private def unchanged(view: Need, before: LabelDecl[Post])(
      origin: Origin
  ): Statement[Post] = {
    implicit val o: Origin = LangCPPToCol.cudaRuntimeBranch(origin)
    def old(e: Expr[Post]): Expr[Post] =
      Old[Post](e, Some(before.ref))(PanicBlame("The label is reached."))
    // The value is readable: the need is not empty, as it was required
    Inhale(all(view, resource = false)(Implies[Post](
      old(held(view.loc)) < WritePerm[Post]() &&
        held(view.loc) > NoPerm[Post](),
      InlinePattern[Post](value(view.loc)) === old(value(view.loc)),
    )))
  }

  private def encode(
      stream: Expr[Pre],
      sources: Seq[Expr[Pre]],
      inv: ProcedureInvocation[Pre],
      // The parameters for which all permission comes from the host
      fromHost: Set[Variable[Pre]],
      // What the program says about that
      said: Map[Variable[Pre], StreamTakeFrom[Pre]],
  )(implicit o: Origin): Expr[Post] = {
    val proc = inv.ref.decl
    if (inv.outArgs.nonEmpty || inv.typeArgs.nonEmpty)
      unsupported(inv, "it has out or type parameters.")
    val copy = streamProcedure(proc)

    val s = new Variable[Post](TInt())(o.where(name = "stream"))
    val args = proc.args.map(a => new Variable[Post](dispatch(a.t))(a.o))
    val givens = inv.givenMap.map { case (Ref(v), _) =>
      new Variable[Post](dispatch(v.t))(v.o)
    }
    def view(v: Variable[Post]): Expr[Post] =
      StreamView[Post](s.get, v.get)(PointerNullInCall(inv))
    val callArgs = proc.args.zip(args).map {
      case (param, v) if isPointer(param.t) => view(v)
      case (_, v) => v.get
    }
    val givenCopy =
      copy.contract.givenArgs.zip(proc.contract.givenArgs).map {
        case (post, pre) => pre -> post
      }.toMap
    val yieldsCopy =
      copy.contract.yieldsArgs.zip(proc.contract.yieldsArgs).map {
        case (post, pre) => pre -> post
      }.toMap
    val call =
      ProcedureInvocation[Post](
        copy.ref,
        callArgs,
        Nil,
        Nil,
        inv.givenMap.zip(givens).map { case ((Ref(v), _), g) =>
          (givenCopy(v).ref, g.get)
        },
        inv.yields.map { case (e, Ref(v)) => (dispatch(e), yieldsCopy(v).ref) },
      )(inv.blame)

    val givenSubs: Seq[(Expr[Post], Expr[Post])] = inv.givenMap.zip(givens)
      .map { case ((Ref(v), _), g) => (givenCopy(v).get, g.get) }
    val toView = Substitute[Post](
      copy.args.map(_.get: Expr[Post]).zip(callArgs).toMap ++ givenSubs
    )
    val toHost = Substitute[Post](
      copy.args.map(_.get: Expr[Post]).zip(args.map(_.get: Expr[Post])).toMap ++
        givenSubs
    )
    val requires =
      unfoldStar(copy.contract.contextEverywhere) ++
        unfoldPredicate(copy.contract.requires).flatMap(unfoldStar)
    val sourceVars = sources
      .map(_ => new Variable[Post](TInt())(o.where(name = "source")))
    val toSources = sourceVars.map { source =>
      Substitute[Post](
        copy.args.map(_.get: Expr[Post]).zip(proc.args.zip(args).map {
          case (param, v) if isPointer(param.t) =>
            StreamView[Post](source.get, v.get)(PointerNullInCall(inv))
          case (_, v) => v.get
        }).toMap ++ givenSubs
      )
    }
    // The need for the pointers of `sub`. Memory that is only read to say
    // which locations are needed (as b in a[b[i]]) is always that of the
    // stream: it has the values that the work will see.
    def substitute(need: Need, sub: Substitute[Post]): Need = {
      def base(p: Expr[Post]): Expr[Post] =
        p match {
          case add @ PointerAdd(inner, i) =>
            PointerAdd[Post](base(inner), toView.dispatch(i))(add.blame)
          case AddrOf(at @ PointerSubscript(inner, i)) =>
            PointerAdd[Post](base(inner), toView.dispatch(i))(
              PointerSubscriptToAddBlame(inCall)
            )
          case AddrOf(DerefPointer(inner)) => base(inner)
          case other => sub.dispatch(other)
        }
      need.copy(
        guards = need.guards.map(toView.dispatch),
        loc = PointerLocation[Post](base(pointer(need.loc)))(inCall),
        amount = toView.dispatch(need.amount),
      )
    }
    val sizes = requires.flatMap(conjuncts).filter(isSize)
    val allNeeds = requires.filter(_.t == TResource[Post]())
      .flatMap(needs(inv, _)).map(withSizes(_, sizes))
    val params = copy.args.zip(proc.args).toMap
    val gives = allNeeds.map { n =>
      val host = substitute(n, toHost)
      val view = substitute(n, toView)
      val from = toSources.map(substitute(n, _))
      val param = baseParam(n.loc).flatMap(params.get)
      param.flatMap(said.get) match {
        case Some(StreamTakeFrom(_, StreamFromHost())) =>
          giveAll(host, view, call)
        case Some(StreamTakeFrom(_, StreamFromStream())) => Block[Post](Nil)
        case Some(a @ StreamTakeFrom(_, StreamFromEvent())) =>
          from match {
            case Seq() => throw StreamOwnership.StreamWithoutEvent(a)
            case Seq(event) => giveAll(event, view, call)
            // It is not known which of the events
            case _ => give(host, view, from, call)
          }
        case None if param.exists(fromHost.contains) =>
          giveAll(host, view, call)
        case None => give(host, view, from, call)
      }
    }
    // Without needs whose location depends on memory: the work may change that
    val reads = allNeeds
      .filter(n => n.amount != WritePerm[Post]() && !dependsOnMemory(n))
      .map(substitute(_, toView))
    val before = new LabelDecl[Post]()(o.where(name = "before_work"))
    val label =
      if (reads.isEmpty)
        Nil
      else
        Seq(labelStatement(before))

    ScopedExpr(
      ((s +: sourceVars) ++ args) ++ givens,
      With(
        Block(
          (assignLocal(s.get, dispatch(stream)) +: sourceVars.zip(sources)
            .map { case (v, e) => assignLocal(v.get, dispatch(e)) }) ++
            (args.zip(inv.args).map { case (v, e) =>
              assignLocal(v.get, dispatch(e))
            }) ++ givens.zip(inv.givenMap).map { case (v, (_, e)) =>
              assignLocal(v.get, dispatch(e))
            } ++ gives ++ label
        ),
        if (reads.isEmpty)
          call
        else
          Then(call, Block(reads.map(unchanged(_, before)(o)))),
      ),
    )
  }

  private case class PointerNullInCall(call: ProcedureInvocation[Pre])
      extends Blame[PointerNull] {
    override def blame(error: PointerNull): Unit =
      call.blame
        .blame(PreconditionFailed(Nil, NotWellDefined(error.node, error), call))
  }
}
