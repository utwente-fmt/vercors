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
}

case class EncodeStreams[Pre <: Generation]() extends Rewriter[Pre] {
  import EncodeStreams._

  /** The parameters that are views in the contract being copied. */
  private val viewParams: ScopedStack[Set[Variable[Pre]]] = ScopedStack()
  private val currentCall: ScopedStack[Node[Pre]] = ScopedStack()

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
            proc.rewrite(body = None, blame = AbstractApplicable)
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
        case _: HeapDeref[Pre] => unsupported(n, onlyParams)
        case _: DerefHeapVariable[Pre] | _: ArraySubscript[Pre] =>
          unsupported(n, onlyParams)
        case _: PredicateApplyExpr[Pre] | _: FoldTarget[Pre] =>
          unsupported(n, "predicates are not supported here.")
        case _ =>
      }
    }

  override def dispatch(loc: Location[Pre]): Location[Post] = {
    checkMemory(loc)
    loc.rewriteDefault()
  }

  override def dispatch(e: Expr[Pre]): Expr[Post] = {
    implicit val o: Origin = e.o
    checkMemory(e)
    e match {
      case StreamInvocation(stream, inv: ProcedureInvocation[Pre]) =>
        currentCall.having(inv) { encode(stream, inv) }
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

  private def pointer(loc: Location[Post]): Expr[Post] =
    loc match {
      case InLinePatternLocation(inner, _) => pointer(inner)
      case PointerLocation(p) => p
    }

  /** The value at a location, as a trigger. */
  private def value(loc: Location[Post])(implicit o: Origin): Expr[Post] = {
    val panic = PanicBlame("The permission is there.")
    pointer(loc) match {
      case PointerAdd(p, i) => PointerSubscript[Post](p, i)(panic)
      case AddrOf(sub: PointerSubscript[Post]) => sub
      case AddrOf(deref: DerefPointer[Post]) => deref
      case p => DerefPointer[Post](p)(panic)
    }
  }

  private def location(
      loc: Location[Post]
  )(implicit o: Origin): Location[Post] =
    PointerLocation[Post](value(loc) match {
      case sub @ PointerSubscript(p, i) =>
        PointerAdd[Post](p, i)(PanicBlame("The permission is there."))
      case DerefPointer(p) => p
    })(PanicBlame("The permission is there."))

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

  private def refresh(e: Expr[Post]): Expr[Post] =
    Substitute[Post](Map.empty[Expr[Post], Expr[Post]]).dispatch(e)

  /** The body for one value of the bindings, 0 (when that is in range): the
    * backend needs a witness to see that a quantified condition is false.
    */
  private def witness(
      need: Need
  )(body: Expr[Post])(implicit o: Origin): Expr[Post] =
    Substitute[Post](
      need.bindings
        .map(b => (b.get: Expr[Post]) -> (const[Post](0): Expr[Post])).toMap
    ).dispatch(
      if (need.guards.isEmpty)
        body
      else
        Implies[Post](foldAnd(need.guards), body)
    )

  /** Moves the part of a need that the stream does not have from the host to
    * the stream. `host` and `view` are the same need, for the pointers of the
    * host and for the views of the stream.
    */
  private def give(
      host: Need,
      view: Need,
      call: ProcedureInvocation[Post],
  ): Statement[Post] = {
    // Not user code, so not checked by DetectDeadCode
    implicit val o: Origin = LangCPPToCol.cudaRuntimeBranch(call.o)
    val blame = GiveToStream(call)
    val panic = PanicBlame("This follows from the condition of the branch.")
    val viewValue = InlinePattern[Post](value(view.loc))
    val hostValue = value(host.loc)
    def triggeredLoc(loc: Location[Post]): Location[Post] =
      InLinePatternLocation(location(loc), InlinePattern[Post](value(loc)))
    def cond(c: Expr[Post] => Expr[Post]): Expr[Post] =
      all(view, resource = false)(c(CurPerm(triggeredLoc(view.loc))))
    def holds(p: Expr[Post]): Expr[Post] = GreaterEq[Post](p, view.amount)
    def none(p: Expr[Post]): Expr[Post] = p === NoPerm[Post]()
    def triggered(n: Need, amount: Expr[Post]): Expr[Post] =
      Perm[Post](triggeredLoc(n.loc), amount)
    // The stream has nothing yet: all of it moves
    val whole = Block[Post](Seq(
      Assert(witness(view)(none(held(view.loc))))(panic),
      Inhale(all(view, resource = true)(triggered(view, view.amount))),
      Inhale(all(view, resource = false)(viewValue === hostValue)),
      Exhale(all(host, resource = true)(triggered(host, host.amount)))(blame),
    ))
    // The stream has a part: the rest moves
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
      Label[Post](
        before,
        Block(Nil),
        vct.col.ast.LoopInvariant(tt, None)(PanicBlame("No loop.")),
      ),
      Exhale(all(host, resource = true)(triggered(host, lack)))(blame),
      Inhale(all(view, resource = true)(triggered(view, lack))),
      Inhale(all(view, resource = false)(Implies[Post](
        Greater[Post](lack, NoPerm[Post]()),
        viewValue === Old[Post](hostValue, Some(before.ref))(PanicBlame(
          "The label is reached."
        )),
      ))),
    ))
    Branch[Post](Seq[(Expr[Post], Statement[Post])](
      (cond(holds), Assert(witness(view)(holds(held(view.loc))))(panic)),
      (cond(none), whole),
      (tt, part),
    ))
  }

  private def encode(stream: Expr[Pre], inv: ProcedureInvocation[Pre])(
      implicit o: Origin
  ): Expr[Post] = {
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
    def substitute(need: Need, sub: Substitute[Post]): Need =
      need.copy(
        guards = need.guards.map(sub.dispatch),
        loc = sub.dispatch(need.loc),
        amount = sub.dispatch(need.amount),
      )
    val gives = requires.filter(_.t == TResource[Post]()).flatMap(needs(inv, _))
      .map(n => give(substitute(n, toHost), substitute(n, toView), call))

    ScopedExpr(
      (s +: args) ++ givens,
      With(
        Block((assignLocal(s.get, dispatch(stream)) +: args.zip(inv.args).map {
          case (v, e) => assignLocal(v.get, dispatch(e))
        }) ++ givens.zip(inv.givenMap).map { case (v, (_, e)) =>
          assignLocal(v.get, dispatch(e))
        } ++ gives),
        call,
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
