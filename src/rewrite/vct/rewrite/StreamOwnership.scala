package vct.rewrite

import vct.col.ast._
import vct.col.ast.lang.gpgpu.StreamViews
import vct.col.ref.Ref
import vct.col.util.AstBuildHelpers._
import vct.result.VerificationError.UserError

import java.util

case object StreamOwnership {
  case class StreamAnnotationUnused(a: StreamTakeFrom[_]) extends UserError {
    override def code: String = "streamAnnotationUnused"
    override def text: String =
      a.o.messageInContext(
        "The next work for a stream must have this pointer as an argument. (This annotation is not supported in a function with goto or switch.)"
      )
  }
  case class StreamWithoutEvent(a: StreamTakeFrom[_]) extends UserError {
    override def code: String = "streamWithoutEvent"
    override def text: String =
      a.o.messageInContext(
        "The next work for a stream cannot get permissions from an event: the stream has not recorded an event, and does not wait for one."
      )
  }
}

/** Finds out for which work that is given to a stream the permissions must come
  * from the host: when neither the stream, nor the records of events that it
  * may take from, hold memory of that type. [[EncodeStreams]] can then move the
  * permissions without first comparing what the stream already holds, which is
  * the expensive part for the backend.
  *
  * This only matters for what can be verified, and not for soundness: the host
  * cannot give what it does not have. So the analysis may assume what holds in
  * any reasonable program:
  *
  *   - memory is identified by the type of the pointer, including its `unique`
  *     number: pointers of another type point to other memory;
  *   - different variables are different streams, unless one of them is
  *     assigned.
  *
  * Apart from that, it is conservative: "may hold" is the answer when a
  * synchronisation may fail, and when a contract or invariant mentions views.
  */
case class StreamOwnership[G](proc: Procedure[G]) {
  import StreamOwnership._

  private type Memory = (Type[G], Option[BigInt])

  private sealed trait Place
  private case object DefaultStream extends Place
  private case class LocalStream(v: Variable[G]) extends Place

  /** All records of events together */
  private case object Records extends Place

  /** A stream that is not known */
  private case object Unknown extends Place

  /** What each place may hold. `all` means that nothing is known. */
  private case class Held(all: Boolean, held: Set[(Place, Memory)]) {
    def ++(other: Held): Held = Held(all || other.all, held ++ other.held)
  }

  /** The state after a statement, or None when it does not complete.
    * `succeeded` has the state for when a variable, the status of a call, is 0.
    */
  private case class State(now: Held, succeeded: Map[Variable[G], Held]) {
    def map(f: Held => Held): State =
      State(f(now), succeeded.map { case (v, h) => v -> f(h) })
    def after(v: Variable[G]): State =
      succeeded.get(v).map(h => State(h, Map.empty)).getOrElse(this)
    def ++(other: State): State =
      State(
        now ++ other.now,
        succeeded.keySet.intersect(other.succeeded.keySet)
          .map(v => v -> (succeeded(v) ++ other.succeeded(v))).toMap,
      )
  }
  private type Flow = Option[State]

  private def join(flows: Seq[Flow]): Flow = flows.flatten.reduceOption(_ ++ _)

  private val nothing = Held(all = false, Set.empty)
  private val anything = Held(all = true, Set.empty)

  /** The annotations about the next work, and per invocation (by identity) the
    * places that they say.
    */
  private var annotations: Seq[StreamTakeFrom[G]] = Nil
  private val annotated: util.IdentityHashMap[StreamInvocation[G], Map[Variable[
    G
  ], StreamTakeFrom[G]]] = new util.IdentityHashMap()

  /** Per invocation (by identity) the parameters that the host must give. */
  private val fromHost
      : util.IdentityHashMap[StreamInvocation[G], Set[Variable[G]]] =
    new util.IdentityHashMap()

  /** What was held anywhere in the statements that are being visited: that is
    * what may be held after a break, or in a catch or finally.
    */
  private var seen: Held = nothing

  private def mentionsViews(n: Node[G]): Boolean =
    n.exists {
      case _: StreamView[G] => true
      // (Also in Perm(p(..), write), which p(..) is at this point)
      case _: ApplyAnyPredicate[G] | _: FoldTarget[G] => true
    }

  private lazy val assigned: Set[Variable[G]] =
    proc.body.toSeq.flatMap(_.collect {
      case Assign(Local(Ref(v)), _) => v
      case AssignInitial(Local(Ref(v)), _) => v
      case PreAssignExpression(Local(Ref(v)), _) => v
      case PostAssignExpression(Local(Ref(v)), _) => v
    }).toSet

  private lazy val streamsSucceed: Boolean = proc.contract.exists {
    case inv: AnyFunctionInvocation[G] =>
      inv.ref.decl.o.getPreferredNameOrElse().snake ==
        "cuda_assume_streams_succeed"
  }

  private def place(stream: Expr[G]): Place =
    stream match {
      case IntegerValue(v) if v == 0 => DefaultStream
      case CIntegerValue(v, _) if v == 0 => DefaultStream
      case Local(Ref(v)) if !assigned.contains(v) => LocalStream(v)
      // The stream, if the host may use it
      case Select(_, s, IntegerValue(v)) if v < 0 => place(s)
      case Select(_, s, UMinus(_)) => place(s)
      case Cast(inner, _) => place(inner)
      case _: PointerSubscript[G] | _: DerefPointer[G] => Records
      case _ => Unknown
    }

  private def memory(t: Type[G]): Option[Memory] =
    t match {
      case TPointer(TUnique(e, id), None) => Some((e, Some(id)))
      case TNonNullPointer(TUnique(e, id), None) => Some((e, Some(id)))
      case TPointer(e, u) => Some((e, u))
      case TNonNullPointer(e, u) => Some((e, u))
      case _ => None
    }

  private def mayHold(h: Held, p: Place, m: Memory): Boolean =
    h.all || h.held.exists { case (q, n) =>
      n == m && (p == q || p == Unknown || q == Unknown)
    }

  private def update(flow: Flow)(f: Held => Held): Flow =
    flow.map { s =>
      val res = s.map(f)
      seen = seen ++ res.now
      res
    }

  private def visit(e: StreamInvocation[G], flow: Flow): Flow = {
    val before = visitAll(e.stream +: e.sources :+ e.inv, flow)
    // (an element of an array of streams)
    val to =
      place(e.stream) match {
        case Records => Unknown
        case other => other
      }
    e.inv match {
      case inv: ProcedureInvocation[G] =>
        val params = inv.ref.decl.args
          .flatMap(v => memory(v.t).map(m => (v, m)))
        val places = annotations.map { a =>
          val about = inv.ref.decl.args.zip(inv.args).collect {
            case (param, arg)
                if memory(param.t).isDefined && base(arg) == base(a.pointer) =>
              param
          }
          if (about.isEmpty)
            throw StreamAnnotationUnused(a)
          about.map(_ -> a).toMap
        }
        annotations = Nil
        annotated.put(
          e,
          places.foldLeft(Map.empty[Variable[G], StreamTakeFrom[G]])(_ ++ _),
        )
        before.foreach { s =>
          val free =
            params.collect {
              case (v, m)
                  if !mayHold(s.now, to, m) &&
                    !e.sources.exists(r => mayHold(s.now, source(r), m)) =>
                v
            }.toSet
          // (It is visited more than once in a finally)
          fromHost.put(e, Option(fromHost.get(e)).getOrElse(free) & free)
        }
        update(before)(h =>
          h.copy(held = h.held ++ params.map(p => (to, p._2)))
        )
      case _ => before.map(_ => State(anything, Map.empty))
    }
  }

  /** Where work may take from: a record, or a stream that the default stream
    * waits for.
    */
  private def source(e: Expr[G]): Place =
    place(e) match {
      case s: LocalStream => s
      case _ => Records
    }

  private def isRecord(e: Expr[G]): Boolean =
    place(e) match {
      case Records | Unknown => true
      case _ => false
    }

  /** The pointer that this is an offset from. */
  private def base(p: Expr[G]): Expr[G] =
    p match {
      case PointerAdd(inner, _) => base(inner)
      case AddrOf(PointerSubscript(inner, _)) => base(inner)
      case AddrOf(DerefPointer(inner)) => base(inner)
      case Cast(inner, _) => base(inner)
      case other => other
    }

  private def synchronize(s: StreamSynchronize[G], flow: Flow): Flow = {
    val from = place(s.stream)
    if (from == Unknown || from == Records)
      flow
    else {
      val moved = s.pointers.flatMap(p => memory(p.t)).toSet
      update(flow)(h =>
        h.copy(held = h.held.filterNot { case (p, m) =>
          p == from && (s.more || moved.contains(m))
        })
      )
    }
  }

  private def transfer(t: StreamTransfer[G], flow: Flow): Flow = {
    def at(e: Expr[G]): Place =
      if (isRecord(e))
        Records
      else
        place(e)
    val (from, to) = (at(t.from), at(t.to))
    val moved = t.pointers.flatMap(p => memory(p.t)).toSet
    update(flow)(h => {
      val moves = h.held.filter { case (p, m) =>
        p == from && (t.more || moved.contains(m))
      }
      // Another record may still hold it
      val left =
        if (from == Records)
          h.held
        else
          h.held -- moves
      h.copy(held = left ++ moves.map(m => (to, m._2)))
    })
  }

  /** The variable that has the value of e. */
  private def variable(e: Expr[G]): Option[Variable[G]] =
    e match {
      case Local(Ref(v)) => Some(v)
      case With(_, value) => variable(value)
      case Cast(inner, _) => variable(inner)
      case _ => None
    }

  private def isZero(e: Expr[G]): Boolean =
    e match {
      case IntegerValue(v) => v == 0
      case CIntegerValue(v, _) => v == 0
      case Cast(inner, _) => isZero(inner)
      case _ => false
    }

  /** The variable that is 0 when the condition is `truth`. */
  private def zeroWhen(cond: Expr[G], truth: Boolean): Option[Variable[G]] =
    cond match {
      case Eq(e, zero) if truth && isZero(zero) => variable(e)
      case Neq(e, zero) if !truth && isZero(zero) => variable(e)
      case Not(inner) => zeroWhen(inner, !truth)
      case _ => None
    }

  private def assume(cond: Expr[G], truth: Boolean, flow: Flow): Flow =
    zeroWhen(cond, truth).map(v => flow.map(_.after(v))).getOrElse(flow)

  private def waits(s: Statement[G]): Boolean =
    s.exists { case _: StreamSynchronize[G] | _: StreamTransfer[G] => true }

  private def branch(b: Branch[G], flow: Flow): Flow =
    b.branches match {
      // Whether the call succeeded is still known afterwards
      case Seq((cond, body))
          if zeroWhen(cond, truth = true).isDefined && waits(body) =>
        val v = zeroWhen(cond, truth = true).get
        val before = visit(cond, flow)
        val done = visit(body, before)
        if (streamsSucceed)
          done
        else
          join(Seq(done, before))
            .map(s => State(s.now, s.succeeded ++ done.map(d => v -> d.now)))
      case branches =>
        var other = flow
        val results = branches.map { case (cond, body) =>
          val before = visit(cond, other)
          other =
            if (cond == tt[G])
              None
            else
              assume(cond, truth = false, before)
          visit(body, assume(cond, truth = true, before))
        }
        join(results :+ other)
    }

  private def loop(l: Loop[G], flow: Flow): Flow = {
    val before = visit(l.init, flow)
    // The body only has the permissions of the invariant
    val start =
      if (mentionsViews(l.contract))
        anything
      else
        nothing
    val outer = seen
    seen = start
    val inside: Flow = Some(State(start, Map.empty))
    val end = visit(l.update, visit(l.body, visit(l.cond, inside)))
    val after = update(before)(_ ++ seen)
    seen = outer ++ seen
    // (the end is only visited for the work in it)
    if (end.isEmpty && before.isEmpty)
      None
    else
      after
  }

  private def tryCatch(t: TryCatchFinally[G], flow: Flow): Flow = {
    val outer = seen
    seen = flow.map(_.now).getOrElse(nothing)
    val body = visit(t.body, flow)
    def interrupted: Flow = Some(State(seen, Map.empty))
    val catches = t.catches.map(c => visit(c.body, interrupted))
    // Also after a return, but then nothing follows it
    visit(t.after, interrupted)
    val res = visit(t.after, join(body +: catches))
    seen = outer ++ seen
    res
  }

  private def call(inv: ProcedureInvocation[G], flow: Flow): Flow = {
    val before = visitAll(inv.args, flow)
    val callee = inv.ref.decl
    if (mentionsViews(callee.contract))
      before.map(_ => State(anything, Map.empty))
    else
      // For example check(status), which stops when a call has failed
      callee.args.zip(inv.args).foldLeft(before) { case (s, (param, arg)) =>
        val isSuccess = unfoldPredicate(callee.contract.ensures)
          .flatMap(unfoldStar).exists {
            case Eq(Local(Ref(v)), zero) => v == param && isZero(zero)
            case _ => false
          }
        variable(arg) match {
          case Some(v) if isSuccess => s.map(_.after(v))
          case _ => s
        }
      }
  }

  private def visitAll(ns: Seq[Node[G]], flow: Flow): Flow =
    ns.foldLeft(flow)((s, n) => visit(n, s))

  private def visit(n: Node[G], flow: Flow): Flow =
    n match {
      case e: StreamInvocation[G] => visit(e, flow)
      case s: StreamSynchronize[G] => synchronize(s, flow)
      case t: StreamTransfer[G] => transfer(t, flow)
      case a: StreamTakeFrom[G] =>
        annotations = annotations :+ a
        flow
      case inv: ProcedureInvocation[G] => call(inv, flow)
      case b: Branch[G] => branch(b, flow)
      case IndetBranch(branches) => join(branches.map(visit(_, flow)))
      case Select(cond, yes, no) =>
        val before = visit(cond, flow)
        join(Seq(visit(yes, before), visit(no, before)))
      case And(l, r) => orElse(l, r, flow)
      case Or(l, r) => orElse(l, r, flow)
      case l: Loop[G] => loop(l, flow)
      case t: TryCatchFinally[G] => tryCatch(t, flow)
      case Return(result) =>
        visit(result, flow)
        None
      case Throw(obj) =>
        visit(obj, flow)
        None
      case _: Break[G] | _: Continue[G] => None
      case a: AssignStmt[G] =>
        // The variable is no longer the status of an earlier call
        val done = visitAll(Seq(a.target, a.value), flow)
        variable(a.target)
          .map(v => done.map(s => s.copy(succeeded = s.succeeded - v)))
          .getOrElse(done)
      case _: Type[G] | _: ApplicableContract[G] | _: Declaration[G] => flow
      case other => visitAll(other.subnodes, flow)
    }

  /** The second operand may not be evaluated. */
  private def orElse(l: Expr[G], r: Expr[G], flow: Flow): Flow = {
    val before = visit(l, flow)
    join(Seq(before, visit(r, before)))
  }

  /** Jumps to other places are not analysed. */
  private lazy val supported: Boolean =
    !proc.body.exists(_.exists {
      case _: Goto[G] | _: Switch[G] | _: ParStatement[G] | _: RangedFor[G] =>
        true
    })

  if (!supported)
    proc.body.toSeq.flatMap(_.collect { case a: StreamTakeFrom[G] => a })
      .headOption.foreach(a => throw StreamAnnotationUnused(a))
  else
    proc.body.foreach { body =>
      val start =
        if (mentionsViews(proc.contract))
          anything
        else
          nothing
      visit(body, Some(State(start, Map.empty)))
      annotations.headOption.foreach(a => throw StreamAnnotationUnused(a))
    }

  /** The parameters of the work for which neither the stream nor its sources
    * hold any permission: all of it must come from the host.
    */
  def givenByHost(e: StreamInvocation[G]): Set[Variable[G]] =
    Option(fromHost.get(e)).getOrElse(Set.empty)

  /** What the program says about the parameters of the work. */
  def annotations(e: StreamInvocation[G]): Map[Variable[G], StreamTakeFrom[G]] =
    Option(annotated.get(e)).getOrElse(Map.empty)
}
