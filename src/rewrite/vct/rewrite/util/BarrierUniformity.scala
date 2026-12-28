package vct.rewrite.util

import vct.col.ast._
import vct.col.origin.PanicBlame
import vct.col.util.AstBuildHelpers._
import vct.col.util.Substitute
import vct.result.Message
import vct.result.VerificationError.UserError

import scala.collection.mutable

/** The threads that synchronise at a barrier must all do the same there:
  *
  *   - All of them reach the barrier, or none of them. Every condition around a
  *     barrier (if, loop, switch), and every return, break or continue that may
  *     skip it, must be the same for all threads: built from constants,
  *     parameters, and locals that are only assigned such values (in such
  *     places). Otherwise, the check of the barrier would use the precondition
  *     of threads that never arrive.
  *   - The contract of the barrier is checked for all threads at once, with the
  *     locals of the thread that is verified. So a local in it must have the
  *     same value for all threads. A local that is only assigned once, an
  *     expression over the indices of the thread, is replaced by its value.
  *
  * Decision: this is a static check. It can reject programs that are correct.
  *
  * @param body
  *   what one thread does.
  * @param contractOf
  *   the barriers of these threads, with their requires and ensures clauses.
  * @param isIndex
  *   the expressions that differ between the threads.
  * @param mayRead
  *   whether a condition may read memory at a place that is the same for all
  *   threads. That is only right if no thread can write it: the reads are
  *   collected in `readOnly`. Otherwise, reads are taken to differ.
  * @param votes
  *   other expressions that all threads must reach (warp votes).
  */
object BarrierUniformity {
  case class DivergentBarrier(barrier: Node[_], cause: Node[_])
      extends UserError {
    override def code: String = "divergentBarrier"
    override def text: String =
      Message.messagesInContext(
        barrier.o ->
          "Every thread of a block must reach this barrier (or warp vote with the full mask), or none of them, ...",
        cause.o ->
          "... but whether a thread gets here may depend on the thread, through this. (Only conditions on constants, parameters, sizes, the index of the block and locals computed from them count as the same for all threads.)",
      )
  }

  case class BarrierContractUsesLocal(
      barrier: Node[_],
      use: Node[_],
      cause: Option[Node[_]],
  ) extends UserError {
    override def code: String = "barrierContractUsesLocal"
    override def text: String =
      Message.messagesInContext(
        (Seq(
          barrier.o ->
            "The contract of this barrier is checked for all threads at once, ...",
          use.o ->
            "... but this local variable may have a different value for each thread. Please use the index of the thread instead. (In a clause without permissions, it is allowed as `context`.) ...",
        ) ++ cause.map(c =>
          c.o -> "... It may differ between threads because of this."
        )): _*
      )
  }

  /** The contract of a barrier, without the `kept` clauses. These hold for each
    * thread before the barrier, with its own locals. As a barrier does not
    * change memory, they still hold after it.
    */
  case class Contract[G](
      requires: Expr[G],
      ensures: Expr[G],
      assertBefore: Seq[Expr[G]],
      keptAfter: Seq[Expr[G]],
  )
}

class BarrierUniformity[G](
    body: Statement[G],
    contractOf: Node[G] => Option[(Expr[G], Expr[G])],
    isIndex: Node[G] => Boolean,
    mayRead: Boolean,
    votes: Node[G] => Seq[Expr[G]],
) {
  import BarrierUniformity._

  /** Reads that must be read-only for the thread that does them, by the
    * statement whose condition reads them, with a barrier that needs it.
    */
  val readOnly: mutable.Map[Statement[G], (Seq[Expr[G]], Node[G])] = mutable
    .Map()

  val contracts: mutable.Map[Node[G], Contract[G]] = mutable.Map()

  private def isBarrier(n: Node[G]): Boolean = contractOf(n).isDefined

  private def barrierIn(n: Node[G]): Option[Node[G]] =
    n.collectFirst { case b if isBarrier(b) => b }

  private def guardsBarrier(n: Node[G]): Boolean =
    barrierIn(n).isDefined || votes(n).nonEmpty

  // Locals that may differ between threads, with the reason
  private val nonUniform: mutable.Map[Variable[G], Node[G]] = mutable.Map()
  // The memory reads that a local depends on
  private val readDeps: mutable.Map[Variable[G], Set[Expr[G]]] = mutable.Map()

  private var changed = true
  private var check = false
  // A return that only some threads take: the barriers after it are not
  // reached by those threads
  private var divergentReturn: Option[Node[G]] = None

  private def isRead(n: Node[G]): Boolean =
    n match {
      case _: Deref[G] | _: DerefPointer[G] | _: PointerSubscript[G] |
          _: ArraySubscript[G] =>
        true
      case _ => false
    }

  private def usesPermission(contract: ApplicableContract[G]): Boolean =
    contract.exists {
      case _: Perm[G] | _: PointsTo[G] | _: Value[G] |
          _: AutoValue[G] | _: PredicateApplyExpr[G] |
          _: PermPointer[G] | _: PermPointerIndex[G] =>
        true
    }

  /** An allocation: each thread gets its own memory, such as a local array. */
  private def isAllocation(n: Node[G]): Boolean =
    n match {
      case _: NewObject[G] | _: NewObjectUnique[G] | _: NewArray[G] |
          _: NewPointer[G] | _: NewConstPointer[G] | _: NewNonNullPointer[G] |
          _: NewNonNullConstPointer[G] | _: NewPointerArray[G] |
          _: NewConstPointerArray[G] =>
        true
      case _ => false
    }

  /** The first part of e that may differ between threads. */
  private def varying(e: Node[G]): Option[Node[G]] =
    e match {
      case n if isIndex(n) => Some(n)
      case n if isAllocation(n) => Some(n)
      case n @ Local(v) => Option.when(nonUniform.contains(v.decl))(n)
      case n if !mayRead && isRead(n) => Some(n)
      // The address of it may have been taken
      case n: HeapLocal[G] => Some(n)
      case n: AmbiguousSubscript[G] => Some(n)
      case n: AnyMethodInvocation[G] => Some(n)
      case n: GpgpuAtomicUpdate[G] => Some(n)
      // It may read memory
      case n: AnyFunctionInvocation[G] if usesPermission(n.ref.decl.contract) =>
        Some(n)
      case other =>
        other.subnodes.iterator.map(varying).collectFirst { case Some(n) => n }
    }

  private def reads(e: Node[G]): Set[Expr[G]] =
    e match {
      case r: Expr[G] if isRead(r) => Set(r) ++ r.subnodes.flatMap(reads)
      case Local(v) => readDeps.getOrElse(v.decl, Set.empty)
      case other => other.subnodes.flatMap(reads).toSet
    }

  /** A condition that guards a barrier, and is the same for all threads: the
    * reads in it must be read-only for every thread that evaluates it.
    */
  private def obligation(
      at: Statement[G],
      cond: Expr[G],
      guarded: Node[G],
  ): Unit =
    if (check && varying(cond).isEmpty && guardsBarrier(guarded)) {
      val rs = reads(cond)
      if (rs.nonEmpty)
        barrierIn(guarded) match {
          case Some(barrier) =>
            val old = readOnly.get(at).map(_._1).getOrElse(Nil)
            readOnly(at) = (old ++ rs.toSeq, barrier)
          // Only warp votes: memory reads are taken to differ
          case None => throw DivergentBarrier(votes(guarded).head, rs.head)
        }
    }

  private def jumps(s: Statement[G]): Boolean =
    s.exists { case _: Return[G] | _: Break[G] | _: Continue[G] => true }

  private def differs(v: Variable[G], cause: Node[G]): Unit =
    if (!nonUniform.contains(v)) {
      nonUniform(v) = cause
      changed = true
    }

  private def assigned(
      v: Variable[G],
      value: Expr[G],
      ctx: Option[Node[G]],
  ): Unit =
    ctx.orElse(varying(value)) match {
      case Some(cause) => differs(v, cause)
      case None =>
        val old = readDeps.getOrElse(v, Set.empty)
        val rs = old ++ reads(value)
        if (rs != old) {
          readDeps(v) = rs
          changed = true
        }
    }

  /** The locals that n itself (not a part of it) assigns, with the value if it
    * is known.
    */
  private def assignments(n: Node[G]): Seq[(Variable[G], Option[Expr[G]])] = {
    def targets(es: Seq[Expr[G]]): Seq[(Variable[G], Option[Expr[G]])] =
      es.collect { case Local(v) => v.decl -> None }
    n match {
      case Assign(Local(v), value) => Seq(v.decl -> Some(value))
      case AssignInitial(Local(v), value) => Seq(v.decl -> Some(value))
      case PreAssignExpression(Local(v), value) => Seq(v.decl -> Some(value))
      case PostAssignExpression(Local(v), value) => Seq(v.decl -> Some(value))
      case AssignSuchThat(target, _) => targets(Seq(target))
      case Havoc(target) => targets(Seq(target))
      case i: InvokeProcedure[G] => targets(i.outArgs ++ i.yields.map(_._1))
      case i: InvokeMethod[G] => targets(i.outArgs ++ i.yields.map(_._1))
      case i: InvokeConstructor[G] =>
        targets((i.out +: i.outArgs) ++ i.yields.map(_._1))
      case i: AnyMethodInvocation[G] => targets(i.outArgs ++ i.yields.map(_._1))
      case _ => Nil
    }
  }

  private def allAssigned(n: Node[G]): Seq[Variable[G]] =
    n.collect { case m => assignments(m).map(_._1) }.flatten.distinct

  /** Assignments, statements and votes in an expression. A part that is only
    * evaluated under a condition is a varying place if that condition is.
    */
  private def walkExpr(e: Node[G], ctx: Option[Node[G]]): Unit = {
    assignments(e).foreach {
      case (v, Some(value)) => assigned(v, value, ctx)
      case (v, None) => differs(v, e)
    }
    e match {
      case Select(cond, whenTrue, whenFalse) =>
        walkExpr(cond, ctx)
        val c = ctx.orElse(varying(cond))
        walkExpr(whenTrue, c)
        walkExpr(whenFalse, c)
      case op @ (_: And[G] | _: Or[G] | _: Implies[G]) =>
        val Seq(left, right) = op.subnodes
        walkExpr(left, ctx)
        walkExpr(right, ctx.orElse(varying(left)))
      case stat: Statement[G] => walk(stat, ctx)
      case other => other.subnodes.foreach(walkExpr(_, ctx))
    }
  }

  private def walkCond(e: Expr[G], ctx: Option[Node[G]]): Unit = {
    checkVotes(e, ctx)
    walkExpr(e, ctx)
  }

  private def checkVotes(e: Node[G], ctx: Option[Node[G]]): Unit =
    if (check)
      votes(e).headOption.foreach(v =>
        ctx.orElse(divergentReturn).foreach(c => throw DivergentBarrier(v, c))
      )

  // ctx: the reason the current place may differ between threads, if any
  private def walk(s: Statement[G], ctx: Option[Node[G]]): Unit =
    s match {
      case b if isBarrier(b) =>
        if (check)
          ctx.orElse(divergentReturn).foreach(c => throw DivergentBarrier(b, c))
      case r: Return[G] =>
        walkCond(r.result, ctx)
        if (check && ctx.isDefined && divergentReturn.isEmpty)
          divergentReturn = Some(r)
      case b @ Branch(branches) =>
        var c = ctx
        branches.foreach { case (cond, stat) =>
          walkCond(cond, c)
          // A jump may also skip a barrier after this statement
          obligation(
            b,
            cond,
            if (guardsBarrier(b) || !jumps(b))
              b
            else
              body,
          )
          c = c.orElse(varying(cond))
          walk(stat, c)
        }
      case IndetBranch(branches) =>
        branches.foreach(b => walk(b, ctx.orElse(Some(s))))
      case sw @ Switch(expr, content) =>
        walkCond(expr, ctx)
        obligation(sw, expr, content)
        val inner = ctx.orElse(varying(expr))
        // A break that only some threads take skips the rest of the switch
        val exit = divergentExit(
          content,
          inner,
          inLoop = false,
          inSwitch = false,
        )
        exit.foreach(e => allAssigned(content).foreach(differs(_, e)))
        walk(content, inner.orElse(exit))
      case loop @ Loop(init, cond, update, _, content) =>
        walk(init, ctx)
        obligation(loop, cond, content)
        walkLoop(ctx.orElse(varying(cond)), content, Seq(update), Seq(cond))
      case RangedFor(iter, _, content) =>
        val inner = ctx.orElse(varying(iter.from)).orElse(varying(iter.to))
        inner.foreach(differs(iter.variable, _))
        walkLoop(inner, content, Nil, Nil)
      // Other threads may change memory between their atomic operations
      case a: GpgpuAtomic[G] => a.subnodes.foreach(walkExpr(_, Some(a)))
      case a: ParAtomic[G] => a.subnodes.foreach(walkExpr(_, Some(a)))
      // Other threads, that cannot reach the barrier for this one
      case p: ParStatement[G] =>
        allAssigned(p).foreach(differs(_, p))
        if (check)
          barrierIn(p).foreach(b => throw DivergentBarrier(b, p))
      case other =>
        assignments(other).foreach {
          case (v, Some(value)) => assigned(v, value, ctx)
          case (v, None) => differs(v, other)
        }
        other.subnodes.foreach {
          case st: Statement[G] => walk(st, ctx)
          case e: Expr[G] => walkCond(e, ctx)
          case _ =>
        }
    }

  /** @param inner
    *   the reason that some threads may do another number of iterations.
    */
  private def walkLoop(
      inner: Option[Node[G]],
      content: Statement[G],
      updates: Seq[Statement[G]],
      conds: Seq[Expr[G]],
  ): Unit = {
    // A break, continue or return that only some threads take makes the
    // threads leave the loop (or an iteration) at different points. So the
    // barriers in the loop count as in a varying place, and what the loop
    // assigns may differ, also after the loop.
    val exit = divergentExit(content, inner, inLoop = false, inSwitch = false)
    exit.foreach { e =>
      (Seq[Node[G]](content) ++ updates ++ conds).flatMap(allAssigned)
        .foreach(differs(_, e))
    }
    val c = inner.orElse(exit)
    conds.foreach(walkCond(_, c))
    walk(content, c)
    updates.foreach(walk(_, c))
  }

  /** A jump in s that only some threads take, out of the loop or switch with
    * body s (or to its next iteration).
    */
  private def divergentExit(
      s: Statement[G],
      ctx: Option[Node[G]],
      inLoop: Boolean,
      inSwitch: Boolean,
  ): Option[Node[G]] =
    s match {
      case r: Return[G] => ctx.map(_ => r)
      case b @ Break(label) =>
        if (label.isDefined || (!inLoop && !inSwitch))
          ctx.map(_ => b)
        else
          None
      case c @ Continue(label) =>
        if (label.isDefined || !inLoop)
          ctx.map(_ => c)
        else
          None
      case Loop(_, cond, _, _, content) =>
        divergentExit(
          content,
          ctx.orElse(varying(cond)),
          inLoop = true,
          inSwitch,
        )
      case RangedFor(iter, _, content) =>
        divergentExit(
          content,
          ctx.orElse(varying(iter.from)).orElse(varying(iter.to)),
          inLoop = true,
          inSwitch,
        )
      case Branch(branches) =>
        var c = ctx
        branches.flatMap { case (cond, stat) =>
          c = c.orElse(varying(cond))
          divergentExit(stat, c, inLoop, inSwitch)
        }.headOption
      case IndetBranch(branches) =>
        branches
          .flatMap(divergentExit(_, ctx.orElse(Some(s)), inLoop, inSwitch))
          .headOption
      case Switch(expr, content) =>
        divergentExit(
          content,
          ctx.orElse(varying(expr)),
          inLoop,
          inSwitch = true,
        )
      case other =>
        other.subnodes.collect { case st: Statement[G] => st }
          .flatMap(divergentExit(_, ctx, inLoop, inSwitch)).headOption
    }

  /** The value of each local that is assigned once, if that has no effects and
    * does not read memory.
    */
  private lazy val definitions: Map[Variable[G], Expr[G]] = {
    val all = body.collect { case n => assignments(n) }.flatten
    val escaped = addressTaken
    all.groupMap(_._1)(_._2).collect {
      case (v, Seq(Some(value))) if !escaped.contains(v) && !value.exists {
            case n if isRead(n) || assignments(n).nonEmpty || isAllocation(n) =>
              true
            case _: AnyMethodInvocation[G] | _: Statement[G] |
                _: AmbiguousSubscript[G] |
                _: GpgpuAtomicUpdate[G] | _: HeapLocal[G] =>
              true
            case n: AnyFunctionInvocation[G] =>
              usesPermission(n.ref.decl.contract)
          } =>
        v -> value
    }
  }

  private lazy val addressTaken: Set[Variable[G]] =
    body.collect { case AddrOf(Local(v)) => v.decl }.toSet

  /** The first local in e that may have another value for another thread. */
  private def varyingLocal(e: Expr[G]): Option[(Local[G], Option[Node[G]])] =
    e.collectFirst {
      case l @ Local(v) if nonUniform.contains(v.decl) =>
        (l, nonUniform.get(v.decl))
      case l @ Local(v) if readDeps.get(v.decl).exists(_.nonEmpty) =>
        (l, readDeps(v.decl).headOption)
    }

  private def inlineLocals(e: Expr[G]): Expr[G] = {
    val subs =
      e.collect {
        case Local(v)
            if nonUniform.contains(v.decl) && definitions.contains(v.decl) =>
          v.decl
      }.distinct
    if (subs.isEmpty)
      e
    else
      // (This ends: a local that depends on itself is assigned twice, or it is
      // read before it has a value. Then the depth is limited.)
      inlineLocals(e, definitions.size)
  }

  private def inlineLocals(e: Expr[G], depth: Int): Expr[G] = {
    val subs: Map[Expr[G], Expr[G]] =
      e.collect {
        case l @ Local(v)
            if nonUniform.contains(v.decl) && definitions.contains(v.decl) =>
          (l: Expr[G]) -> definitions(v.decl)
      }.toMap
    if (subs.isEmpty || depth < 0)
      e
    else
      inlineLocals(Substitute(subs).dispatch(e), depth - 1)
  }

  private def contract(barrier: Node[G]): Contract[G] = {
    val (requires, ensures) = contractOf(barrier).get
    def isPure(e: Expr[G]): Boolean = e.t != TResource[G]()
    def fail(e: Expr[G]) = {
      val (use, cause) = varyingLocal(e).get
      throw BarrierContractUsesLocal(barrier, use, cause)
    }
    val req = unfoldStar(requires).map(inlineLocals)
    val ens = unfoldStar(ensures).map(inlineLocals)
    val (ownReq, sharedReq) = req.partition(varyingLocal(_).isDefined)
    val (ownEns, sharedEns) = ens.partition(varyingLocal(_).isDefined)
    ownReq.find(!isPure(_)).foreach(fail)
    ownEns.find(e => !isPure(e) || !ownReq.contains(e)).foreach(fail)
    if (
      ownReq.isEmpty && req == unfoldStar(requires) &&
      ens == unfoldStar(ensures)
    )
      Contract(requires, ensures, Nil, Nil)
    else
      Contract(
        foldStar(sharedReq)(requires.o),
        foldStar(sharedEns)(ensures.o),
        ownReq,
        ownEns,
      )
  }

  if (guardsBarrier(body)) {
    // A pointer to it may change it anywhere
    body.foreach {
      case a @ AddrOf(Local(v)) => differs(v.decl, a)
      case _ =>
    }
    barrierIn(body).foreach(b =>
      body.collectFirst { case g: Goto[G] => g }
        .foreach(g => throw DivergentBarrier(b, g))
    )
    while (changed) {
      changed = false
      walk(body, None)
    }
    check = true
    walk(body, None)
    body.collect { case b if isBarrier(b) => b }
      .foreach(b => contracts(b) = contract(b))
  }
}
