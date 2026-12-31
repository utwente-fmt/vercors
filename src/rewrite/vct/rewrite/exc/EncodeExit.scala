package vct.col.rewrite.exc

import hre.util.ScopedStack
import vct.col.ast._
import vct.col.ast.RewriteHelpers._
import vct.col.origin._
import vct.col.rewrite.{Generation, Rewriter, RewriterBuilder}
import vct.col.util.AstBuildHelpers._
import vct.result.Message
import vct.result.VerificationError.UserError

/** Encodes functions that may stop the program (exit in C).
  *
  * A function that may exit, or that calls such a function, has an exits clause
  * in its contract: what holds when the program stops, in which \exit_status is
  * the argument of exit. The parsers make this a [[SignalsClause]] for a
  * number. The ensures clauses are only about a normal return.
  *
  *   - The function gets two more results: whether it exits, and the status.
  *     When it does not exit, its ensures clauses hold. When it does, its exits
  *     clauses hold.
  *   - After every call, the caller tests whether the callee exited. If so, the
  *     caller exits with the same status: it goes to its own end, where its own
  *     exits clauses must hold.
  *
  * So the function exit only needs a contract: it never returns, and its status
  * is its argument.
  */
case object EncodeExit extends RewriterBuilder {
  override def key: String = "exit"
  override def desc: String =
    "Encode functions that may stop the program: callers stop too."

  case class ExitNotSpecified(call: Node[_], callee: AbstractMethod[_])
      extends UserError {
    override def code: String = "exitNotSpecified"
    override def text: String =
      Message.messagesInContext(
        call.o ->
          "This call may stop the program, so the function around it needs an exits clause, ...",
        callee.o ->
          "... since this function may exit. For example: exits \\exit_status != 0;",
      )
  }

  case class UnsupportedExit(node: Node[_], reason: String) extends UserError {
    override def code: String = "unsupportedExit"
    override def text: String = node.o.messageInContext(reason)
  }

  def isExits(clause: SignalsClause[_]): Boolean =
    clause.binding.t match {
      case _: IntType[_] => true
      case _ => false
    }

  def mayExit(contract: ApplicableContract[_]): Boolean =
    contract.signals.exists(isExits(_))

  private case class ExitsPostconditionFailed(method: AbstractMethod[_])
      extends Blame[PostconditionFailed] {
    override def blame(error: PostconditionFailed): Unit =
      method.blame.blame(ExitsFailed(error.failure, method, None))
  }

  private case class ExitsAssertFailed(method: AbstractMethod[_], call: Node[_])
      extends Blame[AssertFailed] {
    override def blame(error: AssertFailed): Unit =
      method.blame.blame(ExitsFailed(error.failure, method, Some(call)))
  }

  /** The function that is rewritten, when it may exit.
    *
    * @param status
    *   the result with the status
    * @param end
    *   where the function goes when it exits
    * @param atCall
    *   its exits clauses for a given status, when these are only about the
    *   status and unchanged arguments. Then they are checked where a call
    *   exits, and the verifier does not follow another path to the end.
    */
  private case class Exiting[G](
      status: Variable[G],
      end: LabelDecl[G],
      method: AbstractMethod[_],
      atCall: Option[Expr[G] => Expr[G]],
  )
}

case class EncodeExit[Pre <: Generation]() extends Rewriter[Pre] {
  import EncodeExit._

  private val current: ScopedStack[Option[Exiting[Post]]] = ScopedStack()
  private val statusOf: ScopedStack[(Variable[Pre], Expr[Post])] = ScopedStack()

  override def dispatch(e: Expr[Pre]): Expr[Post] =
    e match {
      case Local(ref) if statusOf.toSeq.exists(_._1 == ref.decl) =>
        statusOf.toSeq.find(_._1 == ref.decl).get._2
      case inv: AnyMethodInvocation[Pre] if mayExit(inv.ref.decl.contract) =>
        throw UnsupportedExit(
          inv,
          "A function that may exit cannot be called here.",
        )
      case other => other.rewriteDefault()
    }

  override def dispatch(stat: Statement[Pre]): Statement[Post] =
    stat match {
      case inv: InvokeProcedure[Pre] if mayExit(inv.ref.decl.contract) =>
        call(
          inv,
          inv.ref.decl,
          outs => inv.rewrite(outArgs = outs ++ inv.outArgs.map(dispatch)),
        )
      case inv: InvokeMethod[Pre] if mayExit(inv.ref.decl.contract) =>
        call(
          inv,
          inv.ref.decl,
          outs => inv.rewrite(outArgs = outs ++ inv.outArgs.map(dispatch)),
        )
      case inv: InvokeConstructor[Pre] if mayExit(inv.ref.decl.contract) =>
        throw UnsupportedExit(inv, "A constructor cannot exit.")
      case other => other.rewriteDefault()
    }

  private def call(
      inv: Statement[Pre],
      callee: AbstractMethod[Pre],
      invoke: Seq[Expr[Post]] => Statement[Post],
  ): Statement[Post] = {
    implicit val o: Origin = inv.o
    val caller = current.topOption.flatten
      .getOrElse(throw ExitNotSpecified(inv, callee))
    // Results of this call only: a result of the function would be unknown
    // after a loop with this call
    val exited = new Variable[Post](TBool())(o.where(name = "exited"))
    val status = new Variable[Post](TInt())(o.where(name = "status"))
    Scope(
      Seq(exited, status),
      Block(Seq(
        invoke(Seq(exited.get, status.get)),
        caller.atCall match {
          case Some(clause) =>
            Block(Seq(
              Assert(exited.get ==> clause(status.get))(ExitsAssertFailed(
                caller.method,
                inv,
              )),
              // No other path has to be followed
              Inhale(!exited.get),
            ))
          case None =>
            Branch(Seq((
              exited.get,
              Block(Seq(
                assignLocal(caller.status.get, status.get),
                Goto[Post](caller.end.ref),
              )),
            )))
        },
      )),
    )
  }

  /** The variables that the function assigns. A contract is about the original
    * value of an argument, so an assigned argument cannot be used in the body.
    */
  private def assigned(method: AbstractMethod[Pre]): Set[Variable[Pre]] =
    method.body.toSeq.flatMap(_.collect {
      case Assign(target, _) => Seq(target)
      case AssignInitial(target, _) => Seq(target)
      case AssignSuchThat(target, _) => Seq(target)
      case PreAssignExpression(target, _) => Seq(target)
      case PostAssignExpression(target, _) => Seq(target)
      case inv: InvokeProcedure[Pre] => inv.outArgs ++ inv.yields.map(_._1)
      case inv: InvokeMethod[Pre] => inv.outArgs ++ inv.yields.map(_._1)
      case inv: InvokeConstructor[Pre] =>
        inv.out +: (inv.outArgs ++ inv.yields.map(_._1))
      case Havoc(target) => Seq(target)
      case Instantiate(_, target) => Seq(target)
    }).flatten.flatMap(_.collect { case Local(ref) => ref.decl }).toSet

  /** Whether the value of e only depends on the status, and on arguments that
    * the function does not change.
    */
  private def onlyStatus(e: Expr[Pre], changed: Set[Variable[Pre]]): Boolean =
    e match {
      case Local(ref) => !changed.contains(ref.decl)
      case _: Constant[Pre] => true
      case _: BinExpr[Pre] | _: UnExpr[Pre] | _: Implies[Pre] | _: Star[Pre] |
          _: Select[Pre] =>
        e.subnodes.forall {
          case sub: Expr[Pre] => onlyStatus(sub, changed)
          case _ => false
        }
      case _ => false
    }

  /** The clauses under a condition, for each conjunct */
  private def when(
      condition: Expr[Post],
      clause: AccountedPredicate[Pre],
  ): AccountedPredicate[Post] =
    clause match {
      case UnitAccountedPredicate(pred) =>
        UnitAccountedPredicate[Post](mapUnfoldedStar(
          pred,
          (e: Expr[Pre]) => Implies(condition, dispatch(e))(e.o),
        ))(clause.o)
      case SplitAccountedPredicate(left, right) =>
        SplitAccountedPredicate[Post](
          when(condition, left),
          when(condition, right),
        )(clause.o)
    }

  override def dispatch(decl: Declaration[Pre]): Unit =
    decl match {
      case method: AbstractMethod[Pre] if mayExit(method.contract) =>
        method match {
          case _: Procedure[Pre] | _: InstanceMethod[Pre] =>
          case other =>
            throw UnsupportedExit(
              other,
              "Only a function can have an exits clause.",
            )
        }
        allScopes.anyDeclare(allScopes.anySucceedOnly(method, exiting(method)))
      case method: AbstractMethod[Pre] =>
        current.having(None) { super.dispatch(method) }
      case other => super.dispatch(other)
    }

  private def exiting(method: AbstractMethod[Pre]): AbstractMethod[Post] = {
    implicit val o: Origin = method.o
    val (clauses, signals) = method.contract.signals.partition(isExits(_))
    val exited = new Variable[Post](TBool())(o.where(name = "exited"))
    val status = new Variable[Post](TInt())(o.where(name = "exit_status"))
    val end = new LabelDecl[Post]()(o.where(name = "exit"))
    val done = new LabelDecl[Post]()(o.where(name = "done"))
    def label(l: LabelDecl[Post]) =
      Label(l, Block[Post](Nil), LoopInvariant(tt[Post], None)(TrueSatisfiable))

    val exits = foldStar(clauses.map { clause =>
      clause.binding.drop()
      statusOf.having((clause.binding, status.get)) { dispatch(clause.assn) }
    })

    val changed = assigned(method)
    val atCall =
      Option.when(clauses.forall(c => onlyStatus(c.assn, changed)))(
        (s: Expr[Post]) =>
          foldStar(clauses.map(clause =>
            statusOf.having((clause.binding, s)) { dispatch(clause.assn) }
          ))
      )

    val outArgs =
      variables.collect {
        variables.declare(exited)
        variables.declare(status)
        method.outArgs.foreach(dispatch)
      }._1

    method.rewrite(
      blame = PostBlameSplit
        .right(left = method.blame, right = ExitsPostconditionFailed(method)),
      outArgs = outArgs,
      body = method.body.map(body =>
        current.having(Some(Exiting(status, end, method, atCall))) {
          Block(Seq(
            dispatch(body),
            assignLocal(exited.get, ff),
            Goto[Post](done.ref),
            label(end),
            assignLocal(exited.get, tt),
            label(done),
          ))
        }
      ),
      contract = method.contract.rewrite(
        ensures = SplitAccountedPredicate(
          when(!exited.get, method.contract.ensures),
          UnitAccountedPredicate(mapUnfoldedStar(
            exits,
            (e: Expr[Post]) => Implies(exited.get, e)(e.o),
          )),
        ),
        signals = signals.map(dispatch),
      ),
    )
  }
}
