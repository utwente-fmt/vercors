package vct.rewrite

import hre.util.ScopedStack
import vct.col.ast._
import vct.col.origin.{
  Blame,
  ContractedFailure,
  DeadBranch,
  DecreaseTerminationMeasureFailedDueToWhile,
  ExtractFailure,
  LoopInvariantFailure,
  LoopInvariantNotEstablished,
  LoopInvariantNotMaintained,
  LoopTerminationMeasureFailed,
  NamePrefix,
  Origin,
  RefuteFailed,
  VerificationFailure,
}
import vct.col.rewrite.{Generation, Rewriter, RewriterBuilderArg}
import vct.col.util.AstBuildHelpers._

import java.util.concurrent.atomic.AtomicInteger
import scala.annotation.tailrec

// Instruments branches, loop bodies, switch cases, and code after state-narrowing
// statements with Refute(false). If the prover state is unreachable at that point,
// refute fires and deadBranch is reported. Ancestor suppression prevents cascading errors.
case object DetectDeadCode extends RewriterBuilderArg[Boolean] {
  override def key: String = "detectDeadCode"
  override def desc: String =
    "Check that branches, loop bodies, switch cases, and code after state-narrowing statements are reachable under the method preconditions and assumptions."

  class DeadCodeBlame(
      branchNode: Node[_],
      branchKind: String,
      methodBlame: Blame[ContractedFailure],
      ancestorFired: () => Boolean,
      suppressionCounter: Int,
      suppressor: AtomicInteger,
  ) extends Blame[RefuteFailed] {
    private var firedOrSuppressed: Boolean = false

    def didFire: Boolean = firedOrSuppressed

    override def blame(error: RefuteFailed): Unit = {
      var current = suppressor.get()
      if (current > suppressionCounter && !ancestorFired())
        methodBlame.blame(DeadBranch(branchNode, branchKind))

      firedOrSuppressed = true
      while (
        current > suppressionCounter + 1 &&
        suppressor.compareAndExchange(current, suppressionCounter + 1) !=
          suppressionCounter + 1
      ) { current = suppressor.get() }
    }
  }

  case class SuppressingBlame[T <: VerificationFailure](
      blame: Blame[T],
      suppressionCounter: Int,
      suppressor: AtomicInteger,
  ) extends Blame[T] {

    override def blame(error: T): Unit = {
      var current = suppressor.get()
      while (
        current > suppressionCounter &&
        suppressor.compareAndExchange(current, suppressionCounter) !=
          suppressionCounter
      ) { current = suppressor.get() }
      blame.blame(error)
    }
  }
}

case class DetectDeadCode[Pre <: Generation](doCheck: Boolean = true)
    extends Rewriter[Pre] {
  import DetectDeadCode._

  val methodBlame: ScopedStack[Blame[ContractedFailure]] = ScopedStack()
  val currentBlame: ScopedStack[DeadCodeBlame] = ScopedStack()
  val afterAssertFalse: ScopedStack[Unit] = ScopedStack()
  val justBeforeAssertFalse: ScopedStack[Boolean] = ScopedStack()

  private var suppressionCounter: Int = 1
  private val suppressor: ScopedStack[AtomicInteger] = ScopedStack()

  override def dispatch(decl: Declaration[Pre]): Unit =
    decl match {
      case ca: ContractApplicable[Pre] =>
        suppressor.having(new AtomicInteger(Int.MaxValue)) {
          methodBlame.having(ca.blame) {
            val suppCounter = suppressionCounter
            allScopes.anySucceed(
              ca,
              ca.rewrite(
                contract = {
                  // Temporarily reset the suppression counter while rewriting the contract such that well-definedness issues can suppress dead code check inside the function
                  val oldSuppCounter = suppressionCounter
                  suppressionCounter = suppCounter
                  val contract = dispatch(ca.contract)
                  suppressionCounter = oldSuppCounter
                  contract
                },
                blame = dispatch(ca.blame),
              ),
            )
          }
        }
      case _ => super.dispatch(decl)
    }

  override def dispatch[T <: VerificationFailure](blame: Blame[T]): Blame[T] = {
    suppressor.topOption match {
      case Some(value) =>
        SuppressingBlame(super.dispatch[T](blame), suppressionCounter, value)
      case None => super.dispatch[T](blame)
    }
  }

  private def condText(expr: Expr[Pre]): String = {
    val text = expr.o.inlineContextText
    if (text == "[unknown context]")
      "<expression>"
    else
      text
  }

  private def makeCheck(
      node: Node[Pre],
      branchKind: String,
      extraSuppressor: () => Boolean = () => false,
  ): (DeadCodeBlame, Statement[Post]) = {
    implicit val o: Origin = node.o.where(prefix = "deadCode")
    val ancestorFiredFn: () => Boolean = {
      val base = currentBlame.topOption.map(b => () => b.didFire)
        .getOrElse(() => false)
      () => base() || extraSuppressor()
    }
    val blame =
      new DeadCodeBlame(
        node,
        branchKind,
        methodBlame.top,
        ancestorFiredFn,
        suppressionCounter,
        suppressor.top,
      )

    suppressionCounter += 1
    (blame, Refute(ff)(blame))
  }

  private def isTriviallyFalse(e: Expr[Pre]): Boolean =
    e match {
      case BooleanValue(false) => true
      case And(l, r) => isTriviallyFalse(l) || isTriviallyFalse(r)
      case Star(l, r) => isTriviallyFalse(l) || isTriviallyFalse(r)
      case _ => false
    }

  @tailrec
  private def startsWithAssertFalse(stat: Statement[Pre]): Boolean =
    stat match {
      case Scope(_, body) => startsWithAssertFalse(body)
      case Block(Nil) => false
      case Block(stats) => startsWithAssertFalse(stats.head)
      case Assert(e) => isTriviallyFalse(e)
      case Refute(e) => isTriviallyFalse(e)
      case _ => false
    }

  // prepends Refute(false) before the body
  private def instrumentBody(
      node: Node[Pre],
      label: String,
      body: Statement[Pre],
      originNode: Node[Pre] = null,
      extraSuppressor: () => Boolean = () => false,
  )(implicit o: Origin): Statement[Post] =
    if (startsWithAssertFalse(body)) { dispatch(body) }
    else {
      val origin =
        if (originNode != null)
          originNode
        else
          node
      val (blame, check) = makeCheck(origin, label, extraSuppressor)
      currentBlame.having(blame) { Block(Seq(check, dispatch(body))) }
    }

  // appends Refute false after the statement
  private def appendCheck(
      node: Statement[Pre],
      label: String,
  ): Statement[Post] = {
    implicit val o: Origin = node.o
    val (blame, check) = makeCheck(node, label)
    Block(Seq(node.rewriteDefault(), currentBlame.having(blame) { check }))
  }

  private def instrumentLoop(
      loop: Loop[Pre],
      extracted: Option[Extract[Pre]],
  ): Statement[Post] = {
    implicit val o: Origin = loop.o
    val Loop(init, cond, update, contract, body) = loop
    // suppress body/post-loop dead reports if the invariant itself failed
    var preLoopCheckFailed = false
    var postLoopCheckFailed = false
    var extractContractFired = false
    val bodySuppress: () => Boolean = () => preLoopCheckFailed
    val postLoopSuppress: () => Boolean =
      () => preLoopCheckFailed || postLoopCheckFailed || extractContractFired

    val (invInfo, dispatchedContract) =
      contract match {
        case li: LoopInvariant[Pre] =>
          val wrappedBlame =
            new Blame[LoopInvariantFailure] {
              override def blame(error: LoopInvariantFailure): Unit = {
                error match {
                  case _: LoopInvariantNotEstablished =>
                    preLoopCheckFailed = true
                  case _: LoopInvariantNotMaintained =>
                    postLoopCheckFailed = true
                  case _: DecreaseTerminationMeasureFailedDueToWhile =>
                    preLoopCheckFailed = true
                  case _: LoopTerminationMeasureFailed =>
                    postLoopCheckFailed = true
                  case _ =>
                }
                li.blame.blame(error)
              }
            }
          (
            s", invariant: `${condText(li.invariant)}`",
            li.rewrite(blame = wrappedBlame),
          )
        case other => ("", dispatch(other))
      }

    val instrumentedLoop = Loop(
      dispatch(init),
      dispatch(cond),
      dispatch(update),
      dispatchedContract,
      instrumentBody(
        loop,
        s"loop body (condition: `${condText(cond)}`$invInfo)",
        body,
        extraSuppressor = bodySuppress,
      ),
    )
    val newLoop =
      if (extracted.isDefined) {
        extracted.get.rewrite(
          contractedStatement = instrumentedLoop,
          blame =
            (error: ExtractFailure) => {
              extractContractFired = true
              extracted.get.blame.blame(error)
            },
        )
      } else { instrumentedLoop }

    if (justBeforeAssertFalse.topOption.contains(true)) { newLoop }
    else {
      val (afterBlame, afterCheck) = makeCheck(
        loop,
        s"code after loop (condition: `${condText(cond)}`$invInfo)",
        extraSuppressor = postLoopSuppress,
      )
      Block(Seq(newLoop, currentBlame.having(afterBlame) { afterCheck }))
    }
  }

  override def dispatch(stat: Statement[Pre]): Statement[Post] =
    if (!doCheck || methodBlame.topOption.isEmpty || afterAssertFalse.nonEmpty)
      stat.rewriteDefault()
    else
      stat match {
        // A branch of the model of the CUDA runtime is not user code
        case branch: Branch[Pre]
            if branch.o.originContents
              .contains(vct.rewrite.lang.LangCPPToCol.CudaRuntimeLabel) =>
          branch.rewriteDefault()
        // Nor are the inhales of the model
        case inhale: Inhale[Pre]
            if inhale.o.originContents
              .contains(vct.rewrite.lang.LangCPPToCol.CudaRuntimeLabel) =>
          inhale.rewriteDefault()
        case branch @ Branch(
              Seq((cond, thenBody), (BooleanValue(true), elseBody))
            ) =>
          implicit val o: Origin = branch.o
          Branch(Seq(
            (
              dispatch(cond),
              instrumentBody(
                branch,
                s"then-branch (condition: `${condText(cond)}`)",
                thenBody,
                originNode = thenBody,
              ),
            ),
            (
              dispatch(BooleanValue(true)),
              instrumentBody(
                branch,
                s"else-branch (negation of condition: `${condText(cond)}`)",
                elseBody,
                originNode = elseBody,
              ),
            ),
          ))

        case branch @ Branch(Seq((cond, thenBody))) =>
          implicit val o: Origin = branch.o
          Branch(Seq((
            dispatch(cond),
            instrumentBody(
              branch,
              s"then-branch (condition: `${condText(cond)}`)",
              thenBody,
            ),
          )))

        // Copied from EncodeExtract such that we can do the pattern match below too
        case extract @ Extract(label: Label[Pre], _) =>
          dispatch(
            label.copy(stat =
              extract.copy(contractedStatement = label.stat)(extract.blame)(
                extract.o
              )
            )(label.o)
          )
        case extract @ Extract(scope @ Scope(_, Block(Seq(body))), _) =>
          dispatch(
            scope.copy(body =
              extract.copy(contractedStatement = body)(extract.blame)(extract.o)
            )(scope.o)
          )
        case extract @ Extract(scope: Scope[Pre], _) =>
          dispatch(
            scope.copy(body =
              extract.copy(contractedStatement = scope.body)(extract.blame)(
                extract.o
              )
            )(scope.o)
          )
        case extract @ Extract(loop: Loop[Pre], _) =>
          instrumentLoop(loop, Some(extract))
        case loop: Loop[Pre] => instrumentLoop(loop, None)

        case block @ Block(stmts) =>
          implicit val o: Origin = block.o
          // skip instrumentation for code after assert false, it is intentiom
          val cutoffIdx = stmts.indexWhere {
            case Assert(BooleanValue(false)) => true
            case _ => false
          }
          if (cutoffIdx < 0) {
            if (
              stmts.size > 1 && justBeforeAssertFalse.topOption.contains(true)
            ) {
              val (pre, last) = stmts.splitAt(stmts.size - 1)
              Block(
                justBeforeAssertFalse.having(false) { pre.map(dispatch) } ++
                  last.map(dispatch)
              )
            } else { Block(stmts.map(dispatch)) }
          } else {
            // After assert false (rest) includes the assert false itself
            val (before, rest) = stmts.splitAt(cutoffIdx)
            if (before.size > 1) {
              val (pre, last) = before.splitAt(before.size - 1)
              Block(pre.map(dispatch) ++ justBeforeAssertFalse.having(true) {
                last.map(dispatch)
              } ++ afterAssertFalse.having(()) { rest.map(dispatch) })
            } else {
              Block(justBeforeAssertFalse.having(true) {
                before.map(dispatch)
              } ++ afterAssertFalse.having(()) { rest.map(dispatch) })
            }
          }

        // skip inhales/assumes generated by lock encoding passes as they have their own Refute nodes
        case i @ Inhale(_)
            if i.o.find[NamePrefix].exists(_.prefix == "checkLockInvSat") =>
          i.rewriteDefault()
        case i @ Inhale(_)
            if i.o.find[NamePrefix].exists(_.prefix == "lockInv") =>
          i.rewriteDefault()
        case i @ Inhale(_)
            if i.o.find[NamePrefix].exists(_.prefix == "lockHeld") =>
          i.rewriteDefault()
        case a @ Assume(_)
            if a.o.find[NamePrefix].exists(_.prefix == "lockCommitted") =>
          a.rewriteDefault()

        case a @ Assume(BooleanValue(false)) =>
          implicit val o: Origin = a.o
          methodBlame.top.blame(DeadBranch(a, "assume false"))
          Inhale(ff)
        case i @ Inhale(BooleanValue(false)) =>
          methodBlame.top.blame(DeadBranch(i, "inhale false"))
          i.rewriteDefault()
        case a @ Assume(assn) =>
          appendCheck(a, s"code after assume `${condText(assn)}`")
        case i @ Inhale(res) =>
          appendCheck(i, s"code after inhale `${condText(res)}`")

        case c: SwitchCase[Pre] =>
          implicit val o: Origin = c.o
          val label =
            c match {
              case Case(pattern) =>
                s"switch case (pattern: `${condText(pattern)}`)"
              case DefaultCase() => "switch default case"
            }
          val caseBody = c.rewriteDefault()
          if (justBeforeAssertFalse.contains(true)) { caseBody }
          else {
            val (caseBlame, caseCheck) = makeCheck(c, label)
            Block(Seq(caseBody, currentBlame.having(caseBlame) { caseCheck }))
          }

        case inv: ParInvariant[Pre] => inv.rewrite(blame = dispatch(inv.blame))

        // atomic(inv) inhales inv's invariant the same way lock obj does; treat it
        // the same way so re-entrant/nested atomic on an already-held invariant
        // (a permission duplication, same shape as a double lock) is caught.
        case atomic @ ParAtomic(_, body) =>
          implicit val o: Origin = atomic.o
          atomic.rewrite(
            blame = dispatch(atomic.blame),
            content = instrumentBody(atomic, "atomic block body", body),
          )

        case other => other.rewriteDefault()
      }

  override def dispatch(node: ParRegion[Pre]): ParRegion[Post] =
    if (methodBlame.topOption.isEmpty || !doCheck)
      node.rewriteDefault()
    else
      node match {
        case block @ ParBlock(_, _, _, _, _, content) =>
          implicit val o: Origin = block.o
          // par block creates a fresh scope with the range constraint
          block.rewrite(
            blame = dispatch(block.blame),
            content = instrumentBody(block, "parallel block body", content),
          )
        case other => other.rewriteDefault()
      }
}
