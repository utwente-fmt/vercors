package vct.rewrite

import hre.util.ScopedStack
import vct.col.ast._
import vct.col.origin._
import vct.col.ref.Ref
import vct.col.rewrite.{Generation, Rewriter, RewriterBuilder}
import vct.col.util.AstBuildHelpers._
import vct.rewrite.util.BarrierUniformity

import scala.collection.mutable

case object CheckParBlocks extends RewriterBuilder {
  override def key: String = "checkParBlocks"
  override def desc: String =
    "Check that the threads of a parallel block do the same at its barriers, and let a return end a thread."

  private case class OwnClauseFailed(barrier: ParBarrier[_])
      extends Blame[AssertFailed] {
    override def blame(error: AssertFailed): Unit =
      barrier.blame.blame(ParBarrierNotEstablished(error.failure, barrier))
  }
}

/** Checks of parallel blocks (also of GPU kernels, which are parallel blocks
  * here) that [[vct.col.rewrite.ParBlockEncoder]] needs to be sound:
  *
  *   - All threads reach the same barriers, and the contract of a barrier means
  *     the same for all of them (see [[BarrierUniformity]]).
  *   - A return in a block ends the thread. As a jump out of the method, it
  *     would skip the proof that the thread satisfies its postcondition.
  */
case class CheckParBlocks[Pre <: Generation]() extends Rewriter[Pre] {
  import CheckParBlocks._

  // The contracts of barriers, where locals of the thread are replaced
  private val contracts
      : mutable.Map[Node[Pre], BarrierUniformity.Contract[Pre]] = mutable.Map()

  // The end of the current thread
  private val returnTarget: ScopedStack[LabelDecl[Post]] = ScopedStack()

  private def check(block: ParBlock[Pre]): Unit = {
    val indices = block.iters.map(_.variable).toSet
    val uniformity =
      new BarrierUniformity[Pre](
        block.content,
        {
          case b @ ParBarrier(Ref(decl), _, _, _, _) if decl == block.decl =>
            Some((b.requires, b.ensures))
          case _ => None
        },
        {
          case Local(Ref(v)) => indices.contains(v)
          case _ => false
        },
      )
    contracts ++= uniformity.contracts
  }

  private def isThreadEnd(stat: Node[Pre]): Boolean =
    stat match {
      case Return(result) => result.t == TVoid[Pre]()
      case _ => false
    }

  private def threadBody(body: Statement[Pre]): Statement[Post] =
    if (body.collectFirst { case r if isThreadEnd(r) => r }.isEmpty)
      dispatch(body)
    else {
      implicit val o: Origin = body.o
      val end = new LabelDecl[Post]()(o.where(name = "end_of_thread"))
      Block(Seq(
        returnTarget.having(end) { dispatch(body) },
        Label[Post](
          end,
          Block(Nil),
          LoopInvariant(tt, None)(PanicBlame("There is no loop.")),
        ),
      ))
    }

  override def dispatch(region: ParRegion[Pre]): ParRegion[Post] =
    region match {
      case block: ParBlock[Pre] =>
        check(block)
        block.rewrite(content = threadBody(block.content))
      case other => other.rewriteDefault()
    }

  override def dispatch(stat: Statement[Pre]): Statement[Post] =
    stat match {
      // The end of an extracted body is in the body itself
      case proof: FramedProof[Pre] if returnTarget.nonEmpty =>
        proof.rewrite(body = threadBody(proof.body))
      case ret if returnTarget.nonEmpty && isThreadEnd(ret) =>
        Goto[Post](returnTarget.top.ref)(ret.o)
      // The clauses about locals of the thread hold for the thread itself:
      // they are not part of the check of the barrier for all threads.
      case barrier: ParBarrier[Pre] if contracts.contains(barrier) =>
        implicit val o: Origin = barrier.o
        val contract = contracts(barrier)
        val shared = barrier.rewrite(
          requires = dispatch(contract.requires),
          ensures = dispatch(contract.ensures),
        )
        if (contract.assertBefore.isEmpty)
          shared
        else
          Block(
            contract.assertBefore
              .map(e => Assert(dispatch(e))(OwnClauseFailed(barrier))) ++
              (shared +: contract.keptAfter.map(e => Inhale(dispatch(e))))
          )
      case other => other.rewriteDefault()
    }
}
