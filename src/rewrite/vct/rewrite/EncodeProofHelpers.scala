package vct.col.rewrite

import vct.col.ast._
import vct.col.origin._
import vct.col.util.AstBuildHelpers._

case object EncodeProofHelpers extends RewriterBuilderArg[Boolean] {
  override def key: String = "proofHelpers"
  override def desc: String =
    "Encode statements framed with FramedProof, and indeterminate integers."

  private def Once: Origin =
    Origin(Seq(PreferredName(Seq("once")), LabelContext("frame while")))

  private def Indet: Origin =
    Origin(
      Seq(PreferredName(Seq("indet")), LabelContext("indeterminate branch"))
    )

  private def Before: Origin =
    Origin(Seq(PreferredName(Seq("beforeFrame")), LabelContext("before frame")))

  private def BeforeVar(preferredName: String): Origin =
    Origin(
      Seq(PreferredName(Seq(preferredName)), LabelContext("frame forperm"))
    )

  case class FramedProofLoopInvariantFailed(proof: FramedProof[_])
      extends Blame[LoopInvariantFailure] {
    override def blame(error: LoopInvariantFailure): Unit =
      error match {
        case LoopInvariantNotEstablished(failure, _) =>
          proof.blame.blame(FramedProofPreFailed(failure, proof))
        case LoopInvariantNotMaintained(failure, _) =>
          proof.blame.blame(FramedProofPostFailed(failure, proof))
        case LoopTerminationMeasureFailed(_) =>
          PanicBlame("There is no termination measure here").blame(error)
      }
  }

  /** The body of the proof keeps the values from before the proof. When the
    * permissions of the precondition cannot be related to those before the
    * proof (e.g. a quantifier without a trigger), the precondition fails.
    */
  case class FramedProofValuesFailed(proof: FramedProof[_])
      extends Blame[InsufficientPermission] {
    override def blame(error: InsufficientPermission): Unit =
      proof.blame.blame(
        FramedProofPreFailed(InsufficientPermissionToExhale(proof.pre), proof)
      )
  }
}

case class EncodeProofHelpers[Pre <: Generation](
    inferHeapContextIntoFrame: Boolean = true
) extends Rewriter[Pre] {
  import vct.col.rewrite.EncodeProofHelpers._

  override def dispatch(stat: Statement[Pre]): Statement[Post] =
    stat match {
      case proof @ FramedProof(pre, body, post) =>
        implicit val o: Origin = stat.o

        val beforeLabel = new LabelDecl[Post]()(Before)
        val locValue = new Variable[Post](TAnyValue())(BeforeVar("x"))
        val allLocationsSame =
          ForPermWithValue(
            locValue,
            locValue.get ===
              Old(locValue.get, Some(beforeLabel.ref))(PanicBlame(
                "loop body reached after label before it"
              )),
          )(FramedProofValuesFailed(proof))
        val allLocationsSameOnInhale =
          if (inferHeapContextIntoFrame)
            PolarityDependent(allLocationsSame, tt)
          else
            tt[Post]

        val once = new Variable[Post](TBool())(Once)
        val loop = Loop(
          init = assignLocal(once.get, tt),
          cond = once.get,
          update = assignLocal(once.get, ff),
          contract =
            LoopInvariant(
              (once.get ==> (dispatch(pre) &* allLocationsSameOnInhale)) &*
                (!once.get ==> dispatch(post)),
              Some(DecreasesClauseNoRecursion[Post]()),
            )(FramedProofLoopInvariantFailed(proof)),
          body = dispatch(body),
        )

        Scope(
          Seq(once),
          Block(Seq(
            Label(
              beforeLabel,
              Block(Nil),
              LoopInvariant(tt, None)(TrueSatisfiable),
            ),
            loop,
          )),
        )

      case IndetBranch(branches) =>
        // PB: note that if branches == Nil, this is the same as `inhale false`. This is intended.
        implicit val o: Origin = stat.o
        val v = new Variable[Post](TInt())(Indet)
        Scope(
          Seq(v),
          Block(Seq(
            Inhale(v.get >= const(0)),
            Inhale(v.get < const(branches.size)),
            branches match {
              case Nil => Block(Nil)
              case branches =>
                Branch(branches.zipWithIndex.map { case (arm, no) =>
                  (v.get === const(no), dispatch(arm))
                })
            },
          )),
        )

      case other => super.dispatch(other)
    }
}
