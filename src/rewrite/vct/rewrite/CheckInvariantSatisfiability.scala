package vct.rewrite

import hre.util.ScopedStack
import vct.col.ast._
import vct.col.origin._
import vct.col.rewrite.util.Extract.GenericsNotSupported
import vct.col.rewrite.util.{Extract => ExtractObj}
import vct.col.rewrite.{
  Generation,
  NonLatchingRewriter,
  Rewriter,
  RewriterBuilderArg,
}
import vct.col.util.AstBuildHelpers._

// Checks loop/par invariants are satisfiable: inhale into an isolated FramedProof
// and refute false; a fired refute means unsatisfiable. WD conditions are inhaled
// one statement at a time so each is in scope when the next is checked.
case object CheckInvariantSatisfiability extends RewriterBuilderArg[Boolean] {
  override def key: String = "checkInvSat"
  override def desc: String =
    "Check that loop invariants and parallel invariants are not internally contradictory (i.e. unsatisfiable)."

  trait SkippableBlame {
    var shouldSkip: Boolean = false
  }

  case class LoopInvariantUnsatisfiableBlame(li: LoopInvariant[_])
      extends Blame[RefuteFailed] with SkippableBlame {
    override def blame(error: RefuteFailed): Unit =
      if (!shouldSkip)
        li.blame.blame(LoopInvariantUnsatisfiable(li))
  }

  // ParInvariant's own blame only accepts ParInvariantNotEstablished, so this
  // anchors to the enclosing ContractApplicable instead.
  case class ParInvariantUnsatisfiableBlame(
      parInv: ParInvariant[_],
      anchor: ContractApplicable[_],
  ) extends Blame[RefuteFailed] with SkippableBlame {
    override def blame(error: RefuteFailed): Unit = {
      if (!shouldSkip)
        anchor.blame.blame(ParInvariantUnsatisfiable(parInv))
    }
  }

  // The empty heap here can spuriously flag well-definedness errors that don't
  // occur in the invariant's real position; suppress to avoid a duplicate report.
  case class IgnoreWellformednessInInvSat[T <: VerificationFailure](
      blame: SkippableBlame
  ) extends Blame[T] {
    override def blame(error: T): Unit = blame.shouldSkip = true
  }

  case class RemoveScaleByPar[G]() extends NonLatchingRewriter[G, G] {
    case class SuccOrIdentity()
        extends SuccessorsProviderTrafo[G, G](allScopes) {
      override def postTransform[T <: Declaration[G]](
          pre: Declaration[G],
          post: Option[T],
      ): Option[T] = Some(post.getOrElse(pre.asInstanceOf[T]))
    }

    override def succProvider: SuccessorsProvider[G, G] = SuccOrIdentity()

    override def dispatch(expr: Expr[G]): Expr[G] =
      expr match {
        case ScaleByParBlock(_, inner) => dispatch(inner)
        case other => super.dispatch(other)
      }
  }

}

case class CheckInvariantSatisfiability[Pre <: Generation](
    doCheck: Boolean = true
) extends Rewriter[Pre] {
  import CheckInvariantSatisfiability._

  val wellFormednessBlame: ScopedStack[Blame[VerificationFailure]] =
    ScopedStack()
  val currentApplicable: ScopedStack[ContractApplicable[Pre]] = ScopedStack()

  override def dispatch[T <: VerificationFailure](blame: Blame[T]): Blame[T] =
    wellFormednessBlame.topOption.getOrElse(blame)

  override def dispatch(decl: Declaration[Pre]): Unit =
    decl match {
      case ca: ContractApplicable[Pre] =>
        currentApplicable.having(ca) { super.dispatch(decl) }
      case _ => super.dispatch(decl)
    }

  // Builds the shared isolated-context check: an Extract/FramedProof that inhales
  // the enclosing method's non-heap preconditions, then `inv`, then refutes false.
  private def isolatedSatCheck(
      inv: Expr[Pre],
      blame: Blame[RefuteFailed] with SkippableBlame,
  )(implicit o: Origin): Unit = {
    val pre = foldStar(currentApplicable.topOption.toSeq.map { ca =>
      foldStar(unfoldPredicate(ca.contract.requires))
    })

    val filtered = RemoveScaleByPar[Pre]().dispatch(inv)

    val extractObj = ExtractObj[Pre]()
    val (preExtract, invExtract, extractObj.Data(ts, in, inForOut, _, _, _)) =
      try {
        (
          extractObj.extract(pre),
          extractObj.extract(filtered),
          extractObj.finish(),
        )
      } catch { case _: GenericsNotSupported => return }

    variables.scope {
      localHeapVariables.scope {
        wellFormednessBlame.having(IgnoreWellformednessInInvSat(blame)) {
          globalDeclarations.declare(procedure(
            blame = AbstractApplicable,
            contractBlame = UnsafeDontCare.Satisfiability(
              "This precondition is already checked separately"
            ),
            requires = UnitAccountedPredicate(dispatch(preExtract)),
            typeArgs = variables.dispatch(ts.keys),
            args = variables.dispatch(in.keys ++ inForOut.keys.map(_._1).toSeq),
            body = Some(Scope[Post](
              Nil,
              Block(Seq(
                // This can fail like the requires, e.g. when Silicon cannot
                // prove a quantified permission injective; then the check is
                // inconclusive and skipped.
                Exhale(dispatch(preExtract))(IgnoreWellformednessInInvSat(
                  blame
                )),
                Inhale(dispatch(invExtract)),
                Refute(ff)(blame),
              )),
            )),
          ))
        }
      }
    }
  }

  private def hasOld(inv: Expr[Pre]): Boolean =
    inv.exists { case Old(_, Some(_)) => true }

  override def dispatch(stat: Statement[Pre]): Statement[Post] =
    if (!doCheck)
      super.dispatch(stat)
    else
      stat match {
        // We cannot do smoke checks with labelled old's
        case loop @ Loop(_, _, _, li @ LoopInvariant(inv, _), _)
            if hasOld(inv) =>
          super.dispatch(loop)
        case parInv @ ParInvariant(_, inv, _) if hasOld(inv) =>
          super.dispatch(parInv)
        case loop @ Loop(_, _, _, li @ LoopInvariant(inv, _), _) =>
          implicit val o: Origin = li.o.where(prefix = "checkInvSat")
          isolatedSatCheck(inv, LoopInvariantUnsatisfiableBlame(li))
          super.dispatch(loop)
        case parInv @ ParInvariant(_, inv, _) =>
          currentApplicable.topOption match {
            // No enclosing method to anchor a report to: nothing to check.
            case None =>
            case Some(anchor) =>
              implicit val o: Origin = parInv.o.where(prefix = "checkInvSat")
              isolatedSatCheck(
                inv,
                ParInvariantUnsatisfiableBlame(parInv, anchor),
              )
          }
          super.dispatch(parInv)

        case other => super.dispatch(other)
      }
}
