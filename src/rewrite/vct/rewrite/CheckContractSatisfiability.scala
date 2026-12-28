package vct.col.rewrite

import hre.util.ScopedStack
import vct.col.ast._
import vct.col.origin.{
  Blame,
  ExpectedError,
  ExpectedErrorFailure,
  ExpectedErrorNotTripped,
  ExpectedErrorTrippedTwice,
  FilterExpectedErrorBlame,
  NontrivialPostconditionUnsatisfiable,
  NontrivialPreconditionUnsatisfiable,
  Origin,
  PanicBlame,
  UnsafeDontCare,
  VerificationFailure,
}
import vct.col.rewrite.util.Extract
import vct.col.rewrite.util.Extract.GenericsNotSupported
import vct.col.util.AstBuildHelpers.{
  ff,
  foldStar,
  procedure,
  unfoldPredicate,
  unfoldStar,
}
import vct.col.util.Substitute

import scala.collection.mutable.ArrayBuffer

case object CheckContractSatisfiability extends RewriterBuilderArg[Boolean] {
  override def key: String = "checkSat"
  override def desc: String =
    "Prove that contracts are not internally contradictory (i.e. unsatisfiable) for methods and other contract bearers, " +
      "except for the contract `false`."

  case class AssertPassedNontrivialUnsatisfiable(
      contract: ApplicableContract[_]
  ) extends Blame[ExpectedErrorFailure] {
    override def blame(error: ExpectedErrorFailure): Unit =
      error match {
        case _: ExpectedErrorTrippedTwice =>
        // Ignore: Carbon may report the assert failed, even when the contract is not well-formed.
        case ExpectedErrorNotTripped(_) =>
          contract.blame.blame(NontrivialPreconditionUnsatisfiable(contract))
      }
  }

  case class AssertPassedFramedNontrivialUnsatisfiable(frame: FramedProof[_])
      extends Blame[ExpectedErrorFailure] {
    override def blame(error: ExpectedErrorFailure): Unit =
      error match {
        case _: ExpectedErrorTrippedTwice =>
        // Ignore: Carbon may report the assert failed, even when the contract is not well-formed.
        case ExpectedErrorNotTripped(_) =>
          frame.blame.blame(NontrivialPreconditionUnsatisfiable(frame))
      }
  }

  case class AssertPassedPostconditionUnsatisfiable(
      contract: ApplicableContract[_]
  ) extends Blame[ExpectedErrorFailure] {
    override def blame(error: ExpectedErrorFailure): Unit =
      error match {
        case _: ExpectedErrorTrippedTwice =>
        case ExpectedErrorNotTripped(_) =>
          contract.blame.blame(NontrivialPostconditionUnsatisfiable(contract))
      }
  }

  case class AssertPassedFramedPostconditionUnsatisfiable(
      framed: FramedProof[_]
  ) extends Blame[ExpectedErrorFailure] {
    override def blame(error: ExpectedErrorFailure): Unit =
      error match {
        case _: ExpectedErrorTrippedTwice =>
        case ExpectedErrorNotTripped(_) =>
          framed.blame.blame(NontrivialPostconditionUnsatisfiable(framed))
      }
  }

  case class NotWellFormedIgnoreCheckSat(err: ExpectedError)
      extends Blame[VerificationFailure] {
    override def blame(error: VerificationFailure): Unit = err.trip(error)
  }
}

case class CheckContractSatisfiability[Pre <: Generation](
    doCheck: Boolean = true
) extends Rewriter[Pre] {
  import CheckContractSatisfiability._

  val expectedErrors: ScopedStack[ArrayBuffer[ExpectedError]] =
    ScopedStack[ArrayBuffer[ExpectedError]]()
  val wellFormednessBlame: ScopedStack[Blame[VerificationFailure]] =
    ScopedStack()
  val currentApplicable: ScopedStack[ContractApplicable[Pre]] = ScopedStack()

  private def returnTypeOf(ca: ContractApplicable[Pre]): Option[Type[Pre]] =
    ca match {
      case p: AbstractMethod[Pre] =>
        Some(p.returnType).filterNot(_ == TVoid[Pre]())
      case f: AbstractFunction[Pre] => Some(f.returnType)
      case _ => None
    }

  private def hasUnsupportedExpression(e: Expr[Pre]): Boolean =
    e match {
      case AutoValue(_) => true
      case _ =>
        e.subnodes.exists {
          case inner: Expr[Pre] => hasUnsupportedExpression(inner)
          case _ => false
        }
    }

  override def dispatch[T <: VerificationFailure](blame: Blame[T]): Blame[T] =
    wellFormednessBlame.topOption.getOrElse(blame)

  def splitAccountedPredicate(pred: AccountedPredicate[Pre]): Seq[Expr[Pre]] =
    pred match {
      case UnitAccountedPredicate(pred) => unfoldStar(pred)
      case SplitAccountedPredicate(left, right) =>
        splitAccountedPredicate(left) ++ splitAccountedPredicate(right)
    }

  private def substituteResult(
      expr: Expr[Pre],
      applicable: ContractApplicable[Pre],
      resultVar: Variable[Pre],
  )(implicit o: Origin): Expr[Pre] =
    Substitute[Pre](Map(
      Result[Pre](applicable.ref)(o) -> Local[Pre](resultVar.ref)(o)
    )).dispatch(expr)

  def checkPostcondition(
      contract: ApplicableContract[Pre],
      applicable: ContractApplicable[Pre],
  ): Unit = {
    implicit val origin: Origin = applicable.o.where(prefix = "checkPostSat")

    val ensuresPred = unfoldPredicate(contract.ensures).reduce[Expr[Pre]] {
      case (e1 @ BooleanValue(false), _) => e1
      case (_, e2 @ BooleanValue(false)) => e2
      case (BooleanValue(true), e2) => e2
      case (e1, BooleanValue(true)) => e1
      case (e1, e2) => Star(e1, e2)(e1.o)
    }
    if (hasUnsupportedExpression(ensuresPred))
      return
    ensuresPred match {
      case BooleanValue(
            false
          ) => // trivially false postcondition — skip (already always an error)
      case BooleanValue(true) => // trivially true — nothing to check
      case _ =>
        val postPredAfterResult =
          returnTypeOf(applicable) match {
            case Some(rt) =>
              val v = new Variable[Pre](rt)(origin.where(name = "result"))
              substituteResult(ensuresPred, applicable, v)
            case None => ensuresPred
          }

        val combined = postPredAfterResult

        val extractObj = Extract[Pre]()
        val (extracted, precond, extractObj.Data(ts, in, inForOut, _, _, _)) =
          try {
            (
              extractObj.extract(combined),
              extractObj.extract(foldStar(unfoldPredicate(contract.requires))),
              extractObj.finish(),
            )
          } catch { case _: GenericsNotSupported => return }
        if (hasUnsupportedExpression(precond))
          return

        val err = ExpectedError(
          "assertFailed:false",
          origin,
          AssertPassedPostconditionUnsatisfiable(contract),
        )
        declarePostconditionCheck(
          err,
          precond,
          ts.keys,
          in.keys ++ inForOut.keys.map(_._1).toSeq,
          extracted,
        )
    }
  }

  def checkPrecondition(
      contract: ApplicableContract[Pre],
      applicable: ContractApplicable[Pre],
  ): Unit = {
    implicit val origin: Origin = applicable.o.where(prefix = "checkPreSat")
    foldStar(splitAccountedPredicate(contract.requires)) match {
      case BooleanValue(false) =>
      // Assume the contract is not intended to be satisfiable
      case pred =>
        if (hasUnsupportedExpression(pred))
          return
        val err = ExpectedError(
          "assertFailed:false",
          origin,
          AssertPassedNontrivialUnsatisfiable(contract),
        )
        declarePreconditionCheck(err, pred)
    }
  }

  def checkPostcondition(frame: FramedProof[Pre]): Unit = {
    implicit val origin: Origin = frame.o.where(prefix = "checkPostSat")

    val ensuresPred = unfoldStar(frame.post).reduceOption[Expr[Pre]] {
      case (e1 @ BooleanValue(false), _) => e1
      case (_, e2 @ BooleanValue(false)) => e2
      case (BooleanValue(true), e2) => e2
      case (e1, BooleanValue(true)) => e1
      case (e1, e2) => Star(e1, e2)(e1.o)
    }.getOrElse(BooleanValue[Pre](true))
    if (hasUnsupportedExpression(ensuresPred))
      return
    ensuresPred match {
      case BooleanValue(
            false
          ) => // trivially false postcondition — skip (already always an error)
      case BooleanValue(true) => // trivially true — nothing to check
      case _ =>
        val extractObj = Extract[Pre]()
        val (extracted, precond, extractObj.Data(ts, in, inForOut, _, _, _)) =
          try {
            (
              extractObj.extract(ensuresPred),
              extractObj.extract(frame.pre),
              extractObj.finish(),
            )
          } catch { case _: GenericsNotSupported => return }
        if (
          hasUnsupportedExpression(precond) ||
          precond.collectFirst { case _: Old[Pre] => () }.isDefined
        )
          return

        val err = ExpectedError(
          "assertFailed:false",
          origin,
          AssertPassedFramedPostconditionUnsatisfiable(frame),
        )
        declarePostconditionCheck(
          err,
          precond,
          ts.keys,
          in.keys ++ inForOut.keys.map(_._1).toSeq,
          extracted,
        )
    }
  }

  def checkPrecondition(frame: FramedProof[Pre]): Unit = {
    implicit val origin: Origin = frame.o.where(prefix = "checkPreSat")
    frame.pre match {
      case BooleanValue(false) =>
      // Assume the contract is not intended to be satisfiable
      case pred =>
        if (
          hasUnsupportedExpression(pred) ||
          pred.collectFirst { case _: Old[Pre] => () }.isDefined
        )
          return
        val err = ExpectedError(
          "assertFailed:false",
          origin,
          AssertPassedFramedNontrivialUnsatisfiable(frame),
        )
        declarePreconditionCheck(err, pred)
    }
  }

  def declarePreconditionCheck(err: ExpectedError, pred: Expr[Pre])(
      implicit o: Origin
  ): Unit = {
    val onlyAssertBlame = FilterExpectedErrorBlame(
      PanicBlame("A boolean assert can only report assertFailed:false"),
      err,
    )
    val extractObj = Extract[Pre]()
    val (result, extractObj.Data(ts, in, inForOut, _, _, _)) =
      try { (extractObj.extract(pred), extractObj.finish()) }
      catch { case _: GenericsNotSupported => return }
    expectedErrors.top += err
    variables.scope {
      localHeapVariables.scope {
        globalDeclarations.declare(procedure(
          blame = PanicBlame(
            "The postcondition of a method checking satisfiability is empty"
          ),
          contractBlame = UnsafeDontCare.Satisfiability(
            "the precondition of a check-sat method is only there to check it."
          ),
          requires =
            UnitAccountedPredicate(
              wellFormednessBlame.having(NotWellFormedIgnoreCheckSat(err)) {
                dispatch(result)
              }
            )(result.o),
          typeArgs = variables.dispatch(ts.keys),
          args = variables.dispatch(in.keys ++ inForOut.keys.map(_._1).toSeq),
          body = Some(Scope[Post](Nil, Assert(ff)(onlyAssertBlame))),
        ))
      }
    }
  }

  def declarePostconditionCheck(
      err: ExpectedError,
      precond: Expr[Pre],
      ts: Iterable[Variable[Pre]],
      in: Iterable[Variable[Pre]],
      extracted: Expr[Pre],
  )(implicit o: Origin): Unit = {
    val onlyAssertBlame = FilterExpectedErrorBlame(
      PanicBlame("A boolean assert can only report assertFailed:false"),
      err,
    )
    expectedErrors.top += err
    variables.scope {
      localHeapVariables.scope {
        globalDeclarations.declare(
          wellFormednessBlame.having(NotWellFormedIgnoreCheckSat(err)) {
            procedure(
              blame = PanicBlame(
                "The postcondition of a method checking post-sat is empty"
              ),
              contractBlame = UnsafeDontCare.Satisfiability(
                "the precondition of a check-post-sat method is only there to check it."
              ),
              requires = UnitAccountedPredicate(dispatch(precond)),
              typeArgs = variables.dispatch(ts),
              args = variables.dispatch(in),
              body = Some(Scope[Post](
                Nil,
                Block(Seq(
                  // This can fail like the requires, e.g. when Silicon cannot
                  // prove a quantified permission injective; then the check is
                  // inconclusive, as for a requires that is not well-formed.
                  Exhale(dispatch(precond))(NotWellFormedIgnoreCheckSat(err)),
                  Inhale(dispatch(extracted)),
                  Assert(ff)(onlyAssertBlame),
                )),
              )),
            )
          }
        )
      }
    }
  }

  override def dispatch(verification: Verification[Pre]): Verification[Post] = {
    val (errs, tasks) = expectedErrors.collect {
      verification.tasks.map(dispatch)
    }
    // PB: Important: the expected errors from this pass must appear before other errors, since the absence of an assert
    // failure from this pass may in turn indicate an expected "unsatisfiable" error from an earlier pass.
    Verification(tasks, errs ++ verification.expectedErrors)(verification.o)
  }

  override def dispatch(decl: Declaration[Pre]): Unit =
    decl match {
      case ca: ContractApplicable[Pre] =>
        currentApplicable.having(ca) { super.dispatch(decl) }
      case _ => super.dispatch(decl)
    }

  override def dispatch(stat: Statement[Pre]): Statement[Post] = {
    if (doCheck) {
      stat match {
        case frame: FramedProof[Pre] =>
          checkPrecondition(frame)
          checkPostcondition(frame)
        case _ =>
      }
    }
    super.dispatch(stat)
  }

  override def dispatch(
      contract: ApplicableContract[Pre]
  ): ApplicableContract[Post] = {
    val dontCare =
      contract.blame match {
        case _: UnsafeDontCare[_] => true
        case _ => false
      }
    if (doCheck && !dontCare) {
      currentApplicable.topOption.foreach(app => {

        checkPrecondition(contract, app)
        checkPostcondition(contract, app)
      })
    }
    super.dispatch(contract)
  }
}
