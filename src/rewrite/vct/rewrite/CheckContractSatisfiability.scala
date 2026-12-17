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
  NontrivialUnsatisfiable,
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
          contract.blame.blame(NontrivialUnsatisfiable(contract))
      }
  }

  case class AssertPassedPostconditionUnsatisfiable(
      contract: ApplicableContract[_],
      applicable: ContractApplicable[_],
  ) extends Blame[ExpectedErrorFailure] {
    override def blame(error: ExpectedErrorFailure): Unit =
      error match {
        case _: ExpectedErrorTrippedTwice =>
        case ExpectedErrorNotTripped(_) =>
          applicable.blame.blame(NontrivialPostconditionUnsatisfiable(contract))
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
      case p: Procedure[Pre] => Some(p.returnType).filterNot(_ == TVoid[Pre]())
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
          AssertPassedPostconditionUnsatisfiable(contract, applicable),
        )
        val onlyAssertBlame = FilterExpectedErrorBlame(
          PanicBlame("A boolean assert can only report assertFailed:false"),
          err,
        )
        expectedErrors.top += err
        variables.scope {
          localHeapVariables.scope {
            globalDeclarations.declare(procedure(
              blame = PanicBlame(
                "The postcondition of a method checking post-sat is empty"
              ),
              contractBlame = UnsafeDontCare.Satisfiability(
                "the precondition of a check-post-sat method is only there to check it."
              ),
              // Like checkSatisfiability: if the precondition is not
              // well-formed, the procedure stops before the assert. That must
              // not count as "assert passed", so it trips the expected error.
              requires = UnitAccountedPredicate(
                wellFormednessBlame.having(NotWellFormedIgnoreCheckSat(err)) {
                  dispatch(precond)
                }
              ),
              typeArgs = variables.dispatch(ts.keys),
              args = variables
                .dispatch(in.keys ++ inForOut.keys.map(_._1).toSeq),
              body = Some(Scope[Post](
                Nil,
                Block(Seq(
                  Exhale(
                    wellFormednessBlame
                      .having(NotWellFormedIgnoreCheckSat(err)) {
                        dispatch(precond)
                      }
                  )(PanicBlame(
                    "Exhaling just inhaled precondition should not fail"
                  )),
                  Inhale(
                    wellFormednessBlame
                      .having(NotWellFormedIgnoreCheckSat(err)) {
                        dispatch(extracted)
                      }
                  ),
                  Assert(ff)(onlyAssertBlame),
                )),
              )),
            ))
          }
        }
    }
  }

  def checkSatisfiability(
      contract: ApplicableContract[Pre],
      applicable: ContractApplicable[Pre],
  ): Unit = {
    implicit val origin: Origin = applicable.o.where(prefix = "checksat")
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
        val onlyAssertBlame = FilterExpectedErrorBlame(
          PanicBlame("A boolean assert can only report assertFailed:false"),
          err,
        )
        expectedErrors.top += err
        val extractObj = Extract[Pre]()
        val (result, extractObj.Data(ts, in, inForOut, _, _, _)) =
          try { (extractObj.extract(pred), extractObj.finish()) }
          catch { case _: GenericsNotSupported => return }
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
              args = variables
                .dispatch(in.keys ++ inForOut.keys.map(_._1).toSeq),
              body = Some(Scope[Post](Nil, Assert(ff)(onlyAssertBlame))),
            ))
          }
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

  override def dispatch(
      contract: ApplicableContract[Pre]
  ): ApplicableContract[Post] = {
    if (doCheck) {
      currentApplicable.topOption.foreach(app => {

        checkSatisfiability(contract, app)
        checkPostcondition(contract, app)
      })
    }
    super.dispatch(contract)
  }
}
