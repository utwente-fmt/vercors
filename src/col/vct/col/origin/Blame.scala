package vct.col.origin

import com.typesafe.scalalogging.LazyLogging
import vct.col.ast._
import vct.result.{Message, VerificationError}
import vct.result.VerificationError.{SystemError, Unreachable, UserError}

sealed trait ContractFailure {
  def code: String
  def node: Node[_]
  def descCompletion: String
  def inlineDescCompletion: String
}

case class ContractFalse(node: Expr[_]) extends ContractFailure {
  override def code: String = "false"
  override def descCompletion: String = "this expression may be false"
  override def inlineDescCompletion: String =
    s"${node.o.inlineContextText} may be false"
}
case class InsufficientPermissionToExhale(node: Expr[_])
    extends ContractFailure {
  override def code: String = "perm"
  override def descCompletion: String =
    "there might not be enough permission to exhale this amount"
  override def inlineDescCompletion: String =
    s"there might be insufficient permission for ${node.o.inlineContextText}"
}
case class NegativePermissionValue(node: Expr[_]) extends ContractFailure {
  override def code: String = "negativePermValue"
  override def descCompletion: String =
    "the amount of permission in this permission predicate may be negative"
  override def inlineDescCompletion: String =
    s"${node.o.inlineContextText} may be a negative permission amount"
}
case class NotWellDefined(node: Node[_], inner: VerificationFailure)
    extends ContractFailure {
  override def code: String = inner.code
  override def descCompletion =
    s"the contract is not well-defined:\n${inner.desc}"
  override def inlineDescCompletion =
    s"in ${node.o.inlineContextText} the contract is not well-defined: ${inner.inlineDesc}"
}

trait VerificationFailure {
  def code: String
  def errUrl: String = s" (https://utwente.nl/vercors#$code)"

  def position: String

  def desc: String = Message.messagesInContext(originsWithMessages: _*)
  def inlineDesc: String

  def originsWithMessages: Seq[(Origin, String)]

  def asTableEntry: TableEntry = TableEntry(position, code, inlineDesc)

  override def toString: String = desc + "\n"
}

object TableEntry {
  def render(entries: Seq[TableEntry]): String = {
    val posWidth = entries.map(_.position.length).max.max("At".length)
    val codeWidth = entries.map(_.code.length).max.max("Code".length)
    val descWidth = entries.map(_.desc.length).max.max("Description".length)

    val result = new StringBuilder

    result.append("At").append(" ".repeat(posWidth - "At".length)).append(" ")
    result.append("Code").append(" ".repeat(codeWidth - "Code".length))
      .append(" ")
    result.append("Description")
      .append(" ".repeat(descWidth - "Description".length)).append("\n")

    result.append("-" * posWidth).append(" ")
    result.append("-" * codeWidth).append(" ")
    result.append("-" * descWidth).append("\n")

    for (entry <- entries) {
      result.append(entry.position)
        .append(" " * (posWidth - entry.position.length)).append(" ")
      result.append(entry.code).append(" " * (codeWidth - entry.code.length))
        .append(" ")
      result.append(entry.desc).append("\n")
    }

    result.toString()
  }
}

case class TableEntry(position: String, code: String, desc: String)

trait NodeVerificationFailure extends VerificationFailure {
  def node: Node[_]

  def descInContext: String
  def inlineDescWithSource(source: String): String

  override def position: String = node.o.shortPositionText
  override def originsWithMessages: Seq[(Origin, String)] =
    Seq((node.o, descInContext))

  override def inlineDesc: String =
    inlineDescWithSource(node.o.inlineContextText)
}

trait WithContractFailure extends VerificationFailure {
  def node: Node[_]
  def failure: ContractFailure

  def baseCode: String
  def descInContext: String
  def inlineDescWithSource(node: String, failure: String): String

  override def position: String = node.o.shortPositionText

  override def code: String = s"$baseCode:${failure.code}"

  override def originsWithMessages: Seq[(Origin, String)] =
    Seq(
      (node.o, descInContext + " ..."),
      (failure.node.o, "... " + failure.descCompletion + errUrl),
    )

  override def inlineDesc: String =
    inlineDescWithSource(node.o.inlineContextText, failure.inlineDescCompletion)
}

sealed trait ExpectedErrorFailure extends VerificationFailure {
  def err: ExpectedError
}

case class ExpectedErrorTrippedTwice(
    err: ExpectedError,
    left: VerificationFailure,
    right: VerificationFailure,
) extends ExpectedErrorFailure {
  override def code: String = "trippedTwice"
  override def position: String = err.errorRegion.shortPositionText
  override def originsWithMessages: Seq[(Origin, String)] =
    Seq((
      err.errorRegion,
      s"The expected error with code `${err.errorCode}` occurred multiple times." +
        errUrl,
    ))
  override def inlineDesc: String =
    s"The expected error with code `${err.errorCode}` occurred multiple times."
}

case class ExpectedErrorNotTripped(err: ExpectedError)
    extends ExpectedErrorFailure {
  override def code: String = "notTripped"
  override def position: String = err.errorRegion.shortPositionText
  override def originsWithMessages: Seq[(Origin, String)] =
    Seq((
      err.errorRegion,
      s"The expected error with code `${err.errorCode}` was not encountered." +
        errUrl,
    ))
  override def inlineDesc: String =
    s"The expected error with code `${err.errorCode}` was not encountered."
}

/** A failure of an atomic update in an expression (`atomicAdd` in CUDA): the
  * assignment, or maintaining the kernel invariant.
  */
sealed trait GpgpuAtomicUpdateFailure extends VerificationFailure
sealed trait AssignFailed
    extends NodeVerificationFailure with GpgpuAtomicUpdateFailure

case class AssignFieldFailed(node: SilverFieldAssign[_])
    extends AssignFailed with NodeVerificationFailure {
  override def code: String = "assignFieldFailed"
  override def descInContext: String =
    "Insufficient permission to assign to field."
  override def inlineDescWithSource(source: String): String =
    s"Insufficient permission for assignment `$source`."
}

case class AssignSuchThatFailed(node: Node[_])
    extends AssignFailed with NodeVerificationFailure {
  override def code: String = "assignSuchThatFailed"
  override def descInContext: String =
    "There might not exist a value for this condition"
  override def inlineDescWithSource(source: String): String =
    s"There might not exist a value for this condition `$source`."
}

case class CopyClassFailed(node: Node[_], clazz: ByValueClass[_], field: String)
    extends PointerDerefError
    with InvocationFailure
    with NodeVerificationFailure {
  override def code: String = "copyClassFailed"
  override def descInContext: String =
    s"Insufficient read permission for field '$field' to copy ${clazz.o
        .find[TypeName].map(_.name).getOrElse("class")}."
  override def inlineDescWithSource(source: String): String =
    s"Insufficient permission for assignment `$source`."
}

case class CopyClassFailedBeforeCall(
    node: Node[_],
    clazz: ByValueClass[_],
    field: String,
) extends PointerDerefError
    with InvocationFailure
    with NodeVerificationFailure {
  override def code: String = "copyClassFailedBeforeCall"
  override def descInContext: String =
    s"Insufficient read permission for field '$field' to copy ${clazz.o
        .find[TypeName].map(_.name).getOrElse("class")} before call."
  override def inlineDescWithSource(source: String): String =
    s"Insufficient permission for call `$source`."
}

case class InvocationBlameAdapter(blame: Blame[InvocationFailure])
    extends Blame[PointerDerefError] {
  override def blame(error: PointerDerefError) =
    error match {
      case e @ CopyClassFailed(_, _, _) => blame.blame(e)
      case e @ CopyClassFailedBeforeCall(_, _, _) => blame.blame(e)
      case _ => ???
    }
}

case class TypeSizeMayBeZero(node: CCast[_])
    extends FrontendInvocationError with NodeVerificationFailure {
  override def code: String = "typeSizeZero"
  override def descInContext: String =
    s"The size of '${node.castType}' may be zero"
  override def inlineDescWithSource(source: String): String =
    s"The size of '${node.castType}' may be zero for cast `$source`"
}

case class LaunchDimensionPermission(node: Node[_])
    extends FrontendInvocationError with NodeVerificationFailure {
  override def code: String = "launchDimensionPerm"
  override def descInContext: String =
    "There may be insufficient permission to read the grid or block of this launch. (Hint: a dim3 is on the heap, so a loop invariant has to keep its permission and values, e.g. Perm(grid, write) ** grid.x == 4.)"
  override def inlineDescWithSource(source: String): String =
    s"There may be insufficient permission to read the grid or block of `$source`."
}

case class SharedMemTypeSizeMayBeZero(node: Node[_], elementType: Type[_])
    extends FrontendInvocationError with NodeVerificationFailure {
  override def code: String = "typeSizeZero"
  override def descInContext: String =
    s"The size of '$elementType' may be zero, so the number of dynamic shared memory elements cannot be determined"
  override def inlineDescWithSource(source: String): String =
    s"The size of '$elementType' may be zero for the dynamic shared memory of `$source`"
}

case class AssertFailed(failure: ContractFailure, node: Node[_])
    extends WithContractFailure {
  override def baseCode: String = "assertFailed"
  override def descInContext: String = "Assertion may not hold, since"
  override def inlineDescWithSource(node: String, failure: String): String =
    s"Assertion `$node` may fail, since $failure."
}
case class RefuteFailed(node: Refute[_]) extends NodeVerificationFailure {
  override def code: String = "refuteFailed"
  override def descInContext: String =
    "Assertion holds in all cases where it is reachable."
  override def inlineDescWithSource(source: String): String =
    s"Assertion `$source` holds in all cases where it is reachable."
}
case class ExhaleFailed(failure: ContractFailure, node: Exhale[_])
    extends WithContractFailure {
  override def baseCode: String = "exhaleFailed"
  override def descInContext: String = "Exhale may fail, since"
  override def inlineDescWithSource(node: String, failure: String): String =
    s"`$node` may fail, since $failure."
}
sealed trait UnfoldFailure extends VerificationFailure
case class UnfoldFailed(node: Node[_])
    extends UnfoldFailure with NodeVerificationFailure {
  override def code: String = "unfoldFailed"
  override def descInContext: String = "Unfold may fail"
  override def inlineDescWithSource(source: String): String =
    s"`$source` may fail"
}
case class UnfoldInlineFailed(failure: ContractFailure, node: Node[_])
    extends UnfoldFailure with WithContractFailure {
  override def baseCode: String = "unfoldFailed"
  override def descInContext: String = "Unfold may fail"
  override def inlineDescWithSource(node: String, failure: String): String =
    s"`$node` may fail, because it is inline and $failure"
}
case class FoldFailed(failure: ContractFailure, node: Fold[_])
    extends WithContractFailure {
  override def baseCode: String = "foldFailed"
  override def descInContext: String = "Fold may fail, since"
  override def inlineDescWithSource(node: String, failure: String): String =
    s"`$node` may fail, since $failure."
}
trait PackageFailure extends VerificationFailure
case class PackageThrows(node: WandPackage[_])
    extends PackageFailure with NodeVerificationFailure {
  override def code: String = "packageThrows"
  override def descInContext: String = "Package proof may throw an exception"
  override def inlineDescWithSource(source: String): String =
    s"`$node` may throw an exception."
}
case class PackageFailed(failure: ContractFailure, node: WandPackage[_])
    extends PackageFailure with WithContractFailure {
  override def baseCode: String = "packageFailed"
  override def descInContext: String = "Package statement may fail, since"
  override def inlineDescWithSource(node: String, failure: String): String =
    s"`$node` may fail, since $failure."
}
case class WandApplyFailed(failure: ContractFailure, node: WandApply[_])
    extends WithContractFailure {
  override def baseCode: String = "applyFailed"
  override def descInContext: String = "Wand apply may fail, since"
  override def inlineDescWithSource(node: String, failure: String): String =
    s"`$node` may fail, since $failure."
}
case class SendFailed(failure: ContractFailure, node: Send[_])
    extends WithContractFailure {
  override def baseCode: String = "sendFailed"
  override def descInContext: String = "Send may fail, since"
  override def inlineDescWithSource(node: String, failure: String): String =
    s"`$node` may fail, since $failure."
}
sealed trait FramedProofFailure extends VerificationFailure
case class FramedProofPreFailed(failure: ContractFailure, node: FramedProof[_])
    extends FramedProofFailure with WithContractFailure {
  override def baseCode: String = "framePre"
  override def descInContext: String =
    "Precondition of framed statement may fail, since"
  override def inlineDescWithSource(node: String, failure: String): String =
    s"Precondition of `$node` may fail, since $failure."
}
case class FramedProofPostFailed(failure: ContractFailure, node: FramedProof[_])
    extends FramedProofFailure with WithContractFailure {
  override def baseCode: String = "framePost"
  override def descInContext: String =
    "Postcondition of framed statement may fail, since"
  override def inlineDescWithSource(node: String, failure: String): String =
    s"Postcondition of `$node` may fail, since $failure."
}

sealed trait AccountedDirection
case object FailLeft extends AccountedDirection
case object FailRight extends AccountedDirection

sealed trait FrontendInvocationError extends VerificationFailure
case class StreamUsesLocal(node: Node[_], local: Node[_])
    extends FrontendInvocationError {
  override def code: String = "streamUsesLocal"
  override def position: String = node.o.shortPositionText
  override def originsWithMessages: Seq[(Origin, String)] =
    Seq(
      local.o -> "This local goes out of scope at the end of its block, ...",
      node.o ->
        "... but a stream may still use it then, since it was given to the stream here. Synchronise with the stream before the end of the block.",
    )
  override def inlineDesc: String =
    s"A stream may still use `${local.o.inlineContextText}` when it goes out of scope, since it is given to a stream at `${node.o.inlineContextText}`."
}
sealed trait InstanceInvocationFailure extends FrontendInvocationError
case class InstanceNull(node: InvokingNode[_])
    extends InstanceInvocationFailure with NodeVerificationFailure {
  override def code: String = "invocationObjectNull"
  override def descInContext: String =
    "The object for this invocation may be null."
  override def inlineDescWithSource(source: String): String =
    s"The object in the invocation `$source` may be null"
}

/** A C++ member function may be called on a null pointer. */
case class MemberFunctionOnNull(node: Node[_])
    extends FrontendInvocationError with NodeVerificationFailure {
  override def code: String = "memberFunctionOnNull"
  override def descInContext: String =
    "This member function may be called on a null pointer."
  override def inlineDescWithSource(source: String): String =
    s"The member function in `$source` may be called on a null pointer"
}

sealed trait InvocationFailure extends InstanceInvocationFailure
case class PreconditionFailed(
    path: Seq[AccountedDirection],
    failure: ContractFailure,
    node: InvokingNode[_],
) extends InvocationFailure with WithContractFailure {
  override def baseCode: String = "preFailed"
  override def descInContext: String = "Precondition may not hold, since"
  override def inlineDescWithSource(node: String, failure: String): String =
    s"Precondition of `$node` may not hold, since $failure."
}
case class ContextEverywhereFailedInPre(
    failure: ContractFailure,
    node: InvokingNode[_],
) extends InvocationFailure with WithContractFailure {
  override def baseCode: String = "contextPreFailed"
  override def descInContext: String =
    "Context may not hold in precondition, since"
  override def inlineDescWithSource(node: String, failure: String): String =
    s"Context of `$node` may not hold in the precondition, since $failure."
}

case class MismatchedArrayDimension(
    node: InvokingNode[_],
    dimension: Expr[_],
    v: Variable[_],
) extends InvocationFailure {
  override def code: String = "arrayDimension"

  override def position: String = node.o.shortPositionText

  override def originsWithMessages: Seq[(Origin, String)] =
    Seq(
      (node.o, "Call to applicable may fail, because ..."),
      (
        dimension.o,
        s"... this dimension might not match expected type ${v.t}$errUrl",
      ),
    )

  override def inlineDesc: String =
    s"Call ${node.o.inlineContextText} might fail because `${dimension.o
        .inlineContextText}` may not match type ${v.t}"
}

case class SYCLItemMethodPreconditionFailed(node: InvokingNode[_])
    extends NodeVerificationFailure with FrontendInvocationError {
  override def code: String = "syclItemMethodPreFailed"
  override def position: String = node.o.shortPositionText
  override def descInContext: String =
    "The dimension parameter should be greater or equal to zero and smaller than the number of dimensions in the (nd_)item."
  override def inlineDescWithSource(source: String): String =
    s"The dimension parameter `$source` should be greater or equal to zero and smaller than the number of dimensions in the (nd_)item."
}

sealed trait CallableFailure
    extends ConstructorFailure with JavaConstructorFailure
sealed trait ContractedFailure
    extends CallableFailure with ChoreographyFailure with ChorRunFailure
case class PostconditionFailed(
    path: Seq[AccountedDirection],
    failure: ContractFailure,
    node: ContractApplicable[_],
) extends ContractedFailure with WithContractFailure {
  override def baseCode: String = "postFailed"
  override def descInContext: String = "Postcondition may not hold, since"
  override def inlineDescWithSource(node: String, failure: String): String =
    s"Postcondition of `$node` may not hold, since $failure."
}

sealed trait TerminationMeasureFailed extends ContractedFailure

case class DecreaseTerminationMeasureFailed(
    applicable: ContractApplicable[_],
    apply: InvokingNode[_],
    measure: DecreasesClause[_],
) extends TerminationMeasureFailed {
  override def code: String = "decreasesFailed"
  override def position: String = measure.o.shortPositionText
  override def inlineDesc: String =
    s"${apply.o.inlineContextText} may not terminate, since `${measure.o.inlineContextText}` is not decreased or not bounded"

  override def originsWithMessages: Seq[(Origin, String)] =
    Seq(
      applicable.o -> "Applicable may not terminate, since ...",
      apply.o -> "... from this invocation ...",
      measure.o -> "... this measure may not be bounded, or may not decrease.",
    )
}

case class DecreaseTerminationMeasureFailedDueToWhile(node: Loop[_])
    extends LoopInvariantFailure with NodeVerificationFailure {
  override def code: String = "loopTerminationFailed"
  override def position: String = node.o.shortPositionText
  override def descInContext: String =
    "Loop may not terminate, since no decrease clause is given"
  override def inlineDescWithSource(source: String): String =
    s"Loop may not terminate, since ${node.o.inlineContextText} is not proven to be decreasing with a decrease clause"
}

case class CallTerminationMeasureFailed(
    apply: InvokingNode[_],
    calledMethod: ContractApplicable[_],
) extends TerminationMeasureFailed {
  override def code: String = "callDecreasesFailed"
  override def position: String = calledMethod.o.shortPositionText
  override def inlineDesc: String =
    s"The invocation ${apply.o.inlineContextText} may not terminate, since `${calledMethod.o.inlineContextText}` is not decreasing"

  override def originsWithMessages: Seq[(Origin, String)] =
    Seq(
      apply.o -> "The invocation does not terminate, since ...",
      calledMethod.o -> "... this called method may not decrease.",
    )
}

/** A failure of an extracted part, that is reported on the extract itself. */
sealed trait ExtractFailure extends VerificationFailure
sealed trait ExtractTerminationMeasureFailed
    extends TerminationMeasureFailed with ExtractFailure

case class ExtractTerminationMeasureFailedNoClause(node: Extract[_])
    extends ExtractTerminationMeasureFailed with NodeVerificationFailure {
  override def code: String = "extractDecreasesFailedNoClause"
  override def descInContext: String =
    "This extract may not terminate, since no decreases measure was specified."
  override def inlineDescWithSource(source: String): String =
    s"The extract $source may not terminate, since no decreases measure was specified"
}

case class ExtractTerminationMeasureFailedClause(
    node: Extract[_],
    failure: TerminationMeasureFailed,
) extends ExtractTerminationMeasureFailed with NodeVerificationFailure {
  override def code: String = "extractDecreasesFailedClause"
  override def descInContext: String =
    s"This extract may not terminate, since...\n $failure "
  override def inlineDescWithSource(source: String): String =
    s"The extract $source may not terminate, since no decreases measure was specified"
}

case class ContextEverywhereFailedInPost(
    failure: ContractFailure,
    node: ContractApplicable[_],
) extends ContractedFailure with WithContractFailure {
  override def baseCode: String = "contextPostFailed"
  override def descInContext: String =
    "Context may not hold in postcondition, since"
  override def inlineDescWithSource(node: String, failure: String): String =
    s"Context of `$node` may not hold in the postcondition, since $failure."
}
case class ContextEverywhereFailedInRunPost(
    failure: ContractFailure,
    node: RunMethod[_],
) extends ContractedFailure with WithContractFailure {
  override def baseCode: String = "contextRunPostFailed"
  override def descInContext: String =
    "Context may not hold in postcondition, since"
  override def inlineDescWithSource(node: String, failure: String): String =
    s"Context of `$node` may not hold in the postcondition, since $failure."
}
case class AutoValueLeakCheckFailed(
    failure: ContractFailure,
    node: ContractApplicable[_],
) extends ContractedFailure with WithContractFailure {
  override def baseCode: String = "autoValueLeak"
  override def descInContext: String = "The AutoValue leak check failed, since"
  override def inlineDescWithSource(node: String, failure: String): String =
    s"Some of the permission from `$node` was leaked before the postcondition was evaluated, since $failure."
}
case class SignalsFailed(failure: ContractFailure, node: AbstractMethod[_])
    extends CallableFailure with WithContractFailure {
  override def baseCode: String = "signalsFailed"
  override def descInContext: String = "Signals clause may not hold, since"
  override def inlineDescWithSource(node: String, failure: String): String =
    s"Signals clause of `$node` may not hold, since $failure."
}
case class ExitsFailed(
    failure: ContractFailure,
    node: AbstractMethod[_],
    call: Option[Node[_]],
) extends CallableFailure with WithContractFailure {
  override def baseCode: String = "exitsFailed"
  override def descInContext: String =
    "The exits clause may not hold when the program stops here, since"
  override def inlineDescWithSource(node: String, failure: String): String =
    s"Exits clause of `$node` may not hold, since $failure."
  override def originsWithMessages: Seq[(Origin, String)] =
    call match {
      case None => super.originsWithMessages
      case Some(call) =>
        Seq(
          (
            call.o,
            "This call may stop the program, and then the exits clause of the function around it may not hold, since ...",
          ),
          (failure.node.o, "... " + failure.descCompletion + errUrl),
        )
    }
}
case class ExceptionNotInSignals(node: AbstractMethod[_])
    extends CallableFailure with NodeVerificationFailure {
  override def code: String = "extraExc"
  override def descInContext: String =
    "Method may throw exception not included in signals clauses."
  override def inlineDescWithSource(source: String): String =
    s"Method `$source` may throw exception not included in signals clauses."
}
case class SYCLKernelLambdaFailure(kernelFailure: KernelFailure)
    extends VerificationFailure {
  override def code: String = "syclKernelLambda" + kernelFailure.code.capitalize
  override def position: String = kernelFailure.position
  override def desc: String = kernelFailure.desc
  override def originsWithMessages: Seq[(Origin, String)] =
    kernelFailure.originsWithMessages
  override def inlineDesc: String = kernelFailure.inlineDesc
}
sealed trait LoopInvariantFailure extends VerificationFailure
case class LoopInvariantNotEstablished(
    failure: ContractFailure,
    node: LoopInvariant[_],
) extends LoopInvariantFailure with WithContractFailure {
  override def baseCode: String = "invariantNotEstablished"
  override def descInContext: String =
    "This invariant may not be established, since"
  override def inlineDescWithSource(node: String, failure: String): String =
    s"Invariant of `$node` may not be established, since $failure."
}
case class LoopInvariantNotMaintained(
    failure: ContractFailure,
    node: LoopInvariant[_],
) extends LoopInvariantFailure with WithContractFailure {
  override def baseCode: String = "notMaintained"
  override def descInContext: String =
    "This invariant may not be maintained, since"
  override def inlineDescWithSource(node: String, failure: String): String =
    s"Invariant of `$node` may not be maintained, since $failure."
}
case class LoopTerminationMeasureFailed(node: DecreasesClause[_])
    extends LoopInvariantFailure with NodeVerificationFailure {
  override def code: String = "loopDecreasesFailed"
  override def position: String = node.o.shortPositionText
  override def descInContext: String =
    "Loop may not terminate, since this measure may not be bounded, or may not decrease."
  override def inlineDescWithSource(source: String): String =
    s"Loop may not terminate, since ${node.o.inlineContextText} may be unbounded or nondecreasing"
}
// from CheckInvariantSatisfiability (loop case)
case class LoopInvariantUnsatisfiable(node: LoopInvariant[_])
    extends LoopInvariantFailure with NodeVerificationFailure {
  override def code: String = "invariantUnsatisfiable"
  override def descInContext: String =
    "This loop invariant may be unsatisfiable (equivalent to false)."
  override def inlineDescWithSource(source: String): String =
    s"Loop invariant `$source` may be unsatisfiable."
}
case class ReceiverNotInjective(quantifier: Starall[_], resource: Expr[_])
    extends VerificationFailure with AnyStarError {
  override def code: String = "notInjective"
  override def desc: String =
    Message.messagesInContext(
      quantifier.o ->
        "This quantifier causes the resources in its body to be quantified, ...",
      resource.o ->
        "... but this resource may not be unique with regards to the quantified variables.",
    )
  override def inlineDesc: String =
    s"The location of the permission predicate in ${resource.o.inlineContextText} may not be unique with regards to the quantified variables."

  override def position: String = resource.o.shortPositionText

  override def originsWithMessages: Seq[(Origin, String)] =
    Seq(
      quantifier.o ->
        "This quantifier causes the resources in its body to be quantified, ...",
      resource.o ->
        "... but this resource may not be unique with regards to the quantified variables.",
    )
}
sealed trait DivByZero extends NodeVerificationFailure

case class ScalarDivByZero(node: DividingExpr[_]) extends DivByZero {
  override def code: String = "divByZero"
  override def descInContext: String = "The divisor may be zero."
  override def inlineDescWithSource(source: String): String =
    s"The divisor in `$source` may be zero."
}

case class VectorDivByZero(node: DividingExpr[_], i: Int) extends DivByZero {
  override def code: String = "vectorDivByZero"
  override def descInContext: String =
    f"Element $i of the divisor vector may be zero."
  override def inlineDescWithSource(source: String): String =
    s"Element $i of the divisor vector in `$source` may be zero."
}

sealed trait FrontendDerefError extends VerificationFailure
sealed trait FrontendAdditiveError extends VerificationFailure
sealed trait FrontendSubscriptError extends VerificationFailure

case class PlusProviderNull(node: Node[_])
    extends FrontendAdditiveError with NodeVerificationFailure {
  override def code: String = "plusProviderNull"
  override def descInContext: String =
    "This expression might be null, which is prohibited because it is the subject of a custom plus operation."
  override def inlineDescWithSource(source: String): String =
    s"The expression in $source might be null, which is prohibited for a custom plus operation."
}

case class PlusProviderInvocationFailed(innerFailure: WithContractFailure)
    extends FrontendAdditiveError with WithContractFailure {
  override def failure: ContractFailure = innerFailure.failure
  override def code: String = failure.code
  override def node: Node[_] = innerFailure.node
  override def baseCode: String = innerFailure.baseCode
  override def descInContext: String = innerFailure.descInContext
  override def inlineDescWithSource(node: String, failure: String): String =
    innerFailure.inlineDescWithSource(node, failure)
}

sealed trait ChoreographyFailure extends VerificationFailure
sealed trait ChorRunFailure extends VerificationFailure

// Duplicated because InvokingNode in PreconditionFailed did not allow the choreography
case class ChorRunPreconditionFailed(
    path: Option[Seq[AccountedDirection]],
    failure: ContractFailure,
    node: ChorRun[_],
) extends ChorRunFailure with WithContractFailure {
  override def baseCode: String = "chorRunPreFailed"
  override def descInContext: String = "Precondition may not hold, since"
  override def inlineDescWithSource(node: String, failure: String): String =
    s"Precondition of `$node` may not hold, since $failure."
}
// Duplicated because InvokingNode in ContextEverywhereFailedInPre did not allow the choreography
case class ChorRunContextEverywhereFailedInPre(
    failure: ContractFailure,
    node: ChorRun[_],
) extends ChorRunFailure with WithContractFailure {
  override def baseCode: String = "chorRunContextPreFailed"
  override def descInContext: String =
    "Context may not hold in precondition, since"
  override def inlineDescWithSource(node: String, failure: String): String =
    s"Context of `$node` may not hold in the precondition, since $failure."
}

sealed trait FrontendIfFailure extends VerificationFailure

case class BranchUnanimityFailed(guard1: Node[_], guard2: Node[_])
    extends FrontendIfFailure with ChorStatementFailure {
  override def code: String = "branchNotUnanimous"

  override def desc: String =
    Message.messagesInContext(
      (guard1.o, "This condition..."),
      (
        guard2.o,
        "...should agree with this condition, but this might not be the case",
      ),
    )

  override def position: String = guard1.o.shortPositionText
  override def inlineDesc: String =
    "Two conditions in this branch might disagree."

  override def originsWithMessages: Seq[(Origin, String)] =
    Seq(
      (guard1.o, "This condition..."),
      (
        guard2.o,
        "...should agree with this condition, but this might not be the case",
      ),
    )
}

sealed trait FrontEndLoopFailure extends VerificationFailure

case class LoopUnanimityNotEstablished(guard1: Node[_], guard2: Node[_])
    extends FrontEndLoopFailure with ChorStatementFailure {
  override def code: String = "loopUnanimityNotEstablished"

  override def desc: String =
    Message.messagesInContext(
      (guard1.o, "This condition..."),
      (
        guard2.o,
        "...should agree with this condition, but this could not be established before the loop.",
      ),
    )

  override def position: String = guard1.o.shortPositionText
  override def inlineDesc: String =
    "The agreement of two conditions in this branch could not be established before the loop."

  override def originsWithMessages: Seq[(Origin, String)] =
    Seq(
      (guard1.o, "This condition..."),
      (
        guard2.o,
        "...should agree with this condition, but this could not be established before the loop.",
      ),
    )
}

case class LoopUnanimityNotMaintained(guard1: Node[_], guard2: Node[_])
    extends FrontEndLoopFailure with ChorStatementFailure {
  override def code: String = "loopUnanimityNotMaintained"

  override def position: String = guard1.o.shortPositionText
  override def inlineDesc: String =
    "The agreement of two conditions in this branch could not be maintained for an arbitrary loop iteration."

  override def originsWithMessages: Seq[(Origin, String)] =
    Seq(
      (guard1.o, "This condition..."),
      (
        guard2.o,
        "...should agree with this condition, but this could not be maintained for an arbitrary loop iteration.",
      ),
    )
}

sealed trait ChorStatementFailure extends VerificationFailure
sealed trait ChorAssignFailure extends ChorStatementFailure

case class SeqAssignInsufficientPermission(node: EndpointStatement[_])
    extends ChorAssignFailure with NodeVerificationFailure {
  override def code: String = "seqAssignPerm"
  override def descInContext: String =
    "There may be insufficient permission to access this field on this endpoint."
  override def inlineDescWithSource(source: String): String =
    s"There may be insufficient permission to access `$source`."
}

sealed trait PVLCommunicateFailure extends VerificationFailure
sealed trait CommunicateFailure extends PVLCommunicateFailure

case class ParticipantsNotDistinct(node: Communicate[_])
    extends CommunicateFailure with NodeVerificationFailure {
  override def code: String = "participantsNotDistinct"
  override def descInContext: String =
    "The participants in this communicate statement might not be distinct."
  override def inlineDescWithSource(source: String): String =
    s"The participants of `$source` might not be distinct."
}

case class ChannelInvariantNotEstablished(
    failure: ContractFailure,
    node: Communicate[_],
) extends CommunicateFailure with WithContractFailure {
  override def baseCode: String = "channelInvariantNotEstablished"
  override def descInContext: String =
    "This channel invariant cannot be estalished, since"
  override def inlineDescWithSource(node: String, failure: String): String =
    s"The channel invariant at `$node` cannot be established, since $failure"
}

sealed trait ClassDerefError extends FrontendDerefError
case class ClassNull(node: HeapDeref[_])
    extends ClassDerefError with NodeVerificationFailure {
  override def code: String = "classNull"
  override def descInContext: String = "This class may be null."
  override def inlineDescWithSource(source: String): String =
    s"This class may be null: `$source`."
}
sealed trait DerefInsufficientPermission extends ClassDerefError
case class InsufficientPermission(node: HeapDeref[_])
    extends DerefInsufficientPermission with NodeVerificationFailure {
  override def code: String = "perm"
  override def descInContext: String =
    "There may be insufficient permission to access this field here."
  override def inlineDescWithSource(source: String): String =
    s"There may be insufficient permission to access `$source`."
}
case class ModelInsufficientPermission(node: ModelDeref[_])
    extends DerefInsufficientPermission with NodeVerificationFailure {
  override def code: String = "modelPerm"
  override def descInContext: String =
    "There may be insufficient permission to access this model field here."
  override def inlineDescWithSource(source: String): String =
    s"There may be insufficient permission to access `$source`."
}
case class LabelNotReached(node: Old[_]) extends NodeVerificationFailure {
  override def code: String = "notReached"
  override def descInContext: String =
    "The label mentioned in this old expression may not have been reached at the time the old expression is evaluated."
  override def inlineDescWithSource(source: String): String =
    s"The label in `$source` may not have been reached at the time the old expression is evaluated."
}
sealed trait SeqBoundFailure extends FrontendSubscriptError with BuiltinError
case class SeqBoundNegative(node: SeqSubscript[_])
    extends SeqBoundFailure with NodeVerificationFailure {
  override def code: String = "indexNegative"
  override def descInContext: String =
    "The index in this sequence subscript may be negative."
  override def inlineDescWithSource(source: String): String =
    s"The index in `$source` may be negative."
}
case class SeqBoundExceedsLength(node: SeqSubscript[_])
    extends SeqBoundFailure with NodeVerificationFailure {
  override def code: String = "indexExceedsLength"
  override def descInContext: String =
    "The index in this sequence subscript may exceed the length of the sequence."
  override def inlineDescWithSource(source: String): String =
    s"The index in `$source` may exceed the length of the sequence."
}
case class SetEmpty(node: Expr[_]) extends NodeVerificationFailure {
  override def code: String = "setEmpty"
  override def descInContext: String = "This set may be empty."
  override def inlineDescWithSource(source: String): String =
    s"`$source` may be empty."
}

sealed trait VectorBoundFailure extends FrontendSubscriptError with BuiltinError
case class VectorBoundNegative(node: Expr[_])
    extends VectorBoundFailure with NodeVerificationFailure {
  override def code: String = "vecIndexNegative"
  override def descInContext: String =
    "The index in this vector subscript may be negative."
  override def inlineDescWithSource(source: String): String =
    s"The index in `$source` may be negative."
}
case class VectorBoundExceedsLength(node: Expr[_])
    extends VectorBoundFailure with NodeVerificationFailure {
  override def code: String = "vecIndexExceedsLength"
  override def descInContext: String =
    "The index in this vector subscript may exceed the length of the vector."
  override def inlineDescWithSource(source: String): String =
    s"The index in `$source` may exceed the length of the vector."
}

sealed trait ForkFailure extends VerificationFailure
case class ForkNull(node: Fork[_])
    extends ForkFailure with NodeVerificationFailure {
  override def code: String = "forkNull"
  override def descInContext: String = "This runnable may be null."
  override def inlineDescWithSource(source: String): String =
    s"The runnable in `$source` may be null."
}
case class RunnableNotIdle(node: Fork[_])
    extends ForkFailure with NodeVerificationFailure {
  override def code: String = "running"
  override def descInContext: String =
    "This runnable may not be idle. (Hint: make sure the constructor ensures idle(this))"
  override def inlineDescWithSource(source: String): String =
    s"The runnable in `$source` may not be idle."
}
case class RunnablePreconditionNotEstablished(
    node: Fork[_],
    failure: ContractFailure,
) extends ForkFailure with WithContractFailure {
  override def baseCode: String = "forkPre"
  override def descInContext: String =
    "The precondition of the runnable may not hold, since"
  override def inlineDescWithSource(node: String, failure: String): String =
    s"The precondition of the runnable in `$node` may not hold, since $failure."
}
sealed trait JoinFailure extends VerificationFailure
case class JoinNull(node: Join[_])
    extends JoinFailure with NodeVerificationFailure {
  override def code: String = "joinNull"
  override def descInContext: String = "This runnable may be null."
  override def inlineDescWithSource(source: String): String =
    s"The runnable in `$source` may be null."
}
case class RunnableNotRunning(node: Join[_])
    extends JoinFailure with NodeVerificationFailure {
  override def code: String = "idle"
  override def descInContext: String = "This runnable may not be running."
  override def inlineDescWithSource(source: String): String =
    s"The runnable in `$source` may not be running."
}

sealed trait KernelFailure extends VerificationFailure
case class KernelPostconditionFailed(failure: ContractFailure, node: Node[_])
    extends KernelFailure with WithContractFailure {
  override def baseCode: String = "postFailed"
  override def descInContext: String =
    "The postcondition of this kernel may not hold, since"
  override def inlineDescWithSource(node: String, failure: String): String =
    s"The postcondition of `$node` may not hold, since $failure."
}

/** The precondition of a kernel asks for more than there is. For global memory
  * the launch has to provide it, so this is about its shared memory.
  */
case class KernelPreconditionFailed(failure: ContractFailure, node: Node[_])
    extends KernelFailure with WithContractFailure {
  override def baseCode: String = "kernelPreFailed"
  override def descInContext: String =
    "The threads of a block may not get what the precondition of this kernel gives them (e.g. every thread asks for the whole of the same shared memory), since"
  override def inlineDescWithSource(node: String, failure: String): String =
    s"The precondition of `$node` may not hold for all threads of a block, since $failure."
}

case class ExtractedKernelPostconditionFailed(
    failure: ContractFailure,
    node: Node[_],
) extends KernelFailure with WithContractFailure {
  override def baseCode: String = "postExtractedKernelFailed"
  override def descInContext: String =
    "The postcondition of this extracted kernel may not hold, since"
  override def inlineDescWithSource(node: String, failure: String): String =
    s"The postcondition of `$node` may not hold, since $failure."
}

case class KernelPostconditionUnsatisfiable(node: Node[_])
    extends KernelFailure with NodeVerificationFailure {
  override def code: String = "postKernelUnsatisfiable"
  override def descInContext: String =
    "The postcondition of this kernel body, including its thread bounds and context, may be unsatisfiable (equivalent to false)."
  override def inlineDescWithSource(source: String): String =
    s"The postcondition of `$source` may be unsatisfiable."
}

case class ExtractedKernelPostconditionUnsatisfiable(node: Node[_])
    extends KernelFailure with NodeVerificationFailure {
  override def code: String = "postExtractedKernelUnsatisfiable"
  override def descInContext: String =
    "The postcondition of this extracted kernel body, including its thread bounds and context, may be unsatisfiable (equivalent to false)."
  override def inlineDescWithSource(source: String): String =
    s"The postcondition of the extracted body of `$source` may be unsatisfiable."
}

case class KernelPredicateNotInjective(kernel: Node[_], predicate: Expr[_])
    extends KernelFailure {
  override def code: String = "kernelNotInjective"
  override def position: String = predicate.o.shortPositionText

  override def inlineDesc: String =
    s"${predicate.o.inlineContextText} does not have a unique location for every thread, and it could not be simplified away."

  override def originsWithMessages: Seq[(Origin, String)] = {
    val kernelOrigin = kernel.o

    Seq(
      (
        kernelOrigin,
        "This kernel causes the formulas in its body to be quantified over all threads, ...",
      ),
      (
        predicate.o,
        "... but this expression could not be simplified, and the Perm location is not injective in the thread variables." +
          errUrl,
      ),
    )
  }
}

case class KernelInvariantNotEstablished(
    failure: ContractFailure,
    node: ParInvariant[_],
) extends KernelFailure with WithContractFailure {
  override def baseCode: String = "notEstablished"
  override def descInContext: String =
    "This kernel invariant may not be establised, since"
  override def inlineDescWithSource(node: String, failure: String): String =
    s"`$node` may not be established, since $failure."
}

/** A failure of the procedure that a GPU kernel is encoded into, e.g. a failing
  * termination measure.
  */
case class KernelCallableFailure(failure: CallableFailure)
    extends KernelFailure {
  override def code: String = failure.code
  override def position: String = failure.position
  override def desc: String = failure.desc
  override def inlineDesc: String = failure.inlineDesc
  override def originsWithMessages: Seq[(Origin, String)] =
    failure.originsWithMessages
}

sealed trait KernelBarrierFailure extends VerificationFailure
// A memory read decides whether threads reach a barrier: it is the same for
// all threads of the block only if no thread can write the location
case class KernelBarrierConditionWritable(node: Node[_])
    extends KernelBarrierFailure with NodeVerificationFailure {
  override def code: String = "barrierConditionWritable"
  override def descInContext: String =
    "Whether the threads reach a barrier depends on this memory read. It is the same for all threads only if no thread can write it, but this thread may hold write permission to it."
  override def inlineDescWithSource(source: String): String =
    s"The read `$source` decides whether the threads reach a barrier, but it may be written."
}
case class KernelBarrierNotEstablished(
    failure: ContractFailure,
    node: GpgpuBarrier[_],
) extends KernelBarrierFailure with WithContractFailure {
  override def baseCode: String = "notEstablished"
  override def descInContext: String =
    "The precondition of this barrier may not hold, since"
  override def inlineDescWithSource(node: String, failure: String): String =
    s"The precondition of `$node` may not hold, since $failure."
}
case class KernelBarrierInconsistent(
    failure: ContractFailure,
    node: GpgpuBarrier[_],
) extends KernelBarrierFailure with WithContractFailure {
  override def baseCode: String = "inconsistent"
  override def descInContext: String =
    "The precondition of this barrier is not consistent with the postcondition, since"
  override def inlineDescWithSource(node: String, failure: String): String =
    s"The precondition of `$node` is not consistent with its postcondition, since $failure."
}
case class KernelBarrierUnsatisfiable(node: GpgpuBarrier[_])
    extends KernelBarrierFailure with NodeVerificationFailure {
  override def code: String = "kernelBarrierUnsatisfiable"
  override def descInContext: String =
    "The postcondition of this barrier may be unsatisfiable (equivalent to false)."
  override def inlineDescWithSource(source: String): String =
    s"The postcondition of `$node` may be unsatisfiable."
}
case class KernelBarrierInvariantBroken(
    failure: ContractFailure,
    node: GpgpuBarrier[_],
) extends KernelBarrierFailure with WithContractFailure {
  override def baseCode: String = "barrierInvariant"
  override def descInContext: String =
    "The barrier may not re-establish the used invariants, since"
  override def inlineDescWithSource(node: String, failure: String): String =
    s"`$node` may not re-established the used invariants, since $failure."
}

case class ParInvariantNotEstablished(
    failure: ContractFailure,
    node: ParInvariant[_],
) extends WithContractFailure {
  override def baseCode: String = "notEstablished"
  override def descInContext: String =
    "This parallel invariant may not be established, since"
  override def inlineDescWithSource(node: String, failure: String): String =
    s"`$node` may not be established, since $failure."
}
// from CheckInvariantSatisfiability (par case); anchored via ContractedFailure since
// ParInvariant's blame slot only accepts ParInvariantNotEstablished.
case class ParInvariantUnsatisfiable(node: ParInvariant[_])
    extends NodeVerificationFailure with ContractedFailure {
  override def code: String = "parInvariantUnsatisfiable"
  override def descInContext: String =
    "This parallel invariant may be unsatisfiable (equivalent to false)."
  override def inlineDescWithSource(source: String): String =
    s"Parallel invariant `$source` may be unsatisfiable."
}
case class ParInvariantNotMaintained(
    failure: ContractFailure,
    node: ParAtomic[_],
) extends WithContractFailure with GpgpuAtomicUpdateFailure {
  override def baseCode: String = "notMaintained"
  override def descInContext: String =
    "The parallel invariant may not be maintained, since"
  override def inlineDescWithSource(node: String, failure: String): String =
    s"`$node` may not be maintained, since $failure."
}
sealed trait ParBarrierFailure extends VerificationFailure
case class ParBarrierNotEstablished(
    failure: ContractFailure,
    node: ParBarrier[_],
) extends ParBarrierFailure with WithContractFailure {
  override def baseCode: String = "notEstablished"
  override def descInContext: String =
    "The precondition of this barrier may not hold, since"
  override def inlineDescWithSource(node: String, failure: String): String =
    s"The precondition of `$node` may not hold, since $failure."
}
case class ParBarrierInconsistent(failure: ContractFailure, node: ParBarrier[_])
    extends ParBarrierFailure with WithContractFailure {
  override def baseCode: String = "inconsistent"
  override def descInContext: String =
    "The precondition of this barrier is not consistent with the postcondition, since"
  override def inlineDescWithSource(node: String, failure: String): String =
    s"The precondition of `$node` is not consistent with its postcondition, since $failure."
}

case class ParBarrierUnsatisfiable(node: ParBarrier[_])
    extends ParBarrierFailure with NodeVerificationFailure {
  override def code: String = "barrierUnsatisfiable"
  override def descInContext: String =
    "The postcondition of this barrier may be unsatisfiable (equivalent to false)."
  override def inlineDescWithSource(source: String): String =
    s"The postcondition of `$source` may be unsatisfiable."
}

case class ParBarrierMayNotThrow(node: ParBarrier[_])
    extends ParBarrierFailure with NodeVerificationFailure {
  override def code: String = "barrierThrows"
  override def descInContext: String =
    "The proof hint for this barrier may throw an exception."
  override def inlineDescWithSource(source: String): String =
    s"The proof hint of `$source` may throw an exception."
}
case class ParBarrierInvariantBroken(
    failure: ContractFailure,
    node: ParBarrier[_],
) extends ParBarrierFailure with WithContractFailure {
  override def baseCode: String = "barrierInvariant"
  override def descInContext: String =
    "The barrier may not re-establish the used invariants, since"
  override def inlineDescWithSource(node: String, failure: String): String =
    s"`$node` may not re-established the used invariants, since $failure."
}

sealed trait ParBlockFailure extends VerificationFailure
case class ParPredicateNotInjective(block: ParBlock[_], predicate: Expr[_])
    extends ParBlockFailure {
  override def code: String = "parNotInjective"
  override def position: String = predicate.o.shortPositionText

  override def inlineDesc: String =
    s"${predicate.o.inlineContextText} does not have a unique location for every thread, and it could not be simplified away."

  override def originsWithMessages: Seq[(Origin, String)] =
    Seq(
      (
        block.o,
        "This parallel block causes the formulas in its body to be quantified over all threads, ...",
      ),
      (
        predicate.o,
        "... but this expression could not be simplified, and the Perm location is not injective in the thread variables." +
          errUrl,
      ),
    )
}

sealed trait ParBlockContractFailure extends ParBlockFailure
sealed trait ParRegionFailure extends ParBlockContractFailure
case class ParPreconditionFailed(failure: ContractFailure, node: ParRegion[_])
    extends ParRegionFailure with WithContractFailure {
  override def baseCode: String = "parPreFailed"
  override def descInContext: String =
    "The precondition of this parallel region may not hold, since"
  override def inlineDescWithSource(node: String, failure: String): String =
    s"The precondition of `$node` may not hold, since $failure."
}
case class ParBlockPostconditionFailed(
    failure: ContractFailure,
    node: ParBlock[_],
) extends ParBlockContractFailure with WithContractFailure {
  override def baseCode: String = "parPostFailed"
  override def descInContext: String =
    "The postcondition of this parallel block may not hold, since"
  override def inlineDescWithSource(node: String, failure: String): String =
    s"The postcondition of `$node` may not hold, since $failure."
}

case class ParPreconditionUnsatisfiable(node: ParRegion[_])
    extends ParRegionFailure with NodeVerificationFailure {
  override def code: String = "parPreUnsatisfiable"
  override def descInContext: String =
    "The precondition of this parallel region may be unsatisfiable (equivalent to false)."
  override def inlineDescWithSource(source: String): String =
    s"The precondition of `$node` may be unsatisfiable."
}

case class ParBlockPostconditionUnsatisfiable(node: ParBlock[_])
    extends ParBlockContractFailure with NodeVerificationFailure {
  override def code: String = "parPostUnsatisfiable"
  override def descInContext: String =
    "The postcondition of this parallel block may be unsatisfiable (equivalent to false)."
  override def inlineDescWithSource(source: String): String =
    s"The postcondition of `$node` may be unsatisfiable."
}

case class ParBlockMayNotThrow(node: ParBlock[_])
    extends ParBlockContractFailure with NodeVerificationFailure {
  override def code: String = "parThrows"
  override def descInContext: String =
    s"The body of this parallel block may throw an exception."
  override def inlineDescWithSource(source: String): String =
    s"The body of `$source` may throw an exception."
}

sealed trait BuiltinError
    extends FrontendDerefError with FrontendInvocationError
case class OptionNone(node: OptGet[_])
    extends BuiltinError with NodeVerificationFailure {
  override def code: String = "optNone"
  override def descInContext: String = "Option may be empty."
  override def inlineDescWithSource(source: String): String =
    s"Option in `$source` may be empty."
}
case class NotRight(node: GetRight[_])
    extends BuiltinError with NodeVerificationFailure {
  override def code: String = "left"
  override def descInContext: String = "Either may be left."
  override def inlineDescWithSource(source: String): String =
    s"Either in `$source` may be left."
}
case class NotLeft(node: GetLeft[_])
    extends BuiltinError with NodeVerificationFailure {
  override def code: String = "right"
  override def descInContext: String = "Either may be right."
  override def inlineDescWithSource(source: String): String =
    s"Either in `$source` may be right."
}
case class MapKeyError(node: MapGet[_])
    extends BuiltinError
    with FrontendSubscriptError
    with NodeVerificationFailure {
  override def code: String = "mapKey"
  override def descInContext: String = "Map may not contain this key."
  override def inlineDescWithSource(source: String): String =
    s"Map in `$source` may not contain that key."
}
case class MallocSize(node: Expr[_])
    extends BuiltinError with NodeVerificationFailure {
  override def code: String = "mallocNegativeSize"
  override def descInContext: String = "Argument of malloc may be negative."
  override def inlineDescWithSource(source: String): String =
    s"Size `$source` in malloc may be negative."
}

sealed trait ArraySizeError extends VerificationFailure
sealed trait ArraySubscriptError extends FrontendSubscriptError
sealed trait ArrayLocationError extends ArraySubscriptError
sealed trait AnyStarError extends VerificationFailure
case class ArrayNull(node: Expr[_])
    extends ArrayLocationError
    with BuiltinError
    with AnyStarError
    with NodeVerificationFailure {
  override def code: String = "arrayNull"
  override def descInContext: String = "Array may be null."
  override def inlineDescWithSource(source: String): String =
    s"Array `$source` may be null."
}
case class ArraySize(node: Expr[_])
    extends ArraySizeError with NodeVerificationFailure {
  override def code: String = "arraySize"
  override def descInContext: String = "Array size may be negative."
  override def inlineDescWithSource(source: String): String =
    s"Size of `$source` may be negative."
}
case class LocalArrayMayBeInUse(node: Node[_])
    extends ArraySizeError with NodeVerificationFailure {
  override def code: String = "localArrayInUse"
  override def descInContext: String =
    "This array is gone at the end of its block, but there may be insufficient permission to it then. It may still be in use, or a loop invariant or contract does not give its permission back."
  override def inlineDescWithSource(source: String): String =
    s"There may be insufficient permission to `$source` at the end of its block."
}
case class ArrayBounds(node: Node[_])
    extends ArrayLocationError with NodeVerificationFailure {
  override def code: String = "arrayBounds"
  override def descInContext: String =
    "Index may be negative, or exceed the length of the array."
  override def inlineDescWithSource(source: String): String =
    s"Index `$source` may be negative, or exceed the length of the array."
}
case class ArrayInsufficientPermission(node: Expr[_])
    extends ArraySubscriptError with NodeVerificationFailure {
  override def code: String = "arrayPerm"
  override def descInContext: String =
    "There may be insufficient permission to access the array."
  override def inlineDescWithSource(source: String): String =
    s"There may be insufficient permission to access `$source`."
}

sealed trait ArrayValuesError extends NodeVerificationFailure {
  def node: Values[_]
  override def descInContext: String =
    s"Array values invocation may fail, since $reason."
  override def inlineDescWithSource(source: String): String =
    s"`$source` may fail, since $reason."
  def reason: String
}

case class ArrayValuesNull(node: Values[_]) extends ArrayValuesError {
  override def code: String = "arrayNull"
  override def reason = "the array value may be null"
}
case class ArrayValuesFromNegative(node: Values[_]) extends ArrayValuesError {
  override def code: String = "fromNeg"
  override def reason = "the start of the range may be negative"
}
case class ArrayValuesFromToOrder(node: Values[_]) extends ArrayValuesError {
  override def code: String = "fromCrossesTo"
  override def reason = "the start of the range may exceed the end of the range"
}
case class ArrayValuesToLength(node: Values[_]) extends ArrayValuesError {
  override def code: String = "toLength"
  override def reason =
    "the end of the range may exceed the length of the array"
}
case class ArrayValuesPerm(node: Values[_]) extends ArrayValuesError {
  override def code: String = "valuesPerm"
  override def reason =
    "there may be insufficient permission to access the array at the specified range"
}

// TODO: Signed-ness
sealed trait IntegerOutOfBounds extends UnsafeCoercion
case class BitwiseIntegerOutOfBounds(node: Node[_], bits: Int)
    extends IntegerOutOfBounds {
  override def code: String = "bitIntBounds"
  override def descInContext: String =
    s"Integer may be out of bounds, expected a `$bits`-bit integer"
  override def inlineDescWithSource(source: String) =
    s"Integer `$source` may be out of bounds, expected a `$bits`-bit integer"
}

case class IntegerUnderflow(node: Node[_], gte: BigInt)
    extends IntegerOutOfBounds {
  override def code: String = "underflow"
  override def descInContext: String =
    s"Integer may underflow here, expected a value greater or equal to `$gte`"
  override def inlineDescWithSource(source: String): String =
    s"Integer may underflow at `$source`, expected a value greater or equal to `$gte`"
}

case class IntegerOverflow(node: Node[_], lt: BigInt)
    extends IntegerOutOfBounds {
  override def code: String = "overflow"
  override def descInContext: String =
    s"Integer may overflow here, expected a value less than `$lt`"
  override def inlineDescWithSource(source: String): String =
    s"Integer may overflow at `$source`, expected a value less than `$lt`"
}

case class ReturnOutOfBounds(
    node: ContractApplicable[_],
    gte: BigInt,
    lt: BigInt,
) extends IntegerOutOfBounds {
  override def code: String = "returnBounds"
  override def descInContext: String =
    s"Return value may be out of bounds, expected a value in range [$gte,$lt)`"
  override def inlineDescWithSource(source: String): String =
    s"Return value of `$source` may be out of bounds, expected a value in range [$gte,$lt)"
}

case class YieldsOutOfBounds(
    node: ContractApplicable[_],
    v: Variable[_],
    gte: BigInt,
    lt: BigInt,
) extends IntegerOutOfBounds {
  override def code: String = "yieldsBounds"
  override def descInContext: String =
    s"Yielded variable `$v` may be out of bounds, expected a value in range [$gte,$lt)`"
  override def inlineDescWithSource(source: String): String =
    s"Yielded variable `$v` of `$source` may be out of bounds, expected a value in range [$gte,$lt)"
}

case class CallOutOfBounds(
    node: Node[_],
    v: Variable[_],
    expr: Expr[_],
    gte: BigInt,
    lt: BigInt,
) extends IntegerOutOfBounds {
  override def code: String = "callBounds"
  override def descInContext: String =
    s"Given argument `$expr` for variable `$v` may be out of bounds, expected a value in range [$gte,$lt)`"
  override def inlineDescWithSource(source: String): String =
    s"Given argument `$expr` for variable `$v` in `$source` may be out of bounds, expected a value in range [$gte,$lt)"
}

sealed trait PointerArraySubscriptError extends FrontendSubscriptError
sealed trait PointerSubscriptError extends PointerArraySubscriptError
sealed trait PointerDerefError
    extends PointerSubscriptError with FrontendDerefError
sealed trait PointerLocationError extends PointerDerefError
sealed trait PointerAddError extends FrontendAdditiveError
sealed trait PointerFreeError extends FrontendInvocationError

case class PointerOffsetNonZero(node: Expr[_])
    extends PointerFreeError with NodeVerificationFailure {
  override def code: String = "ptrOffsetNonZero"
  override def descInContext: String =
    "Free can only be called on pointers which are allocated and are at the start of the pointer block."
  override def inlineDescWithSource(source: String): String =
    s"Pointer in `$source` cannot be freed due to invalid pointer block."
}

case class PointerInsufficientFreePermission(node: Expr[_])
    extends PointerFreeError with NodeVerificationFailure {
  override def code: String = "ptrFreePerm"
  override def descInContext: String =
    "Not enough permission to free the whole pointer block."
  override def inlineDescWithSource(source: String): String =
    s"Pointer in `$source` cannot be freed due to insufficient permission."
}

case class GenericPointerFreeError(node: Expr[_])
    extends PointerFreeError with NodeVerificationFailure {
  override def code: String = "ptrFreeError"
  override def descInContext: String = "Pointer block cannot be freed."
  override def inlineDescWithSource(source: String): String =
    s"Pointer in `$source` cannot be freed."
}

case class PointerInsufficientFreeFieldPermission(node: Expr[_], field: String)
    extends PointerFreeError with NodeVerificationFailure {
  override def code: String = "ptrFreeFieldError"
  override def descInContext: String =
    s"Not enough permission to free the whole pointer block, since we miss permission for field `$field`"
  override def inlineDescWithSource(source: String): String =
    s"Pointer in `$source` cannot be freed."
}

case class PointerNull(node: Expr[_])
    extends PointerLocationError
    with PointerAddError
    with PointerFreeError
    with NodeVerificationFailure {
  override def code: String = "ptrNull"
  override def descInContext: String = "Pointer may be null."
  override def inlineDescWithSource(source: String): String =
    s"Pointer in `$source` may be null."
}
case class PointerBounds(node: Node[_])
    extends PointerSubscriptError
    with PointerAddError
    with NodeVerificationFailure {
  override def code: String = "ptrBlock"
  override def descInContext: String =
    "The offset to the pointer may be outside the bounds of the allocated memory area that the pointer is in."
  override def inlineDescWithSource(source: String): String =
    s"The offset in `$source` may be outside the bounds of the allocated memory area that the pointer is in."
}
case class PointerInsufficientPermission(node: Expr[_])
    extends PointerDerefError with NodeVerificationFailure {
  override def code: String = "ptrPerm"
  override def descInContext: String =
    "There may be insufficient permission to dereference the pointer."
  override def inlineDescWithSource(source: String): String =
    s"There may be insufficient permission to dereference `$source`."
}

case class PointerUninitialized(node: Expr[_])
    extends PointerDerefError with NodeVerificationFailure {
  override def code: String = "ptrUninitialized"
  override def descInContext: String =
    "This memory may be read before it is written."
  override def inlineDescWithSource(source: String): String =
    s"`$source` may be read before it is written."
}
case class FieldUninitialized(node: Expr[_])
    extends ClassDerefError with NodeVerificationFailure {
  override def code: String = "fieldUninitialized"
  override def descInContext: String =
    "This field may be read before it is written."
  override def inlineDescWithSource(source: String): String =
    s"`$source` may be read before it is written."
}
case class StructLocalInsufficientPermission(node: Expr[_])
    extends ClassDerefError with NodeVerificationFailure {
  override def code: String = "structLocalPerm"
  override def descInContext: String =
    "There may be insufficient permission for this local. (Hint: a local struct is on the heap, so a loop invariant has to keep its permission, e.g. Perm(s, write).)"
  override def inlineDescWithSource(source: String): String =
    s"There may be insufficient permission for the local struct `$source`."
}
case class ConstantMemoryInsufficientPermission(node: Expr[_])
    extends ClassDerefError with NodeVerificationFailure {
  override def code: String = "constantMemoryPerm"
  override def descInContext: String =
    "There may be insufficient permission to read this constant memory."
  override def inlineDescWithSource(source: String): String =
    s"There may be insufficient permission to read constant memory `$source`."
}
case class LocalUninitialized(node: Expr[_])
    extends CallableFailure with NodeVerificationFailure {
  override def code: String = "localUninitialized"
  override def descInContext: String =
    "This local may be used before it has a value."
  override def inlineDescWithSource(source: String): String =
    s"`$source` may be used before it has a value."
}

case class PointerArrayBounds(node: Node[_])
    extends PointerArraySubscriptError with NodeVerificationFailure {
  override def code: String = "ptrArrayBounds"
  override def descInContext: String =
    "The offsets in this array access may be outside the bounds of the array."
  override def inlineDescWithSource(source: String): String =
    s"The offsets in `$source`  may be outside the bounds of the array."
}

case class NonConstantStructIndex(origin: Origin) extends UserError {
  override def code: String = "nonConstantStructIndex"

  override def text: String =
    origin.messageInContext(
      s"This struct indexing operation (getelementptr) uses a non-constant struct index which we do not support."
    )
}

sealed trait LockRegionFailure extends VerificationFailure

sealed trait LockFailure extends LockRegionFailure
case class LockObjectNull(node: Node[_])
    extends NodeVerificationFailure with LockFailure {
  override def code: String = "lockNull"
  override def descInContext: String = "Lock target may be null"
  override def inlineDescWithSource(source: String): String =
    s"Lock target in `$source` may be null."
}
case class LockNotCommitted(node: Lock[_])
    extends NodeVerificationFailure with LockFailure {
  override def code: String = "lockNotCommitted"
  override def descInContext: String =
    "Lock target may not yet have committed the lock invariant"
  override def inlineDescWithSource(source: String): String =
    s"Lock target in `$source` may not yet have committed the lock invariant."
}
// from CheckLockInvariantSatisfiability; multi-trait so it reports via lock/unlock
// sites or, when checked independently of any site, via any ContractApplicable.
case class LockInvariantUnsatisfiable(node: Node[_])
    extends NodeVerificationFailure
    with LockFailure
    with UnlockFailure
    with ContractedFailure {
  override def code: String = "lockInvariantUnsatisfiable"
  override def descInContext: String =
    "The lock invariant may be unsatisfiable (equivalent to false)"
  override def inlineDescWithSource(source: String): String =
    s"Lock invariant of `$source` may be unsatisfiable."
}
// from EncodeIntrinsicLock's per-site dead-code check (not DetectDeadCode itself):
// a satisfiable lock invariant can still make a specific lock site unreachable.
case class LockCodeDead(node: Lock[_])
    extends NodeVerificationFailure with LockFailure {
  override def code: String = "lockDead"
  override def descInContext: String =
    "Code after this lock statement may be unreachable"
  override def inlineDescWithSource(source: String): String =
    s"Code after `$source` may be unreachable."
}

sealed trait UnlockFailure extends LockRegionFailure
case class UnlockInvariantFailed(node: Unlock[_], failure: ContractFailure)
    extends UnlockFailure with WithContractFailure {
  override def baseCode: String = "invariantFailed"
  override def descInContext: String =
    "The lock invariant may not be exhaled here, since"
  override def inlineDescWithSource(node: String, failure: String): String =
    s"`$node` may fail, since $failure."
}
case class LockTokenNotHeld(node: Unlock[_], failure: ContractFailure)
    extends UnlockFailure with WithContractFailure {
  override def baseCode: String = "heldFailed"
  override def descInContext: String =
    "The token that indicates the lock is locked (`held(obj)`) may not be exhaled here, since"
  override def inlineDescWithSource(node: String, failure: String): String =
    s"`$node` may fail, since the `held` resource may not be exhaled here, since $failure."
}
// from EncodeIntrinsicLock's per-site dead-code check; same reasoning as LockCodeDead.
case class UnlockCodeDead(node: Unlock[_])
    extends NodeVerificationFailure with UnlockFailure {
  override def code: String = "unlockDead"
  override def descInContext: String =
    "Code after this unlock statement may be unreachable"
  override def inlineDescWithSource(source: String): String =
    s"Code after `$source` may be unreachable."
}

sealed trait ConstructorFailure extends VerificationFailure
case class CommitFailed(node: Commit[_], failure: ContractFailure)
    extends ConstructorFailure with WithContractFailure {
  override def baseCode: String = "commitFailed"
  override def descInContext: String =
    "Committing the defined resources to the lock invariant may not be possible here, since"
  override def inlineDescWithSource(node: String, failure: String): String =
    s"`$node` may not commit the defined resources to the lock invariant, since $failure."
}

case class NotifyFailed(node: Notify[_], failure: ContractFailure)
    extends WithContractFailure {
  override def baseCode: String = "heldFailed"
  override def descInContext: String =
    "The token that indicated the lock is locked (`held(obj)`) may not be asserted here, since"
  override def inlineDescWithSource(node: String, failure: String): String =
    s"`$node` may fail, since the token that indicated the lock is locked (`held(obj)`) may not be asserted here, since $failure."
}

case class ThrowNull(node: Throw[_]) extends NodeVerificationFailure {
  override def code: String = "null"
  override def descInContext: String = "The value thrown here may be null."
  override def inlineDescWithSource(source: String): String =
    s"`$source` may throw null."
}

case class ScaleNegative(node: Scale[_]) extends NodeVerificationFailure {
  override def code: String = "scaleNeg"
  override def descInContext: String = "The scale value here may be negative."
  override def inlineDescWithSource(source: String): String =
    s"The scale in `$source` may be negative."
}

sealed trait ContractUnsatisfiable
    extends NodeVerificationFailure
    with BipConstructorFailure
    with FramedProofFailure

case class NontrivialPreconditionUnsatisfiable(node: Node[_])
    extends ContractUnsatisfiable {
  override def code: String = "unsatisfiable"
  override def descInContext: String =
    "The precondition of this contract may be unsatisfiable (equivalent to false). If this is intentional, replace it with `requires false`."
  override def inlineDescWithSource(source: String): String =
    s"The precondition in `$source` may be unsatisfiable."
}

case class NontrivialPostconditionUnsatisfiable(node: Node[_])
    extends ContractUnsatisfiable {
  override def code: String = "postUnsatisfiable"
  override def descInContext: String =
    "The postcondition of this contract may be unsatisfiable (equivalent to false). If this is intentional, replace it with `ensures false`."
  override def inlineDescWithSource(source: String): String =
    s"The postcondition in `$source` may be unsatisfiable."
}

// from DetectDeadCode
case class DeadBranch(node: Node[_], branchKind: String)
    extends NodeVerificationFailure with ContractedFailure with KernelFailure {
  override def code: String = "deadBranch"
  override def descInContext: String =
    s"The $branchKind is dead — the verifier proved this code path cannot be reached under the current specification (preconditions, assumptions, and invariants). This may be a false-positive if there are other verification errors."
  override def inlineDescWithSource(source: String): String =
    s"$branchKind is dead: `$source` cannot be reached under the current specification."
}

sealed trait UnsafeCoercion extends NodeVerificationFailure
case class CoerceRatZFracFailed(node: Expr[_]) extends UnsafeCoercion {
  override def code: String = "ratZfrac"
  override def descInContext: String =
    "Rational may exceed the bounds of zfrac: [0, 1]"
  override def inlineDescWithSource(source: String): String =
    s"`$source` may exceed the bounds of zfrac: [0, 1]."
}
case class CoerceRatFracFailed(node: Expr[_]) extends UnsafeCoercion {
  override def code: String = "ratFrac"
  override def descInContext: String =
    "Rational may exceed the bounds of frac: (0, 1]"
  override def inlineDescWithSource(source: String): String =
    s"`$source` may exceed the bounds of frac: (0, 1]."
}
case class CoerceZFracFracFailed(node: Expr[_]) extends UnsafeCoercion {
  override def code: String = "zfracFrac"
  override def descInContext: String = "zfrac may be zero."
  override def inlineDescWithSource(source: String): String =
    s"`$source` may be zero."
}
case class NonNullCoercionError(node: Node[_])
    extends UnsafeCoercion with NodeVerificationFailure {
  override def code: String = "arrayPtrNull"

  override def descInContext: String =
    "Pointer may be null and an array typed variable may not be null."

  override def inlineDescWithSource(source: String): String =
    s"Pointer in `$source` may be null, but arrays may not be null."
}

sealed trait JavaAnnotationFailure extends VerificationFailure
sealed trait JavaConstructorFailure extends VerificationFailure
sealed trait JavaImplicitConstructorFailure extends VerificationFailure

sealed trait BipConstructorFailure extends JavaConstructorFailure
sealed trait BipTransitionFailure extends JavaAnnotationFailure

sealed trait BipTransitionContractFailure
    extends BipTransitionFailure with WithContractFailure {
  def transition: BipTransition[_]
  def failure: ContractFailure

  override final def node: Node[_] = transition.signature
  def signature: BipTransitionSignature[_] = transition.signature

  override def desc: String =
    Message.messagesInContext(
      (signature.o, "In the following transition,"),
      (transition.o, s"with the following update function, $descInContext,"),
      (failure.node.o, failure.descCompletion + errUrl),
    )
}

case class BipComponentInvariantNotEstablished(
    failure: ContractFailure,
    node: BipConstructor[_],
) extends BipConstructorFailure with WithContractFailure {
  override def baseCode: String = "bipComponentInvariantNotEstablished"
  override def descInContext: String =
    "In this constructor the component invariant is not established, since"
  override def inlineDescWithSource(node: String, failure: String): String =
    s"The component invariant cannot be established in $node, since $failure"
}

case class BipStateInvariantNotEstablished(
    failure: ContractFailure,
    node: BipConstructor[_],
) extends BipConstructorFailure with WithContractFailure {
  override def baseCode: String = "bipStateInvariantNotEstablished"
  override def descInContext: String =
    "In this constructor the invariant of the state is not established, since"
  override def inlineDescWithSource(node: String, failure: String): String =
    s"The state invariant is not established in $node, since $failure"
}

case class BipComponentInvariantNotMaintained(
    failure: ContractFailure,
    transition: BipTransition[_],
) extends BipTransitionContractFailure {
  override def baseCode: String = "bipComponentInvariantNotMaintained"
  override def descInContext: String =
    "the invariant of the component is not maintained, since"
  override def inlineDescWithSource(node: String, failure: String): String =
    s"The component invariant is not maintained in $node, since $failure"
}

case class BipStateInvariantNotMaintained(
    failure: ContractFailure,
    transition: BipTransition[_],
) extends BipTransitionContractFailure {
  override def baseCode: String = "bipStateInvariantNotMaintained"
  override def descInContext: String =
    "the invariant of the state is not maintained, since"
  override def inlineDescWithSource(node: String, failure: String): String =
    s"The state invariant is not maintained in $node, since $failure"
}

case class BipTransitionPostconditionFailure(
    failure: ContractFailure,
    transition: BipTransition[_],
) extends BipTransitionContractFailure {
  override def baseCode: String = "bipTransitionPostconditionFailure"
  override def descInContext: String = "the postcondition does not hold, since"
  override def inlineDescWithSource(node: String, failure: String): String =
    s"The postcondition of $node does not hold, since $failure"
}

case class BipTransitionPreconditionUnsatisfiable(node: BipTransition[_])
    extends BipTransitionFailure with NodeVerificationFailure {
  override def code: String = "bipTransitionPreconditionUnsatisfiable"
  override def descInContext: String =
    "The precondition of this transition is unsatisfiable (equivalent to false)."

  override def inlineDescWithSource(source: String): String =
    s"Precondition unsatisfiable for transition `$source`"
}

case class BipTransitionPostconditionUnsatisfiable(node: BipTransition[_])
    extends BipTransitionFailure with NodeVerificationFailure {
  override def code: String = "bipTransitionPostconditionUnsatisfiable"
  override def descInContext: String =
    "The postcondition of this transition is unsatisfiable (equivalent to false)."

  override def inlineDescWithSource(source: String): String =
    s"Postcondition unsatisfiable for transition `$source`"
}

trait BipOutgoingDataContractUnsatisfiable
    extends JavaAnnotationFailure with NodeVerificationFailure

case class BipOutgoingDataPreconditionUnsatisfiable(node: BipOutgoingData[_])
    extends BipOutgoingDataContractUnsatisfiable {
  override def code: String = "bipOutgoingDataPreconditionUnsatisfiable"
  override def descInContext: String =
    "The precondition of this outgoing data is unsatisfiable (equivalent to false)."

  override def inlineDescWithSource(source: String): String =
    s"Precondition unsatisfiable for outgoing data `$source`"
}

case class BipOutgoingDataPostconditionUnsatisfiable(node: BipOutgoingData[_])
    extends BipOutgoingDataContractUnsatisfiable {
  override def code: String = "bipOutgoingDataPostconditionUnsatisfiable"
  override def descInContext: String =
    "The postcondition of this outgoing data is unsatisfiable (equivalent to false)."

  override def inlineDescWithSource(source: String): String =
    s"Postcondition unsatisfiable for outgoing data `$source`"
}

trait BipGuardContractUnsatisfiable
    extends JavaAnnotationFailure with NodeVerificationFailure

case class BipGuardPreconditionUnsatisfiable(node: BipGuard[_])
    extends BipGuardContractUnsatisfiable {
  override def code: String = "bipGuardPreconditionUnsatisfiable"
  override def descInContext: String =
    "The precondition of this guard (consisting of only the component invariant) is unsatisfiable (equivalent to false)."
  override def inlineDescWithSource(source: String): String =
    s"Precondition unsatisfiable for guard `$source`"
}

case class BipGuardPostconditionUnsatisfiable(node: BipGuard[_])
    extends BipGuardContractUnsatisfiable {
  override def code: String = "bipGuardPostconditionUnsatisfiable"
  override def descInContext: String =
    "The postcondition of this guard (consisting of only the component invariant) is unsatisfiable (equivalent to false)."
  override def inlineDescWithSource(source: String): String =
    s"Postcondition unsatisfiable for guard `$source`"
}

sealed trait BipGlueFailure extends VerificationFailure
sealed trait BipSynchronizationFailure extends BipGlueFailure
case class TransitionPreconditionFailed(
    synchronization: BipTransitionSynchronization[_],
    transition: BipTransition[_],
    failure: ContractFailure,
) extends BipSynchronizationFailure with WithContractFailure {

  override def node: Node[_] = transition.signature
  override def baseCode: String = "bipTransitionPreconditionFailed"
  override def desc: String =
    Message.messagesInContext(
      (
        synchronization.o,
        s"In this context there is a synchronization, in which the following ${synchronization
            .transitions.size} transitions and ${synchronization.wires.size} data wires participate:",
      ) +:
        (synchronization.transitions.zipWithIndex.map { case (t, i) =>
          (t.decl.signature.o, s"transition ${i + 1},")
        } ++ synchronization.wires.zipWithIndex.map { case (w, i) =>
          (w.o, s"data wire ${i + 1},")
        }) :+
        (
          transition.signature.o,
          "the precondition of this transition does not hold, since",
        ) :+ (failure.node.o, s"${failure.descCompletion} $errUrl"): _*
    )

  // Unused
  override def descInContext: String = ???

  override def inlineDescWithSource(node: String, failure: String): String =
    s"Precondition of $node does not hold, in a particular synchronization, since $failure"
}

case class UnreachableReachedError(node: Node[_])
    extends NodeVerificationFailure {
  override def code: String = "unreachable"

  override def descInContext: String =
    "Location marked as unreachable was reached"

  override def inlineDescWithSource(source: String): String =
    s"Location `$source` was reached but was marked unreachable"
}

trait Blame[-T <: VerificationFailure] {
  def blame(error: T): Unit
}

case class FilterExpectedErrorBlame(
    otherwise: Blame[VerificationFailure],
    expectedError: ExpectedError,
) extends Blame[VerificationFailure] {
  override def blame(error: VerificationFailure): Unit =
    if (expectedError.errorCode.r.matches(error.code)) {
      expectedError.trip(error)
    } else { otherwise.blame(error) }
}

case object BlamePathError extends SystemError {
  override def text: String =
    "The accounting for a pre- or postcondition is wrong: the path is empty before the layered blames are resolved, or an empty path was expected but it is not."
}

case object PostBlameSplit {
  def apply[T >: PostconditionFailed <: VerificationFailure](
      blames: Map[AccountedDirection, Blame[PostconditionFailed]],
      default: Blame[T],
  ): PostBlameSplit[T] = new PostBlameSplit(blames, default)

  def left[T >: PostconditionFailed <: VerificationFailure](
      left: Blame[PostconditionFailed],
      right: Blame[T],
  ): PostBlameSplit[T] =
    new PostBlameSplit(Map(FailLeft -> left, FailRight -> right), right)

  def right[T >: PostconditionFailed <: VerificationFailure](
      left: Blame[T],
      right: Blame[PostconditionFailed],
  ): PostBlameSplit[T] =
    new PostBlameSplit(Map(FailLeft -> left, FailRight -> right), left)
}

case class PostBlameSplit[T >: PostconditionFailed <: VerificationFailure](
    blames: Map[AccountedDirection, Blame[PostconditionFailed]],
    default: Blame[T],
) extends Blame[T] {
  override def blame(error: T): Unit =
    error match {
      case PostconditionFailed(path, failure, invokable) =>
        path match {
          case Nil => throw BlamePathError
          case FailLeft +: tail =>
            blames(FailLeft)
              .blame(PostconditionFailed(tail, failure, invokable))
          case FailRight +: tail =>
            blames(FailRight)
              .blame(PostconditionFailed(tail, failure, invokable))
        }
      case other => default.blame(other)
    }

  def checkConsistency(predicate: AccountedPredicate[_]): Unit =
    predicate match {
      case UnitAccountedPredicate(_) =>
        throw Unreachable("PostBlameSplit with UnitAccountedPredicate")
      case SplitAccountedPredicate(left, right) =>
        blames(FailLeft) match {
          case s: PostBlameSplit[_] => s.checkConsistency(left)
          case _ =>
        }
        blames(FailRight) match {
          case s: PostBlameSplit[_] => s.checkConsistency(right)
          case _ =>
        }
    }
}

case object PreBlameSplit {
  def apply[T >: PreconditionFailed <: VerificationFailure](
      blames: Map[AccountedDirection, Blame[PreconditionFailed]],
      default: Blame[T],
  ): PreBlameSplit[T] = new PreBlameSplit(blames, default)

  def left[T >: PreconditionFailed <: VerificationFailure](
      left: Blame[PreconditionFailed],
      right: Blame[T],
  ): PreBlameSplit[T] =
    new PreBlameSplit(Map(FailLeft -> left, FailRight -> right), right)

  def right[T >: PreconditionFailed <: VerificationFailure](
      left: Blame[T],
      right: Blame[PreconditionFailed],
  ): PreBlameSplit[T] =
    new PreBlameSplit(Map(FailLeft -> left, FailRight -> right), left)
}

case class PreBlameSplit[T >: PreconditionFailed <: VerificationFailure](
    blames: Map[AccountedDirection, Blame[PreconditionFailed]],
    default: Blame[T],
) extends Blame[T] {
  override def blame(error: T): Unit =
    error match {
      case PreconditionFailed(path, failure, invokable) =>
        path match {
          case Nil => throw BlamePathError
          case FailLeft +: tail =>
            blames(FailLeft).blame(PreconditionFailed(tail, failure, invokable))
          case FailRight +: tail =>
            blames(FailRight)
              .blame(PreconditionFailed(tail, failure, invokable))
        }
      case other => default.blame(other)
    }

  def checkConsistency(predicate: AccountedPredicate[_]): Unit =
    predicate match {
      case UnitAccountedPredicate(_) =>
        throw Unreachable("PreBlameSplit with UnitAccountedPredicate")
      case SplitAccountedPredicate(left, right) =>
        blames(FailLeft) match {
          case s: PreBlameSplit[_] => s.checkConsistency(left)
          case _ =>
        }
        blames(FailRight) match {
          case s: PreBlameSplit[_] => s.checkConsistency(right)
          case _ =>
        }
    }
}

case class BlameUnreachable(message: String, failure: VerificationFailure)
    extends VerificationError.SystemError {
  def text: String =
    s"An error condition was reached, which should be statically unreachable. $message. Inner failure:\n${failure
        .toString.split('\n').mkString(" > ", "\n > ", "")}"
}

case class PanicBlame(message: String) extends Blame[VerificationFailure] {
  override def blame(error: VerificationFailure): Unit =
    throw BlameUnreachable(message, error)
}

object NeverNone
    extends PanicBlame(
      "get in `opt == none ? _ : get(opt)` should always be ok."
    )
object NoZeroDiv
    extends PanicBlame("denominator of division is guaranteed not to be zero.")
object FramedSeqIndex
    extends PanicBlame(
      "access in `∀i. 0 <= i < |xs| ==> ...xs[i]...` should never be out of bounds"
    )
object FramedArrIndex
    extends PanicBlame(
      "access in `∀i. 0 <= i < xs.length ==> Perm(xs[i], read) ** ...xs[i]...` should always be ok"
    )
object FramedVectorIndex
    extends PanicBlame(
      "access in `∀i. 0 <= i < xs.length ==> ...xs[i]...` should never be out of bounds"
    )
object IteratedArrayInjective
    extends PanicBlame(
      "access in `∀*i. 0 <= i < xs.length ==> Perm(xs[i], _)` should always be injective"
    )
object IteratedPtrInjective
    extends PanicBlame(
      "access in `∀*i. Perm(xs[i], _)` should always be injective"
    )
object FramedArrLoc extends PanicBlame("Bounds and non-nullness are ensured.")
object FramedArrLength
    extends PanicBlame(
      "length query in `arr == null ? _ : arr.length` should always be ok."
    )
object FramedPtrBlockLength
    extends PanicBlame(
      "length query in `p == null ? _ : \\pointer_block_length(p)` should always be ok."
    )
object FramedPtrBlockOffset
    extends PanicBlame(
      "offset query in `p == null ? _ : \\pointer_block_offset(p)` should always be ok."
    )
object FramedMapGet
    extends PanicBlame(
      "access in `∀k. k \\in m.keys ==> ...m[k]...` should always be ok."
    )
object FramedGetLeft
    extends PanicBlame("left in `e.isLeft ? e.left : ...` should always be ok.")
object FramedGetRight
    extends PanicBlame(
      "right in `e.isLeft ? ... : e.right` should always be ok."
    )
object AbstractApplicable
    extends PanicBlame(
      "the postcondition of an abstract applicable is not checked, and hence cannot fail."
    )
object TriggerPatternBlame
    extends PanicBlame(
      "patterns in a trigger are not evaluated, but schematic, so any blame in a trigger is never applied."
    )
object TrueSatisfiable
    extends PanicBlame("`requires true` is always satisfiable.")
object FramedPtrOffset
    extends PanicBlame(
      "pointer arithmetic in (0 <= \\pointer_block_offset(p)+i < \\pointer_block_length(p)) ? p+i : _ should always be ok."
    )
object FramedByForPerm
    extends PanicBlame(
      "Heap value access should be ok inside a forperm that frames it."
    )

object AssignLocalOk extends PanicBlame("Assigning to a local can never fail.")
object DerefAssignTarget
    extends PanicBlame(
      "Assigning to a field should trigger an error on the assignment, and not on the dereference."
    )
object DerefPerm
    extends PanicBlame(
      "Dereferencing a field in a permission should trigger an error on the permission, not on the dereference."
    )
object ArrayPerm
    extends PanicBlame(
      "Subscripting an array in a permission should trigger an error on the permission, not on the dereference."
    )
object UnresolvedDesignProblem
    extends PanicBlame(
      "The design does not yet accommodate passing a meaningful blame here."
    )
object PointsToDeref
    extends PanicBlame(
      "The permission has already been ensured and thus cannot be insufficient."
    )

object JavaArrayInitializerBlame
    extends PanicBlame(
      "The explicit initialization of an array in Java should never generate an assignment that exceeds the bounds of the array"
    )

object NonNullPointerNull
    extends PanicBlame("A non-null pointer can never be null")

object LLVMSretPerm
    extends PanicBlame(
      "Contracts always contain write-permission for function-arguments with an LLVM sret-attribute."
    )

object UnsafeDontCare {
  case class Satisfiability(reason: String)
      extends UnsafeDontCare[ContractUnsatisfiable]
  case class Contract(reason: String) extends UnsafeDontCare[ContractedFailure]
  case class Invocation(reason: String)
      extends UnsafeDontCare[InvocationFailure]
}

trait UnsafeDontCare[T <: VerificationFailure]
    extends Blame[T] with LazyLogging {
  def reason: String

  override def blame(error: T): Unit = {
    logger.debug(s"We do not care about ${error.code} here, since $reason:")
    logger.debug(error.toString)
  }
}

case class NoContext(inner: Blame[PreconditionFailed])
    extends Blame[InvocationFailure] {
  override def blame(error: InvocationFailure): Unit =
    error match {
      case pre: PreconditionFailed => inner.blame(pre)
      case ctx: ContextEverywhereFailedInPre =>
        PanicBlame(
          "Function or method does not list any context_everywhere clauses, so cannot fail on a context_everywhere clause."
        ).blame(ctx)
    }
}

case class InvalidEvalReached(node: Node[_])
    extends InvocationFailure with NodeVerificationFailure {
  override def code: String = "InvalidEvalReached"
  override def descInContext: String =
    s"An invalid invocation was reached: '$node'."
  override def inlineDescWithSource(source: String): String =
    s"Invalid invocation `$source`."
}

// Adapters below here
case class PointerSubscriptToAddBlame(blame: Blame[PointerSubscriptError])
    extends Blame[PointerAddError] {
  override def blame(error: PointerAddError): Unit = {
    error match {
      case e @ PointerNull(_) => blame.blame(e)
      case e @ PointerBounds(_) => blame.blame(e)
    }
  }
}

case class InvocationToAssertFailedError(blame: Blame[InvocationFailure])
    extends Blame[AssertFailed] {
  override def blame(error: AssertFailed): Unit = {
    error match {
      case AssertFailed(_, n) => blame.blame(InvalidEvalReached(n))
    }
  }
}
