package vct.rewrite.lang

import com.typesafe.scalalogging.LazyLogging
import hre.util.ScopedStack
import vct.col.ast.util.ExpressionEqualityCheck.isConstantInt
import vct.col.ast.{
  CPPLocalDeclaration,
  Expr,
  FunctionInvocation,
  InstanceField,
  Perm,
  ProcedureInvocation,
  SeqSubscript,
  _,
}
import vct.col.origin._
import vct.col.ref.{LazyRef, Ref}
import vct.col.resolve.NotApplicable
import vct.col.resolve.ctx._
import vct.col.resolve.lang.CPP
import vct.col.typerules.TypeSize
import vct.col.rewrite.ParBlockEncoder.ParBlockNotInjective
import vct.col.rewrite.{Generation, ParBlockEncoder, Rewritten}
import vct.col.util.AstBuildHelpers.{assignLocal, _}
import vct.col.util.{AstBuildHelpers, SuccessionMap}
import vct.result.Message
import vct.result.VerificationError.{Unreachable, UserError}
import vct.rewrite.lang.LangSpecificToCol.NotAValue

import scala.collection.mutable

case object LangCPPToCol {
  // A branch of the model of the CUDA runtime (a call that may fail). It is
  // not user code, so DetectDeadCode does not check it.
  val CudaRuntimeLabel: LabelContext = LabelContext("cuda runtime")
  def cudaRuntimeBranch(o: Origin): Origin = o.withContent(CudaRuntimeLabel)
  private case class CudaKernelBlame(
      kernel: CPPCudaKernel[_],
      callable: Blame[CallableFailure],
  ) extends Blame[KernelFailure] {
    override def blame(error: KernelFailure): Unit =
      error match {
        case KernelCallableFailure(failure) => callable.blame(failure)
        case other => kernel.blame.blame(other)
      }
  }

  case class StreamUsesParameter(use: Expr[_]) extends UserError {
    override def code: String = "streamUsesLocal"
    override def text: String =
      use.o.messageInContext(
        "A stream may still use this parameter after the function returned. Use memory that is allocated instead."
      )
  }

  private case class StreamLocalBlame(
      call: Expr[_],
      local: CPPLocalDeclaration[_],
      callBlame: Blame[FrontendInvocationError],
  ) extends Blame[AssertFailed] {
    override def blame(error: AssertFailed): Unit =
      callBlame.blame(StreamUsesLocal(call, local))
  }

  private case class CudaSharedMemSizeBlame(
      launch: CPPCudaKernelLaunch[_],
      elementType: Type[_],
  ) extends Blame[DivByZero] {
    override def blame(error: DivByZero): Unit =
      launch.blame.blame(SharedMemTypeSizeMayBeZero(launch, elementType))
  }

  case class CudaMissingKernelDim(kernel: CPPCudaKernel[_]) extends UserError {
    override def code: String = "missingKernelDim"
    override def text: String =
      kernel.o.messageInContext(
        "This kernel has no `kernel_dim` clause. Add e.g. `kernel_dim 1;` to its contract to state how many dimensions (1, 2 or 3) of the grid and blocks it uses."
      )
  }

  case class CudaWrongKernelDim(dim: CPPGpuKernelDim[_]) extends UserError {
    override def code: String = "wrongKernelDim"
    override def text: String =
      dim.o.messageInContext("The kernel dimension must be 1, 2 or 3.")
  }

  case class CudaKernelDimOnNonKernel(dim: CPPGpuKernelDim[_])
      extends UserError {
    override def code: String = "kernelDimOnNonKernel"
    override def text: String =
      dim.o.messageInContext(
        "`kernel_dim` can only be used in the contract of a GPU kernel."
      )
  }

  case class PrintfFormatMismatch(n: Node[_], text0: String) extends UserError {
    override def code: String = "printfFormat"
    override def text: String = n.o.messageInContext(text0)
  }

  case class CudaDeviceMemoryOnHost(e: Expr[_]) extends UserError {
    override def code: String = "deviceMemoryOnHost"
    override def text: String =
      e.o.messageInContext(
        "Host code may not access device memory. (This pointer points to device memory: it was allocated with cudaMalloc, or declared `/*@ device @*/`.)"
      )
  }

  case class CudaHostMemoryToKernel(e: Expr[_]) extends UserError {
    override def code: String = "hostMemoryToKernel"
    override def text: String =
      e.o.messageInContext(
        "A kernel can only access device memory, but this points to host memory. (Device memory is allocated with cudaMalloc; a pointer to device memory that is passed around can be declared `/*@ device @*/`.)"
      )
  }

  case class CudaWrongMemoryKind(e: Expr[_], message: String)
      extends UserError {
    override def code: String = "wrongMemoryKind"
    override def text: String = e.o.messageInContext(message)
  }

  case class CudaWrongConstant(decl: Node[_]) extends UserError {
    override def code: String = "wrongConstantMemory"
    override def text: String =
      decl.o.messageInContext(
        "Globals of the device (__constant__, __device__) are supported for a number or a struct of numbers, or for an array of these with one dimension and a constant size."
      )
  }

  /** Reading a number in constant memory */
  private case class ConstantMemoryDeref(local: CPPLocal[_])
      extends Blame[PointerDerefError] {
    override def blame(error: PointerDerefError): Unit =
      error match {
        case PointerUninitialized(_) =>
          local.blame.blame(FieldUninitialized(local))
        case _ => local.blame.blame(ConstantMemoryInsufficientPermission(local))
      }
  }

  /** Reading an element of a table in constant memory */
  private case class ConstantTableBounds(sub: AmbiguousSubscript[_])
      extends Blame[InvocationFailure] {
    override def blame(error: InvocationFailure): Unit =
      sub.blame.blame(PointerBounds(sub))
  }

  /** Copying a local that is a struct */
  private case class StructLocalDeref(local: CPPLocal[_])
      extends Blame[PointerDerefError] {
    override def blame(error: PointerDerefError): Unit =
      error match {
        case PointerUninitialized(_) =>
          local.blame.blame(FieldUninitialized(local))
        case _ => local.blame.blame(StructLocalInsufficientPermission(local))
      }
  }

  private case class LaunchDimensionBlame(launch: CPPCudaKernelLaunch[_])
      extends Blame[ClassDerefError] {
    override def blame(error: ClassDerefError): Unit =
      launch.blame.blame(LaunchDimensionPermission(launch))
  }

  case class CudaConstantAssigned(e: Expr[_]) extends UserError {
    override def code: String = "constantMemoryAssigned"
    override def text: String =
      e.o.messageInContext(
        "Kernels can only read constant memory; the host writes it with cudaMemcpyToSymbol."
      )
  }

  case class CudaExtractBodyOnNonKernel(e: CPPGpuExtractBody[_])
      extends UserError {
    override def code: String = "extractBodyOnNonKernel"
    override def text: String =
      e.o.messageInContext(
        "`extract_body` can only be used in the contract of a GPU kernel."
      )
  }

  case class CudaKernelNotVoid(func: CPPFunctionDefinition[_])
      extends UserError {
    override def code: String = "kernelNotVoid"
    override def text: String =
      func.o.messageInContext("A CUDA kernel must return `void`.")
  }

  case class CudaWrongSharedMemory(decl: CPPLocalDeclaration[_])
      extends UserError {
    override def code: String = "wrongGPULocalType"
    override def text: String =
      decl.o.messageInContext(
        "Shared memory must be a variable of a primitive type (`__shared__ int x;`), an array with a constant size (`__shared__ int s[32];`) or an array without size declared `extern` (`extern __shared__ int s[];`), without an initializer."
      )
  }

  case class CudaIndexOutsideKernel(o: Origin) extends UserError {
    override def code: String = "gpuIndexOutsideKernel"
    override def text: String =
      o.messageInContext(
        "threadIdx, blockIdx, blockDim and gridDim can only be used inside a CUDA kernel."
      )
  }

  case class CudaNotDynamicSharedMem(e: Expr[_]) extends UserError {
    override def code: String = "notDynamicSharedMem"
    override def text: String =
      e.o.messageInContext(
        "`\\shared_mem_size` should reference a dynamic shared memory location."
      )
  }

  case class CudaUnsupportedBarrierPermission(e: Node[_]) extends UserError {
    override def code: String = "unsupportedBarrierPermission"
    override def text: String =
      e.o.messageInContext("This is unsupported for barrier for now.")
  }

  case class CudaRedistributingBarrier(
      v: CPPNameTarget[_],
      barrier: GpgpuBarrier[_],
      global: Boolean,
  ) extends UserError {
    override def code: String = "redistributingBarrier"
    override def text: String = {
      val fence =
        if (global)
          "global"
        else
          "local"
      barrier.o.messageInContext(
        s"Trying to redistribute `${v.name}` in a GPU barrier, but this needs the $fence memory fence."
      )
    }
  }

  case class CudaWrongLaunchDimension(e: Expr[_]) extends UserError {
    override def code: String = "wrongLaunchDimension"
    override def text: String =
      e.o.messageInContext(
        "A launch dimension must be an integer or a dim3 with fields x, y and z."
      )
  }

  private case class CPPMallocFailed(inv: CPPInvocation[_])
      extends Blame[ArraySizeError] {
    override def blame(error: ArraySizeError): Unit =
      inv.blame.blame(MallocSize(inv))
  }

  case class CudaRuntimeHelperMissing(n: Node[_], name: String)
      extends UserError {
    override def code: String = "cudaRuntimeHelperMissing"
    override def text: String =
      n.o.messageInContext(
        s"This needs `$name` from cuda_runtime.h; include <cuda_runtime.h>."
      )
  }

  case class CudaArgumentAssigns(assign: Node[_]) extends UserError {
    override def code: String = "cudaArgumentAssigns"
    override def text: String =
      assign.o.messageInContext(
        "An argument of a call of the CUDA runtime, or the size of a launch, cannot change a variable. Please do this before the call."
      )
  }

  case class CudaUnsupportedRuntimeCall(inv: CPPInvocation[_])
      extends UserError {
    override def code: String = "unsupportedCudaRuntimeCall"
    override def text: String =
      inv.o.messageInContext(
        "Only cudaMalloc(&p, n * sizeof(T)) and cudaMemcpy(dst, src, n * sizeof(T), kind) are supported, for element types for which cuda_runtime.h has a helper."
      )
  }

  case class CPPUnsupportedMalloc(c: Expr[_]) extends UserError {
    override def code: String = "unsupportedMalloc"
    override def text: String =
      c.o.messageInContext(
        "Only 'malloc' of the form '(t *) malloc(n * sizeof(t))' is supported."
      )
  }

  case class PointerElementSizes(c: Expr[_]) extends UserError {
    override def code: String = "unsupportedCast"
    override def text: String =
      c.o.messageInContext(
        "Casting between pointers to numbers of different sizes is not supported"
      )
  }

  case class CPPUnsupportedCast(c: Expr[_]) extends UserError {
    override def code: String = "unsupportedCast"
    override def text: String =
      c.o.messageInContext("This cast is not supported")
  }

  /** Calls of member functions: the implicit precondition `this != NULL` and
    * the implicit field permissions of constructors come before the contract of
    * the user.
    */
  case class MemberCallBlame(
      node: Node[_],
      blame: Blame[FrontendInvocationError],
  ) extends Blame[InvocationFailure] {
    override def blame(error: InvocationFailure): Unit =
      error match {
        case PreconditionFailed(FailLeft +: _, _, _) =>
          blame.blame(MemberFunctionOnNull(node))
        case PreconditionFailed(FailRight +: FailRight +: path, failure, n) =>
          blame.blame(PreconditionFailed(path, failure, n))
        case other => blame.blame(other)
      }
  }

  case class CudaSeveralDevices(choice: Node[_], before: Node[_])
      extends UserError {
    override def code: String = "cudaSeveralDevices"
    override def text: String =
      Message.messagesInContext(
        choice.o ->
          "Programs that use several GPUs are not supported: a program may only choose its GPU once, before it uses it, ...",
        before.o -> "... but the program may already use a GPU here.",
      )
  }

  case class CudaLaunchNotAKernel(launch: CPPCudaKernelLaunch[_])
      extends UserError {
    override def code: String = "launchNotAKernel"
    override def text: String =
      launch.o.messageInContext("Only a `__global__` function can be launched.")
  }

  case class CudaNotAHostFunction(launch: CPPCudaKernelLaunch[_])
      extends UserError {
    override def code: String = "cudaNotAHostFunction"
    override def text: String =
      launch.o.messageInContext(
        "The second argument of cudaLaunchHostFunc must be the name of a function with a body that runs on the host."
      )
  }

  case class CudaInHostFunction(call: Node[_]) extends UserError {
    override def code: String = "cudaInHostFunction"
    override def text: String =
      call.o.messageInContext(
        "A function that is given to a stream with cudaLaunchHostFunc cannot use CUDA."
      )
  }

  case class CudaMultipleDynamicSharedMemory(launch: CPPCudaKernelLaunch[_])
      extends UserError {
    override def code: String = "multipleDynamicSharedMemory"
    override def text: String =
      launch.o.messageInContext(
        "This kernel declares more than one `extern __shared__` array, which is not supported."
      )
  }

  private case class WrongCPPType(decl: CPPLocalDeclaration[_])
      extends UserError {
    override def code: String = "wrongCPPType"
    override def text: String =
      decl.o
        .messageInContext(s"This declaration has a type that is not supported.")
  }

  private case class UnexpectedCPPTypeError(declType: Type[_], init: Expr[_])
      extends UserError {
    override def code: String = "unexpectedCPPTypeError"
    override def text: String =
      init.o.messageInContext(
        s"Expected the type of this expression to be `$declType`, but got ${init.t}"
      )
  }

  private case class LambdaDefinitionUnsupported(lambda: CPPLambdaDefinition[_])
      extends UserError {
    override def text: String =
      lambda.o.messageInContext(
        "Lambda expressions are only supported as parameters for invocations of SYCL's submit and parallel_for methods."
      )
    override def code: String = "unsupportedLambdaDefinition"
  }

  private case class CPPDoubleContracted(
      decl: CPPGlobalDeclaration[_],
      defn: CPPFunctionDefinition[_],
  ) extends UserError {
    override def code: String = "multipleContracts"
    override def text: String =
      Message.messagesInContext(
        defn.o -> "This method has a non-empty contract at its definition, ...",
        decl.o -> "... but its forward declaration also has a contract.",
      )
  }

  private abstract class CPPInvocationBlame(kind: String)
      extends Blame[InvocationFailure] {
    def preconditionFailed(error: PreconditionFailed): Unit

    override def blame(error: InvocationFailure): Unit =
      error match {
        case predErr @ PreconditionFailed(_, _, _) =>
          preconditionFailed(predErr)
        case ContextEverywhereFailedInPre(_, _) =>
          PanicBlame(
            s"${kind.capitalize} do not contain context_everywhere clauses, so cannot fail on a context_everywhere clause."
          ).blame(error)
      }
  }

  private case class ImpossibleDivByZeroBlame() extends Blame[DivByZero] {
    override def blame(error: DivByZero): Unit =
      error.node.o match {
        case o if o.find[NDRangeDimensionCheck.type].isDefined =>
          PanicBlame(o.messageInContext(
            "Division by zero is possible when dividing the global range dimension " +
              "by the local range dimension, but it was already asserted that this is actually impossible."
          )).blame(error)
        case _ =>
          PanicBlame(
            "Division by zero is possible here, but it is actually impossible."
          ).blame(error)
      }
  }

  private case class KernelLambdaRunMethodBlame(
      kernelLambda: CPPLambdaDefinition[_]
  ) extends Blame[CallableFailure] {
    override def blame(error: CallableFailure): Unit =
      error match {
        case PostconditionFailed(path, failure, node) =>
          kernelLambda.blame.blame(SYCLKernelLambdaFailure(
            KernelPostconditionFailed(failure, kernelLambda)
          ))
        case error: DeadBranch =>
          kernelLambda.blame.blame(SYCLKernelLambdaFailure(error))
        case error: TerminationMeasureFailed =>
          PanicBlame("Kernel lambdas do not have a termination measure yet")
            .blame(error)
        case ContextEverywhereFailedInPost(failure, node) =>
          PanicBlame(
            "Kernel lambdas do not have context_everywhere specifications"
          ).blame(error)
        case SignalsFailed(failure, node) =>
          PanicBlame("Kernel lambdas cannot throw exceptions").blame(error)
        case ExitsFailed(failure, node, _) =>
          PanicBlame("Kernel lambdas cannot stop the program").blame(error)
        case ExceptionNotInSignals(node) =>
          PanicBlame("Kernel lambdas cannot throw exceptions").blame(error)
      }
  }

  private case class SYCLReassigningOfVariableUnsupported(
      objectName: String,
      codeExtension: String,
      ass: PreAssignExpression[_],
  ) extends UserError {
    override def code: String = "syclUnsupportedReassigningOf" + codeExtension
    override def text: String =
      ass.o.messageInContext(
        s"Reassigning variables holding a SYCL " + objectName +
          " is not supported."
      )
  }

  private case class SYCLReassigningOfReadonlyAccessor(
      ass: PreAssignExpression[_]
  ) extends UserError {
    override def code: String = "syclUnsupportedReassigningOfReadonlyAccessor"
    override def text: String =
      ass.o.messageInContext(
        s"Reassigning (an element of) a readonly data accessor is not allowed."
      )
  }

  private case class SYCLContractForCommandGroupUnsupported(
      contract: ApplicableContract[_]
  ) extends UserError {
    override def code: String = "syclContractForCommandGroupUnsupported"
    override def text: String =
      contract.o.messageInContext(
        s"Contracts above SYCL command groups are not supported."
      )
  }

  private case class SYCLGivenYieldsOnSYCLMethodsUnsupported(
      inv: CPPInvocation[_]
  ) extends UserError {
    override def code: String = "syclGivenYieldsOnSYCLMethodsUnsupported"
    override def text: String =
      inv.o.messageInContext(
        s"Given and yields annotations are not supported for calls to built-in SYCL methods."
      )
  }

  private case class SYCLNoMultipleKernels(
      decl1: Statement[_],
      decl2: CPPInvocation[_],
  ) extends UserError {
    override def code: String = "syclNoMultipleKernels"
    override def text: String =
      Message.messagesInContext(
        decl2.o ->
          "This kernel declaration is not allowed, as only one kernel declaration is allowed per command group, ...",
        decl1.o -> "... and there is already a kernel declared here.",
      )
  }

  private case class SYCLMissingKernel(decl: Statement[_]) extends UserError {
    override def code: String = "syclMissingKernel"
    override def text: String =
      decl.o.messageInContext(
        s"There is no kernel declaration in this command group."
      )
  }

  private case class SYCLNoExtraCodeInCommandGroup(decl: Statement[_])
      extends UserError {
    override def code: String = "syclNoExtraCodeInCommandGroup"
    override def text: String =
      decl.o.messageInContext(
        s"Non-SYCL code inside command group declarations is not supported."
      )
  }

  private case class SYCLIncorrectParallelForLambdaArgument(o: Origin)
      extends UserError {
    override def code: String = "syclIncorrectParallelForLambdaArgument"
    override def text: String =
      o.messageInContext(
        "The second parameter for the parallel_for method, which is a lambda method, " +
          "only takes one (nd_)item argument, which should match the first (nd_)range parameter of the parallel_for method."
      )
  }

  private case class SYCLItemMethodInvocationBlame(inv: CPPInvocation[_])
      extends CPPInvocationBlame("SYCL item methods") {
    override def preconditionFailed(error: PreconditionFailed): Unit =
      inv.blame.blame(SYCLItemMethodPreconditionFailed(error.node))
  }

  private case class SYCLItemMethodSeqBoundFailureBlame(inv: CPPInvocation[_])
      extends Blame[SeqBoundFailure] {
    private case class SYCLItemMethodSeqBoundNegativeError() extends UserError {
      override def code: String = "syclItemMethodSeqBoundNegative"
      override def text: String =
        inv.o.messageInContext("The dimension parameter may not be negative.")
    }

    private case class SYCLItemMethodSeqBoundExceedsLengthError()
        extends UserError {
      override def code: String = "syclItemMethodSeqBoundExceedsLength"
      override def text: String =
        inv.o.messageInContext(
          "The dimension parameter should be smaller than the number of dimensions in the (nd_)item.."
        )
    }

    override def blame(error: SeqBoundFailure): Unit =
      error match {
        case SeqBoundNegative(_) => throw SYCLItemMethodSeqBoundNegativeError()
        case SeqBoundExceedsLength(_) =>
          throw SYCLItemMethodSeqBoundExceedsLengthError()
      }
  }

  private case class SYCLKernelForkNull(node: Fork[_]) extends UserError {
    override def code: String = "syclKernelForkNull"
    override def text: String =
      node.o.messageInContext(
        "This event variable might not be linked to a kernel submission to a queue."
      )
  }

  private case object RangeDimensionCheck extends OriginContent
  private case object NDRangeDimensionCheck extends OriginContent

  private def RangeDimensionCheckOrigin(o: Origin): Origin =
    o.where(name = "RangeDimensionCheck").withContent(RangeDimensionCheck)

  private def NDRangeDimensionCheckOrigin(
      o: Origin,
      dimension: Option[Int] = None,
  ): Origin =
    o.where(
      name = "NDRangeDimensionCheck",
      context = s"range dimension ${dimension.getOrElse("?")}",
    ).withContent(NDRangeDimensionCheck)

  private case class SYCLKernelPreconditionNotEstablished(
      error: WithContractFailure
  ) extends UserError {
    override def code: String = "syclKernelForkPre"
    override def text: String =
      (error.failure, error.failure.node.o) match {
        case (ContractFalse(_), o)
            if o.find[RangeDimensionCheck.type].isDefined =>
          o.messageInContext(
            "All range dimensions should be greater or equal to zero."
          )
        case (ContractFalse(_), o)
            if o.find[NDRangeDimensionCheck.type].isDefined =>
          o.messageInContext(
            "Every global range dimension should be divisible by the local range dimension at the same index," +
              " and the local range dimension should be greater than 0 to avoid division by zero. " +
              "All global range dimensions should be greater or equal to zero."
          )
        case _ =>
          Message.messagesInContext(
            (
              error.node.o,
              "The precondition of the kernel may not hold, since ...",
            ),
            (error.failure.node.o, "... " + error.failure.descCompletion),
          )
      }
  }

  private case class SYCLKernelForkBlame(kernel: CPPLambdaDefinition[_])
      extends Blame[ForkFailure] {
    override def blame(error: ForkFailure): Unit =
      error match {
        case ForkNull(node) => throw SYCLKernelForkNull(node)
        case RunnableNotIdle(_) =>
          PanicBlame(
            "This kernel submission has been forked already. This should not happen."
          ).blame(error)
        case e @ RunnablePreconditionNotEstablished(_, _) =>
          throw SYCLKernelPreconditionNotEstablished(e)
      }
  }

  private case class SYCLKernelJoinBlame() extends Blame[JoinFailure] {
    private case class KernelJoinError(error: JoinFailure) extends UserError {
      override def code: String = "kernelJoinNull"
      override def text: String =
        "This event variable might be null or no longer be linked to a kernel submission to a queue."
    }
    override def blame(error: JoinFailure): Unit = throw KernelJoinError(error)
  }

  private case class SYCLKernelParBlockFailureBlame(
      kernel: CPPLambdaDefinition[_]
  ) extends Blame[ParBlockFailure] {
    override def blame(error: ParBlockFailure): Unit =
      error match {
        case ParPredicateNotInjective(_, predicate) =>
          kernel.blame.blame(SYCLKernelLambdaFailure(
            KernelPredicateNotInjective(kernel, predicate)
          ))
        case preFailed @ ParPreconditionFailed(_, _) =>
          throw SYCLKernelPreconditionNotEstablished(preFailed)
        case ParBlockPostconditionFailed(failure, _) =>
          kernel.blame.blame(SYCLKernelLambdaFailure(
            KernelPostconditionFailed(failure, kernel)
          ))
        case ParBlockMayNotThrow(_) =>
          PanicBlame(
            "Please don't throw exceptions from a gpgpu kernel, it's not polite."
          ).blame(error)
        case ParPreconditionUnsatisfiable(_) |
            ParBlockPostconditionUnsatisfiable(_) =>
        // Ignored for now, should update when the rewritten SYCL support is merged in
      }
  }

  private case class SYCLKernelRangeInvalidBlame()
      extends CPPInvocationBlame("SYCL kernel constructors") {
    private case class KernelRangeInvalidError(error: PreconditionFailed)
        extends UserError {
      override def code: String = "syclKernelRangeInvalid"

      override def text: String =
        error.failure.node.o match {
          case o if o.find[RangeDimensionCheck.type].isDefined =>
            o.messageInContext(
              "All range dimensions should be greater or equal to zero."
            )
          case o if o.find[NDRangeDimensionCheck.type].isDefined =>
            o.messageInContext(
              "Every global range dimension should be divisible by the local range dimension at the same index," +
                " and the local range dimension should be greater than 0 to avoid division by zero. " +
                "All global range dimensions should be greater or equal to zero."
            )
          case _ =>
            Message.messagesInContext(
              (error.node.o, "Precondition may not hold, since ..."),
              (error.failure.node.o, "... " + error.failure.descCompletion),
            )
        }
    }

    def preconditionFailed(error: PreconditionFailed): Unit =
      throw KernelRangeInvalidError(error)
  }

  private case class SYCLBufferConstructionFailed(inv: CPPInvocation[_])
      extends UserError {
    override def code: String = "syclBufferConstructionFailed"

    override def text: String =
      inv.o.messageInContext(
        "This buffer cannot be constructed because there is insufficient permission to copy and exclusively claim the hostData. " +
          "Write permission to the hostData over the entire bufferRange is required."
      )
  }

  private case class SYCLBufferConstructionInvocationBlame(
      inv: CPPInvocation[_]
  ) extends CPPInvocationBlame("SYCL buffer constructors") {
    override def preconditionFailed(error: PreconditionFailed): Unit =
      throw SYCLBufferConstructionFailed(inv)
  }

  private case class SYCLBufferConstructionFoldFailedBlame(
      inv: CPPInvocation[_]
  ) extends Blame[FoldFailed] {
    override def blame(error: FoldFailed): Unit =
      throw SYCLBufferConstructionFailed(inv)
  }

  private case class SYCLBufferDestructionFailed(
      bufferDecl: Variable[_],
      scope: CPPLifetimeScope[_],
  ) extends UserError {
    override def code: String = "syclBufferDestructionFailed"
    override def text: String =
      Message.messagesInContext(
        bufferDecl.o ->
          "This buffer cannot be destroyed at the end of this scope, ...",
        scope.o ->
          "... because the contents of the buffer cannot be copied back to the hostData memory due to insufficient permission to the hostData at the end of this scope.",
      )
  }

  private case class SYCLBufferDestructionInvocationBlame(
      bufferDecl: Variable[_],
      scope: CPPLifetimeScope[_],
  ) extends CPPInvocationBlame("SYCL buffer destructors") {
    override def preconditionFailed(error: PreconditionFailed): Unit =
      throw SYCLBufferDestructionFailed(bufferDecl, scope)
  }

  private case class SYCLBufferDestructionUnfoldFailedBlame(
      bufferDecl: Variable[_],
      scope: CPPLifetimeScope[_],
  ) extends Blame[UnfoldFailure] {
    override def blame(error: UnfoldFailure): Unit =
      throw SYCLBufferDestructionFailed(bufferDecl, scope)
  }

  private case class SYCLAccessorFieldInsufficientReferencePermissionBlame(
      local: CPPLocal[_]
  ) extends Blame[ClassDerefError] {
    private case class SYCLAccessorFieldInsufficientReferencePermissionError(
        error: InsufficientPermission
    ) extends UserError {
      override def code: String =
        "syclAccessorFieldInsufficientReferencePermission"
      override def text: String = local.o.messageInContext(error.descInContext)
    }

    override def blame(error: ClassDerefError): Unit = {
      error match {
        case permission: InsufficientPermission =>
          throw SYCLAccessorFieldInsufficientReferencePermissionError(
            permission
          )
        case ClassNull(_) => ???
      }
    }
  }

  private case class SYCLAccessorRangeIndexFieldInsufficientReferencePermissionBlame(
      inv: CPPInvocation[_]
  ) extends Blame[ClassDerefError] {
    override def blame(error: ClassDerefError): Unit =
      PanicBlame(inv.o.messageInContext(
        s"There was not enough permission to access" +
          s" a field containing the size of an accessor dimension. This should not be possible."
      )).blame(error)
  }

  private case class SYCLRequestedRangeIndexOutOfBoundsBlame(
      seq: LiteralSeq[_],
      index: Expr[_],
  ) extends Blame[SeqBoundFailure] {
    private case class SYCLRangeIndexOutOfBoundsError(error: SeqBoundFailure)
        extends UserError {
      override def code: String = "syclAccessorInsufficientReferencePermission"
      override def text: String =
        index.o.messageInContext(
          s"This parameter is out of bounds, it should be an integer between 0 (inclusive) and ${seq.values.size} (exclusive)."
        )
    }

    override def blame(error: SeqBoundFailure): Unit =
      throw SYCLRangeIndexOutOfBoundsError(error)
  }

  private case class SYCLWrongNumberOfSubscriptsForAccessor(
      sub: AmbiguousSubscript[_],
      numberOfSubs: Int,
      expectedNumberOfSubs: Int,
  ) extends UserError {
    override def code: String = "syclWrongNumberOfSubscriptsForAccessor"
    override def text: String =
      sub.o.messageInContext(
        s"Only fully subscripting accessors is allowed. " +
          s"The current subscripts are ${"[...]".repeat(numberOfSubs)}, but expected ${"[...]"
              .repeat(expectedNumberOfSubs)}."
      )
  }

  private case class SYCLKernelRunMethodContractUnsatisfiableBlame(
      preCondition: UnitAccountedPredicate[_]
  ) extends Blame[ContractUnsatisfiable] {
    override def blame(error: ContractUnsatisfiable): Unit =
      error.node.o match {
        case o if o.find[SYCLGeneratedAccessorPermissions.type].isDefined =>
          PanicBlame(o.messageInContext(
            "Generated permissions for this accessor are unsatisfiable, but this should not be possible."
          )).blame(error)
        case _ => preCondition.o.blame(error)
      }
  }

  private case class SYCLKernelConstructorCallableFailureBlame()
      extends Blame[CallableFailure] {
    override def blame(error: CallableFailure): Unit =
      error match {
        case PostconditionFailed(_, _, node)
            if node.o.find[SYCLGeneratedAccessorPermissions.type].isDefined =>
          PanicBlame(node.o.messageInContext(
            "Generated post conditions for this accessor are unsatisfiable, but this should not be possible."
          )).blame(error)
        case p @ PostconditionFailed(_, failure, node) =>
          Message.messagesInContext(
            (node.o, p.descInContext + ", since ..."),
            (failure.node.o, "... " + failure.descCompletion),
          )
        case ContextEverywhereFailedInPost(_, node)
            if node.o.find[SYCLGeneratedAccessorPermissions.type].isDefined =>
          PanicBlame(node.o.messageInContext(
            "Generated post conditions for this accessor are unsatisfiable, but this should not be possible."
          )).blame(error)
        case c @ ContextEverywhereFailedInPost(failure, node) =>
          Message.messagesInContext(
            (node.o, c.descInContext + ", since ..."),
            (failure.node.o, "... " + failure.descCompletion),
          )
        case error: TerminationMeasureFailed =>
          PanicBlame(
            "This kernel class constructor should always be able to terminate."
          ).blame(error)
        case SignalsFailed(_, _) | ExitsFailed(_, _, _) |
            ExceptionNotInSignals(_) =>
          PanicBlame(
            "This kernel class constructor contains no signals clause."
          ).blame(error)
      }
  }

  private case class SYCLKernelConstructorNontrivialUnsatisfiableBlame(
      commandGroupO: Origin
  ) extends Blame[ContractUnsatisfiable] {
    private case class SYCLKernelConstructorNontrivialUnsatisfiableError()
        extends UserError {
      override def code: String = "syclKernelConstructorNontrivialUnsatisfiable"
      override def text: String =
        commandGroupO.messageInContext(
          s"The precondition of the contract of the kernel constructor generated for this command group may be unsatisfiable. If this is intentional, replace it with `requires false`."
        )
    }

    override def blame(error: ContractUnsatisfiable): Unit =
      throw SYCLKernelConstructorNontrivialUnsatisfiableError()
  }

  private class SYCLAccessorDerefBlame(accField: InstanceField[_])
      extends PanicBlame(accField.o.messageInContext(
        "There should always be enough permission to dereference the accessor field."
      ))

  private class SYCLAccessorDimensionDerefBlame(accDimField: InstanceField[_])
      extends PanicBlame(accDimField.o.messageInContext(
        "There should always be enough permission to dereference the range dimension field of an accessor."
      ))

  private class SYCLRangeDerefBlame(rangeField: InstanceField[_])
      extends PanicBlame(rangeField.o.messageInContext(
        "There should always be enough permission to dereference the range fields."
      ))

  private case class SYCLAccessorArraySubscriptErrorBlame(
      accSubscript: AmbiguousSubscript[_]
  ) extends Blame[ArraySubscriptError] {
    private case class SYCLAccessorArraySubscriptArrayInsufficientPermissionError(
        error: ArrayInsufficientPermission
    ) extends UserError {
      override def code: String =
        "syclAccessorArraySubscriptArrayInsufficientPermission"
      override def text: String =
        accSubscript.o.messageInContext(error.descInContext)
    }

    private case class SYCLAccessorArraySubscriptArrayBoundsError(
        error: ArrayBounds
    ) extends UserError {
      override def code: String = "syclAccessorArraySubscriptArrayBounds"
      override def text: String =
        accSubscript.o.messageInContext(error.descInContext)
    }

    override def blame(error: ArraySubscriptError): Unit =
      error match {
        case a @ ArrayInsufficientPermission(_) =>
          throw SYCLAccessorArraySubscriptArrayInsufficientPermissionError(a)
        case ArrayNull(_) =>
          PanicBlame(accSubscript.o.messageInContext(
            "It is already stated in generated contracts that the accessor array is not null."
          )).blame(error)
        case a @ ArrayBounds(_) =>
          throw SYCLAccessorArraySubscriptArrayBoundsError(a)
      }
  }

  private case class SYCLAccessorArraySubscriptLinearizeInvocationBlame(
      accSubscript: AmbiguousSubscript[_],
      accessorRef: CPPLocal[_],
      indices: Seq[Expr[_]],
  ) extends Blame[InvocationFailure] {
    private case class SYCLAccessorArraySubscriptLinearizePreconditionBlame()
        extends Blame[PreconditionFailed] {
      private case class SYCLAccessorArraySubscriptLinearizePreconditionError()
          extends UserError {
        override def code: String =
          "syclAccessorArraySubscriptLinearizePreconditionFailed"
        override def text: String =
          accSubscript.o.messageInContext(
            "One or more of the indices may be outside the bounds on the accessor. " +
              "Try adding pre-conditions which state that the indices are within the accessor bounds, such as:\n" +
              Seq.range(0, indices.size).map(i =>
                s"context ${indices(i)} < ${accessorRef.name}.get_range().get($i);"
              ).mkString("\n")
          )
      }

      override def blame(error: PreconditionFailed): Unit =
        throw SYCLAccessorArraySubscriptLinearizePreconditionError()
    }

    override def blame(error: InvocationFailure): Unit =
      NoContext(SYCLAccessorArraySubscriptLinearizePreconditionBlame())
        .blame(error)
  }

  private case class SYCLBufferOutOfScopeError(accDecl: CPPLocalDeclaration[_])
      extends UserError {
    override def code: String = "syclBufferOutOfScope"
    override def text: String =
      accDecl.o.messageInContext(
        "The buffer has to be declared in the same or higher scope as the accessor declaration."
      )
  }

  private case class SYCLPredicateFoldingNotAllowed(pred: Expr[_])
      extends UserError {
    override def code: String = "syclPredicateFoldingNotAllowed"

    override def text: String =
      pred.o.messageInContext(
        "This predicate is used internally and is thus not allowed to be (un)folded."
      )
  }

  private case class SYCLNoLocalAccessorsInBasicKernel(local: CPPLocal[_])
      extends UserError {
    override def code: String = "syclNoLocalAccessorsInBasicKernel"
    override def text: String =
      local.o
        .messageInContext("Local accessors cannot be used in basic kernels.")
  }

  private case class SYCLLocalAccessorArraySizeBlame(range: Expr[_])
      extends Blame[ArraySizeError] {
    private case class SYCLLocalAccessorArraySizeError(error: ArraySizeError)
        extends UserError {
      override def code: String = "syclLocalAccessorArraySizeError"

      override def text: String =
        range.o.messageInContext(
          "One or more of the dimensions of the local accessor's range may be negative."
        )
    }

    override def blame(error: ArraySizeError): Unit =
      throw SYCLLocalAccessorArraySizeError(error)
  }

  private case object SYCLGeneratedAccessorPermissions extends OriginContent

  private def SYCLGeneratedAccessorPermissionsOrigin(
      accessor: CPPLocalDeclaration[_]
  ): Origin =
    accessor.o.where(context = "accessor permissions")
      .withContent(SYCLGeneratedAccessorPermissions)
}

case class LangCPPToCol[Pre <: Generation](rw: LangSpecificToCol[Pre])
    extends LazyLogging {
  import LangCPPToCol._
  type Post = Rewritten[Pre]
  implicit val implicitRewriter: AbstractRewriter[Pre, Post] = rw

  // Structs and classes
  private val cppClassesByName: mutable.Map[String, CPPGlobalDeclaration[Pre]] =
    mutable.Map()
  // Default constructors (without parameters), by class name
  private val cppDefaultConstructors
      : mutable.Map[String, CPPFunctionDefinition[Pre]] = mutable.Map()
  val cppCurrentThis: ScopedStack[Variable[Post]] = ScopedStack()
  val cppClassSuccessor: SuccessionMap[CPPGlobalDeclaration[Pre], Class[Post]] =
    SuccessionMap()
  val cppClassFieldSuccessor
      : SuccessionMap[CPPClassField[Pre], InstanceField[Post]] = SuccessionMap()
  val cppLocalHeapNameSuccessor
      : SuccessionMap[CPPNameTarget[Pre], LocalHeapVariable[Post]] =
    SuccessionMap()

  // Element-wise cudaMemcpy helpers from cuda_runtime.h, by element type
  private val cudaMemcpyHelpers
      : mutable.Map[Type[Pre], (CPPGlobalDeclaration[Pre], Int)] = mutable.Map()
  // The status of runtime calls that may fail (__vercors_cuda_alloc_status
  // etc.) from cuda_runtime.h, by name
  private val cudaStatusHelpers
      : mutable.Map[String, (CPPGlobalDeclaration[Pre], Int)] = mutable.Map()
  // The last error of the CUDA runtime, as a ghost local of the host function
  // being rewritten: a failed kernel launch or runtime call sets it,
  // cudaGetLastError returns and resets it, cudaPeekAtLastError returns it. No
  // other call reports it: e.g. cudaMemcpy and cudaDeviceSynchronize return
  // cudaSuccess after a launch that failed.
  // A C int of the runtime model (32 bits, signed, as int on the targets of
  // nvcc), so that --check-integer-bounds knows its size
  def cudaInt(): TCInt[Post] = {
    val t = TCInt[Post]()
    t.storedBits = TypeSize.Exact(32)
    t.signed = true
    t
  }
  private val cudaErrorVar: ScopedStack[Variable[Post]] = ScopedStack()
  // The error of an asynchronous copy that failed after its call returned
  // cudaSuccess: every synchronisation and copy after it returns the error.
  private val cudaPendingErrorVar: ScopedStack[Variable[Post]] = ScopedStack()
  private val changesCudaErrorMemo
      : mutable.Map[CPPFunctionDefinition[Pre], Boolean] = mutable.Map()

  private val currentHostFunction: ScopedStack[CPPFunctionDefinition[Pre]] =
    ScopedStack()
  // Whether the program gives work to streams. Then the default stream (0) is
  // asynchronous too: launches without a stream, cudaMemset, etc.
  private var cudaUsesStreams: Boolean = false
  // Kernels that the program launches, and the functions that they call. They
  // must terminate, see rewriteCudaKernel.
  private val cudaLaunched: mutable.Set[CPPFunctionDefinition[Pre]] = mutable
    .Set()

  /** The definition of the function that a call or launch refers to, also when
    * the name refers to an earlier declaration without a body.
    */
  private def definitionOf(
      ref: Option[CPPInvocationTarget[Pre]]
  ): Option[CPPFunctionDefinition[Pre]] =
    ref match {
      case Some(RefCPPFunctionDefinition(f)) => Some(f)
      case Some(RefCPPGlobalDeclaration(decls, idx)) =>
        decls.decl.inits(idx).ref.map(_.decl)
      case _ => None
    }

  private def addCudaLaunched(func: CPPFunctionDefinition[Pre]): Unit =
    if (cudaLaunched.add(func))
      func.body.foreach {
        case inv: CPPInvocation[Pre] =>
          definitionOf(inv.ref).foreach(addCudaLaunched)
        case _ =>
      }
  // Whether the program may create a stream that does not wait for the default
  // stream (cudaStreamNonBlocking). Then the order between cudaMemcpy, which is
  // work of the default stream, and later work of that stream matters.
  private var cudaNonBlockingStreams: Boolean = false
  // Whether the program has memory that the host and the device both access
  private var cudaManagedMemory: Boolean = false
  private val cudaStreamCalls = Set(
    "cudaMemcpyAsync",
    "cudaMemsetAsync",
    "cudaMallocAsync",
    "cudaFreeAsync",
    "cudaStreamCreate",
    "cudaStreamCreateWithFlags",
    // The host can access managed and mapped memory while a kernel runs, so
    // launches cannot be taken to be synchronous
    "cudaMallocManaged",
    "cudaHostGetDevicePointer",
  )

  // CUDA kernels
  val cppKernelSuccessor
      : SuccessionMap[CPPFunctionDefinition[Pre], GpuKernel[Post]] =
    SuccessionMap()
  private val currentCudaKernel: ScopedStack[CPPCudaKernel[Pre]] = ScopedStack()
  private val cudaDynamicSharedMem: mutable.Set[CPPNameTarget[Pre]] = mutable
    .Set()
  private val cudaSharedMem: mutable.Set[CPPNameTarget[Pre]] = mutable.Set()
  // The single variables among these: the only element of their memory
  private val cudaSharedVars: mutable.Set[CPPNameTarget[Pre]] = mutable.Set()
  private val cudaGlobalMem: mutable.Set[CPPNameTarget[Pre]] = mutable.Set()
  def inCudaKernel: Boolean = currentCudaKernel.nonEmpty
  // In a function that only runs on the GPU. With a barrier, or an index of the
  // thread, it is inlined in the kernel later, see InlineGpuFunctions
  var inDeviceFunction: Boolean = false

  val cppFunctionSuccessor
      : SuccessionMap[CPPFunctionDefinition[Pre], Procedure[Post]] =
    SuccessionMap()
  val cppFunctionDeclSuccessor
      : SuccessionMap[(CPPGlobalDeclaration[Pre], Int), Procedure[Post]] =
    SuccessionMap()
  val cppNameSuccessor: SuccessionMap[CPPNameTarget[Pre], Variable[Post]] =
    SuccessionMap()
  val cppGlobalNameSuccessor
      : SuccessionMap[CPPNameTarget[Pre], HeapVariable[Post]] = SuccessionMap()
  val cppCurrentDefinitionParamSubstitutions
      : ScopedStack[Map[CPPParam[Pre], CPPParam[Pre]]] = ScopedStack()

  val syclHelperFunctions: mutable.Map[
    String,
    (Seq[Expr[Post]], Blame[InvocationFailure], Origin) => FunctionInvocation[
      Post
    ],
  ] = mutable.Map.empty
  val syclBufferTypeToHostPredicateAndProcedures: mutable.Map[Type[
    Post
  ], (Predicate[Post], Procedure[Post], Procedure[Post])] = mutable.Map.empty
  val syclRangeVariableToInitializer: mutable.Map[Variable[Post], Expr[Post]] =
    mutable.Map.empty

  val syclBufferSuccessor
      : ScopedStack[mutable.Map[Variable[Post], SYCLBuffer[Post]]] =
    ScopedStack()
  val syclAccessorSuccessor
      : mutable.Map[CPPNameTarget[Pre], SYCLAccessor[Post]] = mutable.Map.empty
  val syclLocalAccessorVarToDimensions
      : mutable.Map[Variable[Post], Seq[Expr[Post]]] = mutable.Map.empty

  val currentlyRunningKernels
      : mutable.Map[Local[Post], Seq[SYCLAccessor[Post]]] = mutable.Map.empty
  val currentDimensionIterVars
      : mutable.Map[KernelScopeLevel, mutable.Buffer[IterVariable[Post]]] =
    mutable.Map.empty
  var currentKernelType: Option[KernelType] = None
  var currentThis: Option[Expr[Post]] = None

  sealed abstract class KernelScopeLevel(val idName: String)
  private case class GlobalScope() extends KernelScopeLevel("GLOBAL_ID")
  private case class LocalScope() extends KernelScopeLevel("LOCAL_ID")
  private case class GroupScope() extends KernelScopeLevel("GROUP_ID")

  sealed abstract class KernelType(
      rangeFields: Seq[InstanceField[Post]],
      rangeValues: Seq[Expr[Post]],
  ) {
    def getRangeSizeChecksForConstructor(
        params: mutable.Buffer[Variable[Post]]
    ): Expr[Post]
    def getConstructorPostConditions(
        result: Result[Post],
        params: mutable.Buffer[Variable[Post]],
    ): Seq[Expr[Post]]

    def getRangeFields: Seq[InstanceField[Post]] = rangeFields
    def getRangeValues: Seq[Expr[Post]] = rangeValues
    def getRangeFieldPermissions(thisObj: Expr[Post]): Seq[Expr[Post]] =
      rangeFields.map(f => {
        implicit val o: Origin = f.o
        Star(
          Perm[Post](FieldLocation[Post](thisObj, f.ref), ReadPerm()),
          Deref[Post](thisObj, f.ref)(new SYCLRangeDerefBlame(f)) >= c_const(0),
        )
      })
  }
  private case class BasicKernel(
      rangeO: Origin,
      rangeFields: Seq[InstanceField[Post]],
      rangeValues: Seq[Expr[Post]],
  ) extends KernelType(rangeFields, rangeValues) {
    override def getRangeSizeChecksForConstructor(
        params: mutable.Buffer[Variable[Post]]
    ): Expr[Post] =
      foldStar(params.indices.map(i => {
        implicit val o: Origin = RangeDimensionCheckOrigin(params(i).o)
        Local[Post](params(i).ref) >= c_const(0)
      }))(RangeDimensionCheckOrigin(rangeO))

    override def getConstructorPostConditions(
        result: Result[Post],
        params: mutable.Buffer[Variable[Post]],
    ): Seq[Expr[Post]] =
      params.indices.map(i => {
        implicit val o: Origin = params(i).o
        Star(
          Perm(FieldLocation[Post](result, rangeFields(i).ref), ReadPerm()),
          Deref[Post](result, rangeFields(i).ref)(new SYCLRangeDerefBlame(
            rangeFields(i)
          )) === Local[Post](params(i).ref),
        )
      })
  }
  private case class NDRangeKernel(
      rangeO: Origin,
      rangeFields: Seq[InstanceField[Post]],
      rangeValues: Seq[Expr[Post]],
  ) extends KernelType(rangeFields, rangeValues) {
    override def getRangeSizeChecksForConstructor(
        params: mutable.Buffer[Variable[Post]]
    ): Expr[Post] = {
      // Order of rangeFields is group0, local0, group1, local1, ...
      // Order of params is global0, local0, global1, local1, ...
      foldStar(Seq.range(0, params.size, 2).map(i => {
        implicit val o: Origin = NDRangeDimensionCheckOrigin(rangeO, Some(i))
        (Local[Post](params(i).ref) >= c_const(0)) &&
        (Local[Post](params(i + 1).ref) > c_const(0)) &&
        (Mod(Local[Post](params(i).ref), Local[Post](params(i + 1).ref))(
          ImpossibleDivByZeroBlame()
        ) === c_const(0))
      }))(NDRangeDimensionCheckOrigin(rangeO))
    }

    override def getConstructorPostConditions(
        result: Result[Post],
        params: mutable.Buffer[Variable[Post]],
    ): Seq[Expr[Post]] = {
      // Order of rangeFields is group0, local0, group1, local1, ...
      // Order of params is global0, local0, global1, local1, ...
      Seq.range(0, rangeFields.size, 2).map(i => {
        implicit val o: Origin = params(i).o
        foldStar(Seq(
          Perm(FieldLocation[Post](result, rangeFields(i).ref), ReadPerm()),
          Deref[Post](result, rangeFields(i).ref)(new SYCLRangeDerefBlame(
            rangeFields(i)
          )) === FloorDiv(
            Local[Post](params(i).ref),
            Local[Post](params(i + 1).ref),
          )(ImpossibleDivByZeroBlame()),
          Perm(FieldLocation[Post](result, rangeFields(i + 1).ref), ReadPerm()),
          Deref[Post](result, rangeFields(i + 1).ref)(new SYCLRangeDerefBlame(
            rangeFields(i + 1)
          )) === Local[Post](params(i + 1).ref),
          Deref[Post](result, rangeFields(i).ref)(new SYCLRangeDerefBlame(
            rangeFields(i)
          )) * Deref[Post](result, rangeFields(i + 1).ref)(
            new SYCLRangeDerefBlame(rangeFields(i + 1))
          ) === Local[Post](params(i).ref),
        ))
      })
    }
  }

  case class SYCLBuffer[Post](
      hostData: Expr[Post],
      generatedVar: Variable[Post],
      range: SYCLRange[Post],
      typ: SYCLTBuffer[Post],
  )(implicit val o: Origin)
  case class SYCLAccessor[Post](
      buffer: SYCLBuffer[Post],
      accessMode: SYCLAccessMode[Post],
      instanceField: InstanceField[Post],
      rangeIndexFields: Seq[InstanceField[Post]],
  )(implicit val o: Origin)

  private def getFromAll[K, V](
      stack: ScopedStack[mutable.Map[K, V]],
      key: K,
  ): Option[V] = {
    stack.foreach(map => {
      if (map.contains(key))
        return Some(map(key))
    })
    None
  }

  // Calls that do not use the memory or streams of a device
  private val cudaDeviceQueries = Set(
    "cudaSetDevice",
    "cudaSetDeviceFlags",
    "cudaGetDevice",
    "cudaGetDeviceCount",
    "cudaGetDeviceProperties",
    "cudaDeviceGetAttribute",
    "cudaGetErrorString",
    "cudaGetLastError",
    "cudaPeekAtLastError",
  )

  /** Decision: a program uses one GPU. On another GPU, the memory and streams
    * of the first cannot be used just like that, and cudaDeviceSynchronize does
    * not wait for the first. So a program may choose its GPU once, before it
    * uses it.
    */
  private def checkOneDevice(cppUnit: CPPTranslationUnit[Pre]): Unit = {
    def calls(n: Node[Pre]): Seq[Node[Pre]] =
      n.collect {
        case inv @ CPPInvocation(CPPLocal(name, _), _, _, _)
            if name.startsWith("cuda") =>
          inv
        case launch: CPPCudaKernelLaunch[Pre] => launch
      }
    def name(n: Node[Pre]): String =
      n match {
        case CPPInvocation(CPPLocal(name, _), _, _, _) => name
        case _ => "launch"
      }
    val choices = calls(cppUnit).filter(name(_) == "cudaSetDevice")
    if (choices.size > 1)
      throw CudaSeveralDevices(choices(1), choices.head)
    cppUnit.collect { case loop: Loop[Pre] => loop }.foreach(loop =>
      calls(loop).find(name(_) == "cudaSetDevice")
        .foreach(c => throw CudaSeveralDevices(c, loop))
    )
    cppUnit.collect { case func: CPPFunctionDefinition[Pre] => func }.foreach {
      func =>
        val (before, after) = calls(func.body).span(name(_) != "cudaSetDevice")
        after.headOption.foreach(choice =>
          before.find(c => !cudaDeviceQueries.contains(name(c)))
            .foreach(use => throw CudaSeveralDevices(choice, use))
        )
    }
  }

  def rewriteUnit(cppUnit: CPPTranslationUnit[Pre]): Unit = {
    checkOneDevice(cppUnit)
    findConstantTables(cppUnit)
    findAddressedFields(cppUnit)
    // Without main, streams may come from code that is not here
    val hasMain = cppUnit.declarations.exists {
      case func: CPPFunctionDefinition[Pre] =>
        CPP.getDeclaratorInfo(func.declarator).name == "main"
      case _ => false
    }
    cudaNonBlockingStreams =
      cudaNonBlockingStreams || !hasMain || cppUnit.exists {
        // A function of another file, that may create or return a stream
        case decls: CPPGlobalDeclaration[Pre] =>
          decls.decl.inits.exists(d =>
            d.ref.isEmpty && !isRuntimeName(CPP.nameFromDeclarator(d.decl))
          ) && decls.decl.contract.ensures.exists {
            case CPPInvocation(CPPLocal("cuda_stream", _), _, _, _) => true
          }
        case CPPInvocation(
              CPPLocal("cudaStreamCreateWithFlags", _),
              Seq(_, flags),
              _,
              _,
            ) =>
          stripCasts(flags) match {
            case CIntegerValue(v, _) => v != 0
            case _ => true
          }
      }
    cudaManagedMemory =
      cudaManagedMemory || cppUnit.exists {
        case CPPInvocation(
              CPPLocal("cudaMallocManaged" | "cudaHostGetDevicePointer", _),
              _,
              _,
              _,
            ) =>
          true
      }
    // Kernels can also access pinned memory. checkHostMemory rejects this for
    // locals, but does not see it for a pointer from a struct, an array or a
    // function.
    def fromLocal(e: Expr[Pre]): Boolean =
      stripCasts(e) match {
        case _: CPPLocal[Pre] => true
        case AmbiguousPlus(a, b) =>
          if (CPP.unwrappedType(a.t).asPointer.isDefined)
            fromLocal(a)
          else
            fromLocal(b)
        case AmbiguousMinus(a, _) => fromLocal(a)
        case AddrOf(AmbiguousSubscript(a, _)) => fromLocal(a)
        case Select(_, a, b) => fromLocal(a) && fromLocal(b)
        case _ => false
      }
    cudaManagedMemory =
      cudaManagedMemory ||
        (cppUnit.exists {
          case CPPInvocation(
                CPPLocal("cudaMallocHost" | "cudaHostAlloc", _),
                _,
                _,
                _,
              ) =>
            true
        } && cppUnit.exists { case launch: CPPCudaKernelLaunch[Pre] =>
          launch.args.exists(a =>
            CPP.unwrappedType(a.t).asPointer.isDefined && !fromLocal(a)
          )
        })
    cudaUsesStreams =
      cudaUsesStreams || cudaManagedMemory || cppUnit.exists {
        case launch: CPPCudaKernelLaunch[Pre] => launch.stream.isDefined
        case CPPInvocation(CPPLocal(name, _), _, _, _) =>
          cudaStreamCalls.contains(name)
        case _ => false
      }
    cppUnit.foreach {
      case CPPCudaKernelLaunch(local: CPPLocal[Pre], _, _, _, _, _, _, _, _) =>
        local.ref match {
          case Some(RefCPPFunctionDefinition(func)) => addCudaLaunched(func)
          case Some(RefCPPGlobalDeclaration(decls, idx)) =>
            decls.decl.inits(idx).ref.foreach(d => addCudaLaunched(d.decl))
          case _ =>
        }
      case _ =>
    }
    cppUnit.declarations.foreach(rw.dispatch)
  }

  def rewriteParam(cppParam: CPPParam[Pre]): Unit = {
    cppParam.drop()
    val varO = cppParam.o
      .where(name = CPP.getDeclaratorInfo(cppParam.declarator).name)

    val v =
      new Variable[Post](cppParam.specifiers.collectFirst {
        case t: CPPSpecificationType[Pre] => rw.dispatch(t.t)
      }.get)(varO)
    cppNameSuccessor(RefCPPParam(cppParam)) = v
    rw.variables.declare(v)
  }

  def rewriteLambdaDefinition(lambda: CPPLambdaDefinition[Pre]): Expr[Post] = {
    throw LambdaDefinitionUnsupported(lambda)
  }

  def checkPredicateFoldingAllowed(predRes: FoldTarget[Pre]): Unit =
    predRes match {
      case AmbiguousFoldTarget(
            e @ CPPInvocation(
              CPPLocal("sycl::buffer::exclusive_hostData_access", Seq()),
              _,
              _,
              _,
            )
          ) =>
        throw SYCLPredicateFoldingNotAllowed(e)
      case _ =>
    }

  // Functions from cuda_runtime.h that the encoding uses
  private val cudaFunctions: mutable.Map[String, Function[Pre]] = mutable.Map()

  def storeIfCudaFunction(f: Function[Pre]): Unit =
    f.o.find[SourceName].map(_.name).filter(
      Set(
        "cuda_event_record",
        "cuda_record_stream",
        "cuda_assume_copies_succeed",
        "cuda_assume_launch_succeeds",
      ).contains
    ).foreach(cudaFunctions(_) = f)

  private def cudaFunction(name: String, node: Node[Pre], arg: Expr[Post])(
      implicit o: Origin
  ): Expr[Post] =
    FunctionInvocation[Post](
      rw.succ(
        cudaFunctions
          .getOrElse(name, throw CudaRuntimeHelperMissing(node, name))
      ),
      Seq(arg),
      Nil,
      Nil,
      Nil,
    )(PanicBlame("It has no precondition."))

  def storeIfSYCLFunction(f: Function[Pre]): Unit = {
    if (f.o.getPreferredNameOrElse().snake.startsWith("sycl")) {
      syclHelperFunctions.put(
        f.o.getPreferredNameOrElse().snake,
        (args: Seq[Expr[Post]], blame: Blame[InvocationFailure], o: Origin) =>
          FunctionInvocation[Post](rw.succ(f), args, Nil, Nil, Nil)(blame)(o),
      )
    }
  }

  // Without a specifier, or with __host__ (and maybe __device__ too)
  private def runsOnHost(func: CPPFunctionDefinition[Pre]): Boolean =
    !func.specs.exists(_.isInstanceOf[CPPCudaDeviceFunction[Pre]]) ||
      func.specs.exists(_.isInstanceOf[CPPCudaHostFunction[Pre]])

  def rewriteFunctionDef(func: CPPFunctionDefinition[Pre]): Unit = {
    func.specs.collectFirst { case k: CPPCudaKernel[Pre] => k } match {
      case Some(kernel) => return rewriteCudaKernel(func, kernel)
      case None =>
        func.specs.collectFirst { case d: CPPGpuKernelDim[Pre] =>
          throw CudaKernelDimOnNonKernel(d)
        }
        func.specs.collectFirst { case e: CPPGpuExtractBody[Pre] =>
          throw CudaExtractBodyOnNonKernel(e)
        }
        if (runsOnHost(func)) {
          checkHostMemory(func)
          checkStreamParameters(func)
        } else
          checkConstantsRead(func)
    }
    func.drop()
    val info = CPP.getDeclaratorInfo(func.declarator)
    val params = info.params.get
    val returnType =
      func.specs.collectFirst { case t: CPPSpecificationType[Pre] =>
        rw.dispatch(t.t)
      }.get

    val (contract, subs: Map[CPPParam[Pre], CPPParam[Pre]]) =
      func.ref match {
        case Some(RefCPPGlobalDeclaration(decl, idx))
            if decl.decl.contract.nonEmpty =>
          if (func.contract.nonEmpty)
            throw CPPDoubleContracted(decl, func)
          val declParams =
            CPP.getDeclaratorInfo(decl.decl.inits(idx).decl).params.get
          (decl.decl.contract, declParams.zip(params).toMap)
        case _ => (func.contract, Map.empty)
      }

    val namedO = func.o.where(name = info.name)

    func.specs.collectFirst { case m: CPPMemberOf[Pre] if m.isConstructor => m }
      .foreach { m =>
        if (params.isEmpty)
          cppDefaultConstructors(m.className) = func
      }

    // A member function gets the object as an explicit `this` pointer
    val thisVar = func.specs.collectFirst { case m: CPPMemberOf[Pre] => m }
      .map { m =>
        val cls = cppClassesByName
          .getOrElse(m.className, throw CPP.CPPTypeNotSupported(Some(func)))
        new Variable[Post](TPointer(classType(CPPTClass[Pre](cls.ref)), None))(
          func.o.where(name = "this")
        )
      }
    def withThis[T](f: => T): T =
      thisVar match {
        case Some(v) => cppCurrentThis.having(v)(f)
        case None => f
      }

    val rewrittenContract = withThis {
      val c = rw.dispatch(contract)
      thisVar match {
        case None => c
        case Some(v) =>
          // Calling a member function on a null pointer is undefined behaviour
          implicit val o: Origin = func.o
          // A constructor initialises the fields of a fresh object, so it
          // gets and returns write permission on all fields
          val fieldPerms: Expr[Post] =
            func.specs.collectFirst {
              case m: CPPMemberOf[Pre] if m.isConstructor =>
                CPP.classDefinition(cppClassesByName(m.className)).get.members
            }.toSeq.flatten.map { field =>
              Perm[Post](
                FieldLocation(
                  DerefPointer(v.get)(PanicBlame("this is not null")),
                  cppClassFieldSuccessor.ref(field),
                ),
                WritePerm(),
              ): Expr[Post]
            }.foldLeft[Expr[Post]](tt)(_ &* _)
          // The implicit preconditions come first, see MemberCallBlame
          ApplicableContract[Post](
            SplitAccountedPredicate(
              UnitAccountedPredicate(v.get !== Null[Post]()),
              SplitAccountedPredicate(
                UnitAccountedPredicate(fieldPerms),
                c.requires,
              ),
            ),
            SplitAccountedPredicate(
              UnitAccountedPredicate(fieldPerms),
              c.ensures,
            ),
            c.contextEverywhere,
            c.kernelInvariant,
            c.signals,
            c.givenArgs,
            c.yieldsArgs,
            c.decreases,
          )(c.blame)(c.o)
      }
    } // First rewrite contract to register given and yields variables

    val proc =
      cppCurrentDefinitionParamSubstitutions.having(subs) {
        withThis {
          rw.globalDeclarations.declare(currentHostFunction.having(func) {
            val rewrittenParams =
              thisVar.toSeq ++ rw.variables.collect {
                params.foreach(rw.dispatch)
              }._1
            rw.labelDecls.scope {
              new Procedure[Post](
                returnType = returnType,
                args = rewrittenParams,
                outArgs = Nil,
                typeArgs = Nil,
                body = Some(withCudaError(func, info.name == "main") {
                  if (info.name == "main" && cudaConstants.nonEmpty)
                    Block[Post](
                      cudaConstants.values.toSeq
                        .map(c => Inhale[Post](c.atStart)(c.address.o)) :+
                        rw.dispatch(func.body)
                    )(func.body.o)
                  else
                    rw.dispatch(func.body)
                }),
                contract =
                  if (cudaLaunched.contains(func))
                    terminating(rewrittenContract)
                  else
                    rewrittenContract,
                inline = func.specs.exists(_.isInstanceOf[CPPInline[Pre]]),
                pure = func.specs.exists(_.isInstanceOf[CPPPure[Pre]]),
              )(func.blame)(namedO)
            }
          })
        }
      }

    cppFunctionSuccessor(func) = proc

    func.ref match {
      case Some(RefCPPGlobalDeclaration(decl, idx)) =>
        cppFunctionDeclSuccessor((decl, idx)) = proc
      case None => // ok
    }
  }

  private val cppGlobalConstants
      : mutable.Map[RefCPPGlobalDeclaration[Pre], Expr[Pre]] = mutable.Map()

  /** Constant memory (`__constant__`), or another global in the memory of the
    * device (`__device__`), which kernels can also write. These have a function
    * that gives the address, the size (None: not an array), and the assertion
    * about its permissions and values when the program starts.
    */
  private case class ConstantMemory(
      address: Function[Post],
      isArray: Boolean,
      length: BigInt,
      atStart: Expr[Post],
  )
  private val cudaConstants
      : mutable.LinkedHashMap[CPPNameTarget[Pre], ConstantMemory] = mutable
    .LinkedHashMap()

  /** Constant memory with an initializer that the program never writes, and
    * only reads: a table of values, that needs no permission. For an array, the
    * function that gives the value at an index.
    */
  private val cudaConstantTables
      : mutable.Map[CPPNameTarget[Pre], Function[Post]] = mutable.Map()
  private var cudaTableNames: Set[String] = Set.empty

  /** The names of the constants in the unit that are such a table: they are not
    * copied to, and all uses are `c[i]`, or `c` for a number.
    */
  private def findConstantTables(cppUnit: CPPTranslationUnit[Pre]): Unit = {
    val tables =
      cppUnit.declarations.collect {
        case decl: CPPGlobalDeclaration[Pre]
            if decl.decl.specs.exists(_.isInstanceOf[CPPGpuConstant[Pre]]) &&
              decl.decl.inits.forall(_.init.isDefined) &&
              !decl.decl.specs.exists {
                case CPPSpecificationType(CPPTArray(_, t)) => isClass(t)
                case CPPSpecificationType(t) => isClass(t)
                case _ => false
              } =>
          (
            CPP.nameFromDeclarator(decl.decl.inits.head.decl),
            decl.decl.specs.exists {
              case CPPSpecificationType(_: CPPTArray[Pre]) => true
              case _ => false
            },
          )
      }.toMap
    def table(l: CPPLocal[Pre]): Option[String] =
      l.ref.collect { case RefCPPGlobalDeclaration(decl, idx) =>
        CPP.nameFromDeclarator(decl.decl.inits(idx).decl)
      }.filter(tables.contains)
    val others = mutable.Set[String]()
    def walk(n: Node[Pre]): Unit =
      n match {
        case AmbiguousSubscript(l: CPPLocal[Pre], idx) if table(l).isDefined =>
          walk(idx)
        case AmbiguousLocation(e) =>
          e.collect { case l: CPPLocal[Pre] => l }.flatMap(table)
            .foreach(others += _)
        case AddrOf(e) =>
          e.collect { case l: CPPLocal[Pre] => l }.flatMap(table)
            .foreach(others += _)
        case l: CPPLocal[Pre] => table(l).filter(tables(_)).foreach(others += _)
        case other => other.subnodes.foreach(walk)
      }
    if (tables.nonEmpty)
      walk(cppUnit)
    cudaTableNames = tables.keySet -- others
  }

  private def declareConstantTable(
      ref: CPPNameTarget[Pre],
      element: Type[Pre],
      length: BigInt,
      values: Seq[Expr[Pre]],
  )(implicit o: Origin): Unit = {
    val i = new Variable[Post](TInt())(o.where(name = "i"))
    cudaConstantTables(ref) = rw.globalDeclarations
      .declare(withResult((result: Result[Post]) =>
        function[Post](
          blame = AbstractApplicable,
          contractBlame = UnsafeDontCare.Satisfiability("generated contract"),
          returnType = rw.dispatch(withoutUnique(element)),
          args = Seq(i),
          requires = UnitAccountedPredicate(
            const[Post](0) <= i.get && i.get < const[Post](length)
          ),
          ensures = UnitAccountedPredicate(foldAnd(
            values.zipWithIndex.map { case (v, k) =>
              (i.get === const[Post](k)) ==> (result === rw.dispatch(v))
            } :+
              ((i.get >= const[Post](values.size)) ==>
                (result === const[Post](0)))
          )),
        )
      ))
  }

  private def readConstantTable(ref: CPPNameTarget[Pre], index: Expr[Post])(
      blame: Blame[InvocationFailure]
  )(implicit o: Origin): Expr[Post] =
    FunctionInvocation[Post](
      cudaConstantTables(ref).ref,
      Seq(index),
      Nil,
      Nil,
      Nil,
    )(blame)

  private def isConstantMemory(e: Expr[Pre]): Boolean =
    e match {
      case l: CPPLocal[Pre] => l.ref.exists(cudaConstants.contains)
      case _ => false
    }

  /** In a kernel, the constant memory that its contract mentions is an extra
    * parameter. So it is given to a stream as any other memory.
    */
  private val kernelConstants
      : ScopedStack[Map[ConstantMemory, Variable[Post]]] = ScopedStack()

  private def constantAddress(
      memory: ConstantMemory
  )(implicit o: Origin): Expr[Post] =
    kernelConstants.topOption.flatMap(_.get(memory)) match {
      case Some(v) => v.get
      case None => constantFunction(memory)
    }

  private def constantFunction(
      memory: ConstantMemory
  )(implicit o: Origin): Expr[Post] =
    FunctionInvocation[Post](memory.address.ref, Nil, Nil, Nil, Nil)(PanicBlame(
      "The address requires nothing."
    ))

  /** Decision: constant memory is memory of the device as any other, so kernels
    * need permission to read it. Its address is known everywhere. The program
    * starts with all permission, and with the values of the initializer or 0.
    */
  private def declareConstantMemory(
      decl: CPPGlobalDeclaration[Pre],
      idx: Int,
      namedO: Origin,
  ): Unit = {
    implicit val o: Origin = namedO
    val init = decl.decl.inits(idx)
    val (size, element) =
      decl.decl.specs.collectFirst { case CPPSpecificationType(t) => t } match {
        case Some(CPPTArray(size, element)) =>
          val n = size.flatMap(isConstantInt).orElse(init.init.collect {
            case CPPLiteralArray(exprs) if size.isEmpty => BigInt(exprs.size)
          }).filter(_ > 0).getOrElse(throw CudaWrongConstant(decl))
          (Some(n), element)
        case Some(t) => (None, t)
        case None => throw CudaWrongConstant(decl)
      }
    val length = size.getOrElse(BigInt(1))
    // The numbers in a value: one, or for a struct those of its fields
    def countNumbers(t: Type[Pre]): Int =
      withoutUnique(CPP.unwrappedType(t)) match {
        case _: IntType[Pre] | _: FloatType[Pre] => 1
        case CPPTClass(Ref(cls)) => fieldTypes(cls).map(countNumbers).sum
        case _ => throw CudaWrongConstant(decl)
      }
    countNumbers(element)
    def numbersOf(v: Expr[Pre], t: Type[Pre]): Seq[Expr[Post]] =
      (v, CPP.unwrappedType(t)) match {
        case (CPPLiteralArray(exprs), CPPTClass(Ref(cls))) =>
          val fields = fieldTypes(cls)
          if (exprs.size > fields.size)
            throw CudaWrongConstant(decl)
          exprs.zip(fields).flatMap { case (e, f) => numbersOf(e, f) } ++
            Seq.fill(fields.drop(exprs.size).map(countNumbers).sum)(const[Post](
              0
            ))
        case (_, CPPTClass(_)) | (CPPLiteralArray(_), _) =>
          throw CudaWrongConstant(decl)
        case _ => Seq(rw.dispatch(v))
      }
    val values: Seq[Expr[Pre]] =
      (size, init.init) match {
        case (_, None) => Nil
        case (Some(n), Some(CPPLiteralArray(exprs))) if exprs.size <= n => exprs
        case (None, Some(e)) => Seq(e)
        case _ => throw CudaWrongConstant(decl)
      }
    if (cudaTableNames.contains(CPP.nameFromDeclarator(init.decl)))
      return declareConstantTable(
        RefCPPGlobalDeclaration(decl, idx),
        element,
        length,
        values,
      )
    val panic = PanicBlame("Constant memory has a fixed size.")
    val parts = numbers(element, throw CudaWrongConstant(decl))
    val address = rw.globalDeclarations
      .declare(withResult((result: Result[Post]) =>
        function[Post](
          blame = AbstractApplicable,
          contractBlame = UnsafeDontCare.Satisfiability("generated contract"),
          returnType = TNonNullPointer(rw.dispatch(element), None),
          ensures = UnitAccountedPredicate(
            (PointerBlockLength[Post](result)(panic) === const[Post](length)) &&
              (PointerBlockOffset[Post](result)(panic) === const[Post](0))
          ),
        )
      ))
    val p = FunctionInvocation[Post](address.ref, Nil, Nil, Nil, Nil)(panic)
    def at(i: Expr[Post]): Expr[Post] = PointerSubscript[Post](p, i)(panic)
    val i = new Variable[Post](TInt())(o.where(name = "i"))
    val j = new Variable[Post](TInt())(o.where(name = "i"))
    val perm =
      Starall[Post](
        Seq(i),
        Seq(Seq(at(i.get))),
        (const[Post](0) <= i.get && i.get < const[Post](length)) ==>
          Perm[Post](AmbiguousLocation(at(i.get)), WritePerm()),
      )(panic)
    val zeros = Forall[Post](
      Seq(j),
      Seq(Seq(at(j.get))),
      (const[Post](values.size) <= j.get && j.get < const[Post](length)) ==>
        foldAnd(parts.map(part => part(at(j.get)) === const[Post](0))),
    )
    cudaConstants(RefCPPGlobalDeclaration(decl, idx)) = ConstantMemory(
      address,
      size.isDefined,
      length,
      perm &* foldAnd(values.zipWithIndex.flatMap { case (v, k) =>
        parts.zip(numbersOf(v, element)).map { case (part, n) =>
          part(at(const[Post](k))) === n
        }
      } :+ zeros),
    )
  }

  private def fieldTypes(cls: CPPGlobalDeclaration[Pre]): Seq[Type[Pre]] =
    CPP.classDefinition(cls).toSeq.flatMap(_.members)
      .map(f => CPP.typeOrReturnTypeFromDeclarator(f.specs, f.declarator))

  /** Kernels cannot write constant memory. */
  private def checkConstantsRead(func: CPPFunctionDefinition[Pre]): Unit = {
    def constant(e: Expr[Pre]): Boolean =
      e match {
        case l: CPPLocal[Pre] =>
          l.ref.exists {
            case RefCPPGlobalDeclaration(decl, _) =>
              decl.decl.specs.exists(_.isInstanceOf[CPPGpuConstant[Pre]])
            case _ => false
          }
        case AmbiguousSubscript(base, _) => constant(base)
        case CPPClassMethodOrFieldAccess(obj, _) => constant(obj)
        case DerefPointer(p) => constant(p)
        case AmbiguousPlus(a, b) => constant(a) || constant(b)
        case AddrOf(inner) => constant(inner)
        case CPPCast(inner, _) => constant(inner)
        case _ => false
      }
    func.body.foreach {
      case PreAssignExpression(target, _) if constant(target) =>
        throw CudaConstantAssigned(target)
      case PostAssignExpression(target, _) if constant(target) =>
        throw CudaConstantAssigned(target)
      case update: GpgpuAtomicUpdate[Pre] if constant(update.location) =>
        throw CudaConstantAssigned(update.location)
      case _ =>
    }
  }

  private def isLiteral(e: Expr[Pre]): Boolean =
    e match {
      case _: CIntegerValue[Pre] | _: IntegerValue[Pre] | _: BooleanValue[Pre] |
          _: FloatValue[Pre] | _: CPPCast[Pre] =>
        e.collectFirst { case _: CPPLocal[Pre] => () }.isEmpty
      case UMinus(inner) => isLiteral(inner)
      case _ => false
    }

  /** With `decreases;`, when the contract has no decreases clause yet. */
  private def terminating(
      contract: ApplicableContract[Post]
  ): ApplicableContract[Post] =
    contract.decreases match {
      case Some(_) => contract
      case None =>
        contract.copy(decreases =
          Some(DecreasesClauseNoRecursion[Post]()(contract.o))
        )(contract.blame)(contract.o)
    }

  def rewriteGlobalDecl(decl: CPPGlobalDeclaration[Pre]): Unit = {
    if (CPP.classDefinition(decl).isDefined)
      return rewriteClass(decl)
    val t =
      decl.decl.specs.collectFirst { case t: CPPSpecificationType[Pre] =>
        rw.dispatch(t.t)
      }.get
    for ((init, idx) <- decl.decl.inits.zipWithIndex if init.ref.isEmpty) {
      // If the reference is empty, skip the declaration: the definition is used instead.
      val info = CPP.getDeclaratorInfo(init.decl)
      var declared = false
      // Some method whose name start with sycl:: do not have to be declared
      // because those methods were just used for resolution and type checking
      if (!info.name.startsWith("sycl::")) {
        val namedO = init.o.where(name = info.name)
        info.params match {
          case Some(params) =>
            if (info.name == "__vercors_cuda_memcpy")
              params.headOption.map(p =>
                CPP.unwrappedType(
                  CPP.typeOrReturnTypeFromDeclarator(p.specifiers, p.declarator)
                )
              ).collect { case TPointer(elem, _) => elem }.foreach { elem =>
                cudaMemcpyHelpers(CPP.unwrappedType(elem)) = (decl, idx)
              }
            if (
              info.name.startsWith("__vercors_cuda_") &&
              (info.name.endsWith("_status") ||
                info.name == "__vercors_cuda_stream_use" ||
                info.name == "__vercors_cuda_event_use" ||
                info.name == "__vercors_cuda_event_record" ||
                info.name == "__vercors_cuda_event_destroy" ||
                info.name == "__vercors_cuda_reserve" ||
                info.name == "__vercors_cuda_release")
            )
              cudaStatusHelpers(info.name) = (decl, idx)
            cppFunctionDeclSuccessor((decl, idx)) = rw.globalDeclarations
              .declare(
                new Procedure[Post](
                  returnType = t,
                  args =
                    rw.variables.collect { params.foreach(rw.dispatch) }._1,
                  outArgs = Nil,
                  typeArgs = Nil,
                  body = None,
                  // Without a body, the contract is trusted, also that the
                  // function terminates (launched kernels must terminate)
                  contract = terminating(rw.dispatch(decl.decl.contract)),
                  inline =
                    decl.decl.specs.collectFirst { case CPPInline() => () }
                      .nonEmpty,
                  pure =
                    decl.decl.specs.collectFirst { case CPPPure() => () }
                      .nonEmpty,
                )(AbstractApplicable)(namedO)
              )
            declared = true
          case None
              if decl.decl.specs.exists(s =>
                s.isInstanceOf[CPPGpuConstant[Pre]] ||
                  s.isInstanceOf[CPPCudaDeviceFunction[Pre]]
              ) =>
            declareConstantMemory(decl, idx, namedO)
          // A global constant with a literal value, such as
          // `const int N = 64;`, is that value: then it needs no permission.
          case None
              if decl.decl.specs.exists(_.isInstanceOf[CPPConst[Pre]]) &&
                init.init.exists(isLiteral) =>
            cppGlobalConstants(RefCPPGlobalDeclaration(decl, idx)) =
              init.init.get
          case None =>
            cppGlobalNameSuccessor(RefCPPGlobalDeclaration(decl, idx)) = rw
              .globalDeclarations
              .declare(new HeapVariable(t, init.init.map(rw.dispatch))(namedO))
        }
      }
    }
  }

  def rewriteLocalDecl(decl: CPPLocalDeclaration[Pre]): Statement[Post] = {
    decl.drop()
    // A __shared__ array inside the kernel body (e.g. in a loop) is shared
    // memory of the kernel, collected by collectSharedMemory
    if (cudaSharedMem.contains(RefCPPLocalDeclaration(decl, 0)))
      return Block(Nil)(decl.o)

    decl.decl.specs.collectFirst { case CPPSpecificationType(t) =>
      CPP.unwrappedType(t)
    } match {
      case Some(t: CPPTClass[Pre]) => return rewriteClassLocalDecl(decl, t)
      case _ =>
    }

    val isArray =
      decl.decl.specs.collectFirst {
        case CPPSpecificationType(_: CPPTArray[Pre]) => ()
      }.isDefined
    if (isArray) { return rewriteArrayDeclaration(decl) }

    val t =
      decl.decl.specs.collectFirst { case t: CPPSpecificationType[Pre] =>
        rw.dispatch(t.t)
      }.get
    decl.decl.specs.foreach {
      case _: CPPSpecificationType[Pre] =>
      // Qualifiers that do not change the type
      case _: CPPConst[Pre] | _: CPPDevice[Pre] =>
      case _ => throw WrongCPPType(decl)
    }

    // LangTypesToCol makes it so that each declaration only has one init
    val init = decl.decl.inits.head

    val info = CPP.getDeclaratorInfo(init.decl)
    val varO: Origin = init.o.where(name = info.name)
    var v: Variable[Post] = new Variable[Post](t)(varO)

    implicit val o: Origin = init.o
    var result: Statement[Post] = Block(Nil)

    if (init.init.isDefined) {
      val preValue = init.init.get
      (t, preValue) match {
        case (SYCLTEvent(), inv: CPPInvocation[Pre])
            if inv.ref.get.name == "sycl::queue::submit" =>
          val (block, syclEventRef) = rewriteSYCLQueueSubmit(inv)
          v = syclEventRef
          result = block
        case (SYCLTEvent(), _) =>
          // Event variable types are changed to the eventClass they are linked to
          val postValue = rw.dispatch(preValue)
          v = new Variable(postValue.t)(varO)
          result = Block(Seq(LocalDecl(v), assignLocal(v.get, postValue)))
        case (SYCLTBuffer(_, _), inv: CPPInvocation[Pre])
            if inv.ref.get.isInstanceOf[RefSYCLConstructorDefinition[Pre]] =>
          // Buffer constructor
          if (!t.superTypeOf(rw.dispatch(inv.t))) {
            throw UnexpectedCPPTypeError(t, inv)
          }
          val (block, syclBufferRef) = rewriteSYCLBufferConstruction(
            inv,
            Some(varO),
          )
          v = syclBufferRef
          result = block
        case (SYCLTLocalAccessor(_, _), inv: CPPInvocation[Pre])
            if inv.ref.get.isInstanceOf[RefSYCLConstructorDefinition[Pre]] =>
          // Local accessor constructor
          if (!t.superTypeOf(rw.dispatch(inv.t))) {
            throw UnexpectedCPPTypeError(t, inv)
          }
          val newValue: NewArray[Post] =
            rw.dispatch(preValue) match {
              case arr: NewArray[Post] => arr
              case _ =>
                throw Unreachable(
                  "A SYCL local accessor should only be able to be initialized with a constructor that returns a new COL array."
                )
            }
          v =
            new Variable(newValue.t)(
              v.o
            ) // new type should be COL array, not local accessor, so update
          syclLocalAccessorVarToDimensions(v) = newValue.dims
          result = Block(Seq(LocalDecl(v), assignLocal(v.get, newValue)))
        case (SYCLTRange(_), _) | (SYCLTNDRange(_), _) =>
          syclRangeVariableToInitializer(v) = rw.dispatch(preValue)
        // const char *s = "..."; (the type checker does not coerce the
        // initializer of a local declaration)
        // int *p = 0; the literal 0 is the null pointer
        case (_: PointerType[Post], CIntegerValue(zero, _)) if zero == 0 =>
          result = Block(Seq(LocalDecl(v), assignLocal(v.get, Null[Post]())))
        case (pt: PointerType[Post], s: StringValue[Pre]) =>
          result = Block(Seq(
            LocalDecl(v),
            assignLocal(v.get, StringPointer[Post](s.value, t)),
          ))
        case _ =>
          result = Block(
            Seq(LocalDecl(v), assignLocal(v.get, rw.dispatch(preValue)))
          )
      }
    } else { t match { case _ => result = LocalDecl(v) } }
    cppNameSuccessor(RefCPPLocalDeclaration(decl, 0)) = v
    result
  }

  // In the body of a kernel: the parameters that it assigns are locals of the
  // thread. Outside the body, such as in the contract, they are the arguments.
  private var assignedParams: Map[CPPParam[Pre], Variable[Post]] = Map.empty

  private def withAssignedParams(
      func: CPPFunctionDefinition[Pre],
      body: => Statement[Post],
  ): Statement[Post] = {
    implicit val o: Origin = func.body.o
    def param(e: Expr[Pre]): Option[CPPParam[Pre]] =
      e match {
        case l: CPPLocal[Pre] => l.ref.collect { case RefCPPParam(p) => p }
        case _ => None
      }
    val params =
      func.body.collect {
        case PreAssignExpression(target, _) => param(target)
        case PostAssignExpression(target, _) => param(target)
      }.flatten.distinct
    if (params.isEmpty)
      return body
    val copies = params.map { p =>
      val arg = Local[Post](cppNameSuccessor.ref(RefCPPParam(p)))
      val v = new Variable[Post](cppNameSuccessor(RefCPPParam(p)).t)(p.o)
      (p, v, arg)
    }
    assignedParams = copies.map { case (p, v, _) => p -> v }.toMap
    try {
      Scope(
        copies.map(_._2),
        Block(copies.map { case (_, v, arg) =>
          assignLocal(v.get, arg)
        } :+ body),
      )
    } finally { assignedParams = Map.empty }
  }

  def local(local: CPPLocal[Pre]): Expr[Post] = {
    implicit val o: Origin = local.o
    local.ref.get match {
      case spec: SpecNameTarget[Pre] => rw.specLocal(spec, local, local.blame)
      case _: SpecInvocationTarget[Pre] => throw NotAValue(local)
      case ref: RefCPPParam[Pre] if assignedParams.contains(ref.decl) =>
        assignedParams(ref.decl).get
      case ref: RefCPPParam[Pre] =>
        if (cppCurrentDefinitionParamSubstitutions.nonEmpty)
          Local(cppNameSuccessor.ref(RefCPPParam(
            cppCurrentDefinitionParamSubstitutions.top
              .getOrElse(ref.decl, ref.decl)
          )))
        else
          Local(cppNameSuccessor.ref(ref))
      case RefCPPFunctionDefinition(_) => throw NotAValue(local)
      case ref: RefCPPGlobalDeclaration[Pre]
          if cudaConstantTables.contains(ref) =>
        readConstantTable(ref, const[Post](0))(PanicBlame(
          "The index of a number is 0."
        ))
      case ref: RefCPPGlobalDeclaration[Pre] if cudaConstants.contains(ref) =>
        val memory = cudaConstants(ref)
        if (memory.isArray)
          constantAddress(memory)
        else
          DerefPointer[Post](constantAddress(memory))(ConstantMemoryDeref(
            local
          ))
      case ref: RefCPPGlobalDeclaration[Pre]
          if cppGlobalConstants.contains(ref) =>
        rw.dispatch(cppGlobalConstants(ref))
      case ref @ RefCPPGlobalDeclaration(decl, initIdx) =>
        CPP.getDeclaratorInfo(decl.decl.inits(initIdx).decl).params match {
          case None =>
            DerefHeapVariable[Post](cppGlobalNameSuccessor.ref(ref))(
              local.blame
            )
          case Some(_) => throw NotAValue(local)
        }
      case ref: RefCPPLocalDeclaration[Pre] if cudaSharedVars.contains(ref) =>
        DerefPointer[Post](Local(cppNameSuccessor.ref(ref)))(StructLocalDeref(
          local
        ))
      case ref: RefCPPLocalDeclaration[Pre]
          if cppLocalHeapNameSuccessor.contains(ref) =>
        // In a loop or after a fork, the permission may be missing
        DerefPointer(HeapLocal[Post](cppLocalHeapNameSuccessor.ref(ref)))(
          StructLocalDeref(local)
        )
      case ref: RefCPPLocalDeclaration[Pre] =>
        CPP.unwrappedType(local.t) match {
          case _: SYCLTAccessor[Pre] =>
            // Referencing an accessor variable can only be done in kernels, otherwise an error will already have been thrown
            val accessor = syclAccessorSuccessor(ref)
            Deref[Post](currentThis.get, accessor.instanceField.ref)(
              SYCLAccessorFieldInsufficientReferencePermissionBlame(local)
            )
          case _: SYCLTLocalAccessor[Pre]
              if currentKernelType.get.isInstanceOf[BasicKernel] =>
            throw SYCLNoLocalAccessorsInBasicKernel(local)
          case _: SYCLTRange[Pre] | _: SYCLTNDRange[Pre] =>
            syclRangeVariableToInitializer(cppNameSuccessor(ref))
          case _ => Local(cppNameSuccessor.ref(ref))
        }
      case RefSYCLAccessMode(decl) => rw.dispatch(decl)
      case RefSYCLConstructorDefinition(_) => throw NotAValue(local)
      case _: RefCudaVec[Pre] => throw NotAValue(local)
      case _: RefCPPClass[Pre] => throw NotAValue(local)
      // A field used inside a member function is this->field
      case RefCPPClassField(field) if cppCurrentThis.nonEmpty =>
        Deref[Post](
          DerefPointer(cppCurrentThis.top.get)(PanicBlame(
            "this is not null, which every member function requires"
          )),
          cppClassFieldSuccessor.ref(field),
        )(local.blame)
    }
  }

  def preAssignExpr(preAssign: PreAssignExpression[Pre]): Expr[Post] = {
    CPP.unwrappedType(preAssign.target.t) match {
      case _: SYCLTEvent[Pre] =>
        throw SYCLReassigningOfVariableUnsupported(
          "event",
          "EventVariable",
          preAssign,
        )
      case _: SYCLTBuffer[Pre] =>
        throw SYCLReassigningOfVariableUnsupported(
          "buffer",
          "Buffer",
          preAssign,
        )
      case SYCLTAccessor(_, _, true) =>
        throw SYCLReassigningOfReadonlyAccessor(preAssign)
      case _ => rw.rewriteDefault(preAssign)
    }
  }

  def invocationStatement(eval: Eval[Pre]): Statement[Post] = {
    val inv = eval.expr.asInstanceOf[CPPInvocation[Pre]]
    inv.ref.get.name match {
      case "sycl::event::wait"
          if inv.applicable.isInstanceOf[CPPClassMethodOrFieldAccess[Pre]] =>
        implicit val o: Origin = inv.o
        rw.dispatch(
          inv.applicable.asInstanceOf[CPPClassMethodOrFieldAccess[Pre]]
            .classInstance
        ) match {
          case localVar: Local[Post] =>
            val accessors: Seq[SYCLAccessor[Post]] = currentlyRunningKernels
              .getOrElse(
                localVar,
                throw Unreachable(inv.o.messageInContext(
                  "Could not find the event variable in the stored running kernels."
                )),
              )
            syclKernelTermination(localVar, accessors)
          case _ =>
            throw Unreachable(inv.o.messageInContext(
              "The object on which the wait() method was called is not a locally declared SYCL event."
            ))
        }
      case "sycl::queue::submit" => rewriteSYCLQueueSubmit(inv)._1
      case _
          if inv.ref.get.isInstanceOf[RefSYCLConstructorDefinition[Pre]] &&
            inv.t.isInstanceOf[SYCLTBuffer[Pre]] =>
        rewriteSYCLBufferConstruction(inv)._1
      case _ => rw.rewriteDefault(eval)
    }
  }

  /** Arguments for the variable part of the parameters of a function like
    * printf cannot be referred to by its contract, so they are only evaluated
    * (reading memory still needs permission) before the call. String literals
    * need no evaluation.
    */
  private def withVarargs(
      target: CPPInvocationTarget[Pre],
      args: Seq[Expr[Pre]],
  )(call: Seq[Expr[Post]] => Expr[Post])(implicit o: Origin): Expr[Post] = {
    if (!CPP.isVarargs(target))
      return call(args.map(rw.dispatch))
    val fixed = CPP.getParamTypes(target).size
    val extra = args.drop(fixed).filter {
      case _: StringValue[Pre] => false
      case _ => true
    }
    val result = call(args.take(fixed).map(rw.dispatch))
    if (extra.isEmpty)
      result
    else
      With(Block(extra.map(e => Eval(rw.dispatch(e)))), result)
  }

  // Calls that may fail, and that do not set cudaErrorVar themselves (see
  // cudaMayFail)
  private val cudaOtherErrorCalls = Set(
    "cudaSetDevice",
    "cudaGetDevice",
    "cudaGetDeviceCount",
    "cudaGetDeviceProperties",
    "cudaDeviceGetAttribute",
    "cudaStreamCreate",
    "cudaStreamCreateWithFlags",
    "cudaStreamDestroy",
    "cudaEventCreate",
    "cudaEventCreateWithFlags",
    "cudaEventDestroy",
    "cudaFree",
    "cudaFreeAsync",
    "cudaFreeHost",
  )

  // The arguments of these calls occur more than once in their encoding
  private def checkNoAssignment(args: Seq[Expr[Pre]]): Unit =
    args.foreach(_.foreach {
      case a @ (_: PreAssignExpression[Pre] | _: PostAssignExpression[Pre]) =>
        throw CudaArgumentAssigns(a)
      case _ =>
    })

  def invocation(inv: CPPInvocation[Pre]): Expr[Post] =
    inv.applicable match {
      case CPPLocal(name, _) if name.startsWith("cuda") && {
            checkNoAssignment(inv.args)
            false
          } =>
        rewriteInvocation(inv)
      case CPPLocal(name, _)
          if cudaOtherErrorCalls.contains(name) && cudaErrorVar.nonEmpty =>
        implicit val o: Origin = inv.o
        val err = cudaErrorVar.top
        val status = new Variable[Post](cudaInt())(o.where(name = "status"))
        With(
          Block(Seq(
            LocalDecl(status),
            assignLocal(status.get, rewriteInvocation(inv)),
            assignLocal(
              err.get,
              Select[Post](status.get !== const[Post](0), status.get, err.get),
            ),
          )),
          status.get,
        )
      case _ => rewriteInvocation(inv)
    }

  private def rewriteInvocation(inv: CPPInvocation[Pre]): Expr[Post] = {
    val CPPInvocation(_, args, givenMap, yields) = inv
    implicit val o: Origin = inv.o
    (inv.applicable, args) match {
      case (CPPLocal("printf", Seq()), (fmt: StringValue[Pre]) +: rest) =>
        checkPrintfFormat(fmt, rest)
      case (CPPLocal("fprintf", Seq()), _ +: (fmt: StringValue[Pre]) +: rest) =>
        checkPrintfFormat(fmt, rest)
      case (CPPLocal("__vercors_free", Seq()), Seq(ptr))
          if CPP.unwrappedType(ptr.t).asPointer.isDefined =>
        return FreePointer[Post](rw.dispatch(ptr))(inv.blame)
      case (CPPLocal("cudaMalloc", Seq()), Seq(ptr, bytes)) =>
        return cudaMalloc(inv, ptr, bytes)
      case (CPPLocal("cudaMallocAsync", Seq()), Seq(ptr, bytes, stream)) =>
        return withEarly(
          inv,
          Some(stream),
          cudaMalloc(inv, ptr, bytes, Some(cudaStream(Some(stream)))),
        )
      case (CPPLocal("cudaFreeAsync", Seq()), Seq(ptr, stream)) =>
        return withEarly(inv, Some(stream), cudaFreeAsync(inv, ptr, stream))
      // Pinned host memory: allocated as with cudaMalloc (one heap); the
      // flags do not matter for verification
      case (
            CPPLocal(
              "cudaMallocHost" | "cudaHostAlloc" | "cudaMallocManaged",
              Seq(),
            ),
            Seq(ptr, bytes, _*),
          ) =>
        return cudaMalloc(inv, ptr, bytes)
      // Mapped host memory: one heap, so the device pointer is the host
      // pointer
      case (
            CPPLocal("cudaHostGetDevicePointer", Seq()),
            Seq(pDevice, pHost, _),
          ) =>
        val target =
          stripCasts(pDevice) match {
            case AddrOf(target) => target
            case _ => throw CudaUnsupportedRuntimeCall(inv)
          }
        return cudaMayFail(
          inv,
          "__vercors_cuda_mapped_status",
          Assign(rw.dispatch(target), rw.dispatch(stripCasts(pHost)))(
            AssignLocalOk
          ),
        )
      case (CPPLocal("cudaFreeHost", Seq()), Seq(ptr)) =>
        return With(
          Eval(FreePointer[Post](rw.dispatch(stripCasts(ptr)))(inv.blame)),
          cudaStatus(),
        )
      // memset on the host is modelled as cudaMemset (one heap); its result
      // (the pointer) is not modelled, so it can only be used as a statement
      case (CPPLocal("memset", Seq()), Seq(ptr, value, bytes)) =>
        return cudaMemset(inv, ptr, value, bytes, mayFail = false, None)
      // memcpy on the host, as memset
      case (CPPLocal("memcpy", Seq()), Seq(dst, src, bytes)) =>
        return cudaMemcpy(
          inv,
          dst,
          src,
          bytes,
          c_const[Pre](0),
          None,
          onHost = true,
        )
      case (CPPLocal("cudaMemset", Seq()), Seq(ptr, value, bytes)) =>
        // cudaMemset does not wait until it is done
        return cudaMemset(
          inv,
          ptr,
          value,
          bytes,
          mayFail = true,
          Option.when(cudaUsesStreams)(cudaStream(None)),
        )
      // cudaFree(0) and cudaFree(NULL) do nothing
      case (CPPLocal("cudaFree", Seq()), Seq(ptr)) if isNull(ptr) =>
        return cudaStatus()
      case (CPPLocal("cudaFree", Seq()), Seq(ptr))
          if CPP.unwrappedType(stripCasts(ptr).t).asPointer.isEmpty =>
        throw CudaUnsupportedRuntimeCall(inv)
      case (CPPLocal("cudaFree", Seq()), Seq(ptr)) =>
        // The bytes of the freed block become cuda_device_memory again:
        // its length (read before it is freed) times the size of an element.
        // The predicate takes a C int, and VerCors only converts an integer
        // to a C int through `% n`, so the bytes are taken modulo 2^63 (they
        // are smaller).
        val p = stripCasts(ptr)
        val release: (Seq[Statement[Post]], Seq[Statement[Post]]) =
          (
            cudaStatusHelpers.get("__vercors_cuda_release"),
            pointerElementBytes(p),
          ) match {
            case (Some(_), Some(elemBytes)) =>
              val pd = rw.dispatch(p)
              val length =
                PointerBlockLength[Post](pd)(PanicBlame(
                  "The pointer is not null here."
                ))
              val bytes = Cast[Post](
                UncheckedMath[Post](
                  Mod[Post](
                    length * const[Post](elemBytes),
                    const[Post](BigInt(2).pow(63)),
                  )(PanicBlame("The divisor is not zero."))
                ),
                TypeValue(cudaInt()),
              )
              (
                Seq(Eval(cudaGhostCall(
                  inv,
                  "__vercors_cuda_release",
                  Seq(
                    Select[Post](pd !== Null[Post](), bytes, c_const[Post](0))
                  ),
                  inv.blame,
                ))),
                Nil,
              )
            case _ => (Nil, Nil)
          }
        return With(
          Block(
            release._1 ++
              Seq(Eval(FreePointer[Post](rw.dispatch(p))(inv.blame))) ++
              release._2
          ),
          cudaStatus(),
        )
      case (CPPLocal("cudaMemcpy", Seq()), Seq(dst, src, bytes, kind)) =>
        return cudaMemcpy(inv, dst, src, bytes, kind, None)
      case (
            CPPLocal("cudaMemcpyAsync", Seq()),
            Seq(dst, src, bytes, kind, stream @ _*),
          ) =>
        return withEarly(
          inv,
          stream.headOption,
          cudaMemcpy(
            inv,
            dst,
            src,
            bytes,
            kind,
            Some(cudaStream(stream.headOption)),
          ),
        )
      case (
            CPPLocal("cudaMemsetAsync", Seq()),
            Seq(ptr, value, bytes, stream @ _*),
          ) =>
        return withEarly(
          inv,
          stream.headOption,
          cudaMemset(
            inv,
            ptr,
            value,
            bytes,
            mayFail = true,
            Some(cudaStream(stream.headOption)),
          ),
        )
      case (CPPLocal("cudaStreamSynchronize", Seq()), Seq(stream))
          if cudaUsesStreams =>
        return cudaMayFail(
          inv,
          "__vercors_cuda_stream_status",
          Block(
            cudaUseStream(inv, rw.dispatch(stream), inv.blame).toSeq :+
              cudaSynchronize(inv, Some(stream))
          ),
        )
      // Success means that all work of the stream is done; under no assumption
      // is that always the case
      case (CPPLocal("cudaStreamQuery", Seq()), Seq(stream))
          if cudaUsesStreams =>
        return cudaQuery(
          cudaUseStream(inv, rw.dispatch(stream), inv.blame).toSeq,
          cudaStatus(),
          cudaSynchronize(inv, Some(stream)),
        )
      case (CPPLocal("cudaStreamDestroy", Seq()), Seq(stream))
          if cudaUsesStreams =>
        return Then(
          globalInvocation(
            inv.ref.get.asInstanceOf[RefCPPGlobalDeclaration[Pre]],
            inv,
          ),
          StreamSynchronize[Post](
            rw.dispatch(stream),
            giveBack = false,
            Nil,
            more = true,
          ),
        )
      // Every record of an event has its own view. Recording moves all that the
      // stream holds to that view. What is left in the view of the previous
      // record goes back to its stream. (Later work of the stream, and of
      // streams that wait for the event, can take it from the view of the
      // record, see cudaRecordedViews.)
      case (CPPLocal("cudaEventRecord", Seq()), event +: stream)
          if cudaUsesStreams =>
        val s = cudaStream(stream.headOption)
        val e = rw.dispatch(event)
        return cudaMayFail(
          inv,
          "__vercors_cuda_stream_status",
          Block(
            cudaUseStream(inv, s, inv.blame).toSeq ++ Seq(
              cudaUseEvent(inv, e),
              cudaReturnRecord(inv, event),
              Eval(cudaGhostCall(
                inv,
                "__vercors_cuda_event_record",
                Seq(e, s),
                inv.blame,
              )),
              if (recordMayHold(inv) && !isFinalEvent(event))
                transfer(inv, s, eventView(inv, e))
              else
                Block[Post](Nil),
            )
          ),
        )
      // In specifications: what holds the permissions of a final event is its
      // stream
      case (CPPLocal("cuda_event", Seq()), Seq(event))
          if currentHostFunction.nonEmpty && isFinalEvent(event) =>
        return eventStream(inv, rw.dispatch(event))
      case (CPPLocal("cudaEventSynchronize", Seq()), Seq(event))
          if cudaUsesStreams =>
        val e = rw.dispatch(event)
        return cudaMayFail(
          inv,
          "__vercors_cuda_stream_status",
          Block(Seq(cudaUseEvent(inv, e), cudaSynchronizeEvent(inv, event))),
        )
      // Success means that the work before the event is done
      case (CPPLocal("cudaEventQuery", Seq()), Seq(event)) if cudaUsesStreams =>
        val e = rw.dispatch(event)
        return cudaQuery(
          Seq(cudaUseEvent(inv, e)),
          cudaStatus(),
          cudaSynchronizeEvent(inv, event),
        )
      case (CPPLocal("cudaEventElapsedTime", Seq()), Seq(_, start, end))
          if cudaUsesStreams =>
        val events = Seq(start, end)
        return cudaQuery(
          events.map(e => cudaUseEvent(inv, rw.dispatch(e))),
          globalInvocation(
            inv.ref.get.asInstanceOf[RefCPPGlobalDeclaration[Pre]],
            inv,
          ),
          Block(events.map(cudaSynchronizeEvent(inv, _))),
        )
      // The later work of the stream waits for the event. It takes what it needs
      // from the view of the record when it is given to the stream, so several
      // streams can wait for one event. (See cudaRecordedViews.)
      case (CPPLocal("cudaStreamWaitEvent", Seq()), Seq(stream, event, _*))
          if cudaUsesStreams =>
        val s = rw.dispatch(stream)
        val e = rw.dispatch(event)
        return cudaMayFail(
          inv,
          "__vercors_cuda_stream_status",
          Block(
            cudaUseStream(inv, s, inv.blame).toSeq ++
              (cudaUseEvent(inv, e) +:
                cudaWaitVars.topOption.flatMap(_.find(_._1 eq inv)).toSeq
                  .flatMap { case (_, stream, record) =>
                    Seq(
                      assignLocal[Post](stream.get, s),
                      assignLocal[Post](record.get, eventView(inv, e)),
                    )
                  })
          ),
        )
      case (CPPLocal("cudaEventDestroy", Seq()), Seq(event))
          if cudaUsesStreams =>
        val e = rw.dispatch(event)
        return With(
          Block(Seq(
            cudaUseEvent(inv, e),
            cudaReturnRecord(inv, event),
            Eval(cudaGhostCall(
              inv,
              "__vercors_cuda_event_destroy",
              Seq(e),
              inv.blame,
            )),
          )),
          globalInvocation(
            inv.ref.get.asInstanceOf[RefCPPGlobalDeclaration[Pre]],
            inv,
          ),
        )
      case (CPPLocal("cudaDeviceSynchronize", Seq()), Seq())
          if cudaErrorVar.nonEmpty =>
        return cudaMayFail(
          inv,
          if (cudaUsesStreams)
            "__vercors_cuda_stream_status"
          else
            "__vercors_cuda_launch_status",
          Block(
            if (cudaUsesStreams)
              cudaVisibleStreams(inv).map { case (key, s) =>
                giveBack(inv, s, key)
              } ++ cudaVisibleEvents(inv, eventMayHold(inv, _)).map(e =>
                giveBack(
                  inv,
                  Select[Post](
                    CurPerm[Post](AmbiguousLocation(eventView(inv, e))) >
                      NoPerm[Post](),
                    eventView(inv, e),
                    noStream,
                  ),
                )
              ) ++ // Records that were waited for, of events that are gone
                cudaWaitVars.topOption.toSeq.flatten.collect {
                  case (
                        wait @ CPPInvocation(_, Seq(_, event, _*), _, _),
                        _,
                        record,
                      ) if isBefore(wait, inv) && eventMayHold(wait, event) =>
                    giveBack(inv, record.get)
                }
            else
              Nil
          ),
        )
      // The last error, see cudaErrorVar
      // Where the next work for a stream gets its permission from. Without
      // streams, a launch is a call: there is nothing to say.
      case (
            CPPLocal(
              name @ ("cuda_from_host" | "cuda_from_stream" |
              "cuda_from_event"),
              Seq(),
            ),
            Seq(p),
          ) =>
        val place: StreamPlace[Post] =
          name match {
            case "cuda_from_host" => StreamFromHost()
            case "cuda_from_stream" => StreamFromStream()
            case _ => StreamFromEvent()
          }
        return With(
          if (cudaUsesStreams)
            StreamTakeFrom[Post](rw.dispatch(p), place)
          else
            Block(Nil),
          Void(),
        )
      case (CPPLocal("cudaGetLastError", Seq()), Seq())
          if cudaErrorVar.nonEmpty =>
        val err = cudaErrorVar.top
        val r = new Variable[Post](cudaInt())(o.where(name = "error"))
        return With(
          Block(Seq(
            LocalDecl(r),
            assignLocal(r.get, err.get),
            assignLocal(err.get, c_const[Post](0)),
          )),
          r.get,
        )
      case (CPPLocal("cudaPeekAtLastError", Seq()), Seq())
          if cudaErrorVar.nonEmpty =>
        return cudaErrorVar.top.get
      case _ =>
    }
    inv.ref.get match {
      case spec: SpecInvocationTarget[Pre] =>
        rw.specInvocation(
          None,
          spec,
          Nil,
          args,
          givenMap,
          yields,
          reveal = false,
          inv,
          inv.blame,
        )
      case ref: RefCPPFunctionDefinition[Pre] =>
        // Member functions get the object as first argument
        val thisArg: Seq[Expr[Post]] =
          if (!ref.decl.specs.exists(_.isInstanceOf[CPPMemberOf[Pre]]))
            Nil
          else
            inv.applicable match {
              case CPPClassMethodOrFieldAccess(DerefPointer(ptr), _) =>
                Seq(rw.dispatch(ptr))
              case CPPClassMethodOrFieldAccess(obj, _) =>
                Seq(AddrOf(rw.dispatch(obj)))
              case _ if cppCurrentThis.nonEmpty => Seq(cppCurrentThis.top.get)
              case _ => throw CPP.CPPTypeNotSupported(Some(inv))
            }
        // Parameters that the call leaves out get their default argument
        val params = CPP.paramsFromDeclarator(ref.decl.declarator)
        val allArgs = args ++ params.drop(args.size).flatMap(_.default)
        val call =
          withVarargs(ref, allArgs) { dispatchedArgs =>
            ProcedureInvocation[Post](
              cppFunctionSuccessor.ref(ref.decl),
              thisArg ++ dispatchedArgs,
              Nil,
              Nil,
              givenMap.map { case (Ref(v), e) => (rw.succ(v), rw.dispatch(e)) },
              yields.map { case (e, Ref(v)) => (rw.dispatch(e), rw.succ(v)) },
            )(
              if (thisArg.isEmpty)
                inv.blame
              else
                MemberCallBlame(inv, inv.blame)
            )
          }
        // A function that launches kernels (or reads the error) may leave
        // another error behind
        if (cudaErrorVar.nonEmpty && changesCudaError(ref.decl))
          Then(
            call,
            Block(
              (cudaErrorVar.top +: cudaPendingErrorVar.topOption.toSeq)
                .map(err =>
                  assignLocal(
                    err.get,
                    cudaHelperCall(inv, "__vercors_cuda_launch_status"),
                  )
                )
            ),
          )
        else
          call
      case RefCPPLambdaDefinition(_) => ???
      case e: RefCPPGlobalDeclaration[Pre] => globalInvocation(e, inv)
      case RefSYCLConstructorDefinition(typ) =>
        syclConstructorInvocation(typ, inv)
    }
  }

  def globalInvocation(
      e: RefCPPGlobalDeclaration[Pre],
      inv: CPPInvocation[Pre],
  ): Expr[Post] = {
    val CPPInvocation(applicable, givenArgs, givenMap, yields) = inv
    val RefCPPGlobalDeclaration(decls, initIdx) = e
    implicit val o: Origin = inv.o
    // Parameters that the call leaves out get their default argument
    val args = {
      val params = CPP.getDeclaratorInfo(decls.decl.inits(initIdx).decl).params
        .getOrElse(Nil)
      givenArgs ++ params.drop(givenArgs.size).flatMap(_.default)
    }

    val classInstance: Option[Expr[Post]] =
      applicable match {
        case CPPClassMethodOrFieldAccess(obj, _) => Some(rw.dispatch(obj))
        case _ => None
      }

    e.name match {
      case "sycl::item::get_id" if args.length == 1 =>
        getSimpleWorkItemId(inv, GlobalScope())
      case "sycl::item::get_range" if args.length == 1 =>
        getSimpleWorkItemRange(inv, GlobalScope())
      case "sycl::item::get_linear_id" =>
        getSimpleWorkItemLinearId(inv, GlobalScope())
      case "sycl::nd_item::get_local_id" if args.length == 1 =>
        getSimpleWorkItemId(inv, LocalScope())
      case "sycl::nd_item::get_local_range" if args.length == 1 =>
        getSimpleWorkItemRange(inv, LocalScope())
      case "sycl::nd_item::get_local_linear_id" =>
        getSimpleWorkItemLinearId(inv, LocalScope())
      case "sycl::nd_item::get_group" if args.length == 1 =>
        getSimpleWorkItemId(inv, GroupScope())
      case "sycl::nd_item::get_group_range" if args.length == 1 =>
        getSimpleWorkItemRange(inv, GroupScope())
      case "sycl::nd_item::get_group_linear_id" =>
        getSimpleWorkItemLinearId(inv, GroupScope())
      case "sycl::nd_item::get_global_id" if args.length == 1 =>
        getGlobalWorkItemId(inv)
      case "sycl::nd_item::get_global_range" if args.length == 1 =>
        getGlobalWorkItemRange(inv)
      case "sycl::nd_item::get_global_linear_id" =>
        getGlobalWorkItemLinearId(inv)
      case "sycl::accessor::get_range" =>
        classInstance match {
          case Some(Deref(_, ref)) =>
            val accessor =
              syclAccessorSuccessor.values
                .find(acc => ref.decl.equals(acc.instanceField)).get
            LiteralSeq[Post](
              TCInt(),
              accessor.rangeIndexFields.map(f =>
                Deref[Post](currentThis.get, f.ref)(
                  SYCLAccessorRangeIndexFieldInsufficientReferencePermissionBlame(
                    inv
                  )
                )
              ),
            )
          case _ => throw NotApplicable(inv)
        }
      case "sycl::local_accessor::get_range" =>
        classInstance match {
          case Some(Local(ref)) =>
            val dimensions = syclLocalAccessorVarToDimensions(ref.decl)
            LiteralSeq[Post](TCInt(), dimensions)
          case _ => throw NotApplicable(inv)
        }
      case "sycl::range::get" =>
        (classInstance, args) match {
          case (Some(seq: LiteralSeq[Post]), Seq(arg)) =>
            SeqSubscript(seq, rw.dispatch(arg))(
              SYCLRequestedRangeIndexOutOfBoundsBlame(seq, arg)
            ) // Range coming from calling get_range() on a (local)accessor
          case _ => throw NotApplicable(inv)
        }

      case _ =>
        val procedureRef: Ref[Post, Procedure[Post]] = cppFunctionDeclSuccessor
          .ref((decls, initIdx))
        withVarargs(e, args) { dispatchedArgs =>
          ProcedureInvocation[Post](
            procedureRef,
            dispatchedArgs,
            Nil,
            Nil,
            givenMap.map { case (Ref(v), e) => (rw.succ(v), rw.dispatch(e)) },
            yields.map { case (e, Ref(v)) => (rw.dispatch(e), rw.succ(v)) },
          )(inv.blame)
        }
    }
  }

  private def syclConstructorInvocation(
      typ: SYCLTConstructableClass[Pre],
      inv: CPPInvocation[Pre],
  ): Expr[Post] = {
    val CPPInvocation(_, args, _, _) = inv
    implicit val o: Origin = inv.o

    typ match {
      case SYCLTRange(_) => SYCLRange[Post](args.map(rw.dispatch))
      case SYCLTNDRange(_) =>
        SYCLNDRange[Post](rw.dispatch(args.head), rw.dispatch(args(1)))
      case SYCLTLocalAccessor(typ, _) =>
        val range = rw.dispatch(args.head).asInstanceOf[SYCLRange[Post]]
        NewArray(rw.dispatch(typ), range.dimensions, 0, false)(
          SYCLLocalAccessorArraySizeBlame(args.head)
        )
      case _ => ???
    }
  }

  private def rewriteSYCLQueueSubmit(
      invocation: CPPInvocation[Pre]
  ): (Block[Post], Variable[Post]) = {
    // Do not allow given and yields on the invocation
    if (invocation.givenArgs.nonEmpty || invocation.yields.nonEmpty)
      throw SYCLGivenYieldsOnSYCLMethodsUnsupported(invocation)

    // Get the lambda describing the command group
    val commandGroup = invocation.args.head
      .asInstanceOf[CPPLambdaDefinition[Pre]]
    val commandGroupBody: Statement[Pre] = commandGroup.body

    // Do not allow contracts for the command group
    if (commandGroup.contract.nonEmpty)
      throw SYCLContractForCommandGroupUnsupported(commandGroup.contract)

    // Get the kernel declarations in the command group
    val collectedKernelDeclarations: Seq[CPPInvocation[Pre]] = findStatements(
      commandGroupBody,
      {
        case Eval(inv: CPPInvocation[Pre])
            if inv.ref.isDefined &&
              inv.ref.get.name == "sycl::handler::parallel_for" =>
          Some(inv)
        case _ => None
      },
    )

    // Make sure there is only one kernel declaration in the command group
    if (collectedKernelDeclarations.isEmpty) {
      throw SYCLMissingKernel(commandGroupBody)
    } else if (collectedKernelDeclarations.size > 1) {
      throw SYCLNoMultipleKernels(
        commandGroupBody,
        collectedKernelDeclarations(1),
      )
    } else if (
      collectedKernelDeclarations.head.givenArgs.nonEmpty ||
      collectedKernelDeclarations.head.yields.nonEmpty
    ) {
      // Do not allow given and yields on the kernel
      throw SYCLGivenYieldsOnSYCLMethodsUnsupported(
        collectedKernelDeclarations.head
      )
    }

    // Create a class that can be used to create a 'this' object
    // It will be linked to the class made near the end of this method.
    val preEventClass: Class[Pre] =
      new ByReferenceClass(Nil, Nil, Nil, tt)(commandGroup.o)
    this.currentThis = Some(
      rw.dispatch(ThisObject[Pre](preEventClass.ref)(preEventClass.o))
    )

    // Generate conditions and accessor objects for each accessor declared in the command group
    val collectedAccessorDeclarations: Seq[CPPLocalDeclaration[Pre]] =
      findStatements(
        commandGroupBody,
        {
          case CPPDeclarationStatement(decl)
              if CPP.getBaseTypeFromSpecs(decl.decl.specs)
                .isInstanceOf[SYCLTAccessor[Pre]] =>
            Some(decl)
          case _ => None
        },
      )
    val (
      accessors,
      accessorRunMethodConditions,
      accessorParblockConditions,
      bufferAccessStatements,
    ) = rewriteSYCLAccessorDeclarations(collectedAccessorDeclarations)

    // Generate an array each local accessor declared in the command group
    val collectedLocalAccessorDeclarations: Seq[CPPLocalDeclaration[Pre]] =
      findStatements(
        commandGroupBody,
        {
          case CPPDeclarationStatement(decl)
              if CPP.getBaseTypeFromSpecs(decl.decl.specs)
                .isInstanceOf[SYCLTLocalAccessor[Pre]] =>
            Some(decl)
          case _ => None
        },
      )

    val nrOfCommandGroupStatements =
      findStatements(commandGroupBody, s => Some(s)).size
    // Check that there is no other code in the command group other than 1 kernel declaration and the found (local) accessors
    if (
      nrOfCommandGroupStatements >
        1 + collectedAccessorDeclarations.size +
        collectedLocalAccessorDeclarations.size
    ) { throw SYCLNoExtraCodeInCommandGroup(commandGroupBody) }

    val kernelDimensions = collectedKernelDeclarations.head.args.head
    val kernelDeclaration = collectedKernelDeclarations.head.args(1)
      .asInstanceOf[CPPLambdaDefinition[Pre]]

    // Get the kernel range type (which also checks if it is valid)
    val rangeType = getKernelRangeType(
      kernelDimensions.t,
      kernelDeclaration.declarator,
    )

    // Create a block of code for the kernel body based on what type of kernel it is
    val (kernelParBlock, contractRequires, contractEnsures) =
      rangeType match {
        case SYCLTRange(_) =>
          createBasicKernelBody(
            kernelDimensions,
            kernelDeclaration,
            accessorParblockConditions,
          )
        case SYCLTNDRange(_) =>
          createNDRangeKernelBody(
            kernelDimensions,
            kernelDeclaration,
            accessorParblockConditions,
            collectedLocalAccessorDeclarations,
          )
        case _ =>
          throw Unreachable(
            "Wrong type for the dimensions parameter of the kernel. " +
              "The dimensions parameter in a kernel declaration is supposed to be of type sycl::range<int> or sycl::nd_range<int>."
          )
      }

    // Create the pre- and postconditions for the run-method that will hold the generated kernel code
    val kernelRunnerPreCondition = {
      implicit val o: Origin = kernelDeclaration.contract.requires.o
      UnitAccountedPredicate(
        foldStar(
          currentKernelType.get.getRangeFieldPermissions(currentThis.get) ++
            accessorRunMethodConditions :+ getKernelQuantifiedCondition(
              kernelParBlock,
              removeKernelClassInstancePermissions(contractRequires),
            )
        )(commandGroupBody.o)
      )
    }
    val kernelRunnerPostCondition = {
      implicit val o: Origin = kernelDeclaration.contract.ensures.o
      UnitAccountedPredicate(
        foldStar(
          currentKernelType.get.getRangeFieldPermissions(currentThis.get) ++
            accessorRunMethodConditions :+ getKernelQuantifiedCondition(
              kernelParBlock,
              removeKernelClassInstancePermissions(contractEnsures),
            )
        )(commandGroupBody.o)
      )
    }

    // Declare the newly generated kernel code inside a run-method
    val kernelRunnerContract =
      ApplicableContract[Post](
        kernelRunnerPreCondition,
        kernelRunnerPostCondition,
        tt,
        tt,
        Nil,
        Nil,
        Nil,
        None,
      )(SYCLKernelRunMethodContractUnsatisfiableBlame(
        kernelRunnerPreCondition
      ))(commandGroup.o)
    val kernelRunner =
      new RunMethod[Post](
        body = Some(
          Scope(
            Nil,
            ParStatement[Post](kernelParBlock)(kernelDeclaration.body.o),
          )(kernelDeclaration.body.o)
        ),
        contract = kernelRunnerContract,
      )(KernelLambdaRunMethodBlame(kernelDeclaration))(commandGroup.o)

    // Create the surrounding class
    val postEventClass =
      new ByReferenceClass[Post](
        typeArgs = Seq(),
        decls =
          currentKernelType.get.getRangeFields ++
            accessors
              .flatMap(acc => acc.instanceField +: acc.rangeIndexFields) ++
            Seq(kernelRunner),
        supports = Seq(),
        intrinsicLockInvariant = tt,
      )(commandGroup.o.where(name = "SYCL_EVENT_CLASS"))
    rw.globalDeclarations.succeed(preEventClass, postEventClass)

    // Create a variable to refer to the class instance
    val eventClassRef =
      new Variable[Post](TByReferenceClass(postEventClass.ref, Seq()))(
        commandGroup.o.where(name = "sycl_event_ref")
      )
    // Store the class ref and read-write accessors to be used when the kernel is done running
    currentlyRunningKernels.put(
      eventClassRef.get(commandGroup.o),
      accessors
        .filter(acc => acc.accessMode.isInstanceOf[SYCLReadWriteAccess[Post]]),
    )

    // Declare a constructor for the class as a separate global method
    val eventClassConstructor = createEventClassConstructor(
      accessors,
      preEventClass,
      commandGroup.o,
    )

    // Create a new class instance and assign it to the class instance variable, then fork that variable
    val result =
      (
        Block[Post](
          bufferAccessStatements ++ Seq(
            LocalDecl[Post](eventClassRef)(commandGroup.o),
            assignLocal(
              eventClassRef.get(commandGroup.o),
              ProcedureInvocation[Post]( // Call constructor
                ref = eventClassConstructor.ref,
                args =
                  currentKernelType.get.getRangeValues ++
                    accessors.flatMap(acc =>
                      acc.buffer.generatedVar.get(acc.buffer.generatedVar.o) +:
                        acc.buffer.range.dimensions.map(dim => dim)
                    ),
                Nil,
                Nil,
                Nil,
                Nil,
              )(SYCLKernelRangeInvalidBlame())(commandGroup.o),
            )(commandGroup.o),
            Fork(eventClassRef.get(eventClassRef.o))(SYCLKernelForkBlame(
              kernelDeclaration
            ))(invocation.o),
          )
        )(invocation.o),
        eventClassRef,
      )

    // Reset the global variables as we are done processing the kernel
    currentKernelType = None
    currentDimensionIterVars.clear()
    syclAccessorSuccessor.clear()
    currentThis = None

    result
  }

  private def createBasicKernelBody(
      kernelDimensions: Expr[Pre],
      kernelDeclaration: CPPLambdaDefinition[Pre],
      accessorParblockConditions: Seq[Expr[Post]],
  ): (ParBlock[Post], Expr[Post], Expr[Post]) = {
    // Register the kernel dimensions
    val range: Seq[Expr[Post]] =
      rw.dispatch(kernelDimensions) match {
        case SYCLRange(dims) => dims
        case _ =>
          throw Unreachable(
            "The dimensions parameter of the kernel was not rewritten to a range."
          )
      }

    currentDimensionIterVars.clear()
    currentDimensionIterVars(GlobalScope()) = mutable.Buffer.empty
    val rangeFields: mutable.Buffer[InstanceField[Post]] = mutable.Buffer.empty
    range.indices.foreach(index => {
      implicit val o: Origin = range(index).o.where(name = s"range$index")
      val instanceField = new InstanceField[Post](TCInt(), Nil)
      rangeFields.append(instanceField)
      val iterVar = createRangeIterVar(
        GlobalScope(),
        index,
        Deref[Post](currentThis.get, instanceField.ref)(new SYCLRangeDerefBlame(
          instanceField
        )),
      )
      currentDimensionIterVars(GlobalScope()).append(iterVar)
    })
    currentKernelType = Some(
      BasicKernel(kernelDimensions.o, rangeFields.toSeq, range)
    )

    // Get the pre- and postcondition
    val UnitAccountedPredicate(contractRequires: Expr[Post]) = rw
      .dispatch(kernelDeclaration.contract.requires)
    val UnitAccountedPredicate(contractEnsures: Expr[Post]) = rw
      .dispatch(kernelDeclaration.contract.ensures)
    val idLimits = currentDimensionIterVars(GlobalScope()).map(iterVar => {
      implicit val o: Origin = iterVar.o
      Local[Post](iterVar.variable.ref) >= c_const(0) &&
      Local[Post](iterVar.variable.ref) < iterVar.to
    })
    implicit val o: Origin = kernelDeclaration.o

    // Create the parblock representing the kernels
    val parBlock =
      ParBlock[Post](
        decl = new ParBlockDecl[Post]()(o.where(name = "SYCL_BASIC_KERNEL")),
        iters = currentDimensionIterVars(GlobalScope()).toSeq,
        context_everywhere = rw
          .dispatch(kernelDeclaration.contract.contextEverywhere),
        requires = foldStar(
          currentKernelType.get.getRangeFieldPermissions(currentThis.get) ++
            idLimits ++ accessorParblockConditions :+ contractRequires
        ),
        ensures = foldStar(
          currentKernelType.get.getRangeFieldPermissions(currentThis.get) ++
            idLimits ++ accessorParblockConditions :+ contractEnsures
        ),
        content = rw.dispatch(kernelDeclaration.body),
      )(SYCLKernelParBlockFailureBlame(kernelDeclaration))

    (parBlock, contractRequires, contractEnsures)
  }

  private def createNDRangeKernelBody(
      kernelDimensions: Expr[Pre],
      kernelDeclaration: CPPLambdaDefinition[Pre],
      accessorParblockConditions: Seq[Expr[Post]],
      localAccessorDeclarations: Seq[CPPLocalDeclaration[Pre]],
  ): (ParBlock[Post], Expr[Post], Expr[Post]) = {
    // Register the kernel dimensions
    val (globalRange, localRange): (Seq[Expr[Post]], Seq[Expr[Post]]) =
      rw.dispatch(kernelDimensions) match {
        case SYCLNDRange(
              globalSize: SYCLRange[Post],
              localRange: SYCLRange[Post],
            ) =>
          (globalSize.dimensions, localRange.dimensions)
        case _ =>
          throw Unreachable(
            "The dimensions parameter of the kernel was not rewritten to an nd_range."
          )
      }

    currentDimensionIterVars.clear()
    currentDimensionIterVars(LocalScope()) = mutable.Buffer.empty
    currentDimensionIterVars(GroupScope()) = mutable.Buffer.empty
    val rangeFields: mutable.Buffer[InstanceField[Post]] = mutable.Buffer.empty
    localRange.indices.foreach(index => {
      {
        implicit val o: Origin = kernelDimensions.o
          .where(name = s"group_range$index")
        val groupInstanceField = new InstanceField[Post](TCInt(), Nil)
        rangeFields.append(groupInstanceField)
        val groupIterVar = createRangeIterVar(
          GroupScope(),
          index,
          Deref[Post](currentThis.get, groupInstanceField.ref)(
            new SYCLRangeDerefBlame(groupInstanceField)
          ),
        )
        currentDimensionIterVars(GroupScope()).append(groupIterVar)
      }
      {
        implicit val o: Origin = localRange(index).o
          .where(name = s"local_range$index")
        val localInstanceField = new InstanceField[Post](TCInt(), Nil)
        rangeFields.append(localInstanceField)
        val localIterVar = createRangeIterVar(
          LocalScope(),
          index,
          Deref[Post](currentThis.get, localInstanceField.ref)(
            new SYCLRangeDerefBlame(localInstanceField)
          ),
        )
        currentDimensionIterVars(LocalScope()).append(localIterVar)
      }
    })
    currentKernelType = Some(NDRangeKernel(
      kernelDimensions.o,
      rangeFields.toSeq,
      globalRange.zip(localRange).flatMap(tuple => Seq(tuple._1, tuple._2)),
    ))

    // Add the local accessors
    val localAccessorDecls: mutable.Buffer[Statement[Post]] =
      mutable.Buffer.empty
    val localAccessorVariables: mutable.Buffer[Variable[Post]] =
      mutable.Buffer.empty
    localAccessorDeclarations.foreach(localAccDecl => {
      localAccessorDecls.append(rewriteLocalDecl(localAccDecl))
      localAccessorVariables
        .append(cppNameSuccessor(RefCPPLocalDeclaration(localAccDecl, 0)))
    })

    // Get the pre- and postcondition
    val UnitAccountedPredicate(contractRequires: Expr[Post]) = rw
      .dispatch(kernelDeclaration.contract.requires)
    val UnitAccountedPredicate(contractEnsures: Expr[Post]) = rw
      .dispatch(kernelDeclaration.contract.ensures)
    val localIdLimits = currentDimensionIterVars(LocalScope()).map(iterVar => {
      implicit val o: Origin = iterVar.o
      Local[Post](iterVar.variable.ref) >= c_const(0) &&
      Local[Post](iterVar.variable.ref) < iterVar.to
    })
    val groupIdLimits = currentDimensionIterVars(GroupScope()).map(iterVar => {
      implicit val o: Origin = iterVar.o
      Local[Post](iterVar.variable.ref) >= c_const(0) &&
      Local[Post](iterVar.variable.ref) < iterVar.to
    })

    implicit val o: Origin = kernelDeclaration.o

    // Create the parblock representing the work-items inside work-groups
    val workItemParBlock = ParStatement[Post](
      ParBlock[Post](
        decl =
          new ParBlockDecl[Post]()(
            o.where(name = "SYCL_ND_RANGE_KERNEL_WORKITEMS")
          ),
        iters = currentDimensionIterVars(LocalScope()).toSeq,
        context_everywhere = rw
          .dispatch(kernelDeclaration.contract.contextEverywhere),
        requires = foldStar(
          currentKernelType.get.getRangeFieldPermissions(currentThis.get) ++
            groupIdLimits ++ localIdLimits ++ accessorParblockConditions :+
            contractRequires
        ),
        ensures = foldStar(
          currentKernelType.get.getRangeFieldPermissions(currentThis.get) ++
            groupIdLimits ++ localIdLimits ++ accessorParblockConditions :+
            contractEnsures
        ),
        content = rw.dispatch(kernelDeclaration.body),
      )(SYCLKernelParBlockFailureBlame(kernelDeclaration))
    )

    val quantifiedContractRequires = getKernelQuantifiedCondition(
      workItemParBlock.impl.asInstanceOf[ParBlock[Post]],
      removeLocalAccessorConditions(
        contractRequires,
        localAccessorVariables.toSeq,
      ),
    )
    val quantifiedContractEnsures = getKernelQuantifiedCondition(
      workItemParBlock.impl.asInstanceOf[ParBlock[Post]],
      removeLocalAccessorConditions(
        contractEnsures,
        localAccessorVariables.toSeq,
      ),
    )

    // Create the parblock representing the work-groups
    val workGroupParBlock =
      ParBlock[Post](
        decl =
          new ParBlockDecl[Post]()(
            o.where(name = "SYCL_ND_RANGE_KERNEL_WORKGROUPS")
          ),
        iters = currentDimensionIterVars(GroupScope()).toSeq,
        context_everywhere = tt,
        requires = foldStar(
          currentKernelType.get.getRangeFieldPermissions(currentThis.get) ++
            groupIdLimits ++ accessorParblockConditions :+
            quantifiedContractRequires
        ),
        ensures = foldStar(
          currentKernelType.get.getRangeFieldPermissions(currentThis.get) ++
            groupIdLimits ++ accessorParblockConditions :+
            quantifiedContractEnsures
        ),
        content = Scope(
          Nil,
          Block(localAccessorDecls.toSeq :+ workItemParBlock),
        ),
      )(SYCLKernelParBlockFailureBlame(kernelDeclaration))

    (workGroupParBlock, quantifiedContractRequires, quantifiedContractEnsures)
  }

  private def rewriteSYCLAccessorDeclarations(
      decls: Seq[CPPLocalDeclaration[Pre]]
  ): (
      Seq[SYCLAccessor[Post]],
      Seq[Expr[Post]],
      Seq[Expr[Post]],
      Seq[Statement[Post]],
  ) = {
    // SYCLBuffer to (accessor object, kernelRunnerConditions, kernelParblockConditions, bufferAccessStatements)
    val buffersToAccessorResults: mutable.Map[SYCLBuffer[
      Post
    ], (SYCLAccessor[Post], Expr[Post], Expr[Post], Statement[Post])] =
      mutable.Map.empty
    decls.foreach(decl => {
      val accDecl = decl.decl
      if (
        accDecl.inits.nonEmpty && accDecl.inits.head.init.isDefined &&
        accDecl.inits.head.init.get.isInstanceOf[CPPInvocation[Pre]]
      ) {
        accDecl.inits.head.init.get match {
          case inv @ CPPInvocation(
                _,
                Seq(bufferRef: CPPLocal[Pre], _, accessModeRef: CPPLocal[Pre]),
                _,
                _,
              ) =>
            rw.dispatch(accessModeRef) match {
              case accessMode: SYCLAccessMode[Post] =>
                val buffer = getFromAll(
                  syclBufferSuccessor,
                  cppNameSuccessor(bufferRef.ref.get),
                ).getOrElse(throw SYCLBufferOutOfScopeError(decl))
                val accName =
                  buffer.generatedVar.o.getPreferredNameOrElse().ucamel
                val accO: Origin = SYCLGeneratedAccessorPermissionsOrigin(decl)
                  .where(name = accName)
                val dimO: Origin = SYCLGeneratedAccessorPermissionsOrigin(decl)
                if (
                  !CPP.getBaseTypeFromSpecs(accDecl.specs)
                    .asInstanceOf[SYCLTAccessor[Pre]]
                    .superTypeOf(CPP.unwrappedType(inv.t))
                ) {
                  throw UnexpectedCPPTypeError(
                    CPP.getBaseTypeFromSpecs(accDecl.specs),
                    inv,
                  )
                }

                buffersToAccessorResults.get(buffer) match {
                  case Some((foundAcc, _, _, _)) =>
                    // Buffer already exists, so skip creation of fields and use already existing fields
                    val newAcc =
                      SYCLAccessor[Post](
                        buffer,
                        accessMode,
                        foundAcc.instanceField,
                        foundAcc.rangeIndexFields,
                      )(accDecl.o)
                    syclAccessorSuccessor(RefCPPLocalDeclaration(decl, 0)) =
                      newAcc

                    // Upgrade read access to write access if the new accessor wants write access, as is done in the SYCL specification in Table 4 of section 3.8.1 (page 27)
                    if (
                      foundAcc.accessMode
                        .isInstanceOf[SYCLReadOnlyAccess[Post]] &&
                      accessMode.isInstanceOf[SYCLReadWriteAccess[Post]]
                    ) {
                      val (basicPermissions, fieldArrayElementsPermission) =
                        getBasicAccessorPermissions(
                          newAcc,
                          this.currentThis.get,
                        )
                      buffersToAccessorResults(buffer) =
                        (
                          newAcc,
                          Star(basicPermissions, fieldArrayElementsPermission)(
                            accO
                          ),
                          basicPermissions,
                          getKernelsWaitingForBuffer(buffer, accessMode, decl),
                        )
                    }
                  case None =>
                    // No accessor for buffer exist in the command group, so make fields and permissions
                    val instanceField =
                      new InstanceField[Post](buffer.generatedVar.t, Nil)(accO)
                    val rangeIndexFields = Seq
                      .range(0, buffer.range.dimensions.size).map(i =>
                        new InstanceField[Post](TCInt(), Nil)(
                          dimO.where(name = s"${accName}_r$i")
                        )
                      )
                    val newAcc =
                      SYCLAccessor[Post](
                        buffer,
                        accessMode,
                        instanceField,
                        rangeIndexFields,
                      )(accDecl.o)
                    syclAccessorSuccessor(RefCPPLocalDeclaration(decl, 0)) =
                      newAcc

                    val (basicPermissions, fieldArrayElementsPermission) =
                      getBasicAccessorPermissions(newAcc, this.currentThis.get)
                    buffersToAccessorResults(buffer) =
                      (
                        newAcc,
                        Star(basicPermissions, fieldArrayElementsPermission)(
                          accO
                        ),
                        basicPermissions,
                        getKernelsWaitingForBuffer(buffer, accessMode, decl),
                      )
                }
              case _ =>
                throw Unreachable(accessModeRef.o.messageInContext(
                  "Access mode was rewritten to something invalid."
                ))
            }
          case _ =>
            throw Unreachable(
              accDecl.inits.head.init.get.o
                .messageInContext("Accessor declaration is malformed.")
            )
        }
      } else {
        throw Unreachable(
          decl.o.messageInContext("Accessor declaration is malformed.")
        )
      }
    })

    buffersToAccessorResults.values.foldLeft(
      (Nil, Nil, Nil, Nil): (
          Seq[SYCLAccessor[Post]],
          Seq[Expr[Post]],
          Seq[Expr[Post]],
          Seq[Statement[Post]],
      )
    )((result, value) => {
      (
        result._1 :+ value._1,
        result._2 :+ value._2,
        result._3 :+ value._3,
        result._4 :+ value._4,
      )
    })
  }

  private def getBasicAccessorPermissions(
      acc: SYCLAccessor[Post],
      classObj: Expr[Post],
  ): (Expr[Post], Perm[Post]) = {
    val perm: Expr[Post] =
      acc.accessMode match {
        case SYCLReadWriteAccess() => WritePerm[Post]()(acc.accessMode.o)
        case SYCLReadOnlyAccess() => ReadPerm[Post]()(acc.accessMode.o)
      }

    val rangeIndexDerefs: Seq[Expr[Post]] = acc.rangeIndexFields.map(f =>
      Deref[Post](classObj, f.ref)(new SYCLAccessorDimensionDerefBlame(f))(f.o)
    )

    (
      foldStar(
        acc.rangeIndexFields.map(f =>
          Perm(
            FieldLocation[Post](classObj, f.ref)(f.o),
            ReadPerm[Post]()(f.o),
          )(f.o)
        ) ++ Seq(
          Perm(
            FieldLocation[Post](classObj, acc.instanceField.ref)(
              acc.instanceField.o
            ),
            ReadPerm()(acc.instanceField.o),
          )(acc.instanceField.o),
          ValidArray(
            Deref[Post](classObj, acc.instanceField.ref)(
              new SYCLAccessorDerefBlame(acc.instanceField)
            )(acc.instanceField.o),
            rangeIndexDerefs.reduce((e1, e2) => (e1 * e2)(acc.buffer.o)),
          )(acc.instanceField.o),
        )
      )(acc.instanceField.o),
      Perm(
        ArrayLocation(
          Deref[Post](classObj, acc.instanceField.ref)(
            new SYCLAccessorDerefBlame(acc.instanceField)
          )(acc.instanceField.o),
          Any()(PanicBlame(
            "The accessor field is not null as that was proven in the previous conditions."
          ))(acc.instanceField.o),
        )(PanicBlame("All indices of the accessor array should be accessible"))(
          acc.instanceField.o
        ),
        perm,
      )(acc.accessMode.o),
    )
  }

  private def createEventClassConstructor(
      accessors: Seq[SYCLAccessor[Post]],
      preClass: Class[Pre],
      commandGroupO: Origin,
  ): Procedure[Post] = {
    val t = rw.dispatch(TByReferenceClass[Pre](preClass.ref, Seq()))
    rw.globalDeclarations.declare(
      withResult((result: Result[Post]) => {
        val constructorPostConditions: mutable.Buffer[Expr[Post]] =
          mutable.Buffer.empty
        val constructorArgs: mutable.Buffer[Variable[Post]] =
          mutable.Buffer.empty

        // Generate expressions that check the bounds of the given range
        constructorArgs.appendAll(currentKernelType.get.getRangeFields.map(f =>
          new Variable[Post](TCInt())(f.o)
        ))
        constructorPostConditions.appendAll(
          currentKernelType.get
            .getConstructorPostConditions(result, constructorArgs)
        )
        val preConditions =
          UnitAccountedPredicate[Post](
            currentKernelType.get
              .getRangeSizeChecksForConstructor(constructorArgs)
          )(commandGroupO)

        accessors.foreach(acc => {
          val newConstructorAccessorArg =
            new Variable[Post](acc.buffer.generatedVar.t)(acc.instanceField.o)
          val newConstructorAccessorDimensionArgs = acc.rangeIndexFields
            .map(f => new Variable[Post](TCInt())(f.o))

          val (basicPermissions, fieldArrayElementsPermission) =
            getBasicAccessorPermissions(acc, result)
          constructorPostConditions.append(basicPermissions)
          constructorPostConditions.append(fieldArrayElementsPermission)
          constructorPostConditions.append(
            foldStar[Post](
              Eq[Post](
                Deref[Post](result, acc.instanceField.ref)(
                  new SYCLAccessorDerefBlame(acc.instanceField)
                )(acc.instanceField.o),
                Local[Post](newConstructorAccessorArg.ref)(
                  newConstructorAccessorArg.o
                ),
              )(newConstructorAccessorArg.o) +:
                Seq.range(0, acc.rangeIndexFields.size).map(i =>
                  Eq[Post](
                    Deref[Post](result, acc.rangeIndexFields(i).ref)(
                      new SYCLAccessorDimensionDerefBlame(
                        acc.rangeIndexFields(i)
                      )
                    )(acc.rangeIndexFields(i).o),
                    Local[Post](newConstructorAccessorDimensionArgs(i).ref)(
                      newConstructorAccessorDimensionArgs(i).o
                    ),
                  )(newConstructorAccessorDimensionArgs(i).o)
                )
            )(acc.o)
          )

          constructorArgs.append(newConstructorAccessorArg)
          constructorArgs.appendAll(newConstructorAccessorDimensionArgs)
        })

        {
          implicit val o: Origin = commandGroupO
          new Procedure[Post](
            returnType = t,
            args = constructorArgs.toSeq,
            outArgs = Seq(),
            typeArgs = Seq(),
            body = None,
            contract =
              ApplicableContract[Post](
                preConditions,
                SplitAccountedPredicate(
                  left = UnitAccountedPredicate(
                    (result !== Null()) && (TypeOf(result) === TypeValue(t))
                  ),
                  right = UnitAccountedPredicate[Post](foldStar[Post](
                    constructorPostConditions.toSeq :+ IdleToken[Post](result)
                  )),
                ),
                tt,
                tt,
                Seq(),
                Seq(),
                Seq(),
                None,
              )(SYCLKernelConstructorNontrivialUnsatisfiableBlame(
                commandGroupO
              )),
          )(SYCLKernelConstructorCallableFailureBlame())(
            o.where(name = "event_constructor")
          )
        }
      })(commandGroupO)
    )
  }

  // Returns what kind of kernel we are working with and check that the kernel ranges match with the (nd_)item ranges
  private def getKernelRangeType(
      complicatedKernelRangeType: Type[Pre],
      lambdaDeclarator: CPPDeclarator[Pre],
  ): Type[Pre] = {
    val kernelRangeType =
      complicatedKernelRangeType match {
        case primitive: CPPPrimitiveType[Pre] =>
          CPP.getBaseTypeFromSpecs(primitive.specifiers)
        case typ => typ
      }
    val lambdaParams = CPP.paramsFromDeclarator(lambdaDeclarator)
    if (lambdaParams.size != 1) {
      throw SYCLIncorrectParallelForLambdaArgument(lambdaDeclarator.o)
    }
    val lambdaArgType = CPP.getBaseTypeFromSpecs(lambdaParams.head.specifiers)
    (kernelRangeType, lambdaArgType) match {
      case (SYCLTRange(rangeDimCount), SYCLTItem(itemDimCount))
          if rangeDimCount == itemDimCount =>
      case (SYCLTNDRange(rangeDimCount), SYCLTNDItem(itemDimCount))
          if rangeDimCount == itemDimCount =>
      case _ => throw SYCLIncorrectParallelForLambdaArgument(lambdaDeclarator.o)
    }
    kernelRangeType
  }

  // Generate the IterVariables that are passed to the parblock as ranges
  private def createRangeIterVar(
      scope: KernelScopeLevel,
      dimension: Int,
      maxRange: Expr[Post],
  )(implicit o: Origin): IterVariable[Post] = {
    val variable =
      new Variable[Post](TCInt())(o.where(name = s"${scope.idName}_$dimension"))
    new IterVariable[Post](variable, c_const(0), maxRange)
  }

  // Used for generation the contract for the method wrapping the parblocks
  // Code based on the quantify() method in ParBlockEncoder
  private def getKernelQuantifiedCondition(
      block: ParBlock[Post],
      condition: Expr[Post],
  )(implicit o: Origin): Expr[Post] = {
    val parEncoder = new ParBlockEncoder[Pre]()
    val rangesMap: mutable.Map[Variable[Post], (Expr[Post], Expr[Post])] =
      mutable.Map.empty
    block.iters.map(iterVar =>
      rangesMap.put(iterVar.variable, (iterVar.from, iterVar.to))
    )

    val conditions = AstBuildHelpers.unfoldStar(condition)
    val vars = block.iters.map(_.variable).toSet

    val rewrittenExpr = conditions.map(cond => {
      val quantVars = parEncoder.depVars(vars, cond)
      val nonQuantVars = vars.diff(quantVars)

      val scale =
        (x: Expr[Post]) =>
          nonQuantVars.foldLeft(x)((body, iter) => {
            val scale = rangesMap(iter)._2 - rangesMap(iter)._1
            Scale(scale, body)(PanicBlame(
              "Par block was checked to be non-empty"
            ))
          })

      if (quantVars.isEmpty)
        scale(cond)
      else
        rw.variables.scope {
          rw.localHeapVariables.scope {
            val range = quantVars.map(v =>
              rangesMap(v)._1 <= Local[Post](v.ref) &&
                Local[Post](v.ref) < rangesMap(v)._2
            ).reduceOption[Expr[Post]](And(_, _)).getOrElse(tt)

            cond match {
              case Forall(bindings, Nil, body) =>
                Forall(bindings ++ quantVars, Nil, range ==> scale(body))
              case s @ Starall(bindings, Nil, body) =>
                Starall(bindings ++ quantVars, Nil, range ==> scale(body))(
                  s.blame
                )
              case other =>
                Starall(quantVars.toSeq, Nil, range ==> scale(other))(
                  ParBlockNotInjective(block, other)
                )
            }
          }
        }
    })

    AstBuildHelpers.foldStar(rewrittenExpr)
  }

  private def getSimpleWorkItemId(
      inv: CPPInvocation[Pre],
      level: KernelScopeLevel,
  )(implicit o: Origin): Expr[Post] = {
    SeqSubscript[Post](
      LiteralSeq(
        TCInt(),
        currentDimensionIterVars(level).map(iterVar => iterVar.variable.get)
          .toSeq,
      ),
      rw.dispatch(inv.args.head),
    )(SYCLItemMethodSeqBoundFailureBlame(inv))
  }

  private def getSimpleWorkItemRange(
      inv: CPPInvocation[Pre],
      level: KernelScopeLevel,
  )(implicit o: Origin): Expr[Post] = {
    SeqSubscript[Post](
      LiteralSeq(
        TCInt(),
        currentDimensionIterVars(level).map(iterVar => iterVar.to).toSeq,
      ),
      rw.dispatch(inv.args.head),
    )(SYCLItemMethodSeqBoundFailureBlame(inv))
  }

  private def getSimpleWorkItemLinearId(
      inv: CPPInvocation[Pre],
      level: KernelScopeLevel,
  )(implicit o: Origin): Expr[Post] = {
    val args: Seq[Expr[Post]] =
      (currentDimensionIterVars(level).map(iterVar => iterVar.variable.get) ++
        currentDimensionIterVars(level).map(iterVar => iterVar.to)).toSeq

    currentDimensionIterVars(level).size match {
      case i @ (2 | 3) =>
        syclHelperFunctions(s"sycl_:_:linearize_$i")(
          args,
          SYCLItemMethodInvocationBlame(inv),
          o,
        )
      case _ => currentDimensionIterVars(level).head.variable.get
    }
  }

  private def getGlobalWorkItemId(
      inv: CPPInvocation[Pre]
  )(implicit o: Origin): Expr[Post] = {
    val args: Seq[Expr[Post]] = Seq(
      SeqSubscript[Post](
        LiteralSeq(
          TCInt(),
          currentDimensionIterVars(LocalScope())
            .map(iterVar => iterVar.variable.get).toSeq,
        ),
        rw.dispatch(inv.args.head),
      )(SYCLItemMethodSeqBoundFailureBlame(inv)),
      SeqSubscript[Post](
        LiteralSeq(
          TCInt(),
          currentDimensionIterVars(GroupScope())
            .map(iterVar => iterVar.variable.get).toSeq,
        ),
        rw.dispatch(inv.args.head),
      )(SYCLItemMethodSeqBoundFailureBlame(inv)),
      SeqSubscript[Post](
        LiteralSeq(
          TCInt(),
          currentDimensionIterVars(LocalScope()).map(iterVar => iterVar.to)
            .toSeq,
        ),
        rw.dispatch(inv.args.head),
      )(SYCLItemMethodSeqBoundFailureBlame(inv)),
      SeqSubscript[Post](
        LiteralSeq(
          TCInt(),
          currentDimensionIterVars(GroupScope()).map(iterVar => iterVar.to)
            .toSeq,
        ),
        rw.dispatch(inv.args.head),
      )(SYCLItemMethodSeqBoundFailureBlame(inv)),
    )

    syclHelperFunctions("sycl_:_:linearize_2")(
      args,
      SYCLItemMethodInvocationBlame(inv),
      o,
    )
  }

  private def getGlobalWorkItemRange(
      inv: CPPInvocation[Pre]
  )(implicit o: Origin): Expr[Post] = {
    val args: Seq[Expr[Post]] = Seq(
      SeqSubscript[Post](
        LiteralSeq(
          TCInt(),
          currentDimensionIterVars(LocalScope()).map(iterVar => iterVar.to)
            .toSeq,
        ),
        rw.dispatch(inv.args.head),
      )(SYCLItemMethodSeqBoundFailureBlame(inv)),
      SeqSubscript[Post](
        LiteralSeq(
          TCInt(),
          currentDimensionIterVars(GroupScope()).map(iterVar => iterVar.to)
            .toSeq,
        ),
        rw.dispatch(inv.args.head),
      )(SYCLItemMethodSeqBoundFailureBlame(inv)),
    )

    syclHelperFunctions("sycl_:_:nd_item_:_:get_global_range")(
      args,
      SYCLItemMethodInvocationBlame(inv),
      o,
    )
  }

  private def getGlobalWorkItemLinearId(
      inv: CPPInvocation[Pre]
  )(implicit o: Origin): Expr[Post] = {
    val ids = currentDimensionIterVars(GroupScope()).indices.map(i => {
      getGlobalWorkItemId(
        CPPInvocation[Pre](tt, Seq(c_const(i)), Nil, Nil)(PanicBlame(
          s"Method sycl::nd_item::get_global_id($i) should callable here."
        ))
      )
    })
    val ranges = currentDimensionIterVars(GroupScope()).indices.map(i => {
      getGlobalWorkItemRange(
        CPPInvocation[Pre](tt, Seq(c_const(i)), Nil, Nil)(PanicBlame(
          s"Method sycl::nd_item::get_global_range($i) should callable here."
        ))
      )
    })

    ids.size match {
      case i @ (2 | 3) =>
        syclHelperFunctions(s"sycl_:_:linearize_$i")(
          ids ++ ranges,
          SYCLItemMethodInvocationBlame(inv),
          o,
        )
      case _ => ids.head
    }
  }

  private def rewriteSYCLBufferConstruction(
      inv: CPPInvocation[Pre],
      maybeVarNameO: Option[Origin] = None,
  ): (Statement[Post], Variable[Post]) = {
    implicit val o: Origin = inv.o
    val varNameO = maybeVarNameO.getOrElse(o)
    val preType = inv.t.asInstanceOf[SYCLTBuffer[Pre]]
    val postType = rw.dispatch(preType).asInstanceOf[SYCLTBuffer[Post]]

    // Generate or get the exclusive access predicate and copy procedures
    val (exclusiveAccessPredicate, copyHostDataToBufferProcedure, _) =
      syclBufferTypeToHostPredicateAndProcedures.get(postType) match {
        case Some(triple) => triple
        case None =>
          val preGeneratedPredicate = preType.generateExclusiveAccessPredicate()
          val postGeneratedPredicate = postType
            .generateExclusiveAccessPredicate()
          rw.globalDeclarations
            .succeed(preGeneratedPredicate, postGeneratedPredicate)
          val preCopyHostDataToBufferProcedure = preType
            .generateCopyHostDataToBufferProcedure()
          val postCopyHostDataToBufferProcedure = postType
            .generateCopyHostDataToBufferProcedure()
          rw.globalDeclarations.succeed(
            preCopyHostDataToBufferProcedure,
            postCopyHostDataToBufferProcedure,
          )
          val preCopyBufferToHostDataProcedure = preType
            .generateCopyBufferToHostDataProcedure(preGeneratedPredicate.ref)
          val postCopyBufferToHostDataProcedure = postType
            .generateCopyBufferToHostDataProcedure(postGeneratedPredicate.ref)
          rw.globalDeclarations.succeed(
            preCopyBufferToHostDataProcedure,
            postCopyBufferToHostDataProcedure,
          )

          syclBufferTypeToHostPredicateAndProcedures.put(
            postType,
            (
              postGeneratedPredicate,
              postCopyHostDataToBufferProcedure,
              postCopyBufferToHostDataProcedure,
            ),
          )
          (
            postGeneratedPredicate,
            postCopyHostDataToBufferProcedure,
            postCopyBufferToHostDataProcedure,
          )
      }

    // Get arguments
    val hostData = rw.dispatch(inv.args.head)
    val range =
      rw.dispatch(inv.args(1)) match {
        case r: SYCLRange[Post] => r
        case _ =>
          throw Unreachable(
            "The range parameter of the buffer was not rewritten to a range."
          )
      }

    // Call the method that copies the hostData contents to the buffer
    val args = Seq(hostData, range.size)
    val copyInv =
      ProcedureInvocation[Post](
        copyHostDataToBufferProcedure.ref,
        args,
        Nil,
        Nil,
        Nil,
        Nil,
      )(SYCLBufferConstructionInvocationBlame(inv))

    // Fold predicate to gain exclusive access to the hostData
    val gainExclusiveAccess =
      Fold(ScaledPredicateApply(
        PredicateApply[Post](exclusiveAccessPredicate.ref, args),
        WritePerm(),
      ))(SYCLBufferConstructionFoldFailedBlame(inv))

    val v = new Variable[Post](TArray(postType.typ))(varNameO)
    syclBufferSuccessor.top
      .put(v, SYCLBuffer[Post](hostData, v, range, postType))

    val result: Statement[Post] = Block(
      Seq(LocalDecl(v), assignLocal(v.get, copyInv), gainExclusiveAccess)
    )
    (result, v)
  }

  private def destroySYCLBuffer(
      buffer: SYCLBuffer[Post],
      scope: CPPLifetimeScope[_],
  ): Statement[Post] = {
    implicit val o: Origin = buffer.o

    // Wait for SYCL kernels that access the buffer to finish executing
    val kernelsToTerminate = currentlyRunningKernels.filter(tuple =>
      tuple._2.exists(acc =>
        acc.buffer.equals(buffer) &&
          acc.accessMode.isInstanceOf[SYCLReadWriteAccess[Post]]
      )
    )
    val kernelTerminations =
      kernelsToTerminate.map(tuple => syclKernelTermination(tuple._1, tuple._2))
        .toSeq

    // Get the exclusive access predicate and copy procedures
    val (exclusiveAccessPredicate, _, copyBufferToHostDataProcedure) =
      syclBufferTypeToHostPredicateAndProcedures(buffer.typ)

    // Call the method that copies the buffer contents to the hostData
    val copyInv =
      ProcedureInvocation[Post](
        copyBufferToHostDataProcedure.ref,
        Seq(buffer.hostData, buffer.generatedVar.get),
        Nil,
        Nil,
        Nil,
        Nil,
      )(SYCLBufferDestructionInvocationBlame(buffer.generatedVar, scope))

    // Unfold predicate to release exclusive access to the hostData
    val args = Seq(buffer.hostData, buffer.range.size)
    val removeExclusiveAccess =
      Unfold(ScaledPredicateApply(
        PredicateApply[Post](exclusiveAccessPredicate.ref, args),
        WritePerm(),
      ))(SYCLBufferDestructionUnfoldFailedBlame(buffer.generatedVar, scope))

    Block(kernelTerminations ++ Seq(Eval(copyInv), removeExclusiveAccess))
  }

  private def getKernelsWaitingForBuffer(
      buffer: SYCLBuffer[Post],
      mode: SYCLAccessMode[Post],
      source: CPPLocalDeclaration[Pre],
  ): Statement[Post] = {
    implicit val o: Origin = source.o

    val kernelsToWaitFor: mutable.Map[Local[Post], Seq[SYCLAccessor[Post]]] =
      mode match {
        case SYCLReadOnlyAccess() =>
          currentlyRunningKernels.filter(tuple =>
            tuple._2.exists(acc =>
              acc.accessMode.isInstanceOf[SYCLReadWriteAccess[Post]] &&
                acc.buffer.equals(buffer)
            )
          )
        case SYCLReadWriteAccess() =>
          currentlyRunningKernels
            .filter(tuple => tuple._2.exists(acc => acc.buffer.equals(buffer)))
      }

    Block[Post](
      kernelsToWaitFor.map(tuple => syclKernelTermination(tuple._1, tuple._2))
        .toSeq
    )
  }

  def rewriteSubscript(sub: AmbiguousSubscript[Pre]): Expr[Post] =
    sub match {
      case AmbiguousSubscript(base: CPPLocal[Pre], index)
          if base.ref.exists(cudaConstantTables.contains) =>
        readConstantTable(base.ref.get, rw.dispatch(index))(ConstantTableBounds(
          sub
        ))(sub.o)
      case AmbiguousSubscript(base: CPPLocal[Pre], index)
          if CPP.unwrappedType(base.t).isInstanceOf[SYCLTAccessor[Pre]] =>
        CPP.unwrappedType(base.t) match {
          case SYCLTAccessor(_, 1, _) =>
            ArraySubscript[Post](
              Deref[Post](
                currentThis.get,
                syclAccessorSuccessor(base.ref.get).instanceField.ref,
              )(new SYCLAccessorDerefBlame(
                syclAccessorSuccessor(base.ref.get).instanceField
              ))(sub.o),
              rw.dispatch(index),
            )(SYCLAccessorArraySubscriptErrorBlame(sub))(sub.o)
          case t: SYCLTAccessor[Pre] =>
            throw SYCLWrongNumberOfSubscriptsForAccessor(sub, 1, t.dimCount)
          case _ => ???
        }
      case AmbiguousSubscript(
            AmbiguousSubscript(base: CPPLocal[Pre], indexX),
            indexY,
          ) if CPP.unwrappedType(base.t).isInstanceOf[SYCLTAccessor[Pre]] =>
        implicit val o: Origin = sub.o
        val accessor = syclAccessorSuccessor(base.ref.get)
        val linearizeArgs = Seq(
          rw.dispatch(indexX),
          rw.dispatch(indexY),
          Deref[Post](currentThis.get, accessor.rangeIndexFields(0).ref)(
            new SYCLAccessorDimensionDerefBlame(accessor.rangeIndexFields(0))
          ),
          Deref[Post](currentThis.get, accessor.rangeIndexFields(1).ref)(
            new SYCLAccessorDimensionDerefBlame(accessor.rangeIndexFields(1))
          ),
        )
        CPP.unwrappedType(base.t) match {
          case SYCLTAccessor(_, 2, _) =>
            ArraySubscript[Post](
              Deref[Post](currentThis.get, accessor.instanceField.ref)(
                new SYCLAccessorDerefBlame(accessor.instanceField)
              ),
              syclHelperFunctions("sycl_:_:linearize_2")(
                linearizeArgs,
                SYCLAccessorArraySubscriptLinearizeInvocationBlame(
                  sub,
                  base,
                  Seq(indexX, indexY),
                ),
                o,
              ),
            )(SYCLAccessorArraySubscriptErrorBlame(sub))
          case t: SYCLTAccessor[Pre] =>
            throw SYCLWrongNumberOfSubscriptsForAccessor(sub, 2, t.dimCount)
          case _ => ???
        }
      case AmbiguousSubscript(
            AmbiguousSubscript(
              AmbiguousSubscript(base: CPPLocal[Pre], indexX),
              indexY,
            ),
            indexZ,
          ) if CPP.unwrappedType(base.t).isInstanceOf[SYCLTAccessor[Pre]] =>
        implicit val o: Origin = sub.o
        val accessor = syclAccessorSuccessor(base.ref.get)
        val linearizeArgs = Seq(
          rw.dispatch(indexX),
          rw.dispatch(indexY),
          rw.dispatch(indexZ),
          Deref[Post](currentThis.get, accessor.rangeIndexFields(0).ref)(
            new SYCLAccessorDimensionDerefBlame(accessor.rangeIndexFields(0))
          ),
          Deref[Post](currentThis.get, accessor.rangeIndexFields(1).ref)(
            new SYCLAccessorDimensionDerefBlame(accessor.rangeIndexFields(1))
          ),
          Deref[Post](currentThis.get, accessor.rangeIndexFields(2).ref)(
            new SYCLAccessorDimensionDerefBlame(accessor.rangeIndexFields(2))
          ),
        )
        CPP.unwrappedType(base.t) match {
          case SYCLTAccessor(_, 3, _) =>
            ArraySubscript[Post](
              Deref[Post](currentThis.get, accessor.instanceField.ref)(
                new SYCLAccessorDerefBlame(accessor.instanceField)
              ),
              syclHelperFunctions("sycl_:_:linearize_3")(
                linearizeArgs,
                SYCLAccessorArraySubscriptLinearizeInvocationBlame(
                  sub,
                  base,
                  Seq(indexX, indexY, indexZ),
                ),
                o,
              ),
            )(SYCLAccessorArraySubscriptErrorBlame(sub))
          case t: SYCLTAccessor[Pre] =>
            throw SYCLWrongNumberOfSubscriptsForAccessor(sub, 3, t.dimCount)
          case _ => ???
        }
      case _ => rw.rewriteDefault(sub)
    }

  def rewriteLifetimeScope(scope: CPPLifetimeScope[Pre]): Statement[Post] = {
    implicit val o: Origin = scope.o

    val successorMap = mutable.Map.empty[Variable[Post], SYCLBuffer[Post]]

    val rewrittenBody =
      syclBufferSuccessor.having(successorMap) { rw.dispatch(scope.body) }

    // Destroy all buffers and copy their data back to host
    val bufferDestructions: Seq[Statement[Post]] =
      successorMap.map(tuple => destroySYCLBuffer(tuple._2, scope)).toSeq

    Block[Post](rewrittenBody +: bufferDestructions)
  }

  def deref(deref: CPPClassMethodOrFieldAccess[Pre]): Expr[Post] = {
    deref.ref.get match {
      case dim: RefCudaVecDim[Pre] => cudaDeref(dim)(deref.o)
      case RefCPPClassField(field) =>
        Deref[Post](
          rw.dispatch(deref.classInstance),
          cppClassFieldSuccessor.ref(field),
        )(deref.blame)(deref.o)
      case spec: SpecDerefTarget[Pre] =>
        rw.specDeref(deref.classInstance, spec, deref, deref.blame)
      case target: RefCPPGlobalDeclaration[Pre] => ???
      case target: SpecInvocationTarget[Pre] => ???
    }
  }

  private def removeKernelClassInstancePermissions(
      e: Expr[Post]
  ): Expr[Post] = {
    implicit val o = e.o
    e match {
      case s @ Starall(bindings, triggers, body) =>
        Starall(bindings, triggers, removeKernelClassInstancePermissions(body))(
          s.blame
        )
      case ModelAbstractState(model, state) =>
        ModelAbstractState(
          removeKernelClassInstancePermissions(model),
          removeKernelClassInstancePermissions(state),
        )
      case ModelState(model, perm, state) =>
        ModelState(
          removeKernelClassInstancePermissions(model),
          removeKernelClassInstancePermissions(perm),
          removeKernelClassInstancePermissions(state),
        )
      case s @ Scale(expr, res) =>
        Scale(
          removeKernelClassInstancePermissions(expr),
          removeKernelClassInstancePermissions(res),
        )(s.blame)
      case Star(left, right) =>
        Star(
          removeKernelClassInstancePermissions(left),
          removeKernelClassInstancePermissions(right),
        )
      case Wand(left, right) =>
        Wand(
          removeKernelClassInstancePermissions(left),
          removeKernelClassInstancePermissions(right),
        )

      case ActionPerm(Deref(obj, _), _) if obj.equals(this.currentThis.get) =>
        tt
      case ModelPerm(Deref(obj, _), _) if obj.equals(this.currentThis.get) => tt
      case Perm(FieldLocation(obj, _), _) if obj.equals(this.currentThis.get) =>
        tt
      case PointsTo(FieldLocation(obj, _), _, _)
          if obj.equals(this.currentThis.get) =>
        tt
      case Value(FieldLocation(obj, _)) if obj.equals(this.currentThis.get) =>
        tt
      case Perm(AmbiguousLocation(ArraySubscript(Deref(obj, _), _)), _)
          if obj.equals(this.currentThis.get) =>
        tt
      case PointsTo(AmbiguousLocation(ArraySubscript(Deref(obj, _), _)), _, _)
          if obj.equals(this.currentThis.get) =>
        tt
      case Value(AmbiguousLocation(ArraySubscript(Deref(obj, _), _)))
          if obj.equals(this.currentThis.get) =>
        tt
      case Implies(left, right) =>
        Implies(
          removeKernelClassInstancePermissions(left),
          removeKernelClassInstancePermissions(right),
        )

      case e => e
    }
  }

  private def removeLocalAccessorConditions(
      conditions: Expr[Post],
      localAccessorDecls: Seq[Variable[Post]],
  ): Expr[Post] =
    foldStar(unfoldStar(conditions).filterNot(expr =>
      expr.exists({
        case l: Local[Post] if localAccessorDecls.contains(l.ref.decl) => true
      })
    ))(conditions.o)

  private def syclKernelTermination(
      variable: Local[Post],
      accessors: Seq[SYCLAccessor[Post]],
  )(implicit o: Origin): Statement[Post] = {
    currentlyRunningKernels.remove(variable)
    Block(Join(variable)(SYCLKernelJoinBlame()) +: accessors.collect({
      case SYCLAccessor(buffer, SYCLReadWriteAccess(), instanceField, _) =>
        assignLocal(
          buffer.generatedVar.get,
          Deref[Post](variable, instanceField.ref)(new SYCLAccessorDerefBlame(
            instanceField
          )),
        )
    }))
  }

  private def findStatements[S](
      stat: Statement[Pre],
      pred: Statement[Pre] => Option[S],
  ): Seq[S] =
    stat match {
      case Scope(_, body) => findStatements(body, pred)
      case CPPLifetimeScope(body) => findStatements(body, pred)
      case Block(statements) => statements.flatMap(s => findStatements(s, pred))
      case s => pred(s).toSeq
    }

  def assignliteralArray(
      array: Variable[Post],
      exprs: Seq[Expr[Pre]],
      origin: Origin,
  ): Seq[Statement[Post]] = {
    implicit val o: Origin = origin
    (exprs.zipWithIndex.map { case (value, index) =>
      Assign[Post](
        AmbiguousSubscript(array.get, c_const(index))(PanicBlame(
          "The explicit initialization of an array in CPP should never generate an assignment that exceeds the bounds of the array"
        )),
        rw.dispatch(value),
      )(PanicBlame("Assignment for an explicit array initializer cannot fail."))
    })
  }

  def rewriteArrayDeclaration(
      decl: CPPLocalDeclaration[Pre]
  ): Statement[Post] = {
    // LangTypesToCol makes it so that each declaration only has one init
    val init = decl.decl.inits.head
    val info = CPP.getDeclaratorInfo(init.decl)
    implicit val o: Origin = init.o

    decl.decl.specs match {
      case Seq(CPPSpecificationType(cta @ CPPTArray(sizeOption, oldT))) =>
        val t = rw.dispatch(oldT)
        val v = new Variable[Post](TPointer(t, None))(o.sourceName(info.name))
        cppNameSuccessor(RefCPPLocalDeclaration(decl, 0)) = v

        (sizeOption, init.init) match {
          case (None, None) => throw WrongCPPType(decl)
          case (Some(size), None) =>
            val newArr =
              NewNonNullPointer[Post](t, rw.dispatch(size), None)(cta.blame)
            Block(Seq(LocalDecl(v), assignLocal(v.get, newArr)))
          case (None, Some(CPPLiteralArray(exprs))) =>
            val newArr =
              NewNonNullPointer[Post](t, c_const[Post](exprs.size), None)(
                cta.blame
              )
            Block(
              Seq(LocalDecl(v), assignLocal(v.get, newArr)) ++
                assignliteralArray(v, exprs, o)
            )
          case (Some(size), Some(CPPLiteralArray(exprs))) =>
            val realSize = isConstantInt(size).filter(_ >= 0)
              .getOrElse(throw WrongCPPType(decl))
            if (realSize < exprs.size)
              logger.warn(s"Excess elements in array initializer: '${decl}'")
            val newArr =
              NewNonNullPointer[Post](t, c_const[Post](realSize), None)(
                cta.blame
              )
            Block(
              Seq(LocalDecl(v), assignLocal(v.get, newArr)) ++
                assignliteralArray(v, exprs.take(realSize.intValue), o)
            )
          case _ => throw WrongCPPType(decl)
        }
      case _ => throw WrongCPPType(decl)
    }
  }

  def result(ref: RefCPPFunctionDefinition[Pre])(
      implicit o: Origin
  ): Expr[Post] = Result[Post](cppFunctionSuccessor.ref(ref.decl))

  def result(
      ref: RefCPPGlobalDeclaration[Pre]
  )(implicit o: Origin): Expr[Post] = {
    val maybeDefinition = ref.decls.decl.inits(ref.initIdx).ref
    maybeDefinition match {
      case Some(defn) => Result[Post](cppFunctionSuccessor.ref(defn.decl))
      case None =>
        Result[Post](cppFunctionDeclSuccessor.ref((ref.decls, ref.initIdx)))
    }
  }

  private def stripCasts(e: Expr[Pre]): Expr[Pre] =
    e match {
      // The address of an array in constant memory, see cudaMemcpyToSymbol
      case AddrOf(l: CPPLocal[Pre])
          if isConstantMemory(l) && cudaConstants(l.ref.get).isArray =>
        l
      case CPPCast(inner, _) => stripCasts(inner)
      case other => other
    }

  /** The number of elements of type `element` in `bytes`, which should have the
    * form `n * sizeof(element)`.
    */
  private def elementCountOpt(
      bytes: Expr[Pre],
      element: Type[Pre],
  ): Option[Expr[Post]] = {
    val exact: Option[Expr[Post]] =
      bytes match {
        case SizeOf(t) if sameType(t, element) =>
          Some(c_const[Post](1)(bytes.o))
        case AmbiguousMult(l, SizeOf(t)) if sameType(t, element) =>
          Some(rw.dispatch(l))
        case AmbiguousMult(SizeOf(t), r) if sameType(t, element) =>
          Some(rw.dispatch(r))
        // const int BYTES = 10 * sizeof(int); with an initializer that does
        // not use variables, so it still has the same value
        case local: CPPLocal[Pre] =>
          local.ref match {
            case Some(RefCPPLocalDeclaration(decls, idx))
                if decls.decl.specs.exists(_.isInstanceOf[CPPConst[Pre]]) =>
              decls.decl.inits(idx).init match {
                case Some(init) if !init.exists { case _: CPPLocal[Pre] =>
                      true
                    } =>
                  elementCountOpt(init, element)
                case _ => None
              }
            case _ => None
          }
        case _ => None
      }
    // Any other number of bytes, e.g. in a variable: as many elements as fit
    // (rounded down), so the program never gets more memory than it asked for
    exact.orElse(
      if (baseType(element).bits.isInstanceOf[TypeSize.Exact])
        // The C division, as bytes / sizeof(T) in the program
        Some(
          AmbiguousTruncDiv[Post](
            rw.dispatch(bytes),
            rw.c.sizeOf(baseType(element), bytes.o),
          )(PanicBlame("The size of a type is positive."))(bytes.o)
        )
      else
        None
    )
  }

  /** The bytes of an element of shared memory, or 0 when that is unknown. */
  private def sharedElementBytes(t: Type[Pre]): Int =
    withoutUnique(baseType(t)).bits match {
      case TypeSize.Exact(b) => (b / 8).toInt
      case _ => 0
    }

  // The type that C++ specifiers stand for (with its size)
  private def baseType(t: Type[Pre]): Type[Pre] =
    CPP.unwrappedType(t) match {
      case CPPPrimitiveType(specs) => CPP.getBaseTypeFromSpecs(specs)
      case other => other
    }

  private def elementCount(
      bytes: Expr[Pre],
      element: Type[Pre],
      orElse: => Nothing,
  ): Expr[Post] = elementCountOpt(bytes, element).getOrElse(orElse)

  /** As elementCount, for a copy or a memset. These must not end within an
    * element, since we do not know what that is then. In that case the count is
    * -1, which their contracts forbid.
    */
  private def copiedElements(
      bytes: Expr[Pre],
      element: Type[Pre],
      orElse: => Nothing,
  ): Expr[Post] = {
    implicit val o: Origin = bytes.o
    elementCount(bytes, element, orElse) match {
      case count @ AmbiguousTruncDiv(b, size) =>
        Select[Post](
          AmbiguousTruncMod[Post](b, size)(PanicBlame(
            "The size of a type is positive."
          )) === const[Post](0),
          count,
          c_const[Post](-1),
        )
      case count => count
    }
  }

  /** The size in bytes of the elements a pointer points to, if known. */
  private def pointerElementBytes(e: Expr[Pre]): Option[BigInt] =
    CPP.unwrappedType(e.t).asPointer.map(_.element).flatMap(elem =>
      withoutUnique(elem).bits match {
        case TypeSize.Exact(b) => Some(b / 8)
        case _ => None
      }
    )

  private def pointerElement(e: Expr[Pre], orElse: => Nothing): Type[Pre] =
    CPP.unwrappedType(e.t) match {
      case TPointer(element, _) => element
      // A local array, which is passed as a pointer to its first element
      case CPPTArray(_, element) => element
      case _ => orElse
    }

  /** `cudaMalloc(&p, n * sizeof(T))` allocates n elements of T in p, when it
    * succeeds (see cudaMayFail). Decision: host and device memory are one heap.
    * With `cudaMallocAsync(&p, n * sizeof(T), stream)`, the memory exists after
    * the earlier work of the stream. So the stream gets the permissions: as if
    * it does work that needs all of the memory, and that writes nothing.
    */
  private def cudaMalloc(
      inv: CPPInvocation[Pre],
      ptr: Expr[Pre],
      bytes: Expr[Pre],
      stream: Option[Expr[Post]] = None,
  ): Expr[Post] = {
    implicit val o: Origin = inv.o
    val target =
      stripCasts(ptr) match {
        case AddrOf(target) => target
        case _ => throw CudaUnsupportedRuntimeCall(inv)
      }
    val element = pointerElement(target, throw CudaUnsupportedRuntimeCall(inv))
    val n = elementCount(bytes, element, throw CudaUnsupportedRuntimeCall(inv))
    val allocate = Block[Post](
      Seq(
        Assign(
          rw.dispatch(target),
          NewNonNullPointer[Post](rw.dispatch(element), n, None)(
            CPPMallocFailed(inv)
          ),
        )(AssignLocalOk)
      ) ++ stream.map(s =>
        cudaOnStream(
          inv,
          Some(s),
          ProcedureInvocation[Post](
            streamMemory(pointerParameter(element), frees = false).ref,
            Seq(rw.dispatch(target)),
            Nil,
            Nil,
            Nil,
            Nil,
          )(inv.blame),
          inv.blame,
        )
      )
    )
    // With `given {reserved = true}`, the allocation takes its bytes from
    // cuda_device_memory and does not fail
    if (inv.givenArgs.nonEmpty)
      With(
        Block(Seq(
          Eval(cudaGhostCall(
            inv,
            "__vercors_cuda_reserve",
            Seq(rw.dispatch(bytes)),
            inv.blame,
          )),
          allocate,
        )),
        c_const[Post](0),
      )
    else
      cudaMayFail(inv, "__vercors_cuda_alloc_status", allocate)
  }

  private val streamMemories
      : mutable.Map[(Type[Post], Boolean), Procedure[Post]] = mutable.Map()

  /** Work that needs the whole block of memory that its argument points to. If
    * it frees the memory, the permissions are gone after it.
    */
  private def streamMemory(ptrT: Type[Post], frees: Boolean)(
      implicit o: Origin
  ): Procedure[Post] =
    streamMemories.getOrElseUpdate(
      (ptrT, frees), {
        val p = new Variable[Post](ptrT)(o.where(name = "p"))
        val i = new Variable[Post](cudaInt())(o.where(name = "i"))
        val panic = PanicBlame("The contract of the allocation is framed.")
        val at = PointerSubscript[Post](p.get, i.get)(panic)
        val offset: Expr[Post] =
          PointerBlockOffset[Post](p.get)(panic) === const[Post](0)
        val context =
          (p.get !== Null[Post]()) ==>
            (offset &* Starall[Post](
              Seq(i),
              Seq(Seq(at)),
              (const[Post](0) <= i.get &&
                i.get < PointerBlockLength[Post](p.get)(panic)) ==>
                Perm[Post](AmbiguousLocation(at), WritePerm()),
            )(panic))
        rw.globalDeclarations.declare(
          procedure[Post](
            blame = PanicBlame("The allocation has no body."),
            contractBlame = UnsafeDontCare.Satisfiability("generated contract"),
            args = Seq(p),
            requires = UnitAccountedPredicate(context),
            ensures = UnitAccountedPredicate(
              if (frees)
                tt[Post]
              else
                context
            ),
          )(o.where(name =
            if (frees)
              "__vercors_cuda_free_async"
            else
              "__vercors_cuda_malloc_async"
          ))
        )
      },
    )

  /** `cudaFreeAsync(p, stream)` frees p after the earlier work of the stream.
    * Decision: also when it fails, the memory cannot be used any more.
    */
  private def cudaFreeAsync(
      inv: CPPInvocation[Pre],
      ptr: Expr[Pre],
      stream: Expr[Pre],
  ): Expr[Post] = {
    implicit val o: Origin = inv.o
    val p = stripCasts(ptr)
    val element = pointerElement(p, throw CudaUnsupportedRuntimeCall(inv))
    With(
      cudaOnStream(
        inv,
        Some(cudaStream(Some(stream))),
        ProcedureInvocation[Post](
          streamMemory(pointerParameter(element), frees = true).ref,
          Seq(rw.dispatch(p)),
          Nil,
          Nil,
          Nil,
          Nil,
        )(inv.blame),
        inv.blame,
      ),
      cudaStatus(),
    )
  }

  private def cudaGhostCall(
      inv: Node[Pre],
      helperName: String,
      args: Seq[Expr[Post]],
      blame: Blame[InvocationFailure],
  )(implicit o: Origin): Expr[Post] = {
    val helper = cudaStatusHelpers
      .getOrElse(helperName, throw CudaRuntimeHelperMissing(inv, helperName))
    ProcedureInvocation[Post](
      cppFunctionDeclSuccessor.ref(helper),
      args,
      Nil,
      Nil,
      Nil,
      Nil,
    )(blame)
  }

  /** A call of the runtime that may fail. Decision: the status is unknown
    * (`__vercors_cuda_<what>_status` from cuda_runtime.h, which is cudaSuccess
    * under the matching `cuda_assume_...()`), and the effect only happens when
    * the status is cudaSuccess. So a program must check the status before it
    * relies on the effect, or state the assumption in its contract.
    */
  private def cudaMayFail(
      inv: CPPInvocation[Pre],
      helperName: String,
      effect: Statement[Post],
  )(implicit o: Origin): Expr[Post] =
    cudaMayFailHalfway(inv, helperName, _ => effect, halfway = false)

  /** As cudaMayFail, for a copy or a memset. When it fails, it may have changed
    * a part of the memory. So the effect gets whether the work succeeds. It
    * also happens when the work fails, unless it did not start: which of these
    * happened is unknown. Work does not start after an earlier error.
    */
  private def cudaMayFailHalfway(
      inv: CPPInvocation[Pre],
      helperName: String,
      effect: Expr[Post] => Statement[Post],
      async: Boolean = false,
      halfway: Boolean = true,
  )(implicit o: Origin): Expr[Post] = {
    val helper = cudaStatusHelpers
      .getOrElse(helperName, throw CudaUnsupportedRuntimeCall(inv))
    val status = new Variable[Post](cudaInt())(o.where(name = "status"))
    val call =
      ProcedureInvocation[Post](
        cppFunctionDeclSuccessor.ref(helper),
        Nil,
        Nil,
        Nil,
        Nil,
        Nil,
      )(PanicBlame("The status of a runtime call has no precondition."))
    val value = cudaStatusAfterError(call)
    val succeeds: Expr[Post] = status.get === const[Post](0)
    // Asynchronous work may also fail after the call returned cudaSuccess; the
    // error is then only seen when synchronising
    val result = new Variable[Post](cudaInt())(o.where(name = "result"))
    val setResult =
      if (async)
        Seq(
          LocalDecl(result),
          assignLocal(result.get, cudaHelperCall(inv, helperName)),
          Branch(Seq((succeeds, assignLocal(result.get, status.get))))(
            LangCPPToCol.cudaRuntimeBranch(o)
          ),
        )
      else
        Nil
    val noEarlierError: Expr[Post] = cudaPendingErrorVar.topOption
      .map(_.get === const[Post](0)).getOrElse(tt[Post])
    // Asynchronous work starts when the call returns cudaSuccess
    val started = new Variable[Post](cudaInt())(o.where(name = "started"))
    val setStarted =
      if (halfway && !async)
        Seq(
          LocalDecl(started),
          assignLocal(started.get, cudaHelperCall(inv, helperName)),
        )
      else
        Nil
    val happens: Expr[Post] =
      if (!halfway)
        succeeds
      else {
        val starts =
          if (async)
            result
          else
            started
        succeeds || ((starts.get === const[Post](0)) && noEarlierError)
      }
    val setPending =
      if (async)
        cudaPendingErrorVar.topOption.toSeq.map { pending =>
          Branch[Post](Seq((
            (status.get !== const[Post](0)) && (result.get === const[Post](0)),
            assignLocal(pending.get, status.get),
          )))(LangCPPToCol.cudaRuntimeBranch(o))
        }
      else
        Nil
    With(
      Block(
        Seq(LocalDecl(status), assignLocal(status.get, value)) ++ setResult ++
          setStarted ++ Seq(Branch(Seq((happens, effect(succeeds))))(
            LangCPPToCol.cudaRuntimeBranch(o)
          )) ++ cudaErrorVar.topOption.toSeq.map { err =>
            // A failed call is also the last error (for cudaGetLastError)
            Branch[Post](Seq(
              (status.get !== const[Post](0), assignLocal(err.get, status.get))
            ))(LangCPPToCol.cudaRuntimeBranch(o))
          } ++ setPending
      ),
      if (async)
        result.get
      else
        status.get,
    )
  }

  /** The status of a call that returns the error of earlier work, if any. */
  private def cudaStatusAfterError(
      call: Expr[Post]
  )(implicit o: Origin): Expr[Post] =
    cudaPendingErrorVar.topOption match {
      case Some(err) => Select[Post](err.get !== const[Post](0), err.get, call)
      case None => call
    }

  private def cudaHelperCall(inv: Node[Pre], helperName: String)(
      implicit o: Origin
  ): Expr[Post] = {
    val helper = cudaStatusHelpers
      .getOrElse(helperName, throw CudaRuntimeHelperMissing(inv, helperName))
    ProcedureInvocation[Post](
      cppFunctionDeclSuccessor.ref(helper),
      Nil,
      Nil,
      Nil,
      Nil,
      Nil,
    )(PanicBlame("The status of a runtime call has no precondition."))
  }

  private val cudaErrorCalls = Set(
    "cudaMalloc",
    "cudaMallocAsync",
    "cudaMallocHost",
    "cudaMallocManaged",
    "cudaHostAlloc",
    "cudaGetLastError",
    "cudaPeekAtLastError",
    "cudaDeviceSynchronize",
    "cudaMemcpy",
    "cudaMemset",
    "cudaMemcpyAsync",
    "cudaMemsetAsync",
    "cudaStreamSynchronize",
    "cudaStreamQuery",
    "cudaStreamWaitEvent",
    "cudaEventRecord",
    "cudaEventSynchronize",
    "cudaEventQuery",
    "cudaEventElapsedTime",
  )

  /** The user cannot mention the error of an asynchronous copy that failed
    * later. When it is assumed that this does not happen, all loops keep that
    * there is no such error.
    */
  def loopInvariant(inv: LoopInvariant[Pre]): LoopContract[Post] =
    cudaPendingErrorVar.topOption match {
      case None => rw.rewriteDefault(inv)
      case Some(pending) =>
        implicit val o: Origin = inv.o
        def assumed(name: String): Expr[Post] =
          FunctionInvocation[Post](
            rw.succ(
              cudaFunctions
                .getOrElse(name, throw CudaRuntimeHelperMissing(inv, name))
            ),
            Nil,
            Nil,
            Nil,
            Nil,
          )(PanicBlame("It has no precondition."))
        inv.rewrite(invariant =
          ((assumed("cuda_assume_copies_succeed") &&
            assumed("cuda_assume_launch_succeeds")) ==>
            (pending.get === const[Post](0))) &* rw.dispatch(inv.invariant)
        )
    }

  /** A function that is only declared, with a contract about the runtime of
    * CUDA. It may do anything that its contract allows. (Other functions that
    * are only declared are mostly those of the C library.)
    */
  private def isFromOtherFile(inv: CPPInvocation[Pre]): Boolean =
    inv.ref.exists {
      case RefCPPGlobalDeclaration(decls, idx) =>
        val name = CPP.nameFromDeclarator(decls.decl.inits(idx).decl)
        decls.decl.inits(idx).ref.isEmpty && !name.startsWith("cuda") &&
        !name.startsWith("__vercors_") && decls.decl.contract.exists {
          case CPPInvocation(CPPLocal(n, _), _, _, _) => n.startsWith("cuda")
        }
      case _ => false
    }

  /** Whether a call of func may change the last error: it launches a kernel or
    * resets the error, itself or through a function it calls.
    */
  private def changesCudaError(func: CPPFunctionDefinition[Pre]): Boolean =
    changesCudaErrorMemo.get(func) match {
      case Some(b) => b
      case None =>
        // Recursion: assume no change while it is computed
        changesCudaErrorMemo(func) = false
        val b = func.body.exists {
          case _: CPPCudaKernelLaunch[Pre] => true
          case CPPInvocation(CPPLocal(name, _), _, _, _)
              if cudaErrorCalls.contains(name) ||
                cudaOtherErrorCalls.contains(name) =>
            true
          case inv: CPPInvocation[Pre] =>
            definitionOf(inv.ref)
              .exists(f => f != func && changesCudaError(f)) ||
            isFromOtherFile(inv)
          case _ => false
        }
        changesCudaErrorMemo(func) = b
        b
    }

  /** The body of a host function with the errors of the runtime (see
    * cudaErrorVar and cudaPendingErrorVar), when it uses them. They are 0 at
    * the start of main, and unknown at the start of other functions (an error
    * of the caller).
    */
  private def withCudaError(func: CPPFunctionDefinition[Pre], isMain: Boolean)(
      body: => Statement[Post]
  ): Statement[Post] = {
    val uses = func.body.exists {
      case _: CPPCudaKernelLaunch[Pre] => true
      case CPPInvocation(CPPLocal(name, _), _, _, _)
          if cudaErrorCalls.contains(name) =>
        true
      case inv: CPPInvocation[Pre] =>
        definitionOf(inv.ref).exists(changesCudaError) || isFromOtherFile(inv)
      case _ => false
    }
    implicit val o: Origin = func.o
    if (!uses || cudaStatusHelpers.get("__vercors_cuda_launch_status").isEmpty)
      return body
    val err = new Variable[Post](cudaInt())(o.where(name = "cuda_error"))
    val pending =
      Option.when(cudaUsesStreams)(new Variable[Post](cudaInt())(
        o.where(name = "cuda_pending_error")
      ))
    val vars = err +: pending.toSeq
    val init = vars.map { e =>
      assignLocal(
        e.get,
        if (isMain)
          c_const[Post](0)
        else
          cudaHelperCall(func, "__vercors_cuda_launch_status"),
      )
    }
    val waits =
      if (cudaUsesStreams)
        func.body.collect {
          case inv @ CPPInvocation(
                CPPLocal("cudaStreamWaitEvent", _),
                _,
                _,
                _,
              ) =>
            (
              inv: Node[Pre],
              new Variable[Post](cudaInt())(o.where(name = "wait_stream")),
              new Variable[Post](cudaInt())(o.where(name = "wait_record")),
            )
        }
      else
        Nil
    val initWaits = waits.flatMap { case (_, s, r) =>
      Seq(assignLocal(s.get, noStream), assignLocal(r.get, noStream))
    }
    val rewritten =
      cudaWaitVars.having(waits) {
        cudaErrorVar.having(err) {
          pending match {
            case Some(p) => cudaPendingErrorVar.having(p) { body }
            case None => body
          }
        }
      }
    Scope(
      vars ++ waits.flatMap(w => Seq(w._2, w._3)),
      Block((init ++ initWaits) :+ rewritten),
    )
  }

  /** `cudaMemcpy(dst, src, n * sizeof(T), kind)` copies n elements of T,
    * through the helper `__vercors_cuda_memcpy` for T from cuda_runtime.h.
    */
  private def isClass(t: Type[Pre]): Boolean =
    CPP.unwrappedType(t).isInstanceOf[CPPTClass[Pre]]

  /** The parts of a value of type t: the value itself, or for a struct those of
    * all its fields. A struct is copied by copying these.
    */
  private def numbers(t: Type[Pre], orElse: => Nothing)(
      implicit o: Origin
  ): Seq[Expr[Post] => Expr[Post]] =
    CPP.unwrappedType(t) match {
      case CPPTClass(Ref(decl)) =>
        CPP.classDefinition(decl).getOrElse(orElse).members.flatMap { field =>
          val fieldT = CPP
            .typeOrReturnTypeFromDeclarator(field.specs, field.declarator)
          numbers(fieldT, orElse).map(part =>
            (obj: Expr[Post]) =>
              part(Deref[Post](obj, cppClassFieldSuccessor.ref(field))(
                PanicBlame("The copy has permission for all fields.")
              ))
          )
        }
      case _: CPPTArray[Pre] => orElse
      case _ => Seq(e => e)
    }

  /** The value 0 for each of the numbers of a type */
  private def zeros(t: Type[Pre])(implicit o: Origin): Seq[Expr[Post]] =
    CPP.unwrappedType(withoutUnique(t)) match {
      case CPPTClass(Ref(decl)) =>
        CPP.classDefinition(decl).toSeq.flatMap(_.members).flatMap(field =>
          zeros(
            CPP.typeOrReturnTypeFromDeclarator(field.specs, field.declarator)
          )
        )
      case TChar() => Seq(CharValue(0))
      case _ => Seq(const(0))
    }

  private def cudaMemcpy(
      inv: CPPInvocation[Pre],
      dst: Expr[Pre],
      src: Expr[Pre],
      bytes: Expr[Pre],
      kind: Expr[Pre],
      stream: Option[Expr[Post]],
      onHost: Boolean = false,
  ): Expr[Post] = {
    implicit val o: Origin = inv.o
    val dstP = stripCasts(dst)
    val srcP = stripCasts(src)
    val element = pointerElement(dstP, throw CudaUnsupportedRuntimeCall(inv))
    val srcElement = pointerElement(srcP, throw CudaUnsupportedRuntimeCall(inv))
    val n = copiedElements(
      bytes,
      element,
      throw CudaUnsupportedRuntimeCall(inv),
    )
    if (!sameType(element, srcElement))
      throw CudaUnsupportedRuntimeCall(inv)
    def copy(succeeds: Expr[Post]): Expr[Post] =
      if (isUnique(element) || isUnique(srcElement) || isClass(element))
        ProcedureInvocation[Post](
          uniqueMemcpy(
            pointerParameter(element),
            pointerParameter(srcElement),
            numbers(element, throw CudaUnsupportedRuntimeCall(inv)),
          ).ref,
          Seq(
            rw.dispatch(dstP),
            rw.dispatch(srcP),
            n,
            rw.dispatch(kind),
            succeeds,
          ),
          Nil,
          Nil,
          Nil,
          Nil,
        )(inv.blame)
      else {
        val helper = cudaMemcpyHelpers.getOrElse(
          withoutUnique(element),
          throw CudaUnsupportedRuntimeCall(inv),
        )
        ProcedureInvocation[Post](
          cppFunctionDeclSuccessor.ref(helper),
          Seq(
            rw.dispatch(dstP),
            rw.dispatch(srcP),
            n,
            rw.dispatch(kind),
            succeeds,
          ),
          Nil,
          Nil,
          Nil,
          Nil,
        )(inv.blame)
      }
    // memcpy does not fail, and has nothing to do with the GPU
    if (onHost)
      return With(Eval(copy(tt[Post])), cudaStatus())
    def effect(succeeds: Expr[Post]): Statement[Post] =
      stream match {
        case None if mayReturnEarly(kind) =>
          // Work of the default stream. When cudaMemcpy returns, the source has
          // been read, but the device may still be writing the destination. That
          // work of the default stream before the copy is done, as is reading
          // the source: when the source is memory of the host, it comes back.
          val s = c_const[Post](0)
          Block(
            Seq(cudaOnStream(inv, Some(s), copy(succeeds), inv.blame)) ++
              // Not when the source and the destination may be in one block
              Option.when(isKind(kind, 1) && !cudaManagedMemory)(
                StreamSynchronize[Post](
                  // An empty copy does not wait for anything
                  Select[Post](n > c_const[Post](0), s, noStream),
                  giveBack = true,
                  Seq(rw.dispatch(srcP)),
                  more = false,
                )
              )
          )
        case None if cudaUsesStreams =>
          // The copy is work of the default stream, that the host waits for. It
          // does not wait when there is nothing to copy, nor for a copy within
          // the device (measured on a GPU; the documentation says so for the
          // latter). Then only memory of the device comes back: all streams
          // are blocking here, so all later work waits.
          val waits = Seq(0, 1, 2).exists(isKind(kind, _))
          Block(
            (if (waits)
               cudaSynchronizeIf(n > c_const[Post](0), inv)
             else
               // With another kind, these may be memory of the host
               earlyFromDefaultStream(
                 inv,
                 if (isKind(kind, 3))
                   Seq(dstP, srcP)
                 else
                   Nil,
               )) +:
              (if (isKind(kind, 2))
                 waitForBlockingStreams(inv, srcP, n)
               else
                 Nil) :+ Eval(copy(succeeds))
          )
        case _ => cudaOnStream(inv, stream, copy(succeeds), inv.blame)
      }
    cudaMayFailHalfway(
      inv,
      "__vercors_cuda_copy_status",
      effect,
      async = stream.isDefined,
    )
  }

  private def isKind(kind: Expr[Pre], value: Int): Boolean =
    stripCasts(kind) match {
      case CIntegerValue(v, _) => v == value
      case _ => false
    }

  /** Whether cudaMemcpy of this kind may return before the copy is done, in a
    * way that matters. A copy to the host is done when cudaMemcpy returns. For
    * a copy to the device, that is only promised for the source. The host does
    * not access the destination (unless there is managed memory), and work that
    * is given to a stream later waits for the default stream, unless the stream
    * is a non-blocking one. So only programs with managed memory or such
    * streams can see that the copy is not done.
    */
  private def mayReturnEarly(kind: Expr[Pre]): Boolean =
    cudaUsesStreams && (cudaNonBlockingStreams || cudaManagedMemory) &&
      !isKind(kind, 0) && !isKind(kind, 2)

  /** The stream of a call; without a stream, the default stream. */
  private def cudaStream(stream: Option[Expr[Pre]])(
      implicit o: Origin
  ): Expr[Post] = stream.map(rw.dispatch(_)).getOrElse(c_const[Post](0))

  /** Checks that a stream exists. The default stream always does. */
  private def cudaUseStream(
      inv: Node[Pre],
      stream: Expr[Post],
      blame: Blame[InvocationFailure],
  )(implicit o: Origin): Option[Statement[Post]] =
    stream match {
      case CIntegerValue(v, _) if v == 0 => None
      case _ =>
        Some(Eval(
          cudaGhostCall(inv, "__vercors_cuda_stream_use", Seq(stream), blame)
        ))
    }

  /** A call that returns cudaSuccess when work is done, and otherwise an
    * unknown other status, or the error of earlier work.
    */
  private def cudaQuery(
      checks: Seq[Statement[Post]],
      call: Expr[Post],
      done: Statement[Post],
  )(implicit o: Origin): Expr[Post] = {
    val status = new Variable[Post](cudaInt())(o.where(name = "status"))
    With(
      Block(
        checks ++ Seq(
          LocalDecl(status),
          assignLocal(status.get, cudaStatusAfterError(call)),
          Branch[Post](Seq((status.get === const[Post](0), done)))(
            LangCPPToCol.cudaRuntimeBranch(o)
          ),
        )
      ),
      status.get,
    )
  }

  /** Checks that an event exists. */
  private def cudaUseEvent(inv: CPPInvocation[Pre], event: Expr[Post])(
      implicit o: Origin
  ): Statement[Post] =
    Eval(cudaGhostCall(inv, "__vercors_cuda_event_use", Seq(event), inv.blame))

  /** An event holds permissions as a stream does: those that the stream held
    * when it was recorded. Its view is that of a stream with a negative number:
    * at most -2, as events are positive. (Streams are not negative.)
    */
  private def eventView(inv: Node[Pre], event: Expr[Post])(
      implicit o: Origin
  ): Expr[Post] =
    AmbiguousSubscript[Post](
      cudaFunction("cuda_event_record", inv, event),
      const[Post](0),
    )(PanicBlame("The permission is checked before."))

  // No stream and no event. The view of -1 is never given any permission.
  private def noStream(implicit o: Origin): Expr[Post] = c_const[Post](-1)
  private def noEvent(implicit o: Origin): Expr[Post] = c_const[Post](0)

  /** The stream that recorded an event last. */
  private def eventStream(inv: Node[Pre], event: Expr[Post])(
      implicit o: Origin
  ): Expr[Post] = cudaFunction("cuda_record_stream", inv, eventView(inv, event))

  /** The view of the last record of an event if it is on stream, or no view. */
  private def recordedBy(inv: Node[Pre], event: Expr[Post], stream: Expr[Post])(
      implicit o: Origin
  ): Expr[Post] =
    Select[Post](
      (CurPerm[Post](AmbiguousLocation(eventView(inv, event))) >
        NoPerm[Post]()) && (eventStream(inv, event) === stream),
      eventView(inv, event),
      noStream,
    )

  /** The calls of cudaStreamWaitEvent in the current host function, each with
    * two ghost locals: the stream that waits, and the record that it waits for,
    * for the last time that the call was executed. (-1 before that.)
    */
  private val cudaWaitVars
      : ScopedStack[Seq[(Node[Pre], Variable[Post], Variable[Post])]] =
    ScopedStack()

  /** Whether a is before b in the code. */
  private def isBefore(a: Node[Pre], b: Node[Pre]): Boolean = {
    def search(n: Node[Pre]): Option[Boolean] =
      if (n eq a)
        Some(true)
      else if (n eq b)
        Some(false)
      else {
        n.subnodes.foreach(sub => search(sub).foreach(r => return Some(r)))
        None
      }
    search(currentHostFunction.top.body).getOrElse(false)
  }

  /** The stream of a call that gives work to a stream, or that synchronises. */
  private def streamOf(inv: Node[Pre]): StreamKey =
    inv match {
      case launch: CPPCudaKernelLaunch[Pre] => streamKey(launch.stream)
      case CPPInvocation(CPPLocal("cudaMemcpyAsync", _), args, _, _) =>
        streamKey(args.lift(4))
      case CPPInvocation(CPPLocal("cudaMemsetAsync", _), args, _, _) =>
        streamKey(args.lift(3))
      case CPPInvocation(CPPLocal("cudaMallocAsync", _), args, _, _) =>
        streamKey(args.lift(2))
      case CPPInvocation(CPPLocal("cudaFreeAsync", _), args, _, _) =>
        streamKey(args.lift(1))
      case CPPInvocation(
            CPPLocal("cudaStreamSynchronize" | "cudaStreamQuery", _),
            Seq(s),
            _,
            _,
          ) =>
        streamKey(Some(s))
      case _ => AnyStream
    }

  /** Whether event may be recorded on a stream. */
  private def mayRecord(stream: StreamKey, event: Expr[Pre]): Boolean =
    !isLocalEvent(event) || currentHostFunction.top.body.exists {
      case CPPInvocation(CPPLocal("cudaEventRecord", _), e +: s, _, _) =>
        (!isLocalEvent(e) || sameLocal(e, event)) && streamKey(s.headOption)
          .mayBe(stream)
      case _ => false
    }

  /** The views of records that are done before new work of a stream: those that
    * the stream recorded, and those that it waits for.
    */
  private def cudaRecordedViews(inv: Node[Pre], stream: Expr[Post])(
      implicit o: Origin
  ): Seq[Expr[Post]] = cudaRecordedViews(inv, stream, streamOf(inv))

  private def cudaRecordedViews(
      inv: Node[Pre],
      stream: Expr[Post],
      key: StreamKey,
  )(implicit o: Origin): Seq[Expr[Post]] =
    cudaVisibleEvents(inv, e => eventMayHold(inv, e) && mayRecord(key, e))
      .map(recordedBy(inv, _, stream)) ++
      cudaWaitVars.topOption.toSeq.flatten.collect {
        case (wait @ CPPInvocation(_, Seq(s, event, _*), _, _), waiting, record)
            if isBefore(wait, inv) && eventMayHold(wait, event) &&
              streamKey(Some(s)).mayBe(key) =>
          Select[Post](waiting.get === stream, record.get, noStream)
      }

  /** New work of the default stream waits for all earlier work of the blocking
    * streams: the views of those streams, of what they recorded and of what
    * they wait for. The work must not be empty, since that does not wait. This
    * is only used for memory of the device: a small copy may read memory of the
    * host before the earlier work is done.
    *
    * Decision: only when all streams are blocking, as it is not known for one
    * stream.
    */
  private def blockingStreamViews(
      inv: Node[Pre]
  )(implicit o: Origin): Seq[(StreamKey, Expr[Post])] =
    if (cudaNonBlockingStreams || cudaManagedMemory)
      Nil
    else
      cudaVisibleStreams(inv).collect {
        case (key, s) if key != DefaultStream && workMayBePending(inv, key) =>
          (s +: cudaRecordedViews(inv, s, key)).map((key, _))
      }.flatten

  /** Whether a local always points to memory of the device. */
  private def isDeviceLocal: CPPLocal[Pre] => Boolean = {
    val (isDevice, assignments) = deviceAnalysis(currentHostFunction.top)
    l =>
      isDevice(l) && assignments.forall { case (target, value) =>
        !l.ref.contains(target) || isDevice(value) || isNull(value)
      }
  }

  /** The host does not wait for the default stream, but gets back memory of the
    * device from it. That is only right when all streams are blocking: then all
    * later work waits for the default stream, and the host does not access this
    * memory itself. Memory of the host stays with the stream.
    */
  private def earlyFromDefaultStream(
      inv: Node[Pre],
      devicePointers: Seq[Expr[Pre]],
  )(implicit o: Origin): Statement[Post] = {
    val s = c_const[Post](0)
    val device = isDeviceLocal
    val others = devicePointers.filter {
      case l: CPPLocal[Pre] => !device(l)
      case _ => true
    }.map(rw.dispatch(_))
    Block((s +: cudaRecordedViews(inv, s, DefaultStream)).map(view =>
      StreamSynchronize[Post](
        view,
        giveBack = true,
        others ++ streamPointers(inv, DefaultStream, device)._1,
        more = false,
      )
    ))
  }

  /** Before work of a blocking stream, that waits for the default stream: the
    * host gets back memory of the device from the default stream, so that it
    * can give this to the work.
    */
  private def earlyForWork(
      inv: Node[Pre],
      stream: Option[Expr[Pre]],
      devicePointers: Seq[Expr[Pre]],
  )(implicit o: Origin): Seq[Statement[Post]] =
    if (
      !cudaUsesStreams || cudaNonBlockingStreams || cudaManagedMemory ||
      currentHostFunction.isEmpty || streamKey(stream) == DefaultStream ||
      !workMayBePending(inv, DefaultStream)
    )
      Nil
    else
      Seq(earlyFromDefaultStream(inv, devicePointers))

  private def withEarly(
      inv: Node[Pre],
      stream: Option[Expr[Pre]],
      work: Expr[Post],
  ): Expr[Post] = {
    implicit val o: Origin = inv.o
    val early = earlyForWork(inv, stream, Nil)
    if (early.isEmpty)
      work
    else
      With[Post](Block(early), work)
  }

  /** The host waits for a copy of n elements from source on the default stream.
    * So it also waits for the work of the blocking streams before that, and
    * gets back their memory of the device.
    */
  private def waitForBlockingStreams(
      inv: Node[Pre],
      source: Expr[Pre],
      n: Expr[Post],
  )(implicit o: Origin): Seq[Statement[Post]] = {
    val device = isDeviceLocal
    val known =
      source match {
        case l: CPPLocal[Pre] => device(l)
        case _ => false
      }
    blockingStreamViews(inv).map { case (key, view) =>
      StreamSynchronize[Post](
        Select[Post](n > c_const[Post](0), view, noStream),
        giveBack = true,
        Option.when(!known)(rw.dispatch(source)).toSeq ++
          streamPointers(inv, key, device)._1,
        more = false,
      )
    }
  }

  private def isNull(e: Expr[Pre]): Boolean =
    stripCasts(e) match {
      case Null() => true
      case CIntegerValue(v, _) => v == 0
      case _ => false
    }

  /** Whether a stream may have work at inv that the host did not wait for. */
  private def workMayBePending(inv: Node[Pre], key: StreamKey): Boolean = {
    def isWork(n: Node[Pre]): Boolean =
      n match {
        case CPPInvocation(CPPLocal("cudaMemcpy", _), _, _, _) => false
        // (Only the default stream can have this)
        case CPPInvocation(CPPLocal("cudaMemset", _), _, _, _) =>
          key == DefaultStream
        case _ => isStreamWork(n) && streamOf(n).mayBe(key)
      }
    def isWait(n: Node[Pre]): Boolean =
      n match {
        case CPPInvocation(CPPLocal("cudaDeviceSynchronize", _), _, _, _) =>
          true
        case CPPInvocation(CPPLocal("cudaStreamSynchronize", _), _, _, _) =>
          key != AnyStream && streamOf(n) == key
        case _ => false
      }
    mentionsStreams(currentHostFunction.top.contract) ||
    mayExecute(inv, after = false, alwaysWaits(isWait)) {
      case n if isWork(n) => true
    }
  }

  /** Whether n always executes a call that waits, and gives no work itself. */
  private def alwaysWaits(isWait: Node[Pre] => Boolean)(n: Node[Pre]): Boolean =
    n.exists { case n if isWait(n) => true } && !n.exists {
      case _: Branch[Pre] | _: Loop[Pre] | _: Switch[Pre] |
          _: Select[Pre] | _: And[Pre] | _: Or[Pre] | _: AmbiguousOr[Pre] =>
        true
      case n if isStreamWork(n) => true
    }

  // The functions of cuda_runtime.h that concern streams and events
  private def isRuntimeName(name: String): Boolean =
    name.startsWith("cudaStream") || name.startsWith("cudaEvent") ||
      name.startsWith("cudaMem") || name.startsWith("cuda_") ||
      name.startsWith("__vercors_cuda") || name == "cudaDeviceSynchronize"

  private def mentionsStreams(contract: ApplicableContract[Pre]): Boolean =
    mentionsStreams(contract, Set())

  // Also when a predicate hides the views
  private def mentionsStreams(
      node: Node[Pre],
      seen: Set[Predicate[Pre]],
  ): Boolean =
    node.exists {
      case _: StreamView[Pre] => true
      case CPPInvocation(applicable, _, _, _) if (applicable match {
            case CPPLocal("cuda_stream", _) => false
            case l: CPPLocal[Pre] =>
              l.ref.exists {
                case RefPredicate(p) if !seen.contains(p) =>
                  p.body.exists(mentionsStreams(_, seen + p))
                case _ => false
              }
            case _ => false
          }) =>
        true
      case CPPInvocation(
            CPPLocal("cuda_event" | "cuda_event_record", _),
            _,
            _,
            _,
          ) =>
        true
    }

  /** Whether a node that satisfies `is` may be executed before inv (or after
    * it): earlier (later) in the code of the function, or in a loop around inv.
    * Calls of functions that are specified with streams count too. Statements
    * before the last one that satisfies `clears`, in the same block, do not.
    */
  private def mayExecute(
      inv: Node[Pre],
      after: Boolean,
      clears: Node[Pre] => Boolean = _ => false,
  )(is: PartialFunction[Node[Pre], Boolean]): Boolean = {
    def occurs(n: Node[Pre]): Boolean =
      n.exists {
        case n if is.applyOrElse(n, (_: Node[Pre]) => false) => true
        case call: CPPInvocation[Pre] =>
          definitionOf(call.ref).exists(f => mentionsStreams(f.contract)) ||
          call.ref.exists {
            case RefCPPGlobalDeclaration(decl, idx) =>
              // The runtime itself is known: it has no definition here
              !(decl.decl.inits(idx).ref.isEmpty && isRuntimeName(
                CPP.nameFromDeclarator(decl.decl.inits(idx).decl)
              )) && mentionsStreams(decl.decl.contract)
            case _ => false
          }
      }
    // Some(b) when inv is in n
    def search(n: Node[Pre]): Option[Boolean] =
      if (n eq inv)
        Some(false)
      else {
        var others = Seq[Node[Pre]]()
        val subs =
          if (after)
            n.subnodes.reverse
          else
            n.subnodes
        subs.foreach { sub =>
          search(sub) match {
            case Some(b) =>
              return Some(
                b || others.exists(occurs) ||
                  (n.isInstanceOf[Loop[Pre]] && occurs(n))
              )
            case None if clears(sub) => others = Nil
            case None => others :+= sub
          }
        }
        None
      }
    search(currentHostFunction.top.body).getOrElse(true)
  }

  private def isStreamWork(n: Node[Pre]): Boolean =
    n match {
      case _: CPPCudaKernelLaunch[Pre] => true
      case CPPInvocation(CPPLocal("cudaMemcpy", _), Seq(_, _, _, kind), _, _) =>
        mayReturnEarly(kind)
      case CPPInvocation(CPPLocal(name, _), _, _, _) =>
        Set(
          "cudaMemcpyAsync",
          "cudaMemsetAsync",
          "cudaMemset",
          "cudaMallocAsync",
          "cudaFreeAsync",
          "cudaStreamWaitEvent",
        ).contains(name)
      case _ => false
    }

  /** Whether streams may hold anything at inv. If not, no permissions have to
    * be moved, which the backend would otherwise have to find out.
    */
  private def workMayPrecede(inv: Node[Pre]): Boolean = {
    val synchronises =
      alwaysWaits {
        case CPPInvocation(CPPLocal("cudaDeviceSynchronize", _), _, _, _) =>
          true
        case _ => false
      } _
    mentionsStreams(currentHostFunction.top.contract) ||
    mayExecute(inv, after = false, synchronises) {
      case n if isStreamWork(n) => true
    }
  }

  private def sameLocal(a: Expr[Pre], b: Expr[Pre]): Boolean =
    (stripCasts(a), stripCasts(b)) match {
      case (a: CPPLocal[Pre], b: CPPLocal[Pre]) => a.ref == b.ref
      case _ => false
    }

  /** Whether event is a local that is only used as an event: created, recorded,
    * waited for and destroyed. So no other expression has the same event.
    */
  private def isLocalEvent(event: Expr[Pre]): Boolean = {
    val body = currentHostFunction.top.body
    def uses(n: Node[Pre]): Int =
      n.collect { case l: CPPLocal[Pre] if sameLocal(l, event) => () }.size
    (stripCasts(event) match {
      case CPPLocal(_, _) =>
        stripCasts(event).asInstanceOf[CPPLocal[Pre]].ref.exists {
          case RefCPPLocalDeclaration(decl, idx) =>
            decl.decl.inits(idx).init.isEmpty
          case _ => false
        }
      case _ => false
    }) && uses(body) == body.collect {
      case CPPInvocation(CPPLocal(name, _), args, _, _)
          if name.startsWith("cudaEvent") || name == "cudaStreamWaitEvent" ||
            name == "cuda_event" || name == "cuda_event_record" =>
        args.map(a =>
          stripCasts(a) match {
            case AddrOf(l) if sameLocal(l, event) => 1
            case l if sameLocal(l, event) => 1
            case _ => 0
          }
        ).sum
      case Perm(AmbiguousLocation(l), _) if sameLocal(l, event) => 1
    }.sum
  }

  private def isRecordOf(n: Node[Pre], event: Expr[Pre]): Boolean =
    n match {
      case CPPInvocation(CPPLocal("cudaEventRecord", _), e +: _, _, _) =>
        !isLocalEvent(event) || !isLocalEvent(e) || sameLocal(e, event)
      case _ => false
    }

  /** An event that is recorded after all work of this function. Then nothing
    * has to move when it is recorded: waiting for the event is waiting for its
    * stream.
    */
  private def isFinalEvent(event: Expr[Pre]): Boolean =
    isLocalEvent(event) && currentHostFunction.top.body.collect {
      case n if isRecordOf(n, event) => n
    }.forall(r =>
      !mayExecute(r, after = true) { case n if isStreamWork(n) => true }
    )

  /** Whether the view of an event may hold anything at inv: it is recorded
    * before, when its stream may hold something, and the host did not wait for
    * it since then.
    */
  private def eventMayHold(inv: Node[Pre], event: Expr[Pre]): Boolean = {
    def isWait(n: Node[Pre]): Boolean =
      n match {
        case CPPInvocation(CPPLocal("cudaDeviceSynchronize", _), _, _, _) =>
          true
        case CPPInvocation(CPPLocal("cudaEventSynchronize", _), Seq(e), _, _) =>
          isLocalEvent(event) && sameLocal(e, event)
        case _ => false
      }
    !isFinalEvent(event) &&
    (mentionsStreams(currentHostFunction.top.contract) ||
      mayExecute(inv, after = false, alwaysWaits(isWait)) {
        case r if isRecordOf(r, event) => recordMayHold(r)
      })
  }

  /** Whether the record of an event may take anything from its stream. */
  private def recordMayHold(record: Node[Pre]): Boolean =
    workMayPrecede(record) &&
      (record match {
        case CPPInvocation(_, _ +: stream, _, _) =>
          streamKey(stream.headOption) match {
            case key: LocalStream => workMayBePending(record, key)
            case _ => true
          }
        case _ => true
      })

  /** The work before an event is done, for the host. */
  private def cudaSynchronizeEvent(inv: CPPInvocation[Pre], event: Expr[Pre])(
      implicit o: Origin
  ): Statement[Post] =
    if (isFinalEvent(event))
      giveBack(inv, eventStream(inv, rw.dispatch(event)))
    else if (eventMayHold(inv, event))
      giveBack(inv, eventView(inv, rw.dispatch(event)))
    else
      Block(Nil)

  /** What is left in the view of the last record of an event goes back to the
    * stream that recorded it. Decision: not when another stream may wait for
    * it, and the event is destroyed: that stream can still take it.
    */
  private def cudaReturnRecord(inv: CPPInvocation[Pre], event: Expr[Pre])(
      implicit o: Origin
  ): Statement[Post] = {
    val destroyed =
      inv.applicable match {
        case CPPLocal("cudaEventDestroy", _) => true
        case _ => false
      }
    val awaited =
      mayExecute(inv, after = false) {
        case CPPInvocation(
              CPPLocal("cudaStreamWaitEvent", _),
              Seq(_, e, _*),
              _,
              _,
            ) =>
          !isLocalEvent(event) || !isLocalEvent(e) || sameLocal(e, event)
      }
    if (eventMayHold(inv, event) && !(destroyed && awaited)) {
      val e = rw.dispatch(event)
      transfer(inv, eventView(inv, e), eventStream(inv, e))
    } else
      Block(Nil)
  }

  /** Which stream an expression is, as far as that is known without proof. */
  private sealed trait StreamKey {
    def mayBe(other: StreamKey): Boolean =
      this == other || this == AnyStream || other == AnyStream
  }
  private case object AnyStream extends StreamKey
  private case object DefaultStream extends StreamKey
  private case class LocalStream(ref: CPPNameTarget[Pre]) extends StreamKey

  private def streamKey(stream: Option[Expr[Pre]]): StreamKey = {
    val body = currentHostFunction.top.body
    stream.map(stripCasts) match {
      case None => DefaultStream
      case Some(CIntegerValue(v, _)) if v == 0 => DefaultStream
      case Some(l: CPPLocal[Pre]) =>
        l.ref match {
          case Some(ref @ RefCPPLocalDeclaration(decl, idx))
              if decl.decl.inits(idx).init.isEmpty &&
                !body.exists { case PreAssignExpression(target, _) =>
                  sameLocal(target, l)
                } =>
            LocalStream(ref)
          case _ => AnyStream
        }
      case _ => AnyStream
    }
  }

  private def giveBack(
      inv: Node[Pre],
      stream: Expr[Post],
      key: StreamKey = AnyStream,
  )(implicit o: Origin): Statement[Post] = {
    val (pointers, more) = streamPointers(inv, key)
    StreamSynchronize[Post](stream, giveBack = true, pointers, more)
  }

  private def transfer(inv: Node[Pre], from: Expr[Post], to: Expr[Post])(
      implicit o: Origin
  ): Statement[Post] = {
    val (pointers, more) = streamPointers(inv, AnyStream)
    StreamTransfer[Post](from, to, pointers, more)
  }

  /** The constant memory that the contract of a launched kernel mentions. */
  private def constantsOf(launch: CPPCudaKernelLaunch[Pre]): Seq[Expr[Pre]] =
    launch.kernel match {
      case local: CPPLocal[Pre] =>
        local.ref.toSeq.collect { case RefCPPFunctionDefinition(func) =>
          constantsOf(func)
        }.flatten
      case _ => Nil
    }

  /** The constant memory that the contract of a kernel mentions. */
  private def constantsOf(
      func: CPPFunctionDefinition[Pre]
  ): Seq[CPPLocal[Pre]] =
    func.contract.collect { case l: CPPLocal[Pre] if isConstantMemory(l) => l }
      .distinctBy(_.ref)

  /** The pointers to memory that streams may hold at inv, and whether there may
    * be more such memory. The pointers are the locals and parameters that are
    * given to a stream (or to a function that is specified with streams), or
    * are said to be held by a stream. When such a local gets another value, or
    * is not in scope at inv, there may be more. (So this is only a matter of
    * what can be verified: a synchronisation without a pointer that is needed
    * does not give back its permissions.)
    */
  private def streamPointers(
      inv: Node[Pre],
      key: StreamKey,
      only: CPPLocal[Pre] => Boolean = _ => true,
  )(implicit o: Origin): (Seq[Expr[Post]], Boolean) = {
    val func = currentHostFunction.top
    def isPointer(e: Expr[Pre]): Boolean =
      CPP.unwrappedType(e.t) match {
        case _: TPointer[Pre] | _: TNonNullPointer[Pre] | _: CPPTArray[Pre] =>
          true
        case _ => false
      }
    def isLocal(e: Expr[Pre]): Boolean =
      stripCasts(e) match {
        case _: CPPLocal[Pre] => true
        case _ => false
      }
    // None: not (an offset from) a local
    def base(e: Expr[Pre]): Option[CPPLocal[Pre]] =
      stripCasts(e) match {
        case l: CPPLocal[Pre] => Some(l)
        case AddrOf(l: CPPLocal[Pre]) if isConstantMemory(l) => Some(l)
        case AmbiguousPlus(a, b) =>
          base(
            if (isPointer(a))
              a
            else
              b
          )
        case AmbiguousMinus(a, _) => base(a)
        case AddrOf(AmbiguousSubscript(a, _)) => base(a)
        case _ => None
      }
    def on(stream: Option[Expr[Pre]]): Boolean = streamKey(stream).mayBe(key)
    val uses: PartialFunction[Node[Pre], Seq[Expr[Pre]]] = {
      case launch: CPPCudaKernelLaunch[Pre] if on(launch.stream) =>
        launch.args.filter(isPointer) ++ constantsOf(launch)
      case CPPInvocation(
            CPPLocal("cudaMemcpyAsync", _),
            Seq(dst, src, _, _, stream @ _*),
            _,
            _,
          ) if on(stream.headOption) =>
        Seq(dst, src)
      case CPPInvocation(
            CPPLocal("cudaMemcpy", _),
            Seq(dst, src, _, kind),
            _,
            _,
          ) if mayReturnEarly(kind) && on(None) =>
        Seq(dst, src)
      case CPPInvocation(
            CPPLocal("cudaMemsetAsync" | "cudaMemset", _),
            Seq(p, _, _, stream @ _*),
            _,
            _,
          ) if on(stream.headOption) =>
        Seq(p)
      case CPPInvocation(CPPLocal("cudaMallocAsync", _), Seq(p, _, s), _, _)
          if on(Some(s)) =>
        stripCasts(p) match {
          case AddrOf(target) => Seq(target)
          case _ => Nil
        }
      case CPPInvocation(CPPLocal("cudaFreeAsync", _), Seq(p, s), _, _)
          if on(Some(s)) =>
        Seq(p)
      case StreamView(stream, p) if on(Some(stream)) => Seq(p)
      case call: CPPInvocation[Pre]
          if definitionOf(call.ref).exists(f => mentionsStreams(f.contract)) =>
        call.args.filter(isPointer)
      // A predicate that hides what a stream holds
      case CPPInvocation(predicate: CPPLocal[Pre], args, _, _)
          if predicate.ref.exists {
            case RefPredicate(p) => p.body.exists(mentionsStreams(_, Set(p)))
            case _ => false
          } =>
        args.filter(isPointer)
    }
    val given = (func.contract.collect(uses) ++ func.body.collect(uses)).flatten
    val bases = given.map(base)
    // Assignments between pointers, such as the swap of two buffers
    val assignments: Seq[(Option[CPPNameTarget[Pre]], Expr[Pre])] =
      func.body.collect {
        case PreAssignExpression(target, value) if isPointer(target) =>
          Seq((base(target).filter(_ => isLocal(target)).flatMap(_.ref), value))
        case decls: CPPLocalDeclaration[Pre] =>
          decls.decl.inits.zipWithIndex.collect {
            case (CPPInit(_, Some(value)), idx) if isPointer(value) =>
              (
                Some(RefCPPLocalDeclaration(decls, idx): CPPNameTarget[Pre]),
                value,
              )
          }
      }.flatten
    // The given pointers, and those that are assigned from or to them: any
    // memory of a stream that the program can still reach is reached with one
    // of these, unless a pointer goes to or comes from another place
    var refs = bases.flatten.flatMap(_.ref).toSet
    var elsewhere = bases.exists(_.isEmpty)
    var changed = true
    while (changed) {
      changed = false
      assignments.foreach { case (target, value) =>
        val from = base(value).flatMap(_.ref)
        val related = target.exists(refs.contains) || from.exists(refs.contains)
        if (related) {
          (target ++ from).foreach { r =>
            if (!refs.contains(r)) {
              refs += r
              changed = true
            }
          }
          // A new pointer (or null) points to no memory of a stream
          val fresh =
            stripCasts(value) match {
              case CIntegerValue(_, _) | Null() => true
              case CPPInvocation(CPPLocal("__vercors_malloc", _), _, _, _) =>
                true
              case _ => false
            }
          if (target.isEmpty || (from.isEmpty && !fresh))
            elsewhere = true
        }
      }
    }
    val visible =
      cudaVisible(inv, Null[Post]()) {
        case l: CPPLocal[Pre] if l.ref.exists(refs.contains) => Seq(l)
      }
    (visible.collect { case (l, p) if only(l) => p }, elsewhere)
  }

  /** The host waits for a stream: also for the events that it recorded. */
  private def cudaSynchronize(inv: Node[Pre], stream: Option[Expr[Pre]])(
      implicit o: Origin
  ): Statement[Post] =
    Block(
      giveBack(inv, cudaStream(stream), streamKey(stream)) +:
        cudaRecordedViews(inv, cudaStream(stream)).map(giveBack(inv, _))
    )

  /** The host waits for the default stream if the condition holds. */
  private def cudaSynchronizeIf(condition: Expr[Post], inv: Node[Pre])(
      implicit o: Origin
  ): Statement[Post] = {
    val s = Select[Post](condition, c_const[Post](0), noStream)
    Block(
      giveBack(inv, s, DefaultStream) +:
        cudaRecordedViews(inv, s, DefaultStream).map(giveBack(inv, _))
    )
  }

  /** Work of a stream, or synchronous work without a stream. */
  private def cudaOnStream(
      inv: Node[Pre],
      stream: Option[Expr[Post]],
      work: Expr[Post],
      blame: Blame[InvocationFailure],
  )(implicit o: Origin): Statement[Post] =
    stream match {
      case None => Eval(work)
      case Some(s) =>
        Block(
          cudaUseStream(inv, s, blame).toSeq :+
            Eval(StreamInvocation[Post](s, cudaRecordedViews(inv, s), work))
        )
    }

  private def declarationIn(
      s: Statement[Pre]
  ): Option[CPPLocalDeclaration[Pre]] =
    s match {
      case CPPDeclarationStatement(decl) => Some(decl)
      case Block(Seq(inner)) => declarationIn(inner)
      case _ => None
    }

  /** The locals declared in block that may be given to a stream: arrays and
    * locals whose address is taken, that are an argument of work for a stream
    * or of a function of this program. With each, that call.
    */
  def streamLocals(block: Block[Pre]): Seq[
    (CPPLocalDeclaration[Pre], Expr[Pre], Blame[FrontendInvocationError])
  ] =
    if (!cudaUsesStreams || currentHostFunction.isEmpty)
      Nil
    else
      block.statements.flatMap(declarationIn).flatMap { decl =>
        val ref: CPPNameTarget[Pre] = RefCPPLocalDeclaration(decl, 0)
        val isArray = decl.decl.specs.exists {
          case CPPSpecificationType(_: CPPTArray[Pre]) => true
          case _ => false
        }
        // The local, or a field of it
        def isPart(e: Expr[Pre]): Boolean =
          e match {
            case l: CPPLocal[Pre] => l.ref.contains(ref)
            case CPPClassMethodOrFieldAccess(obj, _) => isPart(obj)
            case _ => false
          }
        def pointsTo(e: Expr[Pre]): Boolean =
          stripCasts(e) match {
            case l: CPPLocal[Pre] => isArray && l.ref.contains(ref)
            // An array in a struct
            case field: CPPClassMethodOrFieldAccess[Pre] =>
              isPart(field) &&
              CPP.unwrappedType(field.t).asPointer.isDefined
            case AddrOf(part) if isPart(part) => true
            case AddrOf(AmbiguousSubscript(p, _)) => pointsTo(p)
            case AmbiguousPlus(a, b) => pointsTo(a) || pointsTo(b)
            case AmbiguousMinus(a, _) => pointsTo(a)
            case Select(_, a, b) => pointsTo(a) || pointsTo(b)
            case PreAssignExpression(_, value) => pointsTo(value)
            case _ => false
          }
        // Another pointer to the local: that may be given to a stream too
        lazy val hasAlias = block.exists {
          case PreAssignExpression(_, value) => pointsTo(value)
          case CPPInit(_, Some(value)) => pointsTo(value)
        }
        block.collectFirst {
          case inv @ CPPInvocation(
                CPPLocal("cudaMemcpyAsync" | "cudaMemsetAsync", _),
                args,
                _,
                _,
              ) if hasAlias || args.exists(pointsTo) =>
            (decl, inv, inv.blame)
          case inv: CPPInvocation[Pre]
              if definitionOf(inv.ref).isDefined &&
                (hasAlias || inv.args.exists(pointsTo)) =>
            (decl, inv, inv.blame)
          case launch: CPPCudaKernelLaunch[Pre]
              if hasAlias || launch.args.exists(pointsTo) =>
            (decl, launch, launch.blame)
        }
      }

  /** A local that is given to a stream must be back when it goes out of scope,
    * also through a return: the host must have all permission to it at the end
    * of the block.
    */
  def blockWithStreamLocals(block: Block[Pre]): Statement[Post] = {
    val locals = streamLocals(block)
    def rewrite(stats: Seq[Statement[Pre]]): Seq[Statement[Post]] =
      stats match {
        case Nil => Nil
        case stat +: rest =>
          val here = declarationIn(stat).flatMap(d => locals.find(_._1 eq d))
          here match {
            case None => rw.dispatch(stat) +: rewrite(rest)
            case Some((decl, call, callBlame)) =>
              implicit val o: Origin = LangCPPToCol.cudaRuntimeBranch(decl.o)
              val declaration = rw.dispatch(stat)
              val ref = RefCPPLocalDeclaration(decl, 0)
              val panic = PanicBlame("The local is allocated.")
              def array(p: Expr[Post]): Expr[Post] = {
                val i = new Variable[Post](TInt())(o.where(name = "i"))
                def at = AmbiguousSubscript[Post](p, i.get)(panic)
                Starall[Post](
                  Seq(i),
                  Nil,
                  (const[Post](0) <= i.get &&
                    i.get < PointerLength[Post](p)(panic)) ==> Perm[Post](
                    AmbiguousLocation(InlinePattern[Post](at)),
                    WritePerm(),
                  ),
                )(panic)
              }
              // All fields of a struct
              def fields(obj: Expr[Post], t: Type[Pre]): Expr[Post] =
                CPP.unwrappedType(t) match {
                  case CPPTClass(Ref(cls)) =>
                    foldStar(
                      CPP.classDefinition(cls).toSeq.flatMap(_.members)
                        .map { field =>
                          fields(
                            Deref[Post](obj, cppClassFieldSuccessor.ref(field))(
                              panic
                            ),
                            CPP.typeOrReturnTypeFromDeclarator(
                              field.specs,
                              field.declarator,
                            ),
                          )
                        }
                    )
                  case _: CPPTArray[Pre] => array(obj)
                  case _ => Perm[Post](AmbiguousLocation(obj), WritePerm())
                }
              val perm: Expr[Post] =
                decl.decl.specs.collectFirst { case CPPSpecificationType(t) =>
                  CPP.unwrappedType(t)
                } match {
                  case Some(t: CPPTClass[Pre]) =>
                    fields(cppLocalHeapNameSuccessor(ref).get(panic), t)
                  case Some(_: CPPTArray[Pre]) =>
                    array(cppNameSuccessor(ref).get)
                  case _ =>
                    Perm[Post](
                      AmbiguousLocation(cppNameSuccessor(ref).get),
                      WritePerm(),
                    )
                }
              Seq(
                declaration,
                TryCatchFinally[Post](
                  Block(rewrite(rest)),
                  Assert[Post](perm)(StreamLocalBlame(call, decl, callBlame)),
                  Nil,
                ),
              )
          }
      }
    Block(rewrite(block.statements))(block.o)
  }

  /** The streams that cudaDeviceSynchronize (inv) is known to synchronise with:
    * the default stream, and those in the parameters and locals that are in
    * scope. Decision: the device synchronises with all streams, but the
    * permissions of streams that are stored elsewhere (e.g. in an array) do not
    * come back; use cudaStreamSynchronize for those.
    */
  private def cudaVisibleStreams(
      inv: Node[Pre]
  )(implicit o: Origin): Seq[(StreamKey, Expr[Post])] =
    (DefaultStream, c_const[Post](0)) +: cudaVisible(inv, noStream) {
      case launch: CPPCudaKernelLaunch[Pre] => launch.stream.toSeq
      case CPPInvocation(
            CPPLocal("cudaMemcpyAsync", _),
            Seq(_, _, _, _, s),
            _,
            _,
          ) =>
        Seq(s)
      case CPPInvocation(
            CPPLocal("cudaMemsetAsync", _),
            Seq(_, _, _, s),
            _,
            _,
          ) =>
        Seq(s)
      case CPPInvocation(
            CPPLocal("cuda_stream" | "cudaStreamSynchronize", _),
            Seq(s),
            _,
            _,
          ) =>
        Seq(s)
      case CPPInvocation(CPPLocal("cudaMallocAsync", _), Seq(_, _, s), _, _) =>
        Seq(s)
      case CPPInvocation(CPPLocal("cudaFreeAsync", _), Seq(_, s), _, _) =>
        Seq(s)
      case StreamView(s, _) => Seq(s)
    }.map { case (l, s) => (streamKey(Some(l)), s) }

  /** The events that are recorded in this function, or are said to exist by a
    * specification (cuda_event_record(e)), in locals and parameters.
    */
  private def cudaVisibleEvents(inv: Node[Pre], filter: Expr[Pre] => Boolean)(
      implicit o: Origin
  ): Seq[Expr[Post]] =
    cudaVisible(inv, noEvent) {
      case CPPInvocation(CPPLocal("cudaEventRecord", _), e +: _, _, _) =>
        Seq(e).filter(filter)
      case CPPInvocation(
            CPPLocal("cuda_event" | "cuda_event_record", _),
            Seq(e),
            _,
            _,
          ) =>
        Seq(e).filter(filter)
    }.map(_._2)

  /** The locals and parameters that are in scope at inv, out of those that
    * `uses` gives for a node of the current function; `none` for those that
    * cannot be read.
    */
  private def cudaVisible(inv: Node[Pre], none: Expr[Post])(
      uses: PartialFunction[Node[Pre], Seq[Expr[Pre]]]
  )(implicit o: Origin): Seq[(CPPLocal[Pre], Expr[Post])] = {
    val func = currentHostFunction.top
    val used = mutable.LinkedHashMap[CPPNameTarget[Pre], CPPLocal[Pre]]()
    def use(n: Node[Pre]): Unit =
      uses.lift(n).toSeq.flatten.foreach { e =>
        stripCasts(e) match {
          case l: CPPLocal[Pre] => l.ref.foreach(used.getOrElseUpdate(_, l))
          case _ =>
        }
      }
    func.contract.foreach(use)
    func.body.foreach(use)
    // The locals that are declared where inv is
    def walk(
        n: Node[Pre],
        env: Set[CPPNameTarget[Pre]],
    ): Either[Set[CPPNameTarget[Pre]], Set[CPPNameTarget[Pre]]] =
      if (n eq inv)
        Left(env)
      else {
        var inner = env
        n.subnodes.foreach { sub =>
          walk(sub, inner) match {
            case Left(found) => return Left(found)
            case Right(after) => inner = after
          }
        }
        n match {
          case CPPDeclarationStatement(decl) =>
            Right(
              inner ++
                decl.decl.inits.indices
                  .map(RefCPPLocalDeclaration(decl, _): CPPNameTarget[Pre])
            )
          case _: Scope[Pre] | _: CPPLifetimeScope[Pre] | _: Loop[Pre] |
              _: Branch[Pre] | _: Switch[Pre] =>
            Right(env)
          case _ => Right(inner)
        }
      }
    val declared =
      walk(func.body, Set.empty) match {
        case Left(env) => env
        case Right(_) => Set.empty[CPPNameTarget[Pre]]
      }
    // A local whose address is taken is on the heap; in a loop, the invariant
    // may not have the permission to read it
    // (cudaMalloc(&p, ...) and the like assign p, see cudaMalloc)
    val allocations = func.body.collect {
      case CPPInvocation(
            CPPLocal(
              "cudaMalloc" | "cudaMallocAsync" |
              "cudaMallocHost" | "cudaMallocManaged" | "cudaHostAlloc" |
              "cudaHostGetDevicePointer",
              _,
            ),
            p +: _,
            _,
            _,
          ) =>
        stripCasts(p)
    }
    val addressed =
      func.body.collect {
        case a @ AddrOf(l: CPPLocal[Pre]) if !allocations.exists(_ eq a) =>
          l.ref
      }.flatten.toSet
    def read(ref: CPPNameTarget[Pre], l: CPPLocal[Pre]): Expr[Post] = {
      val e = rw.dispatch(l)
      if (addressed.contains(ref))
        Select[Post](
          CurPerm[Post](AmbiguousLocation(e)) > NoPerm[Post](),
          rw.dispatch(l),
          none,
        )
      else
        e
    }
    used.toSeq.collect {
      case (ref: RefCPPParam[Pre], l) => (l, read(ref, l))
      case (ref, l) if declared.contains(ref) => (l, read(ref, l))
      // (its address, also when it is not an array)
      case (ref, l) if cudaConstants.contains(ref) =>
        (l, constantAddress(cudaConstants(ref)))
    }
  }

  private var cudaStatusProc: Option[Procedure[Post]] = None

  /** The status of a call of the CUDA runtime whose effect does not depend on
    * it (cudaFree, cudaFreeHost, memset). Decision: it is unknown, so that the
    * usual checks of errors are reachable (and verified). Calls that may fail
    * use cudaMayFail instead.
    */
  private def cudaStatus()(implicit o: Origin): Expr[Post] = {
    val proc = cudaStatusProc.getOrElse {
      val p = rw.globalDeclarations.declare(
        procedure[Post](
          blame = PanicBlame("The status has no body."),
          contractBlame = UnsafeDontCare.Satisfiability("generated contract"),
          returnType = cudaInt(),
        )(o.where(name = "__vercors_cuda_status"))
      )
      cudaStatusProc = Some(p)
      p
    }
    ProcedureInvocation[Post](proc.ref, Nil, Nil, Nil, Nil, Nil)(PanicBlame(
      "The status has no precondition."
    ))
  }

  private val memsets: mutable.Map[(Type[Post], Boolean), Procedure[Post]] =
    mutable.Map()

  /** `cudaMemset(p, value, n * sizeof(T))`. Decision: only setting to 0 says
    * something about the values (every element is 0); other values set bytes,
    * which VerCors does not model, so they only need the permissions.
    */
  private def cudaMemset(
      inv: CPPInvocation[Pre],
      ptr: Expr[Pre],
      value: Expr[Pre],
      bytes: Expr[Pre],
      mayFail: Boolean,
      stream: Option[Expr[Post]],
  ): Expr[Post] = {
    implicit val o: Origin = inv.o
    val p = stripCasts(ptr)
    val element = pointerElement(p, throw CudaUnsupportedRuntimeCall(inv))
    val n = copiedElements(
      bytes,
      element,
      throw CudaUnsupportedRuntimeCall(inv),
    )
    val zero =
      value match {
        case CIntegerValue(v, _) => v == 0
        case _ => false
      }
    val ptrT = pointerParameter(element)
    // For a struct, the values of all its fields
    val parts = numbers(element, throw CudaUnsupportedRuntimeCall(inv))
    val proc = memsets.getOrElseUpdate(
      (ptrT, zero), {
        val dst = new Variable[Post](ptrT)(o.where(name = "p"))
        val count = new Variable[Post](cudaInt())(o.where(name = "n"))
        val succeeds = new Variable[Post](TBool())(o.where(name = "succeeds"))
        val panic = PanicBlame("The contract of the memset is framed.")
        def at(i: Variable[Post]): Expr[Post] =
          PointerSubscript[Post](dst.get, i.get)(panic)
        def range(i: Variable[Post]): Expr[Post] =
          const[Post](0) <= i.get && i.get < count.get
        val i1 = new Variable[Post](cudaInt())(o.where(name = "i"))
        val context = foldStar[Post](Seq(
          (const[Post](0) < count.get) ==>
            ((dst.get !== Null[Post]()) &&
              (PointerLength[Post](dst.get)(panic) >= count.get)),
          Starall[Post](
            Seq(i1),
            Seq(Seq(at(i1))),
            range(i1) ==> Perm[Post](AmbiguousLocation(at(i1)), WritePerm()),
          )(panic),
        ))
        val i2 = new Variable[Post](cudaInt())(o.where(name = "i"))
        val values =
          if (zero)
            Forall[Post](
              Seq(i2),
              Seq(Seq(at(i2))),
              (range(i2) && succeeds.get) ==> foldAnd(
                parts.zip(zeros(element)).map { case (f, z) => f(at(i2)) === z }
              ),
            )
          else
            Forall[Post](
              Seq(i2),
              Seq(Seq(at(i2))),
              (range(i2) && succeeds.get) ==>
                foldAnd(parts.map(f => Initialized[Post](f(at(i2))))),
            )
        rw.globalDeclarations.declare(
          procedure[Post](
            blame = PanicBlame("The memset has no body."),
            contractBlame = UnsafeDontCare.Satisfiability("generated contract"),
            args = Seq(dst, count, succeeds),
            requires = UnitAccountedPredicate(
              (const[Post](0) <= count.get) &* context
            ),
            ensures = UnitAccountedPredicate(context &* values),
          )(o.where(name = "__vercors_cuda_memset"))
        )
      },
    )
    def set(succeeds: Expr[Post]): Statement[Post] =
      cudaOnStream(
        inv,
        stream,
        ProcedureInvocation[Post](
          proc.ref,
          Seq(rw.dispatch(p), n, succeeds),
          Nil,
          Nil,
          Nil,
          Nil,
        )(inv.blame),
        inv.blame,
      )
    // memset on the host does not fail
    if (mayFail)
      cudaMayFailHalfway(
        inv,
        "__vercors_cuda_copy_status",
        set,
        async = stream.isDefined,
      )
    else
      With(set(tt[Post]), cudaStatus())
  }

  private val uniqueMemcpys
      : mutable.Map[(Type[Post], Type[Post]), Procedure[Post]] = mutable.Map()

  /** A copy between pointers of which one has a `unique<i>` element type. The
    * helpers in cuda_runtime.h cannot be used for those: their two pointer
    * parameters have the same type, while here they differ in their unique. So
    * a procedure with the same contract is made for each pair of types.
    */
  private def uniqueMemcpy(
      dstT: Type[Post],
      srcT: Type[Post],
      numbers: Seq[Expr[Post] => Expr[Post]],
  )(implicit o: Origin): Procedure[Post] =
    uniqueMemcpys.getOrElseUpdate(
      (dstT, srcT), {
        val po = o.where(name = "__vercors_cuda_memcpy_unique")
        val dst = new Variable[Post](dstT)(o.where(name = "dst"))
        val src = new Variable[Post](srcT)(o.where(name = "src"))
        val n = new Variable[Post](cudaInt())(o.where(name = "n"))
        val kind = new Variable[Post](cudaInt())(o.where(name = "kind"))
        val succeeds = new Variable[Post](TBool())(o.where(name = "succeeds"))
        val panic = PanicBlame("The contract of the copy is framed.")
        def at(p: Variable[Post], i: Variable[Post]): Expr[Post] =
          PointerSubscript[Post](p.get, i.get)(panic)
        def all(
            body: Variable[Post] => Expr[Post],
            trigger: Variable[Post] => Expr[Post],
        ): Expr[Post] = {
          val i = new Variable[Post](cudaInt())(o.where(name = "i"))
          Starall[Post](
            Seq(i),
            Seq(Seq(trigger(i))),
            (const[Post](0) <= i.get && i.get < n.get) ==> body(i),
          )(panic)
        }
        def allPure(
            body: Variable[Post] => Expr[Post],
            trigger: Variable[Post] => Expr[Post],
        ): Expr[Post] = {
          val i = new Variable[Post](cudaInt())(o.where(name = "i"))
          Forall[Post](
            Seq(i),
            Seq(Seq(trigger(i))),
            (const[Post](0) <= i.get && i.get < n.get && succeeds.get) ==>
              body(i),
          )
        }
        val positive = const[Post](0) < n.get
        val context = foldStar[Post](Seq(
          positive ==>
            ((dst.get !== Null[Post]()) && (src.get !== Null[Post]())),
          positive ==>
            (PointerLength[Post](dst.get)(panic) >= n.get &&
              PointerLength[Post](src.get)(panic) >= n.get),
          all(
            i => Perm[Post](AmbiguousLocation(at(dst, i)), WritePerm()),
            i => at(dst, i),
          ),
          all(
            i =>
              Perm[Post](
                AmbiguousLocation(at(src, i)),
                RatDiv[Post](const(1), const(2))(panic),
              ),
            i => at(src, i),
          ),
        ))
        rw.globalDeclarations.declare(
          procedure[Post](
            blame = PanicBlame("The copy has no body."),
            contractBlame = UnsafeDontCare.Satisfiability("generated contract"),
            args = Seq(dst, src, n, kind, succeeds),
            requires = UnitAccountedPredicate(
              (const[Post](0) <= n.get && const[Post](0) <= kind.get &&
                kind.get <= const[Post](4)) &* context
            ),
            ensures = UnitAccountedPredicate(
              context &*
                allPure(
                  i =>
                    foldAnd(numbers.map(f => f(at(dst, i)) === f(at(src, i)))),
                  i => at(dst, i),
                )
            ),
          )(po)
        )
      },
    )

  /** Host code may not access device memory, nor give host memory to a kernel.
    * A pointer points to device memory when it is declared `/*@ device @*/`, or
    * when it is a local that cudaMalloc allocates. Other pointers point to host
    * memory. Only executable code is checked: specifications may talk about
    * device memory.
    */
  private val returnsDeviceMemoryMemo
      : mutable.Map[CPPFunctionDefinition[Pre], Boolean] = mutable.Map()

  /** Whether a function of this program returns device memory (a local of it
    * that points to device memory, see checkHostMemory).
    */
  private def returnsDeviceMemory(func: CPPFunctionDefinition[Pre]): Boolean =
    returnsDeviceMemoryMemo.get(func) match {
      case Some(b) => b
      case None =>
        // Recursion: assume not while it is computed
        returnsDeviceMemoryMemo(func) = false
        val b =
          deviceLocals(func) match {
            case device =>
              func.body.exists {
                case Return(e) => device(e)
                case _ => false
              }
          }
        returnsDeviceMemoryMemo(func) = b
        b
    }

  /** The device-memory analysis of checkHostMemory: whether an expression of
    * func certainly points to device memory, and the assignments to locals.
    */
  private def deviceAnalysis(
      func: CPPFunctionDefinition[Pre]
  ): (Expr[Pre] => Boolean, Seq[(CPPNameTarget[Pre], Expr[Pre])]) = {
    val allocated = mutable.Set[CPPNameTarget[Pre]]()
    func.body.foreach {
      case CPPInvocation(
            CPPLocal("cudaMalloc" | "cudaMallocAsync", _),
            Seq(p, _*),
            _,
            _,
          ) =>
        stripCasts(p) match {
          case AddrOf(l: CPPLocal[Pre]) => l.ref.foreach(allocated += _)
          case _ =>
        }
      // The device pointer of mapped host memory may be used by kernels
      case CPPInvocation(
            CPPLocal("cudaHostGetDevicePointer", _),
            Seq(p, _, _),
            _,
            _,
          ) =>
        stripCasts(p) match {
          case AddrOf(l: CPPLocal[Pre]) => l.ref.foreach(allocated += _)
          case _ =>
        }
      case _ =>
    }
    def declaredDevice(ref: CPPNameTarget[Pre]): Boolean =
      ref match {
        case RefCPPParam(p) =>
          p.specifiers.exists(_.isInstanceOf[CPPDevice[Pre]])
        case RefCPPLocalDeclaration(decls, _) =>
          decls.decl.specs.exists(_.isInstanceOf[CPPDevice[Pre]])
        case _ => false
      }
    def isPointer(e: Expr[Pre]): Boolean =
      CPP.unwrappedType(e.t).asPointer.isDefined
    // Whether e certainly points to device memory, or to host memory
    def device(e: Expr[Pre]): Boolean =
      stripCasts(e) match {
        case l: CPPLocal[Pre] =>
          l.ref.exists(r =>
            allocated.contains(r) || declaredDevice(r) ||
              cudaConstants.contains(r)
          )
        case AddrOf(l: CPPLocal[Pre]) => isConstantMemory(l)
        case AmbiguousPlus(a, b) => device(a) || device(b)
        case AmbiguousMinus(a, _) => device(a)
        case Select(_, a, b) => device(a) || device(b)
        case AddrOf(AmbiguousSubscript(base, _)) => device(base)
        // A function of this program that returns device memory
        case inv: CPPInvocation[Pre] =>
          definitionOf(inv.ref).exists(f => f != func && returnsDeviceMemory(f))
        case AddrOf(DerefPointer(p)) => device(p)
        case PreAssignExpression(_, value) => device(value)
        case _ => false
      }
    // A local that gets a pointer to device memory points to device memory
    val assignments: Seq[(CPPNameTarget[Pre], Expr[Pre])] =
      func.body.collect {
        case decls: CPPLocalDeclaration[Pre] =>
          decls.decl.inits.zipWithIndex
            .collect { case (CPPInit(_, Some(init)), idx) =>
              (RefCPPLocalDeclaration(decls, idx): CPPNameTarget[Pre], init)
            }
        case PreAssignExpression(l: CPPLocal[Pre], value) =>
          l.ref.toSeq.map(r => (r, value))
      }.flatten
    var changed = true
    while (changed) {
      changed = false
      assignments.foreach { case (target, value) =>
        if (!allocated.contains(target) && device(value)) {
          allocated += target
          changed = true
        }
      }
    }
    (device, assignments)
  }

  private def deviceLocals(
      func: CPPFunctionDefinition[Pre]
  ): Expr[Pre] => Boolean = deviceAnalysis(func)._1

  private def isArrayField(e: CPPClassMethodOrFieldAccess[Pre]): Boolean =
    e.ref.exists {
      case RefCPPClassField(field) =>
        CPP.unwrappedType(
          CPP.typeOrReturnTypeFromDeclarator(field.specs, field.declarator)
        ).isInstanceOf[CPPTArray[Pre]]
      case _ => false
    }

  /** The address of a parameter must not go to a stream: the parameter is gone
    * when the function returns, while the stream may still use it. (For locals,
    * see blockWithStreamLocals.)
    */
  private def checkStreamParameters(func: CPPFunctionDefinition[Pre]): Unit =
    if (cudaUsesStreams) {
      // The parameter, or a field of it if it is a struct
      def isPart(e: Expr[Pre]): Boolean =
        e match {
          case l: CPPLocal[Pre] =>
            l.ref.exists(_.isInstanceOf[RefCPPParam[Pre]])
          case CPPClassMethodOrFieldAccess(obj, _) => isPart(obj)
          case _ => false
        }
      def address(e: Expr[Pre]): Boolean =
        stripCasts(e) match {
          case AddrOf(part) if isPart(part) => true
          case AddrOf(AmbiguousSubscript(p, _)) => address(p)
          // An array in a struct (a parameter that is an array is a pointer)
          case field: CPPClassMethodOrFieldAccess[Pre] =>
            isPart(field) && isArrayField(field)
          case AmbiguousPlus(a, b) => address(a) || address(b)
          case AmbiguousMinus(a, _) => address(a)
          case Select(_, a, b) => address(a) || address(b)
          case PreAssignExpression(_, value) => address(value)
          case _ => false
        }
      func.body.foreach {
        case CPPInvocation(
              CPPLocal("cudaMemcpyAsync" | "cudaMemsetAsync", _),
              args,
              _,
              _,
            ) =>
          args.find(address).foreach(a => throw StreamUsesParameter(a))
        case launch: CPPCudaKernelLaunch[Pre] =>
          launch.args.find(address).foreach(a => throw StreamUsesParameter(a))
        case inv: CPPInvocation[Pre] if definitionOf(inv.ref).isDefined =>
          inv.args.find(address).foreach(a => throw StreamUsesParameter(a))
        // Another pointer to it, that may be given to a stream
        case CPPInit(_, Some(value)) if address(value) =>
          throw StreamUsesParameter(value)
        case PreAssignExpression(_, value) if address(value) =>
          throw StreamUsesParameter(value)
        case _ =>
      }
    }

  /** The arguments of printf (and fprintf) must match the conversions of a
    * literal format: there must be one for every conversion, of a fitting kind
    * (an integer for %d, a floating point number for %f, a string for %s, a
    * pointer for %p). Decision: extra arguments are allowed (C ignores them),
    * and the length modifiers (l, ll, h, z) are not checked.
    */
  private def checkPrintfFormat(
      fmt: StringValue[Pre],
      args: Seq[Expr[Pre]],
  ): Unit = {
    val conversion =
      "%[-+ #0]*(\\*|[0-9]+)?(\\.(\\*|[0-9]+))?(hh|h|ll|l|L|z|j|t)?([diouxXeEfFgGaAcspn%])"
        .r
    val convs =
      conversion.findAllMatchIn(fmt.value).flatMap { m =>
        val stars = Seq(m.group(1), m.group(3)).count(_ == "*")
        Seq.fill(stars)('*') ++
          (if (m.group(5) == "%")
             Nil
           else
             Seq(m.group(5).head))
      }.toSeq
    if (convs.size > args.size)
      throw PrintfFormatMismatch(
        fmt,
        s"This format has ${convs.size} conversions, but there are only ${args.size} arguments after it.",
      )
    convs.zip(args).foreach { case (c, arg) =>
      val t =
        CPP.unwrappedType(arg.t) match {
          // The value of an element of a unique pointer
          case TUnique(inner, _) => CPP.unwrappedType(inner)
          case other => other
        }
      val isInt =
        t match {
          case _: TCInt[Pre] | _: TInt[Pre] | _: TChar[Pre] | _: TBool[Pre] =>
            true
          case _ => false
        }
      val isFloat =
        t match {
          case _: TCFloat[Pre] | _: TFloat[Pre] => true
          case _ => false
        }
      val isPointer = t.asPointer.isDefined || t.isInstanceOf[CPPTArray[Pre]]
      def stringLike(e: Expr[Pre]): Boolean =
        e match {
          case _: StringValue[Pre] => true
          case Select(_, a, b) => stringLike(a) && stringLike(b)
          case _ => CPP.unwrappedType(e.t).isInstanceOf[TString[Pre]]
        }
      val isString =
        stringLike(arg) ||
          (t.asPointer.map(_.element) match {
            case Some(e) => CPP.unwrappedType(e).isInstanceOf[TChar[Pre]]
            case None => false
          }) ||
          (t match {
            case CPPTArray(_, e) =>
              CPP.unwrappedType(e).isInstanceOf[TChar[Pre]]
            case _ => false
          })
      val ok =
        c match {
          case 'd' | 'i' | 'o' | 'u' | 'x' | 'X' | 'c' | '*' => isInt
          case 'e' | 'E' | 'f' | 'F' | 'g' | 'G' | 'a' | 'A' => isFloat
          case 's' => isString
          case 'p' | 'n' => isPointer
          case _ => true
        }
      if (!ok)
        throw PrintfFormatMismatch(
          arg,
          s"This argument is printed with %$c in the format, but it does not have a fitting type.",
        )
    }
  }

  private def checkHostMemory(func: CPPFunctionDefinition[Pre]): Unit = {
    val (device, assignments) = deviceAnalysis(func)
    def isPointer(e: Expr[Pre]): Boolean =
      CPP.unwrappedType(e.t).asPointer.isDefined
    // Managed memory is memory of the host and of the device
    val managedRefs: Set[CPPNameTarget[Pre]] =
      func.body.collect {
        case CPPInvocation(CPPLocal("cudaMallocManaged", _), p +: _, _, _) =>
          stripCasts(p) match {
            case AddrOf(l: CPPLocal[Pre]) => l.ref.toSeq
            case _ => Nil
          }
      }.flatten.toSet
    def managed(l: CPPLocal[Pre]): Boolean = l.ref.exists(managedRefs)
    val pinnedRefs: Set[CPPNameTarget[Pre]] =
      func.body.collect {
        case CPPInvocation(
              CPPLocal(
                "cudaMallocHost" | "cudaHostAlloc" | "cudaMallocManaged",
                _,
              ),
              p +: _,
              _,
              _,
            ) =>
          stripCasts(p) match {
            case AddrOf(l: CPPLocal[Pre]) => l.ref.toSeq
            case _ => Nil
          }
      }.flatten.toSet
    def pinned(e: Expr[Pre]): Boolean =
      stripCasts(e) match {
        case l: CPPLocal[Pre] => l.ref.exists(pinnedRefs)
        case _ => false
      }
    def host(e: Expr[Pre]): Boolean =
      stripCasts(e) match {
        case l: CPPLocal[Pre] => isPointer(l) && !device(l) && !managed(l)
        case AddrOf(AmbiguousSubscript(base, _)) => host(base)
        case AddrOf(l: CPPLocal[Pre]) => !isConstantMemory(l)
        case AddrOf(_) => true
        case AmbiguousPlus(a, b) =>
          (isPointer(a) && host(a)) || (isPointer(b) && host(b))
        case AmbiguousMinus(a, _) => host(a)
        case Select(_, a, b) => host(a) || host(b)
        case _ => false
      }
    def kindName(kind: BigInt): String =
      kind.toInt match {
        case 0 => "cudaMemcpyHostToHost"
        case 1 => "cudaMemcpyHostToDevice"
        case 2 => "cudaMemcpyDeviceToHost"
        case 3 => "cudaMemcpyDeviceToDevice"
        case _ => "cudaMemcpyDefault"
      }
    def checkSide(e: Expr[Pre], wantDevice: Boolean, kind: BigInt): Unit = {
      val wrong =
        if (wantDevice)
          host(e)
        else
          device(e)
      if (wrong)
        throw CudaWrongMemoryKind(
          e,
          s"With ${kindName(kind)}, this should point to ${if (wantDevice)
              "device"
            else
              "host"} memory, but it points to ${if (wantDevice)
              "host"
            else
              "device"} memory.",
        )
    }
    def walk(n: Node[Pre]): Unit =
      n match {
        case _: Assert[Pre] | _: Assume[Pre] | _: Inhale[Pre] | _: Exhale[Pre] |
            _: Refute[Pre] | _: Fold[Pre] | _: Unfold[Pre] |
            _: LoopContract[Pre] =>
        case AddrOf(l: CPPLocal[Pre]) if isConstantMemory(l) =>
        case l: CPPLocal[Pre] if l.ref.exists(cudaConstantTables.contains) =>
          throw CudaDeviceMemoryOnHost(l)
        case l: CPPLocal[Pre]
            if isConstantMemory(l) && !cudaConstants(l.ref.get).isArray =>
          throw CudaDeviceMemoryOnHost(l)
        // Taking the address of an element does not access it
        case AddrOf(AmbiguousSubscript(base, idx)) =>
          walk(base)
          walk(idx)
        case AmbiguousSubscript(base, _) if device(base) =>
          throw CudaDeviceMemoryOnHost(n.asInstanceOf[Expr[Pre]])
        case DerefPointer(p) if device(p) =>
          throw CudaDeviceMemoryOnHost(n.asInstanceOf[Expr[Pre]])
        case launch: CPPCudaKernelLaunch[Pre] =>
          launch.args.foreach { a =>
            if (launch.hostFunction && isPointer(a) && device(a))
              throw CudaDeviceMemoryOnHost(a)
            if (!launch.hostFunction && isPointer(a) && host(a))
              throw CudaHostMemoryToKernel(a)
            walk(a)
          }
        case CPPInvocation(
              CPPLocal("cudaMemcpy" | "cudaMemcpyAsync", _),
              Seq(dst, src, bytes, kind, rest @ _*),
              _,
              _,
            ) =>
          rest.foreach(walk)
          // The kind, also through a local that is only assigned one literal
          val kindValue: Option[BigInt] =
            stripCasts(kind) match {
              case CIntegerValue(k, _) => Some(k)
              case l: CPPLocal[Pre] =>
                val values = l.ref.toSeq.flatMap(r =>
                  assignments.collect { case (`r`, v) => stripCasts(v) }
                )
                values match {
                  case vs if vs.nonEmpty && vs.forall {
                        case CIntegerValue(_, _) => true
                        case _ => false
                      } && vs.map(_.asInstanceOf[CIntegerValue[Pre]].value).distinct.size == 1 =>
                    Some(vs.head.asInstanceOf[CIntegerValue[Pre]].value)
                  case _ => None
                }
              case _ => None
            }
          kindValue.map(CIntegerValue[Pre](_, kind.t)(kind.o))
            .getOrElse(kind) match {
            case CIntegerValue(k, _) if 0 <= k && k <= 3 =>
              checkSide(dst, k == 1 || k == 3, k)
              checkSide(src, k == 2 || k == 3, k)
            case _ =>
          }
          Seq(dst, src, bytes, kind).foreach(walk)
        // A call of a function defined in this program: a pointer to device
        // memory may only go to a parameter declared `/*@ device @*/`, and the
        // other way around. (The CUDA runtime functions only have a
        // declaration; they are checked above.)
        case inv @ CPPInvocation(_, args, _, _)
            if definitionOf(inv.ref).isDefined =>
          val definition = definitionOf(inv.ref).get
          if (runsOnHost(definition))
            CPP.paramsFromDeclarator(definition.declarator).zip(args).foreach {
              case (param, arg) if isPointer(arg) =>
                val paramDevice = param.specifiers
                  .exists(_.isInstanceOf[CPPDevice[Pre]])
                if (paramDevice && host(arg))
                  throw CudaWrongMemoryKind(
                    arg,
                    "This parameter is declared `/*@ device @*/`, but this points to host memory.",
                  )
                if (!paramDevice && device(arg))
                  throw CudaWrongMemoryKind(
                    arg,
                    "This points to device memory, but the parameter is not declared `/*@ device @*/`.",
                  )
              case _ =>
            }
          inv.subnodes.foreach(walk)
        case CPPInvocation(
              CPPLocal("cudaMemset" | "cudaMemsetAsync", _),
              Seq(p, _*),
              _,
              _,
            ) if host(p) =>
          throw CudaWrongMemoryKind(
            p,
            "cudaMemset sets device memory, but this points to host memory.",
          )
        case CPPInvocation(
              CPPLocal("cudaFree" | "cudaFreeAsync", _),
              p +: _,
              _,
              _,
            ) if host(p) =>
          throw CudaWrongMemoryKind(
            p,
            "cudaFree frees device memory, but this points to host memory.",
          )
        case CPPInvocation(CPPLocal("memset", _), p +: _, _, _) if device(p) =>
          throw CudaWrongMemoryKind(
            p,
            "memset sets host memory, but this points to device memory; use cudaMemset.",
          )
        case CPPInvocation(CPPLocal("memcpy", _), Seq(dst, src, _), _, _)
            if device(dst) || device(src) =>
          throw CudaWrongMemoryKind(
            n.asInstanceOf[Expr[Pre]],
            "memcpy copies host memory, but this points to device memory; use cudaMemcpy.",
          )
        case CPPInvocation(CPPLocal("cudaFreeHost", _), Seq(p), _, _)
            if device(p) =>
          throw CudaWrongMemoryKind(
            p,
            "cudaFreeHost frees host memory, but this points to device memory; use cudaFree.",
          )
        case CPPInvocation(CPPLocal("__vercors_free", _), Seq(p), _, _)
            if device(p) =>
          throw CudaWrongMemoryKind(
            p,
            "free frees host memory, but this points to device memory; use cudaFree.",
          )
        case CPPInvocation(CPPLocal("__vercors_free", _), Seq(p), _, _)
            if pinned(p) =>
          throw CudaWrongMemoryKind(
            p,
            "This memory was not allocated with malloc; use cudaFreeHost, or cudaFree for managed memory.",
          )
        case other => other.subnodes.foreach(walk)
      }
    walk(func.body)
  }

  /** The type without `unique<i>`, which does not change its size. */
  private def withoutUnique(t: Type[Pre]): Type[Pre] =
    CPP.unwrappedType(t) match {
      case TUnique(inner, _) => withoutUnique(inner)
      case other => other
    }

  private def isUnique(t: Type[Pre]): Boolean =
    CPP.unwrappedType(t).isInstanceOf[TUnique[Pre]]

  /** The type of a parameter for pointers to `element`. (The type of `&x` for a
    * local x has the specifiers of x as element type.)
    */
  private def pointerParameter(element: Type[Pre]): Type[Post] =
    CPP.unwrappedType(element) match {
      case TUnique(inner, id) =>
        TPointer(TUnique(rw.dispatch(CPP.unwrappedType(inner)), id), None)
      case other => TPointer(rw.dispatch(other), None)
    }

  private def sameType(a: Type[Pre], b: Type[Pre]): Boolean =
    withoutUnique(a) == withoutUnique(b) && numberSize(a) == numberSize(b)

  /** The size of the numbers that a type is, points to or has as elements. All
    * integer types are equal otherwise: int and long long too.
    */
  private def numberSize(t: Type[Pre]): Option[TypeSize] =
    withoutUnique(t) match {
      case int: TCInt[Pre] => Some(int.storedBits)
      case float: FloatType[Pre] => Some(float.bits)
      case CPPTArray(_, element) => numberSize(element)
      case other => other.asPointer.flatMap(p => numberSize(p.element))
    }

  private def isInt(t: Type[Pre]): Boolean =
    CPP.unwrappedType(t) match {
      case _: TCInt[Pre] | _: TInt[Pre] | _: TChar[Pre] => true
      case _ => false
    }

  private def isFloat(t: Type[Pre]): Boolean =
    CPP.unwrappedType(t) match {
      case _: FloatType[Pre] => true
      case _ => false
    }

  /** C-style casts. `(T*) malloc(n * sizeof(T))` allocates n elements, as in
    * the C frontend. Another size is divided by sizeof(T), as for cudaMalloc.
    */
  def cast(c: CPPCast[Pre]): Expr[Post] = {
    implicit val o: Origin = c.o
    val target = CPP.unwrappedType(c.castType)
    // An element of a pointer with a unique element type is an ordinary number
    def number(t: Type[Pre]): Type[Pre] = withoutUnique(CPP.unwrappedType(t))
    (c.expr, target) match {
      case (
            inv @ CPPInvocation(
              CPPLocal("__vercors_malloc", Seq()),
              Seq(arg),
              Nil,
              Nil,
            ),
            TPointer(element, _),
          ) =>
        val size = elementCount(arg, element, throw CPPUnsupportedMalloc(c))
        NewPointer[Post](rw.dispatch(element), size, None)(CPPMallocFailed(inv))
      case (_: Null[Pre], _: TPointer[Pre]) => rw.dispatch(c.expr)
      // The literal 0 is a null pointer
      case (CIntegerValue(v, _), _: TPointer[Pre]) if v == 0 => Null[Post]()
      // threadIdx.x and the like are unsigned, so this is not the same type
      case (e, _) if isInt(target) && e.collectFirst {
            case acc: CPPClassMethodOrFieldAccess[Pre]
                if acc.ref.exists(_.isInstanceOf[RefCudaVecDim[Pre]]) =>
              acc
          }.isDefined && isInt(number(e.t)) =>
        Cast(rw.dispatch(e), TypeValue(rw.dispatch(target)))
      // All types of integers are equal, also when their sizes or signs differ
      case (e, target: TCInt[Pre]) if (number(e.t) match {
            case t: TCInt[Pre] =>
              t.signed != target.signed || t.storedBits != target.storedBits
            case _ => false
          }) =>
        Cast(rw.dispatch(e), TypeValue(rw.dispatch(target)))
      case (e, _) if sameType(e.t, c.castType) => rw.dispatch(e)
      // The memory would count twice: as ints and as long longs
      case (e, TPointer(tElement, _))
          if CPP.unwrappedType(e.t).asPointer.exists(p =>
            isFloat(withoutUnique(p.element)) ==
              isFloat(withoutUnique(tElement)) &&
              numberSize(p.element).isDefined &&
              numberSize(tElement).isDefined &&
              numberSize(p.element) != numberSize(tElement)
          ) =>
        throw PointerElementSizes(c)
      case (e, _) if isInt(number(e.t)) && isInt(target) =>
        Cast(rw.dispatch(e), TypeValue(rw.dispatch(target)))
      case (e, _)
          if (isFloat(target) &&
            (isInt(number(e.t)) || isFloat(number(e.t)))) ||
            (isInt(target) && isFloat(number(e.t))) =>
        CastFloat[Post](rw.dispatch(e), rw.dispatch(target))
      case (e, TPointer(tElement, _))
          if CPP.unwrappedType(e.t).asPointer.isDefined =>
        val eElement = CPP.unwrappedType(e.t).asPointer.get.element
        PointerCast(
          rw.dispatch(e),
          rw.dispatch(target),
          rw.c.sizeOf(eElement, o),
          rw.c.sizeOf(tElement, o),
        )
      case _ => throw CPPUnsupportedCast(c)
    }
  }

  // The names of the fields whose address may be taken; None: of any field
  private var cppAddressedFields: Option[Set[String]] = None
  private var cppFieldHeaps: Int = 0

  private def findAddressedFields(cppUnit: CPPTranslationUnit[Pre]): Unit = {
    def isStruct(t: Type[Pre]): Boolean =
      CPP.unwrappedType(t).asPointer
        .exists(p => CPP.unwrappedType(p.element).isInstanceOf[CPPTClass[Pre]])
    def isVoid(t: Type[Pre]): Boolean =
      CPP.unwrappedType(t).asPointer
        .exists(p => CPP.unwrappedType(p.element) == TVoid[Pre]())
    val fields = mutable.Set[String]()
    var casts = false
    def addressed(e: Expr[Pre]): Unit =
      e match {
        case CPPClassMethodOrFieldAccess(_, name) => fields += name
        case InlinePattern(inner, _, _) => addressed(inner)
        case _ =>
      }
    cppUnit.foreach {
      case AddrOf(e) => addressed(e)
      // (T*) malloc(..) is new memory with elements of type T
      case CPPCast(CPPInvocation(CPPLocal("__vercors_malloc", _), _, _, _), t)
          if CPP.unwrappedType(t).asPointer.isDefined =>
      // A pointer to a struct as a pointer to its first field, or the reverse
      case CPPCast(e, t)
          if CPP.unwrappedType(t).asPointer.isDefined &&
            CPP.unwrappedType(e.t).asPointer.isDefined && !isVoid(t) &&
            (isStruct(t) != isStruct(stripCasts(e).t) ||
              (!isVoid(e.t) && isStruct(t) != isStruct(e.t))) =>
        casts = true
      case _ =>
    }
    cppAddressedFields = Option.when(!casts)(fields.toSet)
  }

  /** A field of a struct is a location that a pointer may point to, so it is in
    * the same heap as all other memory of its type. When its address is not
    * taken, it gets a heap of its own (a `unique` number that no pointer has).
    * This only helps the backend: it does not have to find out that p[i].x is
    * another location than q[j].y.
    */
  private def ownHeap(name: String, t: Type[Pre])(
      implicit o: Origin
  ): Option[Unique[Post]] = {
    val simple =
      CPP.unwrappedType(t) match {
        case _: IntType[Pre] | _: FloatType[Pre] | TBool() => true
        case _ => false
      }
    Option.when(simple && cppAddressedFields.exists(!_.contains(name))) {
      cppFieldHeaps += 1
      Unique[Post](BigInt(1000000) + cppFieldHeaps)
    }
  }

  private def inlineArray(
      t: Type[Pre]
  )(implicit o: Origin): Option[InlineArray[Post]] =
    CPP.unwrappedType(t) match {
      case CPPTArray(size, element) =>
        val simple =
          CPP.unwrappedType(withoutUnique(element)) match {
            case _: IntType[Pre] | _: FloatType[Pre] | TBool() => true
            case _ => false
          }
        Some(InlineArray[Post](
          size.flatMap(isConstantInt).filter(n => simple && n > 0)
        ))
      case _ => None
    }

  /** A struct or class becomes a class with value semantics, as a C struct
    * does. Member access is not relevant for verification.
    */
  private def rewriteClass(decl: CPPGlobalDeclaration[Pre]): Unit = {
    decl.drop()
    val defn = CPP.classDefinition(decl).get
    cppClassesByName(defn.name) = decl
    implicit val o: Origin = defn.o
    val fieldTypes = defn.members.map { field =>
      field.specs.collectFirst { case CPPSpecificationType(t) => t }.get
    }
    val fields =
      rw.classDeclarations.collect {
        defn.members.zip(fieldTypes).foreach { case (field, t) =>
          field.drop()
          val name = CPP.nameFromDeclarator(field.declarator)
          cppClassFieldSuccessor(field) = rw.classDeclarations.declare(
            new InstanceField[Post](
              rw.dispatch(t),
              ownHeap(name, t).toSeq ++ inlineArray(t),
            )(field.o.where(name = name))
          )
        }
      }._1
    cppClassSuccessor(decl) = rw.globalDeclarations.declare(
      new ByValueClass[Post](
        Seq(),
        fields,
        false,
        rw.c.sizeOf(CPPTClass[Pre](decl.ref), o),
        fieldTypes.map(t => rw.c.sizeOf(t, o)),
      )(o.where(name = defn.name))
    )
  }

  private def isConstructorCall(inv: CPPInvocation[Pre]): Boolean =
    inv.ref match {
      case Some(RefCPPFunctionDefinition(f)) =>
        f.specs.exists {
          case m: CPPMemberOf[Pre] => m.isConstructor
          case _ => false
        }
      case _ => false
    }

  def classType(t: CPPTClass[Pre]): Type[Post] =
    TByValueClass[Post](
      new LazyRef[Post, Class[Post]](cppClassSuccessor(t.ref.decl)),
      Seq(),
    )(t.o)

  /** Locals of a struct or class type live on the heap, so that their fields
    * can be accessed with permissions, as for C structs.
    */
  private def rewriteClassLocalDecl(
      decl: CPPLocalDeclaration[Pre],
      t: CPPTClass[Pre],
  ): Statement[Post] = {
    val init = decl.decl.inits.head
    val info = CPP.getDeclaratorInfo(init.decl)
    implicit val o: Origin = init.o
    val v =
      new LocalHeapVariable[Post](TNonNullPointer(classType(t), None))(
        o.where(name = info.name)
      )
    cppLocalHeapNameSuccessor(RefCPPLocalDeclaration(decl, 0)) = v
    val className = CPP.classDefinition(t.ref.decl).get.name
    init.init match {
      // `P p;` calls the default constructor, if there is one
      case None if cppDefaultConstructors.contains(className) =>
        Block(Seq(
          HeapLocalDecl(v),
          Eval(
            ProcedureInvocation[Post](
              cppFunctionSuccessor.ref(cppDefaultConstructors(className)),
              Seq(HeapLocal[Post](v.ref)),
              Nil,
              Nil,
              Nil,
              Nil,
            )(PanicBlame("TODO: blame for the default constructor of a local"))
          ),
        ))
      case None => HeapLocalDecl(v)
      // `P p(args)` and `P p = P(args)` call the constructor on the new object
      case Some(inv @ CPPInvocation(_, args, givenMap, yields))
          if isConstructorCall(inv) =>
        val ctor = inv.ref.get.asInstanceOf[RefCPPFunctionDefinition[Pre]].decl
        Block(Seq(
          HeapLocalDecl(v),
          Eval(
            ProcedureInvocation[Post](
              cppFunctionSuccessor.ref(ctor),
              HeapLocal[Post](v.ref) +: args.map(rw.dispatch),
              Nil,
              Nil,
              givenMap.map { case (Ref(gv), e) =>
                (rw.succ(gv), rw.dispatch(e))
              },
              yields.map { case (e, Ref(yv)) => (rw.dispatch(e), rw.succ(yv)) },
            )(MemberCallBlame(inv, inv.blame))
          ),
        ))
      case Some(value) =>
        Block(Seq(
          HeapLocalDecl(v),
          Assign(
            v.get(PanicBlame(
              "Dereferencing a freshly declared struct should never fail"
            )),
            rw.dispatch(value),
          )(AssignLocalOk),
        ))
    }
  }

  /** Translates a CUDA kernel into a language-neutral [[GpuKernel]], which is
    * encoded by [[vct.rewrite.EncodeGpuKernels]].
    */
  private def rewriteCudaKernel(
      func: CPPFunctionDefinition[Pre],
      kernel: CPPCudaKernel[Pre],
  ): Unit = {
    func.drop()
    val info = CPP.getDeclaratorInfo(func.declarator)
    val namedO = func.o.where(name = info.name)
    val kernelDim =
      func.specs.collectFirst { case d: CPPGpuKernelDim[Pre] => d } match {
        case None => throw CudaMissingKernelDim(kernel)
        case Some(d) if d.dim < 1 || d.dim > 3 => throw CudaWrongKernelDim(d)
        case Some(d) => d.dim.toInt
      }
    func.specs.foreach {
      case CPPSpecificationType(TVoid() | CPPPrimitiveType(Seq(CPPVoid()))) =>
      case _: CPPSpecificationType[Pre] => throw CudaKernelNotVoid(func)
      case _ =>
    }

    checkConstantsRead(func)
    cudaDynamicSharedMem.clear()
    cudaSharedMem.clear()
    cudaSharedVars.clear()
    cudaGlobalMem.clear()
    // Pointer and array parameters point to global memory
    info.params.get.foreach { p =>
      CPP.unwrappedType(
        CPP.typeOrReturnTypeFromDeclarator(p.specifiers, p.declarator)
      ) match {
        case _: TPointer[Pre] | _: CPPTArray[Pre] =>
          cudaGlobalMem += RefCPPParam(p)
        case _ =>
      }
    }
    val constants = constantsOf(func).map(l =>
      cudaConstants(l.ref.get) -> new Variable[Post](
        cudaConstants(l.ref.get).address.returnType
      )(l.o.where(name = l.name))
    )
    val kernelSucc =
      kernelConstants.having(constants.toMap) {
        currentCudaKernel.having(kernel) {
          val params =
            rw.variables.collect { info.params.get.foreach(rw.dispatch) }._1 ++
              constants.map(_._2)
          val (sharedMemory, body) = collectSharedMemory(func.body)
          val contract = func.contract.rewrite(
            requires = {
              // \old in the precondition of a kernel refers to the state at
              // kernel launch, which is the current state.
              rw.c.inRequiresOfKernel = true
              try { rw.dispatch(func.contract.requires) }
              finally { rw.c.inRequiresOfKernel = false }
            },
            contextEverywhere = {
              implicit val o: Origin = func.contract.contextEverywhere.o
              val panic = PanicBlame("Constant memory has a fixed size.")
              constants.map { case (memory, v) =>
                (PointerBlockLength[Post](v.get)(panic) ===
                  const[Post](memory.length)) &&
                (PointerBlockOffset[Post](v.get)(panic) === const[Post](0))
              }.foldRight(rw.dispatch(func.contract.contextEverywhere))(_ &* _)
            },
          )
          // The host continues after a launch, and uses the postcondition of the
          // kernel before the kernel is done. That is only sound when the kernel
          // terminates, so for launched kernels this is checked: a loop in the
          // kernel needs a decreases clause.
          val kernelContract =
            if (cudaLaunched.contains(func))
              terminating(contract)
            else
              contract
          rw.labelDecls.scope {
            new GpuKernel[Post](
              params = params,
              sharedMemory = sharedMemory,
              body = Some {
                // A launch always gives the address of the constant memory, that
                // the functions the kernel calls use
                implicit val o: Origin = func.body.o
                val same = constants.map { case (memory, v) =>
                  Inhale[Post](v.get === constantFunction(memory))
                }
                if (same.isEmpty)
                  withAssignedParams(func, rw.dispatch(body))
                else
                  Block[Post](
                    same :+ withAssignedParams(func, rw.dispatch(body))
                  )
              },
              contract = kernelContract,
              extractBody = func.specs
                .exists(_.isInstanceOf[CPPGpuExtractBody[Pre]]),
              kernelDim = kernelDim,
            )(CudaKernelBlame(kernel, func.blame))(namedO)
          }
        }
      }
    cppKernelSuccessor(func) = rw.globalDeclarations.declare(kernelSucc)
  }

  /** The statements at the top level of a function body. */
  private def topLevelStatements(body: Statement[Pre]): Seq[Statement[Pre]] =
    body match {
      case Scope(_, inner) => topLevelStatements(inner)
      case CPPLifetimeScope(inner) => topLevelStatements(inner)
      case Block(stats) => stats
      case _ => Nil
    }

  /** Removes the `__shared__` declarations at the top level of a kernel body,
    * and returns them as shared memory of the kernel.
    */
  private def collectSharedMemory(
      body: Statement[Pre]
  ): (Seq[GpuSharedMemory[Post]], Statement[Pre]) = {
    def sharedDecl(s: Statement[Pre]): Option[CPPLocalDeclaration[Pre]] =
      s match {
        case CPPDeclarationStatement(decl)
            if decl.decl.specs.exists(_.isInstanceOf[CPPGpuShared[Pre]]) =>
          Some(decl)
        case Block(Seq(inner)) => sharedDecl(inner)
        case _ => None
      }

    val stats = topLevelStatements(body)
    // Shared memory is per block, wherever it is declared in the body: the
    // declarations nested deeper (e.g. in a loop body, as in the CUDA samples'
    // matrixMul) are shared memory too, and their declaration statements
    // become empty (rewriteLocalDecl)
    val nested = body.collect {
      case CPPDeclarationStatement(decl)
          if decl.decl.specs.exists(_.isInstanceOf[CPPGpuShared[Pre]]) &&
            !stats.exists(sharedDecl(_).contains(decl)) =>
        decl
    }
    val shared = (stats.flatMap(sharedDecl) ++ nested).map(sharedMemory)
    def filter(s: Statement[Pre]): Statement[Pre] =
      s match {
        case scope @ Scope(locals, inner) =>
          Scope(locals, filter(inner))(scope.o)
        case scope @ CPPLifetimeScope(inner) =>
          CPPLifetimeScope(filter(inner))(scope.o)
        case b @ Block(stats) => Block(stats.filter(sharedDecl(_).isEmpty))(b.o)
        case other => other
      }
    val filtered = filter(body)
    (shared, filtered)
  }

  private def sharedMemory(
      decl: CPPLocalDeclaration[Pre]
  ): GpuSharedMemory[Post] = {
    decl.drop()
    val init = decl.decl.inits.head
    if (init.init.isDefined)
      throw CudaWrongSharedMemory(decl)
    val name = CPP.getDeclaratorInfo(init.decl).name
    val extern = decl.decl.specs.exists(_.isInstanceOf[CPPExtern[Pre]])
    val ref = RefCPPLocalDeclaration(decl, 0)
    cudaSharedMem += ref
    implicit val o: Origin = init.o.where(name = name)
    // T s[n][m]: a multi-dimensional array, as in the C frontend
    def dims(t: Type[Pre]): (Type[Pre], Seq[Option[Expr[Pre]]]) =
      t match {
        case CPPTArray(size, inner) =>
          val (element, rest) = dims(inner)
          (element, size +: rest)
        case other => (other, Nil)
      }
    decl.decl.specs.collectFirst { case CPPSpecificationType(t) => t } match {
      case Some(cta @ CPPTArray(_, _))
          if dims(cta)._2.size > 1 && !extern &&
            dims(cta)._2.forall(_.isDefined) =>
        val (element, sizes) = dims(cta)
        val elementType = rw.dispatch(element)
        val v =
          new Variable[Post](TNonNullPointerArray(
            elementType,
            sizes.map(s => Some(rw.dispatch(s.get))),
            None,
          ))
        cppNameSuccessor(ref) = v
        GpuStaticSharedMemory(
          v,
          NewPointerArray[Post](
            elementType,
            sizes.map(s => rw.dispatch(s.get)),
            None,
          )(cta.blame),
          sharedElementBytes(element),
        )
      case Some(cta @ CPPTArray(size, inner)) =>
        val elementType = rw.dispatch(inner)
        val v = new Variable[Post](TNonNullPointer(elementType, None))
        cppNameSuccessor(ref) = v
        (extern, size) match {
          case (true, None) =>
            cudaDynamicSharedMem += ref
            GpuDynamicSharedMemory(v, sharedElementBytes(inner))
          case (false, Some(size)) =>
            GpuStaticSharedMemory(
              v,
              NewNonNullPointer[Post](elementType, rw.dispatch(size), None)(
                cta.blame
              ),
              sharedElementBytes(inner),
            )
          case _ => throw CudaWrongSharedMemory(decl)
        }
      // __shared__ T x; is memory with one element
      case Some(t)
          if !extern && !isClass(t) &&
            CPP.getDeclaratorInfo(init.decl).params.isEmpty &&
            CPP.unwrappedType(t).asPointer.isEmpty =>
        val elementType = rw.dispatch(t)
        val v = new Variable[Post](TNonNullPointer(elementType, None))
        cppNameSuccessor(ref) = v
        cudaSharedVars += ref
        GpuStaticSharedMemory(
          v,
          NewNonNullPointer[Post](elementType, const[Post](1), None)(PanicBlame(
            "The size is positive."
          )),
          sharedElementBytes(t),
        )
      case _ => throw CudaWrongSharedMemory(decl)
    }
  }

  def cudaDeref(dim: RefCudaVecDim[Pre])(implicit o: Origin): Expr[Post] = {
    if (!inCudaKernel && !inDeviceFunction)
      throw CudaIndexOutsideKernel(o)
    val d =
      dim match {
        case RefCudaVecX(_) => 0
        case RefCudaVecY(_) => 1
        case RefCudaVecZ(_) => 2
      }
    dim.vec match {
      case RefCudaThreadIdx() => GpuThreadIdx[Post](d, cudaInt())
      case RefCudaBlockIdx() => GpuBlockIdx[Post](d, cudaInt())
      case RefCudaBlockDim() => GpuBlockDim[Post](d, cudaInt())
      case RefCudaGridDim() => GpuGridDim[Post](d, cudaInt())
    }
  }

  def sharedSize(shared: SharedMemSize[Pre]): Expr[Post] =
    shared.pointer match {
      case local: CPPLocal[Pre]
          if local.ref.exists(cudaDynamicSharedMem.contains) =>
        GpuSharedMemSize[Post](cppNameSuccessor.ref(local.ref.get), cudaInt())(
          shared.o
        )
      case _ => throw CudaNotDynamicSharedMem(shared)
    }

  /** The variables whose permissions are redistributed by `barrier`: those in
    * its contract that are not both required and ensured.
    */
  private def redistributedNames(
      barrier: GpgpuBarrier[Pre]
  ): Set[CPPNameTarget[Pre]] = {
    def names(e: Expr[Pre]): Seq[CPPNameTarget[Pre]] =
      e match {
        case l: CPPLocal[Pre] => l.ref.toSeq
        case PointerAdd(l, _) => names(l)
        case AmbiguousSubscript(inner, _) => names(inner)
        case AmbiguousPlus(l, _) => names(l)
        case AddrOf(inner) => names(inner)
        case InlinePattern(inner, _, _) => names(inner)
        case _ => throw CudaUnsupportedBarrierPermission(e)
      }
    def locNames(loc: Location[Pre]): Seq[CPPNameTarget[Pre]] =
      loc match {
        case ArrayLocation(arr, _) => names(arr)
        case PointerLocation(p) => names(p)
        case AmbiguousLocation(e) => names(e)
        case _ => throw CudaUnsupportedBarrierPermission(loc)
      }
    def scan(n: Node[Pre]): Seq[CPPNameTarget[Pre]] =
      n match {
        case e: Expr[Pre] if e.t != TResource[Pre]() => Nil
        case Perm(loc, _) => locNames(loc)
        case PointsTo(loc, _, _) => locNames(loc)
        case CurPerm(loc) => locNames(loc)
        case PermPointer(p, _, _) => names(p)
        case PermPointerIndex(p, _, _) => names(p)
        case other => other.subnodes.flatMap(scan)
      }
    rw.c
      .getNonContext(unfoldStar(barrier.requires), unfoldStar(barrier.ensures))
      .flatMap(scan).toSet ++ scan(barrier.kernelInvariant)
  }

  def gpuBarrier(barrier: GpgpuBarrier[Pre]): Statement[Post] = {
    var globalFence = false
    var localFence = false
    barrier.specifiers.foreach {
      case GpuLocalMemoryFence() => localFence = true
      case GpuGlobalMemoryFence() => globalFence = true
      case GpuZeroMemoryFence(_) =>
    }
    if (!globalFence || !localFence) {
      val redist = redistributedNames(barrier)
      if (!globalFence)
        redist.intersect(cudaGlobalMem.toSet).foreach(v =>
          throw CudaRedistributingBarrier(v, barrier, global = true)
        )
      if (!localFence)
        redist.intersect(cudaSharedMem.toSet).foreach(v =>
          throw CudaRedistributingBarrier(v, barrier, global = false)
        )
    }
    GpgpuBarrier[Post](
      rw.dispatch(barrier.requires),
      rw.dispatch(barrier.ensures),
      rw.dispatch(barrier.kernelInvariant),
      barrier.specifiers.map(rw.dispatch),
    )(barrier.blame)(barrier.o)
  }

  /** `cudaLaunchHostFunc(stream, f, arg)`: the host calls f(arg) when the work
    * that the stream got before is done, and later work of the stream waits for
    * it. So it is work like that of a kernel, that is specified by the contract
    * of f. In f, no functions of CUDA can be called.
    */
  private def cudaHostFunction(
      launch: CPPCudaKernelLaunch[Pre]
  )(implicit o: Origin): Expr[Post] = {
    val func =
      launch.kernel match {
        case local: CPPLocal[Pre] =>
          definitionOf(local.ref.collect { case t: CPPInvocationTarget[Pre] =>
            t
          }).getOrElse(throw CudaNotAHostFunction(launch))
        case _ => throw CudaNotAHostFunction(launch)
      }
    if (func.specs.exists(_.isInstanceOf[CPPCudaKernel[Pre]]))
      throw CudaNotAHostFunction(launch)
    checkNoCuda(func, mutable.Set())
    val stream = rw.dispatch(launch.stream.get)
    StreamInvocation[Post](
      stream,
      cudaRecordedViews(launch, stream),
      ProcedureInvocation[Post](
        cppFunctionSuccessor.ref(func),
        launch.args.map(rw.dispatch),
        Nil,
        Nil,
        launch.givenArgs.map { case (Ref(v), e) =>
          (rw.succ(v), rw.dispatch(e))
        },
        launch.yields.map { case (e, Ref(v)) => (rw.dispatch(e), rw.succ(v)) },
      )(launch.blame),
    )
  }

  private def checkNoCuda(
      func: CPPFunctionDefinition[Pre],
      seen: mutable.Set[CPPFunctionDefinition[Pre]],
  ): Unit =
    if (seen.add(func))
      func.body.foreach {
        case launch: CPPCudaKernelLaunch[Pre] =>
          throw CudaInHostFunction(launch)
        case inv @ CPPInvocation(CPPLocal(name, _), _, _, _)
            if name.startsWith("cuda") =>
          throw CudaInHostFunction(inv)
        case inv: CPPInvocation[Pre] =>
          definitionOf(inv.ref).foreach(checkNoCuda(_, seen))
        case _ =>
      }

  def cudaKernelLaunch(launch: CPPCudaKernelLaunch[Pre]): Expr[Post] = {
    implicit val o: Origin = launch.o
    if (launch.hostFunction)
      return cudaLaunchWork(
        launch,
        launch.stream.map(rw.dispatch(_)),
        cudaHostFunction(launch),
      )
    val one = c_const[Post](1)
    val func =
      launch.kernel match {
        case local: CPPLocal[Pre] =>
          local.ref match {
            case Some(RefCPPFunctionDefinition(func))
                if func.specs.exists(_.isInstanceOf[CPPCudaKernel[Pre]]) =>
              func
            case _ => throw CudaLaunchNotAKernel(launch)
          }
        case _ => throw CudaLaunchNotAKernel(launch)
      }
    val (shared, _) = collectSharedMemoryTypes(func.body)
    val sharedSizes =
      shared match {
        case Nil => Nil
        case Seq(elementType) =>
          launch.sharedMemBytes match {
            case None => Seq(c_const[Post](0))
            case Some(bytes) =>
              // `n * sizeof(T)` is n elements; otherwise divide by the size
              Seq(elementCountOpt(bytes, elementType).getOrElse(
                TruncDiv[Post](
                  rw.dispatch(bytes),
                  rw.c.sizeOf(elementType, launch.o),
                )(CudaSharedMemSizeBlame(launch, elementType))
              ))
          }
        case _ => throw CudaMultipleDynamicSharedMemory(launch)
      }
    // A dimension is either an integer (the x dimension) or a dim3
    checkNoAssignment(Seq(launch.blocks, launch.threads) ++ launch.stream.toSeq)
    def dims(e: Expr[Pre]): Seq[Expr[Post]] =
      CPP.unwrappedType(e.t) match {
        case CPPTClass(Ref(decl)) =>
          val value = rw.dispatch(e)
          Seq("x", "y", "z").map { name =>
            val field = CPP.findClassField(decl, name)
              .getOrElse(throw CudaWrongLaunchDimension(e))
            Deref[Post](value, cppClassFieldSuccessor.ref(field.decl))(
              LaunchDimensionBlame(launch)
            )
          }
        case _ => Seq(rw.dispatch(e), one, one)
      }
    val stream =
      launch.stream match {
        case Some(s) => Some(rw.dispatch(s))
        case None => Option.when(cudaUsesStreams)(c_const[Post](0))
      }
    val run =
      GpuKernelLaunch[Post](
        cppKernelSuccessor.ref(func),
        gridDims = dims(launch.blocks),
        blockDims = dims(launch.threads),
        args =
          launch.args.map(rw.dispatch) ++
            constantsOf(func)
              .map(l => constantAddress(cudaConstants(l.ref.get))),
        sharedSizes = sharedSizes,
        givenArgs = launch.givenArgs.map { case (Ref(v), e) =>
          (rw.succ(v), rw.dispatch(e))
        },
        yields = launch.yields.map { case (e, Ref(v)) =>
          (rw.dispatch(e), rw.succ(v))
        },
        stream = stream,
        streamSources =
          stream.toSeq.flatMap(cudaRecordedViews(launch, _)) ++
            (if (stream.isDefined && streamKey(launch.stream) == DefaultStream)
               blockingStreamViews(launch).map(_._2)
             else
               Nil),
      )(launch.blame)
    cudaLaunchWork(launch, stream, run)
  }

  private def cudaLaunchWork(
      launch: CPPCudaKernelLaunch[Pre],
      stream: Option[Expr[Post]],
      run: Expr[Post],
  )(implicit o: Origin): Expr[Post] = {
    // Decision: a launch may fail (no device, too many resources, ...); then
    // the kernel does not run, and the error is left behind for
    // cudaGetLastError and friends (see cudaErrorVar). Under
    // cuda_assume_launch_succeeds() it always runs.
    val use =
      earlyForWork(launch, launch.stream, Nil) ++
        stream.flatMap(cudaUseStream(launch, _, launch.blame))
    if (cudaErrorVar.isEmpty)
      return if (launch.hostFunction)
        With[Post](Block(use :+ Eval(run)), cudaStatus())
      else if (use.isEmpty)
        run
      else
        With[Post](Block(use), run)
    val err = cudaErrorVar.top
    val status = new Variable[Post](cudaInt())(o.where(name = "launch_status"))
    With(
      Block(
        use ++ Seq(
          LocalDecl(status),
          assignLocal(
            status.get,
            // No work runs after an earlier copy failed on the GPU
            cudaStatusAfterError(
              cudaHelperCall(launch, "__vercors_cuda_launch_status")
            ),
          ),
          Branch[Post](Seq[(Expr[Post], Statement[Post])](
            (status.get === const[Post](0), Eval(run)),
            (tt, assignLocal(err.get, status.get)),
          ))(LangCPPToCol.cudaRuntimeBranch(o)),
        )
      ),
      if (launch.hostFunction)
        status.get
      else
        Void(),
    )
  }

  /** The element types of the `extern __shared__` arrays of a kernel body. */
  private def collectSharedMemoryTypes(
      body: Statement[Pre]
  ): (Seq[Type[Pre]], Unit) = {
    val stats = topLevelStatements(body)
    def unwrap(s: Statement[Pre]): Option[CPPLocalDeclaration[Pre]] =
      s match {
        case CPPDeclarationStatement(decl) => Some(decl)
        case Block(Seq(inner)) => unwrap(inner)
        case _ => None
      }
    (
      stats.flatMap(unwrap).filter(d =>
        d.decl.specs.exists(_.isInstanceOf[CPPGpuShared[Pre]]) &&
          d.decl.specs.exists(_.isInstanceOf[CPPExtern[Pre]])
      ).flatMap(_.decl.specs.collectFirst {
        case CPPSpecificationType(CPPTArray(None, inner)) => inner
      }),
      (),
    )
  }

  def arrayType(t: CPPTArray[Pre]): Type[Post] = {
    // TODO: we should not use pointer here
    TPointer(rw.dispatch(t.innerType), None)
  }
}
