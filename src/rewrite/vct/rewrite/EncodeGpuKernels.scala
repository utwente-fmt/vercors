package vct.rewrite

import com.typesafe.scalalogging.LazyLogging
import hre.util.ScopedStack
import vct.col.ast._
import vct.col.origin._
import vct.col.ref.Ref
import vct.col.rewrite.{Generation, Rewriter, RewriterBuilder}
import vct.col.util.AstBuildHelpers._
import vct.col.util.{Substitute, SuccessionMap}
import vct.result.VerificationError.UserError

import scala.collection.immutable.ListMap
import scala.collection.mutable

/** Encodes language-neutral GPU kernels ([[GpuKernel]]) into procedures whose
  * body consists of nested parallel blocks: one over all blocks in the grid,
  * and one over all threads in a block.
  *
  * Frontends (C for CUDA/OpenCL, and later C++) are responsible for classifying
  * parameters and shared memory, and for translating language-specific thread
  * index expressions into [[GpuThreadIdx]], [[GpuBlockIdx]], [[GpuBlockDim]],
  * [[GpuGridDim]] and [[GpuWorkDim]].
  */
case object EncodeGpuKernels extends RewriterBuilder {
  override def key: String = "encodeGpuKernels"
  override def desc: String =
    "Encode GPU kernels into procedures with nested parallel blocks."

  sealed trait IdxKind {
    def name: String
  }
  case object ThreadIdx extends IdxKind {
    def name = "threadIdx"
  }
  case object BlockIdx extends IdxKind {
    def name = "blockIdx"
  }
  case object BlockDim extends IdxKind {
    def name = "blockDim"
  }
  case object GridDim extends IdxKind {
    def name = "gridDim"
  }

  private val dimNames = Seq("x", "y", "z")

  case class WrongGPUDimension(o: Origin) extends UserError {
    override def code: String = "wrongGPUDimension"
    override def text: String =
      o.messageInContext("We only support GPU dimensions up to size 3.")
  }

  case class KernelDimExceeded(use: Node[_], dim: Int, kernel: GpuKernel[_])
      extends UserError {
    override def code: String = "kernelDimExceeded"
    override def text: String =
      use.o.messageInContext(
        s"This uses dimension ${dimNames.lift(dim).getOrElse(dim.toString)}, but the kernel is declared with `kernel_dim ${kernel
            .kernelDim};`, so it only uses ${dimNames.take(kernel.kernelDim).mkString(", ")}."
      )
  }

  case class TriggerMissesThread(pattern: Expr[_]) extends UserError {
    override def code: String = "triggerMissesThread"
    override def text: String =
      pattern.o.messageInContext(
        "This quantifier is also quantified over the threads, so its trigger should depend on the thread. Express the location in terms of the thread, e.g. `a[\\gtid + 64 * k]` instead of `a[i]` with `i % 64 == \\gtid`."
      )
  }

  case class NotDynamicSharedMem(e: Expr[_]) extends UserError {
    override def code: String = "notDynamicSharedMem"
    override def text: String =
      e.o.messageInContext(
        "`\\shared_mem_size` should reference a dynamic shared memory location."
      )
  }

  case class GpuIndexOutsideKernel(e: Expr[_]) extends UserError {
    override def code: String = "gpuIndexOutsideKernel"
    override def text: String =
      e.o.messageInContext(
        "GPU thread and block indices can only be used inside a GPU kernel."
      )
  }

  case class GpuAtomicOutsideKernel(n: Node[_]) extends UserError {
    override def code: String = "gpuAtomicOutsideKernel"
    override def text: String =
      n.o.messageInContext(
        "An atomic operation can only be used in the body of a GPU kernel, where the kernel invariant gives access to the memory it updates."
      )
  }

  case class KernelLaunchSharedMemoryUnsupported(e: Expr[_]) extends UserError {
    override def code: String = "kernelLaunchSharedMemory"
    override def text: String =
      e.o.messageInContext(
        "This kernel uses dynamic shared memory, but its size cannot be passed at this launch."
      )
  }

  private case class KernelNotInjective(kernel: GpuKernel[_])
      extends Blame[ReceiverNotInjective] {
    override def blame(error: ReceiverNotInjective): Unit =
      kernel.blame.blame(KernelPredicateNotInjective(kernel, error.resource))
  }

  private case class KernelInvFailure(kernel: GpuKernel[_])
      extends Blame[ParInvariantNotEstablished] {
    override def blame(error: ParInvariantNotEstablished): Unit =
      error match {
        case ParInvariantNotEstablished(failure, node) =>
          PanicBlame(
            "Establishing Kernel invariant cannot fail, since an identical predicate is required before."
          ).blame(KernelInvariantNotEstablished(failure, node))
      }
  }

  private case class KernelParFailure(kernel: GpuKernel[_])
      extends Blame[ParBlockFailure] {
    override def blame(error: ParBlockFailure): Unit =
      error match {
        case ParPredicateNotInjective(_, predicate) =>
          kernel.blame.blame(KernelPredicateNotInjective(kernel, predicate))
        case ParPreconditionFailed(_, _) =>
          PanicBlame(
            "Kernel parallel block precondition cannot fail, since an identical predicate is required before."
          ).blame(error)
        case ParBlockPostconditionFailed(failure, _) =>
          kernel.blame.blame(KernelPostconditionFailed(failure, kernel))
        case ParBlockMayNotThrow(_) =>
          PanicBlame(
            "Please don't throw exceptions from a gpgpu kernel, it's not polite."
          ).blame(error)
      }
  }

  private case class ExtractedGPUBodyContractFail(kernel: GpuKernel[_])
      extends Blame[FramedProofFailure] {
    override def blame(error: FramedProofFailure): Unit =
      error match {
        case preFailed @ FramedProofPreFailed(_, _) =>
          PanicBlame(
            "The precondition of an extracted gpu body should only fail in the complete kernel"
          ).blame(preFailed)
        case FramedProofPostFailed(failure, _) =>
          kernel.blame
            .blame(ExtractedKernelPostconditionFailed(failure, kernel))
      }
  }

  private case class KernelProcedureFailure(kernel: GpuKernel[_])
      extends Blame[CallableFailure] {
    override def blame(error: CallableFailure): Unit =
      kernel.blame.blame(KernelCallableFailure(error))
  }

  private case class KernelBarrierFailure(barrier: GpgpuBarrier[_])
      extends Blame[ParBarrierFailure] {
    override def blame(error: ParBarrierFailure): Unit =
      error match {
        case ParBarrierNotEstablished(failure, _) =>
          barrier.blame.blame(KernelBarrierNotEstablished(failure, barrier))
        case ParBarrierInconsistent(failure, _) =>
          barrier.blame.blame(KernelBarrierInconsistent(failure, barrier))
        case ParBarrierMayNotThrow(_) =>
          PanicBlame(
            "Please don't throw exceptions from a gpgpu barrier, it's not polite."
          ).blame(error)
        case ParBarrierInvariantBroken(failure, _) =>
          barrier.blame.blame(KernelBarrierInvariantBroken(failure, barrier))
      }
  }
}

case class EncodeGpuKernels[Pre <: Generation]()
    extends Rewriter[Pre] with LazyLogging {
  import EncodeGpuKernels._

  private def IndexVariableOrigin(kind: IdxKind, dim: Int): Origin =
    Origin(Seq(
      PreferredName(Seq(kind.name, dimNames(dim))),
      LabelContext(s"${kind.name}/${dimNames(dim)}"),
    ))

  /** Three fresh integer variables, one per dimension. */
  private class Vec(val kind: IdxKind) {
    val vars: Seq[Variable[Post]] = (0 until 3)
      .map(d => new Variable[Post](TInt())(IndexVariableOrigin(kind, d)))
    def apply(d: Int): Variable[Post] = vars(d)
  }

  private val currentThreadIdx: ScopedStack[Vec] = ScopedStack()
  private val currentBlockIdx: ScopedStack[Vec] = ScopedStack()
  private val currentBlockDim: ScopedStack[Vec] = ScopedStack()
  private val currentGridDim: ScopedStack[Vec] = ScopedStack()

  /** Thread and block indices that are known to be zero, because the
    * corresponding block or grid dimension is constrained to be 1. These do not
    * get a quantified variable, but a variable that is assigned 0.
    */
  private val knownDims: ScopedStack[Map[(IdxKind, Int), BigInt]] =
    ScopedStack()
  private val constantDims
      : ScopedStack[ListMap[(IdxKind, Int), Variable[Post]]] = ScopedStack()

  private val currentBlock: ScopedStack[ParBlockDecl[Post]] = ScopedStack()
  private val currentInvariant: ScopedStack[ParInvariantDecl[Post]] =
    ScopedStack()

  private val currentKernel: ScopedStack[GpuKernel[Pre]] = ScopedStack()
  private val dynamicSharedSize: SuccessionMap[Variable[Pre], Variable[Post]] =
    SuccessionMap()

  private var inRequiresOfKernel = false

  private def sharedVariables(kernel: GpuKernel[Pre]): Set[Variable[Pre]] =
    kernel.sharedMemory.map(_.variable).toSet

  private def hasNoSharedMemNames(
      kernel: GpuKernel[Pre]
  )(node: Node[Pre]): Boolean = {
    val shared = sharedVariables(kernel)
    def rec(n: Node[Pre]): Boolean =
      n match {
        // SharedMemSize gets rewritten towards the length of a shared memory name, so is valid in global context
        case _: SharedMemSize[Pre] => true
        case Local(Ref(v)) => !shared.contains(v)
        case e => e.subnodes.forall(rec)
      }
    rec(node)
  }

  private def intValue(e: Expr[Pre]): Option[BigInt] =
    e match {
      case IntegerValue(i) => Some(i)
      case CIntegerValue(i, _) => Some(i)
      case _ => None
    }

  /** The sizes of dimensions that the contract fixes, e.g. 32 for `blockDim.x
    * \== 32`. These are substituted by the constant in the encoding.
    */
  private def knownDimSizes(
      contract: ApplicableContract[Pre]
  ): Map[(IdxKind, Int), BigInt] = {
    def ofDim(d: Expr[Pre], value: Expr[Pre]): Seq[((IdxKind, Int), BigInt)] =
      (d, intValue(value)) match {
        case (GpuBlockDim(i, _), Some(v)) => Seq((BlockDim, i) -> v)
        case (GpuGridDim(i, _), Some(v)) => Seq((GridDim, i) -> v)
        case _ => Nil
      }
    def of(e: Expr[Pre]): Seq[((IdxKind, Int), BigInt)] =
      e match {
        case Eq(l, r) => ofDim(l, r) ++ ofDim(r, l)
        case AmbiguousEq(l, r, _, _) => ofDim(l, r) ++ ofDim(r, l)
        case And(l, r) => of(l) ++ of(r)
        case _ => Nil
      }
    val UnitAccountedPredicate(requires: Expr[Pre]) = contract.requires
    (unfoldStar(requires) ++ unfoldStar(contract.contextEverywhere)).flatMap(of)
      .toMap
  }

  /** All uses of a GPU dimension in `node`. */
  private def dimensionUses(node: Node[Pre]): Seq[(Int, Node[Pre])] =
    node match {
      case GpuThreadIdx(d, _) => Seq((d, node))
      case GpuBlockIdx(d, _) => Seq((d, node))
      case GpuBlockDim(d, _) => Seq((d, node))
      case GpuGridDim(d, _) => Seq((d, node))
      case other => other.subnodes.flatMap(dimensionUses)
    }

  /** Errors when the kernel uses a dimension it declared not to use, and warns
    * when it declares a dimension it does not use.
    */
  private def checkKernelDim(kernel: GpuKernel[Pre]): Unit = {
    val uses =
      dimensionUses(kernel.contract) ++
        kernel.body.toSeq.flatMap(dimensionUses) ++
        kernel.sharedMemory.flatMap(dimensionUses)
    uses.find { case (d, _) => d < 0 || d > 2 } match {
      case Some((_, use)) => throw WrongGPUDimension(use.o)
      case None =>
    }
    uses.find { case (d, _) => d >= kernel.kernelDim } match {
      case Some((d, use)) => throw KernelDimExceeded(use, d, kernel)
      case None =>
    }
    val highestUsed = uses.map(_._1).maxOption.getOrElse(0)
    if (kernel.kernelDim >= 2 && highestUsed < kernel.kernelDim - 1)
      logger.warn(
        s"${kernel.o.shortPositionText}: the kernel is declared with `kernel_dim ${kernel
            .kernelDim};`, but never uses dimension ${dimNames(kernel.kernelDim - 1)}; it probably has `kernel_dim ${highestUsed + 1};`."
      )
  }

  private def constantVars(
      constants: Seq[(IdxKind, Int)]
  ): ListMap[(IdxKind, Int), Variable[Post]] = {
    var result = ListMap(constants.map { case k @ (kind, d) =>
      k -> new Variable[Post](TInt())(IndexVariableOrigin(kind, d))
    }: _*)
    // Always keep the x var, if all variables in the block/grid are constant
    for (kind <- Seq(ThreadIdx, BlockIdx)) {
      if ((0 until 3).forall(d => result.contains((kind, d))))
        result = result.removed((kind, 0))
    }
    result
  }

  private def isConstant(kind: IdxKind, d: Int): Boolean =
    constantDims.top.contains((kind, d))

  private def checkDim(d: Int, o: Origin): Int =
    if (d < 0 || d > 2)
      throw WrongGPUDimension(o)
    else
      d

  private def threadIdx(d: Int)(implicit o: Origin): Expr[Post] = {
    checkDim(d, o)
    constantDims.top.get((ThreadIdx, d)).getOrElse(currentThreadIdx.top(d)).get
  }

  private def blockIdx(d: Int)(implicit o: Origin): Expr[Post] = {
    checkDim(d, o)
    constantDims.top.get((BlockIdx, d)).getOrElse(currentBlockIdx.top(d)).get
  }

  /** A block or grid dimension: its size if that is known, its variable
    * otherwise.
    */
  private def dimValue(vec: Vec, d: Int)(implicit o: Origin): Expr[Post] =
    knownDims.topOption.flatMap(_.get((vec.kind, d))) match {
      case Some(size) => const[Post](size)
      case None => vec(d).get
    }

  private def blockDim(d: Int)(implicit o: Origin): Expr[Post] =
    dimValue(currentBlockDim.top, checkDim(d, o))

  private def gridDim(d: Int)(implicit o: Origin): Expr[Post] =
    dimValue(currentGridDim.top, checkDim(d, o))

  private def globalId(d: Int)(implicit o: Origin): Expr[Post] =
    blockIdx(d) * blockDim(d) + threadIdx(d)

  private def globalSize(d: Int)(implicit o: Origin): Expr[Post] =
    blockDim(d) * gridDim(d)

  /** get_local_id(0) + get_local_id(1)*get_local_size(0) +
    * get_local_id(2)*get_local_size(1)*get_local_size(0)
    */
  private def localLinearId(implicit o: Origin): Expr[Post] = {
    var base = threadIdx(0)
    if (!isConstant(ThreadIdx, 1)) { base = base + blockDim(0) * threadIdx(1) }
    if (!isConstant(ThreadIdx, 2)) {
      if (!isConstant(ThreadIdx, 1)) {
        base = base + blockDim(0) * blockDim(1) * threadIdx(2)
      } else { base = base + blockDim(0) * threadIdx(2) }
    }
    base
  }

  /** get_global_id(0) + get_global_id(1)*get_global_size(0) +
    * get_global_id(2)*get_global_size(1)*get_global_size(0). We assume the
    * global offset is 0.
    */
  private def globalLinearId(implicit o: Origin): Expr[Post] = {
    def bothConstant(d: Int): Boolean =
      isConstant(ThreadIdx, d) && isConstant(BlockIdx, d)
    var base = globalId(0)
    if (!bothConstant(1)) { base = base + globalSize(0) * globalId(1) }
    if (!bothConstant(2)) {
      if (!bothConstant(1)) {
        base = base + globalSize(1) * globalSize(0) * globalId(2)
      } else { base = base + globalSize(0) * globalId(2) }
    }
    base
  }

  /** Quantifies `e` over all threads of `idx` in `dim`, leaving out the
    * dimensions that are constant.
    */
  private def all(
      blame: Blame[ReceiverNotInjective]
  )(idx: Vec, dim: Vec, e: Expr[Post]): Expr[Post] =
    foldStar(unfoldStar(e).map(allOneExpr(blame)(idx, dim, _)))(e.o)

  private def allOneExpr(
      blame: Blame[ReceiverNotInjective]
  )(idx: Vec, dim: Vec, e: Expr[Post]): Expr[Post] = {
    implicit val o: Origin = e.o

    val vars: Set[Variable[Post]] = e.collect { case Local(Ref(v)) => v }.toSet
    val nonConstant = (0 until 3).filterNot(d => isConstant(idx.kind, d))
      .map(d => (idx(d), dimValue(dim, d)))

    val (filteredIdx, otherIdx) = nonConstant.partition { case (i, _) =>
      vars.contains(i)
    }
    // Substitute all constant values (except threadIdx.x and blockIdx.x if all threads/blocks are constant)
    val sub = Substitute[Post](
      constantDims.top.values.map(v => (v.get: Expr[Post], const[Post](0)))
        .toMap
    )
    val eSub = sub.dispatch(e)

    val (prevBindings, b, prevBlame) =
      eSub match {
        case s @ Starall(bindings, Nil, b) => (bindings, b, Some(s.blame))
        case Forall(bindings, Nil, b) => (bindings, b, None)
        case b => (Seq(), b, None)
      }

    val body =
      b.t match {
        case TResource() =>
          otherIdx.map { case (_, range) => range }
            .foldLeft(b)((newE, scaleFactor) =>
              Scale(scaleFactor, newE)(PanicBlame("Framed positive"))
            )
        case _ => b
      }
    if (filteredIdx.isEmpty) {
      if (prevBindings.isEmpty)
        body
      else {
        prevBlame match {
          case Some(oldBlame) => Starall(prevBindings, Nil, body)(oldBlame)
          case None => Forall(prevBindings, Nil, body)
        }
      }
    } else {
      // The explicit triggers of the quantifier must also mention the thread
      // variables, or Viper rejects the program
      if (prevBindings.nonEmpty) {
        val threadVars = filteredIdx.map(_._1).toSet
        body.collect { case p: InlinePattern[Post] if p.parent == 0 => p }
          .foreach { p =>
            val mentioned = p.inner.collect { case Local(Ref(v)) => v }.toSet
            if (!threadVars.subsetOf(mentioned))
              throw TriggerMissesThread(p)
          }
      }
      Starall(
        filteredIdx.map { case (v, _) => v } ++ prevBindings,
        Nil,
        Implies(
          foldAnd(filteredIdx.map { case (idx, dim) =>
            const[Post](0) <= idx.get && idx.get < dim
          }),
          body,
        ),
      )(blame)
    }
  }

  private def allThreadsInBlock(
      blame: Blame[ReceiverNotInjective]
  )(e: Expr[Pre]): Expr[Post] = {
    val thread = new Vec(ThreadIdx)
    currentThreadIdx.having(thread) {
      all(blame)(thread, currentBlockDim.top, dispatch(e))
    }
  }

  private def allThreadsInGrid(
      blame: Blame[ReceiverNotInjective]
  )(e: Expr[Pre]): Expr[Post] = {
    val block = new Vec(BlockIdx)
    currentBlockIdx.having(block) {
      all(blame)(block, currentGridDim.top, allThreadsInBlock(blame)(e))
    }
  }

  private def dispatchRequires(e: Expr[Pre]): Expr[Post] = {
    val old = inRequiresOfKernel
    inRequiresOfKernel = true
    try { dispatch(e) }
    finally { inRequiresOfKernel = old }
  }

  override def dispatch(decl: Declaration[Pre]): Unit =
    decl match {
      case kernel: GpuKernel[Pre] =>
        globalDeclarations.succeed(kernel, encodeKernel(kernel))
      case other => allScopes.anySucceed(other, other.rewriteDefault())
    }

  /** Facts about the shared memory of the kernel being encoded (its length),
    * which an extracted body cannot see from the allocation.
    */
  private var sharedMemoryFacts: Seq[Expr[Post]] = Nil

  private def declareSharedMemory(
      kernel: GpuKernel[Pre]
  ): (Seq[Variable[Post]], Seq[Variable[Post]], Seq[Statement[Post]]) = {
    sharedMemoryFacts = Nil
    def lengthIs(v: Variable[Post], size: Expr[Post])(
        implicit o: Origin
    ): Unit =
      sharedMemoryFacts :+= PointerLength[Post](v.get)(PanicBlame(
        "Shared memory is allocated, so it is not null."
      )) === size
    var sizes: Seq[Variable[Post]] = Nil
    var decls: Seq[Variable[Post]] = Nil
    var inits: Seq[Statement[Post]] = Nil
    kernel.sharedMemory.foreach { mem =>
      implicit val o: Origin = mem.o
      val v = variables.collect { dispatch(mem.variable) }._1.head
      decls :+= v
      mem match {
        case GpuDynamicSharedMemory(pre) =>
          val size =
            new Variable[Post](TInt())(
              pre.o
                .where(name = s"${pre.o.getPreferredNameOrElse().snake}_size")
            )
          dynamicSharedSize(pre) = size
          sizes :+= size
          lengthIs(v, size.get)
          inits :+= assignLocal(
            v.get,
            NewNonNullPointer[Post](v.t.asPointer.get.element, size.get, None)(
              PanicBlame("Shared memory sizes cannot be negative.")
            ),
          )
        case GpuStaticSharedMemory(_, init) =>
          val alloc = dispatch(init)
          alloc match {
            case NewNonNullPointer(_, size, _) => lengthIs(v, size)
            case NewPointerArray(_, Seq(size), _) => lengthIs(v, size)
            case _ =>
          }
          inits :+= assignLocal(v.get, alloc)
      }
    }
    (sizes, decls, inits)
  }

  private def encodeKernel(kernel: GpuKernel[Pre]): Procedure[Post] = {
    implicit val o: Origin = kernel.o
    val contract = kernel.contract
    val blockDimVec = new Vec(BlockDim)
    val gridDimVec = new Vec(GridDim)
    checkKernelDim(kernel)
    // Dimensions beyond the kernel dimension have size 1, so their indices are 0.
    val unusedDims = (kernel.kernelDim until 3)
      .flatMap(d => Seq((ThreadIdx, d), (BlockIdx, d)))
    val constants = constantVars(unusedDims)
    // Sizes that are fixed by the contract or by the kernel dimension. They
    // are only substituted in the body: the precondition must still check them
    // at a launch.
    val knownSizes =
      knownDimSizes(contract) ++ (kernel.kernelDim until 3).flatMap(d =>
        Seq((BlockDim, d) -> BigInt(1), (GridDim, d) -> BigInt(1))
      )
    val noShared = hasNoSharedMemNames(kernel) _

    currentKernel.having(kernel) {
      constantDims.having(constants) {
        currentBlockDim.having(blockDimVec) {
          currentGridDim.having(gridDimVec) {
            val args = variables.collect { kernel.params.foreach(dispatch) }._1
            val newGivenArgs = variables.dispatch(contract.givenArgs)
            val newYieldsArgs = variables.dispatch(contract.yieldsArgs)
            val (sharedSizes, sharedDecls, sharedInits) =
              variables.collect { declareSharedMemory(kernel) }._2

            val newArgs =
              blockDimVec.vars ++ gridDimVec.vars ++ args ++ sharedSizes
            // We add the requirement that a GPU kernel must always have threads (non zero block or grid dimensions)
            // A kernel launch must also use size 1 for all dimensions beyond the kernel dimension.
            val nonZeroThreads: Expr[Post] = foldStar(
              (blockDimVec.vars ++ gridDimVec.vars)
                .map(v => const[Post](0) < v.get) ++ (kernel.kernelDim until 3)
                .flatMap(d =>
                  Seq(
                    blockDimVec(d).get === const[Post](1),
                    gridDimVec(d).get === const[Post](1),
                  )
                )
            )
            val UnitAccountedPredicate(contractRequires: Expr[Pre]) =
              contract.requires
            val UnitAccountedPredicate(contractEnsures: Expr[Pre]) =
              contract.ensures

            val parBody = kernel.body.map(impl =>
              knownDims.having(knownSizes) {
                encodeBody(
                  kernel,
                  impl,
                  contractRequires,
                  contractEnsures,
                  nonZeroThreads,
                  sharedDecls,
                  sharedInits,
                )(impl.o)
              }
            )

            val gridContext: Expr[Post] = foldStar(
              unfoldStar(contract.contextEverywhere).filter(noShared)
                .map(allThreadsInGrid(KernelNotInjective(kernel)))
            )
            // Don't scale kernelInvariants since they are established outside the par block
            val kernelInvs: Expr[Post] = foldStar(
              unfoldStar(contract.kernelInvariant).filter(noShared)
                .map(dispatch)
            )
            val requires: Expr[Post] = {
              val old = inRequiresOfKernel
              inRequiresOfKernel = true
              try {
                foldStar(
                  Seq(gridContext, nonZeroThreads, kernelInvs) ++
                    unfoldStar(contractRequires).filter(noShared)
                      .map(allThreadsInGrid(KernelNotInjective(kernel)))
                )
              } finally { inRequiresOfKernel = old }
            }
            val ensures: Expr[Post] = foldStar(
              Seq(gridContext, nonZeroThreads, kernelInvs) ++
                unfoldStar(contractEnsures).filter(noShared)
                  .map(allThreadsInGrid(KernelNotInjective(kernel)))
            )

            new Procedure[Post](
              returnType = TVoid(),
              args = newArgs,
              outArgs = Nil,
              typeArgs = Nil,
              body = parBody,
              contract =
                ApplicableContract(
                  UnitAccountedPredicate(requires)(o),
                  UnitAccountedPredicate(ensures)(o),
                  // Context everywhere is already passed down in the body
                  tt,
                  tt,
                  contract.signals.map(dispatch),
                  newGivenArgs,
                  newYieldsArgs,
                  contract.decreases.map(dispatch),
                )(contract.blame)(contract.o),
            )(KernelProcedureFailure(kernel))(o)
          }
        }
      }
    }
  }

  private def encodeBody(
      kernel: GpuKernel[Pre],
      impl: Statement[Pre],
      contractRequires: Expr[Pre],
      contractEnsures: Expr[Pre],
      nonZeroThreads: Expr[Post],
      sharedDecls: Seq[Variable[Post]],
      sharedInits: Seq[Statement[Post]],
  )(implicit o: Origin): Statement[Post] = {
    val contract = kernel.contract
    val noShared = hasNoSharedMemNames(kernel) _
    val threadIdxVec = new Vec(ThreadIdx)
    val blockIdxVec = new Vec(BlockIdx)
    val gridDecl = new ParBlockDecl[Post]()
    val blockDecl = new ParBlockDecl[Post]()
    val invDecl = new ParInvariantDecl[Post]()

    currentThreadIdx.having(threadIdxVec) {
      currentBlockIdx.having(blockIdxVec) {
        currentBlock.having(blockDecl) {
          currentInvariant.having(invDecl) {
            val contextBlock = foldStar(
              unfoldStar(contract.contextEverywhere).filter(noShared)
                .map(allThreadsInBlock(KernelNotInjective(kernel)))
            )

            def getIters(idxs: Vec, dims: Vec): Seq[IterVariable[Post]] = {
              var innerIters: Seq[IterVariable[Post]] = (0 until 3)
                .filterNot(d => isConstant(idxs.kind, d)).map(d =>
                  IterVariable(idxs(d), const[Post](0), dimValue(dims, d))
                )
              // Always have at least the x dimension
              if (innerIters.isEmpty) {
                innerIters = Seq(
                  IterVariable(idxs(0), const[Post](0), dimValue(dims, 0))
                )
              }
              innerIters
            }

            // Substitute all constant values (except threadIdx.x and blockIdx.x if all threads/blocks are constant)
            val sub = Substitute[Post](
              constantDims.top.values
                .map(v => (v.get: Expr[Post], const[Post](0))).toMap
            )

            val content =
              if (kernel.extractBody) {
                def bounds(idxs: Vec, dims: Vec): Expr[Post] =
                  foldStar(getIters(idxs, dims).map {
                    case IterVariable(v, from, to) =>
                      And(LessEq(from, v.get), Less(v.get, to))
                  })
                val context = Star(
                  bounds(threadIdxVec, currentBlockDim.top),
                  Star(
                    bounds(blockIdxVec, currentGridDim.top),
                    Star(
                      nonZeroThreads,
                      Star(
                        foldStar(sharedMemoryFacts),
                        sub.dispatch(dispatch(contract.contextEverywhere)),
                      ),
                    ),
                  ),
                )
                val pre = Star(
                  context,
                  sub.dispatch(dispatchRequires(contractRequires)),
                )
                val post = Star(
                  context,
                  sub.dispatch(dispatch(contractEnsures)),
                )
                Extract(
                  FramedProof(pre, dispatch(impl), post)(
                    ExtractedGPUBodyContractFail(kernel)
                  ),
                  contract.decreases.map(dispatch),
                )(PanicBlame(
                  "The decrease clause should fail on the kernel, not the extracted body"
                ))
              } else { dispatch(impl) }

            val innerContent = ParStatement(
              ParBlock(
                decl = blockDecl,
                iters = getIters(threadIdxVec, currentBlockDim.top),
                // Context is already inherited
                context_everywhere = Star(
                  nonZeroThreads,
                  sub.dispatch(dispatch(contract.contextEverywhere)),
                ),
                requires = sub.dispatch(dispatch(contractRequires)),
                ensures = sub.dispatch(dispatch(contractEnsures)),
                content = content,
              )(KernelParFailure(kernel))
            )

            def allInBlock(e: Expr[Pre]): Expr[Post] =
              allThreadsInBlock(KernelNotInjective(kernel))(e)

            val outerContent = ParStatement[Post](
              ParBlock(
                decl = gridDecl,
                iters = getIters(blockIdxVec, currentGridDim.top),
                // Context is added to requires and ensures here
                context_everywhere = tt,
                requires = Star(
                  nonZeroThreads,
                  Star(
                    contextBlock,
                    foldStar(
                      unfoldStar(contractRequires).filter(noShared)
                        .map(allInBlock)
                    ),
                  ),
                ),
                ensures = Star(
                  nonZeroThreads,
                  Star(
                    contextBlock,
                    foldStar(
                      unfoldStar(contractEnsures).filter(noShared)
                        .map(allInBlock)
                    ),
                  ),
                ),
                // Add shared memory initialization before beginning of inner parallel block
                content = Scope[Post](
                  sharedDecls,
                  Block[Post](sharedInits ++ Seq(innerContent)),
                ),
              )(KernelParFailure(kernel))
            )

            val parStmt =
              ParInvariant(
                decl = invDecl,
                inv = dispatch(contract.kernelInvariant),
                content = outerContent,
              )(KernelInvFailure(kernel))

            val constants: Seq[Variable[Post]] = constantDims.top.values.toSeq
            if (constants.nonEmpty) {
              Scope[Post](
                constants,
                Block[Post](
                  constants.map(c => assignLocal(c.get, const[Post](0))) :+
                    parStmt
                ),
              )
            } else { parStmt }
          }
        }
      }
    }
  }

  private def inKernel(e: Expr[Pre]): Unit =
    if (currentKernel.isEmpty)
      throw GpuIndexOutsideKernel(e)

  override def dispatch(stat: Statement[Pre]): Statement[Post] =
    stat match {
      case barrier: GpgpuBarrier[Pre] =>
        implicit val o: Origin = barrier.o
        ParBarrier[Post](
          block = currentBlock.top.ref,
          invs = Nil,
          requires = dispatch(barrier.requires),
          ensures = dispatch(barrier.ensures),
          content = Block(Nil),
        )(KernelBarrierFailure(barrier))
      case atomic: GpgpuAtomic[Pre] =>
        implicit val o: Origin = atomic.o
        if (currentInvariant.isEmpty)
          throw GpuAtomicOutsideKernel(atomic)
        // The ghost code in the with and then blocks is executed atomically,
        // together with the atomic itself.
        ParAtomic[Post](
          Seq(currentInvariant.top.ref),
          Block(Seq(
            dispatch(atomic.before),
            dispatch(atomic.impl),
            dispatch(atomic.after),
          )),
        )(atomic.blame)
      case other => other.rewriteDefault()
    }

  override def dispatch(e: Expr[Pre]): Expr[Post] = {
    implicit val o: Origin = e.o
    e match {
      // old = location; location = value, atomically, with value the old
      // value. The location is evaluated twice, which is the same within the
      // atomic.
      case update @ GpgpuAtomicUpdate(location, value, before, after) =>
        if (currentInvariant.isEmpty)
          throw GpuAtomicOutsideKernel(update)
        val old = new Variable[Post](dispatch(update.t))(o.where(name = "old"))
        With(
          Block(Seq(
            LocalDecl(old),
            ParAtomic[Post](
              Seq(currentInvariant.top.ref),
              Block(Seq(
                dispatch(before),
                assignLocal(old.get, dispatch(location)),
                Assign(dispatch(location), dispatch(value))(update.blame),
                dispatch(after),
              )),
            )(update.blame),
          )),
          old.get,
        )
      case GpuThreadIdx(d, _) => inKernel(e); threadIdx(d)
      case GpuBlockIdx(d, _) => inKernel(e); blockIdx(d)
      case GpuBlockDim(d, _) => inKernel(e); blockDim(d)
      case GpuGridDim(d, _) => inKernel(e); gridDim(d)
      // The number of dimensions of the kernel
      case GpuWorkDim(_) =>
        inKernel(e); const[Post](currentKernel.top.kernelDim)
      case _: LocalThreadId[Pre] => inKernel(e); localLinearId
      case _: GlobalThreadId[Pre] => inKernel(e); globalLinearId
      case GpuLinearId(global, _) =>
        inKernel(e)
        if (global)
          globalLinearId
        else
          localLinearId
      case size @ GpuSharedMemSize(Ref(v), _) =>
        if (dynamicSharedSize.contains(v))
          dynamicSharedSize(v).get
        else
          throw NotDynamicSharedMem(size)
      case old: Old[Pre] if inRequiresOfKernel => dispatch(old.expr)
      case launch: GpuKernelLaunch[Pre] =>
        val kernel = launch.kernel.decl
        val dynamicShared = kernel.sharedMemory.collect {
          case d: GpuDynamicSharedMemory[Pre] => d
        }
        if (dynamicShared.size != launch.sharedSizes.size)
          throw KernelLaunchSharedMemoryUnsupported(launch)
        ProcedureInvocation[Post](
          succ(kernel),
          (launch.blockDims ++ launch.gridDims ++ launch.args ++
            launch.sharedSizes).map(dispatch),
          Nil,
          Nil,
          launch.givenArgs.map { case (Ref(v), e) => (succ(v), dispatch(e)) },
          launch.yields.map { case (e, Ref(v)) => (dispatch(e), succ(v)) },
        )(launch.blame)
      case other => other.rewriteDefault()
    }
  }
}
