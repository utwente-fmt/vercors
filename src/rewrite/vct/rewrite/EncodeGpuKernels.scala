package vct.rewrite

import com.typesafe.scalalogging.LazyLogging
import hre.util.ScopedStack
import vct.col.ast._
import vct.col.origin._
import vct.col.ref.Ref
import vct.col.rewrite.{Generation, Rewriter, RewriterBuilderArg}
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
case object EncodeGpuKernels extends RewriterBuilderArg[Option[(Int, Int)]] {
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

  /** Limits of a kernel launch on a device of a compute capability (CUDA C++
    * Programming Guide, "Features and Technical Specifications"). Shared memory
    * per block is the amount without the opt-in of cudaFuncSetAttribute(…,
    * cudaFuncAttributeMaxDynamicSharedMemorySize, …), which VerCors does not
    * model; `sharedOptIn` is the maximum with it.
    */
  case class CudaLimits(
      maxThreadsPerBlock: Int,
      maxBlockDim: Seq[BigInt],
      maxGridDim: Seq[BigInt],
      sharedPerBlock: Int,
      sharedOptIn: Int,
      warpSize: Int,
  )

  private def limitsWithOptIn(optIn: Int): CudaLimits =
    CudaLimits(
      maxThreadsPerBlock = 1024,
      maxBlockDim = Seq(1024, 1024, 64),
      maxGridDim = Seq(BigInt(2).pow(31) - 1, 65535, 65535),
      sharedPerBlock = 48 * 1024,
      sharedOptIn = optIn,
      warpSize = 32,
    )

  val cudaLimits: Map[(Int, Int), CudaLimits] = Map(
    (5, 0) -> limitsWithOptIn(48 * 1024),
    (5, 2) -> limitsWithOptIn(48 * 1024),
    (5, 3) -> limitsWithOptIn(48 * 1024),
    (6, 0) -> limitsWithOptIn(48 * 1024),
    (6, 1) -> limitsWithOptIn(48 * 1024),
    (6, 2) -> limitsWithOptIn(48 * 1024),
    (7, 0) -> limitsWithOptIn(96 * 1024),
    (7, 2) -> limitsWithOptIn(96 * 1024),
    (7, 5) -> limitsWithOptIn(64 * 1024),
    (8, 0) -> limitsWithOptIn(163 * 1024),
    (8, 6) -> limitsWithOptIn(99 * 1024),
    (8, 7) -> limitsWithOptIn(163 * 1024),
    (8, 9) -> limitsWithOptIn(99 * 1024),
    (9, 0) -> limitsWithOptIn(227 * 1024),
    (10, 0) -> limitsWithOptIn(227 * 1024),
    (12, 0) -> limitsWithOptIn(99 * 1024),
  )

  // The limits that hold for every compute capability above
  val strictestLimits: CudaLimits = {
    val all = cudaLimits.values.toSeq
    CudaLimits(
      all.map(_.maxThreadsPerBlock).min,
      (0 until 3).map(d => all.map(_.maxBlockDim(d)).min),
      (0 until 3).map(d => all.map(_.maxGridDim(d)).min),
      all.map(_.sharedPerBlock).min,
      all.map(_.sharedOptIn).min,
      all.map(_.warpSize).min,
    )
  }

  // Warn once per run that no compute capability was given
  @volatile
  private var warnedNoComputeCapability = false

  case class LaunchLimitExceeded(kernel: GpuKernel[_], what: String)
      extends UserError {
    override def code: String = "launchLimitExceeded"
    override def text: String =
      kernel.o.messageInContext(s"This kernel needs $what.")
  }

  case class UnknownComputeCapability(cc: (Int, Int)) extends UserError {
    override def code: String = "unknownComputeCapability"
    override def text: String =
      s"Unknown CUDA compute capability ${cc._1}.${cc._2}; known are ${cudaLimits
          .keys.toSeq.sorted.map { case (a, b) => s"$a.$b" }.mkString(", ")}."
  }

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

  case class AtomicNeedsFence(atomic: Node[_], memory: Node[_])
      extends UserError {
    override def code: String = "atomicNeedsFence"
    override def text: String =
      vct.result.Message.messagesInContext(
        memory.o ->
          "The kernel invariant holds memory that is not updated atomically, so atomics hand it between threads, ...",
        atomic.o ->
          "... but CUDA atomics do not order other memory accesses: this atomic needs a __threadfence() before it (to publish) and after it (to read what other threads published).",
      )
  }

  case class KernelBarrierConditionBlame(
      read: Node[_],
      barrier: Blame[vct.col.origin.KernelBarrierFailure],
  ) extends Blame[VerificationFailure] {
    override def blame(error: VerificationFailure): Unit =
      barrier.blame(KernelBarrierConditionWritable(read))
  }

  case class DivergentBarrier(barrier: Node[_], cause: Node[_])
      extends UserError {
    override def code: String = "divergentBarrier"
    override def text: String =
      vct.result.Message.messagesInContext(
        barrier.o ->
          "Every thread of a block must reach this barrier (or warp vote with the full mask), or none of them, ...",
        cause.o ->
          "... but whether a thread gets here may depend on the thread, through this. (Only conditions on constants, parameters, blockIdx, blockDim, gridDim and locals computed from them count as the same for all threads.)",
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

case class EncodeGpuKernels[Pre <: Generation](
    computeCapability: Option[(Int, Int)] = None
) extends Rewriter[Pre] with LazyLogging {
  import EncodeGpuKernels._

  // Lazy: only a kernel needs the limits (and the warning)
  private lazy val limits: CudaLimits =
    computeCapability match {
      case None =>
        if (!warnedNoComputeCapability) {
          warnedNoComputeCapability = true
          logger.warn(
            "No CUDA compute capability given (--cuda-compute-capability <major>.<minor>): kernel launches are checked against the limits that hold for every supported compute capability (5.0 and up)."
          )
        }
        strictestLimits
      case Some(cc) =>
        cudaLimits.getOrElse(cc, throw UnknownComputeCapability(cc))
    }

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
  /** CUDA atomics are relaxed: they do not order the other memory accesses of a
    * thread. Through the kernel invariant, an atomic may hand permission to
    * other memory between threads (e.g. a flag that says that data is ready);
    * that is only right with __threadfence() around the atomic. Decision: a
    * static check. When the kernel invariant has permission to memory (another
    * pointer) than the atomics update, every atomic must have a __threadfence()
    * before and after it in the code of the kernel.
    */
  private def checkAtomicFences(kernel: GpuKernel[Pre]): Unit = {
    val body = kernel.body.getOrElse(
      return
    )
    def base(e: Node[Pre]): Option[Variable[Pre]] =
      e match {
        case Local(Ref(v)) => Some(v)
        case PointerSubscript(p, _) => base(p)
        case AmbiguousSubscript(p, _) => base(p)
        case DerefPointer(p) => base(p)
        case PointerAdd(p, _) => base(p)
        case AmbiguousPlus(p, _) => base(p)
        case AddrOf(p) => base(p)
        case AmbiguousLocation(p) => base(p)
        case PointerLocation(p) => base(p)
        case Deref(obj, _) => base(obj)
        case _ => None
      }
    val atomics: Seq[Node[Pre]] = body.collect {
      case a: GpgpuAtomicUpdate[Pre] => a
      case a: GpgpuAtomic[Pre] => a
    }
    if (atomics.isEmpty)
      return
    val atomicBases =
      body.collect { case a: GpgpuAtomicUpdate[Pre] => base(a.location) }
        .flatten.toSet
    // Ghost memory (given arguments) is not ordered by the hardware
    val ghost = kernel.contract.givenArgs.toSet
    val other = kernel.contract.kernelInvariant.collectFirst {
      case p @ Perm(loc, _)
          if base(loc)
            .exists(b => !atomicBases.contains(b) && !ghost.contains(b)) =>
        p
    }
    if (other.isEmpty)
      return
    def isFence(n: Node[Pre]): Boolean =
      n match {
        case inv: ProcedureInvocation[Pre] =>
          inv.ref.decl.o.find[PreferredName]
            .exists(_.preferredName.lastOption.contains("__threadfence"))
        case _ => false
      }
    // The fences and atomics in the order of the code
    val order: Seq[Node[Pre]] = body.collect {
      case n if isFence(n) => n
      case a: GpgpuAtomicUpdate[Pre] => a
      case a: GpgpuAtomic[Pre] => a
    }
    order.zipWithIndex.foreach {
      case (a, i) if !isFence(a) =>
        val before = order.take(i).exists(isFence)
        val after = order.drop(i + 1).exists(isFence)
        if (!before || !after)
          throw AtomicNeedsFence(a, other.get)
      case _ =>
    }
  }

  /** A barrier must be reached by all threads of a block or by none of them.
    * Decision: a static check. Every condition around a barrier (if, loop,
    * switch), and every return, break or continue before it that may skip it,
    * must be the same for all threads of the block: built from constants,
    * parameters, blockIdx, blockDim, gridDim and locals that are only assigned
    * such values (in such places). Memory reads and calls are taken to differ
    * between threads.
    */
  // Memory reads in conditions around barriers that must be read-only for the
  // thread that evaluates them (see checkBarrierUniformity), by the
  // statement whose condition reads them
  private val readOnlyObligations
      : mutable.Map[Statement[Pre], (Seq[Expr[Pre]], GpgpuBarrier[Pre])] =
    mutable.Map()

  /** `assert perm(read) < write` for each read: the thread holds at most read
    * permission, so no thread can write the location.
    */
  private def readOnly(reads: Seq[Expr[Pre]], barrier: GpgpuBarrier[Pre])(
      implicit o: Origin
  ): Seq[Statement[Post]] =
    reads.flatMap { read =>
      val blame = KernelBarrierConditionBlame(read, barrier.blame)
      val loc: Option[Location[Post]] =
        read match {
          case PointerSubscript(p, i) =>
            Some(
              PointerLocation[Post](
                PointerAdd[Post](dispatch(p), dispatch(i))(blame)
              )(blame)
            )
          case DerefPointer(p) =>
            Some(PointerLocation[Post](dispatch(p))(blame))
          case ArraySubscript(a, i) =>
            Some(ArrayLocation[Post](dispatch(a), dispatch(i))(blame))
          case Deref(obj, Ref(f)) =>
            Some(FieldLocation[Post](dispatch(obj), succ(f)))
          case _ => None
        }
      loc.map(l =>
        Assert[Post](CurPerm[Post](l) < WritePerm[Post]())(blame): Statement[
          Post
        ]
      )
    }

  private def checkBarrierUniformity(body: Statement[Pre]): Unit = {
    // Warp votes with the full mask must be reached by all threads of the
    // warp; as for barriers, all threads of the block is checked
    val warpIntrinsics = Set("__vercors_any_sync", "__vercors_all_sync")
    def isWarpIntrinsic(inv: ProcedureInvocation[Pre]): Boolean =
      inv.ref.decl.o.find[PreferredName]
        .exists(n => n.preferredName.lastOption.exists(warpIntrinsics.contains))
    val assignedValues: Map[Variable[Pre], Seq[Expr[Pre]]] =
      body.collect {
        case Assign(Local(Ref(v)), value) => (v, value)
        case PreAssignExpression(Local(Ref(v)), value) => (v, value)
      }.groupMap(_._1)(_._2)
    def isFullMask(e: Expr[Pre]): Boolean =
      e match {
        case IntegerValue(v) => v == BigInt("4294967295")
        case CIntegerValue(v, _) => v == BigInt("4294967295")
        case Cast(inner, _) => isFullMask(inner)
        case Local(Ref(v)) =>
          assignedValues.get(v)
            .exists(vs => vs.nonEmpty && vs.forall(isFullMask))
        case _ => false
      }
    def fullMaskVotes(n: Node[Pre]): Seq[ProcedureInvocation[Pre]] =
      n.collect {
        case inv: ProcedureInvocation[Pre]
            if isWarpIntrinsic(inv) && inv.args.headOption.exists(isFullMask) =>
          inv
      }
    if (
      body.collectFirst { case b: GpgpuBarrier[Pre] => b }.isEmpty &&
      fullMaskVotes(body).isEmpty
    )
      return
    val nonUniform = mutable.Set[Variable[Pre]]()
    def isRead(n: Node[Pre]): Boolean =
      n match {
        case _: Deref[Pre] | _: DerefPointer[Pre] | _: PointerSubscript[Pre] |
            _: ArraySubscript[Pre] =>
          true
        case _ => false
      }
    // The first part of e that may differ between threads. A memory read at
    // a place that is the same for all threads is the same for all threads
    // too, if no thread can write it: that is a proof obligation (see
    // readOnlyObligations).
    def varying(e: Node[Pre]): Option[Node[Pre]] =
      e match {
        case n: GpuThreadIdx[Pre] => Some(n)
        case n @ GpuLinearId(_, _) => Some(n)
        case n @ Local(Ref(v)) if nonUniform.contains(v) => Some(n)
        case n: AmbiguousSubscript[Pre] => Some(n)
        case n: ProcedureInvocation[Pre] => Some(n)
        case n: MethodInvocation[Pre] => Some(n)
        case n: GpgpuAtomicUpdate[Pre] => Some(n)
        case other =>
          other.subnodes.iterator.map(varying).collectFirst { case Some(n) =>
            n
          }
      }
    // The memory reads that e depends on (also through locals)
    val readDeps = mutable.Map[Variable[Pre], Set[Expr[Pre]]]()
    def reads(e: Node[Pre]): Set[Expr[Pre]] =
      e match {
        case r: Expr[Pre] if isRead(r) => Set(r) ++ r.subnodes.flatMap(reads)
        case Local(Ref(v)) => readDeps.getOrElse(v, Set.empty)
        case other => other.subnodes.flatMap(reads).toSet
      }
    def guardsBarrier(n: Node[Pre]): Boolean =
      n.collectFirst { case b: GpgpuBarrier[Pre] => b }.isDefined ||
        fullMaskVotes(n).nonEmpty
    var changed = true
    var check = false
    // A return that only some threads take: the barriers after it are not
    // reached by those threads
    var divergentReturn: Option[Node[Pre]] = None
    // A condition that guards a barrier, and is the same for all threads:
    // the reads in it must be read-only for every thread that evaluates it
    def obligation(
        at: Statement[Pre],
        cond: Expr[Pre],
        guarded: Node[Pre],
    ): Unit =
      if (check && varying(cond).isEmpty && guardsBarrier(guarded)) {
        val rs = reads(cond)
        if (rs.nonEmpty)
          guarded.collectFirst { case b: GpgpuBarrier[Pre] => b } match {
            case Some(barrier) =>
              val old = readOnlyObligations.get(at).map(_._1).getOrElse(Nil)
              readOnlyObligations(at) = (old ++ rs.toSeq, barrier)
            // Only warp votes: memory reads are taken to differ
            case None =>
              throw DivergentBarrier(fullMaskVotes(guarded).head, rs.head)
          }
      }
    def assigned(
        v: Variable[Pre],
        value: Expr[Pre],
        ctx: Option[Node[Pre]],
    ): Unit =
      if (
        !nonUniform.contains(v) && (ctx.isDefined || varying(value).isDefined)
      ) {
        nonUniform += v
        changed = true
      } else if (!nonUniform.contains(v)) {
        val rs = readDeps.getOrElse(v, Set.empty) ++ reads(value)
        if (rs != readDeps.getOrElse(v, Set.empty)) {
          readDeps(v) = rs
          changed = true
        }
      }
    // ctx: the reason the current place may differ between threads, if any
    def walk(s: Statement[Pre], ctx: Option[Node[Pre]]): Unit = {
      // Assignments (and warp votes) in the expressions of this statement
      s.subnodes.foreach {
        case e: Expr[Pre] =>
          if (check)
            fullMaskVotes(e).headOption.foreach(v =>
              ctx.orElse(divergentReturn)
                .foreach(c => throw DivergentBarrier(v, c))
            )
          e.foreach {
            case PreAssignExpression(Local(Ref(v)), value) =>
              assigned(v, value, ctx)
            case PostAssignExpression(Local(Ref(v)), value) =>
              assigned(v, value, ctx)
            case _ =>
          }
        case _ =>
      }
      s match {
        case b: GpgpuBarrier[Pre] =>
          if (check)
            ctx.orElse(divergentReturn)
              .foreach(c => throw DivergentBarrier(b, c))
        case r: Return[Pre] =>
          if (check && ctx.isDefined && divergentReturn.isEmpty)
            divergentReturn = Some(r)
        case Assign(Local(Ref(v)), value) => assigned(v, value, ctx)
        case b @ Branch(branches) =>
          var c = ctx
          branches.foreach { case (cond, stat) =>
            obligation(b, cond, b)
            c = c.orElse(varying(cond))
            walk(stat, c)
          }
        case IndetBranch(branches) =>
          branches.foreach(b => walk(b, ctx.orElse(Some(s))))
        case sw @ Switch(expr, body) =>
          obligation(sw, expr, body)
          walk(body, ctx.orElse(varying(expr)))
        case loop @ Loop(init, cond, update, _, body) =>
          obligation(loop, cond, body)
          walk(init, ctx)
          val inner = ctx.orElse(varying(cond))
          // A break or continue that only some threads take makes the
          // threads leave the loop (or an iteration) at different points, so
          // the barriers in the loop count as in a varying place
          val loopExit =
            if (
              check &&
              body.collectFirst { case b: GpgpuBarrier[Pre] => b }.isDefined
            )
              divergentExit(body, inner)
            else
              None
          walk(body, inner.orElse(loopExit))
          walk(update, inner.orElse(loopExit))
        case other =>
          other.subnodes.foreach {
            case st: Statement[Pre] => walk(st, ctx)
            case _ =>
          }
      }
    }
    // A break or continue in s (not in a nested loop) in a varying place
    def divergentExit(
        s: Statement[Pre],
        ctx: Option[Node[Pre]],
    ): Option[Node[Pre]] =
      s match {
        case b: Break[Pre] => ctx.map(_ => b)
        case c: Continue[Pre] => ctx.map(_ => c)
        case _: Loop[Pre] => None
        case Branch(branches) =>
          var c = ctx
          branches.flatMap { case (cond, stat) =>
            c = c.orElse(varying(cond))
            divergentExit(stat, c)
          }.headOption
        case Switch(expr, body) =>
          divergentExit(body, ctx.orElse(varying(expr)))
        case other =>
          other.subnodes.collect { case st: Statement[Pre] => st }
            .flatMap(divergentExit(_, ctx)).headOption
      }
    while (changed) { changed = false; walk(body, None) }
    check = true
    walk(body, None)
  }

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

  /** Sizes that the contract fixes, and static shared memory, beyond the launch
    * limits: reported here, as the precondition of the kernel would otherwise
    * be unsatisfiable.
    */
  private def checkStaticLimits(
      kernel: GpuKernel[Pre],
      known: Map[(IdxKind, Int), BigInt],
  ): Unit = {
    val cc = computeCapability.map { case (a, b) =>
      s"compute capability $a.$b"
    }.getOrElse("every compute capability")
    def get(k: IdxKind, d: Int): BigInt = known.getOrElse((k, d), BigInt(1))
    val threads = (0 until 3).map(get(BlockDim, _)).product
    if (threads > limits.maxThreadsPerBlock)
      throw LaunchLimitExceeded(
        kernel,
        s"$threads threads per block, but at most ${limits.maxThreadsPerBlock} are allowed ($cc)",
      )
    for (d <- 0 until 3) {
      if (get(BlockDim, d) > limits.maxBlockDim(d))
        throw LaunchLimitExceeded(
          kernel,
          s"blockDim.${dimNames(d)} == ${get(BlockDim, d)}, but at most ${limits
              .maxBlockDim(d)} is allowed ($cc)",
        )
      if (get(GridDim, d) > limits.maxGridDim(d))
        throw LaunchLimitExceeded(
          kernel,
          s"gridDim.${dimNames(d)} == ${get(GridDim, d)}, but at most ${limits
              .maxGridDim(d)} is allowed ($cc)",
        )
    }
    def bytes(t: Type[Pre]): Option[BigInt] =
      t.bits match {
        case vct.col.typerules.TypeSize.Exact(b) => Some(b / 8)
        case _ => None
      }
    val static =
      kernel.sharedMemory.collect {
        case GpuStaticSharedMemory(_, NewPointerArray(elem, dims, _)) =>
          (bytes(elem), dims.map(intValue)) match {
            case (Some(b), ds) if ds.forall(_.isDefined) =>
              b * ds.map(_.get).product
            case _ => BigInt(0)
          }
        case GpuStaticSharedMemory(_, NewNonNullPointer(elem, size, _)) =>
          (bytes(elem), intValue(size)) match {
            case (Some(b), Some(n)) => b * n
            case _ => BigInt(0)
          }
      }.sum
    if (static > limits.sharedPerBlock)
      throw LaunchLimitExceeded(
        kernel,
        s"$static bytes of static shared memory, but at most ${limits.sharedPerBlock} are allowed per block ($cc)",
      )
  }

  /** The limits of a launch (see CudaLimits), as part of the precondition of
    * the kernel: a launch must establish them, and a kernel whose contract
    * contradicts them has an unsatisfiable contract. Decision: shared memory
    * whose element size is unknown is not counted.
    */
  private def launchLimits(
      kernel: GpuKernel[Pre],
      blockDim: Vec,
      gridDim: Vec,
  ): Expr[Post] = {
    val cc = computeCapability.map { case (a, b) =>
      s"compute capability $a.$b"
    }.getOrElse("every compute capability")
    def at(what: String): Origin =
      kernel.o.where(context = s"the launch limit $what ($cc)")
    def bytes(t: Type[Post]): Option[BigInt] =
      t.bits match {
        case vct.col.typerules.TypeSize.Exact(b) => Some(b / 8)
        case _ => None
      }
    val sharedBytes: Seq[Expr[Post]] = kernel.sharedMemory.flatMap { mem =>
      implicit val o: Origin = mem.o
      mem match {
        case GpuDynamicSharedMemory(v) =>
          dynamicSharedSize.get(v).flatMap { size =>
            v.t.asPointer.flatMap(p => bytes(dispatch(p.element)))
              .map(b => size.get * const[Post](b))
          }
        case GpuStaticSharedMemory(_, init) =>
          init match {
            case NewPointerArray(elem, dims, _) =>
              bytes(dispatch(elem)).map(b =>
                dims.map(dispatch).foldLeft[Expr[Post]](const(b))(_ * _)
              )
            case NewNonNullPointer(elem, size, _) =>
              bytes(dispatch(elem)).map(b => dispatch(size) * const[Post](b))
            case _ => None
          }
      }
    }
    val threads = {
      implicit val o: Origin = at(
        s"threads per block <= ${limits.maxThreadsPerBlock}"
      )
      blockDim(0).get * blockDim(1).get * blockDim(2).get <=
        const[Post](limits.maxThreadsPerBlock)
    }
    val dims = (0 until 3).flatMap { d =>
      Seq(
        {
          implicit val o: Origin = at(
            s"blockDim.${dimNames(d)} <= ${limits.maxBlockDim(d)}"
          )
          blockDim(d).get <= const[Post](limits.maxBlockDim(d))
        }, {
          implicit val o: Origin = at(
            s"gridDim.${dimNames(d)} <= ${limits.maxGridDim(d)}"
          )
          gridDim(d).get <= const[Post](limits.maxGridDim(d))
        },
      )
    }
    val shared =
      if (sharedBytes.isEmpty)
        Nil
      else {
        implicit val o: Origin = at(
          s"shared memory per block <= ${limits.sharedPerBlock} bytes"
        )
        Seq(sharedBytes.reduce(_ + _) <= const[Post](limits.sharedPerBlock))
      }
    implicit val o: Origin = kernel.o
    foldStar(threads +: (dims ++ shared))
  }

  private def encodeKernel(kernel: GpuKernel[Pre]): Procedure[Post] = {
    implicit val o: Origin = kernel.o
    val contract = kernel.contract
    val blockDimVec = new Vec(BlockDim)
    val gridDimVec = new Vec(GridDim)
    checkKernelDim(kernel)
    kernel.body.foreach(checkBarrierUniformity)
    checkAtomicFences(kernel)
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
    checkStaticLimits(kernel, knownSizes)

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
                  Seq(
                    gridContext,
                    nonZeroThreads,
                    launchLimits(kernel, blockDimVec, gridDimVec),
                    kernelInvs,
                  ) ++ unfoldStar(contractRequires).filter(noShared)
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

  /** Where a return in the body of a kernel jumps to: the end of the body of
    * the thread. A return from the procedure would skip the proof that the
    * thread satisfies its postcondition.
    */
  private val returnTarget: ScopedStack[LabelDecl[Post]] = ScopedStack()

  private def dispatchBody(
      impl: Statement[Pre]
  )(implicit o: Origin): Statement[Post] =
    if (impl.collectFirst { case ret: Return[Pre] => ret }.isEmpty)
      dispatch(impl)
    else {
      val end = new LabelDecl[Post]()(o.where(name = "end_of_thread"))
      Block(Seq(
        returnTarget.having(end) { dispatch(impl) },
        Label[Post](
          end,
          Block(Nil),
          LoopInvariant(tt, None)(PanicBlame("There is no loop.")),
        ),
      ))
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
                  FramedProof(pre, dispatchBody(impl), post)(
                    ExtractedGPUBodyContractFail(kernel)
                  ),
                  contract.decreases.map(dispatch),
                )(PanicBlame(
                  "The decrease clause should fail on the kernel, not the extracted body"
                ))
              } else { dispatchBody(impl) }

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
    readOnlyObligations.get(stat) match {
      case Some((reads, barrier)) =>
        implicit val o: Origin = stat.o
        val asserts = readOnly(reads, barrier)
        val rewritten =
          stat match {
            // The condition of a loop is evaluated again after every
            // iteration (whose barriers may move permissions)
            case loop: Loop[Pre] =>
              val l = dispatchStatement(loop).asInstanceOf[Loop[Post]]
              Loop[Post](
                l.init,
                l.cond,
                l.update,
                l.contract,
                Block(l.body +: asserts),
              )(l.o)
            case other => dispatchStatement(other)
          }
        Block(asserts :+ rewritten)
      case None => dispatchStatement(stat)
    }

  private def dispatchStatement(stat: Statement[Pre]): Statement[Post] =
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
      case ret: Return[Pre] if returnTarget.nonEmpty =>
        Goto[Post](returnTarget.top.ref)(ret.o)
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
        val inv =
          ProcedureInvocation[Post](
            succ(kernel),
            (launch.blockDims ++ launch.gridDims ++ launch.args ++
              launch.sharedSizes).map(dispatch),
            Nil,
            Nil,
            launch.givenArgs.map { case (Ref(v), e) => (succ(v), dispatch(e)) },
            launch.yields.map { case (e, Ref(v)) => (dispatch(e), succ(v)) },
          )(launch.blame)
        launch.stream match {
          case None => inv
          case Some(stream) =>
            StreamInvocation[Post](
              dispatch(stream),
              launch.streamSources.map(dispatch),
              inv,
            )
        }
      case other => other.rewriteDefault()
    }
  }
}
