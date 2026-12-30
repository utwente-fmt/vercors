package vct.rewrite

import hre.util.ScopedStack
import vct.col.ast._
import vct.col.origin._
import vct.col.ref.Ref
import vct.col.rewrite.{Generation, Rewriter, RewriterBuilder}
import vct.col.util.AstBuildHelpers._
import vct.result.Message
import vct.result.VerificationError.UserError

import scala.collection.mutable

/** Functions of the GPU that contain a barrier, or use the index of the thread,
  * have no meaning outside a kernel. So their body is put at the place of each
  * call, and verified there. Their contract is not used.
  *
  * The value of a function is that of the `return` at its end. Another `return`
  * is not supported.
  */
case object InlineGpuFunctions extends RewriterBuilder {
  override def key: String = "inlineGpuFunctions"
  override def desc: String =
    "Inline the device functions with barriers, atomics or thread indices in kernels."

  case class EarlyReturn(call: Node[_], ret: Node[_]) extends UserError {
    override def code: String = "gpuFunctionReturn"
    override def text: String =
      Message.messagesInContext(
        call.o ->
          "This function has a barrier or an atomic, or uses the index of the thread, so its body is put here, ...",
        ret.o -> "... but that is only supported for a return at the end.",
      )
  }

  case class RecursiveGpuFunction(call: Node[_]) extends UserError {
    override def code: String = "gpuFunctionRecursive"
    override def text: String =
      call.o.messageInContext(
        "This function has a barrier or an atomic, or uses the index of the thread, so it cannot be recursive."
      )
  }

  case class WrongGpuFunctionCall(call: Node[_]) extends UserError {
    override def code: String = "gpuFunctionCall"
    override def text: String =
      call.o.messageInContext(
        "This function has a barrier or an atomic, or uses the index of the thread. It can only be called in a statement that always executes the call, such as `x = f(y);`, and not in a condition or a specification."
      )
  }
}

case class InlineGpuFunctions[Pre <: Generation]() extends Rewriter[Pre] {
  import InlineGpuFunctions._

  private var inlined: Set[Procedure[Pre]] = Set.empty

  /** The statements before the current one, from the calls in it */
  private val before: ScopedStack[mutable.ArrayBuffer[Statement[Post]]] =
    ScopedStack()
  private val active: ScopedStack[Procedure[Pre]] = ScopedStack()

  /** How to use a parameter that is a struct: it is a copy on the heap */
  private val structs
      : ScopedStack[Map[Variable[Pre], LocalHeapVariable[Post]]] = ScopedStack()

  private var called: Set[Procedure[Pre]] = Set.empty

  private def hasAtomic(p: Procedure[Pre]): Boolean =
    p.body.exists(_.exists {
      case _: GpgpuAtomicUpdate[Pre] | _: GpgpuAtomic[Pre] => true
    })

  private def needsKernel(n: Node[Pre]): Boolean =
    n.exists {
      case _: GpgpuBarrier[Pre] | _: GpgpuAtomicUpdate[Pre] |
          _: GpgpuAtomic[Pre] =>
        true
      case _: GpuThreadIdx[Pre] | _: GpuBlockIdx[Pre] | _: GpuBlockDim[Pre] |
          _: GpuGridDim[Pre] | _: GpuLinearId[Pre] =>
        true
      case inv: ProcedureInvocation[Pre] => inlined.contains(inv.ref.decl)
    }

  override def dispatch(program: Program[Pre]): Program[Post] = {
    val procedures = program.collect { case p: Procedure[Pre] => p }
    var changed = true
    while (changed) {
      val now = procedures.filter(_.body.exists(needsKernel)).toSet
      changed = now != inlined
      inlined = now
    }
    called =
      program.collect { case inv: ProcedureInvocation[Pre] => inv.ref.decl }
        .toSet
    super.dispatch(program)
  }

  override def dispatch(decl: Declaration[Pre]): Unit =
    decl match {
      // Without a call the body is not checked anywhere, so an atomic in it is
      // reported later on: it needs a kernel
      case p: Procedure[Pre]
          if inlined.contains(p) && (called.contains(p) || !hasAtomic(p)) =>
        p.drop()
      case other => super.dispatch(other)
    }

  override def dispatch(stat: Statement[Pre]): Statement[Post] =
    if (inlined.isEmpty)
      super.dispatch(stat)
    else
      stat match {
        case _: Eval[Pre] | _: Assign[Pre] | _: AssignInitial[Pre] =>
          val calls = mutable.ArrayBuffer[Statement[Post]]()
          val result = before.having(calls) { stat.rewriteDefault() }
          if (calls.isEmpty)
            result
          else
            Block(calls.toSeq :+ result)(stat.o)
        case other => before.having(null) { other.rewriteDefault() }
      }

  override def dispatch(e: Expr[Pre]): Expr[Post] =
    e match {
      case inv: ProcedureInvocation[Pre] if inlined.contains(inv.ref.decl) =>
        if (before.topOption.forall(_ == null))
          throw WrongGpuFunctionCall(inv)
        inline(inv)
      case Local(Ref(v)) if structs.exists(_.contains(v)) =>
        implicit val o: Origin = e.o
        structs.find(_.contains(v)).get(v)
          .get(PanicBlame("The parameter is a local."))
      // The operands on the right are not always evaluated
      case _: And[Pre] | _: Or[Pre] | _: Implies[Pre] | _: Select[Pre]
          if inlined.nonEmpty =>
        if (needsKernelCall(e))
          throw WrongGpuFunctionCall(e)
        e.rewriteDefault()
      case other => other.rewriteDefault()
    }

  private def needsKernelCall(n: Node[Pre]): Boolean =
    n.exists { case inv: ProcedureInvocation[Pre] =>
      inlined.contains(inv.ref.decl)
    }

  /** Replaces the return at the end by an assignment of the result. */
  private def withResult(
      stat: Statement[Pre],
      assign: Expr[Pre] => Statement[Post],
  ): Statement[Post] =
    stat match {
      case Return(e) =>
        val calls = mutable.ArrayBuffer[Statement[Post]]()
        val result = before.having(calls) { assign(e) }
        Block(calls.toSeq :+ result)(stat.o)
      case s @ Scope(locals, body) =>
        variables.collect { locals.foreach(dispatch) } match {
          case (vars, _) => Scope(vars, withResult(body, assign))(s.o)
        }
      case b @ Block(stats) if stats.nonEmpty =>
        Block(stats.init.map(dispatch) :+ withResult(stats.last, assign))(b.o)
      case b @ Branch(branches) if b.exists { case _: Return[Pre] => true } =>
        Branch(branches.map { case (c, s) =>
          (before.having(null) { dispatch(c) }, withResult(s, assign))
        })(b.o)
      case other => dispatch(other)
    }

  private def tailReturns(stat: Statement[Pre]): Seq[Statement[Pre]] =
    stat match {
      case r: Return[Pre] => Seq(r)
      case Scope(_, body) => tailReturns(body)
      case Block(stats) if stats.nonEmpty => tailReturns(stats.last)
      case Branch(branches) => branches.flatMap(b => tailReturns(b._2))
      case _ => Nil
    }

  private def isStruct(t: Type[Pre]): Boolean = t.asByValueClass.isDefined

  private def inline(inv: ProcedureInvocation[Pre]): Expr[Post] = {
    implicit val o: Origin = inv.o
    val proc = inv.ref.decl
    if (active.exists(_ == proc))
      throw RecursiveGpuFunction(inv)
    val body = proc.body.get
    val tails = tailReturns(body)
    body.foreach {
      case r: Return[Pre] if !tails.exists(_ eq r) => throw EarlyReturn(inv, r)
      case _ =>
    }
    val calls = before.top
    val args = inv.args.map(dispatch)

    def declare(
        t: Type[Pre],
        name: Origin,
    ): Either[Variable[Post], LocalHeapVariable[Post]] =
      if (isStruct(t))
        Right(
          new LocalHeapVariable[Post](TNonNullPointer(dispatch(t), None))(name)
        )
      else
        Left(new Variable[Post](dispatch(t))(name))

    def value(v: Either[Variable[Post], LocalHeapVariable[Post]]): Expr[Post] =
      v match {
        case Left(v) => v.get
        case Right(v) => v.get(PanicBlame("This is a local."))
      }
    def set(
        v: Either[Variable[Post], LocalHeapVariable[Post]],
        e: Expr[Post],
    ): Seq[Statement[Post]] =
      v match {
        case Left(v) => Seq(LocalDecl(v), assignLocal(v.get, e))
        case Right(h) =>
          Seq(HeapLocalDecl(h), Assign(value(v), e)(AssignLocalOk))
      }

    val void = proc.returnType == TVoid[Pre]()
    val result = declare(
      if (void)
        TInt[Pre]()
      else
        proc.returnType,
      o.where(name = "result"),
    )
    val stats = variables.scope {
      labelDecls.scope {
        localHeapVariables.scope {
          val params = proc.args.map(p => declare(p.t, p.o))
          val heap =
            proc.args.zip(params).collect { case (p, Right(h)) => p -> h }.toMap
          // (these are declared by a statement)
          variables.collect {
            proc.args.zip(params).foreach {
              case (p, Left(v)) => variables.succeed(p, v)
              case _ =>
            }
          }
          active.having(proc) {
            structs.having(heap) {
              params.zip(args).flatMap { case (p, a) => set(p, a) } :+
                withResult(
                  body,
                  e =>
                    if (void)
                      Block(Nil)
                    else
                      Assign(value(result), dispatch(e))(AssignLocalOk),
                )
            }
          }
        }
      }
    }
    result match {
      case _ if void =>
      case Left(v) => calls += LocalDecl(v)
      case Right(h) => calls += HeapLocalDecl(h)
    }
    calls ++= stats
    if (void)
      Void()
    else
      value(result)
  }
}
