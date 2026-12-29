package vct.rewrite

import hre.util.ScopedStack
import vct.col.ast._
import vct.col.origin._
import vct.col.ref.Ref
import vct.col.resolve.ctx.Referrable
import vct.col.rewrite.{Generation, Rewriter, RewriterBuilder}
import vct.col.util.AstBuildHelpers._
import vct.col.util.SuccessionMap
import vct.result.VerificationError.UserError
import vct.rewrite.util.InlineArrays

case object EncodeByValueClassUsage extends RewriterBuilder {
  override def key: String = "encodeByValueClassUsage"

  override def desc: String =
    "Initialise ByValueClasses when they are declared and copy them whenever they're read"

  private case class ClassCopyInAssignmentFailed(
      blame: Blame[PointerDerefError],
      assign: Node[_],
      clazz: ByValueClass[_],
      field: InstanceField[_],
  ) extends Blame[ClassDerefError] {
    override def blame(error: ClassDerefError): Unit = {
      if (blame.isInstanceOf[PanicBlame]) {
        // There is no blame to report this to, but it must not be ignored
        throw NoPermissionToCopy(
          CopyClassFailed(assign, clazz, Referrable.originNameOrEmpty(field))
        )
      } else {
        blame.blame(
          CopyClassFailed(assign, clazz, Referrable.originNameOrEmpty(field))
        )
      }
    }
  }

  private case class ClassCopyInCallFailed(
      blame: Blame[PointerDerefError],
      inv: Invocation[_],
      clazz: ByValueClass[_],
      field: InstanceField[_],
  ) extends Blame[ClassDerefError] {
    override def blame(error: ClassDerefError): Unit = {
      blame.blame(
        CopyClassFailedBeforeCall(inv, clazz, Referrable.originName(field))
      )
    }
  }

  private case class NoPermissionToCopy(failure: VerificationFailure)
      extends UserError {
    override def code: String = "copyClassFailed"
    override def text: String = failure.toString
  }

  case class UnsupportedStructPerm(o: Origin) extends UserError {
    override def code: String = "unsupportedStructPerm"
    override def text: String =
      o.messageInContext(
        "Shorthand for Permissions for structs not possible, since the struct has a cyclic reference"
      )
  }

  case class UnsupportedArrayCopy(f: InstanceField[_], o: Origin)
      extends UserError {
    override def code: String = "unsupportedArrayCopy"
    override def text: String =
      o.messageInContext(
        s"This copies a struct with an array inside (${Referrable.originNameOrEmpty(f)}), which is only supported for CUDA, " +
          "for an array of numbers with one dimension and a constant size"
      )
  }

  /** There is no permission for the elements of an array inside a struct */
  private case class ArrayCopyFailed(
      blame: Blame[ClassDerefError],
      field: Deref[_],
  ) extends Blame[VerificationFailure] {
    override def blame(error: VerificationFailure): Unit =
      blame.blame(InsufficientPermission(field))
  }

  private sealed class CopyContext

  private case class InCall(invocation: Invocation[_]) extends CopyContext

  private case class InAssignmentExpression(assignment: AssignExpression[_])
      extends CopyContext

  private case class InAssignmentStatement(assignment: Assign[_])
      extends CopyContext

}

case class EncodeByValueClassUsage[Pre <: Generation]() extends Rewriter[Pre] {

  import EncodeByValueClassUsage._

  private val classCreationMethodsSucc
      : SuccessionMap[TByValueClass[Pre], Procedure[Post]] = SuccessionMap()
  private val heapLocalArgSucc
      : SuccessionMap[Variable[Pre], LocalHeapVariable[Post]] = SuccessionMap()
  private val inContract: ScopedStack[Unit] = ScopedStack()

  // Duplicated in LowerHeapVariables, keep in sync
  def makeClassCreationMethod(t: TByValueClass[Pre]): Procedure[Post] = {
    implicit val o: Origin = t.cls.decl.o

    globalDeclarations.declare(withResult((result: Result[Post]) =>
      procedure[Post](
        blame = AbstractApplicable,
        contractBlame = TrueSatisfiable,
        returnType = dispatch(t),
        ensures = UnitAccountedPredicate(
          unwrapClassPerm(result, Perm(_, WritePerm()), t) &*
            inlineArrays(result, t)
        ),
        decreases = Some(DecreasesClauseNoRecursion[Post]()),
      )
    ))
  }

  override def dispatch(node: Statement[Pre]): Statement[Post] = {
    implicit val o: Origin = node.o
    node match {
      case assign: Assign[Pre] =>
        val target = dispatch(assign.target)
        assign.target.t match {
          case t: TByValueClass[Pre] =>
            doCopy(assign.value, target, t, InAssignmentStatement(assign))
          case _ => assign.rewrite(target = target)
        }
      case _ => node.rewriteDefault()
    }
  }

  private def hasEffects(e: Expr[Post]): Boolean =
    e.exists {
      case _: AssignExpression[Post] | _: With[Post] | _: Then[Post] |
          _: ScopedExpr[Post] =>
        true
      case _: ProcedureInvocation[Post] | _: MethodInvocation[Post] => true
    }

  private def copyClassValue2(
      obj: Expr[Post],
      t: TByValueClass[Pre],
      target: Expr[Post],
      blame: InstanceField[Pre] => Blame[ClassDerefError],
  ): Statement[Post] = {
    implicit val o: Origin = obj.o
    // The target occurs once for every member below, so evaluate it only once
    // if that matters, as in a[i++] = s
    if (hasEffects(target)) {
      val tv = new Variable[Post](dispatch(t))(o.where(name = "target"))
      return Scope(
        Seq(tv),
        Block(Seq(
          assignLocal(tv.get, target),
          copyClassValue2(obj, t, tv.get, blame),
        )),
      )
    }
    val ov = new Variable[Post](dispatch(t))(o.where(name = "original"))
    val children = t.cls.decl.decls.collect { case f: InstanceField[Pre] =>
      f.t match {
        case inner: TByValueClass[Pre] =>
          copyClassValue2(
            Deref[Post](ov.get, succ(f))(blame(f)),
            inner,
            Deref[Post](target, succ(f))(DerefAssignTarget),
            blame,
          )
        case _ if InlineArrays.unsupportedCopy(f) =>
          throw UnsupportedArrayCopy(f, o)
        case _ if InlineArrays.size(f).isDefined =>
          // The copy keeps its own array, which gets the values
          val size = InlineArrays.size(f).get
          val source = Deref[Post](ov.get, succ(f))(blame(f))
          val copy = Deref[Post](target, succ(f))(DerefAssignTarget)
          val noPermission = ArrayCopyFailed(blame(f), source)
          Block[Post](Seq(
            Assert(InlineArrays.readable(source, size))(noPermission),
            Exhale(InlineArrays.elements(copy, size, WritePerm()))(
              noPermission
            ),
            Inhale(InlineArrays.copied(copy, source, size)),
          ))
        case _ =>
          Assign[Post](
            Deref[Post](target, succ(f))(DerefAssignTarget),
            Deref[Post](ov.get, succ(f))(blame(f)),
          )(AssignLocalOk)
      }
    }
    Scope(Seq(ov), Block(assignLocal(ov.get, obj) +: children))
  }

  /** The arrays inside a new struct */
  private def inlineArrays(obj: Expr[Post], t: TByValueClass[Pre])(
      implicit o: Origin
  ): Expr[Post] =
    foldStar(t.cls.decl.decls.collect { case f: InstanceField[Pre] =>
      val field =
        Deref[Post](obj, succ(f))(PanicBlame("Field permission is framed"))
      f.t match {
        case inner: TByValueClass[Pre] => inlineArrays(field, inner)
        case _ =>
          InlineArrays.size(f).map(InlineArrays.created(field, _))
            .getOrElse(tt[Post])
      }
    })

  // Duplicated in LowerHeapVariables, keep in sync
  private def unwrapClassPerm(
      obj: Expr[Post],
      perm: Location[Post] => Expr[Post],
      structType: TByValueClass[Pre],
      visited: Seq[TByValueClass[Pre]] = Seq(),
  ): Expr[Post] = {
    if (visited.contains(structType))
      throw UnsupportedStructPerm(
        obj.o
      ) // We do not allow this notation for recursive structs
    implicit val o: Origin = obj.o
    val blame = PanicBlame("Field permission is framed")
    val fields = structType.cls.decl.decls.collect {
      case f: InstanceField[Pre] => f
    }
    val newFieldPerms = fields.map(member => {
      val loc = FieldLocation[Post](obj, succ(member))
      member.t match {
        case inner: TByValueClass[Pre] =>
          unwrapClassPerm(
            Deref[Post](obj, succ(member))(blame),
            perm,
            inner,
            structType +: visited,
          )
        case _ => perm(loc)
      }
    })

    foldStar(newFieldPerms)
  }

  override def dispatch(node: Expr[Pre]): Expr[Post] = {
    implicit val o: Origin = node.o
    node match {
      case NewObject(Ref(cls: ByValueClass[Pre])) =>
        val t = TByValueClass[Pre](cls.ref, Seq())
        procedureInvocation[Post](
          TrueSatisfiable,
          classCreationMethodsSucc
            .getOrElseUpdate(t, makeClassCreationMethod(t)).ref,
        )
      case Perm(ByValueClassLocation(e), p) =>
        val permission = dispatch(p)
        unwrapClassPerm(
          dispatch(e),
          Perm(_, permission),
          e.t.asByValueClass.get,
        )
      case Value(ByValueClassLocation(e)) =>
        unwrapClassPerm(dispatch(e), Value(_), e.t.asByValueClass.get)
      case AutoValue(ByValueClassLocation(e)) =>
        unwrapClassPerm(dispatch(e), AutoValue(_), e.t.asByValueClass.get)
      // Only doing this for TNonNullPointer pointers since those originate from the frontend and users can define heap variables of the normal TPointer pointer type
      case Perm(
            pl @ PointerLocation(
              dhv @ DerefHeapVariable(
                Ref(
                  WithExactType(
                    v,
                    _: TNonNullPointer[Pre] | _: TNonNullConstPointer[Pre],
                  )
                )
              )
            ),
            p,
          ) =>
        val t = v.t.asPointer.get
        if (t.element.asByValueClass.isDefined) {
          val newV: Ref[Post, HeapVariable[Post]] = succ(v)
          val newP = dispatch(p)
          Perm(HeapVariableLocation(newV), newP) &* Perm(
            PointerLocation(DerefHeapVariable(newV)(dhv.blame))(pl.blame),
            newP,
          )
        } else { node.rewriteDefault() }
      case assign: PreAssignExpression[Pre] =>
        val target = dispatch(assign.target)
        assign.t match {
          case t: TByValueClass[Pre] if hasEffects(target) =>
            val tv = new Variable[Post](dispatch(t))(o.where(name = "target"))
            ScopedExpr(
              Seq(tv),
              With(
                Block(Seq(
                  assignLocal(tv.get, target),
                  doCopy(
                    assign.value,
                    tv.get,
                    t,
                    InAssignmentExpression(assign),
                  ),
                )),
                tv.get,
              ),
            )
          case t: TByValueClass[Pre] =>
            With(
              doCopy(assign.value, target, t, InAssignmentExpression(assign)),
              target,
            )
          case _ => assign.rewrite(target = target)
        }
      case invocation: Invocation[Pre] =>
        val (copies, newInvocation) = copyArgs(invocation)
        if (copies.isEmpty)
          newInvocation
        else
          ScopedExpr(
            copies.map(_._1),
            copies.flatMap(_._2) match {
              case Nil => newInvocation
              case giveUp => Then(newInvocation, Block(giveUp))
            },
          )
      case Local(Ref(v))
          if inContract.isEmpty && heapLocalArgSucc.contains(v) =>
        heapLocalArgSucc(v).get(PanicBlame(
          "Missing permission to procedure argument of struct type, no suitable blame available"
        ))
      case _ => node.rewriteDefault()
    }
  }

  override def dispatch(decl: Declaration[Pre]): Unit = {
    implicit val o: Origin = decl.o
    decl match {
      // TODO: AS: This transformation should be moved to LangCToCol to get proper blames
      case proc: Procedure[Pre] =>
        val byValueArgs = proc.args.filter(_.t.asByValueClass.isDefined)
        globalDeclarations.succeed(
          proc,
          proc.rewrite(
            body = proc.body.map(b =>
              Scope(
                Nil,
                localHeapVariables.scope {
                  Block(byValueArgs.flatMap { v =>
                    val newVar =
                      new LocalHeapVariable(
                        TNonNullPointer(dispatch(v.t), None)
                      )
                    heapLocalArgSucc(v) = newVar
                    Seq(
                      HeapLocalDecl(newVar),
                      Assign(
                        newVar.get(PanicBlame(
                          "Should always have access to local variable just after declaration"
                        )),
                        Local[Post](succ(v)),
                      )(AssignLocalOk),
                    )
                  } :+ dispatch(b))
                },
              )
            ),
            contract = inContract.having(()) { dispatch(proc.contract) },
          ),
        )
      case _ => super.dispatch(decl)
    }
  }

  /** The arguments of a call that are structs are copied. The copies do not
    * exist any more after the call, so the permission to them that the contract
    * gives back is given up. That is not needed, but the backend has to
    * consider all permissions that there are, whenever it uses one. Returns the
    * variables for the copies, with the statements that give up the
    * permissions.
    */
  private def copyArgs(
      invocation: Invocation[Pre]
  ): (Seq[(Variable[Post], Seq[Statement[Post]])], Expr[Post]) = {
    val copies: Seq[Option[(Variable[Post], Expr[Post])]] = invocation.args
      .map { a =>
        implicit val o: Origin = a.o
        a.t match {
          case t: TByValueClass[Pre] =>
            val v = new Variable(dispatch(t))(o.where(name = "copy"))
            Some((
              v,
              With(
                Assign(
                  v.get,
                  procedureInvocation[Post](
                    TrueSatisfiable,
                    classCreationMethodsSucc
                      .getOrElseUpdate(t, makeClassCreationMethod(t)).ref,
                  ),
                )(AssignLocalOk),
                With(doCopy(a, v.get, t, InCall(invocation)), v.get),
              ),
            ))
          case _ => None
        }
      }
    val params: Seq[Option[Variable[Pre]]] =
      invocation match {
        case inv: ProcedureInvocation[Pre] => inv.ref.decl.args.map(Some(_))
        case _ => invocation.args.map(_ => None)
      }
    val giveUps = invocation.args.zip(copies).zip(params).collect {
      case ((a, Some((v, _))), param) =>
        implicit val o: Origin = a.o
        val statements = param.toSeq.flatMap(p =>
          giveUp(
            invocation,
            { case Local(Ref(`p`)) => true; case _ => false },
            a.t.asInstanceOf[TByValueClass[Pre]],
            v.get,
            onlyEnsures = false,
          )
        )
        (v, statements)
    }
    val newInvocation = invocation
      .rewrite(args = invocation.args.zip(copies).map {
        case (_, Some((_, copy))) => copy
        case (a, None) => dispatch(a)
      })
    (giveUps, newInvocation)
  }

  /** Gives up the write permissions that a call certainly gives back to the
    * members of a struct that does not exist any more.
    */
  private def giveUp(
      invocation: Invocation[Pre],
      isStruct: Expr[Pre] => Boolean,
      t: TByValueClass[Pre],
      struct: Expr[Post],
      onlyEnsures: Boolean,
  )(implicit o: Origin): Seq[Statement[Post]] =
    invocation match {
      case inv: ProcedureInvocation[Pre] =>
        val proc = inv.ref.decl
        val ensured =
          unfoldPredicate(proc.contract.ensures).flatMap(unfoldStar) ++
            (if (onlyEnsures)
               Nil
             else
               unfoldStar(proc.contract.contextEverywhere))
        ensured.collect {
          case Perm(FieldLocation(obj, Ref(f)), WritePerm())
              if isStruct(obj) && t.cls.decl.decls.contains(f) =>
            f
        }.distinct
          .map(f =>
            Exhale(
              Perm(FieldLocation[Post](struct, succ(f)), WritePerm[Post]())
            )(PanicBlame("The postcondition of the call gives this permission"))
          )
      case _ => Nil
    }

  private def doCopy(
      e: Expr[Pre],
      target: Expr[Post],
      t: TByValueClass[Pre],
      context: CopyContext,
  ): Statement[Post] =
    e match {
      case assign: PreAssignExpression[Pre] =>
        val innerTarget = dispatch(assign.target)
        Block(Seq(
          doCopy(assign.value, innerTarget, t, InAssignmentExpression(assign)),
          doCopy(assign.value, target, t, context),
        ))(assign.o)
      case invocation: Invocation[Pre] =>
        implicit val o: Origin = e.o
        val (copies, newInvocation) = copyArgs(invocation)
        val result = new Variable(dispatch(t))(o.where(name = "result"))
        val resultGiveUp = giveUp(
          invocation,
          { case Result(_) => true; case _ => false },
          t,
          result.get,
          onlyEnsures = true,
        )
        Scope(
          copies.map(_._1) :+ result,
          Block(
            Seq(
              Assign(result.get, newInvocation)(AssignLocalOk),
              rewriteInCopyContext2(
                result.get,
                InvocationBlameAdapter(invocation.blame),
                t,
                target,
                context,
              ),
            ) ++ copies.flatMap(_._2) ++ resultGiveUp
          ),
        )
      case dp @ DerefPointer(_) =>
        rewriteInCopyContext2(dispatch(dp), dp.blame, t, target, context)
      case ps @ PointerSubscript(_, _) =>
        rewriteInCopyContext2(dispatch(ps), ps.blame, t, target, context)
      case deref @ Deref(_, _) =>
        // TODO: Improve blame message here
        copyClassValue2(deref.rewriteDefault(), t, target, f => deref.blame)
      case Then(value, post) =>
        Block(Seq(doCopy(value, target, t, context), dispatch(post)))(e.o)
      case With(pre, value) =>
        Block(Seq(dispatch(pre), doCopy(value, target, t, context)))(e.o)
      case Local(Ref(v)) if heapLocalArgSucc.contains(v) =>
        rewriteInCopyContext2(
          heapLocalArgSucc(v).get(PanicBlame(
            "Missing permission to procedure argument of struct type, no suitable blame available"
          ))(e.o),
          PanicBlame(
            "Failed to copy struct that originated from a procedure argument, no suitable blame available"
          ),
          t,
          target,
          context,
        )
      case _ =>
        println(e)
        ???
    }

  private def rewriteInCopyContext2(
      e: Expr[Post],
      blame: Blame[PointerDerefError],
      t: TByValueClass[Pre],
      target: Expr[Post],
      context: CopyContext,
  ): Statement[Post] = {
    val cls = t.cls.decl.asInstanceOf[ByValueClass[Pre]]

    context match {
      case InCall(invocation) =>
        copyClassValue2(
          e,
          t,
          target,
          f => ClassCopyInCallFailed(blame, invocation, cls, f),
        )
      case InAssignmentExpression(assignment) =>
        copyClassValue2(
          e,
          t,
          target,
          f => ClassCopyInAssignmentFailed(blame, assignment, cls, f),
        )
      case InAssignmentStatement(assignment) =>
        copyClassValue2(
          e,
          t,
          target,
          f => ClassCopyInAssignmentFailed(blame, assignment, cls, f),
        )
    }
  }
}
