package vct.col.rewrite

import com.typesafe.scalalogging.LazyLogging
import hre.util.ScopedStack
import vct.col.ast.{Variable, _}
import vct.col.ast.util.ExpressionEqualityCheck.{
  AskSMTSolver,
  Neg,
  Pos,
  isValidSymbolicTerm,
}
import vct.col.ast.util.{AnnotationVariableInfoGetter, ExpressionEqualityCheck}
import vct.col.rewrite.util.Comparison
import vct.col.origin.{LabelContext, Origin, PanicBlame, PreferredName}
import vct.col.print.{Ctx, Group, Keywords}
import vct.col.ref.Ref
import vct.col.rewrite.SimplifyNestedQuantifiers.{
  InvalidTrigger,
  InvalidTriggerPair,
  NotAllowedInTrigger,
  NotAllowedInTriggerSet,
}
import vct.col.rewrite.error.ExtraNode
import vct.col.util.AstBuildHelpers._
import vct.col.util.{AstBuildHelpers, Substitute}
import vct.result.Message
import vct.result.VerificationError.{Unreachable, UserError}

import scala.collection.mutable
import scala.collection.mutable.ArrayBuffer
import scala.annotation.nowarn

/** This rewrite pass simplifies expressions of roughly this form: forall(i,j:
  * Int . 0 <= i < i_max && 0 <= j < j_max; xs[a*(i_max*j + i) + b]) and
  * collapses it into a single forall: forall(k: Int. b <= k <= i_max*j_max*a +
  * b && k % a == 0; xs[k])
  *
  * We also check on if a quantifier takes just a single value. E.g. forall(i,j:
  * Int; i == 5 && i < n && i <= j && j < 5; xs[j+i]) ====> 5 < n ==> forall(int
  * j; 0 <= j < 5; xs[j])
  *
  * and if a quantifier isn't in the "body" of the forall. E.g. forall(i,j: Int.
  * 1 <= i && i< n && 0 < j; xs[j]>0) ====> n > 1 ==> forall(j: Int; 0 < j;
  * xs[j] >0)
  */
case object SimplifyNestedQuantifiers extends RewriterBuilder {
  override def key: String = "simplifyNestedQuantifiers"

  override def desc: String = "Simplify nested quantifiers."

  case class NotAllowedInTrigger(e: Expr[_]) extends UserError {
    override def code: String = "notAllowedInTrigger"

    override def text: String =
      e.o.messageInContext(
        "Arithmetic and logic operators are not allowed in triggers."
      )
  }

  case class NotAllowedInTriggerSet(e: Expr[_]) extends UserError {
    override def code: String = "notAllowedInTrigger"

    override def text: String =
      e.o.messageInContext(
        "We tried to rewrite multiple trigger sets for this forall, but that is only possible if they contain exactly the same" +
          " arithmetic or special expressions."
      )
  }

  case class InvalidTrigger(e: Expr[_], reasons: Seq[FailReason])
      extends UserError {
    override def code: String = "invalidTrigger"

    override def text: String =
      e.o.messageInContext(
        "We did not succeed in rewriting this part of the trigger. Because of the following reason:"
      ) ++ reasons.collectFirst { case r: VarNoUpperBound => Seq(r) }
        .getOrElse(reasons).head.text
  }

  case class InvalidTriggerPair(e1: Expr[_], e2: Expr[_]) extends UserError {
    override def code: String = "invalidTrigger"

    override def text: String =
      e1.o.messageInContext(
        "We cannot rewrite this pair of triggers, which contain arithmetic," +
          " because the quantifier variables are not partitioned."
      )
  }

  private class MyCtx extends Ctx {
    override def name(decl: Declaration[_]): String = {
      val name = names
        .getOrElse(decl, s"${decl.o.getPreferredNameOrElse().camel}")
      if ((inSpec || syntax == Ctx.PVL) && Keywords.SPEC.contains(name))
        "`" + name + "`"
      else
        name
    }
  }

  def inLineString(e: Node[_]): String = {
    implicit val ctx: Ctx = new MyCtx()
    Group(e.show(ctx)).toStringWithContext(ctx)
  }

}

// Reasons for not rewriting
trait FailReason {
  def text: String
}
case class SpecialOperators(pattern: Expr[_]) extends FailReason {
  def text: String =
    pattern.o.messageInContext(
      "This pattern contains operators that are not allowed in triggers, and which we cannot rewrite"
    )
}
case class NotLinear(pattern: Expr[_], nonlinearBlame: Expr[_])
    extends FailReason {
  def text: String =
    Message.messagesInContext(
      pattern.o -> "We cannot rewrite this pattern ...",
      nonlinearBlame.o -> "... since this part is not linear",
    )
}
case class VarNotMentioned(v: Variable[_], pattern: Expr[_])
    extends FailReason {
  def text: String =
    Message.messagesInContext(
      pattern.o -> "This pattern does not mention the variable...",
      v.o -> "... which is needed to rewrite the pattern",
    )
}
case class VarNoBound(v: Variable[_], pattern: Expr[_]) extends FailReason {
  def text: String =
    Message.messagesInContext(
      pattern.o -> "This pattern needs lower bounds for all its vars...",
      v.o -> "... but this var has no lower bound",
    )
}

case class VarNoUpperBound(
    v: Variable[_],
    pattern: Expr[_],
    permutation: Seq[Variable[_]],
) extends FailReason {
  def text: String =
    Message.messagesInContext(
      permutation.head.o ->
        ("For this permutation " +
          permutation.map(_.o.getPreferredNameOrElse().camel).mkString(", ")),
      v.o -> ".. we need an upperbound for this var to rewrite correctly",
    )
}

case class VarNotProvableZero(
    v: Variable[_],
    e: Expr[_],
    pattern: Expr[_],
    permutation: Seq[Variable[_]],
) extends FailReason {
  def text: String =
    Message.messagesInContext(
      permutation.head.o ->
        ("For this permutation " +
          permutation.map(SimplifyNestedQuantifiers.inLineString(_))
            .mkString(", ")),
      v.o -> ".. for this var ..",
      e.o ->
        s"... we cannot prove that this coefficient (${SimplifyNestedQuantifiers.inLineString(e)}) is never zero",
    )
}
case class CannotFindSuitableBound(
    x0: Variable[_],
    a0: Expr[_],
    x1: Variable[_],
    a1: Expr[_],
    pattern: Expr[_],
    permutation: Seq[Variable[_]],
) extends FailReason {
  def text: String =
    Message.messagesInContext(
      permutation.head.o ->
        ("For this permutation " +
          permutation.map(_.o.getPreferredNameOrElse().camel).mkString(", ")),
      x0.o ->
        s"... we could not prove that this var with stride (${SimplifyNestedQuantifiers
            .inLineString(a0)}) ...",
      x1.o ->
        s"... does not interfere with the stride (${SimplifyNestedQuantifiers.inLineString(a1)})  of this var.",
    )
}

case class SimplifyNestedQuantifiers[Pre <: Generation]()
    extends Rewriter[Pre] with LazyLogging {

  val SimplifyNestedQuantifiersOrigin: Origin = Origin(
    Seq(PreferredName(Seq("unknown")), LabelContext("simplification"))
  )

  private def QuantifierOrigin(name: String): Origin =
    Origin(Seq(PreferredName(Seq(name)), LabelContext("simplification")))

  private implicit val o: Origin = SimplifyNestedQuantifiersOrigin

  private def one: IntegerValue[Pre] = IntegerValue(1)

  private var equalityChecker: ExpressionEqualityCheck[Pre] =
    ExpressionEqualityCheck()
  private var topLevel: Boolean = false
  private var infoGetter: AnnotationVariableInfoGetter[Pre] =
    new AnnotationVariableInfoGetter[Pre]()
  val extraInfo: ScopedStack[Option[AnnotationVariableInfoGetter[Pre]]] =
    ScopedStack()
  var requiresInfo: Option[AnnotationVariableInfoGetter[Pre]] = None

  def gatherAssigns[G](n: Node[G]): Set[SymbolicTerm[G]] = {
    n.flatCollect {
      case Assign(t: SymbolicTerm[G], _) if isValidSymbolicTerm(t) => Set(t)
      case PreAssignExpression(t: SymbolicTerm[G], _)
          if isValidSymbolicTerm(t) =>
        Set(t)
      case PostAssignExpression(t: SymbolicTerm[G], _)
          if isValidSymbolicTerm(t) =>
        Set(t)
      case inv: InvokeProcedure[G] => gatherYields(inv.yields)
      case inv: InvokeConstructor[G] => gatherYields(inv.yields)
      case inv: InvokeMethod[G] => gatherYields(inv.yields)
      case inv: ProcedureInvocation[G] => gatherYields(inv.yields)
      case inv: MethodInvocation[G] => gatherYields(inv.yields)
      case inv: ConstructorInvocation[G] => gatherYields(inv.yields)
      case inv: FunctionInvocation[G] => gatherYields(inv.yields)
      case inv: InstanceFunctionInvocation[G] => gatherYields(inv.yields)
    }.toSet
  }

  def gatherYields[G](
      yields: Seq[(Expr[G], Ref[G, Variable[G]])]
  ): Set[SymbolicTerm[G]] = {
    yields.collect { case (l @ Local(_), _) => l }.toSet
  }

  override def dispatch(e: Expr[Pre]): Expr[Post] = {
    e match {
      // Consider elements of top level stars and ands also toplevel
      case e: Star[Pre] if topLevel =>
        val left = dispatch(e.left)
        topLevel = true
        val right = dispatch(e.right)
        topLevel = true
        Star(left, right)(e.o)
      case e: And[Pre] if topLevel =>
        val left = dispatch(e.left)
        topLevel = true
        val right = dispatch(e.right)
        topLevel = true
        And(left, right)(e.o)
      case e: Exists[Pre] => e.rewriteDefault()
      case e: TriggeredQuantifier[Pre] =>
        topLevel = false
        val quantifierInfo = new AnnotationVariableInfoGetter[Pre]()
        getIndependentInfo(e).foreach(quantifierInfo.addInfo)
        extraInfo.having(Some(quantifierInfo)) {
          equalityChecker = ExpressionEqualityCheck(
            Some(infoGetter.finalInfo(extraInfo.toSeq.flatten))
          )
          rewriteQuantfier(e)
        }
      case e: Implies[Pre] if topLevel && e.right.collectFirst {
            case _: TriggeredQuantifier[_] => ()
          }.isDefined =>
        val oldInfoGetter = infoGetter.clone()
        // This makes sure the left side gets added as extra info, since it is considered top level
        val left = dispatch(e.left)
        topLevel = false
        val right = dispatch(e.right)
        // Reset the scoped info from the implies
        infoGetter = oldInfoGetter
        Implies(left, right)(e.o)
      case other if topLevel =>
        infoGetter.addInfo(other)
        topLevel = false
        other.rewriteDefault()
      case other => other.rewriteDefault()
    }
  }

  def getIndependentInfo(e: TriggeredQuantifier[Pre]): Seq[Expr[Pre]] = {
    val (conditions, main) = unfoldImplies[Pre](e.body)
    val independentConditions = conditions
      .filter(indepOf[Pre](e.bindings.toSet, _))
    independentConditions
  }

  def rewriteQuantfier(e: TriggeredQuantifier[Pre]): Expr[Post] = {
    rewriteLinearArray(e) match {
      case None =>
        val res = e.rewriteDefault()
        res match {
          case Starall(_, Nil, _) =>
            val trigger = e.o.inlineContext(false).map(_.last)
              .getOrElse("unknown context")
            // Do not warn for generated non-user code
            if (trigger != "(empty source region)") {
              logger.warn(
                f"The quantifier ${e.o.shortPositionText}: '${trigger}' contains no triggers"
              )
            }
          case Forall(_, Nil, body) =>
            val trigger = e.o.inlineContext(false).map(_.last)
              .getOrElse("unknown context")
            // Do not warn for generated non-user code
            if (trigger != "(empty source region)") {
              logger.warn(
                f"The quantifier ${e.o.shortPositionText}: '${trigger}' contains no triggers"
              )
            }
          case _ =>
        }
        res
      case Some(newE) => newE
    }
  }

  override def dispatch(decl: Declaration[Pre]): Unit =
    decl match {
      case proc: Procedure[Pre] =>
        globalDeclarations.succeed(
          proc, {
            labelDecls.scope {
              val (contract, body) = dispatchContract(proc.contract, proc.body)
              proc.rewrite(contract = contract, body = body)
            }
          },
        )
      case decl => allScopes.anySucceed(decl, decl.rewriteDefault())
    }

  override def dispatch(stat: Statement[Pre]): Statement[Post] = {
    stat match {
      case Exhale(_) =>
      case Inhale(_) =>
      case Assert(_) =>
      case Assume(_) =>
      case proof: FramedProof[Pre] => return checkFramedProof(proof)
      case loop: Loop[Pre] => return checkLoop(loop)
      case _ => return stat.rewriteDefault()
    }
    topLevel = true
    infoGetter.setupInfo()
    val result = stat.rewriteDefault()
    topLevel = false
    result
  }

  def checkLoop(loop: Loop[Pre]): Loop[Post] = {
    val contract = dispatch(loop.contract)
    val info = requiresInfo
    val body =
      if (requiresInfo.isDefined) {
        val assigns = gatherAssigns(loop.body)
        requiresInfo.foreach(_.filterInfo(assigns))
        extraInfo.having(requiresInfo) { dispatch(loop.body) }
      } else { dispatch(loop.body) }
    loop.rewrite(contract = contract, body = body)
  }

  def checkFramedProof(proof: FramedProof[Pre]): FramedProof[Post] = {
    topLevel = true
    infoGetter.setupInfo()
    val pre = dispatch(proof.pre)
    topLevel = false

    val info = infoGetter.clone()
    val assigns = gatherAssigns(proof.body)
    info.filterInfo(assigns)
    val body = extraInfo.having(Some(info)) { dispatch(proof.body) }

    topLevel = true
    infoGetter.setupInfo()
    val post = dispatch(proof.post)
    topLevel = false

    proof.rewrite(pre = pre, body = body, post = post)
  }

  override def dispatch(
      p: AccountedPredicate[Pre]
  ): AccountedPredicate[Post] = {
    p match {
      case u @ UnitAccountedPredicate(pred) =>
        topLevel = true
        u.rewriteDefault()
      case s @ SplitAccountedPredicate(left, right) => s.rewriteDefault()
    }
  }

  override def dispatch(loopContract: LoopContract[Pre]): LoopContract[Post] = {
    val loopInvariant: LoopInvariant[Pre] =
      loopContract match {
        case l: LoopInvariant[Pre] => l
        case _: IterationContract[Pre] | _: LLVMLoopContract[Pre] =>
          throw ExtraNode
      }

    topLevel = true
    infoGetter.setupInfo()
    val invariant = dispatch(loopInvariant.invariant)
    requiresInfo = Some(infoGetter.clone())
    topLevel = false
    loopInvariant.rewrite(invariant = invariant)
  }

  def dispatchContract(
      contract: ApplicableContract[Pre],
      body: Option[Statement[Pre]],
  ): (ApplicableContract[Post], Option[Statement[Post]]) = {
    topLevel = true
    infoGetter.setupInfo()
    val contextEverywhere = dispatch(contract.contextEverywhere)
    val oldInfo = infoGetter.clone()

    // Reuse information from context everywhere
    topLevel = true
    val requires = dispatch(contract.requires)

    val extra = body.map(b => {
      val assigns = gatherAssigns(b)
      infoGetter.filterInfo(assigns)
      infoGetter.clone()
    })
    extraInfo.having(extra)({

      // Again reuse information from context everywhere,  so we can reuse in kernel invariant
      infoGetter = oldInfo.clone()
      topLevel = true
      val ensures = dispatch(contract.ensures)

      // One more time reusing info from context everywhere
      infoGetter = oldInfo
      topLevel = true
      val kernelInvariant = dispatch(contract.kernelInvariant)
      topLevel = false

      val newContract = contract.rewrite(
        requires = requires,
        ensures = ensures,
        contextEverywhere = contextEverywhere,
        kernelInvariant = kernelInvariant,
      )
      val newBody = body.map(dispatch)
      (newContract, newBody)
    })
  }

  override def dispatch(
      contract: ApplicableContract[Pre]
  ): ApplicableContract[Post] = { dispatchContract(contract, None)._1 }

  def indepOfV[G](v: Variable[G], e: Expr[G]): Boolean =
    e.collectFirst { case Local(ref) if v == ref.decl => () }.isEmpty

  private def triggerContainVar(
      triggers: Seq[Seq[Expr[Pre]]],
      v: Variable[Pre],
  ): Boolean = {
    triggers.flatten.foreach(e =>
      if (!indepOfV(v, e))
        return true
    )
    false
  }

  def toOneImplies(e: Expr[Pre]): Expr[Pre] =
    e match {
      case And(Implies(e1, e2), Implies(e3, e4)) if e1 == e3 =>
        Implies(e1, And(e2, e4))
      case Star(Implies(e1, e2), Implies(e3, e4)) if e1 == e3 =>
        Implies(e1, Star(e2, e4))
      case Star(e, Implies(e3, e4)) =>
        toOneImplies(e) match {
          case Implies(e1, e2) if e1 == e3 => Implies(e1, Star(e2, e4))
          case other => other
        }
      case And(e, Implies(e3, e4)) =>
        toOneImplies(e) match {
          case Implies(e1, e2) if e1 == e3 => Implies(e1, And(e2, e4))
          case other => other
        }
      case other => other
    }

  def rewriteLinearArray(e: TriggeredQuantifier[Pre]): Option[Expr[Post]] = {
    val originalBody = toOneImplies(e match {
      case Forall(_, _, body) => body
      case Starall(_, _, body) => body
      case _ => return None
    })

    // We can only rewrite quantifiers that contain at least one integer binding
    if (!e.bindings.exists(_.t == TInt[Pre]()))
      return None

    // We can always try to remove independent variables
    // Since they are never mentioned in the body, we can safely 'remove' them
    // since in that case they can
    val quantifierData = new RewriteQuantifierData(originalBody, e, this)
    quantifierData.setData()
    quantifierData.checkIndependentVariables()
    // We replace variables, if they only have one value
    // (e.g. (\forall int x, int y; x=5 ....) always has x=5.
    // We only do this, when the x=... is either a non quantifier-variable or a constant
    // or is not present in a trigger
    // (so it does not fundamentally change existing triggers)
    quantifierData.checkSingleValueVariables()
    quantifierData.checkSolvedVariables()

    // We __only__ want to further reshape quantifiers, which are explicitly marked with a trigger.
    // There should also not be other quantifiers present (complicates things too much)
    if (e.triggers.isEmpty || quantifierData.checkOtherQuantifiers()) {
      logger.debug(s"Not rewriting $e because it has no patterns")
      e.triggers.flatten
        .foreach(p => allowedInTrigger(p, checkArithmetic = true))
      return quantifierData.result()
    }

    quantifierData.lookForLinearAccesses()
  }

  class RewriteQuantifierData(
      val bindings: mutable.Set[Variable[Pre]],
      var lowerBounds: mutable.Map[Variable[Pre], ArrayBuffer[Expr[Pre]]],
      var upperBounds: mutable.Map[Variable[Pre], ArrayBuffer[Expr[Pre]]],
      var upperExclusiveBounds: mutable.Map[Variable[Pre], ArrayBuffer[
        Expr[Pre]
      ]],
      var independentConditions: ArrayBuffer[Expr[Pre]],
      val dependentConditions: ArrayBuffer[Expr[Pre]],
      var constraints: ArrayBuffer[Expr[Pre]],
      var body: Expr[Pre],
      var triggers: Seq[Seq[Expr[Pre]]],
      val originalQuantifier: TriggeredQuantifier[Pre],
      val mainRewriter: SimplifyNestedQuantifiers[Pre],
  ) {
    val constantVars: mutable.Map[Variable[Pre], Expr[Pre]] = mutable.Map()

    def this(
        originalBody: Expr[Pre],
        originalQuantifier: TriggeredQuantifier[Pre],
        rewriter: SimplifyNestedQuantifiers[Pre],
    ) = {
      this(
        originalQuantifier.bindings.to(mutable.Set),
        originalQuantifier.bindings.map(_ -> ArrayBuffer[Expr[Pre]]())
          .to(mutable.Map),
        originalQuantifier.bindings.map(_ -> ArrayBuffer[Expr[Pre]]())
          .to(mutable.Map),
        originalQuantifier.bindings.map(_ -> ArrayBuffer[Expr[Pre]]())
          .to(mutable.Map),
        ArrayBuffer[Expr[Pre]](),
        ArrayBuffer[Expr[Pre]](),
        ArrayBuffer[Expr[Pre]](),
        originalBody,
        originalQuantifier.triggers,
        originalQuantifier,
        rewriter,
      )
    }

    /** Keeps track if it is already feasible to make a new quantifier */
    var newQuantifier = false

    def setData(): Unit = {
      val allConditions = unfoldBody(Seq(), Seq())
      // Split bounds that are independent of any binding variables
      val (newIndependentConditions, potentialBounds) = allConditions
        .partition(indepOf(bindings, _))
      independentConditions.addAll(newIndependentConditions)
      getBounds(potentialBounds)

      for (v <- bindings) {
        val vl: Local[Pre] = Local(v.ref)
        for (l <- lowerBounds(v)) {
          constraints = constraints.appended(l <= vl)
        }
        for (u <- upperExclusiveBounds(v)) {
          constraints = constraints.appended(vl < u)
        }
      }
      for (e <- dependentConditions) { constraints = constraints.appended(e) }
      constraints = constraints ++ equalityChecker.usefulConditions()
    }

    def unfoldBody(
        prevConditions: Seq[Expr[Pre]],
        scales: Seq[Expr[Pre] => Expr[Pre]],
    ): Seq[Expr[Pre]] = {
      val (allConditions, mainBody) = unfoldImplies[Pre](body)
      val newConditions = prevConditions ++ allConditions
      mainBody match {
        // Strip Scales
        case s @ Scale(scale, res) =>
          val newScales = scales :+ ((r: Expr[Pre]) => Scale(scale, r)(s.o))
          body = res
          unfoldBody(newConditions, newScales)
        case _ =>
          // Re-aply scales from right to left
          body = scales.foldRight(mainBody)((s, b) => s(b))
          newConditions
      }
    }

    def containsOtherQuantifiers(e: Expr[Pre]): Boolean = {
      e match {
        case _: TriggeredQuantifier[Pre] => return true
        case _ =>
          e.collectFirst { case e: TriggeredQuantifier[Pre] => return true }
      }
      false
    }

    /** Process the potential bounds to be either a bound or just a dependent
      * condition.
      *
      * @param potentialBounds
      *   Bounds to be processed.
      */
    def getBounds(potentialBounds: Iterable[Expr[Pre]]): Unit = {
      for (bound <- potentialBounds) { getSingleBound(bound) }
    }

    def getSingleBound(bound: Expr[Pre]): Unit = {
      def getSingleBoundRec(bound: Expr[Pre], fallbackBound: Expr[Pre]): Unit =
        Comparison.of(bound) match {
          // First try to match a simple comparison
          case Some((_, Comparison.NEQ, _)) =>
            dependentConditions.addOne(fallbackBound)
          // Split up the select to get more workable bounds
          case Some((left, comp, Select(_, whenTrue, whenFalse))) =>
            val newTrue = comp.make(left, whenTrue)
            val newFalse = comp.make(left, whenFalse)
            getSingleBoundRec(newTrue, newTrue)
            getSingleBoundRec(newFalse, newFalse)
          case Some((Select(_, whenTrue, whenFalse), comp, right)) =>
            val newTrue = comp.make(whenTrue, right)
            val newFalse = comp.make(whenFalse, right)
            getSingleBoundRec(newTrue, newTrue)
            getSingleBoundRec(newFalse, newFalse)
          case Some((left, comp, right)) =>
            if (indepOf(bindings, right)) {
              // x >|>=|==|<=|< 5
              left match {
                case Local(Ref(v)) if bindings.contains(v) =>
                  addSingleBound(v, right, comp)
                case Plus(ll, rr) if indepOf(bindings, rr) =>
                  getSingleBoundRec(comp.make(ll, right - rr), fallbackBound)
                case Plus(ll, rr) if indepOf(bindings, ll) =>
                  getSingleBoundRec(comp.make(rr, right - ll), fallbackBound)
                case Minus(ll, rr) if indepOf(bindings, rr) =>
                  getSingleBoundRec(comp.make(ll, right + rr), fallbackBound)
                case _ => dependentConditions.addOne(fallbackBound)
              }
            } else if (indepOf(bindings, left)) {
              getSingleBoundRec(comp.flip.make(right, left), fallbackBound)
            } else { dependentConditions.addOne(fallbackBound) }
          case None =>
            bound match {
              // If we do not have a simple comparison, we support one special case: i \in {a..b}
              case SetMember(Local(Ref(v)), RangeSet(from, to))
                  if bindings.contains(v) && indepOf(bindings, from) &&
                    indepOf(bindings, to) =>
                addSingleBound(v, from, Comparison.GREATER_EQ)
                addSingleBound(v, to, Comparison.LESS)
              case SetMember(left, RangeSet(from, to)) =>
                val newFrom = Comparison.GREATER_EQ.make(left, from)
                val newTo = Comparison.LESS.make(left, to)
                getSingleBoundRec(newFrom, newFrom)
                getSingleBoundRec(newTo, newTo)
              case SeqMember(Local(Ref(v)), Range(from, to))
                  if bindings.contains(v) && indepOf(bindings, from) &&
                    indepOf(bindings, to) =>
                addSingleBound(v, from, Comparison.GREATER_EQ)
                addSingleBound(v, to, Comparison.LESS)
              case SeqMember(left, Range(from, to)) =>
                val newFrom = Comparison.GREATER_EQ.make(left, from)
                val newTo = Comparison.LESS.make(left, to)
                getSingleBoundRec(newFrom, newFrom)
                getSingleBoundRec(newTo, newTo)
              case _ => dependentConditions.addOne(fallbackBound)
            }
        }
      getSingleBoundRec(bound, bound)
    }

    /** Add a bound like v >= right.
      */
    @nowarn("msg=xhaust")
    def addSingleBound(
        v: Variable[Pre],
        right: Expr[Pre],
        comp: Comparison,
    ): Unit = {
      right match {
        // Simplify rules from simplify.pvl come up with these kind of rules (specialize_range_right_i),
        // but we want the original bounds
        case Select(Less(e1, e2), e3, e4) =>
          if (e1 == e3 && e2 == e4 || e1 == e4 && e2 == e3) {
            addSingleBound(v, e1, comp)
            addSingleBound(v, e2, comp)
            return
          }
        case _ =>
      }

      comp match {
        // v < right
        case Comparison.LESS =>
          upperExclusiveBounds(v).addOne(right)
          upperBounds(v).addOne(right - one)
        // v <= right
        case Comparison.LESS_EQ =>
          upperExclusiveBounds(v).addOne(right + one)
          upperBounds(v).addOne(right)
        // v == right
        case Comparison.EQ =>
          lowerBounds(v).addOne(right)
          upperExclusiveBounds(v).addOne(right + one)
          upperBounds(v).addOne(right)
        // v >= right
        case Comparison.GREATER_EQ => lowerBounds(v).addOne(right)
        // v > right
        case Comparison.GREATER => lowerBounds(v).addOne(right + one)
      }
    }

    def simpleExpr(e: Expr[Pre]): Boolean =
      e match {
        // Should not point to another variable from the quantifier
        case Local(ref) if !bindings.contains(ref.decl) => true
        case _: Constant[Pre] => true
        case _ => false
      }

    /** We check if there are any binding variables which resolve to just a
      * single value, which happens if it has equal lower and upper bounds. E.g.
      * forall(int i,j; i == 0 && i <= j && j < 5; xs[j+i]) ==> forall(int j; 0
      * our bounds again. We don't worry if we have something like x == 5 && x
      * <= j < 5; xs[j]) We just replace each reference to that value, and check
      * < 0, since that will resolve to 5 < 0, which equally does not work.
      */
    def checkSingleValueVariables(): Unit = {
      for (name <- bindings) {
        val equalBounds = lowerBounds(name)
          .flatMap(x => upperBounds(name).map(y => (x, y))).collectFirst {
            case (x, y) if equalityChecker.equalExpressions(x, y) =>
              if (simpleExpr(x))
                x
              else
                y
          }
        if (equalBounds.isDefined) {
          // If in trigger and result is not simple, do not substitute for now
          if (
            triggerContainVar(triggers, name) && !simpleExpr(equalBounds.get)
          ) { constantVars(name) = equalBounds.get }
          else {
            // We will put out a new quantifier
            newQuantifier = true
            val newValue = equalBounds.get
            val nameVar: Expr[Pre] = Local(name.ref)
            val sub = Substitute[Pre](Map(nameVar -> newValue))
            val replacer = sub.dispatch(_: Expr[Pre])
            body = replacer(body)

            // Do not quantify over name anymore
            bindings.remove(name)
            triggers = triggers.map(_.map(replacer))

            // Some dependent selects, might now have become independent or even bounds
            val oldDependentBounds = dependentConditions.map(replacer)
            dependentConditions.clear()

            val (new_independentConditions, potentialBounds) =
              oldDependentBounds.partition(indepOf(bindings, _))
            independentConditions.addAll(new_independentConditions)
            getBounds(potentialBounds)

            // Bounds for the name, have now become independent conditions
            lowerBounds(name).foreach(lb =>
              if (lb != newValue)
                independentConditions.addOne(LessEq(lb, newValue))
            )
            upperBounds(name).foreach(ub =>
              if (ub != newValue)
                independentConditions.addOne(LessEq(newValue, ub))
            )

            lowerBounds.remove(name)
            upperBounds.remove(name)
            upperExclusiveBounds.remove(name)

            // Strictly speaking, a binding variable could be newly removed, if a previous one has been found constant
            // and then the bounds deem another binding variable also constant. We check that by doing recursion.
            checkSingleValueVariables()
            return
          }
        }
      }
    }

    /** We check if there are binding variables that are not in the triggers,
      * and that are equal to an expression over the other variables. There is
      * at most one value of such a variable for each value of the others, so it
      * is not needed. E.g. (\forall* int t, int k; 0 <= t && t < 8 && 0 <= k &&
      * k < 64 && t == k / 2 % 8; Perm({:xs[k]:}, write)) ==> (\forall* int k; 0
      * <= k && k < 64 && 0 <= k / 2 % 8 && k / 2 % 8 < 8; Perm({:xs[k]:},
      * write)). Without this, the quantifier has no valid trigger.
      */
    def checkSolvedVariables(): Unit = {
      if (triggers.isEmpty || triggers.exists(_.isEmpty))
        return
      val solved =
        bindings.toSeq.filterNot(triggerContainVar(triggers, _)).flatMap(v =>
          dependentConditions.collectFirst {
            case eq @ Eq(Local(Ref(`v`)), value) if indepOfV(v, value) =>
              (v, value, eq)
            case eq @ Eq(value, Local(Ref(`v`))) if indepOfV(v, value) =>
              (v, value, eq)
          }
        ).headOption

      solved.foreach { case (v, value, eq) =>
        newQuantifier = true
        val sub = Substitute[Pre](Map((Local[Pre](v.ref): Expr[Pre]) -> value))
        val replacer = sub.dispatch(_: Expr[Pre])
        body = replacer(body)
        bindings.remove(v)

        val conditions =
          dependentConditions.filterNot(_ eq eq).map(replacer) ++ lowerBounds(v)
            .map(lb => replacer(lb) <= value) ++ upperExclusiveBounds(v)
            .map(ub => value < replacer(ub))
        dependentConditions.clear()
        lowerBounds.remove(v)
        upperBounds.remove(v)
        upperExclusiveBounds.remove(v)
        val (independent, potentialBounds) = conditions
          .partition(indepOf(bindings, _))
        independentConditions.addAll(independent)
        getBounds(potentialBounds)

        checkSolvedVariables()
      }
    }

    def checkIndependentVariables(): Unit = {
      for (name <- bindings) {
        if (indepOfV(name, body)) {
          var independent = true
          dependentConditions.foreach(s =>
            if (!indepOfV(name, s))
              independent = false
          )
          if (triggerContainVar(triggers, name))
            independent = false
          if (independent) {
            // We can freely remove this named variable
            val maxBound = extremeValue(name, maximizing = true)
            val minBound = extremeValue(name, maximizing = false)
            (maxBound, minBound) match {
              case (Some((maxBound, _)), Some((minBound, _)))
                  if body.t != TResource[Pre]() =>
                newQuantifier = true
                // Do not quantify over name anymore
                bindings.remove(name)
                lowerBounds.remove(name)
                upperBounds.remove(name)
                upperExclusiveBounds.remove(name)
                independentConditions.addOne(GreaterEq(maxBound, minBound))
              // We have exact min and max bounds in this case, so we can scale the permission
              case (Some((maxBound, true)), Some((minBound, true)))
                  if body.t == TResource[Pre]() =>
                newQuantifier = true
                // Do not quantify over name anymore
                bindings.remove(name)
                lowerBounds.remove(name)
                upperBounds.remove(name)
                upperExclusiveBounds.remove(name)

                // We remove the forall variable i, but need to rewrite some expressions
                // (forall i; a <= i <= b; ...Perm(ar, x)...) ====> b>=a ==> ...Perm(ar, x*(b-a+1))...
                independentConditions.addOne(GreaterEq(maxBound, minBound))
                body =
                  Scale(one + maxBound - minBound, body)(PanicBlame(
                    "Error in SimplifyNestedQuantifiers class, implication should make sure scale is" +
                      " never negative when accessed."
                  ))
              case _ =>
            }
          }
        }
      }
    }

    def extremeValue(
        name: Variable[Pre],
        maximizing: Boolean,
    ): Option[(Expr[Pre], Boolean)] = {
      if (maximizing && upperBounds(name).nonEmpty)
        Some(extremes(upperBounds(name).toSeq, maximizing))
      else if (!maximizing && lowerBounds(name).nonEmpty)
        Some(extremes(lowerBounds(name).toSeq, maximizing))
      else
        None
    }

    // The boolean returned value indicates that minimum/maximum is provably exact. E.g. with [2,5,3], 2 is the exact
    // maximum (so when we are maximizing). In other cases, the extreme value depends on the context
    def extremes(
        xs: Seq[Expr[Pre]],
        maximizing: Boolean,
    ): (Expr[Pre], Boolean) = {
      xs match {
        case expr +: Nil => (expr, true)
        case left +: right +: tail =>
          val lt = equalityChecker.lessThenEq(left, right)
          if (lt.isDefined) {
            if (lt.get)
              (
                if (maximizing)
                  left
                else
                  right,
                true,
              )
            else
              (
                if (maximizing)
                  right
                else
                  left,
                true,
              )
          } else {
            (
              Select(
                condition =
                  if (maximizing)
                    left > right
                  else
                    left < right,
                whenTrue = extremes(left +: tail, maximizing)._1,
                whenFalse = extremes(right +: tail, maximizing)._1,
              ),
              false,
            )
          }
      }
    }

    // This allows only forall's to be rewritten, if they have at least one lower and upper bound
    def checkBounds(): Boolean = {
      for (name <- bindings) {
        // Exit when notAt least one upper && lower bound
        if (
          lowerBounds.getOrElse(name, ArrayBuffer()).isEmpty ||
          upperBounds.getOrElse(name, ArrayBuffer()).isEmpty
        ) { return false }
      }
      true
    }

    // Returns true if contains other quantifiers, which we won't rewrite
    def checkOtherQuantifiers(): Boolean = {
      independentConditions.foldLeft(containsOtherQuantifiers(body))(
        _ || containsOtherQuantifiers(_)
      )
    }

    case class ForallSubstitute(
        varMap: Map[Variable[Pre], Variable[Post]],
        subs: Map[Variable[Pre], Expr[Post]],
        indexReplacement: Map[Expr[Pre], Expr[Post]],
    ) extends Rewriter[Pre] {
      override val allScopes = mainRewriter.allScopes

      override def dispatch(e: Expr[Pre]): Expr[Post] =
        e match {
          case expr if indexReplacement.contains(expr) => indexReplacement(expr)
          case v: Local[Pre] if subs.contains(v.ref.decl) => subs(v.ref.decl)
          case v: Local[Pre] if varMap.contains(v.ref.decl) =>
            Local[Post](varMap(v.ref.decl).ref)(v.o)
          case other => other.rewriteDefault()
        }
    }

    // We use a map to capture the original expression, for error messages
    def collectForallVars(e: Expr[Pre]): Set[Variable[Pre]] =
      e.collect { case Local(ref) if bindings.contains(ref.decl) => ref.decl }
        .toSet

    def checkTriggersSet(
        arithmethicSet: Set[Expr[Pre]],
        others: Set[Expr[Pre]],
    ): Unit = {
      // Collect all variables mentioned by non-arithmetic patterns
      val nonRewriteVars = others.toSeq.map(collectForallVars)
      val rewriteVars = arithmethicSet.toSeq.map(collectForallVars)
      // The rewriteVars should be a clean partition.
      // The nonRewriteVars should be completely separate
      // mentioned by them
      rewriteVars.zipWithIndex.foreach { case (vars, i) =>
        // Check other rewrite candidates
        rewriteVars.zipWithIndex.foreach { case (varsOther, j) =>
          if (i != j && vars.intersect(varsOther).nonEmpty) {
            // This means the rewriteVars are not a clean partition
            throw InvalidTriggerPair(
              arithmethicSet.toSeq(i),
              arithmethicSet.toSeq(j),
            )
          }
        }
        // Check non rewrite vars
        nonRewriteVars.zipWithIndex.foreach { case (varsOther, j) =>
          if (vars.intersect(varsOther).nonEmpty) {
            // This means the rewriteVars is mentioned in a non-rewrite var
            throw InvalidTriggerPair(arithmethicSet.toSeq(i), others.toSeq(j))
          }
        }
      }
    }

    def lookForLinearAccesses(): Option[Expr[Post]] = {
      val linearAccesses = new FindLinearArrayAccesses(this)

      // If there are multiple trigger sets, they should contain the same special && arithmetic expressions
      // We split the triggers in 'patterns'. E.g each function argument is a 'pattern' and the index of an array is a
      // pattern etc. We do not need duplicates, thus we put the result in a set.
      val patternSets: Seq[Set[Expr[Pre]]] = triggers
        .map(_.flatMap(t => getPatterns(t)).toSet)
      val partitioned: (Seq[(Set[Expr[Pre]], Set[Expr[Pre]])]) = patternSets
        .map(_.partition(containsSpecial(_)))
      val (specialSets, otherTriggersSets) =
        (partitioned.map(_._1), partitioned.map(_._2))
      // All patterns with special tokens are now filtered out, so we can get patterns which contain arithmetic
      val partitioned2 = otherTriggersSets
        .map(s => s.partition(containsSpecial(_, checkArithmetic = true)))
      val (arithmeticSets, validPatternsSets) =
        (partitioned2.map(_._1), partitioned2.map(_._2))
      // If nothing special, just return
      if (arithmeticSets.forall(_.isEmpty) && specialSets.forall(_.isEmpty)) {
        return result()
      }

      // Now we have to do rewriting, but we can only do that if the patterns sets are similar
      // All specialSets && arithmeticSets must be the same
      val same1 = specialSets.forall(s => s == specialSets.head)
      val same2 = arithmeticSets.forall(s => s == arithmeticSets.head)
      // We want to know which vars are already called correctly, and which need rewriting
      val mentionedVarsSets = validPatternsSets
        .map(_.flatMap(collectForallVars))
      // All validPatterns should mention the same forall vars
      val same3 = mentionedVarsSets.forall(s => s == mentionedVarsSets.head)
      if (!(same1 && same2 && same3)) {
        throw NotAllowedInTriggerSet(originalQuantifier)
      }

      val special = specialSets.head
      val arithmetic = arithmeticSets.head
      val mentionedVars = mentionedVarsSets.head

      // nonMentionedVars need to be rewritten in the arithmetic patterns
      val nonMentionedVars: Set[Variable[Pre]] = bindings.toSet -- mentionedVars

      // There are patterns, for which we just want to introduce a new variable.
      // E.g. (\forall int i; ... {:f(i, i+1, size+3):} ...)
      // we want to rewrite towards
      // (\forall int i, j, k; j==i+1 && k==size+3 ... {:f(i, j, k):} ...)
      // These can be in the set `arithmetic`. These are exactly the patterns
      // which do not have a nonMentionedVars, since the nonMentionedVars need to be rewritten.
      var (rewriteArithmetic, introducePatterns) = arithmetic.partition(p =>
        p.collectFirst {
          case Local(ref) if nonMentionedVars.contains(ref.decl) => ()
        }.isDefined
      )
      // specials cannot have non mentioned vars
      special.foreach(p =>
        p.collectFirst {
          case Local(ref) if nonMentionedVars.contains(ref.decl) =>
            throw InvalidTrigger(p, Seq(SpecialOperators(p)))
        }
      )
      introducePatterns = introducePatterns ++ special
      // We need to check that at the top level, these patterns do not contain extra structure. Otherwise,
      // we would remove that structure from the trigger, and this is wrong.
      introducePatterns.foreach(p =>
        if (allowedInTrigger(p, checkArithmetic = true))
          throw Unreachable(
            s"We are wrongly removing structure in a trigger: $p. " +
              "Update getPatterns in SimplifyNestedQuantifiers if this occurs."
          )
      )

      // Now some checks if the arithmetic patterns can be used
      // We can just take a validPattern from the set, since they contain the same forall vars
      checkTriggersSet(rewriteArithmetic, validPatternsSets.head)
      var remaining = bindings

      val results: Seq[(SubstituteForall, Variable[Post])] = rewriteArithmetic
        .toSeq.map { pattern =>
          val qvars = collectForallVars(pattern).toSeq
          // We should have vars to rewrite, this was checked before, just sanity check
          if (qvars.isEmpty)
            throw Unreachable(
              "Arithmetic rewrite patterns should mention a forall var."
            )
          remaining = remaining.filterNot(qvars.contains(_))
          mainRewriter.variables.collect {
            linearAccesses.linearExpression(pattern, qvars)
          } match {
            case (bindings, Right(substituteForall)) =>
              if (bindings.size != 1)
                throw Unreachable(
                  "Only one new variable should be declared with SimplifyNestedQuantifiers."
                )
              (substituteForall, bindings.head)
            case (_, Left(reasons)) =>
              throw InvalidTrigger(arithmetic.head, reasons)
          }
        }
      val newVars =
        remaining.map { v =>
          val res = mainRewriter.variables.collect { mainRewriter.dispatch(v) }
          (v, res._1.head)
        }.toMap
      val introducedVars = introducePatterns.toSeq.map { p =>
        val res = mainRewriter.variables.collect {
          val newName = p.o.getPreferredNameOrElse().camel
          val t = mainRewriter.dispatch(p.t)
          val xNew = new Variable[Post](t)(QuantifierOrigin(newName))
          mainRewriter.variables.declare(xNew)
          mainRewriter.dispatch(p)
        }
        (res._1.head, res._2)
      }

      val oldVarsMap: Map[Variable[Pre], Expr[Post]] =
        results.foldLeft(Map[Variable[Pre], Expr[Post]]()) { case (l, r) =>
          r._1.substituteOldVars ++ l
        }
      // Substitute indexes, but also expressions for which we introduced vars
      val indexMap: Map[Expr[Pre], Expr[Post]] =
        results.foldLeft(Map[Expr[Pre], Expr[Post]]()) { case (l, r) =>
          l + r._1.substituteIndex
        }
      val introduceMap: Map[Expr[Pre], Expr[Post]] =
        introducePatterns.toSeq
          .zip(introducedVars.map(v => Local[Post](v._1.ref))).toMap

      val sub = ForallSubstitute(newVars, oldVarsMap, indexMap ++ introduceMap)
      var select: Seq[Expr[Post]] =
        results.foldLeft(independentConditions.map(sub.dispatch).toSeq) {
          case (l, r) => l :+ r._1.newBounds
        }
      val newBody = sub.dispatch(body)
      for (v <- remaining) {
        val vNew = Local[Post](newVars(v).ref)(v.o)
        for (l <- lowerBounds.getOrElse(v, ArrayBuffer[Expr[Pre]]()))
          select = select :+ (sub.dispatch(l) <= vNew)
        for (u <- upperExclusiveBounds.getOrElse(v, ArrayBuffer[Expr[Pre]]()))
          select = select :+ (vNew < sub.dispatch(u))
      }

      select =
        select ++ introducedVars.map { case (v, e) => Local[Post](v.ref) === e }
      select = select ++ dependentConditions.map(sub.dispatch).toSeq

      val main =
        if (select.nonEmpty)
          Implies(AstBuildHelpers.foldAnd(select), newBody)
        else
          newBody
      val newTriggers = triggers.map(_.map(sub.dispatch))
      val newQuantifiers =
        results.foldRight(newVars.values.toSeq) { case (l, r) => l._2 +: r } ++
          introducedVars.map(_._1)

      @nowarn("msg=xhaust")
      val forall: TriggeredQuantifier[Post] =
        originalQuantifier match {
          case _: Forall[Pre] =>
            Forall(newQuantifiers, newTriggers, main)(originalQuantifier.o)
          case originalQuantifier: Starall[Pre] =>
            Starall(newQuantifiers, newTriggers, main)(
              originalQuantifier.blame
            )(originalQuantifier.o)
        }
      Some(forall)
    }

    def result(): Option[Expr[Post]] = {
      // If we changed something we always return a result, even if we could not rewrite further
      val res =
        if (newQuantifier) {
          val select = independentConditions
          if (bindings.isEmpty) {
            if (select.isEmpty)
              Some(body)
            else
              Some(Implies(AstBuildHelpers.foldAnd(select.toSeq), body))
          } else {
            upperExclusiveBounds.foreach {
              case (n: Variable[Pre], upperBounds: ArrayBuffer[Expr[Pre]]) =>
                val i: Expr[Pre] = Local(n.ref)
                upperBounds.foreach(upperBound => select.addOne(i < upperBound))
            }
            lowerBounds.foreach {
              case (n: Variable[Pre], lowerBounds: ArrayBuffer[Expr[Pre]]) =>
                val i: Expr[Pre] = Local(n.ref)
                lowerBounds
                  .foreach(lowerBound => select.addOne(lowerBound <= i))
            }
            // PB: In general reordering conditions is not safe, because a condintion may frame the well-formedness of a
            // subsequent expression. Heuristic: more often than not, independent conditions frame the bounds, which then
            // frame any other dependent conditions.
            select ++= dependentConditions
            val newBody =
              if (select.nonEmpty)
                Implies(AstBuildHelpers.foldAnd(select.toSeq), body)
              else
                body

            @nowarn("msg=xhaust")
            val forall: Expr[Pre] =
              originalQuantifier match {
                case _: Forall[Pre] =>
                  Forall(bindings.toSeq, triggers, newBody)(
                    originalQuantifier.o
                  )
                case e: Starall[Pre] =>
                  Starall(bindings.toSeq, triggers, newBody)(e.blame)(
                    originalQuantifier.o
                  )
              }
            Some(forall)
          }
        } else { None }

      res.map(mainRewriter.dispatch)
    }
  }

  def indepOf[G](bindings: collection.Set[Variable[G]], e: Expr[G]): Boolean =
    e.collectFirst { case Local(ref) if bindings.contains(ref.decl) => () }
      .isEmpty

  // PB/LvdH:in general all terms are allowable in patterns, *except*
  // that z3 disallows all Bool-related operators, and Viper additionally disallows all arithmetic operators. Any
  // other operators is necessarily encoded as a smt function (allowed), or banned due to being a side effect
  // (later dealt with rigorously).
  // Arithmetic can still be rewritten in this pass, so we allow that initially
  def allowedInTrigger[G](
      e: Expr[G],
      checkArithmetic: Boolean = false,
  ): Boolean =
    e match {
      case PolarityDependent(_, _) | Wand(_, _) | _: Forall[G] | _: Starall[G] |
          _: Exists[G] =>
        throw NotAllowedInTrigger(e)
      case And(_, _) | Or(_, _) | Implies(_, _) | Star(_, _) | Eq(_, _) |
          Neq(_, _) | Less(_, _) | Greater(_, _) | LessEq(_, _) |
          GreaterEq(_, _) =>
        false
      case Plus(_, _) | Minus(_, _) | Mult(_, _) | FloatDiv(_, _) |
          TruncDiv(_, _) | TruncMod(_, _) | RatDiv(_, _) | FloorDiv(_, _) |
          Mod(_, _) | UMinus(_) if checkArithmetic =>
        false
      case _ => true
    }

  def containsSpecial[G](
      e: Expr[G],
      checkArithmetic: Boolean = false,
  ): Boolean = {
    e.collectFirst {
      case n: Expr[G] if !allowedInTrigger(n, checkArithmetic) => ()
    }.isDefined
  }

  def getPatterns(e: Node[Pre]): Seq[Expr[Pre]] =
    e match {
      case ArrayLocation(e, subscript) =>
        getPatterns(subscript) ++ getPatterns(e)
      case ArraySubscript(e, subscript) =>
        getPatterns(subscript) ++ getPatterns(e)
      case SeqSubscript(e, subscript) =>
        getPatterns(subscript) ++ getPatterns(e)
      case PointerSubscript(e, subscript) =>
        getPatterns(subscript) ++ getPatterns(e)
      case PointerAdd(e, offset) => getPatterns(offset) ++ getPatterns(e)
      case VectorSubscript(e, offset) => getPatterns(offset) ++ getPatterns(e)
      case FunctionInvocation(_, args, Seq(), given, _, _) =>
        args.flatMap(getPatterns) ++ given.flatMap(g => getPatterns(g._2))
      case DerefPointer(p) => getPatterns(p)
      case StreamView(stream, p) => getPatterns(stream) ++ getPatterns(p)
      case e: Expr[Pre] => Seq(e)
      case _ => Seq()
    }

  class FindLinearArrayAccesses(quantifierData: RewriteQuantifierData) {
    def linearExpression(
        pattern: Expr[Pre],
        quantVars: Seq[Variable[Pre]],
    ): Either[Seq[FailReason], SubstituteForall] = {
      val pot = new PotentialLinearExpressions(pattern)
      pot.visit(pattern)
      pot.canRewrite(quantVars)
    }

    class PotentialLinearExpressions(val pattern: Expr[Pre]) {
      val linearExpressions: mutable.Map[Variable[Pre], Expr[Pre]] = mutable
        .Map()
      var constantExpression: Option[Expr[Pre]] = None

      var currentMultiplier: Option[Expr[Pre]] = None
      var nonLinearBlame: Option[Expr[Pre]] = None
      def isLinear: Boolean = nonLinearBlame.isEmpty

      def visit(e: Expr[Pre]): Unit = {
        e match {
          case Plus(left, right) =>
            // if the first is constant, the second argument cannot be
            if (isConstant(left)) {
              addToConstant(left)
              visit(right)
            } else if (isConstant(right)) {
              addToConstant(right)
              visit(left)
            } else { // Both arguments contain linear information
              visit(left)
              visit(right)
            }
          case Minus(left, right) =>
            // if the first is constant, the second argument cannot be
            if (isConstant(left)) {
              addToConstant(left)
              val oldMultiplier = currentMultiplier
              multiplyMultiplier(IntegerValue(-1))
              visit(right)
              currentMultiplier = oldMultiplier
            } else if (isConstant(right)) {
              addToConstant(right, isPlus = false)
              visit(left)
            } else { // Both arguments contain linear information
              visit(left)
              val oldMultiplier = currentMultiplier
              multiplyMultiplier(IntegerValue(-1))
              visit(right)
              currentMultiplier = oldMultiplier
            }
          case Mult(left, right) =>
            if (isConstant(left)) {
              val oldMultiplier = currentMultiplier
              multiplyMultiplier(left)
              visit(right)
              currentMultiplier = oldMultiplier
            } else if (isConstant(right)) {
              val oldMultiplier = currentMultiplier
              multiplyMultiplier(right)
              visit(left)
              currentMultiplier = oldMultiplier
            } else { nonLinearBlame = Some(e) }
          // TODO: Check if division is right conceptually with an example. Take special care to think about
          //  the order of division
//            case e@FloorDiv(left, right) =>
//              if (isConstant(right)){
//                val oldMultiplier = currentMultiplier
//                multiplyMultiplier(FloorDiv(IntegerValue(1), right)(e.blame))
//                visit(left)
//                currentMultiplier = oldMultiplier
//              } else {
//                isLinear = false
//              }
          case Local(ref) =>
            if (quantifierData.bindings.contains(ref.decl)) {
              linearExpressions get ref.decl match {
                case None =>
                  linearExpressions(ref.decl) = currentMultiplier
                    .getOrElse(IntegerValue(1))
                case Some(old) =>
                  linearExpressions(ref.decl) = Plus(
                    old,
                    currentMultiplier.getOrElse(IntegerValue(1)),
                  )
              }
            } else {
              throw Unreachable(
                "We should not end up here, the precondition of \'FindLinearArrayAccesses\' was not uphold."
              )
            }
          case TruncDiv(Mult(l, r), c) if isConstant(c) =>
            (l, r, c) match {
              case (IntegerValue(l), r, IntegerValue(c))
                  if c != 0 && l % c == 0 =>
                visit(IntegerValue(l / c) * r)
              case (l, IntegerValue(r), IntegerValue(c))
                  if c != 0 && r % c == 0 =>
                visit(IntegerValue(r / c) * l)
              case _ => nonLinearBlame = Some(e)
            }
          case _ => nonLinearBlame = Some(e)
        }
      }

      def canRewrite(
          quantVars: Seq[Variable[Pre]]
      ): Either[Seq[FailReason], SubstituteForall] = {
        if (!isLinear) {
          return Left(Seq(NotLinear(pattern, nonLinearBlame.get)))
        }
        if (quantVars.size == 1) { return rewriteSingleVar(quantVars.head) }

        // Checking the preconditions of the check_vars_list function
        for (v <- quantVars) {
          if (!linearExpressions.contains(v))
            return Left(Seq(VarNotMentioned(v, pattern)))
          if (
            !(quantifierData.lowerBounds.contains(v) &&
              quantifierData.lowerBounds(v).nonEmpty)
          )
            return Left(Seq(VarNoBound(v, pattern)))
        }

        for (v <- linearExpressions.keys) {
          linearExpressions(v) = simplify(linearExpressions(v))
        }

        def sortVar(v: Variable[Pre]): BigInt =
          equalityChecker.isConstantInt(linearExpressions(v)).getOrElse(999999)
        val vars = quantVars.toList.sortBy(sortVar)

        val res =
          vars.permutations.map(check_vars_list).foldLeft(Seq[FailReason]()) {
            case (reasons, Left(reason)) => reasons :+ reason
            case (_, r @ Right(res)) => return Right(res)
          }
        Left(res)
      }

      def abs[G](
          e: Expr[G],
          sign: Option[ExpressionEqualityCheck.Sign],
      ): Expr[G] = {
        sign match {
          case Some(ExpressionEqualityCheck.Pos()) => e
          case Some(ExpressionEqualityCheck.Neg()) => -e
          case None => Select(e >= const(0), e, -e)
        }
      }

      def rewriteSingleVar(
          x0: Variable[Pre]
      ): Either[Seq[FailReason], SubstituteForall] = {
        val a0 = linearExpressions(x0)
        val sign = equalityChecker.getSign(a0)
        // a0 always must be provable non zero
        if (!equalityChecker.isNonZero(a0).getOrElse(false)) {
          return Left(Seq(VarNotProvableZero(x0, a0, pattern, Seq(x0))))
        }

        // We found a replacement!
        // Make the variable & declaration
        val newName = x0.o.getPreferredNameOrElse().camel
        val xNew = new Variable[Post](TInt())(QuantifierOrigin(newName))
        quantifierData.mainRewriter.variables.declare(xNew)

        val newGen: Expr[Pre] => Expr[Post] =
          quantifierData.mainRewriter.dispatch

        val xNewVar: Expr[Post] = Local(xNew.ref)
        var base: Expr[Post] =
          if (
            !constantExpression.isDefined || is_value(constantExpression.get, 0)
          )
            xNewVar
          else
            Minus(xNewVar, newGen(constantExpression.get))
        var newBounds: Seq[Expr[Post]] =
          if (!is_value(a0, 1) && !is_value(a0, -1))
            Seq(base % newGen(a0) === const(0))
          else
            Seq()

        if (is_value(a0, -1))
          base = -base
        else if (!is_value(a0, 1))
          base = FloorDiv(base, newGen(a0))(PanicBlame("a not zero"))

        val replaceMap: mutable.Map[Variable[Pre], Expr[Post]] = mutable.Map()
        replaceMap(x0) = base
        val replacePattern = (pattern, xNewVar)

        for (lowerBound <- quantifierData.lowerBounds(x0)) {
          newBounds = newBounds :+ (newGen(lowerBound) <= base)
        }
        for (upperBound <- quantifierData.upperExclusiveBounds(x0)) {
          newBounds = newBounds :+ (base < newGen(upperBound))
        }

        Right(SubstituteForall(
          AstBuildHelpers.foldAnd(newBounds),
          replaceMap.toMap,
          replacePattern,
        ))
      }

      /** This function determines if the vars in this specific order allow the
        * forall to be rewritten to one forall.
        *
        * Precondition: * At least one var in `quantifierData.bindings` *
        * linearExpressions has an expression for all `vars` *
        * quantifierData.upperExclusiveBounds has a non-empty list for all
        * `vars` * quantifierData.lowerBounds has a non-empty list for all
        * `vars`
        *
        * We are looking for patterns: /\_{0 <= i <= k} {xmin_i <= x_i < xmin_i
        * + n_i} : ... ar[Sum_{0 <= i <= k} (a_i * x_i) + b] ... and we require
        * that for i>0 a_i >= a_{i-1} * n_{i-1} 5*x + 10*y+30*z (0<= x < 2 && 0
        * <= y < 3 && 0 <= z < 4)
        *
        * Further more we require that n_i > 0 and all a_i != 0 (all a_i are or
        * all positive or all negative) We can than replace the forall with off
        * := b + Sum_{0 <= i <= k} (xmin_i * a_i) 0 <= |x_new - off| < |a_k| *
        * n_k && (x_new - off) % a_0 == 0 : ... ar[x_new] ... and each x_i gets
        * replaced by base_i / |a_i| + xmin_i where base_k -> |x_new - off|
        * base_{i-1} -> base_i % a_i
        *
        * And for each a_i where a_i > a_{i-1} * n_{i-1} (thus was not equal) We
        * additionally add base_{i-1} / a_{i-1} < n_{i-1} (derived from (x_{i-1}
        * < xmin_i + n_{i-1})
        */
      def check_vars_list(
          vars: Seq[Variable[Pre]]
      ): Either[FailReason, SubstituteForall] = {
        val x0 = vars.head
        val a0 = linearExpressions(x0)
        // x_{i-1}
        var xPrev = x0
        var linLast: Expr[Pre] = IntegerValue(0)
        val sign = equalityChecker.getSign(a0)
        // a0 always must be provable non zero
        if (!equalityChecker.isNonZero(a0).getOrElse(false)) {
          return Left(VarNotProvableZero(x0, a0, pattern, vars))
        }

        val xmins: mutable.Map[Variable[Pre], Expr[Pre]] = mutable.Map()
        val remainingLowerBounds: mutable.Map[Variable[Pre], Set[Expr[Pre]]] =
          mutable.Map()
        val remainingUpperBounds: mutable.Map[Variable[Pre], Set[Expr[Pre]]] =
          mutable.Map()
        var otherNeededBounds: Set[Expr[Pre]] = Set()

        for (x <- vars.tail) {
          findSuitableBound(x, xPrev, linLast, sign, vars) match {
            case Left(reason) => return Left(reason)
            case Right(
                  FoundBound(
                    lowerBounds,
                    upperBounds,
                    otherNeeded,
                    xmin,
                    linExpr,
                  )
                ) =>
              xmins(xPrev) = xmin
              remainingLowerBounds(xPrev) = lowerBounds
              remainingUpperBounds(xPrev) = upperBounds
              otherNeededBounds ++= otherNeeded
              xPrev = x
              linLast = linExpr
          }
        }
        // We found a replacement!
        // Make the variable & declaration
        val newName = vars.map(_.o.getPreferredNameOrElse().camel).mkString("_")
        val xNew = new Variable[Post](TInt())(QuantifierOrigin(newName))
        quantifierData.mainRewriter.variables.declare(xNew)

        val newGen: Expr[Pre] => Expr[Post] =
          quantifierData.mainRewriter.dispatch

        // Get a random lowerbound for x_i_last;
        val lowLast = quantifierData.lowerBounds(xPrev).head
        xmins(xPrev) = lowLast
        remainingLowerBounds(xPrev) =
          quantifierData.lowerBounds(xPrev).tail.toSet

        // Get a random upperbound for x_i_last;
        if (quantifierData.upperExclusiveBounds(xPrev).isEmpty)
          return Left(VarNoUpperBound(xPrev, pattern, vars))

        val upLast = quantifierData.upperExclusiveBounds(xPrev).head
        remainingUpperBounds(xPrev) =
          quantifierData.upperExclusiveBounds(xPrev).tail.toSet
        val nLast = simplifiedMinus(upLast, lowLast)

        // off := b + Sum_{0 <= i <= k} (xmin_i * a_i)
        var offset: Expr[Pre] =
          constantExpression match {
            case None => simplifiedMult(a0, xmins(x0))
            case Some(b) => simplifiedPlus(b, simplifiedMult(a0, xmins(x0)))
          }

        for (x_i <- vars.tail) {
          offset = simplifiedPlus(
            offset,
            simplifiedMult(linearExpressions(x_i), xmins(x_i)),
          )
        }

        // base_k == (x_new - off)
        val xNewVar: Expr[Post] = Local(xNew.ref)
        var base: Expr[Post] =
          if (is_value(offset, 0))
            xNewVar
          else
            Minus(xNewVar, newGen(offset))

        val replaceMap: mutable.Map[Variable[Pre], Expr[Post]] = mutable.Map()

        // (a_0>0 => 0 <= x_new - offset < a_k * n_k) &&
        // (a_0<0 => a_k * n_k < x_new <= 0)
        val aLast = linearExpressions(xPrev)
        val extent = newGen(simplifiedMult(aLast, nLast))
        val ifAPos = const[Post](0) <= base && base < extent
        val ifANeg = extent < base && base <= const(0)

        var newBounds =
          sign match {
            case Some(Pos()) => ifAPos
            case Some(Neg()) => ifANeg
            case None =>
              ((newGen(a0) > const(0)) ==> ifAPos) &&
              ((newGen(a0) < const(0)) ==> ifANeg)
          }
        base = abs(base, sign)

        // Replace the linear expression with the new variable
        val replacePattern = (pattern, xNewVar)

        // and each x_i gets replaced by
        //  x_i -> base_i / |a_i| + xmin_i
        for (x <- vars.reverse) {
          var newValue = base
          val a = linearExpressions(x)
          val xmin = xmins(x)
          if (!is_value(a, 1))
            newValue =
              FloorDiv(newValue, newGen(abs(a, sign)))(PanicBlame("a not zero"))
          if (!is_value(xmin, 0))
            newValue = Plus(newValue, newGen(xmin))
          replaceMap(x) = newValue

          // base_{i-1} -> base_i % a_i
          if (!is_value(a, 1))
            base = Mod(base, newGen(a))(PanicBlame("n not zero"))
        }
        // Add bound that we stride through our forall if a0 != 1
        // (base_1 % a_0 == 0) --> base_0 == 0
        if (!is_value(a0, 1) && !is_value(a0, -1))
          newBounds = And(newBounds, Eq(base, IntegerValue(0)))

        for (x <- vars) {
          val xNew = replaceMap(x)
          for (lowerBound <- remainingLowerBounds(x)) {
            newBounds = And(LessEq(newGen(lowerBound), xNew), newBounds)
          }
          for (upperBound <- remainingUpperBounds(x)) {
            newBounds = And(Less(xNew, newGen(upperBound)), newBounds)
          }
        }
        for (b <- otherNeededBounds) { newBounds = And(newGen(b), newBounds) }

        Right(SubstituteForall(newBounds, replaceMap.toMap, replacePattern))
      }

      case class FoundBound(
          otherLowerBounds: Set[Expr[Pre]],
          otherUpperBounds: Set[Expr[Pre]],
          otherNeededBounds: Set[Expr[Pre]],
          xMin: Expr[Pre],
          linExpr: Expr[Pre],
      )

      // Check in the other bounds if the specific expressions is present by a bound
      def isExprUpperBounded(
          e: Expr[Pre],
          boundRequired: Expr[Pre],
      ): Boolean = {
        // We are now officially desperate, so we are going to call the help of an SMT solver
        val smt = AskSMTSolver(quantifierData.constraints, e < boundRequired)
        smt.check()
      }

      /* We try to find a bound for x_{i-1} (xPrev). Thus a 'low' and 'up': low_{i-1} <= x_{i-1} < up_{i-1}
       * where we have n_{i-1} = up_{i-1} - low_{i-1}
       * We do not need to check that n>0, cause in that case the quantifier would have an empty domain anyway.
       * (Both the original one and the resulting one)
       * So we can assume n>0 to hold.
       * We can have the following situations:
       * 1) a_i = a_{i-1} * n_{i-1}
       *
       * For the next two checks, we first need to check that a_i and a_{i-1} are either both positive or both negative.
       * (sign(a_i) == sign(a_{i-1})
       *
       * 2) |a_{i-1}| * n_{i-1} <= |a_i|
       *    This case is almost the same as 1), but x_{i-1} is 'cut' off.
       *    E.g. (forall x1=0..2, x2=0..5; ...x[3*x2 + x1]...)
       *    is equiv to (forall x1=0..3, x2=0..5; x1<2; ... x[3*x2 + x1] ...). And this we could rewrite to:
       *    (forall x1_x2=0..3*5; (x1_x2 % 3) < 2; ... x[x1_x2]);
       * 3) This check allow us to rewrite (\forall x=0..3, y=0..5, z=0..2; 3*y+x<8 => f[8*z + 3*y + x])
       *    towards (\forall x_y_z=0..2*8; 3*((x_y_z % 8)/3) + ((x_y_z % 8) % 3)<8
       *
       *    For this case, first in linExpr we have stored: a_{i-2}*(x{i-2} - low_{i-2}) + ... + a_0*(x0 - low_0)
       *    (For i=1, linExpr == 0)
       *    Now if a_i > 0 then:
       *    we check if a_{i-1}*(x{i-1} - low_{i-2}) + ... + a_0*(x0 - low_0) < a_{i} holds
       *    And if a_i < 0 then we check if
       *    a_{i} < a_{i-1}*(x{i-1} - low_{i-2}) + ... + a_0*(x0 - low_0) holds
       */
      def findSuitableBound(
          x: Variable[Pre],
          xPrev: Variable[Pre],
          linExpr: Expr[Pre],
          sign: Option[ExpressionEqualityCheck.Sign],
          permutation: Seq[Variable[Pre]],
      ): Either[FailReason, FoundBound] = {
        val a = linearExpressions(x)
        val aLast = linearExpressions(xPrev)
        val hasSameSign = equalityChecker.isSameSign(a, aLast).getOrElse(false)

        var otherUpperBounds: Set[Expr[Pre]] =
          quantifierData.upperExclusiveBounds(xPrev).toSet
        var otherLowerBounds: Set[Expr[Pre]] =
          quantifierData.lowerBounds(xPrev).toSet
        var otherNeededBounds: Set[Expr[Pre]] = Set()

        for (up <- quantifierData.upperExclusiveBounds(xPrev)) {
          for (low <- quantifierData.lowerBounds(xPrev)) {
            val nLastCandidate = simplifiedMinus(up, low)
            val n_is_pos = equalityChecker.lowerBound(nLastCandidate)
              .exists(_ > 0)

            // Check 1
            val rhs = simplifiedMult(aLast, nLastCandidate)
            val smt = AskSMTSolver(quantifierData.constraints, Eq(a, rhs))
            if (equalityChecker.equalExpressions(a, rhs) || smt.check()) {
              // For this check, it doesn't matter that n could be zero.
              // But if it is possibly zero, we need to make sure the quantifier domain is empty
              if (!n_is_pos) {
                otherNeededBounds += (nLastCandidate > const(0))
              }
              otherUpperBounds = otherUpperBounds - up
              otherLowerBounds = otherLowerBounds - low

              val linLast = simplifiedPlus(
                simplifiedMult(aLast, simplifiedMinus(Local(xPrev.ref), low)),
                linExpr,
              )
              return Right(FoundBound(
                otherLowerBounds,
                otherUpperBounds,
                otherNeededBounds,
                low,
                linLast,
              ))
            }
            // |a_{i-1}| * n_{i-1} <= |a_i|
            // Check 2
            val right = simplifiedMult(abs(aLast, sign), nLastCandidate)
            val left = abs(a, sign)
            val smt2 = AskSMTSolver(quantifierData.constraints, right <= left)
            if (
              hasSameSign &&
              (equalityChecker.lessThenEq(right, left).getOrElse(false) ||
                smt2.check())
            ) {
              // Same here
              if (!n_is_pos) {
                otherNeededBounds += (nLastCandidate > const(0))
              }
              // This is also valid, we take a stride of a_i, but in that case it will stop earlier
              // So we do not remove the upperbound we found
              otherLowerBounds = otherLowerBounds - low
              val linLast = simplifiedPlus(
                simplifiedMult(aLast, simplifiedMinus(Local(xPrev.ref), low)),
                linExpr,
              )
              return Right(FoundBound(
                otherLowerBounds,
                otherUpperBounds,
                otherNeededBounds,
                low,
                linLast,
              ))
            }
          }
        }

        // Check 3
        // If we have something like f[8*z + 3*y + x] and the bound 3*y+x<8, we are valid as well
        // In this case we have to check that ai is not zero
        if (
          hasSameSign && sign.isDefined &&
          equalityChecker.isNonZero(a).getOrElse(false)
        ) {
          for (low <- quantifierData.lowerBounds(xPrev)) {
            val linLast = simplifiedPlus(
              simplifiedMult(aLast, simplifiedMinus(Local(xPrev.ref), low)),
              linExpr,
            )
            if (
              (!equalityChecker.isPos(sign.get) ||
                isExprUpperBounded(linLast, a)) &&
              (equalityChecker.isPos(sign.get) ||
                isExprUpperBounded(a, linLast))
            ) {
              otherLowerBounds = otherLowerBounds - low
              return Right(FoundBound(
                otherLowerBounds,
                otherUpperBounds,
                otherNeededBounds,
                low,
                linLast,
              ))
            }
          }
        }

        Left(CannotFindSuitableBound(xPrev, aLast, x, a, pattern, permutation))
      }

      def getPlusses(e: Expr[Pre]): (Seq[Expr[Pre]], BigInt) = {
        e match {
          case Plus(e1, e2) =>
            val (s1, i1) = getPlusses(e1)
            val (s2, i2) = getPlusses(e2)
            (s1 ++ s2, i1 + i2)
          case e =>
            equalityChecker.isConstantInt(e) match {
              case Some(i) => (Seq(), i)
              case None => (Seq(e), 0)
            }
        }
      }

      def getMults(e: Expr[Pre]): (Seq[Expr[Pre]], BigInt) = {
        e match {
          case Mult(e1, e2) =>
            val (s1, i1) = getMults(e1)
            val (s2, i2) = getMults(e2)
            (s1 ++ s2, i1 * i2)
          case e =>
            equalityChecker.isConstantInt(e) match {
              case Some(i) => (Seq(), i)
              case None => (Seq(e), 1)
            }
        }
      }

      def simplifyMult(e: Expr[Pre]): Expr[Pre] =
        getMults(e) match {
          case (Seq(), i) => IntegerValue[Pre](i)
          case (m, i) if i == 1 => m.reduce(Mult[Pre])
          case (m, i) => Mult[Pre](IntegerValue[Pre](i), m.reduce(Mult[Pre]))
        }

      def comparePlusses(
          lhs: Expr[Pre],
          rhs: Expr[Pre],
          remainingValue: BigInt,
      ): (Option[Expr[Pre]], Option[Expr[Pre]], BigInt) = {
        val (lhsP, lhsVal) = getPlusses(lhs)
        var (rhsP, rhsVal) = getPlusses(rhs)
        var remainingLeft: Seq[Expr[Pre]] = Seq()
        var i = 0;
        while (i < lhsP.size) {
          var found = false
          var j = 0
          while (j < rhsP.size && !found) {
            if (equalityChecker.equalExpressions(lhsP(i), rhsP(j))) {
              rhsP = rhsP.diff(Seq(rhsP(j)))
              found = true
            }
            j += 1
          }
          if (!found) { remainingLeft = remainingLeft ++ Seq(lhsP(i)) }
          i += 1
        }
        (
          remainingLeft.reduceOption(Plus[Pre]),
          rhsP.reduceOption(Plus[Pre]),
          remainingValue + lhsVal - rhsVal,
        )
      }

      def simplifiedMinus(
          lhsArg: Expr[Pre],
          rhsArg: Expr[Pre],
          remainingValue: BigInt = 0,
      ): Expr[Pre] = {
        val (lhs, rhs, value) =
          comparePlusses(lhsArg, rhsArg, remainingValue) match {
            case (Some(lhs), Some(rhs), value) => (lhs, rhs, value)
            case (None, Some(rhs), value) =>
              if (value != 0)
                return IntegerValue[Pre](value) - rhs
              else
                return IntegerValue[Pre](-1) * rhs
            case (Some(lhs), None, value) =>
              if (value != 0)
                return IntegerValue[Pre](value) + lhs
              else
                return lhs
            case (None, None, value) => return IntegerValue[Pre](value)
          }

        (lhs, rhs) match {
          case (Mult(l1, r1), Mult(l2, r2)) =>
            if (equalityChecker.equalExpressions(l1, l2))
              return Mult(l1, simplifiedMinus(r1, r2, value))
            else if (equalityChecker.equalExpressions(l1, r2))
              return Mult(l1, simplifiedMinus(r1, l2, value))
            else if (equalityChecker.equalExpressions(r1, l2))
              return Mult(r1, simplifiedMinus(l1, r2, value))
            else if (equalityChecker.equalExpressions(r1, r2))
              return Mult(r1, simplifiedMinus(l1, l2, value))
          case _ =>
        }

        if (value != 0)
          IntegerValue[Pre](value) + Minus(lhs, rhs)
        else
          Minus(lhs, rhs)
      }

      def simplifiedPlus(lhs: Expr[Pre], rhs: Expr[Pre]): Expr[Pre] = {
        (
          equalityChecker.isConstantInt(lhs),
          equalityChecker.isConstantInt(rhs),
        ) match {
          case (Some(l), Some(r)) => IntegerValue(l + r)
          case (_, Some(r)) if r == 0 => lhs
          case (Some(l), _) if l == 0 => rhs
          case _ => Plus(lhs, rhs)
        }
      }

      def simplifiedMult(lhs: Expr[Pre], rhs: Expr[Pre]): Expr[Pre] = {
        if (is_value(lhs, 1))
          rhs
        else if (is_value(rhs, 1))
          lhs
        else if (is_value(lhs, 0) || is_value(rhs, 0))
          const(0)
        else
          Mult(lhs, rhs)
      }

      def simplify(e: Expr[Pre]): Expr[Pre] =
        getPlusses(e) match {
          case (Seq(), i) => IntegerValue[Pre](i)
          case (plusses, i) =>
            val res = plusses.map(simplifyMult).reduce(Plus[Pre])
            if (i == 0)
              res
            else
              Plus(IntegerValue[Pre](i), res)
        }

      def isConstant(node: Expr[Pre]): Boolean =
        indepOf(quantifierData.bindings, node)

      def addToConstant(node: Expr[Pre], isPlus: Boolean = true): Unit = {
        val added_node: Expr[Pre] =
          currentMultiplier match {
            case None => node
            case Some(expr) => Mult(expr, node)
          }
        constantExpression = Some(constantExpression match {
          case None =>
            if (isPlus)
              added_node
            else
              Mult(IntegerValue(-1), added_node)
          case Some(expr) =>
            if (isPlus)
              Plus(expr, added_node)
            else
              Minus(expr, added_node)
        })
      }

      def multiplyMultiplier(node: Expr[Pre]): Unit = {
        currentMultiplier match {
          case None => currentMultiplier = Some(node);
          case Some(expr) => currentMultiplier = Some(Mult(expr, node))
        }
      }

      def is_value(e: Expr[Pre], x: Int): Boolean =
        equalityChecker.isConstantInt(e) match {
          case None => false
          case Some(y) => y == x
        }
    }
  }

  // The `newBounds`, will contain all the new equations for "select" part of the forall.
  // The `substituteOldVars` contains a map, so we can replace the old forall variables with new expressions
  // We also store the `linearExpression`, so if we ever come across it, we can replace it with the new variable.
  case class SubstituteForall(
      newBounds: Expr[Post],
      substituteOldVars: Map[Variable[Pre], Expr[Post]],
      substituteIndex: (Expr[Pre], Expr[Post]),
  )
}
