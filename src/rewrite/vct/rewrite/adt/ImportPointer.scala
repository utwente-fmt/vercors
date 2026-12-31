package vct.col.rewrite.adt

import vct.col.ast._
import vct.col.ast.lang.gpgpu.StreamViews
import ImportADT.typeText
import hre.util.ScopedStack
import vct.col.origin._
import vct.col.ref.{LazyRef, Ref}
import vct.col.rewrite.{ClassToRef, Generation}
import vct.col.util.AstBuildHelpers.{functionInvocation, _}
import vct.col.util.SuccessionMap
import vct.result.VerificationError.{Unreachable, UserError}
import vct.rewrite.LowerHeapVariables

import scala.collection.mutable

case object ImportPointer extends ImportADTBuilder("pointer") {
  private def PointerField(t: Type[_], uniqueId: Option[BigInt]): Origin =
    Origin(Seq(
      PreferredName(Seq(
        typeText(t) +
          (uniqueId match {
            case Some(id) if StreamViews.isView(uniqueId) =>
              StreamViews.hostUnique(id).map(_.toString).getOrElse("") +
                "_stream"
            case _ => uniqueId.map(_.toString).getOrElse("")
          })
      )),
      LabelContext("pointer field"),
    ))

  private val PointerCreationOrigin: Origin = Origin(
    Seq(LabelContext("adtPointer, pointer creation method"))
  )

  private val AsTypeOrigin: Origin = Origin(
    Seq(LabelContext("adtPointer, asType function"))
  )

  private val StreamOrigin: Origin = Origin(
    Seq(LabelContext("adtPointer, view of a stream"))
  )

  private val PointerToAdtOrigin: Origin = Origin(
    Seq(LabelContext("adtPointer, pointerToAdt function"))
  )

  /** The values are only moved where the stream holds a permission. When there
    * are many permissions, the backend may still not find that in time.
    */
  private case class StreamMoveUnknown(o: Origin) extends UserError {
    override def code: String = "streamMoveUnknown"
    override def text: String =
      o.messageInContext(
        "The backend could not decide which permissions the stream holds here. This is a limitation of the verifier, not an error in the program. (Hint: a higher --backend-option=--checkTimeout=<ms>, or less memory in one function, may help.)"
      )
  }

  private case class StreamMoveIncomplete(o: Origin)
      extends Blame[VerificationFailure] {
    override def blame(error: VerificationFailure): Unit =
      throw StreamMoveUnknown(o)
  }

  private case class PointerNullOptNone(
      inner: Blame[PointerNull],
      expr: Expr[_],
  ) extends Blame[OptionNone] {
    override def blame(error: OptionNone): Unit = inner.blame(PointerNull(expr))
  }

  private case class PointerBoundsPreconditionFailed(
      inner: Blame[PointerBounds],
      expr: Node[_],
  ) extends Blame[PreconditionFailed] {
    override def blame(error: PreconditionFailed): Unit =
      inner.blame(PointerBounds(expr))
  }

  private case class DerefPointerBoundsPreconditionFailed(
      inner: Blame[PointerDerefError],
      expr: Expr[_],
  ) extends Blame[PreconditionFailed] {
    override def blame(error: PreconditionFailed): Unit =
      inner.blame(PointerInsufficientPermission(expr))
  }

  private case class PointerFieldInsufficientPermission(
      inner: Blame[PointerInsufficientPermission],
      expr: Expr[_],
  ) extends Blame[InsufficientPermission] {
    override def blame(error: InsufficientPermission): Unit =
      inner.blame(PointerInsufficientPermission(expr))
  }

  case class DerefAddToSubscriptBlame(
      dpBlame: Blame[PointerDerefError],
      addBlame: Blame[PointerAddError],
  ) extends Blame[PointerSubscriptError] {
    override def blame(error: PointerSubscriptError): Unit =
      error match {
        case error: PointerDerefError => dpBlame.blame(error)
        case bounds: PointerBounds => addBlame.blame(bounds)
      }
  }

  /** Where the permissions of a stream go. */
  private sealed trait ViewTarget[+G]
  private case object ToHost extends ViewTarget[Nothing]
  private case class ToView[G](stream: Expr[G]) extends ViewTarget[G]
  private case object Nowhere extends ViewTarget[Nothing]

  private sealed trait Context
  private final case class InAxiom() extends Context
}

case class ImportPointer[Pre <: Generation](importer: ImportADTImporter)
    extends ImportADT[Pre](importer) {
  import ImportPointer._

  private lazy val pointerFile = parse("pointer")

  private lazy val blockAdt = find[AxiomaticDataType[Post]](
    pointerFile,
    "block",
  )
  private lazy val blockBase = find[ADTFunction[Post]](blockAdt, "base_addr")
  private lazy val blockLength = find[ADTFunction[Post]](
    blockAdt,
    "block_length",
  )
  private lazy val blockLoc = find[ADTFunction[Post]](blockAdt, "loc")
  private lazy val pointerAdt = find[AxiomaticDataType[Post]](
    pointerFile,
    "pointer",
  )
  private lazy val pointerOf = find[ADTFunction[Post]](pointerAdt, "pointer_of")
  private lazy val pointerBlock = find[ADTFunction[Post]](
    pointerAdt,
    "pointer_block",
  )
  private lazy val pointerOffset = find[ADTFunction[Post]](
    pointerAdt,
    "pointer_offset",
  )
  private lazy val pointerDeref = find[Function[Post]](pointerFile, "ptr_deref")
  private lazy val pointerAdd = find[Function[Post]](pointerFile, "ptr_add")
  private lazy val pointerAddress = find[ADTFunction[Post]](
    pointerAdt,
    "ptr_address",
  )
  private lazy val pointerCastHelperAdt = find[AxiomaticDataType[Post]](
    pointerFile,
    "PointerCastHelper",
  )

  private val pointerField
      : mutable.Map[(Type[Post], Option[BigInt]), SilverField[Post]] = mutable
    .Map()

  private val pointerCreationMethods
      : SuccessionMap[TNonNullPointer[Pre], Procedure[Post]] = SuccessionMap()

  /** The type that a pointer in a cast points to. All integers have the same
    * type here, and all floats are rationals, so their size is needed to tell
    * int and long long apart. When memory of one is cast to the other (maybe by
    * way of void*) the result is an unrelated pointer.
    */
  private case class CastType(t: Type[Pre], size: Option[Expr[Pre]])

  private def castType(t: Type[Pre], size: Expr[Pre]): CastType =
    t match {
      case _: IntType[Pre] | _: FloatType[Pre] | TRational() =>
        CastType(t, Some(size))
      case _ => CastType(t, None)
    }

  private val asTypeFunctions
      : SuccessionMap[(CastType, CastType), Function[Post]] = SuccessionMap()
  private val toAdtFunctions
      : mutable.Map[(AxiomaticDataType[Pre], Seq[Type[Pre]]), Function[Post]] =
    mutable.Map()
  private val context: ScopedStack[Context] = ScopedStack()
  private var casts: Set[CastType] = Set.empty
  private val inMakeAsType: ScopedStack[Unit] = ScopedStack()
  private val fromCastHelperFunctions: SuccessionMap[CastType, Function[Post]] =
    SuccessionMap()
  private val toCastHelperFunctions: SuccessionMap[CastType, Function[Post]] =
    SuccessionMap()

  private def differentSize(
      pointer: Type[Pre],
      fromSize: Expr[Pre],
      toSize: Expr[Pre],
  ): Boolean =
    pointer.asPointer
      .exists(p => castType(p.element, fromSize) != castType(p.element, toSize))

  private def makeFromCastHelperFunction(t: Type[Pre]): Function[Post] = {
    implicit val o: Origin = AsTypeOrigin
      .where(name = "from_cast_helper_" + t.toString)
    val value =
      new Variable[Post](TAxiomatic(new LazyRef(pointerCastHelperAdt), Nil))(
        AsTypeOrigin.where(name = "helper")
      )
    globalDeclarations.declare(function[Post](
      AbstractApplicable,
      TrueSatisfiable,
      returnType = TAxiomatic(new LazyRef(pointerAdt), Nil),
      args = Seq(value),
    ))
  }

  private def makeToCastHelperFunction(t: Type[Pre]): Function[Post] = {
    implicit val o: Origin = AsTypeOrigin
      .where(name = "to_cast_helper_" + t.toString)
    val value =
      new Variable[Post](TAxiomatic(new LazyRef(pointerAdt), Nil))(
        AsTypeOrigin.where(name = "ptr")
      )
    globalDeclarations.declare(withResult((result: Result[Post]) =>
      function[Post](
        AbstractApplicable,
        TrueSatisfiable,
        returnType = TAxiomatic(new LazyRef(pointerCastHelperAdt), Nil),
        args = Seq(value),
      )
    ))
  }

  private def makeAsTypeFunction(
      from: Type[Pre],
      to: Type[Pre],
      fromSize: Expr[Pre],
      toSize: Expr[Pre],
  ): Function[Post] = {
    implicit val o: Origin = AsTypeOrigin
      .where(name = "as_" + to.toString + "_from_" + from.toString)
    if (
      inMakeAsType.isEmpty && !asTypeFunctions.contains(
        (castType(to, toSize), castType(from, fromSize))
      )
    ) {
      inMakeAsType.having(()) {
        asTypeFunctions((castType(to, toSize), castType(from, fromSize))) =
          makeAsTypeFunction(to, from, toSize, fromSize)
      }
    }
    val value =
      new Variable[Post](TAxiomatic(pointerAdt.ref, Nil))(
        AsTypeOrigin.where(name = "value")
      )
    globalDeclarations.declare(withResult((result: Result[Post]) =>
      function[Post](
        AbstractApplicable,
        TrueSatisfiable,
        ensures = UnitAccountedPredicate(
          result === functionInvocation[Post](
            TrueSatisfiable,
            fromCastHelperFunctions.getOrElseUpdate(
              castType(to, toSize),
              makeFromCastHelperFunction(to),
            ).ref,
            Seq(functionInvocation[Post](
              TrueSatisfiable,
              toCastHelperFunctions.getOrElseUpdate(
                castType(from, fromSize),
                makeToCastHelperFunction(from),
              ).ref,
              Seq(value.get),
            )),
          ) && adtFunctionInvocation[Post](
            pointerAddress.ref,
            args = Seq(result, dispatch(toSize)),
          ) === adtFunctionInvocation[Post](
            pointerAddress.ref,
            args = Seq(value.get, dispatch(fromSize)),
          )
        ),
        returnType = TAxiomatic(pointerAdt.ref, Nil),
        args = Seq(value),
      )
    ))
  }

  private def makePointerCreationMethod(
      pointerT: TNonNullPointer[Pre],
      newT: Type[Post],
  ): Procedure[Post] = {
    val t = pointerT.element
    implicit val o: Origin = PointerCreationOrigin
      .where(name = "create_nonnull_pointer_" + newT.toString)

    val result =
      new Variable[Post](TAxiomatic(pointerAdt.ref, Nil))(o.where(name = "res"))
    var ensures =
      (ADTFunctionInvocation[Post](
        typeArgs = Some((blockAdt.ref, Nil)),
        ref = blockLength.ref,
        args = Seq(ADTFunctionInvocation[Post](
          typeArgs = Some((pointerAdt.ref, Nil)),
          ref = pointerBlock.ref,
          args = Seq(result.get),
        )),
      ) === const(1)) &*
        (ADTFunctionInvocation[Post](
          typeArgs = Some((pointerAdt.ref, Nil)),
          ref = pointerOffset.ref,
          args = Seq(result.get),
        ) === const(0))
    pointerT.element match {
      // TODO: Using a label to keep track of this information is quite ugly and I should replace it with something better
      case TAxiomatic(adt, _)
          if adt.decl.o.find[LabelContext]
            .exists(_.label == ClassToRef.ByValueClassADTLabel) =>
      case _ =>
        ensures =
          ensures &* Perm(
            SilverFieldLocation(
              obj =
                FunctionInvocation[Post](
                  ref = pointerDeref.ref,
                  args = Seq(result.get),
                  typeArgs = Nil,
                  Nil,
                  Nil,
                )(PanicBlame("ptr_deref requires nothing.")),
              field =
                pointerField.getOrElseUpdate(
                  (newT, pointerT.unique), {
                    globalDeclarations.declare(new SilverField(newT)(
                      PointerField(t, pointerT.unique)
                    ))
                  },
                ).ref,
            ),
            WritePerm(),
          )
    }
    globalDeclarations.declare(procedure[Post](
      blame = AbstractApplicable,
      contractBlame = TrueSatisfiable,
      returnType = TVoid(),
      outArgs = Seq(result),
      ensures = UnitAccountedPredicate(
        ensures /*&* (asType(t, result.get) === result.get)*/
      ),
      decreases = Some(DecreasesClauseNoRecursion[Post]()),
    ))
  }

  private def getPointerField(ptr: Expr[Pre]): Ref[Post, SilverField[Post]] = {
    val ptrT = ptr.t.asPointer.get
    val tElement = dispatch(ptrT.element)
    pointerField.getOrElseUpdate(
      (tElement, ptrT.unique), {
        globalDeclarations.declare(new SilverField(tElement)(
          PointerField(ptrT.element, ptrT.unique)
        ))
      },
    ).ref
  }

  // Only needed (and imported) when the program uses streams
  private lazy val streamFile = parse("stream_view")
  private lazy val refView = find[ADTFunction[Post]](
    find[AxiomaticDataType[Post]](streamFile, "stream_view"),
    "ref_view",
  )

  /** `ptr_view(s, p)`: the pointer at the same place as p in the view of stream
    * s. The reference of every element is the view of the reference of the
    * element of p.
    */
  private lazy val pointerView: Function[Post] = {
    implicit val o: Origin = StreamOrigin.where(name = "ptr_view")
    val pointerT = TAxiomatic[Post](pointerAdt.ref, Nil)
    val s = new Variable[Post](TInt())(o.where(name = "stream"))
    val p = new Variable[Post](pointerT)(o.where(name = "p"))
    globalDeclarations.declare(withResult((result: Result[Post]) => {
      val i = new Variable[Post](TInt())(o.where(name = "i"))
      function[Post](
        AbstractApplicable,
        TrueSatisfiable,
        returnType = pointerT,
        args = Seq(s, p),
        ensures = UnitAccountedPredicate(
          (offsetOf(result) === offsetOf(p.get)) &&
            (blockLengthOf(result) === blockLengthOf(p.get)) && Forall[Post](
              Seq(i),
              Seq(Seq(add(p.get, i.get)), Seq(add(result, i.get))),
              elementView(s.get, p.get, i.get, result),
            )
        ),
      )
    }))
  }

  private def offsetOf(p: Expr[Post])(implicit o: Origin): Expr[Post] =
    adtFunctionInvocation(pointerOffset.ref, args = Seq(p))

  private def blockLengthOf(p: Expr[Post])(implicit o: Origin): Expr[Post] =
    adtFunctionInvocation(
      blockLength.ref,
      args = Seq(adtFunctionInvocation(pointerBlock.ref, args = Seq(p))),
    )

  private def add(p: Expr[Post], i: Expr[Post])(
      implicit o: Origin
  ): Expr[Post] =
    functionInvocation(
      PanicBlame("The index is in the block."),
      pointerAdd.ref,
      Seq(p, i),
    )

  private def derefOf(p: Expr[Post])(implicit o: Origin): Expr[Post] =
    functionInvocation(
      PanicBlame("ptr_deref requires nothing."),
      pointerDeref.ref,
      Seq(p),
    )

  /** Element i of view (which is `ptr_view(s, p)`) is the view of element i of
    * p.
    */
  private def elementView(
      s: Expr[Post],
      p: Expr[Post],
      i: Expr[Post],
      view: Expr[Post],
  )(implicit o: Origin): Expr[Post] =
    ((const[Post](0) <= offsetOf(p) + i) &&
      (offsetOf(p) + i < blockLengthOf(p))) ==>
      (derefOf(add(view, i)) === adtFunctionInvocation[Post](
        refView.ref,
        args = Seq(s, derefOf(add(p, i))),
      ))

  /** The postcondition of ptr_view, for all pointers: when a permission in the
    * view of s is only known from a quantifier (such as a loop invariant), the
    * backend has no `ptr_view(s, p)` to instantiate it with. This gives one for
    * every element whose view is asked for.
    */
  private def viewLemma(s: Expr[Post])(implicit o: Origin): Statement[Post] = {
    val p =
      new Variable[Post](TAxiomatic(pointerAdt.ref, Nil))(o.where(name = "p"))
    val i = new Variable[Post](TInt())(o.where(name = "i"))
    Inhale(Forall[Post](
      Seq(p, i),
      Seq(Seq(adtFunctionInvocation[Post](
        refView.ref,
        args = Seq(s, derefOf(add(p.get, i.get))),
      ))),
      elementView(
        s,
        p.get,
        i.get,
        functionInvocation(
          PanicBlame("ptr_view requires nothing."),
          pointerView.ref,
          Seq(s, p.get),
        ),
      ),
    ))
  }

  /** All pairs of a type of element and a `unique` of the views of streams in
    * the program.
    */
  private var views: Seq[(Type[Pre], BigInt)] = Nil
  // Whether permissions go from view to view, as with events
  private var transfersViews: Boolean = false

  /** Moves all permissions in the view of stream `from`, with the values: to
    * the host, to the view of another stream, or nowhere (they are lost). For
    * the block of each pointer p of `pointers` to the host, e.g.:
    * {{{
    * inhale forall i: Int :: acc(p[i].f, perm(ptr_view(s, p)[i].f_stream))
    * inhale forall i: Int :: perm(ptr_view(s, p)[i].f_stream) > none ==>
    *   p[i].f == ptr_view(s, p)[i].f_stream
    * exhale forall i: Int ::
    *   acc(ptr_view(s, p)[i].f_stream, perm(ptr_view(s, p)[i].f_stream))
    * }}}
    * And with `more`, the same for all references r, with ref_view(s, r).
    */
  private def move(
      from: Expr[Pre],
      to: ViewTarget[Pre],
      pointers: Seq[Expr[Pre]],
      more: Boolean,
  )(implicit o: Origin): Statement[Post] =
    if (views.isEmpty)
      Block(Nil)
    else {
      val s = new Variable[Post](TInt())(o.where(name = "from_stream"))
      val t = new Variable[Post](TInt())(o.where(name = "to_stream"))
      val panic = StreamMoveIncomplete(o)
      def field(
          element: Type[Pre],
          unique: Option[BigInt],
      ): Ref[Post, SilverField[Post]] = {
        val newT = dispatch(element)
        pointerField.getOrElseUpdate(
          (newT, unique),
          globalDeclarations
            .declare(new SilverField(newT)(PointerField(element, unique))),
        ).ref
      }

      // The move for all values of a variable of type t in range: source,
      // host and target give the reference for that value
      def moveAll(
          t: Type[Post],
          range: Expr[Post] => Expr[Post],
          element: Type[Pre],
          unique: BigInt,
          source: Expr[Post] => Expr[Post],
          host: Expr[Post] => Expr[Post],
          target: Expr[Post] => Expr[Post],
          triggerOnField: Boolean,
          // Instead of the permission that the source holds, when that is
          // the same for all values
          uniform: Option[Expr[Post]] = None,
      ): Seq[Statement[Post]] = {
        val viewField = field(element, Some(unique))
        def bind() = new Variable[Post](t)(o.where(name = "i"))
        def held(i: Expr[Post]): Expr[Post] =
          uniform
            .getOrElse(CurPerm[Post](SilverFieldLocation(source(i), viewField)))
        def give(
            place: Expr[Post] => Expr[Post],
            f: Ref[Post, SilverField[Post]],
            onField: Boolean,
        ): Seq[Statement[Post]] = {
          val i1 = bind()
          val i2 = bind()
          def trigger(i: Expr[Post]): Seq[Seq[Expr[Post]]] =
            Seq(Seq(
              if (onField)
                SilverDeref(place(i), f)(panic)
              else
                place(i)
            ))
          Seq[Statement[Post]](
            Inhale(
              Starall[Post](
                Seq(i1),
                trigger(i1.get),
                range(i1.get) ==>
                  Perm(SilverFieldLocation(place(i1.get), f), held(i1.get)),
              )(panic)
            ),
            Inhale(Forall[Post](
              Seq(i2),
              trigger(i2.get),
              (range(i2.get) && (held(i2.get) > NoPerm[Post]())) ==>
                (SilverDeref(place(i2.get), f)(panic) ===
                  SilverDeref(source(i2.get), viewField)(panic)),
            )),
          )
        }
        val given =
          to match {
            case Nowhere => Nil
            case ToHost =>
              give(
                host,
                field(element, StreamViews.hostUnique(unique)),
                triggerOnField,
              )
            case ToView(_) => give(target, viewField, onField = false)
          }
        val i3 = bind()
        given :+ Exhale[Post](
          Starall[Post](
            Seq(i3),
            Seq(Seq(source(i3.get))),
            range(i3.get) ==>
              Perm(SilverFieldLocation(source(i3.get), viewField), held(i3.get)),
          )(panic)
        )(panic)
      }

      val pointerMoves = pointers.flatMap { p =>
        val (element, unique) =
          p.t match {
            case TPointer(element, unique) => (element, unique)
            case TNonNullPointer(element, unique) => (element, unique)
          }
        val view = StreamViews.viewUnique(unique)
        if (!views.contains((element, view)))
          Nil
        else {
          def ptr: Expr[Post] = unwrapOption(p, PanicBlame("It is not null."))
          def viewOf(stream: Expr[Post]): Expr[Post] =
            functionInvocation(
              PanicBlame("ptr_view requires nothing."),
              pointerView.ref,
              Seq(stream, ptr),
            )
          def range(i: Expr[Post]): Expr[Post] =
            (const[Post](0) <= offsetOf(ptr) + i) &&
              (offsetOf(ptr) + i < blockLengthOf(ptr))
          def source(i: Expr[Post]): Expr[Post] = derefOf(add(viewOf(s.get), i))
          def held(i: Expr[Post]): Expr[Post] =
            CurPerm[Post](
              SilverFieldLocation(source(i), field(element, Some(view)))
            )
          def movesOf(uniform: Option[Expr[Post]]) =
            moveAll(
              TInt(),
              range,
              element,
              view,
              source,
              i => derefOf(add(ptr, i)),
              i => derefOf(add(viewOf(t.get), i)),
              triggerOnField = false,
              uniform,
            )
          // Often, the source holds nothing, or the same permission for the
          // whole block. When permissions go through several views, that is
          // much easier for the backend than an amount for each location.
          // (`have` is the permission for the first one.) Otherwise, the extra
          // case costs more than it gains.
          val have = new Variable[Post](TRational())(o.where(name = "have"))
          val i = new Variable[Post](TInt())(o.where(name = "i"))
          def uniformMoves =
            Seq(Scope[Post](
              Seq(have),
              Block(Seq(
                assignLocal(
                  have.get,
                  Select[Post](
                    const[Post](0) < blockLengthOf(ptr),
                    held(const[Post](0) - offsetOf(ptr)),
                    NoPerm[Post](),
                  ),
                ),
                Branch[Post](Seq(
                  (
                    Forall[Post](
                      Seq(i),
                      Seq(Seq(source(i.get))),
                      range(i.get) ==> (held(i.get) === have.get),
                    ),
                    // (also when nothing moves: another branch is more work)
                    Block(movesOf(Some(have.get))),
                  ),
                  (tt[Post], Block(movesOf(None))),
                )),
              )),
            ))
          val moves =
            if (transfersViews)
              uniformMoves
            else
              movesOf(None)
          p.t match {
            case TPointer(_, _) =>
              Seq(Branch[Post](Seq((Not(OptEmpty(dispatch(p))), Block(moves)))))
            case _ => moves
          }
        }
      }
      val moreMoves =
        if (!more)
          Nil
        else {
          def refIn(stream: Expr[Post])(r: Expr[Post]): Expr[Post] =
            adtFunctionInvocation(refView.ref, args = Seq(stream, r))
          val lemmas =
            viewLemma(s.get) +:
              (to match {
                case ToView(_) => Seq(viewLemma(t.get))
                case _ => Nil
              })
          lemmas ++ views.flatMap { case (element, unique) =>
            moveAll(
              TRef(),
              _ => tt,
              element,
              unique,
              refIn(s.get),
              r => r,
              refIn(t.get),
              triggerOnField = true,
            )
          }
        }
      val moves = pointerMoves ++ moreMoves
      val init = assignLocal(s.get, dispatch(from))
      to match {
        case ToView(target) =>
          Scope(
            Seq(s, t),
            Block(Seq(
              init,
              assignLocal(t.get, dispatch(target)),
              // Moving to the same view would first double the permissions
              Branch(Seq((s.get !== t.get, Block(moves)))),
            )),
          )
        case _ => Scope(Seq(s), Block(init +: moves))
      }
    }

  private def unwrapOption(
      ptr: Expr[Pre],
      blame: Blame[PointerNull],
  ): Expr[Post] = {
    ptr.t match {
      case TPointer(_, _) =>
        dispatch(ptr) match {
          case OptSome(inner) => inner
          case newPtr => OptGet(newPtr)(PointerNullOptNone(blame, ptr))(ptr.o)
        }
      case TNonNullPointer(_, _) => dispatch(ptr)
    }
  }

  override def applyCoercion(e: => Expr[Post], coercion: Coercion[Pre])(
      implicit o: Origin
  ): Expr[Post] =
    coercion match {
      case CoerceNullPointer(_) => OptNoneTyped(TAxiomatic(pointerAdt.ref, Nil))
      case CoerceNonNullPointer(_) => OptSome(e)
      case other => super.applyCoercion(e, other)
    }

  override def postCoerce(program: Program[Pre]): Program[Post] = {
    casts =
      program.flatCollect {
        case PointerCast(from, to, fromSize, toSize)
            if from.t != to || differentSize(from.t, fromSize, toSize) =>
          Seq(
            castType(from.t.asPointer.get.element, fromSize),
            castType(to.asPointer.get.element, toSize),
          )
      }.toSet
    transfersViews = program.exists { case _: StreamTransfer[Pre] => true }
    views =
      program.collect {
        case TPointer(element, Some(u)) if StreamViews.isView(Some(u)) =>
          (element, u)
        case TNonNullPointer(element, Some(u)) if StreamViews.isView(Some(u)) =>
          (element, u)
      }.distinct
    super.postCoerce(program)
  }

  override def postCoerce(decl: Declaration[Pre]): Unit = {
    decl match {
      case axiom: ADTAxiom[Pre] =>
        context.having(InAxiom()) {
          allScopes.anySucceed(axiom, axiom.rewriteDefault())
        }
      case adt: AxiomaticDataType[Pre]
          if adt.o.find[SourceName].exists(_.name == "pointer") =>
        implicit val o: Origin = adt.o
        context.having(InAxiom()) {
          globalDeclarations.succeed(
            adt,
            adt.rewrite(decls = {
              val adtSucc = succ[AxiomaticDataType[Post]](adt)
              val addrSucc = succ[ADTFunction[Post]](adt.decls.collectFirst {
                case f: ADTFunction[Pre]
                    if f.o.find[SourceName].exists(_.name == "ptr_address") =>
                  f
              }.get)
              aDTDeclarations.collect {
                adt.decls.foreach(dispatch)
                casts.map { t =>
                  aDTDeclarations.declare(new ADTAxiom[Post](forall(
                    TAxiomatic(new LazyRef(pointerCastHelperAdt), Nil),
                    body = { p =>
                      InlinePattern(functionInvocation[Post](
                        TrueSatisfiable,
                        toCastHelperFunctions
                          .getOrElseUpdate(t, makeToCastHelperFunction(t.t))
                          .ref,
                        Seq(functionInvocation[Post](
                          TrueSatisfiable,
                          fromCastHelperFunctions
                            .getOrElseUpdate(t, makeFromCastHelperFunction(t.t))
                            .ref,
                          Seq(p),
                        )),
                      )) === p
                    },
                  )))
                  aDTDeclarations.declare(new ADTAxiom[Post](forall(
                    TAxiomatic(adtSucc, Nil),
                    body = { p =>
                      InlinePattern(functionInvocation[Post](
                        TrueSatisfiable,
                        fromCastHelperFunctions
                          .getOrElseUpdate(t, makeFromCastHelperFunction(t.t))
                          .ref,
                        Seq(functionInvocation[Post](
                          TrueSatisfiable,
                          toCastHelperFunctions
                            .getOrElseUpdate(t, makeToCastHelperFunction(t.t))
                            .ref,
                          Seq(p),
                        )),
                      )) === p
                    },
                  )))
                }

                aDTDeclarations.declare(new ADTAxiom[Post](foralls(
                  Seq(TAxiomatic(adtSucc, Nil), TInt()),
                  body = { case Seq(p, stride) =>
                    // TODO: Stop hardcoding this number!
                    LessEq(
                      adtFunctionInvocation(addrSucc, args = Seq(p, stride)),
                      const(BigInt("18446744073709551615")),
                    )
                  },
                  triggers = { case Seq(p, stride) =>
                    Seq(Seq(
                      adtFunctionInvocation(addrSucc, args = Seq(p, stride))
                    ))
                  },
                )))
              }._1
            }),
          )
        }
      case _ => super.postCoerce(decl)
    }
  }

  override def postCoerce(t: Type[Pre]): Type[Post] =
    t match {
      case TPointer(_, _) => TOption(TAxiomatic(pointerAdt.ref, Nil))
      case TNonNullPointer(_, _) => TAxiomatic(pointerAdt.ref, Nil)
      case other => super.postCoerce(other)
    }

  override def postCoerce(location: Location[Pre]): Location[Post] = {
    implicit val o: Origin = location.o
    location match {
      case loc @ PointerLocation(pointer) =>
        val arg =
          unwrapOption(pointer, loc.blame) match {
            case inv @ FunctionInvocation(ref, _, _, _, _, _)
                if ref.decl == pointerAdd.ref.decl =>
              inv
            case ptr =>
              FunctionInvocation[Post](
                ref = pointerAdd.ref,
                args = Seq(ptr, const(0)),
                typeArgs = Nil,
                Nil,
                Nil,
              )(PanicBlame("ptrAdd(ptr, 0) should be infallible"))
          }
        SilverFieldLocation(
          obj =
            FunctionInvocation[Post](
              ref = pointerDeref.ref,
              args = Seq(arg),
              typeArgs = Nil,
              Nil,
              Nil,
            )(PanicBlame("ptr_deref requires nothing."))(pointer.o),
          field = getPointerField(pointer),
        )
      case other => other.rewriteDefault()
    }
  }

  override def postCoerce(s: Statement[Pre]): Statement[Post] = {
    implicit val o: Origin = s.o
    s match {
      case StreamSynchronize(stream, giveBack, pointers, more) =>
        move(
          stream,
          if (giveBack)
            ToHost
          else
            Nowhere,
          pointers,
          more,
        )
      case StreamTransfer(from, to, pointers, more) =>
        move(from, ToView(to), pointers, more)
      case scope: Scope[Pre] =>
        scope.rewrite(body = Block(scope.locals.collect {
          case WithExactType(v, oldT: TNonNullPointer[Pre]) => {
            val firstUse = scope.body.collectFirst {
              case l @ Local(Ref(variable)) if variable == v => l
            }
            if (
              firstUse.isDefined && scope.body.collectFirst {
                // This is a bit hacky, we're looking specifically for pointer initialisers from LowerHeapVariable
                case InvokeProcedure(
                      Ref(p),
                      Seq(),
                      Seq(l @ Local(Ref(variable))),
                      Seq(),
                      Seq(),
                      Seq(),
                    )
                    if variable == v &&
                      p.o.find[LabelContext]
                        .contains(LowerHeapVariables.PointerCreationLabel) =>
                  System.identityHashCode(l) !=
                    System.identityHashCode(firstUse.get)
                case ProcedureInvocation(
                      Ref(p),
                      Seq(),
                      Seq(l @ Local(Ref(variable))),
                      Seq(),
                      Seq(),
                      Seq(),
                      false,
                    )
                    if variable == v &&
                      p.o.find[LabelContext]
                        .contains(LowerHeapVariables.PointerCreationLabel) =>
                  System.identityHashCode(l) !=
                    System.identityHashCode(firstUse.get)
                case Assign(l @ Local(Ref(variable)), _) if variable == v =>
                  System.identityHashCode(l) !=
                    System.identityHashCode(firstUse.get)
              }.getOrElse(true)
            ) {
              val newT = dispatch(oldT.element)
              Seq(
                InvokeProcedure[Post](
                  pointerCreationMethods.getOrElseUpdate(
                    oldT,
                    makePointerCreationMethod(oldT, newT),
                  ).ref,
                  Nil,
                  Seq(Local(succ(v))),
                  Nil,
                  Nil,
                  Nil,
                )(TrueSatisfiable)
              )
            } else { Nil }
          }
        }.flatten :+ dispatch(scope.body)))
      case _ => s.rewriteDefault()
    }
  }

  private def rewriteTopLevelPointerSubscriptInTrigger(
      e: Expr[Pre]
  ): Expr[Post] = {
    implicit val o: Origin = e.o
    e match {
      case add @ PointerAdd(pointer, offset) =>
        FunctionInvocation[Post](
          ref = pointerAdd.ref,
          args = Seq(unwrapOption(pointer, add.blame), dispatch(offset)),
          typeArgs = Nil,
          Nil,
          Nil,
        )(NoContext(PointerBoundsPreconditionFailed(add.blame, pointer)))
      case sub @ PointerSubscript(pointer, index) =>
        FunctionInvocation[Post](
          ref = pointerDeref.ref,
          args = Seq(
            FunctionInvocation[Post](
              ref = pointerAdd.ref,
              args = Seq(unwrapOption(pointer, sub.blame), dispatch(index)),
              typeArgs = Nil,
              Nil,
              Nil,
            )(NoContext(PointerBoundsPreconditionFailed(sub.blame, index)))
          ),
          typeArgs = Nil,
          Nil,
          Nil,
        )(PanicBlame("ptr_deref requires nothing."))
      case DerefPointer(add @ PointerAdd(pointer, offset)) =>
        FunctionInvocation[Post](
          ref = pointerDeref.ref,
          args = Seq(
            FunctionInvocation[Post](
              ref = pointerAdd.ref,
              args = Seq(unwrapOption(pointer, add.blame), dispatch(offset)),
              typeArgs = Nil,
              Nil,
              Nil,
            )(NoContext(PointerBoundsPreconditionFailed(add.blame, pointer)))
          ),
          typeArgs = Nil,
          Nil,
          Nil,
        )(PanicBlame("ptr_deref requires nothing."))
      case deref @ DerefPointer(pointer) =>
        FunctionInvocation[Post](
          ref = pointerDeref.ref,
          args = Seq(if (!context.topOption.contains(InAxiom())) {
            FunctionInvocation[Post](
              ref = pointerAdd.ref,
              // Always index with zero, otherwise quantifiers with pointers do not get triggered
              args = Seq(unwrapOption(pointer, deref.blame), const(0)),
              typeArgs = Nil,
              Nil,
              Nil,
            )(NoContext(
              DerefPointerBoundsPreconditionFailed(deref.blame, pointer)
            ))
          } else { unwrapOption(pointer, deref.blame) }),
          typeArgs = Nil,
          Nil,
          Nil,
        )(PanicBlame("ptr_deref requires nothing."))
      case other => dispatch(other)
    }
  }

  override def preCoerce(e: Expr[Pre]): Expr[Pre] = {
    implicit val o: Origin = e.o
    e match {
      case d @ DerefPointer(a @ PointerAdd(p, i)) =>
        PointerSubscript(p, i)(DerefAddToSubscriptBlame(d.blame, a.blame))
      case _ => super.preCoerce(e)
    }
  }

  override def postCoerce(e: Expr[Pre]): Expr[Post] = {
    implicit val o: Origin = e.o
    e match {
      case f @ Forall(_, triggers, _) =>
        f.rewrite(triggers =
          triggers.map(_.map(rewriteTopLevelPointerSubscriptInTrigger))
        )
      case s @ Starall(_, triggers, _) =>
        s.rewrite(triggers =
          triggers.map(_.map(rewriteTopLevelPointerSubscriptInTrigger))
        )
      case e @ Exists(_, triggers, _) =>
        e.rewrite(triggers =
          triggers.map(_.map(rewriteTopLevelPointerSubscriptInTrigger))
        )
      case sub @ PointerSubscript(pointer, index) =>
        SilverDeref(
          obj =
            FunctionInvocation[Post](
              ref = pointerDeref.ref,
              args = Seq(
                FunctionInvocation[Post](
                  ref = pointerAdd.ref,
                  args = Seq(unwrapOption(pointer, sub.blame), dispatch(index)),
                  typeArgs = Nil,
                  Nil,
                  Nil,
                )(NoContext(PointerBoundsPreconditionFailed(sub.blame, index)))
              ),
              typeArgs = Nil,
              Nil,
              Nil,
            )(PanicBlame("ptr_deref requires nothing.")),
          field = getPointerField(pointer),
        )(PointerFieldInsufficientPermission(sub.blame, sub))
      case add @ PointerAdd(pointer, offset) =>
        val inv =
          FunctionInvocation[Post](
            ref = pointerAdd.ref,
            args = Seq(unwrapOption(pointer, add.blame), dispatch(offset)),
            typeArgs = Nil,
            Nil,
            Nil,
          )(NoContext(PointerBoundsPreconditionFailed(add.blame, pointer)))
        pointer.t match {
          case TPointer(_, _) => OptSome(inv)
          case TNonNullPointer(_, _) => inv
        }
      case deref @ DerefPointer(pointer) =>
        SilverDeref(
          obj =
            FunctionInvocation[Post](
              ref = pointerDeref.ref,
              args = Seq(if (!context.topOption.contains(InAxiom())) {
                FunctionInvocation[Post](
                  ref = pointerAdd.ref,
                  // Always index with zero, otherwise quantifiers with pointers do not get triggered
                  args = Seq(unwrapOption(pointer, deref.blame), const(0)),
                  typeArgs = Nil,
                  Nil,
                  Nil,
                )(NoContext(
                  DerefPointerBoundsPreconditionFailed(deref.blame, pointer)
                ))
              } else { unwrapOption(pointer, deref.blame) }),
              typeArgs = Nil,
              Nil,
              Nil,
            )(PanicBlame("ptr_deref requires nothing.")),
          field = getPointerField(pointer),
        )(PointerFieldInsufficientPermission(deref.blame, deref))
      case len @ PointerBlockLength(pointer) =>
        ADTFunctionInvocation[Post](
          typeArgs = Some((blockAdt.ref, Nil)),
          ref = blockLength.ref,
          args = Seq(ADTFunctionInvocation[Post](
            typeArgs = Some((pointerAdt.ref, Nil)),
            ref = pointerBlock.ref,
            args = Seq(unwrapOption(pointer, len.blame)),
          )),
        )
      case off @ PointerBlockOffset(pointer) =>
        ADTFunctionInvocation[Post](
          typeArgs = Some((pointerAdt.ref, Nil)),
          ref = pointerOffset.ref,
          args = Seq(unwrapOption(pointer, off.blame)),
        )
      case pointerLen @ PointerLength(pointer) =>
        postCoerce(
          PointerBlockLength(pointer)(pointerLen.blame) -
            PointerBlockOffset(pointer)(pointerLen.blame)
        )
      case view @ StreamView(stream, pointer) =>
        val inv = functionInvocation[Post](
          PanicBlame("ptr_view requires nothing."),
          pointerView.ref,
          Seq(dispatch(stream), unwrapOption(pointer, view.blame)),
        )
        pointer.t match {
          case TPointer(_, _) => OptSome(inv)
          case TNonNullPointer(_, _) => inv
        }
      case to @ ToNonNull(value) =>
        OptGet(dispatch(value))(PointerNullOptNone(to.blame, value))
      case PointerCast(value, targetType, fromSize, toSize) =>
        val newValue = dispatch(value)
        (targetType, value.t) match {
          case (a, b) if a == b && !differentSize(b, fromSize, toSize) =>
            newValue
          case (target: PointerType[Pre], value: PointerType[Pre])
              if target.unique != value.unique &&
                target.element == value.element &&
                !differentSize(value, fromSize, toSize) =>
            // Should not occur
            ???
          case (TPointer(innerType, _), TPointer(original, _)) =>
            Select[Post](
              OptEmpty(newValue),
              OptNoneTyped(TAxiomatic(pointerAdt.ref, Nil)),
              OptSome(applyAsTypeFunction(
                original,
                innerType,
                fromSize,
                toSize,
                value,
                OptGet(newValue)(PanicBlame(
                  "Can never be null since this is ensured in the conditional expression"
                )),
              )),
            )
          case (TNonNullPointer(innerType, _), TPointer(original, _)) =>
            applyAsTypeFunction(
              original,
              innerType,
              fromSize,
              toSize,
              value,
              OptGet(newValue)(PanicBlame(
                "Casting a pointer to a non-null pointer implies the pointer must be statically known to be non-null"
              )),
            )
          case (TPointer(innerType, _), TNonNullPointer(original, _)) =>
            OptSome(applyAsTypeFunction(
              original,
              innerType,
              fromSize,
              toSize,
              value,
              newValue,
            ))
          case (TNonNullPointer(innerType, _), TNonNullPointer(original, _)) =>
            applyAsTypeFunction(
              original,
              innerType,
              fromSize,
              toSize,
              value,
              newValue,
            )
          case (_, _) =>
            throw Unreachable(
              s"Pointer cast with unknown pointer types: $targetType and ${value.t}"
            )
        }
      case blck @ PointerBlock(p) =>
        ADTFunctionInvocation[Post](
          typeArgs = None,
          ref = pointerBlock.ref,
          args = Seq(unwrapOption(p, blck.blame)),
        )
      case addr @ PointerAddress(p, elementSize) =>
        adtFunctionInvocation[Post](
          ref = pointerAddress.ref,
          args = Seq(unwrapOption(p, addr.blame), dispatch(elementSize)),
        )
      case to @ PointerToAdt(p, TAxiomatic(Ref(adt), args)) =>
        functionInvocation(
          TrueSatisfiable,
          ref =
            toAdtFunctions.getOrElseUpdate(
              (adt, args), {
                val name =
                  "ptr_to_" + adt.o.find[SourceName].map(_.name)
                    .getOrElse("unknown")
                val inv = globalDeclarations.declare(
                  function[Post](
                    AbstractApplicable,
                    TrueSatisfiable,
                    TAxiomatic(pointerAdt.ref, Nil),
                    Seq(
                      new Variable[Post](
                        TAxiomatic(succ(adt), args.map(dispatch))
                      )(PointerToAdtOrigin.where(name = "a"))
                    ),
                  )(PointerToAdtOrigin.where(name = name + "_inv"))
                )
                val p =
                  new Variable[Post](TAxiomatic(pointerAdt.ref, Nil))(
                    PointerToAdtOrigin.where(name = "p")
                  )
                globalDeclarations.declare(withResult((result: Result[Post]) =>
                  function[Post](
                    AbstractApplicable,
                    TrueSatisfiable,
                    TAxiomatic(succ(adt), args.map(dispatch)),
                    Seq(p),
                    ensures = UnitAccountedPredicate(
                      p.get === functionInvocation(
                        TrueSatisfiable,
                        ref = inv.ref,
                        args = Seq(result),
                      )
                    ),
                  )(PointerToAdtOrigin.where(name = name))
                ))
              },
            ).ref,
          args = Seq(p match {
            case PointerAdd(_, _) => unwrapOption(p, to.blame)
            case _ if context.topOption.contains(InAxiom()) =>
              unwrapOption(p, to.blame)
            case _ =>
              FunctionInvocation[Post](
                ref = pointerAdd.ref,
                args = Seq(unwrapOption(p, to.blame), const(0)),
                typeArgs = Nil,
                Nil,
                Nil,
              )(PanicBlame(
                "Pointer out of bounds, but this should not be possible since index equals 0"
              ))
          }),
        )
      case other => super.postCoerce(other)
    }
  }

  private def applyAsTypeFunction(
      fromType: Type[Pre],
      toType: Type[Pre],
      fromSize: Expr[Pre],
      toSize: Expr[Pre],
      preExpr: Expr[Pre],
      postExpr: Expr[Post],
  )(implicit o: Origin): Expr[Post] = {
    asType(
      fromType,
      toType,
      fromSize,
      toSize,
      preExpr match {
        case PointerAdd(_, _) => postExpr
        // Don't add ptrAdd in an ADT axiom since we cannot use functions with preconditions there
        case _ if context.topOption.contains(InAxiom()) => postExpr
        case _ =>
          FunctionInvocation[Post](
            ref = pointerAdd.ref,
            // Always index with zero, otherwise quantifiers with pointers do not get triggered
            args = Seq(postExpr, const(0)),
            typeArgs = Nil,
            Nil,
            Nil,
          )(PanicBlame(
            "Pointer out of bounds in pointer cast (no appropriate blame available)"
          ))
      },
    )
  }

  private def asType(
      fromType: Type[Pre],
      toType: Type[Pre],
      fromSize: Expr[Pre],
      toSize: Expr[Pre],
      expr: Expr[Post],
  )(implicit o: Origin): Expr[Post] = {
    functionInvocation[Post](
      PanicBlame("as_type requires nothing"),
      asTypeFunctions.getOrElseUpdate(
        (castType(fromType, fromSize), castType(toType, toSize)),
        makeAsTypeFunction(fromType, toType, fromSize, toSize),
      ).ref,
      Seq(expr),
    )
  }
}
