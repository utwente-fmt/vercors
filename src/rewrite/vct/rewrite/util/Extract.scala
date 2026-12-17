package vct.col.rewrite.util

import vct.col.ast._
import vct.col.origin._
import vct.col.rewrite.util.FreeVariables.{
  FreeThisModel,
  FreeThisObject,
  ReadFreeHeapVar,
  ReadFreeVar,
  ReadTypeVar,
  WriteFreeHeapVar,
  WriteFreeVar,
}
import vct.col.util.AstBuildHelpers.{VarBuildHelpers, assignLocal}
import vct.col.util.Substitute
import vct.result.VerificationError.UserError

import scala.collection.immutable.ListMap
import scala.collection.mutable

/** Substitute fresh variables for values that are free under a node (or nodes)
  */
case object Extract {
  private def ExtractOrigin(name: String): Origin =
    Origin(Seq(PreferredName(Seq(name)), LabelContext("extracted")))

  def substituteLocals[G](
      subs: Map[Expr[G], Expr[G]],
      typeSubs: Map[TVar[G], Type[G]] = Map.empty[TVar[G], Type[G]],
  ): Substitute[G] =
    new Substitute[G](subs, typeSubs) {
      override def dispatch(expr: Expr[G]): Expr[G] =
        expr match {
          case occurrence @ (Local(_) | HeapLocal(_)) =>
            this.subs.get(occurrence) match {
              case Some(Local(ref)) => Local(ref)(occurrence.o)
              case _ => super.dispatch(expr)
            }
          case _ => super.dispatch(expr)
        }
    }

  /** Note: expressions must be free of assignments to locals (not necessarily
    * all side effects), and type variables.
    */
  def extract[G](
      nodes: Expr[G]*
  ): (Seq[Expr[G]], ListMap[Variable[G], Expr[G]]) = {
    val extract = Extract[G]()
    val result = nodes.map(extract.extract)
    val extract.Data(ts, in, inForOut, out, outHeap, _) = extract.finish()
    require(ts.isEmpty)
    require(inForOut.isEmpty)
    require(out.isEmpty)
    require(outHeap.isEmpty)
    (result, in)
  }

  case class GenericsNotSupported(n: Node[_]) extends UserError {
    override def code: String = "genericsNotSupported"
    override def text: String = n.o.messageInContext("Generics not supported")
  }
}

case class Extract[G]() {
  import Extract._

  private var map = ListMap[FreeVariables.FreeVariable[G], Variable[G]]()
  private var mapHeap = ListMap[FreeVariables.FreeVariable[G], Variable[G]]()
  private val write = mutable.Set[Local[G]]()
  private val read = mutable.Set[Local[G]]()
  private val writeHeap = mutable.Set[HeapLocal[G]]()
  private val readHeap = mutable.Set[HeapLocal[G]]()

  def getOrElseUpdate(
      free: FreeVariables.FreeVariable[G],
      update: => Variable[G],
  ): Variable[G] =
    if (map.contains(free))
      map(free)
    else {
      val newVariable = update
      map += free -> newVariable
      map(free)
    }

  private def updateExprs(node: Node[G]): ListMap[Expr[G], Expr[G]] =
    FreeVariables.freeVariables(node).collect {
      case free @ ReadFreeVar(v) =>
        read += v
        v -> Local(
          getOrElseUpdate(free, new Variable(extract(v.t))(v.ref.decl.o))
            .ref[Variable[G]]
        )(v.o)
      case WriteFreeVar(v) =>
        write += v
        v -> Local(
          getOrElseUpdate(
            ReadFreeVar(v),
            new Variable(extract(v.t))(v.ref.decl.o),
          ).ref[Variable[G]]
        )(v.o)
      case free @ ReadFreeHeapVar(v) =>
        readHeap += v
        v -> Local(
          getOrElseUpdate(free, new Variable(extract(v.t))(v.ref.decl.o))
            .ref[Variable[G]]
        )(v.o)
      case WriteFreeHeapVar(v) =>
        writeHeap += v
        v -> Local(
          getOrElseUpdate(
            ReadFreeHeapVar(v),
            new Variable(extract(v.t))(v.ref.decl.o),
          ).ref[Variable[G]]
        )(v.o)
      case free @ FreeThisObject(t) =>
        if (t.cls.decl.typeArgs.nonEmpty)
          throw GenericsNotSupported(t.cls.decl)
        t -> Local(
          getOrElseUpdate(
            free,
            new Variable(extract(t.cls.decl.classType(Seq())))(ExtractOrigin(
              "this"
            )),
          ).ref[Variable[G]]
        )(ExtractOrigin(""))
      case free @ FreeThisModel(t) =>
        t -> Local(
          getOrElseUpdate(
            free,
            new Variable(extract(TModel(t.cls)))(ExtractOrigin("this")),
          ).ref[Variable[G]]
        )(ExtractOrigin(""))
    }.to(ListMap)

  private def updateTypes(node: Node[G]): ListMap[TVar[G], Type[G]] =
    FreeVariables.freeVariables(node).collect { case free @ ReadTypeVar(v) =>
      v -> TVar(
        getOrElseUpdate(free, new Variable(v.ref.decl.t)(v.ref.decl.o))
          .ref[Variable[G]]
      )(ExtractOrigin(""))
    }.to(ListMap)

  private def substitution(node: Node[G]): Substitute[G] =
    substituteLocals(updateExprs(node), updateTypes(node))

  def extract(expr: Expr[G]): Expr[G] = substitution(expr).dispatch(expr)

  def extract(typ: Type[G]): Type[G] = substitution(typ).dispatch(typ)

  /** Note: statements must not have jumps into them, or jumps out of the
    * statement.
    */
  def extract(stat: Statement[G]): Statement[G] = {
    val sub = substitution(stat)
    sub.labelDecls.scope { sub.dispatch(stat) }
  }

  def extract(decr: DecreasesClause[G]): DecreasesClause[G] = {
    val sub = substitution(decr)
    sub.labelDecls.scope { sub.dispatch(decr) }
  }

  case class Data(
      types: ListMap[Variable[G], Type[G]],
      in: ListMap[Variable[G], Expr[G]],
      inForOut: ListMap[(Variable[G], Variable[G]), Expr[G]],
      out: ListMap[Variable[G], Expr[G]],
      outHeap: ListMap[Variable[G], Expr[G]],
      initialAssignments: Statement[G],
  )

  def finish(): Data = {
    val types = map.collect { case (ReadTypeVar(v), extracted) =>
      extracted -> v
    }.to(ListMap)

    // Locals that are not written: their usage becomes a parameter
    val in = map.collect {
      case (ReadFreeVar(v), extracted) if !write.contains(v) => extracted -> v
      case (ReadFreeHeapVar(v), extracted) if !writeHeap.contains(v) =>
        extracted -> v
      case (FreeThisObject(t), extracted) => extracted -> t
      case (FreeThisModel(t), extracted) => extracted -> t
    }.to(ListMap)

    // Locals that are written and read: get an initial value as a parameter, all usages are an out parameter
    val inForOut = map.collect {
      case (ReadFreeVar(v), extracted)
          if read.contains(v) && write.contains(v) =>
        (new Variable[G](extract(v.t))(v.ref.decl.o), extracted) -> v
      case (ReadFreeHeapVar(v), extracted)
          if readHeap.contains(v) && writeHeap.contains(v) =>
        (new Variable[G](extract(v.t))(v.ref.decl.o), extracted) -> v
    }.to(ListMap)

    // Locals that are written and read: the out parameter is assigned the initial value immediately
    val initialAssignments =
      Block(
        (for (((in, out), _) <- inForOut)
          yield {
            implicit val o: Origin = in.o
            assignLocal(out.get, in.get)
          }).toSeq
      )(ExtractOrigin(""))

    // Locals that are written: get an out parameter. The initial value is skipped if not read.
    val out = map.collect {
      case (ReadFreeVar(v), extracted) if write.contains(v) => extracted -> v
    }.to(ListMap)

    val outHeap = map.collect {
      case (ReadFreeHeapVar(v), extracted) if writeHeap.contains(v) =>
        extracted -> v
    }.to(ListMap)

    Data(types, in, inForOut, out, outHeap, initialAssignments)
  }
}
