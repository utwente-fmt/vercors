package vct.col.ast.expr.heap.read

import vct.col.ast.{
  AddrOf,
  AddrOfConstCast,
  AddrOfUniqueCast,
  AmbiguousSubscript,
  Deref,
  DerefPointer,
  PointerSubscript,
  TConstPointer,
  TNonNullPointer,
  TPointer,
  Type,
  Unique,
}
import vct.col.print._
import vct.col.ast.ops.AddrOfOps
import vct.col.ref.Ref

trait AddrOfImpl[G] extends AddrOfOps[G] {
  this: AddrOf[G] =>
  override lazy val t: Type[G] = {
    e match {
      case DerefPointer(p) => p.t
      // Not for every p: if p is a CTArray this gives the wrong type
      case AmbiguousSubscript(p, _) if isUnique(p.t) => p.t
      case PointerSubscript(p, _) => p.t
      case AddrOfConstCast(e) => TConstPointer(e.t)
      case AddrOfUniqueCast(e, unique) => TPointer(e.t, Some(unique))
      case d @ Deref(_, Ref(f)) =>
        TNonNullPointer(
          d.t,
          f.flags.collectFirst { case Unique(unique) => unique },
        )
      case _ => TPointer(e.t, None)
    }
  }

  private def isUnique(t: Type[G]): Boolean =
    t match {
      case TPointer(_, unique) => unique.isDefined
      case TNonNullPointer(_, unique) => unique.isDefined
      case _ => false
    }

  override def precedence: Int = Precedence.PREFIX
  override def layout(implicit ctx: Ctx): Doc = Text("&") <> assoc(e)
}
