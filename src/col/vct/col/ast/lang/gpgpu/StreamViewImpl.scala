package vct.col.ast.lang.gpgpu

import vct.col.ast._
import vct.col.ast.ops.StreamViewOps
import vct.col.print._

object StreamViews {

  /** The memory that streams hold is kept apart from the memory of the host by
    * the `unique` of the pointer: this maps a pointer of the host to the
    * pointer of the streams. All streams share one `unique`; the view of a
    * pointer in another stream is another pointer.
    */
  private val VIEW_BASE: BigInt = BigInt(2).pow(32)

  def viewUnique(unique: Option[BigInt]): BigInt =
    unique match {
      case None => VIEW_BASE
      case Some(id) => VIEW_BASE + 1 + id
    }

  def isView(unique: Option[BigInt]): Boolean = unique.exists(_ >= VIEW_BASE)

  /** The `unique` of the host for the `unique` of a view. */
  def hostUnique(unique: BigInt): Option[BigInt] =
    if (unique == VIEW_BASE)
      None
    else
      Some(unique - VIEW_BASE - 1)

  def isView[G](t: Type[G]): Boolean =
    t match {
      case TPointer(_, u) => isView(u)
      case TNonNullPointer(_, u) => isView(u)
      case _ => false
    }

  def viewType[G](t: Type[G]): Type[G] =
    t match {
      // Before TypeQualifierCoercion, the unique is part of the element type
      case TPointer(TUnique(e, id), None) =>
        TPointer(TUnique(e, viewUnique(Some(id))), None)
      case TNonNullPointer(TUnique(e, id), None) =>
        TNonNullPointer(TUnique(e, viewUnique(Some(id))), None)
      case TPointer(e, u) => TPointer(e, Some(viewUnique(u)))
      case TNonNullPointer(e, u) => TNonNullPointer(e, Some(viewUnique(u)))
      case other => other
    }
}

trait StreamViewImpl[G] extends StreamViewOps[G] {
  this: vct.col.ast.StreamView[G] =>
  override lazy val t: Type[G] =
    pointer.t match {
      case CPPPrimitiveType(specs) =>
        StreamViews.viewType(vct.col.resolve.lang.CPP.unwrappedType(pointer.t))
      case other => StreamViews.viewType(other)
    }

  override def precedence: Int = Precedence.ATOMIC
  override def layout(implicit ctx: Ctx): Doc =
    Text("\\stream_view(") <> Doc.args(Seq(stream, pointer)) <> ")"
}
