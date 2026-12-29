package vct.rewrite.util

import vct.col.ast._
import vct.col.origin._
import vct.col.util.AstBuildHelpers._

/** Arrays inside a struct (fields with the flag InlineArray), represented by a
  * pointer.
  */
object InlineArrays {
  private object InBounds
      extends PanicBlame("The array in a struct has all its elements")

  def size[G](f: InstanceField[G]): Option[BigInt] =
    f.flags.collectFirst { case InlineArray(Some(size)) => size }

  def unsupportedCopy[G](f: InstanceField[G]): Boolean =
    f.flags.exists { case InlineArray(None) => true; case _ => false }

  private def element[G](array: Expr[G], i: Expr[G])(
      implicit o: Origin
  ): Expr[G] = PointerSubscript(array, i)(InBounds)

  private def inRange[G](i: Expr[G], size: BigInt)(
      implicit o: Origin
  ): Expr[G] = const[G](0) <= i && i < const[G](size)

  /** Permission for all elements */
  def elements[G](array: Expr[G], size: BigInt, perm: Expr[G])(
      implicit o: Origin
  ): Expr[G] =
    starall[G](
      PanicBlame("The elements of an array are different"),
      TInt(),
      i =>
        inRange(i, size) ==>
          Perm(PointerLocation(PointerAdd(array, i)(InBounds))(InBounds), perm),
      i => Seq(Seq(element(array, i))),
    )

  /** The array of a new struct */
  def created[G](array: Expr[G], size: BigInt)(implicit o: Origin): Expr[G] =
    foldStar(Seq(
      array !== Null[G](),
      PointerBlockLength(array)(InBounds) === const[G](size),
      PointerBlockOffset(array)(InBounds) === const[G](0),
      elements(array, size, WritePerm()),
    ))

  /** Permission for all elements of target, with the values of source */
  def copied[G](target: Expr[G], source: Expr[G], size: BigInt)(
      implicit o: Origin
  ): Expr[G] =
    elements(target, size, WritePerm()) &* forall[G](
      TInt(),
      i => inRange(i, size) ==> (element(target, i) === element(source, i)),
      i => Seq(Seq(element(target, i))),
    )

  /** Some permission for all elements */
  def readable[G](array: Expr[G], size: BigInt)(implicit o: Origin): Expr[G] =
    (array !== Null[G]()) &*
      (const[G](size) <= PointerLength(array)(InBounds)) &* starall[G](
        PanicBlame("The elements of an array are different"),
        TInt(),
        i =>
          inRange(i, size) ==>
            Value(PointerLocation(PointerAdd(array, i)(InBounds))(InBounds)),
        i => Seq(Seq(element(array, i))),
      )
}
