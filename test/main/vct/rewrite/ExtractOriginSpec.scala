package vct.rewrite

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import vct.col.ast._
import vct.col.origin._
import vct.col.rewrite.InitialGeneration
import vct.col.rewrite.util.Extract

class ExtractOriginSpec extends AnyFlatSpec with Matchers {
  type G = InitialGeneration
  implicit val o: Origin = DiagnosticOrigin

  private def checkOccurrences(makeOccurrence: Origin => Expr[G]): Unit = {
    val origins = (1 to 4).map(i => Origin(Seq(LabelContext(s"occurrence $i"))))
    val before = Block[G](Seq(
      Assign(makeOccurrence(origins(0)), makeOccurrence(origins(1)))(AssignLocalOk),
      Assign(makeOccurrence(origins(2)), makeOccurrence(origins(3)))(AssignLocalOk),
    ))

    val Block(Seq(Assign(target1, value1), Assign(target2, value2))) =
      Extract[G]().extract(before)
    val occurrences = Seq(target1, value1, target2, value2)
    occurrences.map(_.o) shouldEqual origins
    val declarations = occurrences.map {
      case Local(ref) => ref.decl
      case other => fail(s"Expected an extracted local, got $other")
    }
    all(declarations) shouldBe declarations.head
  }

  it should "preserve the origins of each read and write of a free local" in {
    val variable = new Variable[G](TInt())
    checkOccurrences(origin => Local[G](variable.ref)(origin))
  }

  it should "preserve the origins of each read and write of a free heap local" in {
    val variable = new LocalHeapVariable[G](TInt())
    checkOccurrences(origin => HeapLocal[G](variable.ref)(origin))
  }

  it should "preserve origins in a decreases clause" in {
    val variable = new Variable[G](TInt())
    val first = Origin(Seq(LabelContext("first")))
    val second = Origin(Seq(LabelContext("second")))
    val before = DecreasesClauseTuple[G](Seq(
      Local[G](variable.ref)(first),
      Local[G](variable.ref)(second),
    ))

    val DecreasesClauseTuple(values) = Extract[G]().extract(before)
    values.map(_.o) shouldEqual Seq(first, second)
  }
}
