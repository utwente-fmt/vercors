package vct.col.ast.lang.llvm

import org.scalatest.flatspec.AnyFlatSpec
import vct.col.ast.LLVMLocal
import vct.col.origin.{DiagnosticOrigin, Origin, PanicBlame}
import vct.col.resolve.NoSuchNameError

class LLVMLocalSpec extends AnyFlatSpec {
  sealed trait G
  implicit val o: Origin = DiagnosticOrigin

  behavior of "LLVMLocal.t"

  it should "report an unresolved local as a resolution error instead of a crash" in {
    val local = LLVMLocal[G]("a")(PanicBlame("unused"))
    val error = intercept[NoSuchNameError] {
      local.t
    }
    assert(error.kind == "local")
    assert(error.name == "a")
    assert(error.code == "noSuchName")
  }
}
