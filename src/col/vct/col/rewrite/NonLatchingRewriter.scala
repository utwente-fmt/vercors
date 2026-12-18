package vct.col.rewrite

import vct.col.ast._
import vct.col.ast.rewrite.BaseNonLatchingRewriter
import vct.col.util.CurrentRewriteProgramContext
import vct.result.VerificationError

class NonLatchingRewriter[Pre, Post]()
    extends BaseNonLatchingRewriter[Pre, Post] {
  override def dispatch(program: Program[Pre]): Program[Post] =
    VerificationError.withContext(CurrentRewriteProgramContext(program)) {
      program.rewriteDefault()
    }

  override def dispatch(decl: Declaration[Pre]): Unit =
    allScopes.anySucceed(decl, decl.rewriteDefault())

  // The size, signedness and rank of a C/C++ integer type are not fields of
  // the node, so a plain rewrite would lose them (e.g. for the type of a
  // local variable, which bitwise operations need)
  override def dispatch(t: Type[Pre]): Type[Post] =
    t match {
      case old @ TCInt() =>
        val cint = TCInt[Post]()(old.o)
        cint.storedBits = old.storedBits
        cint.signed = old.signed
        cint.rank = old.rank
        cint
      case other => other.rewriteDefault()
    }
}
