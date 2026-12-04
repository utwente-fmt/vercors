package vct.col.ast.helpers.generator

import vct.col.ast.helpers.defn.Constants.{Expr, ExprName, Origin}
import vct.col.ast.helpers.defn.Naming.typ
import vct.col.ast.structure.{AllNodesGenerator, NodeDefinition}

import java.nio.file.Path
import scala.meta._

/** Generates CoerceExprVisitor: one method per expression node, called by that
  * node's coerceVisit (see [[Ops]]), so that CoercingRewriter.coerce(Expr)
  * dispatches with one virtual call instead of a match over all expressions.
  */
class CoerceExprVisitor extends AllNodesGenerator {
  override def generate(out: Path, definitions: Seq[NodeDefinition]): Unit =
    ResultStream.write(
      out.resolve("CoerceExprVisitor.scala"),
      source"""
        package vct.col.ast.rewrite

        trait CoerceExprVisitor[G] {
          ..${definitions.filter(_.family == ExprName).map(node => q"""
              def ${CoerceExprVisitor.visitName(node)}(e: ${typ(node)}[G])(implicit o: $Origin): $Expr[G] =
                throw new _root_.scala.MatchError(e)
            """).toList}
        }
      """,
    )
}

object CoerceExprVisitor {
  def visitName(node: NodeDefinition): Term.Name =
    Term.Name("coerce" + node.name.base)
}
