package vct.col.ast.helpers.generator

import vct.col.ast.helpers.defn.Constants.{Coercion, Expr, ExprName, Origin}
import vct.col.ast.helpers.defn.Naming.typ
import vct.col.ast.structure
import vct.col.ast.structure.{AllNodesGenerator, NodeDefinition}

import java.nio.file.Path
import scala.meta._

/** Generates CoerceExprVisitor: one method per expression node, called by that
  * node's coerceVisit (see [[Ops]]), so that CoercingRewriter.coerce(Expr)
  * dispatches with one virtual call instead of a match over all expressions.
  */
class CoerceExprVisitor extends AllNodesGenerator {
  override def generate(out: Path, definitions: Seq[NodeDefinition]): Unit = {
    ResultStream.write(
      out.resolve("TypeCoercionVisitor.scala"),
      source"""
        package vct.col.ast.rewrite

        /** One method per type node, for the coercion rules specific to that
          * source type. Abstract, so that a new type node does not compile until
          * its rules (possibly none) are written. Returns `otherwise` (the rest of
          * the lookup) when none of its rules apply.
          */
        trait TypeCoercionVisitor {
          ..${definitions.filter(_.family == CoerceExprVisitor.TypeName).map(node => q"""
              def ${CoerceExprVisitor.anyCoercionName(node)}[G](source: ${typ(node)}[G], target: ${CoerceExprVisitor.TypeT}[G], otherwise: => _root_.scala.Option[$Coercion[G]]): _root_.scala.Option[$Coercion[G]]
            """).toList}
        }
      """,
    )
    ResultStream.write(
      out.resolve("CoerceExprVisitor.scala"),
      source"""
        package vct.col.ast.rewrite

        /** One method per expression node, to coerce that expression. Abstract, so
          * that a new expression node does not compile until it is handled.
          */
        trait CoerceExprVisitor[G] {
          ..${definitions.filter(_.family == ExprName).map(node => q"""
              def ${CoerceExprVisitor.visitName(node)}(e: ${typ(node)}[G])(implicit o: $Origin): $Expr[G]
            """).toList}
        }
      """,
    )
  }
}

object CoerceExprVisitor {
  val TypeName: structure.Name = structure
    .Name(Seq("_root_", "vct", "col", "ast", "Type"))
  val TypeT: Type = typ(TypeName)

  def anyCoercionName(node: NodeDefinition): Term.Name =
    Term.Name("anyCoercionFrom" + node.name.base)

  def visitName(node: NodeDefinition): Term.Name =
    Term.Name("coerce" + node.name.base)
}
