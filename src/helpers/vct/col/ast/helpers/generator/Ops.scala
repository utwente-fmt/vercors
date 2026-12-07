package vct.col.ast.helpers.generator

import vct.col.ast.helpers.defn.Constants.{
  Coercion,
  Expr,
  ExprName,
  OpsPackage,
  Origin,
}
import vct.col.ast.helpers.defn.Naming._
import vct.col.ast.structure.{NodeDefinition, NodeGenerator}

import java.nio.file.Path
import scala.meta._

class Ops extends NodeGenerator {
  override def generate(out: Path, node: NodeDefinition): Unit =
    ResultStream.write(
      out.resolve(s"${node.name.base}Ops.scala"),
      source"""
        package $OpsPackage

        trait ${opsTrait(node)}[G]
          extends ${Init(t"${compareType(node)}[G]", Name.Anonymous(), Nil)}
          with ${Init(t"${rewriteType(node)}[G]", Name.Anonymous(), Nil)}
          with ${Init(t"${subnodesType(node)}[G]", Name.Anonymous(), Nil)}
          with ${Init(t"${serializeType(node)}[G]", Name.Anonymous(), Nil)}
        { this: ${typ(node)}[G] =>
          ..${coerceVisit(node)}
        }
      """,
    )

  def coerceVisit(node: NodeDefinition): List[Stat] =
    if (node.family == ExprName)
      List(q"""
        def coerceVisit(v: _root_.vct.col.ast.rewrite.CoerceExprVisitor[G])(implicit o: $Origin): $Expr[G] =
          v.${CoerceExprVisitor.visitName(node)}(this)
      """)
    else if (node.family == CoerceExprVisitor.TypeName)
      List(q"""
        def anyCoercionVisit(v: _root_.vct.col.ast.rewrite.TypeCoercionVisitor, target: ${CoerceExprVisitor.TypeT}[G], otherwise: => _root_.scala.Option[$Coercion[G]]): _root_.scala.Option[$Coercion[G]] =
          v.${CoerceExprVisitor.anyCoercionName(node)}[G](this, target, otherwise)
      """)
    else
      Nil
}
