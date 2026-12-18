package vct.col.ast.family.coercion

import vct.col.ast.CoerceStringPointer
import vct.col.ast.ops.CoerceStringPointerOps

trait CoerceStringPointerImpl[G] extends CoerceStringPointerOps[G] {
  this: CoerceStringPointer[G] =>
}
