package vct.col.ast.lang.gpgpu

import vct.col.ast.StreamPlace
import vct.col.ast.ops.StreamPlaceFamilyOps

trait StreamPlaceImpl[G] extends StreamPlaceFamilyOps[G] {
  this: StreamPlace[G] =>
}
