package vct.rewrite.lang

import com.typesafe.scalalogging.LazyLogging
import hre.util.ScopedStack
import vct.col.ast._
import vct.col.ast.lang.c.CTVector.WrongVectorType
import vct.col.ast.util.ExpressionEqualityCheck.isConstantInt
import vct.col.compare.Compare
import vct.rewrite.VariableToPointer
import vct.rewrite.lang.LangSpecificToCol.{NotAValue, InvalidPointerComparison}
import vct.col.origin._
import vct.col.ref.{LazyRef, Ref}
import vct.col.resolve.lang.C
import vct.col.resolve.ctx._
import vct.col.resolve.lang.C.nameFromDeclarator
import vct.col.rewrite.{Generation, Rewritten}
import vct.col.typerules.{CoercionUtils, TypeSize}
import vct.col.util.SuccessionMap
import vct.col.util.AstBuildHelpers._
import vct.result.Message
import vct.result.VerificationError.{Unreachable, UserError}

import scala.annotation.tailrec
import scala.collection.mutable

import scala.collection.mutable.ListBuffer

case object LangCToCol {
  private case class MultipleSharedMemoryDeclaration(decl: Node[_])
      extends UserError {
    override def code: String = "multipleSharedMemoryDeclaration"
    override def text: String =
      decl.o.messageInContext(
        s"We don't support declaring multiple shared memory variables at a single line."
      )
  }

  private case class WrongGPUKernelParameterType(param: CParam[_])
      extends UserError {
    override def code: String = "wrongParameterType"
    override def text: String =
      param.o.messageInContext(
        s"This parameter has a type that is not allowed as parameter in a GPU kernel."
      )
  }

  private case class WrongGPUType(param: CParam[_]) extends UserError {
    override def code: String = "wrongGPUType"
    override def text: String =
      param.o.messageInContext(
        s"This parameter has a type that is not allowed outside of a GPU kernel."
      )
  }

  private case class WrongExtractBody(n: CExtractGPUKernelBody[_])
      extends UserError {
    override def code: String = "wrongExtractBody"
    override def text: String =
      n.o.messageInContext(
        s"It is only allowed to extract a body of GPU kernel."
      )
  }

  private case class MissingKernelDim(kernel: CGpgpuKernelSpecifier[_])
      extends UserError {
    override def code: String = "missingKernelDim"
    override def text: String =
      kernel.o.messageInContext(
        "This kernel has no `kernel_dim` clause. Add e.g. `kernel_dim 1;` to its contract to state how many dimensions (1, 2 or 3) of the grid and blocks it uses."
      )
  }

  private case class WrongKernelDim(dim: CGpuKernelDim[_]) extends UserError {
    override def code: String = "wrongKernelDim"
    override def text: String =
      dim.o.messageInContext("The kernel dimension must be 1, 2 or 3.")
  }

  private case class KernelDimOnNonKernel(dim: CGpuKernelDim[_])
      extends UserError {
    override def code: String = "kernelDimOnNonKernel"
    override def text: String =
      dim.o.messageInContext(
        "`kernel_dim` can only be used in the contract of a GPU kernel."
      )
  }

  private case class SharedMemSizeBlame(
      inv: GpgpuCudaKernelInvocation[_],
      elementType: Type[_],
  ) extends Blame[DivByZero] {
    override def blame(error: DivByZero): Unit =
      inv.blame.blame(SharedMemTypeSizeMayBeZero(inv, elementType))
  }

  private case class MultipleDynamicSharedMemory(
      inv: GpgpuCudaKernelInvocation[_]
  ) extends UserError {
    override def code: String = "multipleDynamicSharedMemory"
    override def text: String =
      inv.o.messageInContext(
        "This kernel declares more than one `extern __shared__` array, which is not supported."
      )
  }

  private case class WrongGPUKernelInvocation(inv: CInvocation[_])
      extends UserError {
    override def code: String = "wrongGPUKernelInvocation"
    override def text: String =
      inv.o.messageInContext(
        "A kernel called as a function needs the block and grid dimensions (x, y, z) as its first six arguments."
      )
  }

  private case class WrongCType(decl: Declaration[_]) extends UserError {
    override def code: String = "wrongCType"
    override def text: String =
      decl.o
        .messageInContext(s"This declaration has a type that is not supported.")
  }

  private case class UnsupportedArrayInitialiser(decl: Declaration[_])
      extends UserError {
    override def code: String = "unsupportedArrayInitialiser"
    override def text: String =
      decl.o.messageInContext(
        "VerCors does not support array initialisers for multi-dimensional arrays yet"
      )
  }

  private case class MissingArraySize(node: Node[_]) extends UserError {
    override def code: String = "unsupportedArrayInitialiser"
    override def text: String =
      node.o.messageInContext(
        "VerCors does not support arrays with incomplete sizes yet"
      )
  }

  private case class WrongStructType(decl: Node[_]) extends UserError {
    override def code: String = "wrongStructType"

    override def text: String =
      decl.o.messageInContext(s"This has a struct type that is not supported.")
  }

  private case class WrongUniqueFieldStruct(decl: Node[_]) extends UserError {
    override def code: String = "wrongUniqueFieldStruct"

    override def text: String =
      decl.o.messageInContext(
        s"Cannot add a unique pointer field towards a field which already had one for that field."
      )
  }

  private case class WrongOpenCLLiteralVector(e: Node[_]) extends UserError {
    override def code: String = "wrongOpenCLLiteralVector"

    override def text: String =
      e.o.messageInContext(s"This OpenCL literal vector is not supported.")
  }

  private case class TypeUsedAsValue(decl: Node[_]) extends UserError {
    override def code: String = "typeUsedAsValue"

    override def text: String =
      decl.o.messageInContext(s"This type name is incorrectly used a value.")
  }

  private case class WrongGPULocalType(local: Declaration[_])
      extends UserError {
    override def code: String = "wrongGPULocalType"
    override def text: String =
      local.o.messageInContext(
        s"This local (shared) declaration has a type that is not allowed inside a GPU kernel."
      )
  }

  private case class NotDynamicSharedMem(e: Expr[_]) extends UserError {
    override def code: String = "notDynamicSharedMem"
    override def text: String =
      e.o.messageInContext(
        s"`\\shared_mem_size` should reference a dynamic shared memory location."
      )
  }

  private case class WrongBarrierSpecifier(b: GpgpuBarrier[_])
      extends UserError {
    override def code: String = "wrongBarrierSpecifier"
    override def text: String =
      b.o.messageInContext(s"The barrier has incorrect specifiers.")
  }

  private case class UnsupportedBarrierPermission(e: Node[_])
      extends UserError {
    override def code: String = "unsupportedBarrierPermission"
    override def text: String =
      e.o.messageInContext(s"This is unsupported for barrier for now.")
  }

  private case class RedistributingBarrier(
      v: CNameTarget[_],
      barrier: GpgpuBarrier[_],
      global: Boolean,
  ) extends UserError {
    def memFence: String =
      if (global)
        "CLK_GLOBAL_MEM_FENCE"
      else
        "CLK_LOCAL_MEM_FENCE"
    override def code: String = "redistributingBarrier"
    override def text: String =
      barrier.o.messageInContext(
        s"Trying to redistribute the variable `$v` in a GPU barrier, but need the fence `$memFence` to do this."
      )
  }

  private case class CDoubleContracted(
      decl: CGlobalDeclaration[_],
      defn: CFunctionDefinition[_],
  ) extends UserError {
    override def code: String = "multipleContracts"
    override def text: String =
      Message.messagesInContext(
        defn.o -> "This method has a non-empty contract at its definition, ...",
        decl.o -> "... but its forward declaration also has a contract.",
      )
  }

  private case class KernelBlame(
      kernel: CGpgpuKernelSpecifier[_],
      callable: Blame[CallableFailure],
  ) extends Blame[KernelFailure] {
    override def blame(error: KernelFailure): Unit =
      error match {
        case KernelCallableFailure(failure) => callable.blame(failure)
        case other => kernel.blame.blame(other)
      }
  }

  private case class LocalArrayInUse(
      decl: CLocalDeclaration[_],
      blame: Blame[ArraySizeError],
  ) extends Blame[ExhaleFailed] {
    override def blame(error: ExhaleFailed): Unit =
      blame.blame(LocalArrayMayBeInUse(decl))
  }

  private case class ArrayMallocFailed(inv: CInvocation[_])
      extends Blame[ArraySizeError] {
    override def blame(error: ArraySizeError): Unit =
      error match {
        case ArraySize(arr) => inv.blame.blame(MallocSize(inv))
        case other => throw Unreachable(s"Invalid invocation failure: $other")
      }
  }

  private case class VectorBoundFailed(subscript: AmbiguousSubscript[_])
      extends Blame[InvocationFailure] {
    override def blame(error: InvocationFailure): Unit =
      error match {
        case PreconditionFailed(path, _, _) =>
          path match {
            case FailLeft +: _ =>
              subscript.blame.blame(VectorBoundNegative(subscript))
            case FailRight +: _ =>
              subscript.blame.blame(VectorBoundExceedsLength(subscript))
            case _ => PanicBlame("Should not occur")
          }
        case other => throw Unreachable(s"Invalid invocation failure: $other")
      }
  }

  private case class UnsupportedCast(c: CCast[_]) extends UserError {
    override def code: String = "unsupportedCast"
    override def text: String =
      c.o.messageInContext("This cast is not supported")
  }

  private case class UnsupportedMalloc(c: Expr[_]) extends UserError {
    override def code: String = "unsupportedMalloc"
    override def text: String =
      c.o.messageInContext(
        "Only 'malloc' of the format '(t *) malloc(x*sizeof(t)' is supported."
      )
  }

  private case class TypeSizeMayBeZeroBlame(
      c: CCast[_],
      blame: Blame[FrontendInvocationError],
  ) extends Blame[DivByZero] {
    override def blame(error: DivByZero): Unit =
      blame.blame(TypeSizeMayBeZero(c))
  }
}

case class LangCToCol[Pre <: Generation](rw: LangSpecificToCol[Pre])
    extends LazyLogging {
  import LangCToCol._
  type Post = Rewritten[Pre]
  implicit val implicitRewriter: AbstractRewriter[Pre, Post] = rw

  private val cFunctionSuccessor
      : SuccessionMap[CFunctionDefinition[Pre], Procedure[Post]] =
    SuccessionMap()
  private val cFunctionDeclSuccessor
      : SuccessionMap[(CGlobalDeclaration[Pre], Int), Procedure[Post]] =
    SuccessionMap()
  private val cNameSuccessor: SuccessionMap[CNameTarget[Pre], Variable[Post]] =
    SuccessionMap()
  private val cLocalHeapNameSuccessor
      : SuccessionMap[CNameTarget[Pre], LocalHeapVariable[Post]] =
    SuccessionMap()
  private val cGlobalNameSuccessor
      : SuccessionMap[CNameTarget[Pre], HeapVariable[Post]] = SuccessionMap()
  private val cStructSuccessor
      : SuccessionMap[CGlobalDeclaration[Pre], Class[Post]] = SuccessionMap()
  private val cStructFieldsSuccessor: SuccessionMap[
    (CGlobalDeclaration[Pre], CStructMemberDeclarator[Pre]),
    InstanceField[Post],
  ] = SuccessionMap()
  private val cCurrentDefinitionParamSubstitutions
      : ScopedStack[Map[CParam[Pre], CParam[Pre]]] = ScopedStack()
  // All integer types are equal, so their ranks are in the key too: int and long
  // long may have different sizes, int and unsigned int have the same size
  private val sizeOfFunctions
      : SuccessionMap[(Type[Pre], Option[Int]), Function[Post]] =
    SuccessionMap()

  private def sizeOfKey(t: Type[Pre]): (Type[Pre], Option[Int]) = {
    def rank(t: Type[Pre]): Option[Int] =
      getBaseType(t) match {
        case int: TCInt[Pre] => Some(int.rank)
        case CTArray(_, inner) => rank(inner)
        case _ => None
      }
    (t, rank(t))
  }

  private val cKernelSuccessor
      : SuccessionMap[CFunctionDefinition[Pre], GpuKernel[Post]] =
    SuccessionMap()
  private val cKernelDeclSuccessor
      : SuccessionMap[(CGlobalDeclaration[Pre], Int), GpuKernel[Post]] =
    SuccessionMap()

  private val dynamicSharedMemNames: mutable.LinkedHashSet[CNameTarget[Pre]] =
    mutable.LinkedHashSet()
  private val staticSharedMemNames: mutable.LinkedHashMap[CNameTarget[
    Pre
  ], (Type[Post], Seq[Expr[Post]], Blame[ArraySizeError])] = mutable
    .LinkedHashMap()
  private val globalMemNames: mutable.Set[RefCParam[Pre]] = mutable.Set()
  var inRequiresOfKernel = false
  private var kernelSpecifier: Option[CGpgpuKernelSpecifier[Pre]] = None
  private val functionPointers
      : mutable.Map[CFunctionDefinition[Pre], Function[Post]] = mutable.Map()
  private val parameterContext: ScopedStack[Unit] = ScopedStack()

  private def CStructOrigin(sdecl: CStructDeclaration[_]): Origin =
    sdecl.o.sourceName(sdecl.name.get).withContent(TypeName("struct"))

  private def CStructFieldOrigin(cdecl: CDeclarator[_]): Origin =
    cdecl.o.sourceName(nameFromDeclarator(cdecl))

  def rewriteUnit(cUnit: CTranslationUnit[Pre]): Unit = {
    cUnit.declarations.foreach(rw.dispatch)
  }

  def sharedSize(shared: SharedMemSize[Pre]): Expr[Post] =
    shared.pointer match {
      case loc: CLocal[Pre] if loc.ref.exists(dynamicSharedMemNames.contains) =>
        GpuSharedMemSize[Post](cNameSuccessor.ref(loc.ref.get), TCInt())(
          shared.o
        )
      case _ => throw NotDynamicSharedMem(shared.pointer)
    }

  def gpuAtomic(atomic: GpgpuAtomic[Pre]): Statement[Post] = {
    implicit val o: Origin = atomic.o
    GpgpuAtomic[Post](
      rw.dispatch(atomic.impl),
      rw.dispatch(atomic.before),
      rw.dispatch(atomic.after),
    )(atomic.blame)
  }

  private def isRatFloatOrInt(t: Type[Pre]): Boolean =
    getBaseType(t) match {
      case _: FloatType[Pre] => true
      case _: TRational[Pre] => true
      case _: IntType[Pre] => true
      case _ => false
    }

  private def isInt(t: Type[Pre]): Boolean =
    getBaseType(t) match {
      // TBool handled in CTypeConversions
      case _: IntType[Pre] | TBool() => true
      case _ => false
    }

  private def isFloat(t: Type[Pre]): Boolean =
    getBaseType(t) match {
      case _: FloatType[Pre] => true
      case _ => false
    }

  @tailrec
  private def getBaseType[G](t: Type[G]): Type[G] =
    t match {
      case CPrimitiveType(specs) =>
        getBaseType(C.getPrimitiveType(specs, None, Some(t)))
      case TUnique(it, _) => getBaseType(it)
      case TConst(it) => getBaseType(it)
      case t @ TClassUnique(cls, _) => t.inner
      case CTStructUnique(it, _, _) => getBaseType(it)
      case _ => t
    }

  @tailrec
  private def isConst[G](t: Type[G]): Boolean =
    t match {
      case CPrimitiveType(specs) =>
        isConst(C.getPrimitiveType(specs, None, Some(t)))
      case TConst(it) => true
      case _ => false
    }

  @tailrec
  private def getUnique[G](t: Type[G]): Option[BigInt] =
    t match {
      case CPrimitiveType(specs) =>
        getUnique(C.getPrimitiveType(specs, None, Some(t)))
      case TUnique(it, unique) => Some(unique)
      case _ => None
    }

  private def getStructType[G](t: Type[G]): CType[G] =
    t match {
      case CPrimitiveType(specs) => ???
      // getStructType(C.getPrimitiveType(specs, None, Some(t)))
      case st: CTStructUnique[G] => st
      case st: CTStruct[G] => st
      case _ => throw WrongStructType(t)
    }

  private def getBaseStructTypeWithUnique[G](
      t: Type[G],
      m: Map[Ref[G, CStructMemberDeclarator[G]], BigInt] =
        Map[Ref[G, CStructMemberDeclarator[G]], BigInt](),
  ): Option[(CTStruct[G], Map[Ref[G, CStructMemberDeclarator[G]], BigInt])] =
    t match {
      case CPrimitiveType(specs) => ???
//        getBaseStructTypeWithUnique(C.getPrimitiveType(specs, Some(t)), m)
      case CTStructUnique(it, ref, unique) =>
        if (m.contains(ref))
          throw WrongUniqueFieldStruct(t)
        getBaseStructTypeWithUnique(it, m + (ref -> unique))
      case ts: CTStruct[G] => Some(ts, m)
      case _ => None
    }

  private def castIsId(exprType: Type[Pre], castType: Type[Pre]): Boolean = {
    (getBaseType(castType), getBaseType(exprType)) match {
      case (tc @ TCInt(), te @ TCInt()) =>
        tc.signed == te.signed && tc.rank == te.rank
      case (tc, te) if tc == te && tc.bits == te.bits => true
      case (TCInt(), TBoundedInt(_, _)) => true
      case (TBoundedInt(_, _), TCInt()) => true
      case _ => false
    }
  }

  // The type of sizes and thread indices: an int, with a known size for the bounds
  // checks
  private def sizeType: TCInt[Post] = {
    val t = TCInt[Post]()
    t.storedBits = TypeSize.Exact(32)
    t.signed = true
    t
  }

  def sizeOf(t: Type[Pre], sizeOfOrigin: Origin): Expr[Post] = {
    implicit val o: Origin = t.o
    t.bits match {
      case TypeSize.Exact(size) => c_const(size / 8)(sizeOfOrigin)
      case b @ (TypeSize.Unknown() | TypeSize.Minimally(_)) =>
        // Special casing arrays with runtime size
        t match {
          case CTArray(Some(size), innerType) =>
            val sizeVar = new Variable[Post](sizeType)
            functionInvocation(
              TrueSatisfiable,
              sizeOfFunctions.getOrElseUpdate(
                sizeOfKey(t), {
                  rw.globalDeclarations
                    .declare(withResult((result: Result[Post]) =>
                      function[Post](
                        AbstractApplicable,
                        TrueSatisfiable,
                        sizeType,
                        args = Seq(sizeVar),
                        ensures = UnitAccountedPredicate(innerType.bits match {
                          case TypeSize.Unknown() => tt
                          case TypeSize.Minimally(size) =>
                            result >= sizeVar.get * c_const(size / 8)
                          case TypeSize.Exact(size) =>
                            result === sizeVar.get * c_const(size / 8)
                        }),
                      )(o.where(name = s"sizeOf_$t"))
                    ))
                },
              ).ref[Function[Post]],
              args = Seq(rw.dispatch(size)),
            )(sizeOfOrigin)
          case _ =>
            functionInvocation(
              TrueSatisfiable,
              sizeOfFunctions.getOrElseUpdate(
                sizeOfKey(t), {
                  rw.globalDeclarations
                    .declare(withResult((result: Result[Post]) =>
                      function[Post](
                        AbstractApplicable,
                        TrueSatisfiable,
                        sizeType,
                        ensures = UnitAccountedPredicate(b match {
                          case TypeSize.Unknown() => tt
                          case TypeSize.Minimally(size) =>
                            result >= c_const(size / 8)
                        }),
                      )(o.where(name = s"sizeOf_$t"))
                    ))
                },
              ).ref[Function[Post]],
            )(sizeOfOrigin)
        }
    }
  }

  def rewriteComparison(cmp: Expr[Pre]): Expr[Post] = {
    val (l, r) =
      cmp match {
        case AmbiguousEq(left, right, _, None) => (left, right)
        case AmbiguousNeq(left, right, _, None) => (left, right)
        case AmbiguousGreater(left, right, None) => (left, right)
        case AmbiguousLess(left, right, None) => (left, right)
        case AmbiguousGreaterEq(left, right, None) => (left, right)
        case AmbiguousLessEq(left, right, None) => (left, right)
        case _ => return cmp.rewriteDefault()
      }

    val leftPtr = l.t.asPointer
    val rightPtr = r.t.asPointer
    if (leftPtr.isDefined && rightPtr.isDefined) {
      if (
        CoercionUtils.getAnyCoercion(leftPtr.get.element, rightPtr.get.element)
          .isDefined
      ) {
        val elementSize = Some(sizeOf(leftPtr.get.element, cmp.o))
        cmp match {
          case e @ AmbiguousEq(_, _, _, _) =>
            e.rewrite(elementSize = elementSize)
          case e @ AmbiguousNeq(_, _, _, _) =>
            e.rewrite(elementSize = elementSize)
          case e @ AmbiguousGreater(_, _, _) =>
            e.rewrite(elementSize = elementSize)
          case e @ AmbiguousLess(_, _, _) =>
            e.rewrite(elementSize = elementSize)
          case e @ AmbiguousGreaterEq(_, _, _) =>
            e.rewrite(elementSize = elementSize)
          case e @ AmbiguousLessEq(_, _, _) =>
            e.rewrite(elementSize = elementSize)
        }
      } else { throw InvalidPointerComparison(cmp.o) }
    } else { cmp.rewriteDefault() }
  }

  private def isMalloc(e: Expr[Pre]): Boolean =
    e match {
      case CInvocation(CLocal("__vercors_malloc"), _, _, _, _) => true
      case _ => false
    }

  def cast(c: CCast[Pre]): Expr[Post] =
    c match {
      // The memory would count twice: as ints and as long longs
      case CCast(e, t)
          if !isMalloc(e) &&
            (for {
              from <- getBaseType(e.t).asPointer
              to <- getBaseType(t).asPointer
            } yield (getBaseType(from.element), getBaseType(to.element)))
              .exists {
                case (from: TCInt[Pre], to: TCInt[Pre]) => from.rank != to.rank
                case (from: FloatType[Pre], to: FloatType[Pre]) =>
                  from.bits != to.bits
                case _ => false
              } =>
        throw LangCPPToCol.PointerElementSizes(c)
      case CCast(e, t) if castIsId(e.t, t) => rw.dispatch(c.expr)
      case CCast(e, t) if isInt(e.t) && isInt(t) =>
        Cast(rw.dispatch(e), TypeValue(rw.dispatch(t))(c.o))(c.o)
      case CCast(e, t)
          if (isFloat(t) && isRatFloatOrInt(e.t)) ||
            (isRatFloatOrInt(t) && isFloat(e.t)) =>
        // We can convert between rationals, integers and floats
        CastFloat[Post](rw.dispatch(c.expr), rw.dispatch(t))(c.o)

      case cast @ CCast(_, TOpenCLVector(_, _)) =>
        createOpenCLLiteralVector(cast)
      case CCast(
            inv @ CInvocation(
              CLocal("__vercors_malloc"),
              Seq(arg),
              Nil,
              Nil,
              false,
            ),
            tcast,
          ) =>
        val t2 =
          tcast match {
            case CTPointer(t2) => t2
            case _ => throw UnsupportedMalloc(c)
          }
        val (t1, size) =
          arg match {
            case SizeOf(t1) if castIsId(t1, t2) => (t1, c_const[Post](1)(c.o))
            case AmbiguousMult(l, SizeOf(t1)) if castIsId(t1, t2) =>
              (t1, rw.dispatch(l))
            case AmbiguousMult(SizeOf(t1), r) if castIsId(t1, t2) =>
              (t1, rw.dispatch(r))
            case _ =>
              (
                t2,
                FloorDiv(rw.dispatch(arg), sizeOf(t2, c.o))(
                  TypeSizeMayBeZeroBlame(c, inv.blame)
                )(c.o),
              )
          }
        NewPointer(rw.dispatch(t2), size, None)(ArrayMallocFailed(inv))(c.o)
      case CCast(CInvocation(CLocal("__vercors_malloc"), _, _, _, _), _) =>
        throw UnsupportedMalloc(c)
      case CCast(n @ Null(), t) if t.asPointer.isDefined => rw.dispatch(n)
      case CCast(e, t) if e.t.asPointer.isDefined && t.asPointer.isDefined =>
        val eElement = e.t.asPointer.get.element
        val tElement = t.asPointer.get.element
        val newEElement = getBaseType(rw.dispatch(eElement))
        val newTElement = getBaseType(rw.dispatch(tElement))
        if (
          newEElement == TVoid[Post]() || newTElement == TVoid[Post]() ||
          CoercionUtils.firstElementIsType(newEElement, newTElement) ||
          CoercionUtils.firstElementIsType(newTElement, newEElement)
        ) {
          PointerCast(
            rw.dispatch(e),
            rw.dispatch(t),
            sizeOf(eElement, c.o),
            sizeOf(tElement, c.o),
          )(c.o)
        } else { throw UnsupportedCast(c) }
      case CCast(e, t @ TCInt()) if e.t.asPointer.isDefined =>
        if (isUniquePointerElement(e.t.asPointer.get.element))
          throw UnsupportedCast(c)
        IntegerPointerCast(
          rw.dispatch(e),
          rw.dispatch(t),
          getStride(e.t.asPointer.get.element, c.o),
        )(c.o)
      case CCast(e, t @ CTPointer(innerType))
          if getBaseType(e.t).isInstanceOf[TCInt[Pre]] &&
            !isUniquePointerElement(innerType) =>
        IntegerPointerCast(
          rw.dispatch(e),
          TPointer(rw.dispatch(innerType), None),
          getStride(innerType, c.o),
        )(c.o)
      // Handled in CTypeConversions
      case CCast(e, t @ TBool()) if e.t.asPointer.isDefined =>
        Cast(rw.dispatch(e), TypeValue(rw.dispatch(t))(c.o))(c.o)
      case _ => throw UnsupportedCast(c)
    }

  // Traverse all type qualifiers
  private def isUniquePointerElement(t: Type[Pre]): Boolean =
    t match {
      case TUnique(_, _) => true
      case TConst(inner) => isUniquePointerElement(inner)
      case CTStructUnique(inner, _, _) => isUniquePointerElement(inner)
      case _ => false
    }

  private def getStride(t: Type[Pre], o: Origin): Expr[Post] =
    t match {
      case t @ CTArray(_, _) => sizeOf(getArrayType(t), o)
      case _ => sizeOf(t, o)
    }

  private def rewriteGPUParam(
      cParam: CParam[Pre],
      kernelSpecifier: CGpgpuKernelSpecifier[Pre],
  ): Unit = {
    cParam.drop()
    implicit val o: Origin = cParam.o
    val varO = o.sourceName(C.getDeclaratorInfo(cParam.declarator).name)
    val cRef = RefCParam(cParam)
    val tp = new TypeProperties(cParam.specifiers, cParam)

    kernelSpecifier match {
      case OpenCLKernel() =>
        if (tp.isGlobal && tp.arrayOrPointer && !tp.extern)
          globalMemNames.add(cRef)
        else if (
          tp.isShared && tp.arrayOrPointer && !tp.extern &&
          tp.innerType.isDefined
        ) {
          addDynamicShared(cRef, tp.innerType.get, tp.arraySizes, varO, cParam)
          // Return, since shared memory locations are declared and initialized at thread block level, not kernel level
          return
        } else if (!tp.shared && !tp.global && !tp.arrayOrPointer && !tp.extern)
          ()
        else
          throw WrongGPUKernelParameterType(cParam)
      case CUDAKernel() =>
        if (!tp.global && !tp.shared && tp.arrayOrPointer && !tp.extern)
          globalMemNames.add(cRef)
        else if (!tp.shared && !tp.global && !tp.arrayOrPointer && !tp.extern)
          ()
        else
          throw WrongGPUKernelParameterType(cParam)
    }

    val v = {
      new Variable[Post](cParam.specifiers.collectFirst {
        case t: CSpecificationType[Pre] => rw.dispatch(t.t)
      }.get)(varO)
    }
    cNameSuccessor(cRef) = v
    rw.variables.declare(v)
  }

  def rewriteParam(cParam: CParam[Pre]): Unit = {
    parameterContext.having(()) {
      if (kernelSpecifier.isDefined)
        return rewriteGPUParam(cParam, kernelSpecifier.get)
      cParam.specifiers.collectFirst {
        case GPULocal() => throw WrongGPUType(cParam)
        case GPUGlobal() => throw WrongGPUType(cParam)
      }
      val prop = new TypeProperties(cParam.specifiers, cParam)
      if (!prop.validCParam)
        throw WrongCType(cParam)
      val specType = rw.dispatch(prop.mainType.get)

      cParam.drop()
      val v =
        new Variable[Post](specType)(
          cParam.o.sourceName(C.getDeclaratorInfo(cParam.declarator).name)
        )
      cNameSuccessor(RefCParam(cParam)) = v
      rw.variables.declare(v)
    }
  }

  def rewriteFunctionDef(func: CFunctionDefinition[Pre]): Unit = {
    func.drop()
    val info = C.getDeclaratorInfo(func.declarator)
    val returnType =
      func.specs.collectFirst { case t: CSpecificationType[Pre] =>
        rw.dispatch(t.t)
      }.get
    val pure = func.specs.collectFirst { case CPure() => () }.isDefined
    val inline = func.specs.collectFirst { case CInline() => () }.isDefined
    val opaque = func.specs.collectFirst { case COpaque() => () }.isDefined

    val (contract, subs: Map[CParam[Pre], CParam[Pre]]) =
      func.ref match {
        case Some(RefCGlobalDeclaration(decl, idx))
            if decl.decl.contract.nonEmpty =>
          if (func.contract.nonEmpty)
            throw CDoubleContracted(decl, func)

          val declParams =
            C.getDeclaratorInfo(decl.decl.inits(idx).decl).params.get
          val defnParams = info.params.get

          (decl.decl.contract, declParams.zip(defnParams).toMap)
        case _ => (func.contract, Map.empty)
      }

    val namedO = func.o.sourceName(info.name)
    cCurrentDefinitionParamSubstitutions.having(subs) {
      func.specs
        .collectFirst { case k: CGpgpuKernelSpecifier[Pre] => k } match {
        case Some(k) =>
          val extract =
            func.specs.collectFirst { case k: CExtractGPUKernelBody[_] => () }
              .isDefined
          val kernel = rw.globalDeclarations.declare(kernelDeclaration(
            namedO,
            contract,
            info,
            Some(func.body),
            k,
            func.blame,
            extractBody = extract,
            specs = func.specs,
          ))
          cKernelSuccessor(func) = kernel
          func.ref match {
            case Some(RefCGlobalDeclaration(decl, idx)) =>
              cKernelDeclSuccessor((decl, idx)) = kernel
            case None => // ok
          }
        case None =>
          func.specs.collectFirst { case k: CExtractGPUKernelBody[_] =>
            throw WrongExtractBody(k)
          }
          func.specs.collectFirst { case d: CGpuKernelDim[_] =>
            throw KernelDimOnNonKernel(d)
          }
          val params =
            rw.variables.collect { info.params.get.foreach(rw.dispatch) }._1
          val proc = rw.globalDeclarations.declare(rw.labelDecls.scope {
            new Procedure[Post](
              returnType = returnType,
              args = params,
              outArgs = Nil,
              typeArgs = Nil,
              body = Some(rw.dispatch(func.body)),
              contract = rw.dispatch(contract),
              inline = inline,
              pure = pure,
              opaque = opaque,
            )(func.blame)(namedO)
          })
          cFunctionSuccessor(func) = proc
          func.ref match {
            case Some(RefCGlobalDeclaration(decl, idx)) =>
              cFunctionDeclSuccessor((decl, idx)) = proc
            case None => // ok
          }
      }
    }
  }

  /** The bytes of an element of shared memory, or 0 when that is unknown. */
  private def sharedElementBytes(t: Type[Post]): Int =
    t.bits match {
      case TypeSize.Exact(b) => (b / 8).toInt
      case _ => 0
    }

  def kernelDeclaration(
      o: Origin,
      contract: ApplicableContract[Pre],
      info: C.DeclaratorInfo[Pre],
      body: Option[Statement[Pre]],
      kernelSpec: CGpgpuKernelSpecifier[Pre],
      blame: Blame[CallableFailure],
      extractBody: Boolean,
      specs: Seq[CDeclarationSpecifier[Pre]],
  ): GpuKernel[Post] = {
    val kernelDim =
      specs.collectFirst { case d: CGpuKernelDim[Pre] => d } match {
        case None => throw MissingKernelDim(kernelSpec)
        case Some(d) if d.dim < 1 || d.dim > 3 => throw WrongKernelDim(d)
        case Some(d) => d.dim.toInt
      }
    dynamicSharedMemNames.clear()
    staticSharedMemNames.clear()
    globalMemNames.clear()
    kernelSpecifier = Some(kernelSpec)
    try {
      val params =
        rw.variables.collect { info.params.get.foreach(rw.dispatch) }._1
      val implFiltered = body.map(filterSharedDecl)
      val sharedMemory: Seq[GpuSharedMemory[Post]] =
        dynamicSharedMemNames.toSeq.map { d =>
          val v = cNameSuccessor(d)
          GpuDynamicSharedMemory[Post](
            v,
            v.t.asPointer.map(p => sharedElementBytes(p.element)).getOrElse(0),
          )(v.o)
        } ++ staticSharedMemNames.toSeq.map {
          case (d, (innerType, sizes, sizeBlame)) =>
            val v = cNameSuccessor(d)
            GpuStaticSharedMemory[Post](
              v,
              NewPointerArray[Post](innerType, sizes, None)(sizeBlame)(v.o),
              sharedElementBytes(innerType),
            )(v.o)
        }
      rw.labelDecls.scope {
        new GpuKernel[Post](
          params = params,
          sharedMemory = sharedMemory,
          body = implFiltered.map(rw.dispatch),
          kernelDim = kernelDim,
          contract = contract.rewrite(requires = {
            // \old in the precondition of a kernel refers to the state at
            // kernel launch, which is the current state.
            inRequiresOfKernel = true
            try { rw.dispatch(contract.requires) }
            finally { inRequiresOfKernel = false }
          }),
          extractBody = extractBody,
        )(KernelBlame(kernelSpec, blame))(o)
      }
    } finally { kernelSpecifier = None }
  }

  class TypeProperties(
      specs: Seq[CDeclarationSpecifier[Pre]],
      decl: Declaration[Pre],
  ) {
    var arrayOrPointer = false
    var global = false
    var shared = false
    var extern = false
    var innerType: Option[Type[Pre]] = None
    var arraySizes: Seq[Option[(Expr[Pre], Blame[ArraySizeError])]] = Seq()
    var mainType: Option[Type[Pre]] = None
    var pure = false
    var inline = false
    var static = false

    specs.foreach {
      case GPULocal() => shared = true
      case GPUGlobal() => global = true
      case CSpecificationType(t) if t.asPointer.isDefined =>
        val (inner, sizes) = getInnerPointerInfo(t)
        arrayOrPointer = true
        innerType = Some(inner)
        mainType = Some(t)
        arraySizes = sizes
      case CSpecificationType(t) => mainType = Some(t)
      case CExtern() => extern = true
      case CPure() => pure = true
      case CInline() => inline = true
      case CStatic() => static = true
      // We want to make sure we process everything
      case _ => ???
    }

    def isShared: Boolean = shared && !global
    def isGlobal: Boolean = !shared && global
    def validNonGpu: Boolean = !global && !shared && mainType.isDefined
    def validReturn: Boolean = validNonGpu && !static
    def validCParam: Boolean = !pure && !inline && validNonGpu && !static
    def validCLocal = validCParam
  }

  def addDynamicShared(
      cRef: CNameTarget[Pre],
      innerType: Type[Pre],
      sizes: Seq[Option[(Expr[Pre], Blame[ArraySizeError])]],
      o: Origin,
      declStatement: Declaration[Pre],
  ): Unit = {
    dynamicSharedMemNames.add(cRef)
    if (sizes.length > 1)
      throw WrongGPULocalType(declStatement)
    val v =
      new Variable[Post](TNonNullPointer[Post](rw.dispatch(innerType), None))(o)
    cNameSuccessor(cRef) = v
  }

  def addStaticShared(
      cRef: CNameTarget[Pre],
      innerType: Type[Pre],
      sizes: Seq[Option[(Expr[Pre], Blame[ArraySizeError])]],
      o: Origin,
      declStatement: Declaration[Pre],
  ): Unit = {
    val realSizes = sizes.map {
      case Some((s @ CIntegerValue(size, _), blame)) => rw.dispatch(s)
      case _ => throw WrongGPULocalType(declStatement)
    }
    val blame = sizes.head.get._2
    val innerT: Type[Post] = rw.dispatch(innerType)
    val newT: Type[Post] = TNonNullPointerArray(
      innerT,
      realSizes.map(Some(_)),
      None,
    )
    val v = new Variable[Post](newT)(o)
    staticSharedMemNames(cRef) = (innerT, realSizes, blame)
    cNameSuccessor(cRef) = v
  }

  def isShared(s: Statement[Pre]): Boolean = {
    val decl =
      s match {
        case CDeclarationStatement(decl) => decl
        case Block(Seq(s_inner)) => return isShared(s_inner)
        case _ => return false
      }

    if (decl.decl.inits.size != 1)
      throw MultipleSharedMemoryDeclaration(decl)

    val prop = new TypeProperties(decl.decl.specs, decl)
    if (!prop.shared)
      return false
    val init: CInit[Pre] = decl.decl.inits.head
    val varO = decl.o.sourceName(C.getDeclaratorInfo(init.decl).name)
    val cRef = RefCLocalDeclaration(decl, 0)

    kernelSpecifier match {
      case Some(CUDAKernel()) =>
        if (
          !prop.global && prop.arrayOrPointer && prop.innerType.isDefined &&
          prop.extern
        ) {
          addDynamicShared(
            cRef,
            prop.innerType.get,
            prop.arraySizes,
            varO,
            decl,
          )
          return true
        }
        if (
          !prop.global && prop.arrayOrPointer && prop.innerType.isDefined &&
          !prop.extern
        ) {
          addStaticShared(cRef, prop.innerType.get, prop.arraySizes, varO, decl)
          return true
        }
      case Some(OpenCLKernel()) =>
        if (
          !prop.global && prop.arrayOrPointer && prop.innerType.isDefined &&
          !prop.extern
        ) {
          addStaticShared(cRef, prop.innerType.get, prop.arraySizes, varO, decl)
          return true
        }
      case None =>
        throw Unreachable(
          f"This should have been called from inside a GPU kernel scope."
        )
    }

    // We are shared, but couldn't add it
    throw WrongGPULocalType(decl)
  }

  /** The element types of the dynamic (`extern __shared__`) shared memory
    * declarations of a CUDA kernel body, in declaration order.
    */
  def dynamicSharedTypes(body: Statement[Pre]): Seq[Type[Pre]] = {
    def decl(s: Statement[Pre]): Option[CLocalDeclaration[Pre]] =
      s match {
        case CDeclarationStatement(decl) => Some(decl)
        case Block(Seq(inner)) => decl(inner)
        case _ => None
      }
    val stats =
      body match {
        case Scope(_, Block(stats)) => stats
        case _ => Nil
      }
    stats.flatMap(decl).flatMap { decl =>
      val prop = new TypeProperties(decl.decl.specs, decl)
      if (prop.shared && prop.extern && prop.arrayOrPointer)
        prop.innerType
      else
        None
    }
  }

  def filterSharedDecl(s: Statement[Pre]): Statement[Pre] = {
    s match {
      case Scope(locals, block @ Block(stats)) =>
        Scope(locals, Block(stats.filterNot(isShared))(block.o))(s.o)
      case _ => s
    }
  }

  def getFirstTypes(aggregate: Type[Pre]): Seq[Type[Pre]] =
    aggregate match {
      case struct: CTStruct[Pre] =>
        val decls =
          struct.ref.decl.decl match {
            case CDeclaration(
                  _,
                  Seq(CStructDeclaration(Some(_), decls)),
                  Seq(),
                ) =>
              decls
            case _ => throw WrongStructType(struct.ref.decl)
          }
        decls.headOption.map { fieldDecl =>
          val CStructMemberDeclarator(
            specs: Seq[CDeclarationSpecifier[Pre]],
            Seq(_),
          ) = fieldDecl
          val t =
            specs.collectFirst { case t: CSpecificationType[Pre] =>
              t.t match {
                case TUnique(inner, _) => inner
                case inner => inner
              }
            }.get
          t +: getFirstTypes(t)
        }.getOrElse(Nil)
      case TArray(element) => element +: getFirstTypes(element)
      case sType: LLVMTStruct[Pre] =>
        sType.ref.decl.elements.headOption.map { field =>
          field.t +: getFirstTypes(field.t)
        }.getOrElse(Nil)
      case LLVMTArray(_, elementType) =>
        elementType +: getFirstTypes(elementType)
      case _ => Nil
    }

  def rewriteStruct(decl: CGlobalDeclaration[Pre]): Unit = {
    val (decls, sdecl) =
      decl.decl match {
        case CDeclaration(
              _,
              Seq(sdecl @ CStructDeclaration(Some(_), decls)),
              Seq(),
            ) =>
          (decls, sdecl)
        case _ => throw WrongStructType(decl)
      }

    val sizes = decls.map { fieldDecl =>
      val CStructMemberDeclarator(
        specs: Seq[CDeclarationSpecifier[Pre]],
        Seq(_),
      ) = fieldDecl
      fieldDecl.drop()
      val t =
        specs.collectFirst { case t: CSpecificationType[Pre] =>
          t.t match {
            case TUnique(inner, _) => inner
            case inner => inner
          }
        }.get
      sizeOf(t, fieldDecl.o)
    }
    val newStruct =
      new ByValueClass[Post](
        Seq(),
        rw.classDeclarations.collect {
          decls.foreach { fieldDecl =>
            val CStructMemberDeclarator(
              specs: Seq[CDeclarationSpecifier[Pre]],
              Seq(x),
            ) = fieldDecl
            fieldDecl.drop()
            val (t, unique) =
              specs.collectFirst { case t: CSpecificationType[Pre] =>
                t.t match {
                  case TUnique(inner, unique) =>
                    (rw.dispatch(inner), Some(unique))
                  case inner => (rw.dispatch(inner), None)
                }
              }.get
            cStructFieldsSuccessor((decl, fieldDecl)) =
              new InstanceField(
                t = t,
                flags =
                  unique.map(Unique[Post](_)(CStructFieldOrigin(x))).toSeq ++
                    // Copying the array is not supported yet
                    Option.when(specs.exists {
                      case CSpecificationType(
                            _: CTArray[Pre] | TUnique(_: CTArray[Pre], _)
                          ) =>
                        true
                      case _ => false
                    })(InlineArray[Post](None)(CStructFieldOrigin(x))),
              )(CStructFieldOrigin(x))
            rw.classDeclarations
              .declare(cStructFieldsSuccessor((decl, fieldDecl)))
          }
        }._1,
        false,
        sizeOf(CTStruct(decl.ref), decl.o),
        sizes,
      )(CStructOrigin(sdecl))

    rw.globalDeclarations.declare(newStruct)
    cStructSuccessor(decl) = newStruct
  }

  // TODO: This seems to make a heap variable for every typedef which should not be needed
  def rewriteGlobalDecl(decl: CGlobalDeclaration[Pre]): Unit = {
    val isStruct =
      decl.decl.specs.collectFirst { case t: CStructDeclaration[Pre] => () }
        .isDefined
    if (isStruct) { rewriteStruct(decl); return }
    val pure = decl.decl.specs.collectFirst { case CPure() => () }.isDefined
    val inline = decl.decl.specs.collectFirst { case CInline() => () }.isDefined
    val opaque = decl.decl.specs.collectFirst { case COpaque() => () }.isDefined

    val t =
      decl.decl.specs.collectFirst { case t: CSpecificationType[Pre] =>
        rw.dispatch(t.t)
      }.get
    for ((init, idx) <- decl.decl.inits.zipWithIndex if init.ref.isEmpty) {
      // If the reference is empty , skip the declaration: the definition is used instead.
      val info = C.getDeclaratorInfo(init.decl)
      info.params match {
        case Some(params) =>
          decl.decl.specs.collectFirst { case k: CGpgpuKernelSpecifier[Pre] =>
            k
          } match {
            case Some(k) =>
              cKernelDeclSuccessor((decl, idx)) = rw.globalDeclarations
                .declare(kernelDeclaration(
                  init.o.sourceName(info.name),
                  decl.decl.contract,
                  info,
                  None,
                  k,
                  AbstractApplicable,
                  extractBody = false,
                  specs = decl.decl.specs,
                ))
            case None =>
              cFunctionDeclSuccessor((decl, idx)) = rw.globalDeclarations
                .declare(
                  new Procedure[Post](
                    returnType = t,
                    args =
                      rw.variables.collect { params.foreach(rw.dispatch) }._1,
                    outArgs = Nil,
                    typeArgs = Nil,
                    body = None,
                    contract = rw.dispatch(decl.decl.contract),
                    pure = pure,
                    inline = inline,
                    opaque = opaque,
                  )(AbstractApplicable)(init.o.sourceName(info.name))
                )
          }
        case None =>
          val newT =
            if (isConst(t)) { t }
            else { TNonNullPointer(t, getUnique(t)) }
          cGlobalNameSuccessor(RefCGlobalDeclaration(decl, idx)) = rw
            .globalDeclarations.declare(
              new HeapVariable(
                newT,
                if (isConst(t)) { init.init.map(rw.dispatch) }
                else
                  None,
              )(init.o.sourceName(info.name))
            )
      }
    }
  }

  private def assignConstArray(
      array: Variable[Post],
      exprs: Seq[Expr[Pre]],
      origin: Origin,
  ): Seq[Statement[Post]] = {
    implicit val o: Origin = origin
    exprs.zipWithIndex.map { case (value, index) =>
      // Since we model const arrays with sequences internally, we cannot assign to them, so we assume their values
      Assume[Post](
        AmbiguousSubscript(array.get, c_const(index))(PanicBlame(
          "The explicit initialization of an array in C should never exceed the bounds of the array"
        )) === rw.dispatch(value)
      )
    }
  }

  private def assignArray(
      array: Variable[Post],
      exprs: Seq[Expr[Pre]],
      origin: Origin,
  ): Seq[Statement[Post]] = {
    implicit val o: Origin = origin
    exprs.zipWithIndex.map { case (value, index) =>
      Assign[Post](
        AmbiguousSubscript(array.get, c_const(index))(PanicBlame(
          "The explicit initialization of an array in C should never exceed the bounds of the array"
        )),
        rw.dispatch(value),
      )(PanicBlame("Assignment to just-created array should not fail"))
    }
  }

  def rewriteVectorDeclaration(
      decl: CLocalDeclaration[Pre],
      t: CTVector[Pre],
      init: CInit[Pre],
  ): Statement[Post] = {
    // LangTypesToCol makes it so that each declaration only has one init
    val info = C.getDeclaratorInfo(init.decl)
    implicit val o: Origin = init.o
    val v = new Variable[Post](rw.dispatch(t))(init.o.sourceName(info.name))
    cNameSuccessor(RefCLocalDeclaration(decl, 0)) = v
    val size = t.intSize
    init.init.get match {
      case CLiteralArray(exprs) if exprs.size == size =>
        Block(Seq(
          LocalDecl(v),
          assignInitial(
            v.get,
            LiteralVector[Post](
              rw.dispatch(t.innerType),
              exprs.map(rw.dispatch),
            ),
          ),
        ))
      case _ => throw WrongCType(decl)
    }
  }

  private def getDimensions(cta: CTArray[Pre]): Seq[Option[Expr[Post]]] = {
    cta.size.map(rw.dispatch) +:
      (cta.innerType match {
        case inner: CTArray[Pre] => getDimensions(inner)
        case _ => Nil
      })
  }

  @tailrec
  private def getArrayType(cta: CTArray[Pre]): Type[Pre] =
    cta.innerType match {
      case inner: CTArray[Pre] => getArrayType(inner)
      case inner => inner
    }

  @tailrec
  private def isConstArray(cta: CTArray[Pre]): Boolean =
    cta.innerType match {
      case inner: CTArray[Pre] => isConstArray(inner)
      case TConst(_) => true
      case _ => false
    }

  def rewriteArrayDeclaration(
      decl: CLocalDeclaration[Pre],
      cta: CTArray[Pre],
      init: CInit[Pre],
  ): Statement[Post] = {
    // LangTypesToCol makes it so that each declaration only has one init
    val init = decl.decl.inits.head
    val info = C.getDeclaratorInfo(init.decl)
    implicit val o: Origin = init.o

    decl.decl.specs match {
      case Seq(CSpecificationType(cta @ CTArray(sizeOption, oldT))) =>
        val optDimensions = getDimensions(cta)
        val isConst = isConstArray(cta)
        val innerMostType = rw.dispatch(getArrayType(cta))
        // It is gone at the end of its block
        val memory = o.withContent(
          VariableToPointer.MemoryOfBlock(LocalArrayInUse(decl, cta.blame))
        )
        val v =
          new Variable[Post](
            TNonNullPointerArray(innerMostType, optDimensions, None)
          )(o.sourceName(info.name))
        cNameSuccessor(RefCLocalDeclaration(decl, 0)) = v

        (sizeOption, init.init) match {
          case (None, None) => throw WrongCType(decl)
          case (Some(size), None) =>
            if (optDimensions.exists(_.isEmpty)) {
              throw MissingArraySize(decl)
            }
            val dimensions = optDimensions.map(_.get)
            val newArr =
              NewPointerArray[Post](innerMostType, dimensions, None)(cta.blame)(
                memory
              )
            Block(Seq(LocalDecl(v), assignLocal(v.get, newArr)))
          case (None, Some(CLiteralArray(exprs))) =>
            oldT match {
              case CTArray(_, _) => throw UnsupportedArrayInitialiser(decl)
              case _ => {}
            }
            val newArr =
              NewPointerArray[Post](
                innerMostType,
                Seq(c_const[Post](exprs.size)),
                None,
              )(cta.blame)(memory)
            Block(
              Seq(LocalDecl(v), assignLocal(v.get, newArr)) ++
                (if (isConst) { assignConstArray(v, exprs, o) }
                 else { assignArray(v, exprs, o) })
            )
          case (Some(size), Some(CLiteralArray(exprs))) =>
            oldT match {
              case CTArray(_, _) => throw UnsupportedArrayInitialiser(decl)
              case _ => {}
            }
            val realSize = isConstantInt(size).filter(_ >= 0)
              .getOrElse(throw WrongCType(decl))
            if (realSize < exprs.size)
              logger.warn(s"Excess elements in array initializer: '${decl}'")
            val newArr =
              NewPointerArray[Post](
                innerMostType,
                Seq(c_const[Post](realSize)),
                None,
              )(cta.blame)(memory)
            Block(
              Seq(LocalDecl(v), assignLocal(v.get, newArr)) ++
                (if (isConst) {
                   assignConstArray(v, exprs.take(realSize.intValue), o)
                 } else { assignArray(v, exprs.take(realSize.intValue), o) })
            )
          case _ => throw WrongCType(decl)
        }
      case _ => throw WrongCType(decl)
    }
  }

  def rewriteStructDeclaration(
      decl: CLocalDeclaration[Pre],
      structT: Type[Pre],
  ): Statement[Post] = {
    val init = decl.decl.inits.head
    val info = C.getDeclaratorInfo(init.decl)
    val t = structType(getStructType(structT))

    implicit val o: Origin = init.o
    val v =
      new LocalHeapVariable[Post](TNonNullPointer(t, None))(o.sourceName(
        info.name
      ))
    cLocalHeapNameSuccessor(RefCLocalDeclaration(decl, 0)) = v

    if (init.init.isDefined) {
      Block(Seq(
        HeapLocalDecl(v),
        Assign(
          v.get(PanicBlame(
            "Dereferencing freshly declared struct should never fail"
          )),
          rw.dispatch(init.init.get),
        )(AssignLocalOk),
      ))
    } else { HeapLocalDecl(v) }
  }

  def rewriteLocal(decl: CLocalDeclaration[Pre]): Statement[Post] = {
    decl.drop()
    val prop = new TypeProperties(decl.decl.specs, decl)
    if (!prop.validCLocal)
      throw WrongCType(decl)
    // LangTypesToCol makes it so that each declaration only has one init
    val init = decl.decl.inits.head

    val t =
      prop.mainType.get match {
        case t: CTVector[Pre] if init.init.collect({
              case _: CLiteralArray[Pre] => true
            }).isDefined =>
          return rewriteVectorDeclaration(decl, t, init)
        case t: CTArray[Pre] => return rewriteArrayDeclaration(decl, t, init)
        case t: CTStruct[Pre] => return rewriteStructDeclaration(decl, t)
        case t: CTStructUnique[Pre] => return rewriteStructDeclaration(decl, t)
        case t => rw.dispatch(t)
      }

    val info = C.getDeclaratorInfo(init.decl)
    val v = new Variable[Post](t)(init.o.sourceName(info.name))
    cNameSuccessor(RefCLocalDeclaration(decl, 0)) = v
    implicit val o: Origin = init.o
    init.init.map(value =>
      Block(Seq(LocalDecl(v), assignInitial(v.get, rw.dispatch(value))))
    ).getOrElse(LocalDecl(v))
  }

  def rewriteGoto(goto: CGoto[Pre]): Statement[Post] =
    Goto[Post](rw.succ(goto.ref.getOrElse(???)))(goto.o)

  def gpuBarrier(barrier: GpgpuBarrier[Pre]): Statement[Post] = {
    implicit val o: Origin = barrier.o

    var globalFence = false
    var localFence = false

    barrier.specifiers.foreach {
      case GpuLocalMemoryFence() => localFence = true
      case GpuGlobalMemoryFence() => globalFence = true
      case GpuZeroMemoryFence(i) =>
        if (i != 0)
          throw WrongBarrierSpecifier(barrier)
    }
    if (!globalFence || !localFence) {
      val redist = permissionScanner(barrier)
      if (!globalFence)
        redist.intersect(globalMemNames.toSet)
          .foreach(v => throw RedistributingBarrier(v, barrier, global = true))
      if (!localFence)
        redist
          .intersect(dynamicSharedMemNames.toSet ++ staticSharedMemNames.keySet)
          .foreach(v => throw RedistributingBarrier(v, barrier, global = false))
    }

    GpgpuBarrier[Post](
      rw.dispatch(barrier.requires),
      rw.dispatch(barrier.ensures),
      rw.dispatch(barrier.kernelInvariant),
      barrier.specifiers.map(rw.dispatch),
    )(barrier.blame)
  }

  /** A kernel that is called as a plain function receives the block dimensions
    * (x, y, z) and grid dimensions (x, y, z) as its first six arguments,
    * followed by the kernel arguments.
    */
  private def directKernelInvocation(
      kernel: Ref[Post, GpuKernel[Post]],
      inv: CInvocation[Pre],
      args: Seq[Expr[Post]],
  ): Expr[Post] = {
    implicit val o: Origin = inv.o
    if (args.size < 6)
      throw WrongGPUKernelInvocation(inv)
    GpuKernelLaunch[Post](
      kernel,
      gridDims = args.slice(3, 6),
      blockDims = args.take(3),
      args = args.drop(6),
      sharedSizes = Nil,
      givenArgs = inv.givenArgs.map { case (Ref(v), e) =>
        (rw.succ(v), rw.dispatch(e))
      },
      yields = inv.yields.map { case (e, Ref(v)) =>
        (rw.dispatch(e), rw.succ(v))
      },
      stream = None,
      streamSources = Nil,
    )(inv.blame)
  }

  def getInnerPointerInfo(
      t: Type[Pre]
  ): (Type[Pre], Seq[Option[(Expr[Pre], Blame[ArraySizeError])]]) = {
    var sizes: Seq[Option[(Expr[Pre], Blame[ArraySizeError])]] = Seq()
    def rec(t: Type[Pre]): Type[Pre] =
      getBaseType(t) match {
        case TPointer(it, _) =>
          sizes = sizes :+ None
          rec(it)
        case CTPointer(it) =>
          sizes = sizes :+ None
          rec(it)
        case a @ CTArray(Some(size), it) =>
          sizes = sizes :+ Some(size, a.blame)
          rec(it)
        case a @ CTArray(None, it) =>
          sizes = sizes :+ None
          rec(it)
        case _ => t
      }
    val res = rec(t)
    (res, sizes)
  }

  def isVector(t: Type[Pre]): Boolean =
    getBaseType(t) match {
      case _: CTVector[Pre] => true
      case _ => false
    }

  def isArray(t: Type[Pre]): Boolean =
    getBaseType(t) match {
      case _: CTArray[Pre] => true
      case _ => false
    }

  def isStruct(t: Type[Pre]): Boolean = getStruct(t).isDefined

  def getStruct(t: Type[Pre]): Option[CTStruct[Pre]] =
    getBaseType(t) match {
      case t: CTStruct[Pre] => Some(t)
      case _ => None
    }

  def isPointer(t: Type[Pre]): Boolean =
    getBaseType(t) match {
      case TPointer(_, _) => true
      case CTPointer(_) => true
      case _ => false
    }

  def isNumeric(t: Type[Pre]): Boolean =
    getBaseType(t) match {
      case _: NumericType[Pre] => true
      case _ => false
    }

  def searchNames(e: Expr[Pre], original: Node[Pre]): Seq[CNameTarget[Pre]] =
    e match {
      case arr: CLocal[Pre] => Seq(arr.ref.get)
      case PointerAdd(arr: CLocal[Pre], _) => Seq(arr.ref.get)
      case AmbiguousSubscript(inner, _) => searchNames(inner, original)
      case AmbiguousPlus(l, r) if isPointer(l.t) && isNumeric(r.t) =>
        searchNames(l, original)
      case AddrOf(inner) => searchNames(inner, original)
      case InlinePattern(inner, _, _) => searchNames(inner, original)
      case _ => throw UnsupportedBarrierPermission(original)
    }

  def searchNames(
      loc: Location[Pre],
      original: Node[Pre],
  ): Seq[CNameTarget[Pre]] =
    loc match {
      case ArrayLocation(arr: CLocal[Pre], _) => Seq(arr.ref.get)
      case PointerLocation(arr: CLocal[Pre]) => Seq(arr.ref.get)
      case PointerLocation(PointerAdd(arr: CLocal[Pre], _)) => Seq(arr.ref.get)
      case AmbiguousLocation(expr) => searchNames(expr, original)
      case _ => throw UnsupportedBarrierPermission(original)
    }

  def searchPermission(e: Node[Pre]): Seq[CNameTarget[Pre]] = {
    e match {
      case e: Expr[Pre] if e.t != TResource[Pre]() => Seq()
      case Perm(loc, _) => searchNames(loc, e)
      case PointsTo(loc, _, _) => searchNames(loc, e)
      case CurPerm(loc) => searchNames(loc, e)
      case PermPointer(pointer, _, _) => searchNames(pointer, e)
      case PermPointerIndex(pointer, _, _) => searchNames(pointer, e)
      case _ => e.subnodes.flatMap(searchPermission)
    }
  }

  // Instead of normal equallity, we use isIsomorphic, otherwise forall expresssion will not match.
  def getNonContext[G](
      pres: Seq[Expr[G]],
      posts: Seq[Expr[G]],
  ): Set[Expr[G]] = {
    val remainingPosts: mutable.ListBuffer[Expr[G]] = posts
      .to(mutable.ListBuffer)
    def isContext(l: Expr[G]): Boolean = {
      for (r <- remainingPosts) {
        if (Compare.isIsomorphic(l, r, matchFreeVariables = true)) {
          remainingPosts -= r
          return true
        }
      }
      false
    }
    var result: Set[Expr[G]] = Set()

    for (l <- pres) {
      if (!isContext(l))
        result += l
    }
    for (r <- remainingPosts)
      result += r
    result
  }

  def permissionScanner(barrier: GpgpuBarrier[Pre]): Set[CNameTarget[Pre]] = {
    val pres = unfoldStar(barrier.requires)
    val posts = unfoldStar(barrier.ensures)
    val nonContext = getNonContext(pres, posts)
    nonContext.flatMap(searchPermission)
  }

  def result(ref: RefCFunctionDefinition[Pre])(implicit o: Origin): Expr[Post] =
    Result[Post](cFunctionSuccessor.ref(ref.decl))

  def result(
      ref: RefCGlobalDeclaration[Pre]
  )(implicit o: Origin): Expr[Post] = {
    val maybeDefinition = ref.decls.decl.inits(ref.initIdx).ref
    maybeDefinition match {
      case Some(defn) => Result[Post](cFunctionSuccessor.ref(defn.decl))
      case None =>
        Result[Post](cFunctionDeclSuccessor.ref((ref.decls, ref.initIdx)))
    }
  }

  def local(local: CLocal[Pre]): Expr[Post] = {
    implicit val o: Origin = local.o
    local.ref.get match {
      case spec: SpecNameTarget[Pre] => rw.specLocal(spec, local, local.blame)
      case _: SpecInvocationTarget[Pre] => throw NotAValue(local)
      case ref: RefCParam[Pre] =>
        if (cCurrentDefinitionParamSubstitutions.nonEmpty)
          Local(cNameSuccessor.ref(RefCParam(
            cCurrentDefinitionParamSubstitutions.top
              .getOrElse(ref.decl, ref.decl)
          )))
        else
          Local(cNameSuccessor.ref(ref))
      case RefCFunctionDefinition(func) =>
        functionInvocation(
          TrueSatisfiable,
          functionPointers.getOrElseUpdate(
            func, {
              rw.globalDeclarations.declare(
                function[Post](
                  AbstractApplicable,
                  TrueSatisfiable,
                  TPointer(TVoid(), None),
                )(func.o)
              )
            },
          ).ref,
        )
      case ref: RefCStruct[Pre] => throw NotAValue(local)
      case ref @ RefCGlobalDeclaration(decl, initIdx) =>
        C.getDeclaratorInfo(decl.decl.inits(initIdx).decl).params match {
          case None =>
            val t =
              decl.decl.specs.collectFirst { case t: CSpecificationType[Pre] =>
                t.t
              }.get
            val derefHeap =
              DerefHeapVariable[Post](cGlobalNameSuccessor.ref(ref))(
                local.blame
              )
            if (isConst(t)) { derefHeap }
            else { DerefPointer(derefHeap)(local.blame) }
          case Some(_) =>
            // Is this ever possible? I.e. would it not be a RefCFunctionDefinition?
            throw NotAValue(local)
        }
      case ref: RefCLocalDeclaration[Pre]
          if cLocalHeapNameSuccessor.contains(ref) =>
        DerefPointer(HeapLocal[Post](cLocalHeapNameSuccessor.ref(ref)))(
          local.blame
        )
      case ref: RefCLocalDeclaration[Pre] => Local(cNameSuccessor.ref(ref))
      case _: RefCudaVec[Pre] => throw NotAValue(local)
    }
  }

  def deref(deref: CFieldAccess[Pre]): Expr[Post] = {
    implicit val o: Origin = deref.o

    def getCuda(dim: RefCudaVecDim[Pre]): Expr[Post] = {
      val d =
        dim match {
          case RefCudaVecX(_) => 0
          case RefCudaVecY(_) => 1
          case RefCudaVecZ(_) => 2
        }
      dim.vec match {
        case RefCudaThreadIdx() => GpuThreadIdx[Post](d, sizeType)
        case RefCudaBlockIdx() => GpuBlockIdx[Post](d, sizeType)
        case RefCudaBlockDim() => GpuBlockDim[Post](d, sizeType)
        case RefCudaGridDim() => GpuGridDim[Post](d, sizeType)
      }
    }

    def getVector(i: BigInt): Expr[Post] =
      AmbiguousSubscript(rw.dispatch(deref.obj), const(i))(PanicBlame(
        "Should be okay"
      ))

    deref.ref.get match {
      case spec: SpecDerefTarget[Pre] =>
        rw.specDeref(deref.obj, spec, deref, deref.blame)
      case target: SpecInvocationTarget[Pre] => ???
      case dim: RefCudaVecDim[Pre] => getCuda(dim)
      case mem: RefOpenCLVectorMembers[Pre] =>
        if (mem.idx.size == 1)
          getVector(mem.idx.head)
        else {
          val elementType =
            deref.obj.t match {
              case v: TOpenCLVector[Pre] => v.innerType
              case _ => ???
            }
          LiteralVector[Post](rw.dispatch(elementType), mem.idx.map(getVector))
        }
      case struct: RefCStruct[Pre] => ???
      case struct: RefCStructField[Pre] =>
        val struct_ref =
          getBaseType(deref.obj.t) match {
            case CTStruct(struct_ref) => struct_ref
            case _: TNotAValue[Pre] => throw TypeUsedAsValue(deref.obj)
            case _ => ???
          }
        Deref[Post](
          rw.dispatch(deref.obj),
          cStructFieldsSuccessor.ref((struct_ref.decl, struct.decls)),
        )(deref.blame)
    }
  }

  def deref(deref: CStructDeref[Pre]): Expr[Post] = {
    implicit val o: Origin = deref.o

    deref.ref.get match {
      case RefModelField(decl) =>
        ModelDeref[Post](rw.currentThis.top, rw.succ(decl))(deref.blame)
      case BuiltinField(f) => rw.dispatch(f(deref.struct))
      case target: SpecInvocationTarget[Pre] => ???
      case struct: RefCStruct[Pre] => ???
      case struct: RefCStructField[Pre] =>
        val b: Blame[PointerDerefError] = deref.blame
        val structRef =
          getBaseType(deref.struct.t) match {
            case CTPointer(struct) =>
              getBaseStructTypeWithUnique(struct).map({ case (t, _) => t.ref })
                .getOrElse(throw WrongStructType(deref.struct.t))
            case CTArray(_, struct) =>
              getBaseStructTypeWithUnique(struct).map({ case (t, _) => t.ref })
                .getOrElse(throw WrongStructType(deref.struct.t))
            case t => throw WrongStructType(t)
          }
        Deref[Post](
          DerefPointer(rw.dispatch(deref.struct))(b),
          cStructFieldsSuccessor.ref((structRef.decl, struct.decls)),
        )(deref.blame)(deref.o)
    }
  }

  private def createUpdateVectorFunction(size: Int): Function[Post] = {
    implicit val o: Origin = Origin(Seq(LabelContext("vector update method")))
    /* for instance for size 4:
    requires i >= 0 && i < 4;
    pure vector<T,4> updateVector(vector<T,4> x, int i, T v) =
        (i == 0) ? vector<T>{v, x[1], x[2], x[3]} :
        (i == 1) ? vector<T>{x[0], v, x[2], x[3]} :
        (i == 2) ? vector<T>{x[0], x[1], v, x[3]} :
        vector<T>{x[0], x[1], x[2], v};
     */
    if (size <= 0)
      ???

    rw.globalDeclarations.declare({
      val elementTypeVar =
        new Variable[Post](TType(TAnyValue()))(o.where(name = "T"))
      val elementType = TVar[Post](elementTypeVar.ref)
      val vectorT = TVector(size, elementType)

      val x = new Variable[Post](vectorT)(o.where(name = "x"))
      val i = new Variable[Post](TCInt())(o.where(name = "i"))
      val v = new Variable[Post](elementType)(o.where(name = "v"))
      val req = Seq(c_const[Post](0) <= i.get, i.get < c_const[Post](size))

      val vals: Seq[Expr[Post]] = Seq.range(0, size).map(j =>
        AmbiguousSubscript(x.get, c_const[Post](j))(PanicBlame("Checked"))
      )
      def f: Int => Expr[Post] =
        j => LiteralVector(elementType, vals.updated(j, v.get))
      val body =
        Seq.range(0, size - 1)
          .foldRight(f(size - 1))((j: Int, res: Expr[Post]) =>
            Select(i.get === c_const[Post](j), f(j), res)
          )

      function(
        blame = AbstractApplicable,
        contractBlame = PanicBlame("Can be satisfiable"),
        returnType = vectorT,
        args = Seq(x, i, v),
        typeArgs = Seq(elementTypeVar),
        body = Some(body),
        requires = SplitAccountedPredicate(
          UnitAccountedPredicate(req(0)),
          UnitAccountedPredicate(req(1)),
        ),
      )
    })
  }

  val updateVectorFunction: mutable.Map[Int, Function[Post]] = mutable.Map()

  def assignSubscriptVector(assign: PreAssignExpression[Pre]): Expr[Post] = {

    val sub @ AmbiguousSubscript(v, i) = assign.target
    val t =
      v.t match {
        case t: CTVector[Pre] => t
        case _ => ???
      }

    val size = t.intSize.toInt
    val index = rw.dispatch(i)
    val innerType = t.innerType

    val newV = rw.dispatch(v)
    val f = updateVectorFunction
      .getOrElseUpdate(size, createUpdateVectorFunction(size))
    val update =
      functionInvocation[Post](
        VectorBoundFailed(sub),
        f.ref,
        Seq(newV, index, rw.dispatch(assign.value)),
        Seq(rw.dispatch(innerType)),
      )(assign.o)

    PreAssignExpression(newV, update)(assign.blame)(assign.o)
  }

  // If we have vector<int, 4> v; v.xwy = vector<int>{0, 1, 2}
  // We want to get v = vector<int>{0, 2, v[2], 1};
  def assignOpenCLVector(assign: PreAssignExpression[Pre]): Expr[Post] = {
    val CFieldAccess(obj, idxs) = assign.target
    val t =
      obj.t match {
        case t: TOpenCLVector[Pre] => t
        case _ => ???
      }

    val intIdxs = C.openCLVectorAccessString(idxs, t.size)
      .getOrElse(throw WrongOpenCLLiteralVector(assign))

    val lhs_vec = rw.dispatch(obj)
    val rhs = rw.dispatch(assign.value)
    val innerType = rw.dispatch(t.innerType)

    if (intIdxs.length == 1) {
      // Only one index needs to change
      val vals: Seq[Expr[Post]] =
        Seq.tabulate(t.size.toInt)((i: Int) => {
          val c = intIdxs.count(j => j == i)
          if (c == 0)
            AmbiguousSubscript(lhs_vec, c_const[Post](i)(assign.target.o))(
              PanicBlame("Type checked")
            )(assign.o)
          else
            rhs
        })

      return PreAssignExpression(
        lhs_vec,
        LiteralVector(innerType, vals)(assign.o),
      )(assign.blame)(assign.o)
    }

    // Store the rhs in a variable, it might be a method call that alters the state
    val vectorT = TVector[Post](intIdxs.length, innerType)
    val rhs_val = new Variable[Post](vectorT)(assign.value.o)
    val before: Statement[Post] =
      Block[Post](Seq(
        LocalDecl(rhs_val)(rhs.o),
        assignInitial(rhs_val.get(rhs.o), rhs)(rhs.o),
      ))(assign.o)

    // Assign the correct values
    val vals: Seq[Expr[Post]] =
      Seq.tabulate(t.size.toInt)((i: Int) => {
        val c = intIdxs.count(j => j == i)
        if (c > 1)
          throw WrongOpenCLLiteralVector(assign)
        else if (c == 0)
          AmbiguousSubscript(lhs_vec, c_const[Post](i)(assign.target.o))(
            PanicBlame("Type checked")
          )(assign.o)
        else {
          val j = intIdxs.indexOf(i)
          AmbiguousSubscript(
            rhs_val.get(rhs.o),
            c_const[Post](j)(assign.target.o),
          )(PanicBlame("Type checked"))(assign.o)
        }
      })

    With(
      before,
      PreAssignExpression(lhs_vec, LiteralVector(innerType, vals)(assign.o))(
        assign.blame
      )(assign.o),
    )(assign.o)
  }

  private def isCPointer(t: Type[_]) =
    getBaseType(t) match {
      case CTPointer(_) => true
      case _ => false
    }

  private def indexVectors(
      e: Expr[Post],
      askedType: Type[Post],
      cast: CCast[Pre],
  ): Seq[Expr[Post]] =
    e.t match {
      case t if t == askedType => Seq(e)
      case t: TVector[Post] =>
        Seq.tabulate(t.size.toInt)(i => i)
          .flatMap(i =>
            indexVectors(
              AmbiguousSubscript(e, c_const(i)(e.o))(PanicBlame(
                "Type Checked"
              ))(e.o),
              askedType,
              cast,
            )
          )
      case _ => throw WrongOpenCLLiteralVector(cast)
    }

  private def unwrapVectorArg(
      e: Expr[Post],
      askedType: Type[Post],
      cast: CCast[Pre],
  ): (Seq[Statement[Post]], Seq[Expr[Post]]) =
    e.t match {
      case t if t == askedType => (Nil, Seq(e))
      case _: TVector[Post] =>
        implicit val o: Origin = e.o
        val (befores, varE) =
          e match {
            case v: Local[Post] => (Nil, v)
            case _ =>
              val v = new Variable[Post](e.t)
              val befores: Seq[Statement[Post]] = Seq(
                LocalDecl(v),
                assignInitial(v.get, e),
              )
              (befores, v.get)
          }
        (befores, indexVectors(varE, askedType, cast))
      case _ => throw WrongOpenCLLiteralVector(cast)
    }

  private def unwrapWith(e: Expr[Pre]): Seq[Expr[Pre]] =
    e match {
      // This will break if someone uses With inside a vector literal
      case With(Eval(before), after) => unwrapWith(before) :+ after
      case e => Seq(e)
    }

  private def createOpenCLLiteralVector(cast: CCast[Pre]): Expr[Post] = {
    implicit val o: Origin = cast.o
    cast match {
      case CCast(expr, TOpenCLVector(size, innerType)) =>
        val (befores: Seq[Statement[Post]], newArgs: Seq[Expr[Post]]) =
          unwrapWith(expr).map(a =>
            unwrapVectorArg(rw.dispatch(a), rw.dispatch(innerType), cast)
          ).foldLeft[(Seq[Statement[Post]], Seq[Expr[Post]])](Nil, Nil)(
            (base, extra) => (base._1 ++ extra._1, base._2 ++ extra._2)
          )
        if (newArgs.length != size)
          throw WrongOpenCLLiteralVector(cast)
        val result = LiteralVector[Post](rw.dispatch(innerType), newArgs)
        if (befores.nonEmpty)
          With(Block(befores), result)
        else { result }
      case other => ???
    }
  }

  def invocation(inv: CInvocation[Pre]): Expr[Post] = {
    val CInvocation(applicable, args, givenMap, yields, reveal) = inv

    val newArgs = args.map(a => rw.dispatch(a))

    implicit val o: Origin = inv.o
    inv.ref.get match {
      case spec: SpecInvocationTarget[Pre] =>
        rw.specInvocation(
          None,
          spec,
          Nil,
          args,
          givenMap,
          yields,
          reveal,
          inv,
          inv.blame,
        )
      case ref: RefCFunctionDefinition[Pre]
          if ref.decl.specs.exists(_.isInstanceOf[CGpgpuKernelSpecifier[_]]) =>
        directKernelInvocation(cKernelSuccessor.ref(ref.decl), inv, newArgs)
      case ref: RefCFunctionDefinition[Pre] =>
        ProcedureInvocation[Post](
          cFunctionSuccessor.ref(ref.decl),
          newArgs,
          Nil,
          Nil,
          givenMap.map { case (Ref(v), e) => (rw.succ(v), rw.dispatch(e)) },
          yields.map { case (e, Ref(v)) => (rw.dispatch(e), rw.succ(v)) },
          reveal = reveal,
        )(inv.blame)
      case e: RefCGlobalDeclaration[Pre] => globalInvocation(e, inv, newArgs)
    }
  }

  /** Rewrites a CudaKernelInvocation to a language-neutral kernel launch.
    * @param kernel
    *   \- the invocation we want to rewrite
    */
  def cudaKernelInvocation(
      kernel: GpgpuCudaKernelInvocation[Pre]
  ): Expr[Post] = {
    val GpgpuCudaKernelInvocation(
      ker,
      blocks,
      threads,
      sharedMemBytes,
      args,
      givenMap,
      yields,
    ) = kernel
    implicit val o: Origin = kernel.o
    val one = c_const[Post](1)

    // The dynamic shared memory size is given in bytes, and defaults to 0.
    def sharedSizes(dynamicTypes: Seq[Type[Pre]]): Seq[Expr[Post]] =
      dynamicTypes match {
        case Nil => Nil
        case Seq(elementType) =>
          sharedMemBytes match {
            case None => Seq(c_const[Post](0))
            case Some(bytes) =>
              Seq(
                TruncDiv[Post](
                  rw.dispatch(bytes),
                  sizeOf(elementType, kernel.o),
                )(SharedMemSizeBlame(kernel, elementType))
              )
          }
        case _ => throw MultipleDynamicSharedMemory(kernel)
      }

    def launch(
        ref: Ref[Post, GpuKernel[Post]],
        dynamicTypes: Seq[Type[Pre]],
    ): Expr[Post] =
      GpuKernelLaunch[Post](
        ref,
        gridDims = Seq(rw.dispatch(blocks), one, one),
        blockDims = Seq(rw.dispatch(threads), one, one),
        args = args.map(rw.dispatch),
        sharedSizes = sharedSizes(dynamicTypes),
        givenArgs = givenMap.map { case (Ref(v), e) =>
          (rw.succ(v), rw.dispatch(e))
        },
        yields = yields.map { case (e, Ref(v)) =>
          (rw.dispatch(e), rw.succ(v))
        },
        stream = None,
        streamSources = Nil,
      )(kernel.blame)
    kernel.ref.get match {
      case target: SpecInvocationTarget[_] => ???
      case ref: RefCFunctionDefinition[Pre] =>
        launch(
          cKernelSuccessor.ref(ref.decl),
          dynamicSharedTypes(ref.decl.body),
        )
      case RefCGlobalDeclaration(decls, initIdx) =>
        val dynamicTypes =
          decls.decl.inits(initIdx).ref match {
            case Some(defn) => dynamicSharedTypes(defn.decl.body)
            case None => Nil
          }
        launch(cKernelDeclSuccessor.ref((decls, initIdx)), dynamicTypes)
    }
  }

  def globalInvocation(
      e: RefCGlobalDeclaration[Pre],
      inv: CInvocation[Pre],
      rewrittenArgs: Seq[Expr[Post]],
  ): Expr[Post] = {
    val CInvocation(_, args, givenMap, yields, reveal) = inv
    val RefCGlobalDeclaration(decls, initIdx) = e
    implicit val o: Origin = inv.o

    (e.name, args, givenMap, yields) match {
      case (_, _, g, y) if g.nonEmpty || y.nonEmpty =>
      case ("__vercors_free", Seq(xs), _, _) if isPointer(xs.t) =>
        return FreePointer[Post](rw.dispatch(xs))(inv.blame)(inv.o)
      case _ => ()
    }

    val arg =
      if (args.size == 1) {
        args.head match {
          case CIntegerValue(i, _) => Some(i.toInt)
          case _ => None
        }
      } else
        None

    if (decls.decl.specs.exists(_.isInstanceOf[CGpgpuKernelSpecifier[_]])) {
      return directKernelInvocation(
        cKernelDeclSuccessor.ref((decls, initIdx)),
        inv,
        rewrittenArgs,
      )
    }

    (e.name, arg) match {
      case ("get_local_id", Some(i)) => GpuThreadIdx[Post](i, sizeType)
      case ("get_group_id", Some(i)) => GpuBlockIdx[Post](i, sizeType)
      case ("get_local_size", Some(i)) => GpuBlockDim[Post](i, sizeType)
      case ("get_global_size", Some(i)) =>
        GpuGridDim[Post](i, sizeType) * GpuBlockDim[Post](i, sizeType)
      case ("get_num_groups", Some(i)) => GpuGridDim[Post](i, sizeType)
      case ("get_global_id", Some(i)) =>
        GpuBlockDim[Post](i, sizeType) * GpuBlockIdx[Post](i, sizeType) +
          GpuThreadIdx[Post](i, sizeType)
      case ("get_work_dim", None) if args.isEmpty => GpuWorkDim[Post](sizeType)
      case _ =>
        ProcedureInvocation[Post](
          cFunctionDeclSuccessor.ref((decls, initIdx)),
          rewrittenArgs,
          Nil,
          Nil,
          givenMap.map { case (Ref(v), e) => (rw.succ(v), rw.dispatch(e)) },
          yields.map { case (e, Ref(v)) => (rw.dispatch(e), rw.succ(v)) },
          reveal = reveal,
        )(inv.blame)
    }
  }

  def pointerType(t: CPointerType[Pre]): Type[Post] =
    t match {
      case CTPointer(innerType) => TPointer(rw.dispatch(innerType), None)
      case cta @ CTArray(_, _) => arrayType(cta)
    }

  def vectorType(t: CType[Pre]): Type[Post] = {
    val (intSize, innerType) =
      t match {
        case t: CTVector[Pre] => (t.intSize, t.innerType)
        case t: TOpenCLVector[Pre] => (t.size, t.innerType)
        case _ => throw WrongVectorType(t)
      }
    rw.dispatch(innerType) match {
      case innerType @ (TCInt() | TCFloat(_, _)) =>
        TVector(intSize, innerType)(t.o)
      case _ => throw WrongVectorType(t)
    }
  }

  def arrayType(t: CTArray[Pre]): Type[Post] = {
    // The size of an array for an parameter is ignored
    if (parameterContext.isEmpty) {
      TNonNullPointerArray(rw.dispatch(getArrayType(t)), getDimensions(t), None)
    } else {
      TPointerArray(rw.dispatch(getArrayType(t)), getDimensions(t), None)
    }
  }

  def structType(t: CType[Pre]): TClass[Post] =
    t match {
      case ts @ CTStruct(ref) =>
        val targetClass =
          new LazyRef[Post, Class[Post]](cStructSuccessor(ref.decl))
        TByValueClass[Post](targetClass, Seq())(t.o)
      case t @ CTStructUnique(_, _, _) =>
        val (CTStruct(ref), map) = getBaseStructTypeWithUnique(t).get
        val targetClass =
          new LazyRef[Post, Class[Post]](cStructSuccessor(ref.decl))
        val uniqueMap = map.toSeq.map { case (fieldRef, unique) =>
          (
            new LazyRef[Post, InstanceField[Post]](cStructFieldsSuccessor(
              (ref.decl, fieldRef.decl)
            )),
            unique,
          )
        }
        TClassUnique[Post](
          TByValueClass[Post](targetClass, Seq())(t.o),
          uniqueMap,
        )(t.o)
      case _ => ???
    }
}
