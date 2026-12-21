package vct.test.integration.examples

import vct.test.integration.helper.VercorsSpec

class LLVMSpec extends VercorsSpec {
  vercors should verify using silicon flag "--no-dead-code-check" example "concepts/llvm/cantor.c"
  vercors should verify using silicon flag "--no-dead-code-check" example "concepts/llvm/cantor.ll"
  vercors should verify using silicon flag "--no-dead-code-check" example "concepts/llvm/date.c"
  vercors should fail withCode "preFailed:false" using silicon flag "--no-dead-code-check" example "concepts/llvm/date.ll"
  vercors should verify using silicon flag "--no-dead-code-check" example "concepts/llvm/fib.c"
  vercors should verify using silicon flag "--no-dead-code-check" example "concepts/llvm/fib.ll"
  vercors should verify using silicon flag "--no-dead-code-check" example "concepts/llvm/cubed.c"
  vercors should verify using silicon flag "--no-dead-code-check" example "concepts/llvm/pointer_relations.ll"
  vercors should verify using silicon flag "--no-dead-code-check" example "concepts/llvm/pointer_casts.ll"
  vercors should verify using silicon flags("--no-dead-code-check", "--backend-option=--exhaleModeQP=0") example "concepts/llvm/structs.ll"
  vercors should verify using silicon flags("--no-dead-code-check", "--contract-import-file", "examples/concepts/llvm/cubed-contracts.pvl") example "concepts/llvm/cubed.ll"
  vercors should verify using silicon flags("--no-dead-code-check", "--contract-import-file", "examples/concepts/llvm/void-contracts.pvl") example "concepts/llvm/void.ll"
  vercors should fail withCode "unreachable" using silicon flag "--no-dead-code-check" in "reaching an 'unreachable' statement" llvm
  """
  define void @foo() {
    unreachable
  }
  """
  vercors should verify using silicon flag "--no-dead-code-check" in "an unreachable 'unreachable' statement" llvm
    """
  define void @foo() {
    br i1 0, label %1, label %2
    1: unreachable
    2: ret void
  }
  """

  vercors should error withCode "noSuchName" in "an undefined local in a binary operator in a contract" llvm
    """
  define void @example()
  !VC.contract !{ !" requires and(%a, %a); " }
  {
      ret void
  }
  """

  // -----------------------------------------------
  //              Pallas specifications:
  // -----------------------------------------------

  // C
  vercors should verify using silicon flag "--no-dead-code-check" example "concepts/llvm/pallas/pallas_function_contract.ll"
  vercors should fail withCode "postFailed:false" using silicon flag "--no-dead-code-check" example "concepts/llvm/pallas/pallas_function_contract_fail.ll"
  vercors should verify using silicon flag "--no-dead-code-check" example "concepts/llvm/pallas/pallas_result.ll"
  vercors should verify using silicon flag "--no-dead-code-check" example "concepts/llvm/pallas/pallas_c_perm.ll"
  vercors should fail withCode "postFailed:perm" using silicon flag "--no-dead-code-check" example "concepts/llvm/pallas/pallas_c_perm_fail_1.ll"
  vercors should fail withCode "ptrPerm" using silicon flag "--no-dead-code-check" example "concepts/llvm/pallas/pallas_c_perm_fail_2.ll"
  vercors should fail withCode "postFailed:perm" using silicon flag "--no-dead-code-check" flag "--no-contract-smoke-check" example "concepts/llvm/pallas/pallas_c_perm_fail_3.ll"
  vercors should verify using silicon flag "--no-dead-code-check" example "concepts/llvm/pallas/pallas_c_pred.ll"
  vercors should verify using silicon flag "--no-dead-code-check" example "concepts/llvm/pallas/pallas_c_old.ll"
  vercors should fail withCode "postFailed:false" using silicon flag "--no-dead-code-check" example "concepts/llvm/pallas/pallas_c_old_fail.ll"
  vercors should verify using silicon flag "--no-dead-code-check" example "concepts/llvm/pallas/pallas_c_quantifier.ll"
  vercors should fail withCode "postFailed:false" using silicon flag "--no-dead-code-check" example "concepts/llvm/pallas/pallas_c_quantifier_fail.ll"
  vercors should verify using silicon flag "--no-dead-code-check" example "concepts/llvm/pallas/pallas_c_multiply.ll"
  vercors should verify using silicon flag "--no-dead-code-check" example "concepts/llvm/pallas/pallas_c_lower_bound.ll"
  vercors should fail withCode "notMaintained:false" using silicon flag "--no-dead-code-check" example "concepts/llvm/pallas/pallas_c_square_fail.ll"
  vercors should verify using silicon flag "--no-dead-code-check" example "concepts/llvm/pallas/pallas_c_fibonacci.ll"
  vercors should verify using silicon flag "--no-dead-code-check" example "concepts/llvm/pallas/pallas_loop_goto.ll"
  vercors should fail withCode "assertFailed:false" using silicon flag "--no-dead-code-check" example "concepts/llvm/pallas/pallas_c_assert_fail.ll"
  vercors should verify using silicon flag "--no-dead-code-check" example "concepts/llvm/pallas/pallas_c_assert.ll"
  vercors should verify using silicon flag "--no-dead-code-check" example "concepts/llvm/pallas/pallas_c_assume.ll"
  vercors should verify using silicon flag "--no-dead-code-check" example "concepts/llvm/pallas/pallas_swift_assert.ll"
  vercors should verify using silicon flag "--no-dead-code-check" example "concepts/llvm/pallas/pallas_c_loop_unused.ll"
  vercors should verify using silicon flag "--no-dead-code-check" example "concepts/llvm/pallas/extContracts/pallas_c_genContrAssume.ll"
  vercors should verify using silicon flag "--no-dead-code-check" example "concepts/llvm/pallas/ghost/pallas_ghost_func.ll"
  vercors should verify using silicon flag "--no-dead-code-check" example "concepts/llvm/pallas/ghost/pallas_c_ghost_arg.ll"
  vercors should verify using silicon flag "--no-dead-code-check" example "concepts/llvm/pallas/pallas_c_linked_list.ll"
  vercors should verify using silicon flag "--no-dead-code-check" example "concepts/llvm/pallas/pallas_byval.ll"
  vercors should verify using silicon flag "--no-dead-code-check" example "concepts/llvm/pallas/ghost/c_byval_ghost.ll"
  vercors should verify using silicon flag "--no-dead-code-check" example "concepts/llvm/pallas/pallas_c_seq.ll"

  // C++
  vercors should verify using silicon flag "--no-dead-code-check" example "concepts/llvm/pallas/extContracts/pallas_cpp_extContr.ll"
  vercors should fail withCode "preFailed:false" using silicon flag "--no-dead-code-check" example "concepts/llvm/pallas/extContracts/pallas_cpp_extContr_fail.ll"
  vercors should verify using silicon flag "--no-dead-code-check" example "concepts/llvm/pallas/extContracts/pallas_cpp_genContr.ll"
  vercors should verify using silicon flag "--no-dead-code-check" example "concepts/llvm/pallas/ghost/pallas_cpp_ghost_arg.ll"
  vercors should verify using silicon flag "--no-dead-code-check" example "concepts/llvm/pallas/pallas_cpp_resultRef.ll"
  vercors should verify using silicon flag "--no-dead-code-check" example "concepts/llvm/pallas/pallas_cpp_abs_pred.ll"

  // Swift
  vercors should verify using silicon flags("--no-dead-code-check", "--pallas-sroa") example "concepts/llvm/pallas/pallas_swift_fib.ll"
  vercors should fail withCode "invariantNotEstablished:false" using silicon flags("--no-dead-code-check", "--pallas-sroa") example "concepts/llvm/pallas/pallas_swift_fib_fail.ll"
  vercors should verify using silicon flag "--no-dead-code-check" example "concepts/llvm/pallas/ghost/pallas_swift_ghost.ll"

  // -----------------------------------------------
  //    Examples from ATVA2026 paper on Spectral
  // -----------------------------------------------

  // C
  vercors should verify using silicon flag "--no-dead-code-check" example "publications/2026/ATVA2026Spectral/C/cantor.ll"
  vercors should fail withCode "preFailed:false" using silicon flag "--no-dead-code-check" example "publications/2026/ATVA2026Spectral/C/date.ll"
  vercors should verify using silicon flag "--no-dead-code-check" example "publications/2026/ATVA2026Spectral/C/fibonacci.ll"
  vercors should verify using silicon flag "--no-dead-code-check" example "publications/2026/ATVA2026Spectral/C/sort.ll"
  vercors should verify using silicon flag "--no-dead-code-check" example "publications/2026/ATVA2026Spectral/C/vstte10_inv_inj.ll"
  vercors should verify using silicon flags("--no-dead-code-check", "--prover-config:smt.arith.solver=6") example "publications/2026/ATVA2026Spectral/C/vstte10_sum_max.ll"

  // C++
  vercors should verify using silicon flag "--no-dead-code-check" example "publications/2026/ATVA2026Spectral/Cpp/cantor.ll"
  vercors should fail withCode "preFailed:false" using silicon flag "--no-dead-code-check" example "publications/2026/ATVA2026Spectral/Cpp/date.ll"
  vercors should verify using silicon flag "--no-dead-code-check" example "publications/2026/ATVA2026Spectral/Cpp/fibonacci.ll"
  vercors should verify using silicon flag "--no-dead-code-check" example "publications/2026/ATVA2026Spectral/Cpp/sort.ll"
  vercors should verify using silicon flag "--no-dead-code-check" example "publications/2026/ATVA2026Spectral/Cpp/vstte10_inv_inj.ll"
  vercors should verify using silicon flags("--no-dead-code-check", "--prover-config:smt.arith.solver=6") example "publications/2026/ATVA2026Spectral/Cpp/vstte10_sum_max.ll"

  // Swift
  vercors should verify using silicon flag "--no-dead-code-check" example "publications/2026/ATVA2026Spectral/Swift/cantor.ll"
  vercors should fail withCode "preFailed:false" using silicon flag "--no-dead-code-check" example "publications/2026/ATVA2026Spectral/Swift/date.ll"
  vercors should verify using silicon flags("--no-dead-code-check", "--pallas-sroa") example "publications/2026/ATVA2026Spectral/Swift/fibonacci.ll"
}
