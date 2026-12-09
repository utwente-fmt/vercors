package vct.test.integration.examples

import vct.test.integration.helper.VercorsSpec

class PermutationSpec extends VercorsSpec {
  vercors should verify using silicon flag "--no-smoke-checks" example "publications/2020/permutations/permutation.pvl"
  // vercors should verify using silicon examples("publications/2020/permutations/evenPhase.pvl", "publications/2020/permutations/permutation.pvl")
  vercors should verify using silicon flag "--no-smoke-checks" examples("publications/2020/permutations/oddEven.pvl", "publications/2020/permutations/permutation.pvl")
  // vercors should verify using silicon examples("publications/2020/permutations/oddPhase.pvl", "publications/2020/permutations/permutation.pvl)
  vercors should verify using silicon flag "--no-smoke-checks" examples("publications/2020/permutations/bubble.pvl", "publications/2020/permutations/permutation.pvl")
  vercors should verify using silicon flag "--no-smoke-checks" examples("publications/2020/permutations/insertion.pvl", "publications/2020/permutations/permutation.pvl")
  vercors should verify using silicon flag "--no-smoke-checks" examples("publications/2020/permutations/merge1.pvl", "publications/2020/permutations/permutation.pvl")
  vercors should verify using silicon flag "--no-smoke-checks" examples("publications/2020/permutations/merge2.pvl", "publications/2020/permutations/permutation.pvl")
  vercors should verify using silicon flag "--no-smoke-checks" examples("publications/2020/permutations/quick.pvl", "publications/2020/permutations/permutation.pvl")
  vercors should verify using silicon flag "--no-smoke-checks" examples("publications/2020/permutations/selection.pvl", "publications/2020/permutations/permutation.pvl")
  vercors should verify using silicon flag "--no-smoke-checks" examples("publications/2020/permutations/timsort1.pvl", "publications/2020/permutations/permutation.pvl")
  // Setting number of verifiers to 1 improves consistency (sometimes one of the z3 instances would use up all the memory during the CI run causing it to be cancelled after a long time)
  vercors should verify using silicon flags("--no-smoke-checks", "--dev-silicon-num-verifiers", "1") examples("publications/2020/permutations/timsort2.pvl", "publications/2020/permutations/permutation.pvl")
}
