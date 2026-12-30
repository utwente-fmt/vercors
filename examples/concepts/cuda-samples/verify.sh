#!/bin/bash
# verify.sh name...: verify samples of this directory, one after the other, for example
#   examples/concepts/cuda-samples/verify.sh vectorAdd StreamPriorities_race
# The flags and the expected verdict are those of the regression test (GpgpuSpec.scala). VerCors and
# its prover may use 8 GB of memory together, if systemd is available. The first run builds VerCors.
cd "$(dirname "$(readlink -f "$0")")/../../.." || exit 2
[ $# -gt 0 ] || { sed -n '2,5s/^# //p' "$0" 2>/dev/null || true; echo "usage: verify.sh name..."; exit 2; }
./mill -j 4 vercors.main.runScript || exit 2
cap=()
systemd-run --user --scope -q true 2>/dev/null &&
  cap=(systemd-run --user --scope -q -p MemoryMax=8G -p MemorySwapMax=0)
bad=0
for name in "$@"; do
  name=$(basename "$name" .cu); file=examples/concepts/cuda-samples/$name.cu
  [ -f "$file" ] || { echo "$name: there is no file $file"; bad=1; continue; }
  test=$(grep -F "example \"concepts/cuda-samples/$name.cu\"" \
    test/main/vct/test/integration/examples/GpgpuSpec.scala | grep "vercors should" | head -1)
  case $name in  # these take too long for a regression test
    sortingNetworks_oddEvenMergeSortShared) flags="--opaque-bitwise-operators --no-dead-code-check" ;;
    globalToShmem_pipeline | simpleMultiCopy_cycle | simpleMultiCopy_streams)
      flags="--no-infer-heap-context-into-frame --no-dead-code-check" ;;
    # what comes before the file: flags("--a", "--b") or flag "--a" flag "b"
    *) flags=$(sed 's/ example ".*//; s/withCode "[^"]*"//' <<< "$test" | grep -oE '"[^"]*"' | tr -d '"' | tr '\n' ' ') ;;
  esac
  want=0; [[ $test == *"should fail"* ]] && want=1
  echo "== $name: vct --release-mode $flags$file"
  start=$SECONDS
  "${cap[@]}" out/vercors/main/runScript.dest/vercors --release-mode \
    --backend-option=--checkTimeout=100 $flags "$file"
  got=$?
  case $got in 0) verdict="verified" ;; 1) verdict="rejected" ;; *) verdict="error (exit code $got)" ;; esac
  expected=$([ $want = 0 ] && echo verified || echo rejected)
  echo "== $name: $verdict, expected: $expected, $((SECONDS - start)) seconds"
  [ $got = $want ] || bad=1
done
exit $bad
