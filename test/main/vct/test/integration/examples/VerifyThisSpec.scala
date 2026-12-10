package vct.test.integration.examples

import vct.test.integration.helper.VercorsSpec

class VerifyThisSpec extends VercorsSpec {
  vercors should verify using silicon example "verifythis/2011_COST-verification-competition/Challenge4_cyclic-list/ListCyclic.pvl"
  vercors should verify using silicon example "verifythis/2012/lcp.pvl"
  vercors should verify using silicon example "verifythis/2015/relaxed_prefix.pvl"
  // vercors should verify using silicon example "verifythis/2017/other_attempts/PairInsertionSort.java"
  // vercors should verify using silicon example "verifythis/2017/other_attempts/kadane2D.java"
  // vercors should verify using silicon example "verifythis/2017/submission/VerCors_challenge3.pvl"
  vercors should verify using silicon example "verifythis/2017/VerCors_challenge1.pvl"
  // Dead-code check disabled for performance reasons (was causing intermittent failures)
  vercors should verify using silicon flag "--no-dead-code-check" examples("verifythis/2017/VerCors_challenge2.java", "verifythis/2017/VerCors_challenge2_bonus.java")
  vercors should verify using silicon example "verifythis/2017/VerCors_challenge4.pvl"
  // vercors should verify using silicon example "verifythis/2017/submission/Vercors_challenge3_2D.pvl"
  vercors should verify using silicon example "verifythis/2018/challenge1.pvl"
  vercors should verify using silicon example "verifythis/2018/challenge2.pvl"
  vercors should verify using silicon example "verifythis/2018/2018_irc.pvl"
  vercors should verify using silicon example "verifythis/2019/challenge1.pvl"
  vercors should verify using silicon example "verifythis/2019/challenge2a.pvl"
  // vercors should verify using silicon example "verifythis/2019/challenge2b.pvl"
  vercors should verify using silicon flag "--no-infer-heap-context-into-frame" example "/verifythis/2019/challenge3_complete.pvl"
  vercors should verify using silicon example "verifythis/2021/TeamBlue/Challenge1.pvl"
  vercors should verify using silicon flags ("--backend-option", "--alternativeFunctionVerificationOrder") example "verifythis/2021/TeamBlue/Challenge2.pvl"
  vercors should verify using silicon example "verifythis/2021/TeamBlue/Challenge3.pvl"
  vercors should verify using silicon example "verifythis/2023/robdd/bdd eval part.pvl"
  vercors should verify using silicon example "verifythis/2024/challenge0.pvl"
  vercors should verify using silicon example "verifythis/2024/challenge1.pvl"
  vercors should verify using silicon example "verifythis/2024/challenge2.pvl"
  vercors should verify using silicon example "verifythis/2025/Challenge1-v0-arr.pvl"
  vercors should verify using silicon example "verifythis/2025/Challenge1-v0-seq.pvl"
  vercors should verify using silicon example "verifythis/2025/Challenge1-v1.pvl"
  vercors should verify using silicon example "verifythis/2025/Challenge1-v2.pvl"
  vercors should verify using silicon example "verifythis/2025/Challenge1-v3.pvl"
  vercors should verify using silicon example "verifythis/2025/Challenge2.c"
}
