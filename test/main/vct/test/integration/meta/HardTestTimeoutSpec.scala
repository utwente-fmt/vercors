package vct.test.integration.meta

import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.time.{Span, Seconds}

import java.nio.file.Files
import java.util.concurrent.TimeUnit
import vct.test.integration.helper.HardTestTimeout

/** Executed in a separate JVM so the timeout cannot terminate the test runner. */
object HardTestTimeoutProbe {
  def main(args: Array[String]): Unit = {
    if (args(0) == "child") {
      Thread.sleep(60000)
    } else {
      val javaExe = java.nio.file.Paths.get(System.getProperty("java.home"), "bin", if (System.getProperty("os.name").startsWith("Windows")) "java.exe" else "java").toString
      val child = new ProcessBuilder(
        javaExe, "-cp", System.getProperty("java.class.path"),
        "vct.test.integration.meta.HardTestTimeoutProbe", "child",
      ).start()
      Files.writeString(java.nio.file.Paths.get(args(0)), child.pid().toString)
      if (args.length > 1 && args(1) == "recover") {
        try {
          HardTestTimeout.run(Span(1, Seconds), 5000, "recoverable verification", _.pid() == child.pid()) {
            child.waitFor()
          }
          throw new AssertionError("timeout did not fail the test")
        } catch {
          case e: org.scalatest.exceptions.TestFailedException =>
            assert(e.getMessage.contains("exceeded"))
            println("RECOVERED AS TEST FAILURE")
        }
      } else {
        HardTestTimeout(Span(1, Seconds), "deliberately stuck verification") {
          Thread.sleep(60000)
        }
      }
    }
  }
}

@org.scalatest.DoNotDiscover
class RecoveryRunnerProbe extends AnyFunSuite {
  test("timed-out test") {
    val javaExe = java.nio.file.Paths.get(System.getProperty("java.home"), "bin", if (System.getProperty("os.name").startsWith("Windows")) "java.exe" else "java").toString
    val z3 = java.nio.file.Paths.get("res/universal/deps/unix/z3/bin/z3")
    val useZ3 = !System.getProperty("os.name").startsWith("Windows") && Files.isExecutable(z3)
    val child = if (useZ3) new ProcessBuilder(z3.toString, "-in").start()
      else new ProcessBuilder(javaExe, "-cp", System.getProperty("java.class.path"),
        "vct.test.integration.meta.HardTestTimeoutProbe", "child").start()
    try {
      if (useZ3) HardTestTimeout(Span(1, Seconds), "runner recovery") { child.waitFor() }
      else HardTestTimeout.run(Span(1, Seconds), 5000, "runner recovery", _.pid() == child.pid()) { child.waitFor() }
    } finally {
      if (child.isAlive) child.destroyForcibly()
    }
  }
  test("subsequent test executes") { assert(true) }
}

class HardTestTimeoutSpec extends AnyFunSuite {
  test("runner continues after an individual timeout failure") {
    val output = Files.createTempFile("timeout-runner", ".log")
    val javaExe = java.nio.file.Paths.get(System.getProperty("java.home"), "bin", if (System.getProperty("os.name").startsWith("Windows")) "java.exe" else "java").toString
    val probe = new ProcessBuilder(javaExe, "-cp", System.getProperty("java.class.path"),
      "org.scalatest.tools.Runner", "-o", "-s", "vct.test.integration.meta.RecoveryRunnerProbe")
      .redirectErrorStream(true).redirectOutput(output.toFile).start()
    try {
      assert(probe.waitFor(15, TimeUnit.SECONDS))
      val log = Files.readString(output)
      assert(probe.exitValue() != 0, log)
      assert(log.contains("timed-out test") && log.contains("FAILED"), log)
      assert(log.contains("subsequent test executes"), log)
    } finally {
      if (probe.isAlive) probe.destroyForcibly()
      Files.deleteIfExists(output)
    }
  }

  test("completed and failed bodies preserve their result") {
    assert(HardTestTimeout(Span(5, Seconds), "success") { 42 } == 42)
    val failure = new IllegalArgumentException("expected")
    assert(intercept[IllegalArgumentException] {
      HardTestTimeout(Span(5, Seconds), "failure") { throw failure }
    } eq failure)
  }

  test("recognizes solver executable names") {
    assert(HardTestTimeout.isSolverCommand("/opt/bin/z3"))
    assert(HardTestTimeout.isSolverCommand("cvc5.exe"))
    assert(!HardTestTimeout.isSolverCommand("z3-helper"))
  }

  test("solver termination fails only the test when it unblocks") {
    val dir = Files.createTempDirectory("recover-test-timeout")
    val pidFile = dir.resolve("child.pid")
    val output = dir.resolve("output.log")
    val javaExe = java.nio.file.Paths.get(System.getProperty("java.home"), "bin", if (System.getProperty("os.name").startsWith("Windows")) "java.exe" else "java").toString
    val probe = new ProcessBuilder(
      javaExe, "-cp", System.getProperty("java.class.path"),
      "vct.test.integration.meta.HardTestTimeoutProbe", pidFile.toString, "recover",
    ).redirectErrorStream(true).redirectOutput(output.toFile).start()
    try {
      assert(probe.waitFor(15, TimeUnit.SECONDS))
      assert(probe.exitValue() == 0, Files.readString(output))
      assert(Files.readString(output).contains("RECOVERED AS TEST FAILURE"))
      val pid = Files.readString(pidFile).trim.toLong
      assert(!ProcessHandle.of(pid).isPresent || !ProcessHandle.of(pid).get().isAlive)
    } finally {
      if (probe.isAlive) probe.destroyForcibly()
      if (Files.exists(pidFile)) ProcessHandle.of(Files.readString(pidFile).trim.toLong).ifPresent(p => p.destroyForcibly())
      Files.deleteIfExists(output)
      Files.deleteIfExists(pidFile)
      Files.deleteIfExists(dir)
    }
  }

  test("a stuck test exits the JVM and terminates its child") {
    val dir = Files.createTempDirectory("hard-test-timeout")
    val pidFile = dir.resolve("child.pid")
    val output = dir.resolve("output.log")
    val javaExe = java.nio.file.Paths.get(System.getProperty("java.home"), "bin", if (System.getProperty("os.name").startsWith("Windows")) "java.exe" else "java").toString
    val probe = new ProcessBuilder(
      javaExe, "-cp", System.getProperty("java.class.path"),
      "vct.test.integration.meta.HardTestTimeoutProbe", pidFile.toString,
    ).redirectErrorStream(true).redirectOutput(output.toFile).start()
    try {
      assert(probe.waitFor(15, TimeUnit.SECONDS), "watchdog did not terminate the probe")
      assert(probe.exitValue() == 124)
      val log = Files.readString(output)
      assert(log.contains("HARD TEST TIMEOUT"))
      assert(log.contains("deliberately stuck verification"))
      val pid = Files.readString(pidFile).trim.toLong
      val deadline = System.nanoTime() + TimeUnit.SECONDS.toNanos(5)
      while (ProcessHandle.of(pid).isPresent && ProcessHandle.of(pid).get().isAlive && System.nanoTime() < deadline)
        Thread.sleep(50)
      assert(!ProcessHandle.of(pid).isPresent || !ProcessHandle.of(pid).get().isAlive, s"child $pid survived timeout")
    } finally {
      if (probe.isAlive) probe.destroyForcibly()
      if (Files.exists(pidFile)) {
        val pid = Files.readString(pidFile).trim.toLong
        ProcessHandle.of(pid).ifPresent(p => p.destroyForcibly())
      }
      Files.deleteIfExists(output)
      Files.deleteIfExists(pidFile)
      Files.deleteIfExists(dir)
    }
  }
}
