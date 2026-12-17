package vct.test.integration.helper

import org.scalatest.Assertions
import org.scalatest.time.Span

import java.nio.file.Paths
import java.util.concurrent.{CountDownLatch, TimeUnit}
import scala.jdk.CollectionConverters._

/** A deadline for verification tests, including unresponsive native solvers. */
object HardTestTimeout {
  private val TimeoutExitCode = 124
  private val SolverGraceMillis = 5000L

  def isSolverCommand(command: String): Boolean = {
    val name = Paths.get(command).getFileName.toString.toLowerCase(java.util.Locale.ROOT)
    Set("z3", "z3.exe", "cvc5", "cvc5.exe").contains(name)
  }

  // CI runs tests sequentially. With parallel tests, descendant solvers cannot be
  // attributed reliably and a timeout may also interrupt another test's solver.
  def apply[A](span: Span, description: String)(body: => A): A =
    run(span, SolverGraceMillis, description, p => {
      val command = p.info().command()
      command.isPresent && isSolverCommand(command.get())
    })(body)

  // The matcher is injectable so recovery can be tested without a real solver.
  def run[A](span: Span, graceMillis: Long, description: String,
                            isSolver: ProcessHandle => Boolean)(body: => A): A = {
    require(span.millisPart > 0 && graceMillis > 0)
    val lock = new Object
    val returned = new CountDownLatch(1)
    var finished = false
    var expired = false
    val testThread = Thread.currentThread()
    val watchdog = new Thread(() => {
      try {
        Thread.sleep(span.millisPart)
        val timedOut = lock.synchronized {
          if (finished) false else { expired = true; true }
        }
        if (timedOut) {
          System.err.println(s"HARD TEST TIMEOUT after $span: $description")
          System.err.println(s"Test thread: ${testThread.getName} (${testThread.getState})")
          testThread.getStackTrace.foreach(frame => System.err.println(s"  at $frame"))
          try {
            val solvers = ProcessHandle.current().descendants().iterator().asScala.filter(isSolver).toVector
            System.err.println(s"Terminating ${solvers.size} solver processes; allowing ${graceMillis}ms for the test to return.")
            solvers.foreach(_.destroyForcibly())
          } catch {
            case e: Throwable => System.err.println(s"Solver cleanup failed: $e")
          }
          if (!returned.await(graceMillis, TimeUnit.MILLISECONDS)) {
            try {
              val children = ProcessHandle.current().descendants().iterator().asScala.toVector
              System.err.println(s"Test did not return; terminating ${children.size} descendant processes and the test JVM.")
              children.reverseIterator.foreach(_.destroyForcibly())
            } catch {
              case e: Throwable => System.err.println(s"Timeout cleanup failed: $e")
            } finally {
              System.err.flush()
              Runtime.getRuntime.halt(TimeoutExitCode)
            }
          }
        }
      } catch {
        case _: InterruptedException => ()
      }
    }, "vercors-hard-test-timeout")
    watchdog.setDaemon(true)
    watchdog.start()
    var failure: Throwable = null
    val result = try body catch {
      case e: Throwable => failure = e; null.asInstanceOf[A]
    } finally {
      val cancel = lock.synchronized { finished = true; !expired }
      returned.countDown()
      if (cancel) watchdog.interrupt()
      // Wait for watchdog thread to finish so it can never accidentally kill the next test
      var interrupted = false
      while (watchdog.isAlive) {
        try watchdog.join()
        catch { case _: InterruptedException => interrupted = true }
      }
      if (interrupted) testThread.interrupt()
    }
    if (lock.synchronized(expired)) {
      val message = s"Test exceeded $span deadline: $description"
      if (failure != null) Assertions.fail(message, failure) else Assertions.fail(message)
    }
    if (failure != null) throw failure
    result
  }
}
