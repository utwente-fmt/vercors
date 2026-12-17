package vct.test.integration.helper

import ch.qos.logback.classic.{Level, Logger}
import hre.io.{CollectString, LiteralReadable, Readable}
import org.scalactic.source
import org.scalatest.Tag
import org.scalatest.concurrent.TimeLimits.failAfter
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.time._
import org.slf4j.LoggerFactory
import scopt.OParser
import vct.col.origin.{BlameUnreachable, VerificationFailure}
import vct.col.rewrite.bip.BIP.Standalone.VerificationReport
import vct.main.Main.{EXIT_CODE_ERROR, TemporarilyUnsupported}
import vct.main.modes.Verify
import vct.main.modes.Verify.logger
import vct.options.{Options, types}
import vct.options.types.{Backend, PathOrStd}
import vct.parsers.err.ParseError
import vct.result.VerificationError
import vct.result.VerificationError.{SystemError, UserError}
import vct.test.integration.helper.VercorsSpec.MATRIX_COUNT

import java.nio.file.{Path, Paths}

object VercorsSpec {
  /**
   * Please note that this count is also reflected in /.github/scalatest.yml, so changing this value necessitates
   * updating the CI definition.
   */
  val MATRIX_COUNT: Int = 8
}

abstract class VercorsSpec extends AnyFlatSpec {
  var coveredExamples: Seq[Path] = Nil

  sealed trait Verdict {
    override def toString: String = this match {
      case Pass => "pass"
      case AnyFail => "fail"
      case Fail(_) => "fail"
      case Error(_) => "error"
    }
  }
  case object Pass extends Verdict
  case object AnyFail extends Verdict
  case class Fail(code: String) extends Verdict
  case class Error(code: String) extends Verdict

  case class IncompleteVerdict(fromCode: String => Verdict)
  case object ErrorVerdict

  def registerGenericTest(desc: String, backend: Backend, inputs: Seq[Readable])(resultProcessor: (Seq[String], Option[VerificationReport]) => Unit)(implicit pos: source.Position): Unit = {
    val fullDesc: String = s"$desc (with $backend)"
    // PB: note that object typically do not have a deterministic hashCode, but Strings do.
    val matrixId = Math.floorMod(fullDesc.hashCode, MATRIX_COUNT)
    val matrixTag = Tag(s"MATRIX[$matrixId]")

    registerTest(fullDesc, Seq(Tag("MATRIX"), matrixTag): _*) {
      LoggerFactory.getLogger("viper").asInstanceOf[Logger].setLevel(Level.OFF)
      LoggerFactory.getLogger("vct").asInstanceOf[Logger].setLevel(Level.INFO)

      val res = backend match {
        case types.Backend.Silicon => Verify.verifyWithSilicon(inputs)
        case types.Backend.Carbon => Verify.verifyWithCarbon(inputs)
      }
      val res2 = res match {
        case Left(err: UserError) => (Seq(err.code), None)
        case Left(_: SystemError) => (Seq("systemError"), None)
        case Right((failures: Seq[VerificationFailure], report)) => (failures.map(_.code), Some(report))
      }
      resultProcessor(res2._1, res2._2)
    }
  }

  private def registerTest(verdict: Verdict, desc: String, tags: Seq[Tag], backend: Backend, inputs: Seq[Readable], flags: Seq[String])(implicit pos: source.Position): Unit = {
    val fullDesc: String = s"${desc.capitalize} produces verdict $verdict with $backend".replaceAll("should", "shld")
    // PB: note that object typically do not have a deterministic hashCode, but Strings do.
    val matrixId = Math.floorMod(fullDesc.hashCode, MATRIX_COUNT)
    val matrixTag = Tag(s"MATRIX[$matrixId]")

    registerTest(fullDesc, (Tag("MATRIX") +: matrixTag +: tags): _*) {
      LoggerFactory.getLogger("viper").asInstanceOf[Logger].setLevel(Level.OFF)
      LoggerFactory.getLogger("vct").asInstanceOf[Logger].setLevel(Level.INFO)

      HardTestTimeout(Span(335, Seconds), fullDesc) {
        failAfter(Span(300, Seconds)) {
          matchVerdict(verdict, backend match {
            case types.Backend.Silicon =>
              Verify.verifyWithOptions(
                Options.parse((Seq("--backend", "silicon", "--debug-mode") ++ flags).toArray).get,
                inputs
              )
            case types.Backend.Carbon =>
              Verify.verifyWithOptions(
                Options.parse((Seq("--backend", "carbon", "--debug-mode") ++ flags).toArray).get,
                inputs
              )
          })
        }
      }
    }
  }

  /** Also compile CUDA and OpenCL programs with the real toolchain, see
    * [[GpuToolchain]]. Programs with a main are run as well: they must exit
    * normally, unless the program should fail to verify through an assert,
    * in which case it should also fail when run through a failing assert.
    */
  private def registerToolchainTest(desc: String, fileName: String, verdict: Verdict, program: => String)(implicit pos: source.Position): Unit = {
    val (toolchain, available) =
      if (fileName.endsWith(".cu")) ("nvcc", GpuToolchain.nvcc.isDefined)
      else if (fileName.endsWith(".cl")) ("clang -x cl", GpuToolchain.clang.isDefined)
      else return
    val what = if (verdict.isInstanceOf[Error]) "is rejected by" else "compiles with"
    registerTest(s"${desc.capitalize} $what $toolchain", Tag("gpuToolchain")) {
      if (!available) cancel(s"$toolchain is not installed")
      val src = program
      if (GpuToolchain.skip(src)) cancel("marked as vercors-only")
      // A program that fails to verify through an assert should also fail
      // through that assert when run. Programs that fail to verify otherwise
      // (e.g. a data race or a missing permission) are only compiled, since
      // running them is not meaningful.
      val shouldFailAtRuntime = verdict match {
        case Fail(code) => code.startsWith("assertFailed") && GpuToolchain.hasMain(src)
        case _ => false
      }
      val execute = verdict == Pass || shouldFailAtRuntime
      val result =
        if (fileName.endsWith(".cu")) GpuToolchain.cuda(src, fileName, execute)
        else GpuToolchain.opencl(src, fileName)
      if (verdict.isInstanceOf[Error]) {
        // Programs that VerCors rejects as ill-formed should not compile either.
        // Programs that are fine for the compiler, but have an ill-formed
        // specification, are marked vercors-only.
        if (result.ok) fail(s"The program should not compile with $toolchain, as VerCors rejects it, but it does:\n${result.output}")
      } else if (shouldFailAtRuntime) {
        if (result.ok) fail(s"The program should fail when run, like its verification, but it did not:\n${result.output}")
        if (!result.output.contains("Assertion") && !result.output.contains("assert"))
          fail(s"The program should fail when run, through an assert, but it failed otherwise:\n${result.output}")
      } else if (!result.ok) fail(s"The program does not compile or run with $toolchain:\n${result.output}")
    }
  }

  private def matchVerdict(verdict: Verdict, value: Either[VerificationError, (Seq[VerificationFailure], VerificationReport)]): Unit = {
    value match {
      case Left(err: TemporarilyUnsupported) =>
        println(err)
        cancel()
      case Left(err: ParseError) if err.message.contains("not supported") =>
        println(err)
        cancel()
      case _ =>
    }

    verdict match {
      case Pass => value match {
        case Left(err: UserError) =>
          println(err)
          println(err.text)
          fail(s"Expected the test to pass, but it returned an error with code ${err.code} instead.")
        case Left(err: SystemError) =>
          println(err)
          println(CollectString(s => err.printStackTrace(s)))
          fail(s"Expected the test to pass, but it crashed with the above error instead.")
        case Right((Nil, _)) => // success
        case Right((fails, _)) =>
          fails.foreach(f => println(f.toString))
          fail("Expected the test to pass, but it returned verification failures instead.")
      }
      case AnyFail => value match {
        case Left(err: UserError) =>
          println(err)
          println(err.text)
          fail(s"Expected the test to fail, but it returned an error with code ${err.code} instead.")
        case Left(err: SystemError) =>
          println(err)
          println(CollectString(s => err.printStackTrace(s)))
          fail(s"Expected the test to fail, but it crashed with the above error instead.")
        case Right((Nil, _)) =>
          fail("Expected the test to fail, but it passed instead.")
        case Right((_, _)) => // success
      }
      case Fail(code) => value match {
        case Left(err: UserError) =>
          println(err)
          println(err.text)
          fail(s"Expected the test to fail with code $code, but it returned an error with code ${err.code} instead.")
        case Left(err: SystemError) =>
          println(err)
          println(CollectString(s => err.printStackTrace(s)))
          fail(s"Expected the test to fail with code $code, but it crashed with the above error instead.")
        case Right((Nil, _)) =>
          fail(s"Expected the test to fail with code $code, but it passed instead.")
        // Several expected codes are separated by commas: each must occur, and
        // there may be no others
        case Right((fails, _)) =>
          val codes = code.split(",").map(_.trim).toSet
          fails.filterNot(f => codes.contains(f.code)) match {
            case Nil =>
              val missing = codes.filterNot(c => fails.exists(_.code == c))
              if (missing.nonEmpty)
                fail(f"Expected the test to also fail with error code ${missing.mkString(", ")}, but it did not.")
            case fails =>
              fails.foreach(f => println(f.toString))
              fail(f"Expected the test to fail with error code $code, but got ${fails.map(_.code).mkString(", ")} instead.")
          }
      }
      case Error(code) => value match {
        case Left(err: UserError) if err.code == code => // success
        case Left(err: UserError) =>
          println(err)
          println(err.text)
          fail(f"Expected the test to error with code $code, but got ${err.code} instead.")
        case Left(err: BlameUnreachable) if code.equals("unreachable:schematic") && err.message.equals("schematic") =>
        case Left(err: SystemError) =>
          println(err)
          println(CollectString(s => err.printStackTrace(s)))
          fail(f"Expected the test to error with code $code, but it crashed with the above error instead.")
        case Right(_) =>
          fail("Expected the test to error, but got a pass or fail instead.")
      }
    }
  }

  class VercorsWord {
    def should(verdict: Verdict): VerdictPhrase = new VerdictPhrase(verdict, None)
    def should(verdict: IncompleteVerdict): CodeVerdictPhrase = new CodeVerdictPhrase(verdict)
    def should(verdict: ErrorVerdict.type): ErrorVerdictPhrase = new ErrorVerdictPhrase()
  }

  class CodeVerdictPhrase(val verdict: IncompleteVerdict) {
    def withCode(code: String): VerdictPhrase = new VerdictPhrase(verdict.fromCode(code), None)
  }

  class ErrorVerdictPhrase() {
    def withCode(code: String): BackendPhrase = new BackendPhrase(Error(code), None, silicon, Nil)
  }

  class VerdictPhrase(val verdict: Verdict, val reportPath: Option[Path]) {
    def using(backend: Seq[Backend]): BackendPhrase = new BackendPhrase(verdict, reportPath, backend, Nil)
  }

  class BackendPhrase(val verdict: Verdict, val reportPath: Option[Path], val backends: Seq[Backend], val _flags: Seq[String]) {
    def example(path: String)(implicit pos: source.Position): Unit = examples(path)

    def examples(examples: String*)(implicit pos: source.Position): Unit = {
      val paths = examples.map(ex => Paths.get(s"examples/$ex"))
      coveredExamples ++= paths
      val inputs = paths.map(PathOrStd.Path)

      val flagsString = if (_flags.isEmpty) { "" } else {s" with flags ${_flags.mkString(" ")}"}

      for(backend <- backends) {
        registerTest(verdict, s"Examples ${paths.mkString(", ")}$flagsString", Seq(new Tag("exampleCase")), backend, inputs, _flags)
      }
      for(path <- paths)
        registerToolchainTest(s"Example $path", path.getFileName.toString, verdict, java.nio.file.Files.readString(path))
    }

    def in(desc: String): DescPhrase = new DescPhrase(verdict, backends, desc, _flags)

    def flags(args: String*): BackendPhrase = new BackendPhrase(verdict, reportPath, backends, _flags ++ args.toSeq)
    def flag(arg: String): BackendPhrase = new BackendPhrase(verdict, reportPath, backends, _flags :+ arg)
  }

  class DescPhrase(val verdict: Verdict, val backends: Seq[Backend], val desc: String, val flags: Seq[String]) {
    private def literal(suffix: String, data: String)(implicit pos: source.Position): Unit = {
      val inputs = Seq(LiteralReadable(s"test.$suffix", data))
      for(backend <- backends) {
        registerTest(verdict, desc, Seq(new Tag("literalCase")), backend, inputs, flags)
      }
      registerToolchainTest(desc, s"test.$suffix", verdict, data)
    }

    def pvl(data: String)(implicit pos: source.Position): Unit = literal("pvl", data)
    def java(data: String)(implicit pos: source.Position): Unit = literal("java", data)
    def c(data: String)(implicit pos: source.Position): Unit = literal("c", data)
    def cpp(data: String)(implicit pos: source.Position): Unit = literal("cpp", data)
    def cuda(data: String)(implicit pos: source.Position): Unit = literal("cu", data)
    def opencl(data: String)(implicit pos: source.Position): Unit = literal("cl", data)
    def llvm(data: String)(implicit pos: source.Position): Unit = literal("ll", data)
  }

  val vercors: VercorsWord = new VercorsWord
  val verify: Verdict = Pass
  val fail: IncompleteVerdict = IncompleteVerdict(Fail)
  val error: ErrorVerdict.type = ErrorVerdict

  val silicon: Seq[Backend] = Seq(types.Backend.Silicon)
  val carbon: Seq[Backend] = Seq(types.Backend.Carbon)
  val anyBackend: Seq[Backend] = Seq(types.Backend.Silicon, types.Backend.Carbon)

  def example(p: Path): Path = {
    val path = Paths.get("examples").resolve(p)
    coveredExamples ++= Seq(path)
    path
  }

  def example(p: String): Path = example(Paths.get(p))

  def examples(p: String*): Seq[Path] =
    p.map(example)

  def examplePaths(p: Path*): Seq[Path] =
    p.map(example)
}
