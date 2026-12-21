package vct.test.integration.helper

import java.nio.file.{Files, Path, Paths}
import java.util.concurrent.TimeUnit
import scala.jdk.CollectionConverters._

/** Compiles (and, where possible, runs) the CUDA and OpenCL programs of the
  * tests with the real toolchains, if they are installed: nvcc for CUDA and
  * clang for OpenCL kernels. This checks that the programs we verify are
  * actual CUDA/OpenCL programs.
  *
  * A source containing the line `// vercors-only` is not compiled, e.g.
  * because it mixes host code into an OpenCL kernel file.
  */
object GpuToolchain {
  private def findExecutable(name: String, extra: Seq[String]): Option[Path] =
    (sys.env.getOrElse("PATH", "").split(java.io.File.pathSeparator).toSeq ++
      extra).map(dir => Paths.get(dir).resolve(name))
      .find(p => Files.isExecutable(p))

  lazy val nvcc: Option[Path] = findExecutable("nvcc", Seq("/usr/local/cuda/bin"))
  lazy val clang: Option[Path] = findExecutable("clang", Nil)

  def skip(source: String): Boolean = source.contains("// vercors-only")

  def hasMain(source: String): Boolean = "\\bint\\s+main\\s*\\(".r.findFirstIn(source).isDefined

  case class Result(ok: Boolean, output: String)

  private def run(command: Seq[String], dir: Path, timeoutSeconds: Long): Result = {
    val process = new ProcessBuilder(command.asJava).directory(dir.toFile).redirectErrorStream(true).start()
    val finished = process.waitFor(timeoutSeconds, TimeUnit.SECONDS)
    if (!finished) {
      process.destroyForcibly()
      return Result(ok = false, s"Timeout after $timeoutSeconds seconds: ${command.mkString(" ")}")
    }
    val output = new String(process.getInputStream.readAllBytes())
    Result(process.exitValue() == 0, s"$$ ${command.mkString(" ")}\n$output")
  }

  /** Compiles a CUDA program; if it has a main and `execute` is set, also
    * links and runs it.
    */
  def cuda(source: String, fileName: String, execute: Boolean = true): Result = {
    val dir = Files.createTempDirectory("vercors-nvcc")
    try {
      val file = dir.resolve(fileName)
      Files.writeString(file, source)
      if (hasMain(source) && execute) {
        val compiled = run(Seq(nvcc.get.toString, "-o", "program", fileName), dir, 300)
        if (!compiled.ok) compiled
        else run(Seq(dir.resolve("program").toString), dir, 60)
      } else run(Seq(nvcc.get.toString, "-c", "-o", "program.o", fileName), dir, 300)
    } finally {
      Files.walk(dir).sorted(java.util.Comparator.reverseOrder()).forEach(p => Files.deleteIfExists(p))
    }
  }

  /** Checks an OpenCL kernel file with clang. */
  def opencl(source: String, fileName: String): Result = {
    val dir = Files.createTempDirectory("vercors-opencl")
    try {
      val file = dir.resolve(fileName)
      Files.writeString(file, source)
      run(Seq(clang.get.toString, "-x", "cl", "-cl-std=CL2.0", "-fsyntax-only", fileName), dir, 120)
    } finally {
      Files.walk(dir).sorted(java.util.Comparator.reverseOrder()).forEach(p => Files.deleteIfExists(p))
    }
  }
}
