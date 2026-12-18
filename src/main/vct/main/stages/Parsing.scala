package vct.main.stages

import hre.io.Readable
import hre.progress.Progress
import hre.stages.Stage
import vct.col.origin.{Origin, ReadableOrigin}
import vct.col.rewrite.Generation
import vct.main.stages.Parsing.{Language, UnknownFileExtension}
import vct.options.Options
import vct.parsers._
import vct.parsers.debug.DebugOptions
import vct.parsers.parser.{
  ColCPPParser,
  ColCParser,
  ColIPPParser,
  ColIParser,
  ColJavaParser,
  ColLLVMParser,
  ColPVLParser,
  ColSystemCParser,
}
import vct.parsers.transform.BlameProvider
import vct.resources.Resources
import vct.result.VerificationError.UserError
import viper.api.transform.ColSilverParser

import java.nio.file.{Path, Paths}

case object Parsing {
  sealed trait Language

  case object Language {
    def fromFilename(filename: String): Option[Language] =
      filename.split('.').last match {
        case "cl" | "c" => Some(C)
        // CUDA is a C++ dialect
        case "cpp" | "cu" => Some(CPP)
        case "i" => Some(InterpretedC)
        case "ipp" => Some(InterpretedCPP)
        case "java" => Some(Java)
        case "pvl" => Some(PVL)
        case "sil" | "vpr" => Some(Silver)
        case "xml" => Some(SystemC)
        case "ll" => Some(LLVM)
        case _ => None
      }

    case object C extends Language
    case object InterpretedC extends Language
    case object CPP extends Language
    case object InterpretedCPP extends Language
    case object Java extends Language
    case object PVL extends Language
    case object Silver extends Language
    case object SystemC extends Language
    case object LLVM extends Language
  }

  case class UnknownFileExtension(extension: String) extends UserError {
    override def text: String =
      s"Unknown file extension: $extension. Try altering the extension of the file, or specify a language explicitly with --lang."
    override def code: String = "unknownExt"
  }

  def ofOptions[G <: Generation](
      options: Options,
      blameProvider: BlameProvider,
  ): Parsing[G] =
    Parsing(
      blameProvider = blameProvider,
      debugOptions = options.getParserDebugOptions,
      forceLanguage = options.language,
      cc = options.cc,
      cSystemInclude = options.cIncludePath,
      cOtherIncludes = Nil,
      cDefines = options.cDefine,
      targetString = options.targetString,
      runSROA = options.pallasRunSroa,
    )
}

case class Parsing[G <: Generation](
    blameProvider: BlameProvider,
    forceLanguage: Option[Language] = None,
    debugOptions: DebugOptions = DebugOptions.NONE,
    cc: Path = Resources.getCcPath,
    cSystemInclude: Path = Resources.getCIncludePath,
    cOtherIncludes: Seq[Path] = Nil,
    cDefines: Map[String, String] = Map.empty,
    ccpp: Path = Resources.getCPPcPath,
    cppSystemInclude: Path = Resources.getCPPIncludePath,
    cppOtherIncludes: Seq[Path] = Nil,
    cppDefines: Map[String, String] = Map.empty,
    targetString: Option[String] = None,
    runSROA: Boolean = false,
) extends Stage[Seq[Readable], ParseResult[G]] {
  override def friendlyName: String = "Parsing"
  override def progressWeight: Int = 4

  override def run(in: Seq[Readable]): ParseResult[G] =
    ParseResult.reduce(
      Progress.map(in, (r: Readable) => r.fileName) { readable =>
        val language = forceLanguage
          .orElse(Language.fromFilename(readable.fileName))
          .getOrElse(throw UnknownFileExtension(readable.fileName))

        val parser =
          language match {
            case Language.C =>
              ColCParser(
                debugOptions,
                blameProvider,
                cc,
                cSystemInclude,
                readable.underlyingPath.map(_.toAbsolutePath.getParent).toSeq ++
                  cOtherIncludes,
                cDefines,
                targetString,
                // OpenCL has no header with its builtins; we declare them in opencl.h
                implicitIncludes =
                  if (readable.fileName.endsWith(".cl"))
                    Seq("opencl.h")
                  else
                    Nil,
              )
            case Language.InterpretedC =>
              ColIParser(debugOptions, blameProvider, cOrigin = None)
            case Language.CPP =>
              ColCPPParser(
                debugOptions,
                blameProvider,
                ccpp,
                cppSystemInclude,
                readable.underlyingPath.map(_.toAbsolutePath.getParent).toSeq ++
                  cppOtherIncludes,
                cppDefines,
                // nvcc includes cuda_runtime.h in every .cu file, so kernels
                // compiled at run time (e.g. with NVRTC) need not include it
                implicitIncludes =
                  if (readable.fileName.endsWith(".cu"))
                    Seq("cuda_runtime.h")
                  else
                    Nil,
              )
            case Language.InterpretedCPP =>
              ColIPPParser(debugOptions, blameProvider, cppOrigin = None)
            case Language.Java => ColJavaParser(debugOptions, blameProvider)
            case Language.PVL => ColPVLParser(debugOptions, blameProvider)
            case Language.Silver => ColSilverParser(blameProvider)
            case Language.SystemC =>
              new ColSystemCParser(Resources.getSystemCConfig)
            case Language.LLVM =>
              ColLLVMParser(
                debugOptions,
                blameProvider,
                Resources.getPallas,
                runSROA,
              )
          }

        parser.parse[G](readable)
      }.iterator.to(Seq)
    )
}
