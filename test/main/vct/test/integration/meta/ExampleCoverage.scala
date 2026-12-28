package vct.test.integration.meta

import org.scalatest.flatspec.AnyFlatSpec
import vct.test.integration.examples._
import vct.test.integration.examples.veymont.{
  FM2023VeyMontSpec,
  TechnicalVeyMontSpec,
  VeyMontExamplesSpec,
  IFM2024VeyMontPermissionsSpec,
}
import vct.test.integration.helper._

class ExampleCoverage extends AnyFlatSpec {
  it should "cover all examples in the examples directory" in {
    val specs: Seq[VercorsSpec] = Seq(
      new AbruptExamplesSpec(),
      new AlgorithmExamplesSpec(),
      new ArrayExamplesSpec(),
      new AssertingAssumingSpec(),
      new AtomicsSpec(),
      new BasicExamplesSpec(),
      new BitVectorSpec(),
      new CIncludeSpec(),
      new ClassesSpec(),
      new CounterSpec(),
      new CSpec(),
      new CudaStreamsSpec(),
      new CPPSpec(),
      new DemoSpec(),
      new FinalConstExprSpec(),
      new ExtractSpec(),
      new ForkJoinSpec(),
      new GenericsExamplesSpec(),
      new GotoSpec(),
      new GpgpuSpec(),
      new InitializedSpec(),
      new JavaBipSpec(),
      new JavaImportSpec(),
      new LoopDependencySpec(),
      new MapsSpec(),
      new ModelsSpec(),
      new OpenMPSpec(),
      new ParallelSpec(),
      new PermissionSpec(),
      new PermutationSpec(),
      new PointerSpec(),
      new PredicatesSpec(),
      new PublicationsSpec(),
      new QualifierSpec(),
      new StructQualifierSpec(),
      new RefuteSpec(),
      new SequencesSpec(),
      new SetsSpec(),
      new SilverDomainSpec(),
      new SmokeTestSpec(),
      new SmtSpec(),
      new SummationSpec(),
      new SYCLSpec(),
      new SYCLFullProgramsSpec(),
      new Triggers(),
      new TechnicalAbruptSpec(),
      new TechnicalEnumSpec(),
      new TechnicalFloatSpec(),
      new TechnicalGenericsSpec(),
      new TechnicalJavaBipSpec(),
      new TechnicalJavaSpec(),
      new TechnicalSpec(),
      new TechnicalStaticSpec(),
      new TechnicalVeyMontSpec(),
      new TerminationSpec(),
      new TypeValuesSpec(),
      new LLVMSpec(),
      new VerifyThisSpec(),
      new FM2023VeyMontSpec(),
      new VeyMontExamplesSpec(),
      new IFM2024VeyMontPermissionsSpec(),
      new WaitNotifySpec(),
      new WandSpec(),
      new AutoValueSpec(),
    )

    val testedFiles = specs.flatMap(_.coveredExamples).toSet

    var shouldFail = false

    for (f <- ExampleFiles.FILES) {
      if (!testedFiles.contains(f)) {
        shouldFail = true
        println(s"Not tested: $f")
      }
    }

    if (shouldFail)
      fail(
        "The test suite does not have a test entry that processes the above files."
      )
  }
}
