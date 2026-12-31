package vct.parsers.transform

import org.antlr.v4.runtime.{ParserRuleContext, Token, TokenStream}
import vct.antlr4.generated.CPPParser._
import vct.antlr4.generated.CPPParserPatterns._
import vct.antlr4.generated.LangCPPLexer
import vct.col.ast._
import vct.col.ast.`type`.typeclass.TFloats
import vct.col.typerules.TypeSize
import vct.col.origin._
import vct.col.ref.{Ref, UnresolvedRef}
import vct.col.resolve.lang.CPP
import vct.col.util.AstBuildHelpers
import vct.col.util.AstBuildHelpers._
import vct.col.{ast => col}

import scala.annotation.nowarn
import scala.collection.mutable
import scala.jdk.CollectionConverters._
import scala.util.Try

@nowarn("msg=match may not be exhaustive&msg=Some\\(")
case class CPPToCol[G](
    override val baseOrigin: Origin,
    override val blameProvider: BlameProvider,
    override val errors: Seq[(Token, Token, ExpectedError)],
    val cppOrigin: Option[(TokenStream, Origin)],
) extends ToCol(baseOrigin, blameProvider, errors) {

  override implicit def origin(implicit node: ParserRuleContext): Origin =
    cppOrigin match {
      case None => super.origin(node)
      case Some((_, cOrigin)) =>
        val pos = ctxToOrigin(node.start, node.stop)
        val interpretedOrigin = baseOrigin.withContent(pos)
        val startOffset = lineDirectiveIndex.lineOffset(pos.startLineIdx)
        val endOffset = lineDirectiveIndex.lineOffset(pos.endLineIdx)
        // Code from an included header is shown from that header
        val sourceOrigin =
          lineDirectiveIndex.fileName(pos.startLineIdx) match {
            case Some(file)
                if !file.startsWith("<") &&
                  java.nio.file.Files
                    .isRegularFile(java.nio.file.Paths.get(file)) =>
              Origin(Seq(ReadableOrigin(
                hre.io.RWFile(java.nio.file.Paths.get(file), doWatch = false)
              )))
            case _ => cOrigin
          }
        val posCOrigin =
          Try((startOffset.get, endOffset.get)).toOption.fold(sourceOrigin) {
            case (startOffset, endOffset) =>
              sourceOrigin.withContent(PositionRange(
                pos.startLineIdx + startOffset,
                pos.endLineIdx + endOffset,
                startEndColIdx = None,
              ))
          }

        Origin(interpretedOrigin.originContents ++ posCOrigin.originContents)
    }

  private lazy val lineDirectiveIndex: LineDirectiveIndex =
    new LineDirectiveIndex(
      cppOrigin.get._1,
      LangCPPLexer.LINE_DIRECTIVE_CHANNEL,
    )

  private var prependNamespace: Boolean = true

  // Function templates. A template is not converted where it is declared:
  // each use with arguments (f<8, int>) converts it again, with the template
  // parameters replaced by the arguments, as a separate function. Supported:
  // function templates with type parameters and integer value parameters,
  // used with explicit arguments.
  private case class Template(
      params: Seq[(String, Boolean)], // name, is a type parameter
      decl: DeclarationContext,
  )
  private val templates: mutable.Map[String, Template] = mutable.Map()
  // instance name -> (template name, type arguments, value arguments)
  private val instances: mutable.LinkedHashMap[
    String,
    (String, Map[String, Seq[CPPTypeSpecifier[G]]], Map[String, BigInt]),
  ] = mutable.LinkedHashMap()
  private val longTypeArguments: mutable.Map[String, Seq[CPPTypeSpecifier[G]]] =
    mutable.Map()
  private var typeSubstitution: Map[String, Seq[CPPTypeSpecifier[G]]] = Map()
  private var valueSubstitution: Map[String, BigInt] = Map()
  // While converting an instance: (template name, instance name)
  private var instanceName: Option[(String, String)] = None

  private def registerTemplate(
      implicit templateDecl: TemplateDeclarationContext
  ): Seq[GlobalDeclaration[G]] =
    templateDecl match {
      case TemplateDeclaration0(_, _, params, _, decl) =>
        val ps = params.getRuleContexts(classOf[TemplateParameterContext])
          .asScala.toSeq.map { p =>
            (
              p.getStop.getText,
              p.getRuleContext(classOf[TypeParameterContext], 0) != null,
            )
          }
        val name =
          decl match {
            case Declaration0(FunctionDefinition0(_, _, _, declarator, _, _)) =>
              CPP.getDeclaratorInfo(convert(declarator)).name
            case _ => ??(templateDecl)
          }
        templates(name) = Template(ps, decl)
        Nil
    }

  private def instantiate(
      name: String,
      args: Seq[CPPExprOrTypeSpecifier[G]],
      use: ParserRuleContext,
  ): String = {
    val template = templates(name)
    if (template.params.size != args.size)
      fail(use, s"The template $name has ${template.params.size} parameters.")
    val types = mutable.Map[String, Seq[CPPTypeSpecifier[G]]]()
    val values = mutable.Map[String, BigInt]()
    template.params.zip(args).foreach {
      case (
            (p, true),
            CPPExprOrTypeSpecifier(None, Some(t: CPPTypeSpecifier[G])),
          ) =>
        types(p) =
          t match {
            case CPPTypedefName(name, Seq()) =>
              longTypeArguments.getOrElse(name, Seq(t))
            case _ => Seq(t)
          }
      case (
            (p, false),
            CPPExprOrTypeSpecifier(Some(CIntegerValue(v, _)), None),
          ) =>
        values(p) = v
      case ((p, _), _) =>
        fail(
          use,
          s"The argument for the template parameter $p must be a type or an integer literal.",
        )
    }
    val instance =
      name + "__" + template.params.map {
        case (p, true) => types(p).map(_.toString).mkString("_")
        case (p, false) => values(p).toString
      }.mkString("__").replaceAll("[^A-Za-z0-9_]", "_")
    if (!instances.contains(instance))
      instances(instance) = (name, types.toMap, values.toMap)
    instance
  }

  /** Converts the instances of templates, also those that the instances use. */
  private def convertInstantiations(): Seq[GlobalDeclaration[G]] = {
    val done = mutable.Set[String]()
    val result = mutable.ArrayBuffer[GlobalDeclaration[G]]()
    while (instances.keys.exists(!done.contains(_))) {
      val instance = instances.keys.find(!done.contains(_)).get
      done += instance
      val (name, types, values) = instances(instance)
      val (oldTypes, oldValues, oldName) =
        (typeSubstitution, valueSubstitution, instanceName)
      typeSubstitution = types
      valueSubstitution = values
      instanceName = Some((name, instance))
      try { result ++= convert(templates(name).decl) }
      finally {
        typeSubstitution = oldTypes
        valueSubstitution = oldValues
        instanceName = oldName
      }
    }
    result.toSeq
  }
  // The contract written before `extern "C"`, for the function definition in it
  private var linkageContract: Option[ValEmbedContractContext] = None
  private val currentNamespacePath: mutable.Stack[String] = mutable.Stack()

  private def getPrependedNameDeclarator(
      declarator: CPPDeclarator[G]
  )(implicit o: Origin): CPPDeclarator[G] = {
    if (prependNamespace) {
      declarator match {
        case decl: CPPTypedFunctionDeclarator[G] =>
          CPPTypedFunctionDeclarator[G](
            decl.params,
            decl.varargs,
            getPrependedNameDeclarator(decl.inner),
          )
        case CPPName(name) =>
          CPPName[G]((currentNamespacePath.reverse :+ name).mkString("::"))
        case _ => declarator
      }
    } else { declarator }
  }

  def convert(
      implicit unit: TranslationUnitContext
  ): Seq[GlobalDeclaration[G]] =
    unit match {
      case TranslationUnit0(maybeDeclSeq, _) =>
        val decls = maybeDeclSeq.toSeq.flatMap(convert(_))
        Seq(new CPPTranslationUnit(decls ++ convertInstantiations()))
    }

  def convert(
      implicit declSeq: DeclarationseqContext
  ): Seq[GlobalDeclaration[G]] =
    declSeq match {
      case Declarationseq0(decl, _) => convert(decl)
      case Declarationseq1(declSeq, decl, _) =>
        convert(declSeq) ++ convert(decl)
    }

  /** A kernel that is only declared, with a contract that has a kernel_dim. The
    * contract is trusted, as for other functions without a body: the kernel
    * gets a body that has nothing to verify.
    */
  private def declaredKernel(
      declaration: CPPDeclaration[G]
  )(implicit decl: DeclarationContext): Option[CPPFunctionDefinition[G]] =
    declaration match {
      case CPPDeclaration(contract, specs, Seq(CPPInit(declarator, None)))
          if specs.exists(_.isInstanceOf[CPPCudaKernel[G]]) &&
            specs.exists(_.isInstanceOf[CPPGpuKernelDim[G]]) =>
        Some(
          new CPPFunctionDefinition(
            contract,
            specs :+ CPPGpuExtractBody[G](),
            declarator,
            // (The label says that this is not code of the user, see
            // LangCPPToCol.CudaRuntimeLabel)
            Block(Seq(Inhale(ff[G])(
              OriginProvider(decl).withContent(LabelContext("cuda runtime"))
            ))),
          )(blame(decl))
        )
      case _ => None
    }

  // Only support block declarations, function declarations, namespace declarations, empty declarations, and VerCors global declarations
  def convert(implicit decl: DeclarationContext): Seq[GlobalDeclaration[G]] =
    decl match {
      case Declaration0(funcDecl) => Seq(asOutOfClassMember(convert(funcDecl)))
      case Declaration1(blockDecl) =>
        val declaration = convert(blockDecl)
        val global = declaredKernel(declaration)
          .getOrElse(new CPPGlobalDeclaration(declaration))
        // Member functions defined in a class are placed after the class
        val methods = pendingMemberFunctions.toSeq
        pendingMemberFunctions.clear()
        global +: methods
      case Declaration2(templateDecl) => registerTemplate(templateDecl)
      case Declaration3(explicitInst) => ??(explicitInst)
      case Declaration4(explicitSpec) => ??(explicitSpec)
      // extern "C" { ... }: the linkage does not matter for verification
      case Declaration5(LinkageSpecification0(None, _, _, body)) =>
        body match {
          case LinkageBody0(_, maybeDecls, _) =>
            maybeDecls.toSeq.flatMap(convert(_))
          case LinkageBody1(decl) => convert(decl)
        }
      // /*@ contract @*/ extern "C" __global__ void f(...) { ... }
      case Declaration5(
            spec @ LinkageSpecification0(Some(contract), _, _, body)
          ) =>
        body match {
          case LinkageBody1(
                decl @ Declaration0(FunctionDefinition0(None, _, _, _, _, _))
              ) =>
            linkageContract = Some(contract)
            try { convert(decl) }
            finally { linkageContract = None }
          case _ =>
            fail(
              spec,
              "A contract before `extern \"C\"` must be followed by one function definition.",
            )
        }
      case Declaration6(namespaceDecl) => convert(namespaceDecl)
      case Declaration7(_) => Seq()
      case Declaration8(attrDecl) => ??(attrDecl)
      case Declaration9(globalSpecDecl) => convert(globalSpecDecl)
    }

  // Do not support inline and unnamed namespaces
  def convert(
      implicit nsDef: NamespaceDefinitionContext
  ): Seq[GlobalDeclaration[G]] =
    nsDef match {
      case NamespaceDefinition0(None, _, Some(name), _, maybeBody, _) => {
        val nameStr = convert(name)
        currentNamespacePath.push(nameStr)
        val result = maybeBody.toSeq.flatMap(convert(_))
        currentNamespacePath.pop()
        result
      }
      case NamespaceDefinition0(_, _, _, _, _, _) => ??(nsDef)
    }

  // Reference parameters of a primitive type, `void f(float &x)`. They are
  // pointers in COL: a use of x is `*x`, and a call f(y) is f(&y).
  // The positions of the reference parameters, by function name:
  private val referenceParams: mutable.Map[String, Set[Int]] = mutable.Map()
  // The reference parameters of the function that is being converted
  private var currentReferences: Set[String] = Set()

  private def isPrimitive(specs: Seq[CPPDeclarationSpecifier[G]]): Boolean =
    specs.forall {
      case _: CPPTypedefName[G] | _: SYCLClassDefName[G] => false
      case _: CPPTypeSpecifier[G] => true
      case _ => false
    }

  /** A reference always refers to something. */
  private def withReferences(
      contract: ApplicableContract[G],
      references: Set[String],
  )(implicit ctx: ParserRuleContext): ApplicableContract[G] =
    if (references.isEmpty)
      contract
    else {
      val exist = references.toSeq.sorted.flatMap { name =>
        def ref: Expr[G] = CPPLocal[G](name, Nil)(blame(ctx))
        Seq[Expr[G]](
          Neq(ref, Null()),
          GreaterEq(PointerLength(ref)(blame(ctx)), c_const(1)),
        )
      }
      ApplicableContract(
        contract.requires,
        contract.ensures,
        AstBuildHelpers.foldStar(exist :+ contract.contextEverywhere),
        contract.kernelInvariant,
        contract.signals,
        contract.givenArgs,
        contract.yieldsArgs,
        contract.decreases,
      )(contract.blame)
    }

  /** Makes the reference parameters pointers, and returns their names. */
  private def convertReferences(
      decl: CPPDeclarator[G]
  ): (CPPDeclarator[G], Set[String]) =
    decl match {
      case f: CPPTypedFunctionDeclarator[G] =>
        val names =
          f.params.zipWithIndex.flatMap { case (p, i) =>
            p.declarator match {
              case CPPAddressingDeclarator(Seq(CPPReference()), CPPName(name))
                  if isPrimitive(p.specifiers) =>
                Some(name -> i)
              case _ => None
            }
          }.toMap
        if (names.isEmpty)
          (decl, Set())
        else {
          referenceParams(CPP.nameFromDeclarator(f)) = names.values.toSet
          val params = f.params.zipWithIndex.map { case (p, i) =>
            implicit val o: Origin = p.o
            p.declarator match {
              case CPPAddressingDeclarator(_, inner)
                  if names.values.exists(_ == i) =>
                new CPPParam[G](
                  p.specifiers,
                  CPPAddressingDeclarator(Seq(CPPPointer[G]()), inner),
                  p.default,
                )
              case _ => p
            }
          }
          (
            CPPTypedFunctionDeclarator[G](params, f.varargs, f.inner)(f.o),
            names.keySet,
          )
        }
      case CPPAddressingDeclarator(ops, inner) =>
        val (newInner, names) = convertReferences(inner)
        if (names.isEmpty)
          (decl, names)
        else
          (CPPAddressingDeclarator(ops, newInner)(decl.o), names)
      case _ => (decl, Set())
    }

  // Not supporting attribute specifiers and virtual specifiers
  def convert(
      implicit funcDef: FunctionDefinitionContext
  ): CPPFunctionDefinition[G] =
    funcDef match {
      case FunctionDefinition0(
            maybeContract,
            None,
            maybeDeclSpecs,
            declarator,
            None,
            body,
          ) =>
        val (convertedDeclarator, references) = convertReferences(
          getPrependedNameDeclarator(convert(declarator))
        )
        prependNamespace = false
        val oldReferences = currentReferences
        currentReferences = references
        val converted = withContract(
          maybeContract.orElse(linkageContract),
          contract =>
            new CPPFunctionDefinition(
              withReferences(
                contract.consumeApplicableContract(blame(funcDef)),
                references,
              ),
              maybeDeclSpecs.toSeq.flatMap(convert(_)) ++
                contract.consumeOpt(contract.kernel_dim)
                  .map(CPPGpuKernelDim[G](_)(OriginProvider(funcDef))) ++
                contract.consumeOpt(contract.extract_gpu_body)
                  .map(_ => CPPGpuExtractBody[G]()(OriginProvider(funcDef))),
              convertedDeclarator,
              convert(body),
            )(blame(funcDef)),
        )
        prependNamespace = true
        currentReferences = oldReferences
        converted
      case FunctionDefinition0(_, _, _, _, _, _) => ??(funcDef)
    }

  // Not supporting try blocks, '= default;', '= delete;', and constructor initializer ': name1, name2'
  def convert(implicit funcBody: FunctionBodyContext): Statement[G] =
    funcBody match {
      case FunctionBody0(None, compoundStmnt) => convert(compoundStmnt)
      // A constructor initializer `: x(a), y(b)` assigns the fields first
      case FunctionBody0(
            Some(ConstructorInitializer0(_, inits)),
            compoundStmnt,
          ) =>
        val assigns = convert(inits).map(Eval(_))
        convert(compoundStmnt) match {
          case Scope(locals, CPPLifetimeScope(Block(stats))) =>
            Scope(locals, CPPLifetimeScope(Block(assigns ++ stats)))
          case other => Block(assigns :+ other)
        }
      case FunctionBody1(_) => ??(funcBody)
      case FunctionBody2(_, _, _) => ??(funcBody)
    }

  def convert(implicit compoundStmnt: CompoundStatementContext): Statement[G] =
    compoundStmnt match {
      case CompoundStatement0(_, None, _) =>
        Scope(Nil, CPPLifetimeScope(Block(Seq())))
      case CompoundStatement0(_, Some(stmntSeq), _) =>
        Scope(Nil, CPPLifetimeScope(Block(convert(stmntSeq))))
    }

  def convert(implicit stmntSeq: StatementSeqContext): Seq[Statement[G]] =
    stmntSeq match { case StatementSeq0(stmnts) => stmnts.map(convert(_)) }

  // `case e: s` and `default: s` in a switch. Labels for goto are not
  // supported.
  def convert(implicit labeled: LabeledStatementContext): Statement[G] =
    labeled match {
      case LabeledStatement1(None, _, value, _, stmnt) =>
        Block(Seq(col.Case(convert(value)), convert(stmnt)))
      case LabeledStatement2(None, _, _, stmnt) =>
        Block(Seq(col.DefaultCase(), convert(stmnt)))
      case _ => ??(labeled)
    }

  // Do not support labeled statements and attribute specifiers before them
  def convert(implicit stmnt: StatementContext): Statement[G] =
    stmnt match {
      case Statement0(None, stmnt2) => convert(stmnt2)
      case Statement1(blockDecl) =>
        val oldLocal = inLocalDeclaration
        inLocalDeclaration = true
        try {
          CPPDeclarationStatement(new CPPLocalDeclaration(convert(blockDecl)))
        } finally { inLocalDeclaration = oldLocal }
      case Statement2(labeledStmnt) => convert(labeledStmnt)
    }

  // Do not support try blocks
  def convert(implicit stmnt: StatementTwoContext): Statement[G] =
    stmnt match {
      // The barrier of a cooperative group without a contract
      case StatementTwo0(ExpressionStatement0(Some(expr), _))
          if isGroupBarrier(expr.getText) =>
        groupBarrier(None)
      case StatementTwo0(exprStmnt) => convert(exprStmnt)
      case StatementTwo8(GpgpuBarrier1(contract, expr, _)) =>
        if (!isGroupBarrier(expr.getText))
          fail(expr, "A contract here must belong to a barrier or a loop.")
        groupBarrier(Some(contract))
      case StatementTwo1(compoundStmnt) => convert(compoundStmnt)
      case StatementTwo2(selectionStmnt) => convert(selectionStmnt)
      case StatementTwo3(iterStmnt) => convert(iterStmnt)
      case StatementTwo4(jumpStmnt) => convert(jumpStmnt)
      case StatementTwo5(tryBlock) => ??(tryBlock)
      case StatementTwo6(embedStat) => convert(embedStat)
      case StatementTwo7(valStat) => convert(valStat)
      case StatementTwo8(GpgpuBarrier0(contract, _, _, specifier, _)) =>
        withContract(
          contract,
          c => {
            GpgpuBarrier(
              AstBuildHelpers.foldStar[G](c.consume(c.requires)),
              AstBuildHelpers.foldStar[G](c.consume(c.ensures)),
              AstBuildHelpers.foldStar[G](c.consume(c.kernel_invariant)),
              convert(specifier),
            )(blame(stmnt))
          },
        )
      case StatementTwo9(GpgpuAtomicBlock0(whiff, _, impl, den)) =>
        GpgpuAtomic(
          convert(impl),
          whiff.map(convert(_)).getOrElse(Block(Nil)),
          den.map(convert(_)).getOrElse(Block(Nil)),
        )(blame(stmnt))
    }

  // Cooperative groups. Only the threads of a block, `cg::thread_block`, are
  // supported: its `sync` is `__syncthreads`.
  private val cooperativeGroups: mutable.Set[String] = mutable
    .Set("cooperative_groups")
  private val threadBlocks: mutable.Set[String] = mutable.Set()

  private def isGroupBarrier(text: String): Boolean =
    text match {
      case s"$block.sync()" => threadBlocks.contains(block)
      case s"$cg::sync($block)" =>
        cooperativeGroups.contains(cg) && threadBlocks.contains(block)
      case _ => false
    }

  private def isThreadRank(text: String): Boolean =
    text match {
      case s"$block.thread_rank" => threadBlocks.contains(block)
      case _ => false
    }

  private def isThreadBlockType(text: String): Boolean =
    text.stripPrefix("const").stripPrefix("auto") match {
      case s"$cg::thread_block" => cooperativeGroups.contains(cg)
      case _ => false
    }

  private def groupBarrier(
      contract: Option[ValEmbedContractContext]
  )(implicit stmnt: StatementTwoContext): Statement[G] =
    withContract(
      contract,
      c => {
        GpgpuBarrier(
          AstBuildHelpers.foldStar[G](c.consume(c.requires)),
          AstBuildHelpers.foldStar[G](c.consume(c.ensures)),
          AstBuildHelpers.foldStar[G](c.consume(c.kernel_invariant)),
          Seq(GpuLocalMemoryFence[G](), GpuGlobalMemoryFence[G]()),
        )(blame(stmnt))
      },
    )

  // Names of types. A name stands for its type specifiers.
  private val typeNames: mutable.Map[String, Seq[CPPTypeSpecifier[G]]] = mutable
    .Map()

  /** The declaration of something that has no meaning of its own in COL. */
  private def noDeclaration(
      implicit decl: ParserRuleContext
  ): CPPDeclaration[G] =
    withContract(
      None,
      contract =>
        new CPPDeclaration[G](
          contract.consumeApplicableContract(blame(decl)),
          specs = Seq(new CPPInt[G]()),
          inits = Nil,
        ),
    )

  private def declSpecifiers(
      specs: DeclSpecifierSeqContext
  ): Seq[DeclSpecifierContext] =
    specs match { case DeclSpecifierSeq0(specs, _) => specs }

  private def isTypedef(specs: DeclSpecifierSeqContext): Boolean =
    declSpecifiers(specs).exists {
      case _: DeclSpecifier4Context => true
      case _ => false
    }

  // The name of a struct without a name of its own: typedef struct { ... } P;
  private var typeNameOfClass: Option[String] = None

  private def declareTypeNames(
      specs: DeclSpecifierSeqContext,
      inits: InitDeclaratorListContext,
  )(implicit decl: ParserRuleContext): CPPDeclaration[G] = {
    val initList = convert(inits)
    val oldTypeName = typeNameOfClass
    typeNameOfClass = initList.collectFirst { case CPPInit(CPPName(n), None) =>
      n
    }
    val converted =
      try {
        declSpecifiers(specs).flatMap {
          case _: DeclSpecifier4Context => Nil
          case other => convert(other)
        }
      } finally { typeNameOfClass = oldTypeName }
    // `typedef struct P { ... } P;` also declares the struct P
    val classes = converted.collect { case c: CPPClassDefinition[G] => c }
    val types = converted.map {
      case c: CPPClassDefinition[G] => CPPTypedefName[G](c.name, Nil)
      case t: CPPTypeSpecifier[G] => t
      case _ => ??(decl)
    }
    initList.foreach {
      case CPPInit(CPPName(name), None) =>
        if (types != Seq(CPPTypedefName[G](name, Nil)))
          typeNames(name) = types
      case CPPInit(CPPAddressingDeclarator(ops, CPPName(name)), None)
          if ops.forall(_.isInstanceOf[CPPPointer[G]]) =>
        typeNames(name) = Seq(CPPSpecificationType(
          ops.foldLeft[Type[G]](CPPPrimitiveType(types))((t, _) =>
            TPointer(t, None)
          )
        ))
      case _ => ??(decl)
    }
    if (classes.isEmpty)
      noDeclaration
    else
      withContract(
        None,
        contract =>
          new CPPDeclaration[G](
            contract.consumeApplicableContract(blame(decl)),
            specs = classes,
            inits = Nil,
          ),
      )
  }

  def convert(implicit spec: GpgpuMemFenceListContext): Seq[GpuMemoryFence[G]] =
    spec match {
      case GpgpuMemFenceList0(argument) => Seq(convert(argument))
      case GpgpuMemFenceList1(init, _, last) => convert(init) :+ convert(last)
    }

  def convert(implicit spec: GpgpuMemFenceContext): GpuMemoryFence[G] =
    spec match {
      case GpgpuMemFence0(_) => GpuLocalMemoryFence()
      case GpgpuMemFence1(_) => GpuGlobalMemoryFence()
      case GpgpuMemFence2(i) => GpuZeroMemoryFence(BigInt(i))
    }

  // Do not support asm definitions, namespace alias definitions, using declarations and directives,
  // static assert declarations, alias declarations, and opaque enum declarations
  def convert(implicit blockDecl: BlockDeclarationContext): CPPDeclaration[G] =
    blockDecl match {
      case BlockDeclaration0(simpleDecl) => convert(simpleDecl)
      case BlockDeclaration1(decl) => ??(decl)
      // namespace cg = cooperative_groups;
      case BlockDeclaration2(decl) =>
        decl.getText match {
          case s"namespace$name=$other;" if cooperativeGroups.contains(other) =>
            cooperativeGroups += name
            noDeclaration(decl)
          case _ => ??(decl)
        }
      case BlockDeclaration3(decl) => ??(decl)
      case BlockDeclaration4(decl) => ??(decl)
      case BlockDeclaration5(decl) => ??(decl)
      // using T = int;
      case BlockDeclaration6(
            decl @ AliasDeclaration0(_, name, None, _, t, _)
          ) =>
        typeNames(convert(name)) = Seq(CPPSpecificationType(convertType(t)))
        noDeclaration(decl)
      case BlockDeclaration6(decl) => ??(decl)
      case BlockDeclaration7(decl) => ??(decl)
    }

  // Not supporting attribute specifiers
  def convert(
      implicit simpleDecl: SimpleDeclarationContext
  ): CPPDeclaration[G] =
    simpleDecl match {
      case SimpleDeclaration0(None, declSpecs, Some(inits), _)
          if isTypedef(declSpecs) =>
        declareTypeNames(declSpecs, inits)
      // cg::thread_block threadBlock = cg::this_thread_block();
      case SimpleDeclaration0(None, declSpecs, Some(inits), _)
          if isThreadBlockType(declSpecs.getText) =>
        inits.getText match {
          case s"$name=$cg::this_thread_block()"
              if cooperativeGroups.contains(cg) =>
            threadBlocks += name
            noDeclaration
          case _ => ??(simpleDecl)
        }
      case SimpleDeclaration0(maybeContract, declSpecs, maybeInits, _) =>
        var convertedInits: Seq[CPPInit[G]] = Nil
        var references: Set[String] = Set()
        val oldTypeName = declarationTypeName
        declarationTypeName = convert(declSpecs).collectFirst {
          case CPPTypedefName(name, Seq()) => name
        }
        val inits = maybeInits.map(convert(_))
        declarationTypeName = oldTypeName
        if (inits.isDefined) {
          inits.get.foreach(init => {
            if (
              currentNamespacePath.nonEmpty && prependNamespace &&
              !init.decl.isInstanceOf[CPPTypedFunctionDeclarator[G]]
            ) {
              // Only allow method declarations inside a namespace
              ??(simpleDecl)
            }
            convertedInits =
              convertedInits :+ {
                val (decl, refs) = convertReferences(
                  getPrependedNameDeclarator(init.decl)
                )
                references = refs
                CPPInit(decl, init.init)
              }
          })
        }
        val oldReferences = currentReferences
        if (references.nonEmpty)
          currentReferences = references
        val declaration = withContract(
          maybeContract,
          contract =>
            new CPPDeclaration[G](
              withReferences(
                contract.consumeApplicableContract(blame(simpleDecl)),
                references,
              ),
              specs =
                convert(declSpecs) ++ contract.consumeOpt(contract.kernel_dim)
                  .map(CPPGpuKernelDim[G](_)(OriginProvider(simpleDecl))),
              inits = convertedInits,
            ),
        )
        currentReferences = oldReferences
        declaration
      case SimpleDeclaration0(_, _, _, _) => ??(simpleDecl)
      case SimpleDeclaration1(_, _, _, _, _) => ??(simpleDecl)
    }

  def convert(implicit exprStmnt: ExpressionStatementContext): Statement[G] =
    exprStmnt match {
      case ExpressionStatement0(None, _) => Block(Nil)
      case ExpressionStatement0(Some(expr), _) =>
        Block(convert(expr).map(Eval(_)))
    }

  def convert(implicit exprs: OneOrMoreExpressionsContext): Seq[Expr[G]] =
    exprs match {
      case OneOrMoreExpressions0(expr, _, moreExprs) =>
        convert(expr) +: convert(moreExprs)
      case OneOrMoreExpressions1(expr) => Seq(convert(expr))
    }

  def convert(implicit expr: ExpressionContext): Expr[G] =
    expr match {
      case Expression0(pre, inner, post) =>
        convertEmbedWith(pre, convertEmbedThen(post, convert(inner)))
      case Expression1(assignmentExpr) => convert(assignmentExpr)
      case Expression2(_) => ??(expr)
    }

  // Do not support switch statement
  def convert(
      implicit selectionStmnt: SelectionStatementContext
  ): Statement[G] =
    selectionStmnt match {
      case SelectionStatement0(ifStmnt) => convert(ifStmnt)
      case SelectionStatement1(SwitchStatement0(_, _, cond, _, body)) =>
        col.Switch(convert(cond), convert(body))
    }

  def convert(implicit ifStmnt: IfStatementContext): Statement[G] =
    ifStmnt match {
      case IfStatement0(_, _, cond, _, whenTrue, _, whenFalse) =>
        Branch(
          Seq((convert(cond), convert(whenTrue)), (tt, convert(whenFalse)))
        )
      case IfStatement1(_, _, cond, _, whenTrue) =>
        Branch(Seq((convert(cond), convert(whenTrue))))
    }

  // Do not support do-while loops, 'for(item : list) {}' and expression instead of declaration in a for-loop
  def convert(implicit iterStmnt: IterationStatementContext): Statement[G] =
    iterStmnt match {
      case IterationStatement0(contract1, _, _, cond, _, contract2, body) =>
        withContract(
          contract1,
          contract2,
          c => {
            Scope(
              Nil,
              Loop[G](
                Block(Nil),
                convert(cond),
                Block(Nil),
                c.consumeLoopContract(iterStmnt),
                CPPLifetimeScope(convert(body)),
              ),
            )
          },
        )
      // do body while (cond); is body; while (cond) body. The loop
      // invariant holds whenever cond is evaluated. A continue in body is
      // not supported (in the first copy it would not be in a loop).
      case IterationStatement1(contract, _, body, _, _, cond, _, _) =>
        val c =
          convert(cond) match {
            case Seq(e) => e
            case _ => ??(iterStmnt)
          }
        val first = convert(body)
        if (first.exists { case _: col.Continue[G] => true })
          fail(
            iterStmnt,
            "VerCors cannot yet handle a continue in a do-while loop.",
          )
        withContract(
          contract,
          contract =>
            Block(Seq(
              CPPLifetimeScope(first),
              Scope(
                Nil,
                Loop[G](
                  Block(Nil),
                  c,
                  Block(Nil),
                  contract.consumeLoopContract(iterStmnt),
                  CPPLifetimeScope(convert(body)),
                ),
              ),
            )),
        )
      case IterationStatement2(
            contract1,
            _,
            _,
            init,
            cond,
            _,
            update,
            _,
            contract2,
            body,
          ) =>
        val loopInit =
          init match {
            case ForInitStatement0(expr) => convert(expr)
            case ForInitStatement1(simpleDecl) =>
              CPPDeclarationStatement(
                new CPPLocalDeclaration(convert(simpleDecl))
              )
          }
        withContract(
          contract1,
          contract2,
          c => {
            Scope(
              Nil,
              Loop[G](
                loopInit,
                cond.map(convert(_)).getOrElse(tt),
                evalOrNop(update),
                c.consumeLoopContract(iterStmnt),
                CPPLifetimeScope(convert(body)),
              ),
            )
          },
        )
      case IterationStatement2(_, _, _, _, _, _, _, _, _, _) => ??(iterStmnt)
      case IterationStatement3(_, _, _, _, _, _, _, _, _) => ??(iterStmnt)
    }

  // Do not support goto or return of a bracedInitList or multiple expressions
  def convert(implicit jumpStmnt: JumpStatementContext): Statement[G] =
    jumpStmnt match {
      case JumpStatement0(_, _) => col.Break(None)
      case JumpStatement1(_, _) => col.Continue(None)
      case JumpStatement2(_, expr, _) =>
        convert(expr) match {
          case Seq(e) => col.Return(e)
          case _ => ??(jumpStmnt)
        }
      case JumpStatement3(_, _, _) => ??(jumpStmnt)
      case JumpStatement4(_, _) => col.Return(col.Void())
      case JumpStatement5(_, _, _) => ??(jumpStmnt)
    }

  // Do not support assignments in condition or multiple expressions
  def convert(implicit cond: ConditionContext): Expr[G] =
    cond match {
      case Condition0(expr) =>
        convert(expr) match {
          case Seq(e) => e
          case _ => ??(cond)
        }
      case _: Condition1Context => ??(cond)
    }

  // Do not support throw expression
  def convert(implicit expr: AssignmentExpressionContext): Expr[G] =
    expr match {
      case AssignmentExpression0(pre, targetNode, op, valueNode, post) =>
        val e = convert(op, targetNode, valueNode, expr)
        convertEmbedWith(pre, convertEmbedThen(post, e))
    }

  def convert(
      op: AssignmentOperatorContext,
      targetNode: PointerMemberExpressionContext,
      valueNode: InitializerClauseContext,
      expr: AssignmentExpressionContext,
  )(implicit o: Origin): Expr[G] = {
    val target = convert(targetNode)
    val value = convert(valueNode)
    PreAssignExpression(
      target,
      op match {
        case AssignmentOperator0(_) => value
        case AssignmentOperator1(_) => AmbiguousMult(target, value)
        case AssignmentOperator2(_) =>
          AmbiguousTruncDiv(target, value)(blame(expr))
        case AssignmentOperator3(_) =>
          AmbiguousTruncMod(target, value)(blame(expr))
        case AssignmentOperator4(_) =>
          col.AmbiguousPlus(target, value)(blame(valueNode))
        case AssignmentOperator5(_) =>
          col.AmbiguousMinus(target, value)(blame(valueNode))
        case AssignmentOperator6(_) => shiftRight(target, value, expr)
        case AssignmentOperator7(_) =>
          BitShl(target, value, 0, signed = true)(blame(expr))
        case AssignmentOperator8(_) =>
          BitAnd(target, value, 0, signed = true)(blame(expr))
        case AssignmentOperator9(_) =>
          BitXor(target, value, 0, signed = true)(blame(expr))
        case AssignmentOperator10(_) =>
          BitOr(target, value, 0, signed = true)(blame(expr))
        case _ => ??(op)
      },
    )(blame(expr))
  }

  // Do not support multiple expressions
  def convert(implicit expr: ConditionalExpressionContext): Expr[G] =
    expr match {
      case ConditionalExpression0(inner, None) => convert(inner)
      case ConditionalExpression0(
            cond,
            Some(ConditionalExpressionTail0(_, whenTrue, _, whenFalse)),
          ) =>
        convert(whenTrue) match {
          case Seq(e) => Select(convert(cond), e, convert(whenFalse))
          case _ => ??(expr)
        }
    }

  def convert(implicit expr: ImplicationExpressionContext): Expr[G] =
    expr match {
      case ImplicationExpression0(inner, None) => convert(inner)
      case ImplicationExpression0(
            left,
            Some(ImplicationExpressionTail0(op, right)),
          ) =>
        convert(op, convert(left), convert(right))
    }

  def convert(op: ImplicationOpContext, left: Expr[G], right: Expr[G])(
      implicit o: Origin
  ): Expr[G] =
    op match {
      case ImplicationOp0(ValImpOp0(_)) => Wand(left, right)
      case ImplicationOp0(ValImpOp1(_)) => Implies(left, right)
    }

  def convert(implicit expr: LogicalOrExpressionContext): Expr[G] =
    expr match {
      case LogicalOrExpression0(inner) => convert(inner)
      case LogicalOrExpression1(left, _, right) =>
        AmbiguousOr(convert(left), convert(right))
    }

  def convert(implicit expr: LogicalAndExpressionContext): Expr[G] =
    expr match {
      case LogicalAndExpression0(inner) => convert(inner)
      case LogicalAndExpression1(left, op, right) =>
        op match {
          case LogicalAndOp0(_) => col.And(convert(left), convert(right))
          case LogicalAndOp1(valOp) =>
            convert(expr, valOp, convert(left), convert(right))
        }
    }

  def convert(implicit expr: InclusiveOrExpressionContext): Expr[G] =
    expr match {
      case InclusiveOrExpression0(inner) => convert(inner)
      case InclusiveOrExpression1(left, _, right) =>
        BitOr(convert(left), convert(right), 0, signed = true)(blame(expr))
    }

  def convert(implicit expr: ExclusiveOrExpressionContext): Expr[G] =
    expr match {
      case ExclusiveOrExpression0(inner) => convert(inner)
      case ExclusiveOrExpression1(left, _, right) =>
        BitXor(convert(left), convert(right), 0, signed = true)(blame(expr))
    }

  def convert(implicit expr: AndExpressionContext): Expr[G] =
    expr match {
      case AndExpression0(inner) => convert(inner)
      case AndExpression1(left, _, right) =>
        BitAnd(convert(left), convert(right), 0, signed = true)(blame(expr))
    }

  def convert(implicit expr: EqualityExpressionContext): Expr[G] =
    expr match {
      case EqualityExpression0(inner) => convert(inner)
      case EqualityExpression1(left, _, right) =>
        AmbiguousEq(convert(left), convert(right), TCInt(), None)
      case EqualityExpression2(left, _, right) =>
        AmbiguousNeq(convert(left), convert(right), TCInt(), None)
    }

  def convert(implicit expr: RelationalExpressionContext): Expr[G] =
    expr match {
      case RelationalExpression0(inner) => convert(inner)
      case RelationalExpression1(left, RelationalOp0(op), right) =>
        op match {
          case "<" => col.AmbiguousLess(convert(left), convert(right), None)
          case ">" => col.AmbiguousGreater(convert(left), convert(right), None)
          case "<=" => AmbiguousLessEq(convert(left), convert(right), None)
          case ">=" => AmbiguousGreaterEq(convert(left), convert(right), None)
        }
      case RelationalExpression1(left, RelationalOp1(specOp), right) =>
        convert(expr, specOp, convert(left), convert(right))
    }

  def convert(implicit expr: ShiftExpressionContext): Expr[G] =
    expr match {
      case ShiftExpression0(inner) => convert(inner)
      case ShiftExpression1(left, _, _, right) =>
        BitShl(convert(left), convert(right), 0, signed = true)(blame(expr))
      case ShiftExpression2(left, _, _, right) =>
        shiftRight(convert(left), convert(right), expr)
    }

  private def shiftRight(l: Expr[G], r: Expr[G], expr: ParserRuleContext)(
      implicit o: Origin
  ): Expr[G] = {
    // Whether it is arithmetic or logical depends on the type of the left
    // operand, which is known in LangSpecificToCol
    AmbiguousBitShr(l, r)(blame(expr))
  }

  def convert(implicit expr: AdditiveExpressionContext): Expr[G] =
    expr match {
      case AdditiveExpression0(inner) => convert(inner)
      case AdditiveExpression1(left, _, right) =>
        AmbiguousPlus(convert(left), convert(right))(blame(expr))
      case AdditiveExpression2(left, _, right) =>
        col.AmbiguousMinus(convert(left), convert(right))(blame(expr))
    }

  def convert(implicit expr: MultiplicativeExpressionContext): Expr[G] =
    expr match {
      case MultiplicativeExpression0(inner) => convert(inner)
      case MultiplicativeExpression1(left, op, right) =>
        op match {
          case MultiplicativeOp0(_) =>
            AmbiguousMult(convert(left), convert(right))
          case MultiplicativeOp1(_) =>
            AmbiguousTruncDiv(convert(left), convert(right))(blame(expr))
          case MultiplicativeOp2(_) =>
            AmbiguousTruncMod(convert(left), convert(right))(blame(expr))
          case MultiplicativeOp3(_) =>
            col.RatDiv(convert(left), convert(right))(blame(expr))
        }
    }

  // Do not support operators .* and ->*
  def convert(implicit expr: PointerMemberExpressionContext): Expr[G] =
    expr match {
      case PointerMemberExpression0(inner) => convert(inner)
      case PointerMemberExpression1(_, _, _) => ??(expr)
      case PointerMemberExpression2(_, _, _) => ??(expr)
    }

  def convert(implicit expr: PrependExpressionContext): Expr[G] =
    expr match {
      case PrependExpression0(inner) => convert(inner)
      case PrependExpression1(left, PrependOp0(specOp), right) =>
        convert(expr, specOp, convert(left), convert(right))
    }

  def convert(implicit expr: CastExpressionContext): Expr[G] =
    expr match {
      case CastExpression0(inner) => convert(inner)
      case CastExpression1(_, typeId, _, inner) =>
        CPPCast(convert(inner), convertType(typeId))
    }

  def convert(implicit initClause: InitializerClauseContext): Expr[G] =
    initClause match {
      case InitializerClause0(expr) => convert(expr)
      case InitializerClause1(expr) => convert(expr)
    }

  def convert(implicit bracedInitList: BracedInitListContext): Expr[G] =
    bracedInitList match {
      // `{}` value-initializes. The type is not known here; VerCors supports
      // it where a pointer is expected (`std::time({})`), as null. Elsewhere
      // the type checker reports that null does not fit.
      case BracedInitList0(_, _) => Null()(origin(bracedInitList))
      case BracedInitList1(_, initList, _) => CPPLiteralArray(convert(initList))
      case BracedInitList2(_, initList, _, _) =>
        CPPLiteralArray(convert(initList))
    }

  // Do not support '...'
  def convert(implicit expr: InitializerListContext): Seq[Expr[G]] =
    expr match {
      case InitializerList0(initClause, None) => Seq(convert(initClause))
      case InitializerList0(_, _) => ??(expr)
      case InitializerList1(initList, _, initClause, None) =>
        convert(initList) :+ convert(initClause)
      case InitializerList1(_, _, _, _) => ??(expr)
    }

  // Do not support sizeof, alignof, noexcept, and delete expressions
  def convert(implicit expr: UnaryExpressionContext): Expr[G] =
    expr match {
      case UnaryExpression1(inner) => convert(inner)
      case UnaryExpression2(_, arg) =>
        val target = convert(arg)
        PreAssignExpression(
          target,
          col.AmbiguousPlus(target, c_const(1))(blame(expr)),
        )(blame(expr))
      case UnaryExpression3(_, arg) =>
        val target = convert(arg)
        PreAssignExpression(
          target,
          col.AmbiguousMinus(target, c_const(1))(blame(expr)),
        )(blame(expr))
      case UnaryExpression0(UnaryOperator0(_), arg) => AddrOf(convert(arg))
      case UnaryExpression0(UnaryOperator1(_), arg) =>
        DerefPointer(convert(arg))(blame(expr))
      case UnaryExpression0(UnaryOperator2(_), arg) => convert(arg)
      case UnaryExpression0(UnaryOperator3(_), arg) => UMinus(convert(arg))
      // The size and signedness follow from the type, see LangSpecificToCol
      case UnaryExpression0(UnaryOperator4(_), arg) =>
        BitNot(convert(arg), 0, signed = true)(blame(expr))
      case UnaryExpression0(UnaryOperator5(_), arg) => col.Not(convert(arg))
      case UnaryExpression0(UnaryOperator6(_), arg) => col.Not(convert(arg))
      case UnaryExpression4(_, _, typeId, _) => SizeOf(convertType(typeId))
      case UnaryExpression5(_, _) => ??(expr)
      case UnaryExpression6(_, _, _, _) => ??(expr)
      case UnaryExpression7(_) => ??(expr)
      case UnaryExpression8(_) => ??(expr)
      case UnaryExpression9(_) => ??(expr)
      case UnaryExpression10(SpecPrefix0(op), inner) =>
        convert(expr, op, convert(inner))
    }

  def convert(implicit decls: InitDeclaratorListContext): Seq[CPPInit[G]] =
    decls match {
      case InitDeclaratorList0(decl) => Seq(convert(decl))
      case InitDeclaratorList1(init, _, last) => convert(init) :+ convert(last)
    }

  // `T x(a, b);` with only names as arguments is also the declaration of a
  // function x with parameters of types a and b (the "most vexing parse").
  // In a function body, VerCors reads it as a call of the constructor of T.
  private val vexingParse =
    "^([A-Za-z_][A-Za-z_0-9]*)\\(([A-Za-z_][A-Za-z_0-9]*(,[A-Za-z_][A-Za-z_0-9]*)*)\\)$"
      .r

  def convert(implicit decl: InitDeclaratorContext): CPPInit[G] =
    decl match {
      case InitDeclarator0(inner, None)
          if inLocalDeclaration && declarationTypeName.isDefined &&
            vexingParse.matches(inner.getText) =>
        val vexingParse(name, args, _) = inner.getText
        CPPInit(
          CPPName(name),
          Some(
            CPPInvocation(
              CPPLocal(declarationTypeName.get, Nil)(blame(decl)),
              args.split(",").toSeq.map(a => CPPLocal[G](a, Nil)(blame(decl))),
              Nil,
              Nil,
            )(blame(decl))
          ),
        )
      case InitDeclarator0(inner, None) => CPPInit(convert(inner), None)
      case InitDeclarator0(inner, Some(init)) =>
        CPPInit(convert(inner), Some(convert(init)))
    }

  def convert(implicit expr: InitializerContext): Expr[G] =
    expr match {
      case Initializer0(expr) => convert(expr)
      // `P p(args)` calls the constructor of P
      case Initializer1(_, args, _) if declarationTypeName.isDefined =>
        CPPInvocation(
          CPPLocal(declarationTypeName.get, Nil)(blame(expr)),
          convert(args),
          Nil,
          Nil,
        )(blame(expr))
      case Initializer1(_, _, _) => ??(expr)
    }

  // Do not support bracedInitList
  def convert(implicit expr: BraceOrEqualInitializerContext): Expr[G] =
    expr match {
      case BraceOrEqualInitializer0(_, expr) => convert(expr)
      case BraceOrEqualInitializer1(expr) => ??(expr)
    }

  // Do not support templates, typeNameSpecifiers, bracedInitLists, and multiple expressions
  def convert(implicit expr: PostfixExpressionContext): Expr[G] =
    expr match {
      case PostfixExpression0(inner) => convert(inner)
      case PostfixExpression1(arr, _, idx, _) =>
        convert(idx) match {
          case Seq(i) => AmbiguousSubscript(convert(arr), i)(blame(expr))
          case _ => ??(expr)
        }
      case PostfixExpression2(_, _, _, _) => ??(expr)
      // cudaMemcpyToSymbol(symbol, src, count, offset = 0,
      //   kind = cudaMemcpyHostToDevice): a copy to the address of the symbol,
      // that the device has. cudaMemcpyFromSymbol(dst, symbol, count,
      //   offset = 0, kind = cudaMemcpyDeviceToHost) is the reverse.
      // block.thread_rank() of a cg::thread_block: the number of the thread
      // in its block, over all dimensions
      case PostfixExpression3(target, _, None, _, None, None)
          if isThreadRank(target.getText) =>
        LocalThreadId()
      case PostfixExpression3(target, _, Some(argList), _, None, None)
          if Set("cudaMemcpyToSymbol", "cudaMemcpyFromSymbol")
            .contains(target.getText.stripSuffix("Async")) =>
        val to = target.getText.startsWith("cudaMemcpyTo")
        def isZero(e: Expr[G]): Boolean =
          e match {
            case CIntegerValue(v, _) => v == 0
            case _ => false
          }
        val (dst, src, count, rest) =
          convert(argList) match {
            case dst +: src +: count +: rest => (dst, src, count, rest)
            case _ => ??(expr)
          }
        // Only copies to or from the start of the symbol
        if (!rest.headOption.forall(isZero))
          ??(expr)
        CPPInvocation(
          CPPLocal[G](
            if (target.getText.endsWith("Async"))
              "cudaMemcpyAsync"
            else
              "cudaMemcpy",
            Nil,
          )(blame(expr)),
          Seq(
            if (to)
              AddrOf(dst)
            else
              dst,
            if (to)
              src
            else
              AddrOf(src),
            count,
            rest.lift(1).getOrElse(c_const(
              if (to)
                1
              else
                2
            )),
          ) ++ rest.drop(2),
          Nil,
          Nil,
        )(blame(expr))
      // A function that the host executes as work of the stream
      case PostfixExpression3(target, _, Some(args), _, given, yields)
          if target.getText == "cudaLaunchHostFunc" =>
        def withoutCasts(e: Expr[G]): Expr[G] =
          e match {
            case CPPCast(inner, _) => withoutCasts(inner)
            case AddrOf(f: CPPLocal[G]) => f
            case other => other
          }
        convert(args) match {
          case Seq(stream, function, data) =>
            CPPCudaKernelLaunch(
              withoutCasts(function),
              c_const(1),
              c_const(1),
              None,
              Some(stream),
              Seq(data match {
                case CPPCast(inner, _) => inner
                case other => other
              }),
              convertEmbedGiven(given),
              convertEmbedYields(yields),
              hostFunction = true,
            )(blame(expr))
          case _ => ??(expr)
        }
      case PostfixExpression3(target, _, args, _, given, yields) =>
        val references = referenceParams.getOrElse(target.getText, Set[Int]())
        CPPInvocation(
          convert(target),
          args.map(convert(_)).getOrElse(Nil).filterNot {
            case CPPLocal(name, Nil) => threadBlocks.contains(name)
            case _ => false
          }.zipWithIndex.map {
            case (arg, i) if references.contains(i) => AddrOf(arg)
            case (arg, _) => arg
          },
          convertEmbedGiven(given),
          convertEmbedYields(yields),
        )(blame(expr))
      case PostfixExpression4(classVar, _, None, idExpr) =>
        convert(idExpr) match {
          case CPPTypedefName(name, Seq()) =>
            CPPClassMethodOrFieldAccess(convert(classVar), name)(blame(expr))
          case _ => ??(expr)
        }
      case PostfixExpression4(_, _, _, _) => ??(expr)
      case PostfixExpression5(_, _, _) => ??(expr)
      // p->f is (*p).f
      case PostfixExpression6(ptr, _, None, idExpr) =>
        convert(idExpr) match {
          case CPPTypedefName(name, Seq()) =>
            CPPClassMethodOrFieldAccess(
              DerefPointer(convert(ptr))(blame(expr)),
              name,
            )(blame(expr))
          case _ => ??(expr)
        }
      case PostfixExpression6(_, _, _, _) => ??(expr)
      case PostfixExpression7(_, _, _) => ??(expr)
      case PostfixExpression8(targetNode, _) =>
        val target = convert(targetNode)
        PostAssignExpression(
          target,
          col.AmbiguousPlus(target, c_const(1))(blame(expr)),
        )(blame(expr))
      case PostfixExpression9(targetNode, _) =>
        val target = convert(targetNode)
        PostAssignExpression(
          target,
          col.AmbiguousMinus(target, c_const(1))(blame(expr)),
        )(blame(expr))
      case PostfixExpression10(e, SpecPostfix0(postfix)) =>
        convert(expr, postfix, convert(e))
      case PostfixExpression11(_, _, _, _, _, _) => ??(expr)
      case PostfixExpression12(_, _) => ??(expr)
      case PostfixExpression13(_, _, _, _, _, _) => ??(expr)
      case PostfixExpression14(_, _) => ??(expr)
      // static_cast, reinterpret_cast and const_cast are C-style casts in
      // VerCors; dynamic_cast checks the type at run time, which is not
      // modelled
      case PostfixExpression15(kind, _, typeId, _, _, inner, _)
          if kind != "dynamic_cast" =>
        convert(inner) match {
          case Seq(e) => CPPCast(e, convertType(typeId))
          case _ => ??(expr)
        }
      case PostfixExpression15(_, _, _, _, _, _, _) => ??(expr)
      case _: PostfixExpression16Context => ??(expr)
      case PostfixExpression17(
            kernel,
            CudaExecConfig0(_, blocks, _, threads, sharedMemBytes, stream, _),
            _,
            args,
            _,
            given,
            yields,
          ) =>
        CPPCudaKernelLaunch(
          convert(kernel),
          convert(blocks),
          convert(threads),
          sharedMemBytes.map { case CudaSharedMemBytes0(_, bytes) =>
            convert(bytes)
          },
          stream.map { case CudaStream0(_, s) => convert(s) },
          args.map(convert(_)) getOrElse Nil,
          convertEmbedGiven(given),
          convertEmbedYields(yields),
        )(blame(expr))
    }

  def convert(implicit exprList: ExpressionListContext): Seq[Expr[G]] =
    exprList match { case ExpressionList0(initList) => convert(initList) }

  def convert(implicit expr: AnnotatedPrimaryExpressionContext): Expr[G] =
    expr match {
      case AnnotatedPrimaryExpression0(pre, inner, post) =>
        convert(inner) match {
          // A with or then on an atomic update runs inside the atomic, as for
          // a __vercors_atomic__ block
          case u: GpgpuAtomicUpdate[G] =>
            GpgpuAtomicUpdate(
              u.location,
              u.value,
              pre.map(convert(_)).getOrElse(Block(Nil)),
              post.map(convert(_)).getOrElse(Block(Nil)),
            )(u.blame)(u.o)
          case e => convertEmbedWith(pre, convertEmbedThen(post, e))
        }
    }

  // Do not support more than 1 literal or expression
  def convert(implicit expr: PrimaryExpressionContext): Expr[G] =
    expr match {
      case PrimaryExpression0(inner) => convert(inner)
      case PrimaryExpression1(literal) => convert(literal)
      case PrimaryExpression2(_) => AmbiguousThis()
      case PrimaryExpression3(_, inner, _) =>
        convert(inner) match {
          case Seq(i) => i
          case _ => ??(expr)
        }
      case PrimaryExpression4(inner) =>
        convert(inner) match {
          // A value parameter of the template being instantiated
          case CPPTypedefName(name, Seq())
              if valueSubstitution.contains(name) =>
            c_const[G](valueSubstitution(name))(origin(expr))
          // f<8, int>: a call of an instance of the function template f
          case CPPTypedefName(name, args)
              if args.nonEmpty && templates.contains(name) =>
            CPPLocal(instantiate(name, args, inner), Nil)(blame(expr))(origin(
              expr
            ))
          case CPPTypedefName(name, Seq())
              if currentReferences.contains(name) =>
            DerefPointer(CPPLocal(name, Nil)(blame(expr))(origin(expr)))(blame(
              expr
            ))(origin(expr))
          case CPPTypedefName(name, arg) =>
            CPPLocal(name, arg)(blame(expr))(origin(expr))
          case SYCLClassDefName(name, arg) =>
            CPPLocal("sycl::" + name, arg)(blame(expr))(origin(expr))
          case _ => ??(expr)
        }
      case PrimaryExpression5(lambda) => convert(lambda)
      case PrimaryExpression6(_, _, location, _, value, _) =>
        GpgpuAtomicUpdate(
          convert(location),
          convert(value),
          Block(Nil),
          Block(Nil),
        )(blame(expr))
    }

  // Do not support extended chars and strings and user-defined literals
  def convert(implicit literal: LiteralContext): Expr[G] =
    literal match {
      case Literal0(intLit) => parseInt(intLit).getOrElse(??(literal))
      case Literal1(charLit) => parseChar(charLit).getOrElse(??(literal))
      case Literal2(floatLit) => parseFloat(floatLit).getOrElse(??(literal))
      case Literal3(strLits) =>
        val parts = strLits.map(parseString(_).getOrElse(??(literal)))
        StringValue(parts.map { case StringValue(s) => s }.mkString)
      case Literal4(value) => BooleanValue(value == "true")
      case Literal5(_) => Null()
      case Literal6(_) => ??(literal)
    }

  def convert(implicit idExpr: IdExpressionContext): CPPTypeSpecifier[G] =
    idExpr match {
      case IdExpression0(id) => convert(id)
      case IdExpression1(id) => convert(id)
    }

  def parseFloat(numFlag: String)(implicit o: Origin): Option[Expr[G]] = {
    try {
      Some(numFlag.last match {
        case 'f' | 'F' =>
          FloatValue(BigDecimal(numFlag.init), TFloats.C_ieee754_32bit)
        case 'l' | 'L' =>
          FloatValue(BigDecimal(numFlag.init), TFloats.C_ieee754_64bit)
        case _ => FloatValue(BigDecimal(numFlag), TFloats.C_ieee754_32bit)
      })
    } catch { case _: NumberFormatException => None }
  }

  def parseInt(i: String)(implicit o: Origin): Option[Expr[G]] = {
    // Digit separators (1'000) and suffixes (u, l, ul, ll, ...) do not change
    // the value
    val suffix = "[uUlL]+$".r.findFirstIn(i).getOrElse("").toLowerCase
    val digits = i.replace("'", "").replaceAll("[uUlL]+$", "")
    val value =
      try {
        if (digits.startsWith("0x") || digits.startsWith("0X"))
          BigInt(digits.substring(2), 16)
        else if (digits.startsWith("0b") || digits.startsWith("0B"))
          BigInt(digits.substring(2), 2)
        else if (digits.length > 1 && digits.startsWith("0"))
          BigInt(digits.substring(1), 8)
        else
          BigInt(digits)
      } catch { case _: NumberFormatException => return None }
    // The type (LP64): int if the value fits; otherwise unsigned int (only
    // for hexadecimal, octal and binary literals), then long. A u suffix
    // makes it unsigned, l or ll makes it at least long.
    val decimal = !digits.startsWith("0") || digits == "0"
    val unsignedSuffix = suffix.contains("u")
    val longSuffix = suffix.contains("l")
    val (bits, signed) =
      if (!longSuffix && !unsignedSuffix && value.bitLength <= 31)
        (32, true)
      else if (
        !longSuffix && (unsignedSuffix || !decimal) && value.bitLength <= 32
      )
        (32, false)
      else if (!unsignedSuffix && value.bitLength <= 63)
        (64, true)
      else
        (64, false)
    val t = TCInt[G]()
    t.storedBits = TypeSize.Exact(bits)
    t.signed = signed
    Some(CIntegerValue(value, t))
  }

  private def parseChar(value: String)(implicit o: Origin): Option[Expr[G]] = {
    val fixedValue = fixEscapeAndUnicodeChars(value)
    // Only allow characters that fit 1 char in UTF-8, the assumed execution character set
    val pattern = "^'([ -~\n\r])'$".r
    fixedValue match {
      case pattern(char, _*) => Some(CharValue(char.codePointAt(0)))
      case _ => None
    }
  }

  private def parseString(
      value: String
  )(implicit o: Origin): Option[Expr[G]] = {
    val fixedValue = fixEscapeAndUnicodeChars(value)
    val pattern = "^\"((.|\n|\r)*)\"$".r
    fixedValue match {
      case pattern(str, _*) => Some(StringValue(str))
      case _ => None
    }
  }

  // ANTLR separates escape sequences such into separate characters, so '\n' will be '\' and 'n'
  // This function combines them back into 1 character
  private def fixEscapeAndUnicodeChars(str: String): String = {
    var result = str

    val unicodePattern = "\\\\u([0-9a-fA-F]{4})".r
    var patMatchOpt = unicodePattern.findFirstMatchIn(result)
    while (patMatchOpt.isDefined) {
      val patMatch = patMatchOpt.get
      result =
        result.substring(0, patMatch.start) + new String(
          patMatch.group(1).sliding(2, 2).toArray
            .map(Integer.parseInt(_, 16).toByte),
          "UNICODE",
        ) + result.substring(patMatch.end)
      patMatchOpt = unicodePattern.findFirstMatchIn(result)
    }

    val escapePattern = "\\\\(['\"\\\\nrt])".r
    val escapeMap: Map[String, String] = Map(
      "'" -> "'",
      "\"" -> "\"",
      "\\" -> "\\",
      "n" -> "\n",
      "r" -> "\r",
      "t" -> "\t",
    )
    patMatchOpt = escapePattern.findFirstMatchIn(result)
    while (patMatchOpt.isDefined) {
      val patMatch = patMatchOpt.get
      result =
        result.substring(0, patMatch.start) + escapeMap(patMatch.group(1)) +
          result.substring(patMatch.end)
      patMatchOpt = unicodePattern.findFirstMatchIn(result)
    }

    result
  }

  // Not supporting attribute specifiers
  def convert(
      implicit declSpecSeq: DeclSpecifierSeqContext
  ): Seq[CPPDeclarationSpecifier[G]] =
    declSpecSeq match {
      case DeclSpecifierSeq0(declSpec, None) => declSpec.flatMap(convert(_))
      case DeclSpecifierSeq0(_, _) => ??(declSpecSeq)
    }

  // Do not support storage specifiers, function specifiers, friends, typedefs, consts.
  def convert(
      implicit declSpec: DeclSpecifierContext
  ): Seq[CPPDeclarationSpecifier[G]] =
    declSpec match {
      case DeclSpecifier0(StorageClassSpecifier3(_)) => Seq(CPPExtern[G]())
      // `static` on a global or a function only gives it internal linkage. A
      // static local variable keeps its value between calls, which VerCors
      // does not model.
      case DeclSpecifier0(StorageClassSpecifier1(_)) if !inLocalDeclaration =>
        Seq()
      case DeclSpecifier0(StorageClassSpecifier5(_)) => Seq(CPPGpuShared[G]())
      case DeclSpecifier0(StorageClassSpecifier6(_)) if !inLocalDeclaration =>
        Seq(CPPGpuConstant[G]())
      case DeclSpecifier0(_) => ??(declSpec)
      case DeclSpecifier7(_) => Seq(CPPCudaKernel[G]()(blame(declSpec)))
      case DeclSpecifier8(_) => Seq(CPPCudaDeviceFunction[G]())
      case DeclSpecifier9(_) => Seq(CPPCudaHostFunction[G]())
      case DeclSpecifier1(typeSpec) => convert(typeSpec)
      // inline only matters for the compiler
      case DeclSpecifier2(FunctionSpecifier0(_)) => Nil
      case DeclSpecifier2(_) => ??(declSpec)
      case DeclSpecifier3(_) => ??(declSpec)
      case DeclSpecifier4(_) => ??(declSpec)
      case DeclSpecifier5(_) => ??(declSpec)
      case DeclSpecifier6(valEmbedModifier) =>
        withModifiers(
          valEmbedModifier,
          m => {
            val pure =
              if (m.consume(m.pure))
                Seq(new CPPPure[G]())
              else
                Nil
            val inline =
              if (m.consume(m.inline))
                Seq(new CPPInline[G]())
              else
                Nil
            if (pure.isEmpty && inline.isEmpty)
              fail(
                m.nodes.head,
                "This modifier cannot be attached to a declaration in C++",
              )
            pure ++ inline
          },
        )
    }

  // Do not support enum or class declarations, such as 'class className { members }' as type specifiers
  def convert(
      implicit typeSpec: TypeSpecifierContext
  ): Seq[CPPTypeSpecifier[G]] =
    typeSpec match {
      case TypeSpecifier0(trailingTypeSpec) => convert(trailingTypeSpec)
      case TypeSpecifier1(classSpec) => Seq(convert(classSpec))
      case TypeSpecifier2(_) => ??(typeSpec)
    }

  // Do not support typeNameSpec
  def convert(
      implicit typeSpec: TrailingTypeSpecifierContext
  ): Seq[CPPTypeSpecifier[G]] =
    typeSpec match {
      case TrailingTypeSpecifier0(simpleTypeSpec) => convert(simpleTypeSpec)
      // `struct P` or `class P`, which is the same as just `P`
      case TrailingTypeSpecifier1(
            ElaboratedTypeSpecifier0(_, None, None, name)
          ) =>
        Seq(CPPTypedefName(convert(name), Seq()))
      case TrailingTypeSpecifier1(_) => ??(typeSpec)
      case TrailingTypeSpecifier2(_) => ??(typeSpec)
      // const only restricts what the program may write, which the compiler
      // checks; for verification it can be ignored
      case TrailingTypeSpecifier3(CvQualifier0(_)) => Seq(CPPConst[G]())
      // volatile restricts the compiler. Permissions already make sure that no
      // other thread changes what is read.
      case TrailingTypeSpecifier3(CvQualifier1(_)) => Nil
      case TrailingTypeSpecifier3(CvQualifier2(qual)) => Seq(convert(qual))
      case TrailingTypeSpecifier3(_) => ??(typeSpec)
    }

  // Do not support types: template, char16_t, char32_t, wchar_t, auto, decltype(), and combination of namespace and typename
  def convert(
      implicit typeSpec: SimpleTypeSpecifierContext
  ): Seq[CPPTypeSpecifier[G]] =
    typeSpec match {
      case SimpleTypeSpecifier0(None, typeName) =>
        convert(typeName) match {
          // A type parameter of the template being instantiated
          case CPPTypedefName(name, Seq()) if typeSubstitution.contains(name) =>
            typeSubstitution(name)
          case CPPTypedefName(name, Seq()) if typeNames.contains(name) =>
            typeNames(name)
          case other => Seq(other)
        }
      case SimpleTypeSpecifier0(Some(nestedNameSpec), typeName) =>
        convert(typeName) match {
          case CPPTypedefName(name, genericArgs) =>
            convert(nestedNameSpec).nestedName match {
              case s"sycl::$rest" =>
                Seq(SYCLClassDefName(rest + name, genericArgs))
              case other => Seq(CPPTypedefName(other + name, genericArgs))
            }
          case _ => ??(typeSpec)
        }
      case SimpleTypeSpecifier1(_, _, _) => ??(typeSpec)
      // Char
      case SimpleTypeSpecifier2(_) => Seq(new CPPChar[G]())
      // Char16
      case SimpleTypeSpecifier3(_) => ??(typeSpec)
      // Char32
      case SimpleTypeSpecifier4(_) => ??(typeSpec)
      // Wchar
      case SimpleTypeSpecifier5(_) => ??(typeSpec)
      // Bool
      case SimpleTypeSpecifier6(_) => Seq(new CPPBool[G]())
      // Short
      case SimpleTypeSpecifier7(_) => Seq(new CPPShort[G]())
      // Int
      case SimpleTypeSpecifier8(_) => Seq(new CPPInt[G]())
      // Long
      case SimpleTypeSpecifier9(_) => Seq(new CPPLong[G]())
      // Signed
      case SimpleTypeSpecifier10(_) => Seq(new CPPSigned[G]())
      // Signed
      case SimpleTypeSpecifier11(_) => Seq(new CPPUnsigned[G]())
      // Float
      case SimpleTypeSpecifier12(_) =>
        Seq(CPPSpecificationType(TFloats.C_ieee754_32bit))
      // Double
      case SimpleTypeSpecifier13(_) =>
        Seq(CPPSpecificationType(TFloats.C_ieee754_64bit))
      // Void
      case SimpleTypeSpecifier14(_) => Seq(new CPPVoid[G]())
      // Auto
      case SimpleTypeSpecifier15(_) => ??(typeSpec)
      case SimpleTypeSpecifier16(valType) =>
        Seq(CPPSpecificationType(convert(valType)))
      case SimpleTypeSpecifier17(_) => ??(typeSpec)
    }

  // Do not support template or decltypes, or a typename as identifier in the nestedname
  def convert(
      implicit nestedNameSpec: NestedNameSpecifierContext
  ): CPPTypedefName[G] =
    nestedNameSpec match {
      case NestedNameSpecifier0(theTypeName, sep) =>
        convert(theTypeName) match {
          case name @ CPPTypedefName(_, Seq()) => name.appendName(sep)
          case _ => ??(theTypeName)
        }
      case NestedNameSpecifier1(namespaceName, sep) =>
        convert(namespaceName).appendName(sep)
      case NestedNameSpecifier2(_, _) => ??(nestedNameSpec)
      case NestedNameSpecifier3(sep) => CPPTypedefName(sep, Seq())
      case NestedNameSpecifier4(inner, id, sep) =>
        convert(inner) match {
          case name @ CPPTypedefName(_, Seq()) =>
            name.appendName(convert(id)).appendName(sep)
          case _ => ??(inner)
        }
      case NestedNameSpecifier5(_, _, _, _) => ??(nestedNameSpec)
    }

  def convert(implicit namespaceName: NamespaceNameContext): CPPTypedefName[G] =
    namespaceName match {
      case NamespaceName0(OriginalNamespaceName0(id)) =>
        CPPTypedefName(convert(id), Seq())
      case NamespaceName1(NamespaceAlias0(id)) =>
        CPPTypedefName(convert(id), Seq())
    }

  // Do not support enum-names and typedef-names
  def convert(implicit theTypeName: TheTypeNameContext): CPPTypeSpecifier[G] =
    theTypeName match {
      case TheTypeName0(simpleTemplateId) => convert(simpleTemplateId)
      case TheTypeName1(className) => convert(className)
      case TheTypeName2(_) => ??(theTypeName)
      case TheTypeName3(_) => ??(theTypeName)
    }

  // Do not support template-names
  def convert(implicit className: ClassNameContext): CPPTypedefName[G] =
    className match {
      case ClassName0(name) => CPPTypedefName(convert(name), Seq())
      case ClassName1(_) => ??(className)
    }

  def convert(implicit templateId: TemplateIdContext): CPPTypeSpecifier[G] =
    templateId match {
      case TemplateId0(simpleTemplateId) => convert(simpleTemplateId)
      case _: TemplateId1Context => ??(templateId)
    }

  def convert(
      implicit simpleTemplateId: SimpleTemplateIdContext
  ): CPPTypeSpecifier[G] =
    simpleTemplateId match {
      case SimpleTemplateId0(name, _, arg, _) =>
        CPPTypedefName(convert(name), Seq(convert(arg)))
      case SimpleTemplateId1(name, _, Some(args), _) =>
        CPPTypedefName(convert(name), convert(args))
      case SimpleTemplateId1(name, _, None, _) =>
        CPPTypedefName(convert(name), Seq())
    }

  def convert(
      implicit templateArgumentList: TemplateArgumentListContext
  ): Seq[CPPExprOrTypeSpecifier[G]] =
    templateArgumentList match {
      case TemplateArgumentList0(arg, None, _, argList) =>
        Seq(convert(arg)) ++ convert(argList)
      case TemplateArgumentList0(_, _, _, _) => ??(templateArgumentList)
      case TemplateArgumentList1(arg, None) => Seq(convert(arg))
      case TemplateArgumentList1(_, _) => ??(templateArgumentList)
    }

  // Only support constantExpression
  def convert(
      implicit templateArgument: TemplateArgumentContext
  ): CPPExprOrTypeSpecifier[G] =
    templateArgument match {
      case TemplateArgument0(theTypeId) =>
        convert(theTypeId) match {
          // Only support one typeSpec
          case Seq(typeSpec) => CPPExprOrTypeSpecifier(None, Some(typeSpec))
          // A type of several words, such as unsigned char, as an argument of
          // a function template: see instantiate
          case specs =>
            val types = specs.collect { case t: CPPTypeSpecifier[G] => t }
            if (types.size != specs.size)
              ??(templateArgument)
            val name = types.map(_.toString).mkString("_")
              .replaceAll("[^A-Za-z0-9_]", "_")
            longTypeArguments(name) = types
            CPPExprOrTypeSpecifier(None, Some(CPPTypedefName(name, Nil)))
        }
      case TemplateArgument1(constantExpr) =>
        CPPExprOrTypeSpecifier(Some(convert(constantExpr)), None)
      case TemplateArgument2(_) => ??(templateArgument)
    }

  def convert(implicit templateName: TemplateNameContext): String =
    templateName match { case TemplateName0(identifier) => convert(identifier) }

  // Do not support abstractDeclarator
  /** A type in a cast or sizeof, e.g. `float*`. */
  def convertType(implicit theTypeId: TheTypeIdContext): Type[G] =
    theTypeId match {
      case TheTypeId0(specs, None) => CPPPrimitiveType(convert(specs))
      case TheTypeId0(
            specs,
            Some(AbstractDeclarator0(PointerAbstractDeclarator1(ops))),
          ) =>
        ops.foldLeft[Type[G]](CPPPrimitiveType(convert(specs))) {
          case (
                t,
                PointerOperatorWithDoubleStar0(
                  PointerOperator2(None, _, None, None)
                ),
              ) =>
            TPointer(t, None)
          // `**` is lexed as one token
          case (t, PointerOperatorWithDoubleStar1(None, _, None, None)) =>
            TPointer(TPointer(t, None), None)
          case (_, op) => ??(op)
        }
      case _ => ??(theTypeId)
    }

  def convert(implicit theTypeId: TheTypeIdContext): Seq[CPPTypeSpecifier[G]] =
    theTypeId match {
      case TheTypeId0(typeSpecSeq, None) => convert(typeSpecSeq)
      case TheTypeId0(_, _) => ??(theTypeId)
    }

  // Do not support attributeSpecifierSeq
  def convert(
      implicit typeSpecSeq: TypeSpecifierSeqContext
  ): Seq[CPPTypeSpecifier[G]] =
    typeSpecSeq match {
      case TypeSpecifierSeq0(typeSpecs, None) => typeSpecs.flatMap(convert(_))
      case TypeSpecifierSeq0(_, _) => ??(typeSpecSeq)
    }

  // Do not support trailing return types
  def convert(implicit inits: MemInitializerListContext): Seq[Expr[G]] =
    inits match {
      case MemInitializerList0(init) => Seq(convert(init))
      case MemInitializerList1(init, _, last) => convert(init) :+ convert(last)
    }

  def convert(implicit init: MemInitializerContext): Expr[G] =
    init match {
      // The member name may be parsed as a type name
      case MemInitializer0(id, _, Some(args), _) =>
        convert(args) match {
          case Seq(value) =>
            PreAssignExpression(CPPLocal(id.getText, Nil)(blame(init)), value)(
              blame(init)
            )
          case _ => ??(init)
        }
      case _ => ??(init)
    }

  // The type of the declaration whose initializers are being converted, for
  // `P p(args)`, which calls the constructor of P
  private var declarationTypeName: Option[String] = None
  // Whether the declaration being converted is in a function body
  private var inLocalDeclaration: Boolean = false

  // Member functions declared (but not defined) in a class, by qualified name
  // `Class::member`, with their access and whether they are a constructor.
  // Their definition comes later, outside of the class.
  private val memberPrototypes: mutable.Map[String, (String, String, Boolean)] =
    mutable.Map()

  private def isFunctionDeclarator(decl: CPPDeclarator[G]): Boolean =
    decl match {
      case _: CPPTypedFunctionDeclarator[G] => true
      case CPPAddressingDeclarator(_, inner) => isFunctionDeclarator(inner)
      case _ => false
    }

  private def renameDeclarator(
      decl: CPPDeclarator[G],
      name: String,
  ): CPPDeclarator[G] =
    decl match {
      case f: CPPTypedFunctionDeclarator[G] =>
        CPPTypedFunctionDeclarator[G](
          f.params,
          f.varargs,
          renameDeclarator(f.inner, name),
        )(f.o)
      case a: CPPAddressingDeclarator[G] =>
        CPPAddressingDeclarator[G](
          a.operators,
          renameDeclarator(a.inner, name),
        )(a.o)
      case n: CPPName[G] => CPPName[G](name)(n.o)
      case other => other
    }

  /** A definition `T C::f(...) { ... }` outside of class C, of a member
    * function that is declared in C, becomes a member function of C, as if it
    * was defined in the class.
    */
  private def asOutOfClassMember(
      f: CPPFunctionDefinition[G]
  ): CPPFunctionDefinition[G] = {
    val declaredName = CPP.nameFromDeclarator(f.declarator)
    // A constructor `C::C(...)` parses as type C with a declarator `::C(...)`
    val (name, specs) =
      (declaredName, f.specs) match {
        case (s"::$member", init :+ CPPTypedefName(className, Nil))
            if memberPrototypes.contains(className + "::" + member) =>
          (className + "::" + member, init)
        case _ => (declaredName, f.specs)
      }
    memberPrototypes.get(name) match {
      case None => f
      case Some((className, access, isConstructor)) =>
        val memberName = name.stripPrefix(className + "::")
        new CPPFunctionDefinition[G](
          f.contract,
          (if (isConstructor)
             specs :+ new CPPVoid[G]()(f.o)
           else
             specs) :+ CPPMemberOf[G](className, access, isConstructor)(f.o),
          renameDeclarator(f.declarator, memberName),
          f.body,
        )(f.blame)(f.o)
    }
  }

  // Member functions found while converting a class definition
  private val pendingMemberFunctions
      : scala.collection.mutable.ArrayBuffer[CPPFunctionDefinition[G]] = scala
    .collection.mutable.ArrayBuffer()

  // Structs and classes with data members. Structs and classes only differ in
  // the default access of their members: public for a struct, private for a class.
  def convert(
      implicit classSpec: ClassSpecifierContext
  ): CPPClassDefinition[G] =
    classSpec match {
      case ClassSpecifier0(
            ClassHead0(key, None, headName, None, None),
            _,
            members,
            _,
          ) =>
        val structName =
          (headName, typeNameOfClass) match {
            case (Some(ClassHeadName0(None, ClassName0(name))), _) =>
              convert(name)
            // typedef struct { ... } P;
            case (None, Some(name)) => name
            case _ => ??(classSpec)
          }
        val isStruct =
          key match {
            case ClassKey0(_) => false
            case ClassKey1(_) => true
          }
        var access =
          if (isStruct)
            "public"
          else
            "private"
        val items = members.toSeq.flatMap { case MemberSpecification0(items) =>
          items
        }
        val fields = items.flatMap {
          case MemberSpecificationItem1(spec, _) =>
            access =
              spec match {
                case AccessSpecifier0(a) => a
                case AccessSpecifier1(a) => a
                case AccessSpecifier2(a) => a
              }
            Nil
          case MemberSpecificationItem0(
                member @ Memberdeclaration0(None, maybeSpecs, Some(decls), _)
              ) =>
            val convertedSpecs = maybeSpecs.toSeq.flatMap(convert(_))
            val className = structName
            // Declarations of member functions, defined outside of the class
            val (functions, dataMembers) = convert(decls)
              .partition(isFunctionDeclarator)
            functions.foreach { d =>
              val memberName = CPP.nameFromDeclarator(d)
              val isConstructor =
                memberName == className &&
                  !convertedSpecs.exists(_.isInstanceOf[CPPTypeSpecifier[G]])
              memberPrototypes(className + "::" + memberName) =
                (className, access, isConstructor)
            }
            if (dataMembers.nonEmpty && maybeSpecs.isEmpty)
              ??(member)
            dataMembers.map(d =>
              new CPPClassField[G](access, convertedSpecs, d)(OriginProvider(
                member
              ))
            )
          case MemberSpecificationItem0(Memberdeclaration1(funcDef)) =>
            val f = convert(funcDef)
            val className = structName
            // A constructor has the name of the class and no return type
            val isConstructor =
              CPP.nameFromDeclarator(f.declarator) == className &&
                !f.specs.exists(_.isInstanceOf[CPPTypeSpecifier[G]])
            pendingMemberFunctions += new CPPFunctionDefinition[G](
              f.contract,
              (if (isConstructor)
                 f.specs :+ new CPPVoid[G]()(OriginProvider(funcDef))
               else
                 f.specs) :+
                CPPMemberOf[G](className, access, isConstructor)(OriginProvider(
                  funcDef
                )),
              f.declarator,
              f.body,
            )(f.blame)(f.o)
            Nil
          case MemberSpecificationItem0(member) => ??(member)
        }
        CPPClassDefinition(structName, isStruct, fields)
      case _ => ??(classSpec)
    }

  def convert(
      implicit decls: MemberDeclaratorListContext
  ): Seq[CPPDeclarator[G]] =
    decls match {
      case MemberDeclaratorList0(d) => Seq(convert(d))
      case MemberDeclaratorList1(init, _, last) =>
        convert(init) :+ convert(last)
    }

  def convert(implicit decl: MemberDeclaratorContext): CPPDeclarator[G] =
    decl match {
      case MemberDeclarator0(declarator) => convert(declarator)
      case _ => ??(decl)
    }

  def convert(implicit declarator: DeclaratorContext): CPPDeclarator[G] =
    declarator match {
      case Declarator0(pointerDeclarator) => convert(pointerDeclarator)
      case Declarator1(_, _, _) => ??(declarator)
    }

  def convert(
      implicit pointerDeclarator: PointerDeclaratorContext
  ): CPPDeclarator[G] =
    pointerDeclarator match {
      case PointerDeclarator0(pointerDeclaratorPrefix, noPointerDeclarator)
          if pointerDeclaratorPrefix.isEmpty =>
        convert(noPointerDeclarator)
      case PointerDeclarator0(pointerDeclaratorPrefix, noPointerDeclarator)
          if pointerDeclaratorPrefix.nonEmpty =>
        val pointers = pointerDeclaratorPrefix.flatMap(convert(_))
        CPPAddressingDeclarator(pointers, convert(noPointerDeclarator))
    }

  // Do not support postfix 'const'
  def convert(
      implicit pointer: PointerDeclaratorPrefixContext
  ): Seq[CPPAddressing[G]] =
    pointer match {
      case PointerDeclaratorPrefix0(pointerOp, None) => convert(pointerOp)
      case PointerDeclaratorPrefix0(_, _) => ??(pointer)
    }

  // Do not support nestedNameSpecifier, attributeSpeciefierSeq, and cvQualifierSeq
  def convert(
      implicit pointerOp: PointerOperatorWithDoubleStarContext
  ): Seq[CPPAddressing[G]] =
    pointerOp match {
      case PointerOperatorWithDoubleStar0(pointerOp) => convert(pointerOp)
      case PointerOperatorWithDoubleStar1(None, _, None, None) =>
        Seq(CPPPointer(), CPPPointer())
      case PointerOperatorWithDoubleStar1(_, _, _, _) => ??(pointerOp)
    }

  // Do not support '&' and '&&' and nestedNameSpecifier, attributeSpeciefierSeq, and cvQualifierSeq
  def convert(
      implicit pointerOp: PointerOperatorContext
  ): Seq[CPPAddressing[G]] =
    pointerOp match {
      case PointerOperator0(_, None) => Seq(CPPReference())
      case PointerOperator0(_, _) => ??(pointerOp)
      case PointerOperator1(_, _) => ??(pointerOp)
      case PointerOperator2(None, _, None, quals)
          if quals.forall(isConstOnly) =>
        Seq(CPPPointer())
      case PointerOperator2(_, _, _, _) => ??(pointerOp)
    }

  // Do not support attributeSpecifierSeq
  def convert(
      noPointerDeclarator: NoPointerDeclaratorContext
  )(implicit o: Origin): CPPDeclarator[G] =
    noPointerDeclarator match {
      case NoPointerDeclarator0(declaratorId, None) => convert(declaratorId)
      case NoPointerDeclarator0(_, _) => ??(noPointerDeclarator)
      case NoPointerDeclarator1(innerDeclarator, paramsAndQuals) =>
        val (params, varargs) = convert(paramsAndQuals)
        CPPTypedFunctionDeclarator[G](params, varargs, convert(innerDeclarator))
      case NoPointerDeclarator2(innerDeclarator, _, None, _, None) =>
        CPPArrayDeclarator(None, convert(innerDeclarator))(blame(
          noPointerDeclarator
        ))
      case NoPointerDeclarator2(innerDeclarator, _, Some(constExpr), _, None) =>
        CPPArrayDeclarator(Some(convert(constExpr)), convert(innerDeclarator))(
          blame(noPointerDeclarator)
        )
      case NoPointerDeclarator2(_, _, _, _, _) => ??(noPointerDeclarator)
      case NoPointerDeclarator3(_, _, _) => ??(noPointerDeclarator)
    }

  def convert(implicit constExpr: ConstantExpressionContext): Expr[G] =
    constExpr match { case ConstantExpression0(condExpr) => convert(condExpr) }

  // Do not support cvQualifier, refqualifier, exceptionSpec and attributeSpec
  def convert(
      implicit paramsAndQuals: ParametersAndQualifiersContext
  ): (Seq[CPPParam[G]], Boolean) =
    paramsAndQuals match {
      // A const member function, `int get() const`, cannot change the object;
      // VerCors checks this through permissions instead
      case ParametersAndQualifiers0(_, None, _, quals, None, None, None)
          if quals.forall(isConstOnly) =>
        (Seq(), false)
      case ParametersAndQualifiers0(
            _,
            Some(paramDeclClause),
            _,
            quals,
            None,
            None,
            None,
          ) if quals.forall(isConstOnly) =>
        convert(paramDeclClause)
      case ParametersAndQualifiers0(_, _, _, _, _, _, _) => ??(paramsAndQuals)
    }

  def convert(
      implicit qual: ValEmbedTypeQualifierContext
  ): CPPTypeSpecifier[G] =
    qual match {
      case ValEmbedTypeQualifier0(_, inner, _) => convert(inner)
      case ValEmbedTypeQualifier1(inner) => convert(inner)
    }

  def convert(implicit qual: ValTypeQualifierContext): CPPTypeSpecifier[G] =
    qual match {
      case ValUnique(_, _, uniqueId, _) => CPPUnique[G](convert(uniqueId))
      case ValUniquePointerField(_, _, _, _, _, _) => ??(qual)
      case ValDevice(_) => CPPDevice[G]()
    }

  private def isConstOnly(quals: CvqualifierseqContext): Boolean =
    quals match {
      case Cvqualifierseq0(qs) =>
        qs.forall {
          case CvQualifier0(_) => true
          case _ => false
        }
    }

  def convert(
      implicit paramDeclClause: ParameterDeclarationClauseContext
  ): (Seq[CPPParam[G]], Boolean) =
    paramDeclClause match {
      // f(void)
      case ParameterDeclarationClause0(params, None)
          if params.getText == "void" =>
        (Seq(), false)
      case ParameterDeclarationClause0(paramDeclList, None) =>
        (convert(paramDeclList), false)
      case ParameterDeclarationClause0(paramDeclList, Some(_)) =>
        (convert(paramDeclList), true)
      case ParameterDeclarationClause1(_) => (Seq(), true)
    }

  def convert(
      implicit paramDeclList: ParameterDeclarationListContext
  ): Seq[CPPParam[G]] =
    paramDeclList match {
      case value: ParameterDeclarationList0Context =>
        // cg::thread_block block: the threads of a block are always the same
        value.parameterDeclaration.asScala.toSeq.filterNot {
          case ParameterDeclaration0(declSpecs, name)
              if isThreadBlockType(declSpecs.getText) =>
            threadBlocks += name.getText
            true
          case _ => false
        }.map(convert(_))
    }

  // only support params in form of 'declSpecifiers declarator'
  def convert(implicit paramDecl: ParameterDeclarationContext): CPPParam[G] =
    paramDecl match {
      case ParameterDeclaration0(declSpecs, declarator) =>
        new CPPParam[G](convert(declSpecs), convert(declarator))
      case ParameterDeclaration1(declSpecs, declarator, _, default) =>
        new CPPParam[G](
          convert(declSpecs),
          convert(declarator),
          Some(convert(default)),
        )
      // A parameter without a name, in the declaration of a function
      case p: ParameterDeclaration2Context
          if p.initializerClause == null && p.declarator == null &&
            p.attributeSpecifierSeq == null &&
            Option(p.abstractDeclarator).forall(_.getText.forall(_ == '*')) =>
        val name = CPPName[G](s"unnamed${p.getStart.getStartIndex}")
        val pointers = Option(p.abstractDeclarator).map(_.getText.length)
          .getOrElse(0)
        new CPPParam[G](
          convert(p.declSpecifierSeq),
          if (pointers == 0)
            name
          else
            CPPAddressingDeclarator(Seq.fill(pointers)(CPPPointer[G]()), name),
        )
      case _: ParameterDeclaration2Context => ??(paramDecl)
    }

  // Do not support if spread operator '...' is used
  def convert(implicit declaratorId: DeclaratoridContext): CPPDeclarator[G] =
    declaratorId match {
      case Declaratorid0(None, idExpr) =>
        convert(idExpr) match {
          case CPPTypedefName(name, Nil) =>
            CPPName(
              instanceName.collect { case (`name`, n) => n }.getOrElse(name)
            )
          case _ => ??(declaratorId)
        }
      case Declaratorid0(_, _) => ??(declaratorId)
    }

  // Do not support operatorFunctionId, conversionFunctionId, literalOperatorId, and things starting with a tilde
  def convert(
      implicit unqualifiedId: UnqualifiedIdContext
  ): CPPTypeSpecifier[G] =
    unqualifiedId match {
      case UnqualifiedId0(templateId) => convert(templateId)
      case UnqualifiedId1(clangppId) =>
        CPPTypedefName(convert(clangppId), Seq())
      case UnqualifiedId2(_) => ??(unqualifiedId)
      case UnqualifiedId3(_) => ??(unqualifiedId)
      case UnqualifiedId4(_) => ??(unqualifiedId)
    }

  // Do not support template
  def convert(implicit qualifiedId: QualifiedIdContext): CPPTypeSpecifier[G] =
    qualifiedId match {
      case QualifiedId0(nestedNameSpec, None, id) =>
        convert(id) match {
          case CPPTypedefName(name, genericArgs) =>
            convert(nestedNameSpec).nestedName match {
              case s"sycl::$rest" => SYCLClassDefName(rest + name, genericArgs)
              case other => CPPTypedefName(other + name, genericArgs)
            }
          case _ => ??(qualifiedId)
        }
      case QualifiedId0(_, _, _) => ??(qualifiedId)
    }

  def convert(implicit id: ClangppIdentifierContext): String =
    id match {
      case ClangppIdentifier0(text) => text
      case ClangppIdentifier1(inner) => convert(inner)
    }

  // Do not support lambdas without a declarator and ignore captures like [=] and [&]
  def convert(
      implicit lambda: LambdaExpressionContext
  ): CPPLambdaDefinition[G] =
    lambda match {
      case LambdaExpression0(
            maybeContract,
            _,
            Some(lambdaDecl),
            compoundStmnt,
          ) =>
        withContract(
          maybeContract,
          contract =>
            CPPLambdaDefinition(
              contract.consumeApplicableContract(blame(lambda)),
              convert(lambdaDecl),
              convert(compoundStmnt),
            )(blame(lambda)),
        )
      case LambdaExpression0(_, _, _, _) => ??(lambda)
    }

  // Do not support Mutable, exceptionSpecification, attributeSpecifierSeq, and trailingReturnType
  // Also do not support declarator with '...'
  def convert(implicit decl: LambdaDeclaratorContext): CPPDeclarator[G] =
    decl match {
      case LambdaDeclarator0(
            _,
            Some(parameterClause),
            _,
            None,
            None,
            None,
            None,
          ) =>
        convert(parameterClause) match {
          case (x, false) => CPPLambdaDeclarator(x)
          case _ => ??(decl)
        }
      case LambdaDeclarator0(_, None, _, None, None, None, None) =>
        CPPLambdaDeclarator(Seq())
      case LambdaDeclarator0(_, _, _, _, _, _, _) => ??(decl)
    }

  def convert(expr: LangExprContext): Expr[G] =
    expr match { case LangExpr0(expr) => convert(expr) }

  def convert(stat: LangStatementContext): Statement[G] =
    stat match { case LangStatement0(stat) => convert(stat) }

  def convert(implicit t: LangTypeContext): Type[G] =
    t match {
      case LangType0(typeSpec, stars) =>
        stars.foldLeft[Type[G]](CPPPrimitiveType(convert(typeSpec)))((t, _) =>
          TPointer(t, None)
        )
    }

  def convert(id: LangIdContext): String =
    id match { case LangId0(id) => convert(id) }

  def convert(implicit n: LangConstIntContext): BigInt =
    n match {
      case LangConstInt0(Literal0(string)) => BigInt(string)
      case LangConstInt0(Literal1(string)) => BigInt(string)
      case LangConstInt0(Literal2(string)) => BigInt(string)
      case x => ??(x)
    }

  def local(ctx: ParserRuleContext, name: String): Expr[G] =
    CPPLocal(name, Seq())(blame(ctx))(origin(ctx))

  def convert(decl: LangGlobalDeclContext): Seq[GlobalDeclaration[G]] =
    decl match { case LangGlobalDecl0(decl) => convert(decl) }

  def convert(decl: LangClassDeclContext): Seq[ClassDeclaration[G]] = Nil

  def withCollector[T](
      collector: ContractCollector[G],
      f: ContractCollector[G] => T,
  ): T = {
    val result = f(collector)
    collector.nodes.headOption match {
      case Some(node) => fail(node, unusedClauseMessage(collector))
      case None => result
    }
  }

  def withContract[T](
      node: Option[ValEmbedContractContext],
      f: ContractCollector[G] => T,
  ): T = {
    val collector = new ContractCollector[G]()
    node.foreach(convert(_, collector))
    withCollector(collector, f)
  }

  def withContract[T](
      node1: Option[ValEmbedContractContext],
      node2: Option[ValEmbedContractContext],
      f: ContractCollector[G] => T,
  ): T = {
    val collector = new ContractCollector[G]()
    node1.foreach(convert(_, collector))
    node2.foreach(convert(_, collector))
    withCollector(collector, f)
  }

  def withContract[T](
      node: Seq[ValContractClauseContext],
      f: ContractCollector[G] => T,
  ): T = {
    val collector = new ContractCollector[G]()
    node.foreach(convert(_, collector))
    withCollector(collector, f)
  }

  def withCollector[T](
      collector: ModifierCollector,
      f: ModifierCollector => T,
  ): T = {
    val result = f(collector)
    collector.nodes.headOption match {
      case Some(node) =>
        fail(node, "This modifier cannot be attached to this declaration")
      case None => result
    }
  }

  def withModifiers[T](
      node: Seq[ValModifierContext],
      f: ModifierCollector => T,
  ): T = {
    val collector = new ModifierCollector()
    node.foreach(convert(_, collector))
    withCollector(collector, f)
  }

  def withModifiers[T](
      node: ValEmbedModifierContext,
      f: ModifierCollector => T,
  ): T = {
    val collector = new ModifierCollector()
    convert(node, collector)
    withCollector(collector, f)
  }

  def convert(
      contract: ValEmbedContractContext,
      collector: ContractCollector[G],
  ): Unit =
    contract match {
      case ValEmbedContract0(blocks) => blocks.foreach(convert(_, collector))
      case ValEmbedContract1(_, _, clauses, _, blocks) =>
        clauses.foreach(convert(_, collector))
        blocks.foreach(convert(_, collector))
        collector.extract_gpu_body +=
          ((contract, CExtractGPUKernelBody()(OriginProvider(contract))))
    }

  def convert(
      contract: ValEmbedContractBlockContext,
      collector: ContractCollector[G],
  ): Unit =
    contract match {
      case ValEmbedContractBlock0(_, clauses, _) =>
        clauses.foreach(convert(_, collector))
      case ValEmbedContractBlock1(clauses) =>
        clauses.foreach(convert(_, collector))
    }

  def convert(
      implicit contract: ValContractClauseContext,
      collector: ContractCollector[G],
  ): Unit =
    contract match {
      case ValContractClause0(_, ids, _) =>
        collector.modifies ++= convert(ids).map((contract, _))
      case ValContractClause1(_, ids, _) =>
        collector.accessible ++= convert(ids).map((contract, _))
      case ValContractClause2(_, exp, _) =>
        collector.requires += ((contract, convert(exp)))
      case ValContractClause3(_, exp, _) =>
        collector.ensures += ((contract, convert(exp)))
      case ValContractClause4(_, t, id, _) =>
        val variable =
          new Variable(convert(t))(origin(contract).sourceName((convert(id))))
        collector.given += ((contract, variable))
      case ValContractClause5(_, t, id, _) =>
        val variable =
          new Variable(convert(t))(origin(contract).sourceName((convert(id))))
        collector.yields += ((contract, variable))
      case ValContractClause6(_, exp, _) =>
        collector.context_everywhere += ((contract, convert(exp)))
      case ValContractClause7(_, exp, _) =>
        collector.requires += ((contract, convert(exp)))
        collector.ensures += ((contract, convert(exp)))
      case ValContractClause8(_, exp, _) =>
        collector.loop_invariant += ((contract, convert(exp)))
      case ValContractClause9(_, exp, _) =>
        collector.kernel_invariant += ((contract, convert(exp)))
      case ValContractClause10(_, _, t, id, _, exp, _) =>
        val variable =
          new Variable(convert(t))(origin(contract).sourceName((convert(id))))
        collector.signals +=
          ((
            contract,
            SignalsClause(variable, convert(exp))(OriginProvider(contract)),
          ))
      case ValContractClause11(_, invariant, _) =>
        collector.lock_invariant += ((contract, convert(invariant)))
      case ValContractClause12(decreases, _) =>
        collector.decreases += ((contract, convert(decreases)))
      case ValContractClause13(_, dim, _) =>
        collector.kernel_dim += ((contract, convert(dim)))
      case ValContractClause14(_, exp, _) =>
        // What holds when the program stops (exit) during this function: a
        // signals clause for a number instead of an exception. See EncodeExit
        val status =
          new Variable[G](CPPPrimitiveType[G](Seq(CPPInt())))(
            origin(contract).sourceName("\\exit_status")
              .where(name = "exit_status")
          )
        collector.signals +=
          ((
            contract,
            SignalsClause(status, convert(exp))(OriginProvider(contract)),
          ))
    }

  def convert(implicit decreases: ValDecreasesContext): DecreasesClause[G] =
    decreases match {
      case ValDecreases0(_, None) => DecreasesClauseNoRecursion()
      case ValDecreases0(_, Some(clause)) => convert(clause)
    }

  def convert(implicit clause: ValDecreasesMeasureContext): DecreasesClause[G] =
    clause match {
      case ValDecreasesMeasure0(_) => DecreasesClauseAssume()
      case ValDecreasesMeasure1(exps) => DecreasesClauseTuple(convert(exps))
    }

  def convert(
      mod: ValEmbedModifierContext,
      collector: ModifierCollector,
  ): Unit =
    mod match {
      case ValEmbedModifier0(_, mod, _) => convert(mod, collector)
      case ValEmbedModifier1(mod) => convert(mod, collector)
    }

  def convert(mod: ValModifierContext, collector: ModifierCollector): Unit =
    mod match {
      case ValModifier0(name) =>
        name match {
          case "pure" => collector.pure += mod
          case "inline" => collector.inline += mod
          case "opaque" => collector.opaque += mod
          case "thread_local" => collector.threadLocal += mod
          case "bip_annotation" =>
            fail(mod, "This modifier is not allowed here.")
        }
      case ValStatic(_) => collector.static += mod
    }

  def convertEmbedWith(
      implicit whiff: Option[ValEmbedWithContext],
      inner: Expr[G],
  ): Expr[G] =
    whiff match {
      case None => inner
      case Some(ValEmbedWith0(_, whiff, _)) => convertWith(whiff, inner)
      case Some(ValEmbedWith1(whiff)) => convertWith(Some(whiff), inner)
    }

  def convertWith(
      implicit whiff: Option[ValWithContext],
      inner: Expr[G],
  ): Expr[G] =
    whiff match {
      case None => inner
      case Some(whiff @ ValWith0(_, stat)) =>
        With(convert(stat), inner)(origin(whiff))
    }

  def convertEmbedThen(
      implicit den: Option[ValEmbedThenContext],
      inner: Expr[G],
  ): Expr[G] =
    den match {
      case None => inner
      case Some(ValEmbedThen0(_, den, _)) => convertThen(den, inner)
      case Some(ValEmbedThen1(den)) => convertThen(Some(den), inner)
    }

  def convertThen(
      implicit den: Option[ValThenContext],
      inner: Expr[G],
  ): Expr[G] =
    den match {
      case None => inner
      case Some(den @ ValThen0(_, stat)) =>
        Then(inner, convert(stat))(origin(den))
    }

  def convert(implicit whiff: ValEmbedWithContext): Statement[G] =
    whiff match {
      case ValEmbedWith0(_, Some(whiff), _) => convert(whiff)
      case ValEmbedWith0(_, None, _) => Block(Nil)
      case ValEmbedWith1(whiff) => convert(whiff)
    }

  def convert(implicit whiff: ValWithContext): Statement[G] =
    whiff match { case ValWith0(_, stat) => convert(stat) }

  def convert(implicit whiff: ValEmbedThenContext): Statement[G] =
    whiff match {
      case ValEmbedThen0(_, Some(whiff), _) => convert(whiff)
      case ValEmbedThen0(_, None, _) => Block(Nil)
      case ValEmbedThen1(whiff) => convert(whiff)
    }

  def convert(implicit whiff: ValThenContext): Statement[G] =
    whiff match { case ValThen0(_, stat) => convert(stat) }

  def convertEmbedGiven(
      implicit given: Option[ValEmbedGivenContext]
  ): Seq[(Ref[G, Variable[G]], Expr[G])] =
    given match {
      case None => Nil
      case Some(ValEmbedGiven0(_, inner, _)) => convertGiven(inner)
      case Some(ValEmbedGiven1(inner)) => convertGiven(Some(inner))
    }

  def convertGiven(
      implicit given: Option[ValGivenContext]
  ): Seq[(Ref[G, Variable[G]], Expr[G])] =
    given match {
      case None => Nil
      case Some(ValGiven0(_, _, mappings, _)) => convert(mappings)
    }

  def convert(
      implicit mappings: ValGivenMappingsContext
  ): Seq[(Ref[G, Variable[G]], Expr[G])] =
    mappings match {
      case ValGivenMappings0(arg, _, v) =>
        Seq((new UnresolvedRef[G, Variable[G]](convert(arg)), convert(v)))
      case ValGivenMappings1(arg, _, v, _, more) =>
        (new UnresolvedRef[G, Variable[G]](convert(arg)), convert(v)) +:
          convert(more)
    }

  def convertEmbedYields(
      implicit given: Option[ValEmbedYieldsContext]
  ): Seq[(Expr[G], Ref[G, Variable[G]])] =
    given match {
      case None => Nil
      case Some(ValEmbedYields0(_, inner, _)) => convertYields(inner)
      case Some(ValEmbedYields1(inner)) => convertYields(Some(inner))
    }

  def convertYields(
      implicit given: Option[ValYieldsContext]
  ): Seq[(Expr[G], Ref[G, Variable[G]])] =
    given match {
      case None => Nil
      case Some(ValYields0(_, _, mappings, _)) => convert(mappings)
    }

  def convert(
      implicit mappings: ValYieldsMappingsContext
  ): Seq[(Expr[G], Ref[G, Variable[G]])] =
    mappings match {
      case ValYieldsMappings0(target, _, res) =>
        Seq((
          local(target, convert(target)),
          new UnresolvedRef[G, Variable[G]](convert(res)),
        ))
      case ValYieldsMappings1(target, _, res, _, more) =>
        (
          local(target, convert(target)),
          new UnresolvedRef[G, Variable[G]](convert(res)),
        ) +: convert(more)
    }

  def convert(implicit exprs: ValExpressionListContext): Seq[Expr[G]] =
    exprs match {
      case ValExpressionList0(expr) => Seq(convert(expr))
      case ValExpressionList1(head, _, tail) => convert(head) +: convert(tail)
    }

  def convert(implicit ids: ValIdListContext): Seq[String] =
    ids match {
      case ValIdList0(id) => Seq(convert(id))
      case ValIdList1(id, _, ids) => convert(id) +: convert(ids)
    }

  def convert(implicit ts: ValTypeListContext): Seq[Type[G]] =
    ts match {
      case ValTypeList0(t) => Seq(convert(t))
      case ValTypeList1(t, _, ts) => convert(t) +: convert(ts)
    }

  def convert(
      implicit root: ParserRuleContext,
      impOp: ValImpOpContext,
      left: Expr[G],
      right: Expr[G],
  ): Expr[G] =
    impOp match {
      case ValImpOp0(_) => Wand(left, right)(origin(impOp))
      case ValImpOp1(_) => Implies(left, right)(origin(impOp))
    }

  def convert(
      implicit root: ParserRuleContext,
      andOp: ValAndOpContext,
      left: Expr[G],
      right: Expr[G],
  ): Expr[G] =
    andOp match { case ValAndOp0(_) => col.Star(left, right)(origin(andOp)) }

  def convert(
      implicit root: ParserRuleContext,
      inOp: ValInOpContext,
      left: Expr[G],
      right: Expr[G],
  ): Expr[G] = inOp match { case ValInOp0(_) => AmbiguousMember(left, right) }

  def convert(
      implicit root: ParserRuleContext,
      mulOp: ValMulOpContext,
      left: Expr[G],
      right: Expr[G],
  ): Expr[G] =
    mulOp match { case ValMulOp0(_) => col.RatDiv(left, right)(blame(mulOp)) }

  def convert(
      implicit root: ParserRuleContext,
      prependOp: ValPrependOpContext,
      left: Expr[G],
      right: Expr[G],
  ): Expr[G] = prependOp match { case ValPrependOp0(_) => Cons(left, right) }

  def convert(
      implicit root: ParserRuleContext,
      postfixOp: ValPostfixContext,
      xs: Expr[G],
  ): Expr[G] =
    postfixOp match {
      case ValPostfix0(_, _, to, _) => Take(xs, convert(to))
      case ValPostfix1(_, from, _, None, _) => Drop(xs, convert(from))
      case ValPostfix1(_, from, _, Some(to), _) =>
        Slice(xs, convert(from), convert(to))
      case ValPostfix2(_, idx, _, v, _) =>
        SeqUpdate(xs, convert(idx), convert(v))
      case ValPostfix3(_, name, _, args, _) =>
        PredicateApplyExpr(CoalesceInstancePredicateApply(
          xs,
          new UnresolvedRef[G, InstancePredicate[G]](convert(name)),
          args.map(convert(_)).getOrElse(Nil),
        ))
    }

  def convert(
      implicit root: ParserRuleContext,
      prefixOp: ValPrefixContext,
      xs: Expr[G],
  ): Expr[G] =
    prefixOp match {
      case ValScale(_, scale, _) => Scale(convert(scale), xs)(blame(prefixOp))
    }

  def convert(implicit block: ValEmbedStatementBlockContext): Statement[G] =
    block match {
      case ValEmbedStatementBlock0(_, stats, _) => Block(stats.map(convert(_)))
      case ValEmbedStatementBlock1(stats) => Block(stats.map(convert(_)))
      // Contract clauses after extract belong to the loop that follows
      case ValEmbedStatementBlock2(_, extract, clauses, _, stat) =>
        val extracted =
          if (clauses.isEmpty)
            convert(stat)
          else
            withContract(
              clauses,
              contract =>
                addLoopContract(
                  block,
                  convert(stat),
                  contract.consumeLoopContract(block),
                ),
            )
        convert(extract, extracted)
      case ValEmbedStatementBlock3(
            _,
            extract,
            _,
            clauses,
            start,
            body,
            _,
            _,
            _,
          ) =>
        val collector = new ContractCollector[G]()
        clauses.foreach(convert(_, collector))
        start match {
          case ValFrameStart0(_, _) =>
          case ValFrameStart1(_, contract, _, _, _) =>
            contract.foreach(convert(_, collector))
        }
        val framed = withCollector(
          collector,
          (contract: ContractCollector[G]) =>
            FramedProof(
              AstBuildHelpers.foldStar(contract.consume(contract.requires)),
              Block(body.map(convert(_))),
              AstBuildHelpers.foldStar(contract.consume(contract.ensures)),
            )(blame(block)),
        )
        extract match {
          case None => framed
          case Some(prefix) => convert(prefix, framed)
        }
    }

  def convert(implicit stat: ValStatementContext): Statement[G] =
    stat match {
      case ValPackage(_, expr, innerStat) =>
        WandPackage(convert(expr), convert(innerStat))(blame(stat))
      case ValApplyWand(_, wand, _) => WandApply(convert(wand))(blame(stat))
      case ValFold(_, predicate, _) =>
        Fold(AmbiguousFoldTarget(convert(predicate)))(blame(stat))
      case ValUnfold(_, predicate, _) =>
        Unfold(AmbiguousFoldTarget(convert(predicate)))(blame(stat))
      case ValOpen(_, _, _) => ??(stat)
      case ValClose(_, _, _) => ??(stat)
      case ValAssert(_, assn, _) => Assert(convert(assn))(blame(stat))
      case ValAssume(_, assn, _) => Assume(convert(assn))
      case ValInhale(_, resource, _) => Inhale(convert(resource))
      case ValExhale(_, resource, _) => Exhale(convert(resource))(blame(stat))
      case ValSuchThat(target, _, constraint, _) =>
        AssignSuchThat(convert(target), convert(constraint))(blame(stat))
      case ValLabel(contract, _, label, _) =>
        withContract(
          contract,
          c =>
            Label(
              new LabelDecl()(origin(stat).sourceName(convert(label))),
              Block(Nil),
              c.consumeLoopContract(stat),
            ),
        )
      case ValRefute(_, assn, _) => Refute(convert(assn))(blame(stat))
      case ValWitness(_, _, _) => ??(stat)
      case ValGhost(_, stat) => convert(stat)
      case ValSend(_, name, _, delta, _, resource, _) =>
        Send(
          new SendDecl()(origin(stat).sourceName(convert(name))),
          convert(delta),
          convert(resource),
        )(blame(stat))
      case ValRecv(_, name, _) =>
        Recv(new UnresolvedRef[G, SendDecl[G]](convert(name)))
      case ValTransfer(_, _, _) => ??(stat)
      case ValCslSubject(_, _, _) =>
        ??(stat) // FIXME PB: csl_subject seems to be used
      case ValSpecIgnoreStart(_, _) => SpecIgnoreEnd()
      case ValSpecIgnoreEnd(_, _) => SpecIgnoreStart()
      case ValActionModel(_, _, model, _, perm, _, after, _, action, _, impl) =>
        ModelDo(
          convert(model),
          convert(perm),
          convert(after),
          convert(action),
          impl match {
            case ValActionImpl0(_) => Block(Nil)
            case ValActionImpl1(inner) => convert(inner)
          },
        )
      case ValAtomic(_, _, invariant, _, body) =>
        ParAtomic(
          Seq(new UnresolvedRef[G, ParInvariantDecl[G]](convert(invariant))),
          convert(body),
        )(blame(stat))
      case ValCommit(_, obj, _) => Commit(convert(obj))(blame(stat))
      case ValExtract(extract, body) => convert(extract, convert(body))
      case ValFrame(_, clauses, body) =>
        withContract(
          clauses,
          contract => {
            FramedProof(
              AstBuildHelpers.foldStar(contract.consume(contract.requires)),
              convert(body),
              AstBuildHelpers.foldStar(contract.consume(contract.ensures)),
            )(blame(stat))
          },
        )
    }

  def convert(
      implicit extract: ValExtractPrefixContext,
      extractedStatement: Statement[G],
  ): Extract[G] =
    extract match {
      case ValExtractPrefix0(_, _, decreases, _) =>
        Extract(extractedStatement, Some(convert(decreases)))(blame(extract))
      case ValExtractPrefix1(_) =>
        Extract(extractedStatement, None)(blame(extract))
    }

  def convert(implicit block: ValBlockContext): Seq[Statement[G]] =
    block match { case ValBlock0(_, stats, _) => stats.map(convert(_)) }

  def convert(implicit arg: ValArgContext): Variable[G] =
    arg match {
      case ValArg0(paramDecl) => {
        val param = convert(paramDecl)
        new Variable(
          CPP.typeOrReturnTypeFromDeclarator(param.specifiers, param.declarator)
        )(origin(arg).sourceName(CPP.nameFromDeclarator(param.declarator)))
      }
    }

  def convert(implicit args: ValArgListContext): Seq[Variable[G]] =
    args match {
      case ValArgList0(arg) => Seq(convert(arg))
      case ValArgList1(arg, _, args) => convert(arg) +: convert(args)
    }

  def convert(
      implicit decl: ValEmbedGlobalDeclarationBlockContext
  ): Seq[GlobalDeclaration[G]] =
    decl match {
      case ValEmbedGlobalDeclarationBlock0(_, globals, _) =>
        globals.flatMap(convert(_))
      case ValEmbedGlobalDeclarationBlock1(globals) =>
        globals.flatMap(convert(_))
    }

  def convert(
      implicit decl: ValGlobalDeclarationContext
  ): Seq[GlobalDeclaration[G]] =
    decl match {
      case ValAxiom(_, name, _, axiom, _) =>
        Seq(new SimplificationRule(convert(axiom))(
          origin(decl).sourceName(convert(name))
        ))
      case ValPredicate(modifiers, _, name, _, args, _, definition) =>
        withModifiers(
          modifiers,
          mods =>
            Seq(
              new Predicate(
                args.map(convert(_)).getOrElse(Nil),
                convert(definition),
                mods.consume(mods.threadLocal),
                mods.consume(mods.inline),
              )(origin(decl).sourceName(
                (currentNamespacePath.reverse :+ convert(name)).mkString("::")
              ))
            ),
        )
      case ValFunction(
            contract,
            modifiers,
            _,
            t,
            name,
            typeArgs,
            _,
            args,
            _,
            definition,
          ) =>
        Seq(withContract(
          contract,
          c =>
            withModifiers(
              modifiers,
              m => {
                val namedOrigin = origin(decl).sourceName(
                  (currentNamespacePath.reverse :+ convert(name)).mkString("::")
                )
                new Function(
                  convert(t),
                  args.map(convert(_)).getOrElse(Nil),
                  typeArgs.map(convert(_)).getOrElse(Nil),
                  convert(definition),
                  c.consumeApplicableContract(blame(decl)),
                  m.consume(m.inline),
                  opaque = m.consume(m.opaque),
                )(blame(decl))(namedOrigin)
              },
            ),
        ))
      case ValModel(_, name, _, decls, _) =>
        Seq(new Model(decls.flatMap(convert(_)))(
          origin(decl).sourceName(convert(name))
        ))
      case ValGhostDecl(_, inner) => convert(inner)
      case ValAdtDecl(_, name, typeArgs, _, decls, _) =>
        Seq(
          new AxiomaticDataType(
            decls.map(convert(_)),
            typeArgs.map(convert(_)).getOrElse(Nil),
          )(origin(decl).sourceName(
            (currentNamespacePath.reverse :+ convert(name)).mkString("::")
          ))
        )
      case ValProverType(_, name, ints, _) =>
        Seq(new ProverType(convert(ints))(origin(decl).sourceName(
          (currentNamespacePath.reverse :+ convert(name)).mkString("::")
        )))
      case ValProverFunction(_, t, name, _, args, _, ints, _) =>
        Seq(
          new ProverFunction(
            convert(ints),
            args.map(convert(_)).getOrElse(Nil),
            convert(t),
          )(origin(decl).sourceName(
            (currentNamespacePath.reverse :+ convert(name)).mkString("::")
          ))
        )
    }

  def convert(
      implicit int: ValProverInterpretationsContext
  ): Seq[(ProverLanguage[G], String)] =
    int match {
      case ValProverInterpretations0(int) => Seq(convert(int))
      case ValProverInterpretations1(int, ints) => convert(int) +: convert(ints)
    }

  def convert(
      implicit int: ValProverInterpretationContext
  ): (ProverLanguage[G], String) =
    int match {
      case ValInterpSmtlib(_, int) => SmtLib()(origin(int)) -> convert(int)
      case ValInterpBoogie(_, int) => Boogie()(origin(int)) -> convert(int)
    }

  def convert(
      implicit decl: ValEmbedClassDeclarationBlockContext
  ): Seq[ClassDeclaration[G]] =
    decl match {
      case ValEmbedClassDeclarationBlock0(_, decls, _) =>
        decls.flatMap(convert(_, x => x))
      case ValEmbedClassDeclarationBlock1(decls) =>
        decls.flatMap(convert(_, x => x))
    }

  def convert[T](
      implicit decl: ValClassDeclarationContext,
      transform: ClassDeclaration[G] => T,
  ): Seq[T] =
    decl match {
      case ValInstancePredicate(modifiers, _, name, _, args, _, definition) =>
        Seq(withModifiers(
          modifiers,
          mods => {
            transform(
              new InstancePredicate(
                args.map(convert(_)).getOrElse(Nil),
                convert(definition),
                mods.consume(mods.threadLocal),
                mods.consume(mods.inline),
              )(origin(decl).sourceName(convert(name)))
            )
          },
        ))
      case ValInstanceFunction(
            contract,
            modifiers,
            _,
            t,
            name,
            typeArgs,
            _,
            args,
            _,
            definition,
          ) =>
        Seq(withContract(
          contract,
          c => {
            withModifiers(
              modifiers,
              m => {
                transform(
                  new InstanceFunction(
                    convert(t),
                    args.map(convert(_)).getOrElse(Nil),
                    typeArgs.map(convert(_)).getOrElse(Nil),
                    convert(definition),
                    c.consumeApplicableContract(blame(decl)),
                    m.consume(m.inline),
                  )(blame(decl))(origin(decl).sourceName(convert(name)))
                )
              },
            )
          },
        ))
      case ValInstanceGhostDecl(_, decl) => convert(decl).map(transform)
    }

  def convert(
      implicit decl: ValModelDeclarationContext
  ): Seq[ModelDeclaration[G]] =
    decl match {
      case ValModelField(t, name, _) =>
        convert(name).map(name => {
          new ModelField(convert(t))(origin(decl).sourceName(name))
        })
      case ValModelProcess(contract, _, name, _, args, _, _, definition, _) =>
        Seq(withContract(
          contract,
          c => {
            new ModelProcess(
              args.map(convert(_)).getOrElse(Nil),
              convert(definition),
              AstBuildHelpers.foldAnd(c.consume(c.requires)),
              AstBuildHelpers.foldAnd(c.consume(c.ensures)),
              c.consume(c.modifies).map(new UnresolvedRef[G, ModelField[G]](_)),
              c.consume(c.accessible)
                .map(new UnresolvedRef[G, ModelField[G]](_)),
            )(blame(decl))(origin(decl).sourceName(convert(name)))
          },
        ))
      case ValModelAction(contract, _, name, _, args, _, _) =>
        Seq(withContract(
          contract,
          c => {
            new ModelAction(
              args.map(convert(_)).getOrElse(Nil),
              AstBuildHelpers.foldAnd(c.consume(c.requires)),
              AstBuildHelpers.foldAnd(c.consume(c.ensures)),
              c.consume(c.modifies).map(new UnresolvedRef[G, ModelField[G]](_)),
              c.consume(c.accessible)
                .map(new UnresolvedRef[G, ModelField[G]](_)),
            )(origin(decl).sourceName(convert(name)))
          },
        ))
    }

  def convert(implicit ts: ValTypeVarsContext): Seq[Variable[G]] =
    ts match {
      case ValTypeVars0(_, names, _) =>
        convert(names).map(name =>
          new Variable(TType(TAnyValue()))(origin(ts).sourceName(name))
        )
    }

  def convert(implicit decl: ValAdtDeclarationContext): ADTDeclaration[G] =
    decl match {
      case ValAdtAxiom(_, ax, _) => new ADTAxiom(convert(ax))
      case ValAdtFunction(_, returnType, name, _, args, _, _) =>
        new ADTFunction(
          args.map(convert(_)).getOrElse(Nil),
          convert(returnType),
        )(origin(decl).sourceName(convert(name)))
    }

  def convert(implicit definition: ValPureDefContext): Option[Expr[G]] =
    definition match {
      case ValPureAbstractBody(_) => None
      case ValPureBody(_, expr, _) =>
        prependNamespace = false
        val result = Some(convert(expr))
        prependNamespace = true
        result
    }

  def convert(implicit definition: ValImpureDefContext): Option[Statement[G]] =
    definition match {
      case ValImpureAbstractBody(_) => None
      case ValImpureBody(statement) => Some(convert(statement))
    }

  def convert(implicit t: ValTypeContext): Type[G] =
    t match {
      case ValPrimaryType(name) =>
        name match {
          case "resource" => TResourceVal()
          case "process" => TProcess()
          case "frac" => TFraction()
          case "zfrac" => TZFraction()
          case "rational" => TRational()
          case "bool" => TBool()
          case "ref" => TRef()
          case "any" => TAnyValue()
          case "nothing" => TNothing()
        }
      case ValSeqType(_, _, element, _) => TSeq(convert(element))
      case ValSetType(_, _, element, _) => TSet(convert(element))
      case ValVectorType(_, _, element, _, size, _) =>
        TVector(convert(size), convert(element))()
      case ValBagType(_, _, element, _) => TBag(convert(element))
      case ValOptionType(_, _, element, _) => TOption(convert(element))
      case ValMapType(_, _, key, _, value, _) =>
        TMap(convert(key), convert(value))
      case ValTupleType(_, _, t1, _, t2, _) =>
        TTuple(Seq(convert(t1), convert(t2)))
      case ValPointerType(_, _, element, _) => TPointer(convert(element), None)
      case ValTypeType(_, _, element, _) => TType(convert(element))
      case ValEitherType(_, _, left, _, right, _) =>
        TEither(convert(left), convert(right))
    }

  def convert(implicit e: ValPrimarySeqContext): Expr[G] =
    e match {
      case ValCardinality(_, xs, _) => Size(convert(xs))
      case ValArrayValues(_, _, a, _, from, _, to, _) =>
        Values(convert(a), convert(from), convert(to))(blame(e))
    }

  def convert(implicit e: ValPrimaryOptionContext): Expr[G] =
    e match { case ValSome(_, _, v, _) => OptSome(convert(v)) }

  def convert(implicit e: ValPrimaryEitherContext): Expr[G] =
    e match {
      case ValLeft(_, _, inner, _) => EitherLeft(convert(inner))
      case ValRight(_, _, inner, _) => EitherRight(convert(inner))
    }

  // valsetcompselectors
  def convert(implicit exprs: ValMapPairsContext): Seq[(Expr[G], Expr[G])] =
    exprs match {
      case ValMapPairs0(k, _, v) => Seq((convert(k), convert(v)))
      case ValMapPairs1(k, _, v, _, tail) =>
        (convert(k), convert(v)) +: convert(tail)
    }

  def convert(implicit e: ValPrimaryCollectionConstructorContext): Expr[G] =
    e match {
      case ValTypedLiteralSeq(_, _, t, _, _, exprs, _) =>
        LiteralSeq(convert(t), exprs.map(convert(_)).getOrElse(Nil))
      case ValTypedLiteralSet(_, _, t, _, _, exprs, _) =>
        LiteralSet(convert(t), exprs.map(convert(_)).getOrElse(Nil))
      case ValTypedLiteralVector(_, _, t, _, _, exprs, _) =>
        LiteralVector(convert(t), exprs.map(convert(_)).getOrElse(Nil))
      case ValSetComprehension(
            _,
            _,
            t,
            _,
            _,
            value,
            _,
            selectors,
            _,
            something,
            _,
          ) =>
        ??(e)
      case ValTypedLiteralBag(_, _, t, _, _, exprs, _) =>
        LiteralBag(convert(t), exprs.map(convert(_)).getOrElse(Nil))
      case ValTypedLiteralMap(_, _, key, _, value, _, _, pairs, _) =>
        LiteralMap(
          convert(key),
          convert(value),
          pairs.map(convert(_)).getOrElse(Nil),
        )
      case ValTypedTuple(_, _, t1, _, t2, _, _, v1, _, v2, _) =>
        LiteralTuple(
          Seq(convert(t1), convert(t2)),
          Seq(convert(v1), convert(v2)),
        )
      case ValLiteralSeq(_, exprs, _) => UntypedLiteralSeq(convert(exprs))
      case ValLiteralSet(_, exprs, _) => UntypedLiteralSet(convert(exprs))
      case ValLiteralBag(_, exprs, _) => UntypedLiteralBag(convert(exprs))
      case ValEmptySeq(_, t, _) => LiteralSeq(convert(t), Nil)
      case ValEmptySet(_, t, _) => LiteralSet(convert(t), Nil)
      case ValEmptyBag(_, t, _) => LiteralBag(convert(t), Nil)
      case ValRange(_, from, _, to, _) => Range(convert(from), convert(to))
      case ValRangeSet(_, from, _, to, _) =>
        RangeSet(convert(from), convert(to))
    }

  def convert(implicit e: ValPrimaryPermissionContext): Expr[G] =
    e match {
      case ValCurPerm(_, _, loc, _) => CurPerm(AmbiguousLocation(convert(loc)))
      case ValPerm(_, _, loc, _, perm, _) =>
        Perm(AmbiguousLocation(convert(loc)), convert(perm))
      case ValValue(_, _, loc, _) => Value(AmbiguousLocation(convert(loc)))
      case ValAutoValue(_, _, loc, _) =>
        AutoValue(AmbiguousLocation(convert(loc)))
      case ValPointsTo(_, _, loc, _, perm, _, v, _) =>
        PointsTo(AmbiguousLocation(convert(loc)), convert(perm), convert(v))
      case ValHPerm(_, _, loc, _, perm, _) =>
        ModelPerm(convert(loc), convert(perm))
      case ValAPerm(_, _, loc, _, perm, _) =>
        ActionPerm(convert(loc), convert(perm))
      case ValArrayPerm(_, _, arr, _, i, _, step, _, count, _, perm, _) => ??(e)
      case ValMatrix(_, _, m, _, dim1, _, dim2, _) =>
        ValidMatrix(convert(m), convert(dim1), convert(dim2))
      case ValArray(_, _, arr, _, dim, _) =>
        ValidArray(convert(arr), convert(dim))
      case ValPointer(_, _, ptr, _, n, _, perm, _) =>
        PermPointer(convert(ptr), convert(n), convert(perm))
      case ValPointerIndex(_, _, ptr, _, idx, _, perm, _) =>
        PermPointerIndex(convert(ptr), convert(idx), convert(perm))
      case ValStreamView(_, _, stream, _, ptr, _) =>
        StreamView(convert(stream), convert(ptr))(blame(e))
      case ValPointerBlock(_, _, ptr, _) => PointerBlock(convert(ptr))(blame(e))
      case ValPointerBlockLength(_, _, ptr, _) =>
        PointerBlockLength(convert(ptr))(blame(e))
      case ValPointerBlockOffset(_, _, ptr, _) =>
        PointerBlockOffset(convert(ptr))(blame(e))
      case ValInitialized(_, _, value, _) => Initialized(convert(value))
      case ValPointerLength(_, _, ptr, _) =>
        PointerLength(convert(ptr))(blame(e))
      case ValPolarityDependent(_, _, onInhale, _, onExhale, _) =>
        PolarityDependent(convert(onInhale), convert(onExhale))
    }

  def convert(implicit v: ValBindingContext): (Variable[G], Seq[Expr[G]]) =
    v match {
      case ValRangeBinding(t, id, _, from, _, to) =>
        val variable =
          new Variable[G](convert(t))(origin(id).sourceName(convert(id)))
        val cond = SeqMember[G](
          Local(variable.ref),
          Range(convert(from), convert(to)),
        )
        (variable, Seq(cond))
      case ValNormalBinding(arg) => (convert(arg), Nil)
    }

  def convert(
      implicit vs: ValBindingsContext
  ): (Seq[Variable[G]], Seq[Expr[G]]) =
    vs match {
      case ValBindings0(binding) =>
        val (v, cs) = convert(binding)
        (Seq(v), cs)
      case ValBindings1(binding, _, bindings) =>
        val (v, cs) = convert(binding)
        val (vs, ds) = convert(bindings)
        (v +: vs, cs ++ ds)
    }

  def convert(implicit e: ValPrimaryBinderContext): Expr[G] =
    e match {
      case ValQuantifier(_, symbol, bindings, _, bodyOrCond, maybeBody, _) =>
        val (variables, bindingConds) = convert(bindings)
        val (bodyConds, body) =
          maybeBody match {
            case Some(ValBinderCont0(_, body)) =>
              (Seq(convert(bodyOrCond)), convert(body))
            case None => (Nil, convert(bodyOrCond))
          }
        val conds = bindingConds ++ bodyConds
        symbol match {
          case ValForallSymb(_) => Forall(variables, Nil, implies(conds, body))
          case ValStarallSymb(_) =>
            Starall(variables, Nil, implies(conds, body))(blame(e))
          case ValExistsSymb(_) =>
            Exists(variables, Nil, foldAnd(conds :+ body))
        }
      case ValLet(_, _, t, id, _, v, _, body, _) =>
        Let(
          new Variable(convert(t))(origin(id).sourceName(convert(id))),
          convert(v),
          convert(body),
        )
      case ValLetSuchThat(_, _, t, id, _, v, _, body, _) =>
        LetSuchThat(
          new Variable(convert(t))(origin(id).sourceName(convert(id))),
          convert(v),
          convert(body),
        )(blame(e))
      case ValForPerm(_, _, bindings, _, loc, _, body, _) =>
        ForPerm(
          convert(bindings),
          AmbiguousLocation(convert(loc))(origin(loc)),
          convert(body),
        )
      case ValForPermWithValue(_, _, _, id, _, body, _) =>
        ForPermWithValue(
          new Variable(TAny())(origin(id).sourceName(convert(id))),
          convert(body),
        )(blame(e))
    }

  def convert(implicit e: ValPrimaryVectorContext): Expr[G] =
    e match {
      case ValSum(_, _, t, id, _, cond, _, body, _) =>
        val binding =
          new Variable(convert(t))(origin(id).sourceName(convert(id)))
        Sum(Seq(binding), convert(cond), convert(body))
      case ValVectorSum(_, _, rng, _, vec, _) =>
        VectorSum(convert(rng), convert(vec))
      case ValVectorCmp(_, _, left, _, right, _) =>
        VectorCompare(convert(left), convert(right))
      case ValVectorRep(_, _, inner, _) => VectorRepeat(convert(inner))
      case ValMatrixSum(_, _, rng, _, mat, _) =>
        MatrixSum(convert(rng), convert(mat))
      case ValMatrixCmp(_, _, left, _, right, _) =>
        MatrixCompare(convert(left), convert(right))
      case ValMatrixRep(_, _, inner, _) => MatrixRepeat(convert(inner))
    }

  def convert(implicit e: ValPrimaryReducibleContext): Expr[G] = ??(e)

  def convert(implicit e: ValPrimaryThreadContext): Expr[G] =
    e match {
      case ValIdle(_, _, thread, _) => IdleToken(convert(thread))
      case ValRunning(_, _, thread, _) => JoinToken(convert(thread))
    }

  def convert(implicit e: ValPrimaryContextContext): Expr[G] =
    e match {
      case ValPrimaryContext0("\\result") => AmbiguousResult()
      case ValPrimaryContext1("\\current_thread") => CurrentThreadId()
      case ValPrimaryContext2("\\ltid") => LocalThreadId()
      case ValPrimaryContext3("\\gtid") => GlobalThreadId()
      case ValPrimaryContext4(_) => local(e, "\\exit_status")
    }

  def convert(implicit e: ValPrimaryContext): Expr[G] =
    e match {
      case ValPrimary0(inner) => convert(inner)
      case ValPrimary1(inner) => convert(inner)
      case ValPrimary2(inner) => convert(inner)
      case ValPrimary3(inner) => convert(inner)
      case ValPrimary4(inner) => convert(inner)
      case ValPrimary5(inner) => convert(inner)
      case ValPrimary6(inner) => convert(inner)
      case ValPrimary7(inner) => convert(inner)
      case ValPrimary8(inner) => convert(inner)
      case ValPrimary9(inner) => convert(inner)
      case ValAny(_) => Any()(blame(e))
      case ValFunctionOf(_, inner, _, names, _) =>
        FunctionOf(
          new UnresolvedRef[G, Variable[G]](convert(inner)),
          convert(names).map(new UnresolvedRef[G, Variable[G]](_)),
        )
      case ValInlinePattern(open, inner, _) =>
        val groupText = open.filter(_.isDigit)
        val group =
          if (groupText.isEmpty)
            0
          else
            groupText.toInt
        // A field of an element of an array: {:p[i].f:} is {:p[i]:}.f, since
        // only the element says which i it is about
        def pattern(elem: Expr[G]): Expr[G] =
          elem match {
            case acc @ CPPClassMethodOrFieldAccess(obj, name)
                if inElement(obj) =>
              CPPClassMethodOrFieldAccess(pattern(obj), name)(acc.blame)(acc.o)
            case other =>
              InlinePattern(other, open.count(_ == '<'), group)(origin(e))
          }
        def inElement(e: Expr[G]): Boolean =
          e match {
            case CPPClassMethodOrFieldAccess(obj, _) => inElement(obj)
            case _: AmbiguousSubscript[G] => true
            case _ => false
          }
        pattern(convert(inner))
      case ValUnfolding(_, predExpr, _, body) =>
        Unfolding(AmbiguousFoldTarget(convert(predExpr)), convert(body))(blame(
          e
        ))
      case ValOld(_, _, expr, _) => Old(convert(expr), at = None)(blame(e))
      case ValOldLabeled(_, _, label, _, _, expr, _) =>
        Old(
          convert(expr),
          at = Some(new UnresolvedRef[G, LabelDecl[G]](convert(label))),
        )(blame(e))
      case ValTypeof(_, _, expr, _) => TypeOf(convert(expr))
      case ValTypeValue(_, _, t, _) => TypeValue(convert(t))
      case ValHeld(_, _, obj, _) => Held(convert(obj))
      case ValCommitted(_, _, obj, _) => Committed(convert(obj))(blame(e))
      case ValIdEscape(text) => local(e, text.substring(1, text.length - 1))
      case ValSharedMemSize(_, _, ptr, _) => SharedMemSize(convert(ptr))
      case ValNdIndex(_, _, firstIndex, _, firstDim, parsePairs, _) =>
        val pairs = parsePairs.map(convert(_))
        val indices = convert(firstIndex) +: pairs.map(_._1)
        val dims = convert(firstDim) +: pairs.map(_._2)
        NdIndex(indices, dims)
      case ValNdLIndex(_, _, indices, _, dims, _) =>
        val allIndices = convert(indices)
        NdPartialIndex(allIndices.init, allIndices.last, convert(dims))
      case ValNdLength(_, _, dims, _) => NdLength(convert(dims))
      case ValEuclideanDiv(_, _, left, _, right, _) =>
        FloorDiv(convert(left), convert(right))(blame(e))
      case ValEuclideanMod(_, _, left, _, right, _) =>
        col.Mod(convert(left), convert(right))(blame(e))
      case ValPow(_, _, left, _, right, _) =>
        SmtlibPow(convert(left), convert(right))
      case ValIsInt(_, _, arg, _) => SmtlibIsInt(convert(arg))
      case ValChoose(_, _, xs, _) => Choose(convert(xs))(blame(e))
      case ValChooseFresh(_, _, xs, _) => ChooseFresh(convert(xs))(blame(e))
    }

  def convert(implicit e: ValExprPairContext): (Expr[G], Expr[G]) =
    e match { case ValExprPair0(_, e1, _, e2) => (convert(e1), convert(e2)) }

  def convert(implicit e: ValExprContext): Expr[G] =
    e match {
      case ValExpr0(inner) => convert(inner)
      case ValExpr1(inner) => convert(inner)
      case ValUnfoldingInPrimary(_, _, predExpr, _, _, body) =>
        Unfolding(AmbiguousFoldTarget(convert(predExpr)), convert(body))(blame(
          e
        ))
    }

  def convert(implicit id: ValIdentifierContext): String =
    id match {
      case ValIdentifier0(inner) => convertText(inner)
      case ValIdentifier1(ValKeywordNonExpr0(text)) => text
      case ValIdentifier2(text) => text.substring(1, text.length - 1)
    }

  def convertText(implicit res: ValKeywordExprContext): String =
    res match {
      case ValNonePerm(_) => "none"
      case ValWrite(_) => "write"
      case ValRead(_) => "read"
      case ValNoneOption(_) => "None"
      case ValEmpty(_) => "empty"
      case ValTrue(_) => "true"
      case ValFalse(_) => "false"
    }

  def convert(implicit res: ValKeywordExprContext): Expr[G] =
    res match {
      case ValNonePerm(_) => NoPerm()
      case ValWrite(_) => WritePerm()
      case ValRead(_) => ReadPerm()
      case ValNoneOption(_) => OptNone()
      case ValEmpty(_) => EmptyProcess()
      case ValTrue(_) => tt
      case ValFalse(_) => ff
    }

  def convert(implicit inv: ValGenericAdtInvocationContext): Expr[G] =
    inv match {
      case ValGenericAdtInvocation0(adt, _, typeArgs, _, _, func, _, args, _) =>
        ADTFunctionInvocation(
          Some((
            new UnresolvedRef[G, AxiomaticDataType[G]](convert(adt)),
            convert(typeArgs),
          )),
          new UnresolvedRef[G, ADTFunction[G]](convert(func)),
          args.map(convert(_)).getOrElse(Nil),
        )
    }

  def evalOrNop(
      implicit expr: Option[OneOrMoreExpressionsContext]
  ): Statement[G] =
    expr match {
      case Some(exprs) =>
        Block(convert(exprs).map(e => Eval(e)(e.o)))(origin(exprs))
      case None =>
        // PB: strictly speaking it would be nice if we can point to the empty range that indicates the absence of a statement here.
        Block(Nil)(DiagnosticOrigin)
    }

  def isSigned(t: Type[G]): Boolean =
    t match {
      case t: BitwiseType[G] => t.signed
      case _ => true
    }
}
