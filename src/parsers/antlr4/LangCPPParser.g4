/*******************************************************************************
 * The MIT License (MIT)
 *
 * Copyright (c) 2015 Camilo Sanchez (Camiloasc1) 2020 Martin Mirchev (Marti2203)
 *
 * Permission is hereby granted, free of charge, to any person obtaining a copy of this software and
 * associated documentation files (the "Software"), to deal in the Software without restriction,
 * including without limitation the rights to use, copy, modify, merge, publish, distribute,
 * sublicense, and/or sell copies of the Software, and to permit persons to whom the Software is
 * furnished to do so, subject to the following conditions:
 *
 * The above copyright notice and this permission notice shall be included in all copies or
 * substantial portions of the Software.
 *
 * THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND, EXPRESS OR IMPLIED, INCLUDING BUT
 * NOT LIMITED TO THE WARRANTIES OF MERCHANTABILITY, FITNESS FOR A PARTICULAR PURPOSE AND
 * NONINFRINGEMENT. IN NO EVENT SHALL THE AUTHORS OR COPYRIGHT HOLDERS BE LIABLE FOR ANY CLAIM,
 * DAMAGES OR OTHER LIABILITY, WHETHER IN AN ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING FROM,
 * OUT OF OR IN CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER DEALINGS IN THE SOFTWARE.
 * ****************************************************************************
 */

// Grammar for C++ 14
parser grammar LangCPPParser;

// Root
translationUnit: declarationseq? EOF;

// Identifiers
clangppIdentifier:
    Identifier
    | valIdentifier;

// Expressions
primaryExpression:
    valExpr
	| literal // EW: Changed to match only one literal to prevent parsing errors
	| This
	| LeftParen oneOrMoreExpressions RightParen
	| idExpression
	| lambdaExpression
	// Atomic update of location (first) to value (second), returns the old value
	| GPGPU_ATOMIC_UPDATE LeftParen expression Comma expression RightParen;

annotatedPrimaryExpression: valEmbedWith? primaryExpression valEmbedThen?;

idExpression: unqualifiedId | qualifiedId;

unqualifiedId:
	templateId
	| clangppIdentifier
	| operatorFunctionId
	| conversionFunctionId
	| literalOperatorId
	| Tilde (className | decltypeSpecifier);

qualifiedId: nestedNameSpecifier Template? unqualifiedId;

nestedNameSpecifier:
	theTypeName Doublecolon
	| namespaceName Doublecolon
	| decltypeSpecifier Doublecolon
	| Doublecolon
	| nestedNameSpecifier clangppIdentifier Doublecolon
	| nestedNameSpecifier Template? simpleTemplateId Doublecolon;

lambdaExpression:
	valEmbedContract? lambdaIntroducer lambdaDeclarator? compoundStatement;

lambdaIntroducer: LeftBracket lambdaCapture? RightBracket;

lambdaCapture:
	captureList
	| captureDefault (Comma captureList)?;

captureDefault: And | Assign;

captureList: capture (Comma capture)* Ellipsis?;

capture: simpleCapture | initcapture;

simpleCapture: And? clangppIdentifier | This;

initcapture: And? clangppIdentifier initializer;

lambdaDeclarator:
	LeftParen parameterDeclarationClause? RightParen Mutable? exceptionSpecification?
		attributeSpecifierSeq? trailingReturnType?;

postfixExpression:
	annotatedPrimaryExpression
	| postfixExpression LeftBracket oneOrMoreExpressions RightBracket
	| postfixExpression LeftBracket bracedInitList RightBracket
	| postfixExpression LeftParen expressionList? RightParen valEmbedGiven? valEmbedYields?
	| postfixExpression Dot Template? idExpression
	| postfixExpression Dot pseudoDestructorName
	| postfixExpression Arrow Template? idExpression
	| postfixExpression Arrow pseudoDestructorName
	| postfixExpression PlusPlus
	| postfixExpression MinusMinus
	| postfixExpression specPostfix
	| simpleTypeSpecifier LeftParen expressionList? RightParen valEmbedGiven? valEmbedYields?
	| simpleTypeSpecifier bracedInitList
	| typeNameSpecifier LeftParen expressionList? RightParen valEmbedGiven? valEmbedYields?
	| typeNameSpecifier bracedInitList
	| (
		Dynamic_cast
		| Static_cast
		| Reinterpret_cast
		| Const_cast
	) Less theTypeId Greater LeftParen oneOrMoreExpressions RightParen
	| typeIdOfTheTypeId LeftParen (oneOrMoreExpressions | theTypeId) RightParen
	| postfixExpression cudaExecConfig LeftParen expressionList? RightParen valEmbedGiven? valEmbedYields?;

// CUDA kernel launch configuration: <<<grid, block[, sharedMemBytes[, stream]]>>>
cudaExecConfig:
	GPGPU_CUDA_OPEN_EXEC_CONFIG expression Comma expression cudaSharedMemBytes? cudaStream? GPGPU_CUDA_CLOSE_EXEC_CONFIG;

cudaSharedMemBytes: Comma expression;

cudaStream: Comma expression;

specPostfix: {specLevel>0}? valPostfix;

/*
 add a middle layer to eliminate duplicated function declarations
 */

typeIdOfTheTypeId: Typeid_;

expressionList: initializerList;

pseudoDestructorName:
	nestedNameSpecifier? (theTypeName Doublecolon)? Tilde theTypeName
	| nestedNameSpecifier Template simpleTemplateId Doublecolon Tilde theTypeName
	| Tilde decltypeSpecifier;

// unaryOperator comes first: `*(p + 1)` is ambiguous with a call of the
// specification value `*` (see valPrimary), and ANTLR picks the first
// alternative.
unaryExpression:
	unaryOperator unaryExpression
	| postfixExpression
	| PlusPlus unaryExpression
	| MinusMinus unaryExpression
	// First: `sizeof(T) * n` is not the size of a cast
	| Sizeof LeftParen theTypeId RightParen
	| Sizeof unaryExpression
	| Alignof LeftParen theTypeId RightParen
	| noExceptExpression
	| newExpression
	| deleteExpression
	| specPrefix unaryExpression
	| Sizeof Ellipsis LeftParen clangppIdentifier RightParen;

specPrefix: {specLevel>0}? valPrefix;

unaryOperator: And | Star | Plus | Minus | Tilde | Not | NotWord;

newExpression:
	Doublecolon? New newPlacement? newTypePtr newInitializer? valEmbedGiven? valEmbedYields?;

newPlacement: LeftParen expressionList RightParen;

newTypePtr:
    newTypeId
	| LeftParen theTypeId RightParen;

newTypeId: typeSpecifierSeq newDeclarator?;

newDeclarator:
	pointerOperator newDeclarator?
	| noPointerNewDeclarator;

noPointerNewDeclarator:
	LeftBracket oneOrMoreExpressions RightBracket attributeSpecifierSeq?
	| noPointerNewDeclarator LeftBracket constantExpression RightBracket attributeSpecifierSeq?;

newInitializer:
	LeftParen expressionList? RightParen
	| bracedInitList;

deleteExpression:
	Doublecolon? Delete (LeftBracket RightBracket)? castExpression;

noExceptExpression: Noexcept LeftParen oneOrMoreExpressions RightParen;

castExpression:
	unaryExpression
	| LeftParen theTypeId RightParen castExpression;

pointerMemberExpression:
    prependExpression
	| pointerMemberExpression DotStar prependExpression
	| pointerMemberExpression ArrowStar prependExpression;

// The expression rules below are left-factored (`a tail?` instead of
// `a | a op b`): with two alternatives that share a prefix, ANTLR must scan the
// entire shared prefix (e.g. a whole lambda expression) at every level to pick
// an alternative, which made parsing SYCL/C++ code very slow.
prependExpression:
		castExpression
    | castExpression prependOp prependExpression;

prependOp: {specLevel>0}? valPrependOp;

multiplicativeExpression:
    pointerMemberExpression
	| multiplicativeExpression multiplicativeOp pointerMemberExpression;

multiplicativeOp:
    Star
    | Div
    | Mod
    | {specLevel>0}? valMulOp;

additiveExpression:
    multiplicativeExpression
	| additiveExpression Plus multiplicativeExpression
	| additiveExpression Minus multiplicativeExpression;

shiftExpression:
	additiveExpression
	| shiftExpression Less Less additiveExpression
	| shiftExpression Greater Greater additiveExpression;

relationalExpression:
    shiftExpression
    | relationalExpression relationalOp shiftExpression;

relationalOp:
    (Less | Greater | LessEqual | GreaterEqual)
    |   {specLevel>0}? valInOp;

equalityExpression:
	relationalExpression
	| equalityExpression Equal relationalExpression
	| equalityExpression NotEqual relationalExpression;

andExpression:
    equalityExpression
    | andExpression And equalityExpression;

exclusiveOrExpression:
    andExpression
    | exclusiveOrExpression Caret andExpression;

inclusiveOrExpression:
    exclusiveOrExpression
    | inclusiveOrExpression Or exclusiveOrExpression;

logicalAndExpression:
    inclusiveOrExpression
    | logicalAndExpression logicalAndOp inclusiveOrExpression;

logicalAndOp:
    AndAnd
    | {specLevel>0}? valAndOp;

logicalOrExpression:
	logicalAndExpression
	| logicalOrExpression OrOr logicalAndExpression;

implicationExpression:
    logicalOrExpression implicationExpressionTail?;

implicationExpressionTail: implicationOp implicationExpression;

implicationOp: {specLevel>0}? valImpOp;

conditionalExpression:
    implicationExpression conditionalExpressionTail?;

conditionalExpressionTail: Question oneOrMoreExpressions Colon expression;

assignmentExpression:
  valEmbedWith? pointerMemberExpression assignmentOperator initializerClause valEmbedThen?;

assignmentOperator:
	Assign
	| StarAssign
	| DivAssign
	| ModAssign
	| PlusAssign
	| MinusAssign
	| RightShiftAssign
	| LeftShiftAssign
	| AndAssign
	| XorAssign
	| OrAssign;

oneOrMoreExpressions:
  expression Comma oneOrMoreExpressions
  | expression;

expression:
  valEmbedWith? conditionalExpression valEmbedThen?
  | assignmentExpression
  | throwExpression;

constantExpression: conditionalExpression;

// Statements
statement:
  {!startsWithClassName()}? attributeSpecifierSeq? statementTwo
  | blockDeclaration
	| labeledStatement;

statementTwo:
    expressionStatement
    | compoundStatement
    | selectionStatement
    | iterationStatement
    | jumpStatement
    | tryBlock
    | valEmbedStatementBlock
    | {specLevel>0}? valStatement
    | gpgpuBarrier
    | gpgpuAtomicBlock;

gpgpuBarrier:
    valEmbedContract? GPGPU_BARRIER LeftParen gpgpuMemFenceList RightParen
    // The barrier of a cooperative group: threadBlock.sync(); or cg::sync(threadBlock);
    | valEmbedContract oneOrMoreExpressions Semi;

gpgpuMemFenceList: gpgpuMemFence | gpgpuMemFenceList Or gpgpuMemFence;

gpgpuMemFence: GPGPU_LOCAL_MEMORY_FENCE | GPGPU_GLOBAL_MEMORY_FENCE | IntegerLiteral;

gpgpuAtomicBlock: valEmbedWith? GPGPU_ATOMIC compoundStatement valEmbedThen?;

labeledStatement:
	attributeSpecifierSeq? clangppIdentifier Colon statement
	| attributeSpecifierSeq? Case constantExpression Colon statement
	| attributeSpecifierSeq? Default Colon statement;

expressionStatement: oneOrMoreExpressions? Semi;

compoundStatement: LeftBrace statementSeq? RightBrace;

statementSeq: statement+;

selectionStatement:
	ifStatement
	| switchStatement;

ifStatement:
	If LeftParen condition RightParen statement Else statement
	| If LeftParen condition RightParen statement;

switchStatement: Switch LeftParen condition RightParen statement;

condition:
	oneOrMoreExpressions
	| attributeSpecifierSeq? declSpecifierSeq declarator (
		Assign initializerClause
		| bracedInitList
	);

iterationStatement:
	valEmbedContract? While LeftParen condition RightParen valEmbedContract? statement
	| valEmbedContract? Do statement While LeftParen oneOrMoreExpressions RightParen Semi
	| valEmbedContract? For LeftParen forInitStatement condition? Semi oneOrMoreExpressions? RightParen valEmbedContract? statement
	| valEmbedContract? For LeftParen forRangeDeclaration Colon forRangeInitializer RightParen valEmbedContract? statement;

forInitStatement: expressionStatement | simpleDeclaration;

forRangeDeclaration:
	attributeSpecifierSeq? declSpecifierSeq declarator;

forRangeInitializer: oneOrMoreExpressions | bracedInitList;

jumpStatement:
	Break Semi
	| Continue Semi
	| Return oneOrMoreExpressions Semi
	| Return bracedInitList Semi
	| Return Semi
	| Goto clangppIdentifier Semi;

// Declarations
declarationseq:
	declaration Semi*
	| declarationseq declaration Semi*;

declaration:
	functionDefinition
	| blockDeclaration
	| templateDeclaration
	| explicitInstantiation
	| explicitSpecialization
	| linkageSpecification
	| namespaceDefinition
	| emptyDeclaration
	| attributeDeclaration
	| valEmbedGlobalDeclarationBlock;

blockDeclaration:
	simpleDeclaration
	| asmDefinition
	| namespaceAliasDefinition
	| usingDeclaration
	| usingDirective
	| staticAssertDeclaration
	| aliasDeclaration
	| opaqueEnumDeclaration;

aliasDeclaration:
	Using clangppIdentifier attributeSpecifierSeq? Assign theTypeId Semi;

simpleDeclaration:
	valEmbedContract? declSpecifierSeq initDeclaratorList? Semi {collectTypedefName($ctx);}
	| valEmbedContract? attributeSpecifierSeq declSpecifierSeq initDeclaratorList Semi;

staticAssertDeclaration:
	Static_assert LeftParen constantExpression Comma StringLiteral RightParen Semi;

emptyDeclaration: Semi;

attributeDeclaration: attributeSpecifierSeq Semi;

declSpecifier:
	storageClassSpecifier
	| typeSpecifier
	| functionSpecifier
	| Friend
	| Typedef
	| Constexpr
	| valEmbedModifier
	| CUDA_KERNEL
	| CUDA_DEVICE_FUNCTION
	| CUDA_HOST_FUNCTION;

declSpecifierSeq: declSpecifier+? attributeSpecifierSeq?;

storageClassSpecifier:
	Register
	| Static
	| Thread_local
	| Extern
	| Mutable
	| GPGPU_LOCAL_MEMORY
	| GPGPU_CONSTANT_MEMORY;

functionSpecifier: Inline | Virtual | Explicit;

typedefName: clangppIdentifier;

typeSpecifier:
	trailingTypeSpecifier
	| classSpecifier
	| enumSpecifier;

trailingTypeSpecifier:
	simpleTypeSpecifier
	| elaboratedTypeSpecifier
	| typeNameSpecifier
	| cvQualifier;

typeSpecifierSeq: typeSpecifier+ attributeSpecifierSeq?;

trailingTypeSpecifierSeq:
	trailingTypeSpecifier+ attributeSpecifierSeq?;

simpleTypeSpecifier:
	nestedNameSpecifier? theTypeName
	| nestedNameSpecifier Template simpleTemplateId
	| Char
	| Char16
	| Char32
	| Wchar
	| Bool
	| Short
	| Int
	| Long
	| Signed
	| Unsigned
	| Float
	| Double
	| Void
	| Auto
	| {specLevel>0}? valType
	| decltypeSpecifier;

theTypeName:
	simpleTemplateId
	| className
	| enumName
	| typedefName;

decltypeSpecifier:
	Decltype LeftParen (oneOrMoreExpressions | Auto) RightParen;

elaboratedTypeSpecifier:
	classKey attributeSpecifierSeq? nestedNameSpecifier? clangppIdentifier
	| classKey simpleTemplateId
	| classKey nestedNameSpecifier Template? simpleTemplateId
	| Enum nestedNameSpecifier? clangppIdentifier;

enumName: clangppIdentifier;

enumSpecifier:
	enumHead LeftBrace (enumeratorList Comma?)? RightBrace;

enumHead:
	enumkey attributeSpecifierSeq? (
		nestedNameSpecifier? clangppIdentifier
	)? enumbase?;

opaqueEnumDeclaration:
	enumkey attributeSpecifierSeq? clangppIdentifier enumbase? Semi;

enumkey: Enum (Class | Struct)?;

enumbase: Colon typeSpecifierSeq;

enumeratorList:
	enumeratorDefinition (Comma enumeratorDefinition)*;

enumeratorDefinition: enumerator (Assign constantExpression)?;

enumerator: clangppIdentifier;

namespaceName: originalNamespaceName | namespaceAlias;

originalNamespaceName: clangppIdentifier;

namespaceDefinition:
	Inline? Namespace clangppIdentifier? LeftBrace declarationseq? RightBrace;

namespaceAlias: clangppIdentifier;

namespaceAliasDefinition:
	Namespace clangppIdentifier Assign qualifiednamespacespecifier Semi;

qualifiednamespacespecifier: nestedNameSpecifier? namespaceName;

usingDeclaration:
	Using ((Typename_? nestedNameSpecifier) | Doublecolon) unqualifiedId Semi;

usingDirective:
	attributeSpecifierSeq? Using Namespace nestedNameSpecifier? namespaceName Semi;

asmDefinition: Asm LeftParen StringLiteral RightParen Semi;

// A contract before `extern "C"` belongs to the function definition after it
linkageSpecification: valEmbedContract? Extern StringLiteral linkageBody;

linkageBody: LeftBrace declarationseq? RightBrace | declaration;

attributeSpecifierSeq: attributeSpecifier+;

attributeSpecifier:
	LeftBracket LeftBracket attributeList? RightBracket RightBracket
	| alignmentspecifier;

alignmentspecifier:
	Alignas LeftParen (theTypeId | constantExpression) Ellipsis? RightParen;

attributeList: attribute (Comma attribute)* Ellipsis?;

attribute: (attributeNamespace Doublecolon)? clangppIdentifier attributeArgumentClause?;

attributeNamespace: clangppIdentifier;

attributeArgumentClause: LeftParen balancedTokenSeq? RightParen;

balancedTokenSeq: balancedtoken+;

balancedtoken:
	LeftParen balancedTokenSeq RightParen
	| LeftBracket balancedTokenSeq RightBracket
	| LeftBrace balancedTokenSeq RightBrace
	| ~(
		LeftParen
		| RightParen
		| LeftBrace
		| RightBrace
		| LeftBracket
		| RightBracket
	)+;

// Declarators
initDeclaratorList:
    initDeclarator
    | initDeclaratorList Comma initDeclarator;

initDeclarator: declarator initializer?;

declarator:
	pointerDeclarator
	| noPointerDeclarator parametersAndQualifiers trailingReturnType;

pointerDeclarator: pointerDeclaratorPrefix* noPointerDeclarator;

pointerDeclaratorPrefix: pointerOperatorWithDoubleStar Const?;

noPointerDeclarator:
	declaratorid attributeSpecifierSeq?
	| noPointerDeclarator parametersAndQualifiers
	| noPointerDeclarator LeftBracket constantExpression? RightBracket attributeSpecifierSeq?
	| LeftParen pointerDeclarator RightParen;

parametersAndQualifiers:
	LeftParen parameterDeclarationClause? RightParen cvqualifierseq? refqualifier?
		exceptionSpecification? attributeSpecifierSeq?;

trailingReturnType:
	Arrow trailingTypeSpecifierSeq abstractDeclarator?;

pointerOperator:
	And attributeSpecifierSeq?
	| AndAnd attributeSpecifierSeq?
	| nestedNameSpecifier? Star attributeSpecifierSeq? cvqualifierseq?;

// ** is tokenized separately as separating conjunction,
// so add special case where ** can be used, which is when
// multiple pointerOperators are allowed to be repeated after each other
pointerOperatorWithDoubleStar:
    pointerOperator
    | nestedNameSpecifier? SEP_CONJ attributeSpecifierSeq? cvqualifierseq?;

cvqualifierseq: cvQualifier+;

cvQualifier: Const | Volatile | valEmbedTypeQualifier;

refqualifier: And | AndAnd;

declaratorid: Ellipsis? idExpression;

theTypeId: typeSpecifierSeq abstractDeclarator?;

abstractDeclarator:
	pointerAbstractDeclarator
	| noPointerAbstractDeclarator? parametersAndQualifiers trailingReturnType
	| abstractPackDeclarator;

pointerAbstractDeclarator:
    pointerOperatorWithDoubleStar* noPointerAbstractDeclarator
    | pointerOperatorWithDoubleStar+;

noPointerAbstractDeclarator:
    (parametersAndQualifiers | LeftParen pointerAbstractDeclarator RightParen) (
        parametersAndQualifiers
        | LeftBracket constantExpression? RightBracket attributeSpecifierSeq?
    )*;

abstractPackDeclarator:
	pointerOperatorWithDoubleStar* noPointerAbstractPackDeclarator;

noPointerAbstractPackDeclarator:
	Ellipsis (
		parametersAndQualifiers
		| LeftBracket constantExpression? RightBracket attributeSpecifierSeq?
	)*;

parameterDeclarationClause:
	parameterDeclarationList parameterDeclarationVarargs?
	| Ellipsis;

parameterDeclarationVarargs: Comma? Ellipsis;

parameterDeclarationList:
	parameterDeclaration (Comma parameterDeclaration)*;

parameterDeclaration:
  declSpecifierSeq declarator
	// A parameter with a default argument: `float epsilon = 0.00001`
	| declSpecifierSeq declarator Assign initializerClause
	| attributeSpecifierSeq? declSpecifierSeq (
		(declarator | abstractDeclarator?) (
			Assign initializerClause
		)?
	);

functionDefinition:
	valEmbedContract? attributeSpecifierSeq? declSpecifierSeq? declarator virtualSpecifierSeq? functionBody;

functionBody:
	constructorInitializer? compoundStatement
	| functionTryBlock
	| Assign (Default | Delete) Semi;

initializer:
	braceOrEqualInitializer
	| LeftParen expressionList RightParen;

braceOrEqualInitializer:
	Assign initializerClause
	| bracedInitList;

// EW: Had to flip the two options to not get parsing errors
initializerClause: bracedInitList | expression;

initializerList:
	initializerClause Ellipsis?
	| initializerList Comma initializerClause Ellipsis?;

bracedInitList:
    LeftBrace RightBrace
    | LeftBrace initializerList RightBrace
    | LeftBrace initializerList Comma RightBrace;

// Classes
className: clangppIdentifier | simpleTemplateId;

classSpecifier:
	classHead LeftBrace memberSpecification? RightBrace {collectClassName($ctx);};

classHead:
	classKey attributeSpecifierSeq? classHeadName? classVirtSpecifier? baseClause?
	| Union attributeSpecifierSeq? classHeadName? classVirtSpecifier?;

classHeadName: nestedNameSpecifier? className;

classVirtSpecifier: Final;

classKey: Class | Struct;

memberSpecification: memberSpecificationItem+;

memberSpecificationItem: memberdeclaration | accessSpecifier Colon;

memberdeclaration:
	attributeSpecifierSeq? declSpecifierSeq? memberDeclaratorList? Semi
	| functionDefinition
	| usingDeclaration
	| staticAssertDeclaration
	| templateDeclaration
	| aliasDeclaration
	| emptyDeclaration;

memberDeclaratorList:
	memberDeclarator
	| memberDeclaratorList Comma memberDeclarator;

memberDeclarator:
	declarator
	| declarator braceOrEqualInitializer
	| declarator virtualSpecifierSeq
	| declarator { this.IsPureSpecifierAllowed() }? pureSpecifier
	| declarator { this.IsPureSpecifierAllowed() }? virtualSpecifierSeq pureSpecifier
    | clangppIdentifier? attributeSpecifierSeq? Colon constantExpression
    ;

virtualSpecifierSeq: virtualSpecifier+;

virtualSpecifier: Override | Final;
/*
 purespecifier: Assign '0'//Conflicts with the lexer ;
 */

pureSpecifier:
    Assign IntegerLiteral;

//Derived classes
baseClause: Colon baseSpecifierList;

baseSpecifierList:
	baseSpecifier Ellipsis? (Comma baseSpecifier Ellipsis?)*;

baseSpecifier:
	attributeSpecifierSeq? (
		baseTypeSpecifier
		| Virtual accessSpecifier? baseTypeSpecifier
		| accessSpecifier Virtual? baseTypeSpecifier
	);

classOrDeclType:
	nestedNameSpecifier? className
	| decltypeSpecifier;

baseTypeSpecifier: classOrDeclType;

accessSpecifier: Private | Protected | Public;

// Special member functions
conversionFunctionId: Operator conversionTypeId;

conversionTypeId: typeSpecifierSeq conversionDeclarator?;

conversionDeclarator: pointerOperator conversionDeclarator?;

constructorInitializer: Colon memInitializerList;

memInitializerList:
	memInitializer
	| memInitializerList Comma memInitializer;

memInitializer:
	meminitializerid LeftParen expressionList? RightParen
	| meminitializerid bracedInitList;

meminitializerid: classOrDeclType | clangppIdentifier;

// Overloading
operatorFunctionId: Operator theOperator;

literalOperatorId:
	Operator (
		StringLiteral clangppIdentifier
		| UserDefinedStringLiteral
	);

// Templates
templateDeclaration:
	Template Less templateparameterList Greater declaration;

templateparameterList:
	templateParameter (Comma templateParameter)*;

templateParameter: typeParameter | parameterDeclaration;

typeParameter:
	(
		(Template Less templateparameterList Greater)? Class
		| Typename_
	) ((Ellipsis? clangppIdentifier?) | (clangppIdentifier? Assign theTypeId)) {collectTypeParameter($ctx);};

simpleTemplateId:
	templateName Less templateArgument Greater
	| templateName Less templateArgumentList? Greater;

templateId:
	simpleTemplateId
	| (operatorFunctionId | literalOperatorId) Less templateArgumentList? Greater;

templateName: clangppIdentifier;

templateArgumentList:
	templateArgument Ellipsis? Comma templateArgumentList
	| templateArgument Ellipsis?;

templateArgument: theTypeId | constantExpression | idExpression;

typeNameSpecifier:
	Typename_ nestedNameSpecifier (
		clangppIdentifier
		| Template? simpleTemplateId
	);

explicitInstantiation: Extern? Template declaration;

explicitSpecialization: Template Less Greater declaration;

// Exception handling
tryBlock: Try compoundStatement handlerSeq;

functionTryBlock:
	Try constructorInitializer? compoundStatement handlerSeq;

handlerSeq: handler+;

handler:
	Catch LeftParen exceptionDeclaration RightParen compoundStatement;

exceptionDeclaration:
	attributeSpecifierSeq? typeSpecifierSeq (
		declarator
		| abstractDeclarator
	)?
	| Ellipsis;

throwExpression: Throw expression?;

exceptionSpecification:
	dynamicExceptionSpecification
	| noeExceptSpecification;

dynamicExceptionSpecification:
	Throw LeftParen typeIdList? RightParen;

typeIdList: theTypeId Ellipsis? (Comma theTypeId Ellipsis?)*;

noeExceptSpecification:
	Noexcept LeftParen constantExpression RightParen
	| Noexcept;

// Preprocessing directives

// Lexer
theOperator:
	New (LeftBracket RightBracket)?
	| Delete (LeftBracket RightBracket)?
	| Plus
	| Minus
	| Star
	| Div
	| Mod
	| Caret
	| And
	| Or
	| Tilde
	| Not
	| NotWord
	| Assign
	| Greater
	| Less
	| GreaterEqual
	| PlusAssign
	| MinusAssign
	| StarAssign
	| ModAssign
	| XorAssign
	| AndAssign
	| OrAssign
	| Less Less
	| Greater Greater
	| RightShiftAssign
	| LeftShiftAssign
	| Equal
	| NotEqual
	| LessEqual
	| AndAnd
	| OrOr
	| PlusPlus
	| MinusMinus
	| Comma
	| ArrowStar
	| Arrow
	| LeftParen RightParen
	| LeftBracket RightBracket;

literal:
	IntegerLiteral
	| CharacterLiteral
	| FloatingLiteral
	// Adjacent string literals are one string: "a" "b" is "ab"
	| StringLiteral+
	| BooleanLiteral
	| PointerLiteral
	| UserDefinedLiteral;

