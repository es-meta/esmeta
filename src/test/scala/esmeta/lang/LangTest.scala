package esmeta.lang

import esmeta.ESMetaTest
import esmeta.spec
import esmeta.ty.*
import esmeta.util.BaseUtils.*
import scala.collection.mutable.{Set as MSet}

/** test for metalangauge */
trait LangTest extends ESMetaTest {
  def category: String = "lang"
}
object LangTest {
  val T = true
  val F = false

  // ---------------------------------------------------------------------------
  // blocks
  // ---------------------------------------------------------------------------
  def toBlockStep(steps: Step*): BlockStep =
    BlockStep(StepBlock(steps.toList.map(SubStep(Nil, _))))
  lazy val subStep = SubStep(Nil, letStep)
  lazy val directiveWithValue = Directive("id", List("x", "y", "z"))
  lazy val directiveWithoutValue = Directive("some-name", Nil)
  lazy val subStepId =
    SubStep(List(directiveWithValue, directiveWithoutValue), letStep)
  lazy val stepBlock = StepBlock(List(subStep, subStepId, subStep))
  lazy val exprBlock = ExprBlock(List(refExpr, refExpr, refExpr))
  lazy val figureBlock = Figure(List("a", "b", "c"))

  // ---------------------------------------------------------------------------
  // algorithm steps
  // ---------------------------------------------------------------------------
  trait StepUpdater { def apply[T <: Step](s: T): T }

  def genStepEnder(punctuation: String): StepUpdater =
    new StepUpdater {
      def apply[T <: Step](s: T): T =
        s.endingChar = punctuation
        s
    }
  lazy val dot = genStepEnder(".")
  lazy val semicolon = genStepEnder(";")

  lazy val letStep = dot(LetStep(x, refExpr))
  lazy val letCopyStep = dot(LetStep(x, copyExpr))
  lazy val letStepSemicolon = semicolon(LetStep(x, refExpr))
  lazy val letStepClosure =
    LetStep(x, AbstractClosureExpression(List(x, x), List(x), blockStep))
  lazy val setStep = dot(SetStep(x, addExpr))
  lazy val setCopyStep = dot(SetStep(x, copyExpr))
  lazy val setAsStep = dot(SetAsStep(x, "specified", "id"))
  lazy val setEvalStateStep = SetEvaluationStateStep(x, x, Nil)
  lazy val setEvalStateArgStep = SetEvaluationStateStep(x, x, List(refExpr))
  lazy val setEvalStateArgsStep =
    SetEvaluationStateStep(x, x, List(refExpr, refExpr))
  lazy val performStep = dot(PerformStep(invokeAOExpr))
  lazy val invokeShorthandStep = dot(
    InvokeShorthandStep(
      "IfAbruptCloseIterator",
      List(refExpr, refExpr),
    ),
  )
  lazy val appendStep = dot(AppendStep(refExpr, access))
  lazy val prependStep = dot(PrependStep(refExpr, access))
  lazy val insertStep = dot(InsertStep(refExpr, access))
  lazy val addStep = dot(AddStep(refExpr, access))
  lazy val replaceStep = dot(ReplaceStep(refExpr, refExpr, access))
  lazy val replaceElementStep = dot(
    ReplaceStep(refExpr, refExpr, access, ReplaceStep.Form.Element),
  )
  import RemoveStep.Target.*
  lazy val removeStep = dot(RemoveStep(Element(refExpr), "from", refExpr))
  lazy val removeFirstStep = dot(
    RemoveStep(First(Some(refExpr)), "from", refExpr),
  )
  lazy val removeLastStep = dot(RemoveStep(Last(None), "of", refExpr))
  lazy val pushCtxtStep = dot(PushContextStep(x))
  lazy val suspendStep = dot(SuspendStep(None, F))
  lazy val suspendRefStep = dot(SuspendStep(Some(x), F))
  lazy val suspendAndRemoveStep = dot(SuspendStep(Some(x), T))
  import RemoveContextStep.RestoreTarget.*
  lazy val removeCtxtStep = dot(RemoveContextStep(x, NoRestore))
  lazy val removeCtxtRestoreTopStep = dot(RemoveContextStep(x, StackTop))
  lazy val removeCtxtRestoreStep = dot(RemoveContextStep(x, Context(x)))
  lazy val assertStep = dot(AssertStep(compCond))
  import IfStep.ElseConfig
  lazy val ifStep = IfStep(exprCond, letStep, None)
  lazy val ifElseInlineStep =
    IfStep(exprCond, letStep, Some(letStep), ElseConfig(F, "else", T))
  lazy val ifElseInlineSemicolonStep =
    IfStep(exprCond, letStepSemicolon, Some(letStep), ElseConfig(F, "else", T))
  lazy val ifOtherwiseInlineStep =
    IfStep(exprCond, letStep, Some(letStep), ElseConfig(F, "otherwise", T))
  lazy val ifOtherwiseInlineNoCommaStep =
    IfStep(exprCond, letStep, Some(letStep), ElseConfig(F, "otherwise", F))
  lazy val ifBlockStep =
    IfStep(exprCond, blockStep, None)
  lazy val ifElseStep =
    IfStep(exprCond, blockStep, Some(blockStep), ElseConfig())
  lazy val ifElseIfStep =
    IfStep(exprCond, blockStep, Some(ifBlockStep), ElseConfig(comma = F))
  lazy val ifElseIfElseStep =
    IfStep(exprCond, blockStep, Some(ifElseStep), ElseConfig(comma = F))
  import RepeatStep.LoopCondition.*
  lazy val repeatStep = RepeatStep(NoCondition, letStep)
  lazy val repeatWhileStep = RepeatStep(While(compCond), blockStep)
  lazy val repeatUntilStep = RepeatStep(Until(compCond), blockStep)
  lazy val forEachStep = ForEachStep(Some(ty), x, refExpr, T, letStep)
  lazy val forEachReverseStep =
    ForEachStep(Some(ty), x, refExpr, F, letStep)
  lazy val forEachStepNoType =
    ForEachStep(None, x, refExpr, T, letStep)
  lazy val forEachIntStep =
    ForEachIntegerStep(x, two, T, six, T, T, letStep)
  lazy val forEachIntNotIncStep =
    ForEachIntegerStep(x, two, F, six, F, T, letStep)
  lazy val forEachIntDescStep =
    ForEachIntegerStep(x, two, T, six, T, F, letStep)
  lazy val forEachAscOPKStep = ForEachOwnPropertyKeyStep(
    x,
    x,
    compCond,
    T,
    ForEachOwnPropertyKeyStepOrder.NumericIndexOrder,
    letStep,
  )
  lazy val forEachDscOPKStep = ForEachOwnPropertyKeyStep(
    x,
    x,
    compCond,
    F,
    ForEachOwnPropertyKeyStepOrder.ChronologicalOrder,
    letStep,
  )
  lazy val forEachParseNodeStep = ForEachParseNodeStep(x, refExpr, letStep)
  lazy val returnStep = dot(ReturnStep(refExpr))
  lazy val throwStep = dot(ThrowStep("ReferenceError"))
  lazy val resumeStep = ResumeStep(x, refExpr, x, x, List(subStep))
  lazy val resumeEvalStep = ResumeEvaluationStep(x, None, None, List(subStep))
  lazy val resumeEvalArgStep =
    ResumeEvaluationStep(x, Some(refExpr), None, List(subStep))
  lazy val resumeEvalParamStep =
    ResumeEvaluationStep(x, None, Some(x, "value"), List(subStep))
  lazy val resumeTopCtxtStep = ResumeTopContextStep()
  lazy val noteStep = NoteStep("At this point, it must be a numeric operation.")
  lazy val blockStep = BlockStep(StepBlock(List(SubStep(Nil, letStep))))
  lazy val yetStep = YetStep(yetExpr)

  // ---------------------------------------------------------------------------
  // special steps rarely used in the spec
  // ---------------------------------------------------------------------------
  lazy val setFieldsWithIntrinsicsStep =
    SetFieldsWithIntrinsicsStep(x, "More description.")
  lazy val performBlockStep = PerformBlockStep(
    StepBlock(List(SubStep(Nil, letStep), SubStep(Nil, setStep))),
    "possibly interleaving parsing and error detection",
  )

  // ---------------------------------------------------------------------------
  // algorithm expressions
  // ---------------------------------------------------------------------------
  lazy val refExpr = ReferenceExpression(x)
  lazy val stringConcatExprOne =
    StringConcatExpression(List(refExpr))
  lazy val stringConcatExprTwo =
    StringConcatExpression(List(refExpr, refExpr))
  lazy val stringConcatExprThree =
    StringConcatExpression(List(refExpr, refExpr, refExpr))
  lazy val listConcatExprOne =
    ListConcatExpression(List(refExpr))
  lazy val listConcatExprTwo =
    ListConcatExpression(List(refExpr, refExpr))
  lazy val listConcatExprThree =
    ListConcatExpression(List(refExpr, refExpr, refExpr))
  lazy val listElementsCopyExpr =
    CopyExpression(refExpr, CopyExpressionForm.ListElements)
  lazy val copyExpr = CopyExpression(refExpr)
  lazy val copyOfListExpr =
    CopyExpression(refExpr, CopyExpressionForm.TheList)
  lazy val copyAccessExpr =
    CopyExpression(ReferenceExpression(Access(x, "Captures")))
  lazy val copyRunningContextExpr =
    CopyExpression(ReferenceExpression(runningExecCtx))
  lazy val recordEmptyExpr =
    RecordExpression(
      "Object",
      Nil,
      RecordExpressionForm.SyntaxLiteral(None),
    )
  lazy val recordExpr =
    RecordExpression(
      "Object",
      List(fieldLit -> refExpr),
      RecordExpressionForm.SyntaxLiteral(None),
    )
  lazy val lengthExpr = LengthExpression(refExpr)
  lazy val substrExpr = SubstringExpression(refExpr, refExpr, None)
  lazy val substrExprTo = SubstringExpression(refExpr, refExpr, Some(refExpr))
  lazy val substrExprIndex = SubstringExpression(refExpr, refExpr, None, true)
  lazy val repeatCopiesExpr =
    RepeatExpression(refExpr, refExpr, RepeatExpressionForm.Copies)
  lazy val repeatConsistingExpr = RepeatExpression(
    HexLiteral(0x0030, true, false, Some("DIGIT ZERO")),
    addExpr,
    RepeatExpressionForm.Consisting,
  )
  lazy val repeatContainingExpr =
    RepeatExpression(refExpr, refExpr, RepeatExpressionForm.Containing)
  lazy val repeatOccurrencesExpr =
    RepeatExpression(refExpr, refExpr, RepeatExpressionForm.Occurrences)
  lazy val repeatTruncatedExpr =
    RepeatExpression(refExpr, refExpr, RepeatExpressionForm.Truncated)
  lazy val codeUnitsSequenceExpr =
    CodeUnitsExpression(refExpr, CodeUnitsExpressionForm.Sequence)
  lazy val codeUnitsElementsExpr =
    CodeUnitsExpression(refExpr, CodeUnitsExpressionForm.Elements)
  lazy val codeUnitsFromListExpr =
    CodeUnitsExpression(refExpr, CodeUnitsExpressionForm.FromList)
  lazy val firstCodeUnitExpr = PartialCodeUnitsExpression(
    refExpr,
    None,
    PartialCodeUnitsExpressionForm.First,
  )
  lazy val lastCodeUnitExpr = PartialCodeUnitsExpression(
    refExpr,
    None,
    PartialCodeUnitsExpressionForm.Last,
  )
  lazy val firstCodeUnitsExpr = PartialCodeUnitsExpression(
    refExpr,
    Some(subExpr),
    PartialCodeUnitsExpressionForm.First,
  )
  lazy val firstTwoCodeUnitsExpr = PartialCodeUnitsExpression(
    refExpr,
    Some(DecimalMathValueLiteral(2)),
    PartialCodeUnitsExpressionForm.First,
  )
  lazy val otherCodeUnitsExpr = PartialCodeUnitsExpression(
    refExpr,
    Some(refExpr),
    PartialCodeUnitsExpressionForm.Other,
  )
  lazy val remainingCodeUnitsExpr = PartialCodeUnitsExpression(
    refExpr,
    Some(refExpr),
    PartialCodeUnitsExpressionForm.Remaining,
  )
  lazy val decimalDigitsExpr = DecimalDigitsExpression(refExpr)
  lazy val firstSuchIndexExpr = FirstSuchIndexExpression(refExpr)
  lazy val radixIntegerExpr = RadixIntegerExpression(refExpr, refExpr)
  lazy val trim = TrimExpression(refExpr, T, T)
  lazy val trimStart = TrimExpression(refExpr, T, F)
  lazy val trimEnd = TrimExpression(refExpr, F, T)
  lazy val numberOfExpr = NumberOfExpression("elements", None, refExpr, None)
  lazy val numberOfBytesExpr = NumberOfExpression("bytes", None, refExpr, None)
  lazy val numberOfListExpr =
    NumberOfExpression("elements", Some("List"), refExpr, None)
  lazy val sourceTextExpr = SourceTextExpression(nt)
  lazy val coveredByExpr = CoveredByExpression(nt, nt)
  lazy val getItemsExpr = GetItemsExpression(nt, refExpr)
  lazy val intrExpr = IntrinsicExpression(intr)
  lazy val invokeAOExpr =
    InvokeAbstractOperationExpression(
      "ToObject",
      List(addExpr, unExpr),
      HtmlTag.None,
    )
  lazy val invokeNumericExpr =
    InvokeNumericMethodExpression(
      "Number",
      "add",
      List(refExpr, refExpr),
    )
  lazy val invokeClosureExpr =
    InvokeAbstractClosureExpression(x, List(refExpr))
  lazy val invokeMethodExpr =
    InvokeMethodExpression(access, List(addExpr, unExpr), HtmlTag.None)
  lazy val invokeSDOExprZero =
    InvokeSyntaxDirectedOperationExpression(
      nt,
      "StringValue",
      Nil,
      None,
      HtmlTag.None,
    )
  lazy val invokeSDOExprSingle =
    InvokeSyntaxDirectedOperationExpression(
      nt,
      "StringValue",
      List(nt),
      None,
      HtmlTag.None,
    )
  lazy val invokeSDOExprMulti =
    InvokeSyntaxDirectedOperationExpression(
      nt,
      "StringValue",
      List(nt, refExpr),
      None,
      HtmlTag.None,
    )
  lazy val invokeSDOExprEval =
    InvokeSyntaxDirectedOperationExpression(
      nt,
      "Evaluation",
      Nil,
      None,
      HtmlTag.None,
    )
  lazy val invokeSDOExprContains =
    InvokeSyntaxDirectedOperationExpression(
      nt,
      "Contains",
      List(refExpr),
      None,
      HtmlTag.None,
    )
  lazy val riaCheckExpr = ReturnIfAbruptExpression(invokeAOExpr, T)
  lazy val riaNoCheckExpr = ReturnIfAbruptExpression(invokeAOExpr, F)
  lazy val emptyListExpr = ListExpression(
    ListExpressionForm.LiteralSyntax(Nil),
  )
  lazy val listExpr = ListExpression(
    ListExpressionForm.LiteralSyntax(List(refExpr, refExpr)),
  )
  lazy val xrefAlgoExpr =
    XRefExpression(XRefExpressionOperator.Definition, "sec-x")
  lazy val xrefSlotsExpr =
    XRefExpression(XRefExpressionOperator.InternalSlots, "sec-x")
  lazy val xrefLenExpr =
    XRefExpression(XRefExpressionOperator.ParamLength, "sec-x")
  lazy val soleExpr = SoleElementExpression(listExpr)
  lazy val codeUnitAtExpr =
    CodeUnitAtExpression(refExpr, refExpr)
  lazy val strValueExpr = StringExpression(refExpr)
  lazy val strExpr = StringExpression(refExpr, false)
  lazy val yetExpr = YetExpression("Not yet supported:", Some(stepBlock))

  // algorithm calcualation expressions
  lazy val minExpr =
    MathFuncExpression(MathFuncExpressionOperator.Min, List(refExpr))
  lazy val addExpr =
    BinaryExpression(refExpr, BinaryExpressionOperator.Add, refExpr)
  lazy val subExpr =
    BinaryExpression(refExpr, BinaryExpressionOperator.Sub, refExpr)
  lazy val mulExpr =
    BinaryExpression(refExpr, BinaryExpressionOperator.Mul, refExpr)
  lazy val expExpr =
    ExponentiationExpression(refExpr, refExpr)
  lazy val unExpr =
    UnaryExpression(UnaryExpressionOperator.Neg, refExpr)
  lazy val parenAddExpr =
    BinaryExpression(refExpr, BinaryExpressionOperator.Mul, addExpr)
  lazy val parenMulExpr =
    UnaryExpression(UnaryExpressionOperator.Neg, mulExpr)
  lazy val parenUnExpr =
    ExponentiationExpression(unExpr, refExpr)
  lazy val addInvokeExpr =
    BinaryExpression(invokeAOExpr, BinaryExpressionOperator.Add, refExpr)
  lazy val mulInvokeExpr =
    BinaryExpression(expExpr, BinaryExpressionOperator.Mul, invokeAOExpr)
  lazy val plusExpr =
    BinaryExpression(
      refExpr,
      BinaryExpressionOperator.Add,
      refExpr,
      BinaryExpressionForm.Textual,
    )
  lazy val timesExpr =
    BinaryExpression(
      refExpr,
      BinaryExpressionOperator.Mul,
      refExpr,
      BinaryExpressionForm.Textual,
    )
  lazy val mulSDOExpr =
    BinaryExpression(invokeSDOExprZero, BinaryExpressionOperator.Mul, refExpr)
  lazy val convInvokeExpr =
    ConversionExpression(
      ConversionExpressionOperator.ToMath,
      addInvokeExpr,
      ConversionExpressionForm.SyntaxLiteral,
    )
  lazy val convToApproxNumberExpr =
    ConversionExpression(
      ConversionExpressionOperator.ToApproxNumber,
      refExpr,
      ConversionExpressionForm.Text("an", "representing"),
    )
  lazy val convToNumberTextExpr =
    ConversionExpression(
      ConversionExpressionOperator.ToNumber,
      codeUnitAtExpr,
      ConversionExpressionForm.Text("the", "of"),
    )
  lazy val convToBigIntTextExpr =
    ConversionExpression(
      ConversionExpressionOperator.ToBigInt,
      codeUnitAtExpr,
      ConversionExpressionForm.Text("the", "of"),
    )
  lazy val convToMathTextExpr =
    ConversionExpression(
      ConversionExpressionOperator.ToMath,
      codeUnitAtExpr,
      ConversionExpressionForm.Text("the", "of"),
    )
  lazy val convToNumberExpr =
    ConversionExpression(
      ConversionExpressionOperator.ToNumber,
      refExpr,
      ConversionExpressionForm.SyntaxLiteral,
    )
  lazy val convToBigIntExpr =
    ConversionExpression(
      ConversionExpressionOperator.ToBigInt,
      refExpr,
      ConversionExpressionForm.SyntaxLiteral,
    )
  lazy val convToMathExpr =
    ConversionExpression(
      ConversionExpressionOperator.ToMath,
      refExpr,
      ConversionExpressionForm.SyntaxLiteral,
    )

  // algorithm mathematical operation expressions
  import MathOpExpressionOperator as MOp
  lazy val negMathExpr = MathOpExpression(MOp.Neg, List(refExpr))
  lazy val sumMathExpr = MathOpExpression(MOp.Add, List(refExpr, refExpr))
  lazy val prodMathExpr = MathOpExpression(MOp.Mul, List(refExpr, refExpr))
  lazy val diffMathExpr = MathOpExpression(MOp.Sub, List(refExpr, refExpr))
  lazy val powMathExpr = MathOpExpression(MOp.Pow, List(refExpr, refExpr))
  lazy val expm1MathExpr = MathOpExpression(MOp.Expm1, List(refExpr))
  lazy val cosMathExpr = MathOpExpression(MOp.Cos, List(refExpr))
  lazy val cbrtMathExpr = MathOpExpression(MOp.Cbrt, List(refExpr))
  lazy val expMathExpr = MathOpExpression(MOp.Exp, List(refExpr))
  lazy val coshMathExpr = MathOpExpression(MOp.Cosh, List(refExpr))
  lazy val sinhMathExpr = MathOpExpression(MOp.Sinh, List(refExpr))
  lazy val tanhMathExpr = MathOpExpression(MOp.Tanh, List(refExpr))
  lazy val acosMathExpr = MathOpExpression(MOp.Acos, List(refExpr))
  lazy val acoshMathExpr = MathOpExpression(MOp.Acosh, List(refExpr))
  lazy val asinhMathExpr = MathOpExpression(MOp.Asinh, List(refExpr))
  lazy val atanhMathExpr = MathOpExpression(MOp.Atanh, List(refExpr))
  lazy val asinMathExpr = MathOpExpression(MOp.Asin, List(refExpr))
  lazy val atan2MathExpr = MathOpExpression(MOp.Atan2, List(refExpr, refExpr))
  lazy val atanMathExpr = MathOpExpression(MOp.Atan, List(refExpr))
  lazy val sinMathExpr = MathOpExpression(MOp.Sin, List(refExpr))
  lazy val sqrtMathExpr = MathOpExpression(MOp.Sqrt, List(refExpr))
  lazy val tanMathExpr = MathOpExpression(MOp.Tan, List(refExpr))

  // algorithm mathematical function expressions
  import MathFuncExpressionOperator as MFOp
  lazy val maxExpr = MathFuncExpression(MFOp.Max, List(refExpr, refExpr))
  lazy val minTwoExpr = MathFuncExpression(MFOp.Min, List(refExpr, refExpr))
  lazy val absExpr = MathFuncExpression(MFOp.Abs, List(refExpr))
  lazy val floorExpr = MathFuncExpression(MFOp.Floor, List(refExpr))
  lazy val log10Expr = MathFuncExpression(MFOp.Log10, List(refExpr))
  lazy val log2Expr = MathFuncExpression(MFOp.Log2, List(refExpr))
  lazy val lnExpr = MathFuncExpression(MFOp.Log, List(refExpr))
  lazy val truncateExpr = MathFuncExpression(MFOp.Truncate, List(refExpr))

  // algorithm literals
  lazy val thisLit = ThisLiteral(false)
  lazy val thisLitWithArticle = ThisLiteral(true)
  lazy val thisParseNode = ThisParseNodeLiteral(None)
  lazy val newTarget = NewTargetLiteral()
  lazy val hex = HexLiteral(0x0024, false, false, None)
  lazy val hexWithName = HexLiteral(0x0024, false, false, Some("DOLLAR SIGN"))
  lazy val code = CodeLiteral("|")
  lazy val grSym = GrammarSymbolLiteral("A", Nil)
  lazy val grSymIdx = GrammarSymbolLiteral("A", List("~Yield", "+Await"))
  lazy val nt = NonterminalLiteral(None, "Identifier", Nil, false)
  lazy val firstNt = NonterminalLiteral(Some(1), "Identifier", Nil, false)
  lazy val firstNtWithArticle =
    NonterminalLiteral(Some(1), "Identifier", Nil, true)
  lazy val secondNt = NonterminalLiteral(Some(2), "Identifier", Nil, false)
  lazy val secondNtWithArticle =
    NonterminalLiteral(Some(2), "Identifier", Nil, true)
  lazy val ntFlags =
    NonterminalLiteral(None, "A", List("~Yield", "+Await"), false)
  lazy val empty = EnumLiteral("empty")
  lazy val emptyStr = StringLiteral("", StringLiteralForm.SyntaxLiteral)
  lazy val str = StringLiteral("abc", StringLiteralForm.SyntaxLiteral)
  lazy val strWithStar = StringLiteral("abc*", StringLiteralForm.SyntaxLiteral)
  lazy val strWithBasckSlash =
    StringLiteral("abc\\", StringLiteralForm.SyntaxLiteral)
  lazy val fieldLit = FieldLiteral("Value")
  lazy val sym = SymbolLiteral("iterator")
  lazy val errObj = ErrorObjectLiteral("TypeError")
  lazy val mathVal = DecimalMathValueLiteral(BigDecimal("0.5"))
  lazy val mathPi = MathConstantLiteral(1, "π")
  lazy val mathPiWithPre = MathConstantLiteral(2, "π")
  lazy val msPerDay = ConstantLiteral("msPerDay")
  lazy val hoursPerDay = ConstantLiteral("HoursPerDay")
  lazy val posZero = NumberLiteral(+0.0)
  lazy val negZero = NumberLiteral(-0.0)
  lazy val posInf = NumberLiteral(Double.PositiveInfinity)
  lazy val negInf = NumberLiteral(Double.NegativeInfinity)
  lazy val nan = NumberLiteral(Double.NaN)
  lazy val number = NumberLiteral(1)
  lazy val bigint = BigIntLiteral(BigInt("1000000000000000000000000"))
  lazy val two = DecimalMathValueLiteral(BigDecimal(2))
  lazy val six = DecimalMathValueLiteral(BigDecimal(6))
  lazy val prodLit = ProductionLiteral("Identifier", "Identifier")
  lazy val posInfMathVal = PositiveInfinityMathValueLiteral()
  lazy val negInfMathVal = NegativeInfinityMathValueLiteral()
  lazy val trueLit = TrueLiteral()
  lazy val falseLit = FalseLiteral()
  lazy val undefinedLit = UndefinedLiteral()
  lazy val nullLit = NullLiteral()
  lazy val undefinedTypeLit = UndefinedTypeLiteral()
  lazy val nullTypeLit = NullTypeLiteral()
  lazy val boolTypeLit = BooleanTypeLiteral()
  lazy val strTypeLit = StringTypeLiteral()
  lazy val symbolTypeLit = SymbolTypeLiteral()
  lazy val numberTypeLit = NumberTypeLiteral()
  lazy val bigIntTypeLit = BigIntTypeLiteral()
  lazy val objectTypeLit = ObjectTypeLiteral()

  // algorithm clamp expressions
  lazy val clampExpr = ClampExpression(refExpr, refExpr, refExpr)

  // algorithm bitwise expressions
  lazy val bAndExpr =
    BitwiseExpression(refExpr, BitwiseExpressionOperator.BAnd, refExpr)
  lazy val bXorExpr =
    BitwiseExpression(refExpr, BitwiseExpressionOperator.BXOr, refExpr)
  lazy val bOrExpr =
    BitwiseExpression(refExpr, BitwiseExpressionOperator.BOr, refExpr)

  // algorithm conditions
  lazy val exprCond = ExpressionCondition(refExpr)
  lazy val typeCheckCond = TypeCheckCondition(refExpr, F, List(ty))
  lazy val notTypeCheckCond = TypeCheckCondition(refExpr, T, List(ty))
  lazy val eitherTypeCheckCond =
    TypeCheckCondition(refExpr, F, List(ty, ty, ty))
  lazy val neitherTypeCheckCond =
    TypeCheckCondition(refExpr, T, List(ty, ty))
  lazy val hasFieldCond =
    HasFieldCondition(x, F, List(fieldLit), HasFieldConditionForm.InternalSlot)
  lazy val hasMultipleFieldsCond =
    HasFieldCondition(
      x,
      F,
      List(fieldLit, fieldLit, fieldLit),
      HasFieldConditionForm.InternalSlot,
    )
  lazy val noHasFieldCond =
    HasFieldCondition(
      x,
      T,
      List(fieldLit),
      HasFieldConditionForm.InternalMethod,
    )
  lazy val hasBindingCond = HasBindingCondition(x, F, refExpr)
  lazy val noHasBindingCond = HasBindingCondition(x, T, refExpr)
  lazy val prodCond = ProductionCondition(nt, "Identifier", "Identifier")
  lazy val finiteCond =
    PredicateCondition(List(refExpr), F, PredicateConditionOperator.Finite)
  lazy val finitePluralCond = PredicateCondition(
    List(refExpr, refExpr),
    F,
    PredicateConditionOperator.Finite,
  )
  lazy val finiteNumberCond =
    PredicateCondition(
      List(refExpr),
      F,
      PredicateConditionOperator.FiniteNumber,
    )
  lazy val finiteNumbersCond = PredicateCondition(
    List(refExpr, refExpr),
    F,
    PredicateConditionOperator.FiniteNumber,
  )
  lazy val nonZeroFiniteNumberCond =
    PredicateCondition(
      List(refExpr),
      F,
      PredicateConditionOperator.NonZeroFiniteNumber,
    )
  lazy val nonZeroFiniteNumbersCond = PredicateCondition(
    List(refExpr, refExpr),
    F,
    PredicateConditionOperator.NonZeroFiniteNumber,
  )
  lazy val evenCond =
    PredicateCondition(List(refExpr), F, PredicateConditionOperator.Even)
  lazy val oddCond =
    PredicateCondition(List(refExpr), F, PredicateConditionOperator.Odd)
  lazy val evenIntegralNumberCond =
    PredicateCondition(
      List(refExpr),
      F,
      PredicateConditionOperator.EvenIntegralNumber,
    )
  lazy val oddIntegralNumberCond =
    PredicateCondition(
      List(refExpr),
      F,
      PredicateConditionOperator.OddIntegralNumber,
    )
  lazy val abruptCond =
    PredicateCondition(List(refExpr), F, PredicateConditionOperator.Abrupt)
  lazy val normalCond =
    PredicateCondition(List(refExpr), F, PredicateConditionOperator.Normal)
  lazy val dupCond =
    PredicateCondition(List(refExpr), F, PredicateConditionOperator.Duplicated)
  lazy val presentCond =
    PredicateCondition(List(refExpr), F, PredicateConditionOperator.Present)
  lazy val emptyCond =
    PredicateCondition(List(refExpr), F, PredicateConditionOperator.Empty)
  lazy val strictCond =
    PredicateCondition(List(refExpr), F, PredicateConditionOperator.StrictMode)
  lazy val arrayIndexCond =
    PredicateCondition(List(refExpr), F, PredicateConditionOperator.ArrayIndex)
  lazy val isCond = IsAreCondition(List(refExpr), F, List(lengthExpr))
  lazy val areCond =
    IsAreCondition(List(refExpr, refExpr), T, List(trueLit))
  lazy val areEitherCond =
    IsAreCondition(List(firstTwoCodeUnitsExpr), F, List(trueLit, falseLit))
  lazy val isEitherCond =
    IsAreCondition(List(refExpr), F, List(trueLit, falseLit))
  lazy val isNeitherCond =
    IsAreCondition(List(refExpr), T, List(trueLit, falseLit))
  lazy val binaryCondLt =
    BinaryCondition(refExpr, BinaryConditionOperator.LessThan, addExpr)
  lazy val inclusiveIntervalCondShort =
    InclusiveIntervalCondition(
      refExpr,
      F,
      DecimalMathValueLiteral(BigDecimal(2)),
      DecimalMathValueLiteral(BigDecimal(32)),
      false,
    )
  lazy val inclusiveIntervalCond =
    InclusiveIntervalCondition(
      refExpr,
      F,
      DecimalMathValueLiteral(BigDecimal(2)),
      DecimalMathValueLiteral(BigDecimal(32)),
      true,
    )
  lazy val notInclusiveIntervalCond =
    inclusiveIntervalCond.copy(negation = T)
  lazy val containsCond =
    ContainsCondition(refExpr, F, ContainsConditionTarget.Expr(refExpr))
  lazy val notContainsCond =
    ContainsCondition(refExpr, T, ContainsConditionTarget.Expr(refExpr))
  lazy val containsWhoseFieldCond = ContainsCondition(
    refExpr,
    F,
    ContainsConditionTarget.WhoseField(Some(ty), "Field", refExpr),
  )
  lazy val containsSuchThatCond = ContainsCondition(
    refExpr,
    F,
    ContainsConditionTarget.SuchThat(Some(ty), x, isCond),
  )
  lazy val containsNonRadixDigitCond = ContainsCondition(
    refExpr,
    F,
    ContainsConditionTarget.NonRadixDigit(refExpr),
  )
  lazy val startsWithCond = StartsWithCondition(refExpr, str)
  lazy val startsWithDigitsCond = StartsWithCondition(refExpr, str, Some(1))
  lazy val compCond =
    CompoundCondition(exprCond, CompoundConditionOperator.And, exprCond)
  lazy val implyCond =
    CompoundCondition(isCond, CompoundConditionOperator.Imply, isEitherCond)

  // algorithm references
  import AccessKind.*, AccessForm.*
  lazy val x = Variable("x")
  lazy val xWithNt = Variable("x", Some("ArgumentList"))
  lazy val access = Access(x, "Value")
  lazy val accessFieldDot = Access(x, "Value", Field, Dot)
  lazy val accessCompDot = Access(x, "Value", Component(), Dot)
  lazy val accessFieldOf = Access(x, "Value", Field, Of)
  lazy val accessCompOf = Access(x, "Value", Component(true), Of)
  lazy val accessFieldApo = Access(x, "Value", Field, Apo(Some("attribute")))
  lazy val accessCompApo = Access(x, "Value", Component(), Apo())
  lazy val valueOf = ValueOf(x)
  lazy val intrField = IntrinsicField(x, intr)
  lazy val indexLookup = IndexLookup(x, refExpr)
  lazy val bindingLookup = BindingLookup(x, refExpr)
  lazy val ntLookup = NonterminalLookup(x, "Arguments")
  lazy val firstElement = PositionalElement(x, T)
  lazy val lastElement = PositionalElement(x, F)
  lazy val intrObj = IntrinsicObject(x, refExpr)
  lazy val runningExecCtx = RunningExecutionContext()
  lazy val secondExecCtx = SecondExecutionContext()
  lazy val currentRealmRec = CurrentRealmRecord()
  lazy val activeFuncObj = ActiveFunctionObject()
  lazy val agentRec = AgentRecord()

  // algorithm intrinsics
  lazy val intr = Intrinsic("Array", Nil)
  lazy val propIntr = Intrinsic("Array", List("prototype", "toString"))

  // algorithm types
  lazy val ty = Type(RecordT("Base"))

  // ---------------------------------------------------------------------------
  // the whole corpus of the metalanguage syntax defined above
  // ---------------------------------------------------------------------------
  /** all the syntax defined above with their names, collected by reflection */
  lazy val allSyntax: List[(String, Syntax)] = for {
    method <- getClass.getMethods.toList.sortBy(_.getName)
    if method.getParameterCount == 0
    if classOf[Syntax].isAssignableFrom(method.getReturnType)
    syntax <- optional(method.invoke(this).asInstanceOf[Syntax])
  } yield method.getName -> syntax

  /** all the metalanguage steps of the corpus */
  lazy val allSteps: List[(String, Step)] = allSyntax.collect {
    case (name, step: Step) => name -> step
  }

  /** all the metalanguage expressions of the corpus */
  lazy val allExprs: List[(String, Expression)] = allSyntax.collect {
    case (name, expr: Expression) => name -> expr
  }

  /** all the metalanguage conditions of the corpus */
  lazy val allConds: List[(String, Condition)] = allSyntax.collect {
    case (name, cond: Condition) => name -> cond
  }

  /** all the metalanguage references of the corpus */
  lazy val allRefs: List[(String, Reference)] = allSyntax.collect {
    case (name, ref: Reference) => name -> ref
  }

  // ---------------------------------------------------------------------------
  // constants defined by `emu-eqn` elements
  // ---------------------------------------------------------------------------
  val ConstParser = esmeta.lang.util.Parser.withConstNames(
    Set(
      "HoursPerDay",
      "msPerDay",
    ),
  )
  object ConstExpression extends ConstParser.From(ConstParser.expr)
}
