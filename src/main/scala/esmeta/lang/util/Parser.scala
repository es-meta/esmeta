package esmeta.lang.util

import esmeta.lang.*
import esmeta.ty.*
import esmeta.ty.util.{Parsers => TyParsers}
import esmeta.util.{IndentParsers, Locational, ConcreteLattice, ManualInfo}
import esmeta.util.BaseUtils.*

/** metalanguage parser */
object Parser extends Parsers
object ParserForEval extends Parsers { override def eval = true }
trait Parsers extends IndentParsers {
  // shortcuts
  type P[T] = EPackratParser[T]
  type PL[T <: Locational] = LocationalParser[T]

  // extension points for DSL parser (override in DSLParsers)
  def extraStep: PL[Step] = failure("no extra step")
  def extraExpr: PL[Expression] = failure("no extra expr")
  def extraCond: PL[Condition] = failure("no extra cond")
  def extraRef: PL[Reference] = failure("no extra ref")
  def extraVariable: PL[Variable] = failure("no extra variable")

  /** names of constants defined by `emu-eqn` elements in ECMA-262 */
  def constNames: Set[String] = Set()

  /** the same parser but aware of the given names of constants */
  def withConstNames(names: Set[String]): Parsers =
    val forEval = eval
    new Parsers {
      override def constNames = names
      override def eval = forEval
    }

  // ---------------------------------------------------------------------------
  // metalanguage blocks
  // ---------------------------------------------------------------------------
  given block: PL[Block] = {
    indent ~> (
      rep1(subStep) ^^ { StepBlock(_) } |
      rep1(next ~ "*" ~> (expr <~ guard(EOL) | yetExpr)) ^^ { ExprBlock(_) } |
      next ~> figureStr ^^ { Figure(_) }
    ) <~ dedent
  }.named("lang.Block")

  // step blocks
  lazy val stepBlock: Parser[StepBlock] =
    indent ~> (rep1(subStep) ^^ { StepBlock(_) }) <~ dedent

  // user-defined directives
  lazy val directives: Parser[List[Directive]] =
    lazy val name = "[-a-zA-Z0-9]+".r
    lazy val attribute =
      rep1sep(name ~ opt("=\"" ~> rep1sep(name, ",") <~ "\""), ",")
    ("[" ~> attribute <~ "]") ^^ {
      _.map { case n ~ v => Directive(n, v.getOrElse(Nil)) }
    }

  // sub-steps
  lazy val subStepPrefix: Parser[Option[List[Directive]]] =
    next ~ "1." ~> opt(directives) <~ upper
  lazy val subStep: Parser[SubStep] =
    subStepPrefix ~ (step <~ guard(EOL) | yetStep) ^^ {
      case d ~ s => SubStep(d.getOrElse(Nil), s)
    }

  // figure string
  lazy val figureStr: P[List[String]] = "<figure>\n".r ~> repsep(
    ".*".r.filter(_.trim != "</figure>"),
    "\n",
  ) <~ "\n *</figure>".r

  // ---------------------------------------------------------------------------
  // metalanguage steps
  // ---------------------------------------------------------------------------
  given step: PL[Step] = {
    extraStep |
    letStep |
    setStep |
    setAsStep |
    setEvalStateStep |
    performStep |
    invokeShorthandStep |
    appendStep |
    prependStep |
    insertStep |
    addStep |
    replaceStep |
    removeStep |
    pushCtxtStep |
    suspendStep |
    removeCtxtStep |
    assertStep |
    ifStep |
    repeatStep |
    forEachStep |
    forEachIntStep |
    forEachOwnPropertyKeyStep |
    forEachParseNodeStep |
    returnStep |
    throwStep |
    resumeStep |
    resumeEvalStep |
    resumeTopCtxtStep |
    noteStep |
    blockStep |
    specialStep
  }.named("lang.Step")

  // let steps
  lazy val letStep: PL[LetStep] =
    ("let" ~> variable <~ "be") ~ endWithExpr ^^ {
      case x ~ (e, f) => f(LetStep(x, e))
    }

  // set steps
  lazy val setStep: PL[SetStep] =
    ("set" ~> ref) ~ ("to" ~> endWithExpr) ^^ {
      case r ~ (e, f) => f(SetStep(r, e))
    }

  // set-as steps
  lazy val setAsStep: PL[SetAsStep] =
    val verb = "specified" | "described"
    ("set" ~> ref) ~ ("as" ~> verb) ~ ("in" ~> xrefId) ~ end ^^ {
      case r ~ v ~ x ~ f => f(SetAsStep(r, v, x))
    }

  // set-eval-state steps
  lazy val setEvalStateStep: PL[SetEvaluationStateStep] =
    ("set the code evaluation state of " ~> ref <~
    "such that when evaluation is resumed for that execution context,") ~
    (variable <~ "will be called") ~ (argsPart <~ ".") ^^ {
      case c ~ f ~ a => SetEvaluationStateStep(c, f, a)
    }

  // perform steps
  lazy val performStep: PL[PerformStep] =
    "perform" ~> expr ~ end ^^ { case e ~ f => f(PerformStep(e)) }

  // invoke shorthand steps
  lazy val invokeShorthandStep: PL[InvokeShorthandStep] =
    shorthandName ~ invokeArgs ~ end ^^ {
      case x ~ as ~ f => f(InvokeShorthandStep(x, as))
    }

  // append steps
  lazy val appendStep: PL[AppendStep] =
    "append" ~> expr ~ ("to" ~ opt("the end of") ~> ref) ~ end
    ^^ { case e ~ r ~ f => f(AppendStep(e, r)) }

  // prepend steps
  lazy val prependStep: PL[PrependStep] =
    "prepend" ~> expr ~ ("to" ~> ref) ~ end
    ^^ { case e ~ r ~ f => f(PrependStep(e, r)) }

  // insert steps
  lazy val insertStep: PL[InsertStep] =
    "insert" ~> expr ~ ("as the first element of" ~> ref) ~ end
    ^^ { case e ~ r ~ f => f(InsertStep(e, r)) }

  // add steps
  lazy val addStep: PL[AddStep] =
    ("add" ~> expr) ~ ("to" ~> ref) ~ end ^^ {
      case e ~ r ~ f => f(AddStep(e, r))
    }

  // replace steps
  lazy val replaceStep: PL[ReplaceStep] =
    import ReplaceStep.Form.*
    ("replace" ~> expr) ~ ("in" ~> ref) ~ ("with" ~> expr) ~ end ^^ {
      case oldE ~ r ~ newE ~ f => f(ReplaceStep(oldE, newE, r, Plain))
    } |
    ("replace the element of" ~> ref) ~ ("whose value is" ~> expr) ~
    ("with an element whose value is" ~> expr) ~ end ^^ {
      case r ~ oldE ~ newE ~ f => f(ReplaceStep(oldE, newE, r, Element))
    }

  // remove step
  lazy val removeStep: PL[RemoveStep] =
    import RemoveStep.Target.*
    lazy val count: Parser[Option[Expression]] =
      expr <~ "elements" ^^ { Some(_) } |
      "element" ^^^ None
    lazy val target: Parser[RemoveStep.Target] =
      "the first" ~> count ^^ { First(_) } |
      "the last" ~> count ^^ { Last(_) } |
      expr ^^ { Element(_) }
    "remove" ~> target ~ ("from" | "of") ~ expr ~ end ^^ {
      case t ~ p ~ l ~ f => f(RemoveStep(t, p, l))
    }

  // push context steps
  lazy val pushCtxtStep: PL[PushContextStep] =
    ("push" ~> ref <~
    "onto the execution context stack;" ~ ref ~
    "is now the running execution context") ~ end
    ^^ { case r ~ f => f(PushContextStep(r)) }

  // suspend steps
  lazy val suspendStep: PL[SuspendStep] =
    "suspend" ~> (
      variable ^^ { Some(_) } |
      "the running execution context" ^^^ None
    ) ~ exists("and remove it from the execution context stack") ~ end ^^ {
      case x ~ r ~ f => f(SuspendStep(x, r))
    }

  // remove execution context step
  lazy val removeCtxtStep: PL[RemoveContextStep] =
    import RemoveContextStep.RestoreTarget.*
    val restoreTarget: Parser[RemoveContextStep.RestoreTarget] = {
      "and restore the execution context that is" ~
      "at the top of the execution context stack" ~
      "as the running execution context" ^^^ StackTop |
      "and restore" ~> ref <~
      "as the running execution context" ^^ { Context(_) } |
      "" ^^^ NoRestore
    }
    ("remove" ~> ref <~ "from the execution context stack") ~
    restoreTarget ~ end ^^ { case x ~ t ~ f => f(RemoveContextStep(x, t)) }

  // assertion steps
  lazy val assertStep: PL[AssertStep] = "assert" ~ ":" ~> {
    (upper ~> cond) ~ end ^^ { case c ~ f => f(AssertStep(c)) } |
    yetCond(".") ^^ { AssertStep(_) }
  }

  // if-then-else steps
  lazy val ifStep: PL[IfStep] =
    val ifPart = "if" ~> (
      // if <cond>, then\n<block>
      cond <~ ", then" | yetCond(", then") |
      // if <cond>, <step>
      (cond <~ ",")
    ) ~ (step | yetStep)
    val elsePart =
      exists(subStepPrefix) ~
      ("else" | "otherwise") ~
      exists(",") ~
      (step | yetStep)
    ifPart ~ opt(elsePart) ^^ {
      case c ~ t ~ es =>
        import IfStep.ElseConfig
        val (e, config) = es match
          case Some(n ~ k ~ c ~ e) =>
            (Some(e), ElseConfig(n, k.toFirstLower, c))
          case None => (None, ElseConfig())
        IfStep(c, t, e, config)
    }

  // repeat steps
  lazy val repeatStep: PL[RepeatStep] =
    import RepeatStep.LoopCondition.*
    ("repeat" ~ ",") ~> (
      "while" ~> cond <~ "," ^^ { While(_) } |
      "until" ~> cond <~ "," ^^ { Until(_) } |
      "" ^^^ NoCondition
    ) ~ step ^^ {
      case c ~ s => RepeatStep(c, s)
    }

  // for-each steps
  lazy val forEachStep: PL[ForEachStep] =
    val elemType = langType ^^ { Some(_) } | opt("element") ^^^ None
    val backward = exists("in reverse List order,")
    ("for each" ~> elemType) ~ variable ~
    ("of" ~> expr) ~ ("," ~> backward) ~
    (opt("do") ~> step) ^^ {
      case t ~ r ~ e ~ b ~ s => ForEachStep(t, r, e, !b, s)
    }

  // for-each steps for integers
  lazy val forEachIntStep: PL[ForEachIntegerStep] =
    import MathOpExpressionOperator.Sub
    lazy val op = "≤" ^^^ true | "<" ^^^ false
    lazy val interval = "such that" ~> calcExpr ~ op ~ variable ~ op ~ calcExpr
    lazy val ascending = "ascending" ^^^ true | "descending" ^^^ false
    ("for each integer" ~> variable) ~ interval ~
    (", in" ~> ascending <~ "order,") ~ (opt("do") ~> step) ^^ {
      case x ~ (l ~ li ~ _ ~ hi ~ h) ~ asc ~ body =>
        ForEachIntegerStep(x, l, li, h, hi, asc, body)
    }

  // for-each steps for OwnPropertyKey
  lazy val forEachOwnPropertyKeyStep: PL[ForEachOwnPropertyKeyStep] =
    import ForEachOwnPropertyKeyStepOrder.*
    lazy val ascending: Parser[Boolean] =
      ("ascending" ^^^ true | "descending" ^^^ false)
    lazy val order: Parser[ForEachOwnPropertyKeyStepOrder] =
      "numeric index order" ^^^ NumericIndexOrder |
      "chronological order of property creation" ^^^ ChronologicalOrder
    ("for each own property key" ~> variable) ~
    ("of" ~> variable <~ "such that") ~
    cond ~ (", in" ~> ascending) ~ order ~
    ("," ~ opt("do") ~> step) ^^ {
      case k ~ x ~ c ~ a ~ o ~ b => ForEachOwnPropertyKeyStep(k, x, c, a, o, b)
    }

  // for-each steps for parse node
  lazy val forEachParseNodeStep: PL[ForEachParseNodeStep] =
    ("for each child node" ~> variable) ~
    ("of" ~> expr <~ ",") ~ ("do" ~> step) ^^ {
      case x ~ e ~ body => ForEachParseNodeStep(x, e, body)
    }

  // return steps
  lazy val returnStep: PL[ReturnStep] =
    "return" ~> endWithExpr ^^ {
      case (e, f) => f(ReturnStep(e))
    }

  // throw steps
  lazy val throwStep: PL[ThrowStep] =
    lazy val errorName = "*" ~> word.filter(_.endsWith("Error")) <~ "*"
    ("throw" ~ article ~> errorName <~ "exception") ~ end ^^ {
      case e ~ f => f(ThrowStep(e))
    }

  // resume steps
  lazy val resumeStep: PL[ResumeStep] =
    ("Resume" ~> variable) ~ ("passing" ~> expr <~ ".") ~
    ("If" ~> variable <~ "is ever resumed again,") ~
    ("let" ~> variable <~ "be") ~
    ("the Completion Record with which it is resumed." ~> rep1(subStep)) ^^ {
      case c ~ e ~ r ~ v ~ subs => ResumeStep(c, e, r, v, subs)
    }

  // resume the suspended evaluation steps
  lazy val resumeEvalStep: PL[ResumeEvaluationStep] =
    tagged("Resume the suspended evaluation of" ~> variable) ~ (opt(
      "using" ~> expr <~ "as the result of the operation that suspended it",
    ) <~ ".") ~ opt(
      ("Let" ~> variable <~ "be the") ~
      ("value" | "Completion Record")
      <~ "returned by the resumed computation." ^^ { case v ~ p => v -> p },
    ) ~ rep1(subStep) ^^ {
      case c ~ a ~ p ~ subs => ResumeEvaluationStep(c, a, p, subs)
    }

  // resume the top context
  lazy val resumeTopCtxtStep: PL[ResumeTopContextStep] =
    "Resume the context that is now on the top of the execution context stack" ~
    "as the running execution context." ^^! { ResumeTopContextStep() }

  // note steps
  lazy val noteStep: PL[NoteStep] = note ^^ { NoteStep(_) }
  lazy val note: Parser[String] = "NOTE:" ~> ".*".r

  // block steps
  lazy val blockStep: PL[BlockStep] = stepBlock ^^ { BlockStep(_) }

  // not yet supported steps
  lazy val yetStep: PL[YetStep] = yetExpr ^^ { YetStep(_) }

  // ---------------------------------------------------------------------------
  // special steps rarely used in the spec
  // ---------------------------------------------------------------------------
  lazy val specialStep: PL[Step] = {
    setFieldsWithIntrinsicsStep |
    performBlockStep
  }.named("lang.Step")

  // set fields with intrinsics (CreateIntrinsics)
  lazy val setFieldsWithIntrinsicsStep: PL[SetFieldsWithIntrinsicsStep] = (
    "set fields of" ~> ref <~
      "with the values listed in" ~
      "<emu-xref href=\"#table-well-known-intrinsic-objects\"></emu-xref>."
  ) ~ ".*".r ^^ { case x ~ d => SetFieldsWithIntrinsicsStep(x, d) }

  // perform block steps (PerformEval)
  lazy val performBlockStep: PL[PerformBlockStep] =
    "perform the following substeps" ~
    "in an implementation-defined order" ~> opt("," ~> "[^:]*".r) ~
    (":" ~> stepBlock) ^^ { case d ~ b => PerformBlockStep(b, d.getOrElse("")) }

  // ---------------------------------------------------------------------------
  // metalanguage expressions
  // ---------------------------------------------------------------------------
  given expr: PL[Expression] = {
    extraExpr |
    stringConcatExpr |
    listConcatExpr |
    copyExpr |
    recordExpr |
    lengthExpr |
    substrExpr |
    repeatExpr |
    codeUnitsExpr |
    partialCodeUnitsExpr |
    decimalDigitsExpr |
    firstSuchIndexExpr |
    radixIntegerExpr |
    trimExpr |
    numberOfExpr |
    sourceTextExpr |
    coveredByExpr |
    getItemsExpr |
    intrExpr |
    clampExpr |
    mathOpExpr |
    bitwiseExpr |
    listExpr |
    xrefExpr |
    soleExpr |
    codeUnitAtExpr |
    stringExpr |
    calcExpr |
    specialExpr
  }.named("lang.Expression")

  // multilineExpr
  lazy val multilineExpr: PL[MultilineExpression] = closureExpr

  // string concatenation expressions
  lazy val stringConcatExpr: PL[StringConcatExpression] =
    "the string-concatenation of" ~> repsep(expr, sep("and")) ^^ {
      StringConcatExpression(_)
    }

  // list concatenation expressions
  lazy val listConcatExpr: PL[ListConcatExpression] =
    "the list-concatenation of" ~> repsep(expr, sep("and")) ^^ {
      ListConcatExpression(_)
    }

  // shallow copy expressions
  lazy val copyExpr: PL[CopyExpression] =
    import CopyExpressionForm.*
    {
      ("a copy of" ~> exists("the List")) ~ expr ^^ {
        case isList ~ expr =>
          CopyExpression(expr, if (isList) TheList else Plain)
      }
    } | {
      "a List whose elements are the elements of" ~> expr ^^ {
        CopyExpression(_, ListElements)
      }
    }

  // record expressions
  lazy val recordExpr: PL[RecordExpression] =
    import RecordExpressionForm.*
    {
      opt("a new" | "the") ~ tname ~
      ("{" ~> repsep((fieldLiteral <~ ":") ~ expr, ",") <~ "}")
    } ^^ {
      case pre ~ t ~ fs =>
        RecordExpression(
          t,
          fs.map { case f ~ e => f -> e },
          SyntaxLiteral(pre),
        )
    } | {
      ("a new" ~> tname) ~ ("whose" ~> fieldLiteral) ~ ("is" ~> expr)
    } ^^ {
      case t ~ f ~ e =>
        RecordExpression(t, List(f -> e), Text)
    } | {
      ("a newly created" | "a new") ~
      (guard(not("Realm")) ~> tname) ~ opt(
        "containing no bindings" |
        "with no fields" |
        "that initially has no fields",
      )
    } ^^ {
      case pre ~ t ~ post =>
        RecordExpression(t, List(), TextWithNoElement(pre, post))
    }

  // `length of` expressions
  lazy val lengthExpr: PL[LengthExpression] =
    "the length of" ~> expr ^^ { LengthExpression(_) }

  // `substring of` expressions
  // repeat expressions
  lazy val repeatExpr: PL[RepeatExpression] =
    import RepeatExpressionForm.*
    lazy val occurrences = calcExpr ~ ("occurrences of" ~> expr)
    ("the String value that is made from" ~> calcExpr) ~
    ("copies of" ~> expr <~ "appended together") ^^ {
      case n ~ e => RepeatExpression(e, n, Copies)
    } | ("the String value consisting of repeated concatenations of" ~> expr) ~
    ("truncated to length" ~> expr) ^^ {
      case e ~ n => RepeatExpression(e, n, Truncated)
    } | ("the String value consisting of" ~> occurrences) ^^ {
      case n ~ e => RepeatExpression(e, n, Consisting)
    } | ("the String value containing" ~> occurrences) ^^ {
      case n ~ e => RepeatExpression(e, n, Containing)
    } | occurrences ^^ { case n ~ e => RepeatExpression(e, n, Occurrences) }

  // conversions between Strings and Lists of code units
  lazy val codeUnitsExpr: PL[CodeUnitsExpression] =
    import CodeUnitsExpressionForm.*
    lazy val elems = "code units that are the elements of" ~> expr
    ("a List consisting of the sequence of" ~> elems) ^^ {
      CodeUnitsExpression(_, Sequence)
    } | ("a List whose elements are the" ~> elems) ^^ {
      CodeUnitsExpression(_, Elements)
    } | ("the String value whose code units are the elements of the List" ~>
    expr) ^^ { CodeUnitsExpression(_, FromList) }

  // parts of code units of Strings
  lazy val partialCodeUnitsExpr: PL[PartialCodeUnitsExpression] =
    import PartialCodeUnitsExpressionForm.*
    lazy val form: P[PartialCodeUnitsExpressionForm] =
      "first" ^^^ First | "last" ^^^ Last |
      "other" ^^^ Other | "remaining" ^^^ Remaining
    lazy val count: P[Option[Expression]] =
      "code unit of" ^^^ None |
      ("two" ^^^ DecimalMathValueLiteral(2) | calcExpr) <~ "code units of" ^^ {
        Some(_)
      }
    ("the" ~> form) ~ count ~ expr ^^ {
      case f ~ n ~ e => PartialCodeUnitsExpression(e, n, f)
    }

  // decimal representations of integers as Strings
  lazy val decimalDigitsExpr: PL[DecimalDigitsExpression] =
    ("the String value consisting of the digits of the decimal representation of" ~>
    expr <~ "(in order, with no leading zeroes)") ^^ {
      DecimalDigitsExpression(_)
    }

  // the index of the first code unit satisfying the `contains` condition
  lazy val firstSuchIndexExpr: PL[FirstSuchIndexExpression] =
    ("the index within" ~> expr <~ "of the first such code unit") ^^ {
      FirstSuchIndexExpression(_)
    }

  // integers represented by Strings in radix-_R_ notation
  lazy val radixIntegerExpr: PL[RadixIntegerExpression] =
    ("the integer value that is represented by" ~> expr) ~
    ("in radix-" ~> expr <~ "notation," ~ radixLetters) ^^ {
      case e ~ r => RadixIntegerExpression(e, r)
    }
  lazy val radixLetters: Parser[String] =
    "using the letters <b>A</b> through <b>Z</b> and <b>a</b> through " +
    "<b>z</b> for digits with values 10 through 35"

  lazy val substrExpr: PL[SubstringExpression] =
    ("the substring of" ~> expr) ~
    ("from" ~> exists("index")) ~ expr ~
    opt("to" ~> expr) ^^ {
      case e ~ i ~ f ~ t => SubstringExpression(e, f, t, i)
    }

  // trim expressions
  lazy val trimExpr: PL[TrimExpression] =
    ("the String value that is a copy of" ~> expr) ~
    ("with" ~> (
      "leading" ^^^ (true, false) |
      "trailing" ^^^ (false, true) |
      "both leading and trailing" ^^^ (true, true)
    ) <~ "white space removed") ^^ {
      case e ~ (l, t) => TrimExpression(e, l, t)
    }

  // `the number of elements in <list>` expressions
  lazy val numberOfExpr: PL[NumberOfExpression] =
    val elements = rep1(guard(not("in")) ~> word) ^^ { _.mkString(" ") }
    ("the number of" ~> elements) ~
    ("in" ~> opt("the" ~> "List")) ~ expr ~
    opt("," ~ "excluding all occurrences of" ~> expr) ^^ {
      case e ~ p ~ x ~ o => NumberOfExpression(e, p, x, o)
    }

  // `source text` expressions
  lazy val sourceTextExpr: PL[SourceTextExpression] =
    ("the source text matched by" ~> expr) ^^ { SourceTextExpression(_) }

  // `covered by` expressions
  lazy val coveredByExpr: PL[CoveredByExpression] =
    "the" ~> expr ~ ("that is covered by" ~> expr) ^^ {
      case r ~ c => CoveredByExpression(c, r)
    }

  // get items ast expressions
  lazy val getItemsExpr: PL[GetItemsExpression] =
    ("the List of" ~> expr <~ "items") ~
    ("in" ~> expr <~ "," ~ "in source text order") ^^ {
      case t ~ e => GetItemsExpression(t, e)
    }

  // abstract closure expressions
  lazy val closureExpr: PL[AbstractClosureExpression] =
    lazy val params: P[List[Variable]] =
      "no parameters" ^^^ Nil |
      "parameters" ~> ("(" ~> repsep(variable, ",") <~ ")")
    lazy val captured: P[List[Variable]] =
      "captures nothing" ^^^ Nil |
      "captures" ~> repsep(variable, sep("and"))

    ("a new" ~ opt("Job") ~ "Abstract Closure with" ~> params) ~
    ("that" ~> captured) ~
    ("and performs the following steps when called:" ~> blockStep) ^^ {
      case ps ~ cs ~ body => AbstractClosureExpression(ps, cs, body)
    }

  // intrinsic expressions
  lazy val intrExpr: PL[IntrinsicExpression] =
    intr ^^ { IntrinsicExpression(_) }

  // base calculation expression
  lazy val baseCalcExpr: PL[CalcExpression] =
    (baseCalcExpr ~ ("<sup>" ~> calcExpr <~ "</sup>")) ^^ {
      case b ~ e => ExponentiationExpression(b, e)
    } |
    returnIfAbruptExpr |
    convExpr |
    mathFuncExpr |
    "(" ~> calcExpr <~ ")" |
    invokeExpr |
    refExpr |
    literal

  // calculation expressions
  lazy val calcExpr: PL[CalcExpression] = {
    import BinaryExpressionOperator.*
    import BinaryExpressionForm.*
    import UnaryExpressionOperator.*

    lazy val unary: PL[CalcExpression] =
      ("-" ^^^ Neg) ~
      baseCalcExpr ^^ { case o ~ e => UnaryExpression(o, e) } |
      baseCalcExpr

    lazy val mulOp: P[(BinaryExpressionOperator, BinaryExpressionForm)] =
      "×" ^^^ (Mul -> Symbolic) | "times\\b".r ^^^ (Mul -> Textual) |
      "/" ^^^ (Div -> Symbolic) | "modulo\\b".r ^^^ (Mod -> Symbolic)

    lazy val addOp: P[(BinaryExpressionOperator, BinaryExpressionForm)] =
      "+" ^^^ (Add -> Symbolic) | "plus\\b".r ^^^ (Add -> Textual) |
      "-" ^^^ (Sub -> Symbolic)

    lazy val term: PL[CalcExpression] = unary ~ rep(mulOp ~ unary) ^^ {
      case l ~ rs =>
        rs.foldLeft(l) {
          case (l, (op, f) ~ r) => BinaryExpression(l, op, r, f)
        }
    }

    lazy val calc: PL[CalcExpression] = term ~ rep(addOp ~ term) ^^ {
      case l ~ rs =>
        rs.foldLeft(l) {
          case (l, (op, f) ~ r) => BinaryExpression(l, op, r, f)
        }
    }

    calc
  }

  // conversion expressions
  lazy val convExpr: PL[ConversionExpression] =
    import ConversionExpressionOperator.*
    import ConversionExpressionForm.*
    lazy val opFormat =
      ("𝔽" ^^^ ToNumber | "ℤ" ^^^ ToBigInt | "ℝ" ^^^ ToMath) ~
      ("(" ~> expr <~ ")") ^^ {
        case op ~ e =>
          ConversionExpression(op, e, SyntaxLiteral)
      }
    lazy val textFormat =
      article ~ (
        "implementation-approximated Number" ^^^ ToApproxNumber |
        "Number" ^^^ ToNumber |
        "BigInt" ^^^ ToBigInt |
        "numeric" ^^^ ToMath |
        "code unit whose numeric" ^^^ ToCodeUnit
      ) ~ ("value" ~> (
        "of" | "for" | "representing" | "that corresponds to" | "is"
      )) ~ expr ^^ {
        case a ~ op ~ pre ~ e => ConversionExpression(op, e, Text(a.trim, pre))
      }
    opFormat | textFormat

  // emu-xref expressions
  // TODO cleanup spec.html
  lazy val xrefExpr: PL[XRefExpression] =
    import XRefExpressionOperator.*
    lazy val xrefOp: P[XRefExpressionOperator] =
      "the algorithm steps defined in" ^^^ Algo |
      "the definition specified in" ^^^ Definition |
      "the ordinary object internal method defined in" ^^^ InternalMethod |
      "the internal slots listed in" ^^^ InternalSlots |
      "the number of non-optional parameters of" ~
      "the function definition in" ^^^ ParamLength
    xrefOp ~ xrefId ^^ { case op ~ id => XRefExpression(op, id) }

  // the sole element expressions
  lazy val soleExpr: PL[SoleElementExpression] =
    "the sole element of" ~> expr ^^ { SoleElementExpression(_) }

  // reference expressions
  lazy val refExpr: PL[ReferenceExpression] = ref ^^ { ReferenceExpression(_) }

  // mathematical operation expressions
  lazy val mathFuncExpr: PL[MathFuncExpression] =
    import MathFuncExpressionOperator.*
    (
      "max" ^^^ Max | "min" ^^^ Min |
      "abs" ^^^ Abs | "floor" ^^^ Floor |
      "log10" ^^^ Log10 | "log2" ^^^ Log2 | "ln" ^^^ Log |
      "truncate" ^^^ Truncate
    ) ~ ("(" ~> repsep(calcExpr, ",") <~ ")") ^^ {
      case o ~ as =>
        MathFuncExpression(o, as)
    }

  // literals
  // GetIdentifierReference uses 'the value'
  lazy val literal: PL[Literal] = opt("the" ~ opt(langType) ~ "value") ~> (
    exists("the") <~ "*this* value" ^^ { ThisLiteral(_) } |
    "this Parse Node" ^^! ThisParseNodeLiteral(None) |
    thisParseNodeNtLiteral |
    "NewTarget" ^^! NewTargetLiteral() |
    hexLiteral |
    "`[^`]+`".r ^^ { case s => CodeLiteral(s.substring(1, s.length - 1)) } |
    grammarSymbolLiteral |
    ntLiteral |
    "~" ~> "[-+a-zA-Z0-9]+".r <~ "~" ^^ { EnumLiteral(_) } |
    "the empty String" ^^! StringLiteral(
      "",
      StringLiteralForm.EmptyString,
    ) | // enum
    // with an optional note with at most one level of nested parentheses
    strLiteral <~ opt("\\((?:[^()]|\\([^()]*\\))*\\)".r) |
    fieldLiteral |
    errObjLiteral |
    "%Symbol." ~> word <~ "%" ^^ { SymbolLiteral(_) } |
    "+∞" ^^! PositiveInfinityMathValueLiteral() |
    "-∞" ^^! NegativeInfinityMathValueLiteral() |
    opt(int) ~ "π" ^^ {
      case p ~ n => MathConstantLiteral(p.getOrElse(1), n)
    } |
    constLiteral |
    decimal ^^ { DecimalMathValueLiteral(_) } |
    "*+∞*<sub>𝔽</sub>" ^^! NumberLiteral(Double.PositiveInfinity) |
    "*-∞*<sub>𝔽</sub>" ^^! NumberLiteral(Double.NegativeInfinity) |
    "*NaN*" ^^! NumberLiteral(Double.NaN) |
    "*" ~> double <~ "*<sub>𝔽</sub>" ^^ { NumberLiteral(_) } |
    "*" ~> bigInt <~ "*<sub>ℤ</sub>" ^^ { BigIntLiteral(_) } |
    "*true*" ^^! TrueLiteral() |
    "*false*" ^^! FalseLiteral() |
    "*undefined*" ^^! UndefinedLiteral() |
    "*null*" ^^! NullLiteral() |
    "Undefined" ^^! UndefinedTypeLiteral() |
    "Null" ^^! NullTypeLiteral() |
    "Boolean" ^^! BooleanTypeLiteral() |
    "String" ^^! StringTypeLiteral() |
    "Symbol" ^^! SymbolTypeLiteral() |
    "Number" ^^! NumberTypeLiteral() |
    "BigInt" ^^! BigIntTypeLiteral() |
    "Object" ^^! ObjectTypeLiteral()
  )

  // constant literals (e.g., `msPerDay`)
  lazy val constLiteral: PL[ConstantLiteral] =
    word.filter(name => constNames.contains(name)) ^^ {
      ConstantLiteral(_)
    }

  // field literal
  lazy val fieldLiteral: PL[FieldLiteral] =
    "[[" ~> word <~ "]]" ^^ { FieldLiteral(_) }

  // code unit literals with hexadecimal numbers
  lazy val hexLiteral: PL[HexLiteral] =
    exists("the code unit") ~
    ("0x" ^^^ false | "U+" ^^^ true) ~ "[0-9A-F]+".r ~
    opt("(" ~> "[ A-Z-]+".r <~ ")") ^^ {
      case c ~ p ~ n ~ x => HexLiteral(Integer.parseInt(n, 16), c, p, x)
    }

  // grammar symbol iterals
  lazy val grammarSymbolLiteral: PL[GrammarSymbolLiteral] =
    "the grammar symbol" ~ "|" ~> (word <~ opt("?")) ~ flags <~ "|" ^^ {
      case x ~ fs => GrammarSymbolLiteral(x, fs)
    }

  // nonterminal literals
  lazy val ntLiteral: PL[NonterminalLiteral] =
    exists("the") ~ opt(ordinal) ~ opt("derived") ~ ("|" ~> word <~ opt(
      "?",
    )) ~ flags <~ "|" ^^ {
      case a ~ ord ~ _ ~ x ~ fs => NonterminalLiteral(ord, x, fs, a)
    }

  // `this` parse node literals with nonterminals
  lazy val thisParseNodeNtLiteral: PL[ThisParseNodeLiteral] =
    "this" ~> ntLiteral ^^ { nt => ThisParseNodeLiteral(Some(nt)) }

  lazy val flags: P[List[String]] =
    "[" ~> repsep("^[~+][A-Z][a-z]+".r, ",") <~ "]" | "" ^^^ Nil

  // string literals
  lazy val strLiteral: PL[StringLiteral] = opt("the String") ~> {
    """\*"[^"]*"\*""".r ^^ {
      _.drop(2).dropRight(2).replace("\\*", "*").replace("\\\\", "\\")
    } ^^ { StringLiteral(_) } |
    "<code>" ~> """"[^"]*"""".r <~ "</code>" ^^ {
      _.drop(1).dropRight(1)
    } ^^ { StringLiteral(_, StringLiteralForm.Code) }
  }

  // production literals
  // XXX need to be generalized?
  private lazy val prodLiteral: PL[ProductionLiteral] =
    opt("the production") ~> tagged((word <~ ":") ~ ("[\\[\\]A-Za-z]+".r)) ^^ {
      case l ~ r => ProductionLiteral(l, r)
    }

  // error object literals
  lazy val errObjLiteral: PL[ErrorObjectLiteral] =
    lazy val errorName = "*" ~> word.filter(_.endsWith("Error")) <~ "*" ^^ {
      ErrorObjectLiteral(_)
    }
    "a newly created" ~> errorName <~ "object"

  // clamping expression
  lazy val clampExpr: PL[ClampExpression] =
    "the result of clamping" ~> expr ~
    ("between" ~> expr) ~ ("and" ~> expr) ^^ {
      case t ~ l ~ u => ClampExpression(t, l, u)
    }

  // mathematical operation expressions
  lazy val mathOpExpr: PL[MathOpExpression] =
    opt("the result of") ~ opt("the") ~> {
      import MathOpExpressionOperator.*
      "negation of" ~> baseCalcExpr ^^ {
        case e => MathOpExpression(Neg, List(e))
      } | ("sum of" ~> baseCalcExpr) ~ ("and" ~> baseCalcExpr) ^^ {
        case l ~ r => MathOpExpression(Add, List(l, r))
      } | ("product of" ~> baseCalcExpr) ~ ("and" ~> baseCalcExpr) ^^ {
        case l ~ r => MathOpExpression(Mul, List(l, r))
      } | ("difference" ~> baseCalcExpr) ~ ("minus" ~> baseCalcExpr) ^^ {
        case l ~ r => MathOpExpression(Sub, List(l, r))
      } | baseCalcExpr ~ ("raised to the power" ~> baseCalcExpr) ^^ {
        case l ~ r => MathOpExpression(Pow, List(l, r))
      } | ("raising" ~> baseCalcExpr) ~ ("to the" ~> baseCalcExpr <~ "power") ^^ {
        case l ~ r => MathOpExpression(Pow, List(l, r))
      } | "subtracting 1 from the exponential function of" ~> baseCalcExpr ^^ {
        case e => MathOpExpression(Expm1, List(e))
      } | "cosine of" ~> baseCalcExpr ^^ {
        case e => MathOpExpression(Cos, List(e))
      } | "cube root of" ~> baseCalcExpr ^^ {
        case e => MathOpExpression(Cbrt, List(e))
      } | "exponential function of" ~> baseCalcExpr ^^ {
        case e => MathOpExpression(Exp, List(e))
      } | "hyperbolic cosine of" ~> baseCalcExpr ^^ {
        case e => MathOpExpression(Cosh, List(e))
      } | "hyperbolic sine of" ~> baseCalcExpr ^^ {
        case e => MathOpExpression(Sinh, List(e))
      } | "hyperbolic tangent of" ~> baseCalcExpr ^^ {
        case e => MathOpExpression(Tanh, List(e))
      } | "inverse cosine of" ~> baseCalcExpr ^^ {
        case e => MathOpExpression(Acos, List(e))
      } | "inverse hyperbolic cosine of" ~> baseCalcExpr ^^ {
        case e => MathOpExpression(Acosh, List(e))
      } | "inverse hyperbolic sine of" ~> baseCalcExpr ^^ {
        case e => MathOpExpression(Asinh, List(e))
      } | "inverse hyperbolic tangent of" ~> baseCalcExpr ^^ {
        case e => MathOpExpression(Atanh, List(e))
      } | "inverse sine of" ~> baseCalcExpr ^^ {
        case e => MathOpExpression(Asin, List(e))
      } | ("inverse tangent of the quotient" ~> baseCalcExpr) ~
      ("/" ~> baseCalcExpr) ^^ {
        case x ~ y => MathOpExpression(Atan2, List(x, y))
      } | "inverse tangent of" ~> baseCalcExpr ^^ {
        case e => MathOpExpression(Atan, List(e))
      } | "sine of" ~> baseCalcExpr ^^ {
        case e => MathOpExpression(Sin, List(e))
      } | "square root of" ~> baseCalcExpr ^^ {
        case e => MathOpExpression(Sqrt, List(e))
      } | "tangent of" ~> baseCalcExpr ^^ {
        case e => MathOpExpression(Tan, List(e))
      }
    }

  // bitwise expressions
  lazy val bitwiseExpr: PL[BitwiseExpression] =
    import BitwiseExpressionOperator.*
    val op: Parser[BitwiseExpressionOperator] =
      "bitwise AND" ^^^ BAnd |
      "bitwise inclusive OR" ^^^ BOr |
      "bitwise exclusive OR (XOR)" ^^^ BXOr
    ("the result of applying the" ~> op) ~
    ("operation to" ~> expr) ~
    ("and" ~> expr) ^^ { case op ~ l ~ r => BitwiseExpression(l, op, r) }

  // metalanguage invocation expressions
  lazy val invokeExpr: PL[InvokeExpression] =
    invokeAOExpr |
    invokeNumericExpr |
    invokeClosureExpr |
    invokeAMExpr |
    invokeSDOExpr

  private def withTagForInvoke[T, U](
    func: Parser[T],
    args: Parser[U],
  ): Parser[(T, U, HtmlTag)] = {
    withTag(func ~ args) ^^ {
      case Tagged(x ~ as, _, f) => (x, as, HtmlTag.AfterCall(f.head._1))
    } |
    withTag(func) ~ args ^^ {
      case Tagged(x, t, f) ~ as => (x, as, HtmlTag.BeforeCall(f.head._1))
    } |
    func ~ args ^^ {
      case x ~ as => (x, as, HtmlTag.None)
    }
  }

  // arguments for invocation epxressions
  lazy val invokeArgs: P[List[Expression]] = ("(" ~> repsep(expr, ",") <~ ")")

  // abstract operation (AO) invocation expressions
  lazy val invokeAOExpr: PL[InvokeAbstractOperationExpression] =
    // handle emu-meta tag
    withTagForInvoke(opName, invokeArgs) ^^ {
      case (x, as, tag) => InvokeAbstractOperationExpression(x, as, tag)
    }

  // names for operations
  lazy val opName: Parser[String] =
    "[a-zA-Z][a-zA-Z0-9/]*".r.filter(!mathFuncNames.contains(_))

  lazy val shorthandName: Parser[String] =
    opName <~ guard(elem('('))

  lazy val mathFuncNames: Set[String] = Set(
    "max",
    "min",
    "abs",
    "floor",
    "log10",
    "log2",
    "ln",
    "truncate",
  )

  // numeric method invocation expression
  lazy val invokeNumericExpr: PL[InvokeNumericMethodExpression] =
    numericName ~ ("::" ~> "[A-Za-z]+".r) ~ invokeArgs ^^ {
      case t ~ op ~ as => InvokeNumericMethodExpression(t, op, as)
    }
  lazy val numericName: Parser[String] = "Number" | "BigInt"

  // abstract closure invocation expression
  lazy val invokeClosureExpr: PL[InvokeAbstractClosureExpression] =
    variable ~ invokeArgs ^^ {
      case v ~ as =>
        InvokeAbstractClosureExpression(v, as)
    }

  // method invocation expressions
  lazy val invokeAMExpr: PL[InvokeMethodExpression] =
    withTagForInvoke(simpleDotAccess, invokeArgs) ^^ {
      case (a, as, tag) => InvokeMethodExpression(a, as, tag)
    }

  // syntax-directed operation (SDO) invocation expressions
  lazy val invokeSDOExpr: PL[InvokeSyntaxDirectedOperationExpression] =
    lazy val invalid =
      Set("LexicalEnvironment", "VariableEnvironment", "PrivateEnvironment")
    lazy val name = opt("the result of" | "the") ~ camel.filter(!invalid(_))
    lazy val base = "of" ~> (thisParseNodeNtLiteral | refExpr | ntLiteral)

    // normal SDO
    lazy val normalSDOExpr =
      withTag(name ~ base ~ opt(argsPart)) ^^ {
        case Tagged((a ~ x) ~ b ~ as, _, f) =>
          InvokeSyntaxDirectedOperationExpression(
            b,
            x,
            as.getOrElse(Nil),
            a,
            HtmlTag.AfterCall(f.head._1),
          )
      } | name ~ base ~ opt(argsPart) ^^ {
        case (a ~ x) ~ b ~ as =>
          InvokeSyntaxDirectedOperationExpression(
            b,
            x,
            as.getOrElse(Nil),
            a,
            HtmlTag.None,
          )
      }

    // Contains SDO
    lazy val containsSDOExpr =
      calcExpr ~ ("Contains" ~> expr) ^^ {
        case b ~ arg =>
          InvokeSyntaxDirectedOperationExpression(
            b,
            "Contains",
            List(arg),
            None,
            HtmlTag.None,
          )
      }

    normalSDOExpr | containsSDOExpr

  // return-if-abrupt expressions
  lazy val returnIfAbruptExpr: PL[ReturnIfAbruptExpression] =
    ("?" ^^^ true | "!" ^^^ false) ~ baseCalcExpr ^^ {
      case c ~ e => ReturnIfAbruptExpression(e, c)
    }

  // list expressions
  lazy val listExpr: PL[ListExpression] =
    import ListExpressionForm.*
    val inc = "(" ~> ("inclusive" ^^^ true | "exclusive" ^^^ false) <~ ")"
    val asc = "in" ~> ("ascending" ^^^ true | "descending" ^^^ false) <~ "order"
    "«" ~> repsep(expr, ",") <~ "»" ^^ { e =>
      ListExpression(LiteralSyntax(e))
    } |
    "a List whose sole element is" ~> expr ^^ { e =>
      ListExpression(SoleElement(e))
    } |
    (indefArticle ~> exists("new") <~ "empty List") ~ opt("of" ~> word) ^^ {
      case n ~ t => ListExpression(EmptyList(n, t))
    } | "a List of the integers in the interval from" ~>
    (calcExpr ~ inc <~ "to") ~ (calcExpr ~ inc <~ ",") ~ asc ^^ {
      case (f ~ fi) ~ (t ~ ti) ~ a => ListExpression(IntRange(f, fi, t, ti, a))
    }

  // the code unit expression at specific index of a string
  lazy val codeUnitAtExpr: PL[CodeUnitAtExpression] =
    ("the code unit at index" ~> expr) ~
    ("within" ~ opt("the String") ~> expr) ^^ {
      case i ~ b => CodeUnitAtExpression(b, i)
    }

  // string expressions
  lazy val stringExpr: PL[StringExpression] =
    ("the String value consisting solely of" ~> hexLiteral |
    "the String value" ~> expr) ^^ { StringExpression(_) } |
    "the String" ~> refExpr ^^ { StringExpression(_, false) }

  // rarely used expressions
  lazy val specialExpr: PL[Expression] =
    // ClassStaticBlockDefinitionEvaluation
    "the empty sequence of Unicode code points" ^^! StringLiteral(
      "",
      StringLiteralForm.EmptyUnicode,
    ) |
    // MethodDefinitionEvaluation, ClassFieldDefinitionEvaluation
    "an instance of" ~> prodLiteral |
    // NumberBitwiseOp
    "the 32-bit two's complement bit string representing" ~> expr |
    // _TypedArray_
    "the String value of the Constructor Name value specified in" ~
    "<emu-xref href=\"#table-the-typedarray-constructors\"></emu-xref>" ~
    "for this" ~> word <~ "constructor" ^^ { StringLiteral(_) }

  // not yet supported expressions
  lazy val yetExpr: PL[YetExpression] =
    ".+".r ~ opt(block) ^^ { case s ~ b => YetExpression(s, b) }

  // ---------------------------------------------------------------------------
  // metalanguage conditions
  // ---------------------------------------------------------------------------
  given cond: PL[Condition] = {
    import CompoundConditionOperator.*

    // build a right-associative compound condition at one precedence level
    def compound(
      base: P[Condition],
      op: Parser[CompoundConditionOperator],
    ): Parser[Condition] = {
      lazy val next = op ~ (opt("if") ~> base)
      lazy val listed = rep1(base <~ opt(",")) ~ next
      lazy val chained = base ~ rep1(opt(",") ~> next)

      listed ^^ {
        case ls ~ (op ~ r) =>
          ls.foldRight(r) {
            case (l, r) => CompoundCondition(l, op, r)
          }
      } ||| chained ^^ {
        case l ~ rs =>
          def loop(
            left: Condition,
            rest: List[CompoundConditionOperator ~ Condition],
          ): Condition = rest match
            case Nil            => left
            case (op ~ r) :: rs => CompoundCondition(left, op, loop(r, rs))
          loop(l, rs)
      }
    }

    // precedence (high to low): primary > and > or > implication
    lazy val primary: P[Condition] =
      ("(" ~> cond <~ ")") ||| baseCond

    def level(
      base: P[Condition],
      op: Parser[CompoundConditionOperator],
    ): P[Condition] = compound(base, op) ||| base

    lazy val andCond: P[Condition] = level(primary, "and" ^^^ And)
    lazy val orCond: P[Condition] = level(andCond, "or" ^^^ Or)
    lazy val implyCond: P[Condition] =
      "If" ~> compound(orCond, "then" ^^^ Imply)

    implyCond ||| orCond
  }.named("lang.Condition")

  // base conditions
  lazy val baseCond: PL[Condition] =
    extraCond |||
    specialCond |||
    containsCond |||
    startsWithCond |||
    inclusiveIntervalCond |||
    binCond |||
    isAreCond |||
    predCond |||
    productionCond |||
    hasBindingCond |||
    hasFieldCond |||
    typeCheckCond |||
    exprCond

  // expression conditions
  lazy val exprCond: PL[ExpressionCondition] = expr ^^ {
    ExpressionCondition(_)
  }

  // type check conditions
  lazy val typeCheckCond: PL[TypeCheckCondition] =
    expr ~ isEither(singleLangType) ^^ {
      case e ~ (n ~ t) => TypeCheckCondition(e, n, t)
    }

  // field inclusion conditions
  lazy val hasFieldCond: PL[HasFieldCondition] =
    lazy val field =
      indefArticle ~> expr ^^ { List(_) } | repsep(expr, sep("and"))

    import HasFieldConditionForm.*
    lazy val form =
      "field" ^^^ Field |
      "internal method" ^^^ InternalMethod |
      "internal slot" ^^^ InternalSlot

    lazy val fieldType = opt("whose value is" ~ indefArticle ~> langType)
    (ref <~ opt("also")) ~ hasNeg ~ field ~ (form <~ opt("s")) ~ fieldType ^^ {
      case r ~ n ~ f ~ m ~ t => HasFieldCondition(r, n, f, m, t)
    }

  // binding includsion conditions
  lazy val hasBindingCond: PL[HasBindingCondition] =
    // GeneratorValidate
    ref ~ hasNeg ~ ("a binding for" ~> expr) ^^ {
      case r ~ n ~ f => HasBindingCondition(r, n, f)
    }

  // production conditions
  // Ex: If _x_ is <emu-grammar>Statement : LabelledStatement</emu-grammar>, ...
  lazy val productionCond: PL[ProductionCondition] =
    (expr <~ "is" ~ opt("an instance of")) ~ prodLiteral ^^ {
      case nt ~ prod => ProductionCondition(nt, prod.lhs, prod.rhs) // TODO
    }

  // predicate conditions
  lazy val predCond: PL[PredicateCondition] =
    import PredicateConditionOperator.*
    lazy val op: Parser[PredicateConditionOperator] =
      "finite" ^^^ Finite |
      "a finite Number" ^^^ FiniteNumber |
      "a non-zero finite Number" ^^^ NonZeroFiniteNumber |
      "even" ^^^ Even |
      "odd" ^^^ Odd |
      "an even integral Number" ^^^ EvenIntegralNumber |
      "an odd integral Number" ^^^ OddIntegralNumber |
      "a normal completion" ^^^ Normal |
      "an abrupt completion" ^^^ Abrupt |
      "a throw completion" ^^^ Throw |
      "a return completion" ^^^ Return |
      "a break completion" ^^^ Break |
      "a continue completion" ^^^ Continue |
      "never an abrupt completion" ^^^ NeverAbrupt |
      "duplicate entries" ^^^ Duplicated |
      "present" ^^^ Present |
      ("empty" | "an empty List") ^^^ Empty |
      "strict mode code" ^^^ StrictMode |
      "an array index" ^^^ ArrayIndex |
      "the token `false`" ^^^ FalseToken |
      "the token `true`" ^^^ TrueToken |
      "a data property" ^^^ DataProperty |
      "an accessor property" ^^^ AccessorProperty |
      "a fully populated Property Descriptor" ^^^ FullyPopulated |
      "an instance of a nonterminal" ^^^ Nonterminal

    lazy val pluralOp: Parser[PredicateConditionOperator] =
      "finite and non-zero" ^^^ NonZeroFiniteNumber |
      "finite Numbers" ^^^ FiniteNumber |
      "non-zero finite Numbers" ^^^ NonZeroFiniteNumber |
      "finite" ^^^ Finite

    lazy val neg: Parser[Boolean] =
      isNeg | ("contains" | "has") ~> ("any" ^^^ false | "no" ^^^ true)

    expr ~ neg ~ op ^^ {
      case r ~ n ~ o => PredicateCondition(List(r), n, o)
    } | (opt("both") ~> expr) ~ ("and" ~> expr) ~ areNeg ~ pluralOp ^^ {
      case l ~ r ~ n ~ o => PredicateCondition(List(l, r), n, o)
    }

  // `A is/are B` condition
  lazy val isAreCond: PL[IsAreCondition] =
    lazy val left: P[List[Expression]] =
      (opt("both") ~> expr) ~ ("and" ~> expr) <~ guard("are") ^^ {
        case e0 ~ e1 => List(e0, e1)
      } |
      expr <~ guard("is") ^^ { List(_) } |
      partialCodeUnitsExpr.filter(_.count.isDefined) <~ guard("are") ^^ {
        List(_)
      }

    lazy val neg: P[Boolean] = isNeg | areNeg
    lazy val right: P[Boolean ~ List[Expression]] = either(neg, expr)

    left ~ right ^^ { case l ~ (n ~ r) => IsAreCondition(l, n, r) }

  // binary conditions
  lazy val binCond: PL[BinaryCondition] =
    import BinaryConditionOperator.*
    lazy val op: Parser[BinaryConditionOperator] =
      "≠" ^^^ NEq |
      "=" ^^^ Eq |
      "≤" ^^^ LessThanEqual |
      "<" ^^^ LessThan |
      "≥" ^^^ GreaterThanEqual |
      ">" ^^^ GreaterThan |
      "is the same sequence of code units as" ^^^ SameCodeUnits
    expr ~ op ~ expr ^^ { case l ~ o ~ r => BinaryCondition(l, o, r) }

  // `starts with` conditions
  lazy val startsWithCond: PL[StartsWithCondition] =
    lazy val digits = "followed by" ~> int <~ "or more decimal digits"
    (expr <~ "starts with") ~ expr ~ opt(digits) ^^ {
      case e ~ p ~ d => StartsWithCondition(e, p, d)
    }

  // inclusive interval conditions
  lazy val inclusiveIntervalCond: PL[InclusiveIntervalCondition] = {
    expr ~ isNeg ~ ("in the inclusive interval from" ~> expr) ~ ("to" ~> expr)
  } ^^ {
    case l ~ n ~ f ~ t => InclusiveIntervalCondition(l, n, f, t, true)
  } | {
    (expr <~ "≤") ~ expr ~ ("≤" ~> expr)
  } ^^ {
    case f ~ l ~ t => InclusiveIntervalCondition(l, false, f, t, false)
  }

  // `contains` conditions
  lazy val containsCond: PL[ContainsCondition] = {
    expr ~
    ("does not contain" ^^^ true | "contains" ^^^ false) ~
    containsTarget
  } ^^ { case l ~ n ~ e => ContainsCondition(l, n, e) }
  lazy val containsTarget: P[ContainsConditionTarget] =
    import ContainsConditionTarget.*
    lazy val exprTarget = expr ^^ { Expr(_) }
    lazy val targetType = "an element" ^^^ None | langType ^^ Some.apply
    lazy val whoseFieldTarget = {
      (targetType <~ "whose") ~
      ("[[" ~> word <~ "]]") ~
      ("is" ~> expr)
    } ^^ { case t ~ f ~ e => WhoseField(t, f, e) }
    lazy val nonRadixDigitTarget =
      ("a code unit that is not a radix-" ~> expr <~ "digit") ^^ {
        NonRadixDigit(_)
      }
    lazy val suchThatTarget = {
      targetType ~
      variable ~
      ("such that" ~> cond)
    } ^^ { case t ~ x ~ c => SuchThat(t, x, c) }
    nonRadixDigitTarget |||
    suchThatTarget |||
    whoseFieldTarget |||
    exprTarget

  // rarely used conditions
  // TODO clean-up
  lazy val specialCond: PL[Condition] = {
    // ResolveBinding
    "the source text matched by the syntactic production" ~
    "that is being evaluated is contained in strict mode code"
  } ^^! getExprCond(TrueLiteral()) | {
    // Script.IsStrict (assume strict)
    "the Directive Prologue of |ScriptBody| contains a Use Strict Directive"
  } ^^! getExprCond(TrueLiteral()) | {
    // PropertyDefinition[2,0].PropertyDefinitionEvaluation
    "this |PropertyDefinition| is contained within" ~
    "a |Script| that is being evaluated for JSON.parse" ~
    guard(",")
  } ^^! getExprCond(FalseLiteral()) | {
    // CreatePerIterationEnvironment
    expr <~ "has any elements"
  } ^^ { e =>
    PredicateCondition(List(e), true, PredicateConditionOperator.Empty)
  } | {
    // %ForInIteratorPrototype%.next
    ("there does not exist an element" ~> variable) ~
    ("of" ~> expr) ~
    ("such that" ~> cond)
  } ^^ {
    case x ~ l ~ c =>
      ContainsCondition(l, true, ContainsConditionTarget.SuchThat(None, x, c))
  } | {
    // CallExpression[0,0].Evaluation
    expr <~ "has no elements"
  } ^^ { e =>
    PredicateCondition(List(e), false, PredicateConditionOperator.Empty)
  } | {
    // ArraySpeciesCreate, SameValueNonNumeric
    expr ~ ("and" ~> expr) ~ areNeg <~ "the same" ~ opt(langType) ~ opt("value")
  } ^^ { case l ~ r ~ n => IsAreCondition(List(l), n, List(r)) } | {
    // SameValueNonNumeric, GeneratorValidate
    expr ~ (isNeg <~ ("the same" ~ opt(langType) ~ opt("value") ~ "as")) ~ expr
  } ^^ { case l ~ n ~ r => IsAreCondition(List(l), n, List(r)) } | {
    // SameValue
    expr ~ (isNeg <~ "different from" ^^ { !_ }) ~ expr
  } ^^ { case l ~ n ~ r => IsAreCondition(List(l), n, List(r)) } | {
    // IsLessThan
    (variable <~ "or") ~ variable ~ isNeg ~ literal
  } ^^ {
    case v0 ~ v1 ~ n ~ e =>
      CompoundCondition(
        IsAreCondition(List(getRefExpr(v0)), n, List(e)),
        CompoundConditionOperator.Or,
        IsAreCondition(List(getRefExpr(v1)), n, List(e)),
      )
  } | {
    ref ~ isNeg <~ "a strict binding"
  } ^^ {
    case r ~ n =>
      IsAreCondition(
        List(ReferenceExpression(Access(r, "__STRICT__"))),
        n,
        List(TrueLiteral()),
      )
  } | {
    ref ~ ("has been" ^^^ false | "has not" ~ opt("yet") ~ "been" ^^^ true) <~
    "initialized"
  } ^^ {
    case r ~ n =>
      IsAreCondition(
        List(ReferenceExpression(Access(r, "__INITIALIZED__"))),
        n,
        List(TrueLiteral()),
      )
  } | {
    // InitializeHostDefinedRealm
    "the host requires use of a specific object to serve as _realm_'s global object" |
    "the host requires that the `this` binding in _realm_'s global scope return an object other than the global object"
  } ^^! getExprCond(
    FalseLiteral(),
  ) | {
    // PropertyDefinitionEvaluation
    // NOTE if JSON.parse is supported, then the next line should be handled properly
    "this |PropertyDefinition| is contained within a |Script| that is being evaluated for ParseJSON (see step <emu-xref href=\"#step-json-parse-eval\"></emu-xref> of ParseJSON)"
  } ^^! getExprCond(FalseLiteral())

  // not yet supported conditions
  def yetCond(post: String): PL[Condition] = s".+$post".r ^^ { str =>
    val s = str.stripSuffix(post)
    ExpressionCondition(YetExpression(s, None))
  }

  // ---------------------------------------------------------------------------
  // metalanguage references
  // ---------------------------------------------------------------------------
  given ref: PL[Reference] = {
    extraRef |
    ("the binding for" ~> expr <~ "in") ~ ref ^^ {
      case b ~ r => BindingLookup(r, b)
    } | ("the" ~> nt <~ "of") ~ ref ^^ {
      case n ~ r => NonterminalLookup(r, n)
    } | ("the" ~> ("first" ^^^ true | "last" ^^^ false) <~
    "element" ~ "of") ~ ref ^^ {
      case f ~ r => PositionalElement(r, f)
    } | "the value of" ~> ref ^^ {
      case r => ValueOf(r)
      // GetPrototypeFromConstructor
    } | (variable <~ "'s intrinsic object named") ~ expr ^^ {
      case r ~ e => IntrinsicObject(r, e)
    } | ofAccess | apoAccess | termRef
  }.named("lang.Reference")

  // variables
  lazy val variable: PL[Variable] = extraVariable | (opt(nt) ~ "_[^_]+_".r ^^ {
    case n ~ s => Variable(s.substring(1, s.length - 1), n)
  })

  // base references
  lazy val baseRef: PL[Reference] = variable ~ rep(
    "." ~> nameWithKind ^^ { case (n, k) => Access(_, n, k, AccessForm.Dot) } |
    ".[[" ~> intr <~ "]]" ^^ { case i => IntrinsicField(_, i) } |
    "[" ~> expr <~ "]" ^^ { case i => IndexLookup(_, i) },
  ) ^^ { case b ~ cs => cs.foldLeft(b: Reference) { case (r, c) => c(r) } }

  lazy val simpleDotAccess: PL[Access] = variable ~ ("." ~> nameWithKind) ^^ {
    case b ~ (n, k) => Access(b, n, k, AccessForm.Dot)
  }

  // term references
  lazy val termRef: PL[Reference] =
    "the running execution context" ^^! {
      RunningExecutionContext()
    } | "the current Realm Record" ^^! {
      CurrentRealmRecord()
      // built-in functions
    } | "the active function object" ^^! {
      ActiveFunctionObject()
      // AsyncGeneratorYield
    } | "the second to top element of the execution context stack" ^^! {
      SecondExecutionContext()
      // AgentSignifier or AgentCanSuspend
    } | "the Agent Record of the surrounding agent" ^^! {
      AgentRecord()
    } | baseRef

  // helper parsers for accesses
  private lazy val nameWithKind: Parser[(String, AccessKind)] =
    val invalid = Set("Otherwise", "If", "Else", "Return", "Throw")
    val name = camel.filter(!invalid(_))
    import AccessKind.*
    "[[" ~> word <~ "]]" ^^ (_ -> Field) |
    name ~ exists("component") ^^ { case x ~ p => x -> Component(p) }

  // of-style access
  lazy val ofAccess: PL[Access] = ("the" ~> nameWithKind <~ "of") ~ ref ^^ {
    case (n, k) ~ b => Access(b, n, k, AccessForm.Of)
  }

  // apostrophe-style access
  lazy val apoAccess: PL[Access] =
    lazy val desc =
      "attribute" | // OrdinaryGetOwnProperty
      "value" // SetFunctionName, SymbolDescriptiveString
    termRef ~ ("'s" ~> nameWithKind) ~ opt(desc) ^^ {
      case b ~ (n, k) ~ d => Access(b, n, k, AccessForm.Apo(d))
    }

  // ---------------------------------------------------------------------------
  // metalanguage intrinsics
  // ---------------------------------------------------------------------------
  given intr: PL[Intrinsic] = {
    opt("the intrinsic function") ~ "%" ~> not("Symbol.") ~> (word ~ rep(
      "." ~> word,
    )) <~ "%" ^^ {
      case b ~ ps => Intrinsic(b, ps)
    }
  }.named("lang.Intrinsic")

  // ---------------------------------------------------------------------------
  // metalanguage types
  // ---------------------------------------------------------------------------
  // metalanguage types with unknown types
  given langTypeWithUnknown: PL[Type] = {
    (
      langTy <~ guard(opt(",") ~ EOL | "[_:]".r) |
      unknownTy
    ) ^^ { Type(_) }
  }.named("lang.Type")

  /** Metalanguage Types
    *
    * Reference: https://github.com/tc39/ecmarkup/blob/main/src/type-parser.ts
    */
  lazy val langType: PL[Type] = {
    langTy ^^ { Type(_) }
  }.named("lang.Type")

  lazy val singleLangType: PL[Type] = {
    singleLangTy ^^ { Type(_) }
  }.named("lang.Type (single)")

  // types
  lazy val langTy: P[Ty] = multi(valueTy, either = false) | specialTy
  lazy val singleLangTy: P[Ty] = singleValueTy | specialTy

  // unknown types
  lazy val unknownTy: P[Ty] = "([^,_]|, )+".r ^^ {
    case "unknown" => UnknownTy(None)
    case s         => UnknownTy(Some(s.trim))
  }

  // value types
  lazy val valueTy: P[ValueTy] = multi(singleValueTy)
  lazy val singleValueTy: P[ValueTy] = singleCompTy | singlePureValueTy

  // completion record types
  lazy val compTy: P[ValueTy] = multi(singleCompTy)
  lazy val singleCompTy: P[ValueTy] =
    "a Completion Record" ^^^ CompT |
    "a normal completion containing" ~> pureValueTy ^^ { NormalT(_) } |
    "a normal completion" ^^^ NormalT |
    "a throw completion" ^^^ AbruptT("throw") |
    "a return completion" ^^^ AbruptT("return") |
    "an abrupt completion" ^^^ AbruptT

  // pure value types
  lazy val pureValueTy: P[ValueTy] = multi(singlePureValueTy)
  lazy val singlePureValueTy: P[ValueTy] =
    (listTy | cloTy | astTy | grammarSymbolTy | simpleTy) ||| recordTy

  // named record types
  lazy val recordTy: P[ValueTy] =
    "Record" ~ "{" ~> repsep(fieldLiteral, ",") <~ "}" ^^ {
      case fs => RecordT("", fs.map(_.name -> AnyT).toMap)
    } | opt(indefArticle) ~> {
      "function object" ^^^ FunctionT |
      "constructor" ^^^ ConstructorT |
      "Data Block" ^^^ DataBlockT | (
        "ordinary object" |
        "ECMAScript function object" |
        "built-in function object" |
        "Array exotic object" ^^^ "Array" |
        "arguments exotic object" |
        "String exotic object" |
        "Proxy exotic object" |
        "bound function exotic object" |
        "immutable prototype exotic object" |
        "module namespace exotic object" |
        "mutable binding" |
        "execution context" |
        "Module Namespace Object" ^^^ "ModuleNamespaceExoticObject" |
        "error"
      ) ^^ { normRecordT(_) } |||
      rep1(camel) ^^ { case ss => normRecordT(ss.mkString(" ")) }
    } <~ opt("s")

  // list types
  lazy val listTy: P[ValueTy] =
    opt(indefArticle) ~ "List of" ~> pureValueTy ^^ { ListT(_) }

  // closure types
  // TODO more details
  lazy val cloTy: P[ValueTy] =
    "an Abstract Closure with no parameters" ^^! CloT

  // AST types
  lazy val astTy: P[ValueTy] =
    val singleAstTy = opt(article) ~> nt <~ opt("Parse Node")
    opt(article) ~ "Parse Node" ~ opt("s") ^^^ AstT |
    rep1sep(singleAstTy, sep("or")) ^^ { ss => AstT(ss.toSet) }

  // grammar symbol types
  lazy val grammarSymbolTy: P[ValueTy] = "a grammar symbol" ^^^ GrammarSymbolT

  // simple types
  lazy val simpleTy: P[ValueTy] = opt(indefArticle) ~> {
    "Number" ^^^ NumberT |
    "BigInt" ^^^ BigIntT |
    "Boolean" ^^^ BoolT |
    "String" ~ opt("which is[^,]*".r) ^^^ StrT |
    "*undefined*" ^^^ UndefT |
    "*null*" ^^^ NullT |
    "*false*" ^^^ FalseT |
    "*true*" ^^^ TrueT |
    "integer" ^^^ IntT |
    "non-negative integer" ^^^ NonNegIntT |
    // TODO See https://tc39.es/ecma262/2024/#sec-typedarray-objects
    // "TypedArray element type" ^^^ EnumT(
    //   "int8",
    //   "uint8",
    //   "uint8clamped",
    //   "int16",
    //   "uint16",
    //   "int32",
    //   "uint32",
    //   "bigint64",
    //   "biguint64",
    //   "float32",
    //   "float64",
    // ) |
    "negative integer" ^^^ NegIntT |
    "non-positive integer" ^^^ NonPosIntT |
    "positive integer" ^^^ PosIntT |
    "positive number" ^^^ PosNumberT |
    "non-negative number" ^^^ NonNegNumberT |
    "non-positive number" ^^^ NonPosNumberT |
    "negative number" ^^^ NegNumberT |
    decimal ^^ { MathT(_) } |
    "+∞" ^^^ PosInfinityT |
    "-∞" ^^^ NegInfinityT |
    "ECMAScript language value" ^^^ ESValueT |
    "internal slot name" ^^^ StrT |
    "Array" ^^^ ArrayT |
    "TypedArray" ^^^ TypedArrayT |
    opt("initialized") ~ "RegExp" ~ opt("instance") ^^^ RegExpT |
    "non-negative integral Number" ^^^ NumberNonNegIntT |
    "*NaN*" ^^! NaNT |
    "integral Number" ^^^ NumberIntT |
    "property key" ^^^ (StrT || SymbolT) |
    "property name" ^^^ StrT |
    "~" ~> "[-+a-zA-Z0-9]+".r <~ "~" ^^ { EnumT(_) }
  } <~ opt("s")

  // rarely used expressions
  lazy val specialTy: P[Ty] = opt(indefArticle) ~> {
    "List of" ~> word ^^ {
      case s => UnknownTy(s"List of $s")
    } | (nt | tname) ^^ {
      case s => UnknownTy(s)
    }
  }

  // type name
  lazy val tname: P[String] = {
    opt("ECMAScript code") ~ "execution context" ^^^ "ExecutionContext" |
    "\\w+ Environment Record".r |
    "[a-zA-Z ]+ object".r
  } ||| rep1(camel) ^^ { case ss => ss.mkString(" ") }

  // ---------------------------------------------------------------------------
  // private helpers
  // ---------------------------------------------------------------------------
  // end of step
  trait StepUpdater { def apply[T <: Step](s: T): T }
  private lazy val end: Parser[StepUpdater] =
    // todo: check existence of spaces & pass to stringifier
    val pre =
      "\\(.*\\)".r ^^ { " " + _ } |
      "as defined in" ~> withTag("") ^^ {
        case b => " as defined in " + b.tagString
      } |
      "; that is[^.]*".r |
      ""
    val post = opt {
      note ^^ { "NOTE: " + _ } |
      "\\(.*\\)".r |
      "This may be.*".r |
      "If .* is returned\\.".r
    } ^^ { _.getOrElse("") }
    pre ~ ("." <~ upper | ";") ~ post ^^ {
      case pre ~ punct ~ post =>
        new StepUpdater {
          def apply[T <: Step](s: T): T =
            s.prefix = pre
            s.endingChar = punct
            s.postfix = post
            s
        }
    }

  // end with expression
  private lazy val endWithExpr: Parser[(Expression, StepUpdater)] =
    (expr ~ end) ^^ { case x ~ f => (x, f) } |
    multilineExpr ^^ {
      case x => (x, new StepUpdater { def apply[T <: Step](s: T) = s })
    }

  private def normRecordT(s: String): ValueTy = Type.normalizeName(s) match
    case "Record" => RecordT
    case name     => RecordT(name)

  private def multi(parser: P[ValueTy], either: Boolean = true): P[ValueTy] =
    val multiParser = (if (either) "either" else "") ~> {
      rep1sep(parser, ",") ~ (sep("or") ~> parser)
    } ^^ { case ts ~ t => ts.foldLeft(t)(_ || _) }
    multiParser | parser

  // html tags
  case class Tagged[T](content: T, tag: String, fields: Map[String, String]) {
    def tagString: String =
      val fieldStr = fields.foldLeft("") { (acc, entry) =>
        acc + s" ${entry._1}=\"${entry._2}\""
      }
      s"<$tag$fieldStr></$tag>"
  }
  private def tagged[T](parser: Parser[T]): Parser[T] =
    val tagStart: Parser[String] = "<[^>]+>".r
    val tagEnd: Parser[String] = "</[a-z-]+>".r
    opt(tagStart) ~> parser <~ opt(tagEnd)
  private def withTag[T](parser: Parser[T]): Parser[Tagged[T]] =
    val name = "[a-z-]+".r
    val str = "\"[^\"]*\"".r
    val fields = rep(name ~ opt("=" ~> str)) ^^ {
      _.map { case f ~ v => f -> v.fold("")(_.drop(1).dropRight(1)) }.toMap
    }
    ("<" ~> name) ~ (fields <~ ">") ~ parser ~ ("</" ~> name <~ ">") ^? {
      case l ~ fs ~ c ~ r if l == r => Tagged(c, l, fs)
    }

  // TODO: return html class info
  lazy val xrefId: P[String] = withTag("") ^? {
    case Tagged("", "emu-xref", fs)
        if fs.get("href").exists(_.startsWith("#")) =>
      fs("href").drop(1)
  }

  // nonterminals
  private lazy val nt: Parser[String] = "|" ~> word <~ "|"

  // ordinal
  private lazy val ordinal: Parser[Int] =
    word.map(_.toIntFromOrdinal).filter(_.isDefined).map(_.get)

  // separators
  private def sep(s: Parser[Any]): Parser[Any] = (
    "," ~ s | s | ","
  )

  // verbs
  private def either[T](
    b: Parser[Boolean],
    p: Parser[T],
  ): Parser[Boolean ~ List[T]] =
    lazy val compoundGuard = guard(not("is" | "<" | ">" | "(" | "of"))
    ((b ^^ { !_ }) <~ "neither") ~ repsep(p, sep("nor")) |
    (b <~ "either") ~ p ~ ("or" ~> p) ^^ {
      case b ~ p0 ~ p1 => new ~(b, List(p0, p1))
    } |
    (b <~ opt("either" | "one of")) ~ repsep(p <~ compoundGuard, sep("or")) |
    b ~ p ^^ { case b ~ p => new ~(b, List(p)) }
  private def isEither[T](p: Parser[T]): Parser[Boolean ~ List[T]] =
    either(isNeg, p)
  private def hasEither[T](p: Parser[T]): Parser[Boolean ~ List[T]] =
    either(hasNeg, p)
  private def isNeg: Parser[Boolean] =
    "is not" ^^^ true | "is" ^^^ false
  private def areNeg: Parser[Boolean] =
    ("are both not" | "are not") ^^^ true |
    ("are both" | "are") ^^^ false
  private def hasNeg: Parser[Boolean] =
    ("does not already have" | "does not have") ^^^ true |
    "has" ^^^ false

  // arguments part
  lazy val argsPart = "with" ~> (
    "no arguments" ^^^ Nil |
    ("arguments" | "argument") ~> repsep(expr, sep("and"))
  )

  // helper for creating expressions, conditions
  private def getRefExpr(r: Reference): Expression = ReferenceExpression(r)
  private def getExprCond(e: Expression): Condition = ExpressionCondition(e)

  // literal for mathematical one
  private val one = DecimalMathValueLiteral(1)

  // article
  private val indefArticle = "an " | "a "
  private val article = "a " | "an " | "the "

  // check existence
  def exists[T](p: Parser[T]): Parser[Boolean] = opt(p) ^^ { _.isDefined }
}
