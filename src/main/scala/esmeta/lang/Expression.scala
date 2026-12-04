package esmeta.lang

import esmeta.lang.util.*
import esmeta.util.DoubleEquals

// metalanguage expressions
sealed trait Expression extends Syntax
object Expression extends Parser.From(Parser.expr)

// string concatenation expressions
case class StringConcatExpression(exprs: List[Expression]) extends Expression

// list concatenation expressions
case class ListConcatExpression(exprs: List[Expression]) extends Expression

// shallow copy expressions
case class CopyExpression(
  expr: Expression,
  form: CopyExpressionForm = CopyExpressionForm.Plain,
) extends Expression
enum CopyExpressionForm:
  case Plain, TheList, ListElements

// record expressions
case class RecordExpression(
  tname: String,
  fields: List[(FieldLiteral, Expression)],
  form: RecordExpressionForm,
) extends Expression
enum RecordExpressionForm:
  case SyntaxLiteral(prefix: Option[String])
  case Text
  case TextWithNoElement(prefix: String, postfix: Option[String])

// `length of <string>` expressions
case class LengthExpression(expr: Expression) extends Expression

// `substring of` expressions
case class SubstringExpression(
  expr: Expression,
  from: Expression,
  to: Option[Expression],
  index: Boolean = false, // `from index _i_`
) extends Expression

// repeat expressions
case class RepeatExpression(
  expr: Expression,
  count: Expression,
  form: RepeatExpressionForm,
) extends Expression
enum RepeatExpressionForm:
  // the String value that is made from _n_ copies of _S_ appended together
  case Copies
  // the String value consisting of _n_ occurrences of _S_
  case Consisting
  // the String value containing _n_ occurrences of _S_
  case Containing
  // _n_ occurrences of _S_
  case Occurrences
  // the String value consisting of repeated concatenations of _S_ truncated
  // to length _n_
  case Truncated

// conversions between Strings and Lists of code units
case class CodeUnitsExpression(
  expr: Expression,
  form: CodeUnitsExpressionForm,
) extends Expression
enum CodeUnitsExpressionForm:
  // a List consisting of the sequence of code units that are the elements of
  // _S_
  case Sequence
  // a List whose elements are the code units that are the elements of _S_
  case Elements
  // the String value whose code units are the elements of the List _L_
  case FromList

// parts of code units of Strings
// e.g., `the first code unit of _m_` (a single code unit)
// e.g., `the first _k_ - _f_ code units of _m_` (a String)
case class PartialCodeUnitsExpression(
  expr: Expression,
  count: Option[Expression],
  form: PartialCodeUnitsExpressionForm,
) extends Expression
enum PartialCodeUnitsExpressionForm:
  case First, Last, Other, Remaining

// decimal representations of integers as Strings
// e.g., `the String value consisting of the digits of the decimal
// representation of _n_ (in order, with no leading zeroes)`
case class DecimalDigitsExpression(expr: Expression) extends Expression

// the index of the first code unit satisfying the most recent `contains`
// condition (e.g., `the index within _S_ of the first such code unit`)
case class FirstSuchIndexExpression(expr: Expression) extends Expression

// integers represented by Strings in radix-_R_ notation
// e.g., `the integer value that is represented by _Z_ in radix-_R_
// notation, using the letters <b>A</b> through <b>Z</b> and <b>a</b> through
// <b>z</b> for digits with values 10 through 35`
case class RadixIntegerExpression(expr: Expression, radix: Expression)
  extends Expression

// trim expressions
case class TrimExpression(
  expr: Expression,
  leading: Boolean,
  trailing: Boolean,
) extends Expression

// `the number of elements in <list>` expressions
case class NumberOfExpression(
  name: String,
  pre: Option[String],
  expr: Expression,
  exclude: Option[Expression],
) extends Expression

// intrinsic expressions
case class IntrinsicExpression(intr: Intrinsic) extends Expression

// `source text` expressions
case class SourceTextExpression(
  expr: Expression,
) extends Expression

// covered-by expressions
case class CoveredByExpression(code: Expression, rule: Expression)
  extends Expression

// get items ast expressions
case class GetItemsExpression(nt: Expression, expr: Expression)
  extends Expression

// list expressions
case class ListExpression(form: ListExpressionForm) extends Expression
enum ListExpressionForm:
  case LiteralSyntax(entries: List[Expression])
  case SoleElement(entry: Expression)
  case EmptyList(isNewUsed: Boolean, typeDesc: Option[String])
  case IntRange(
    from: CalcExpression,
    isFromInclusive: Boolean,
    to: CalcExpression,
    isToInclusive: Boolean,
    isAscending: Boolean,
  )

// emu-xref expressions
case class XRefExpression(kind: XRefExpressionOperator, id: String)
  extends Expression
enum XRefExpressionOperator extends LangElem:
  case Algo, Definition, InternalMethod, InternalSlots, ParamLength

// the sole element expressions
case class SoleElementExpression(list: Expression) extends Expression

// the code unit expression at a specific index of a string
case class CodeUnitAtExpression(base: Expression, index: Expression)
  extends Expression

// string value
case class StringExpression(
  expr: Expression,
  value: Boolean = true, // `the String value _x_` or `the String _x_`
) extends Expression

// not yet supported expressions
case class YetExpression(str: String, block: Option[Block]) extends Expression

// -----------------------------------------------------------------------------
// metalanguage invocation expressions
// -----------------------------------------------------------------------------
sealed trait InvokeExpression extends CalcExpression

enum HtmlTag:
  case None
  case BeforeCall(c: String)
  case AfterCall(c: String)

// abstract operation (AO) invocation expressions
case class InvokeAbstractOperationExpression(
  name: String,
  args: List[Expression],
  tag: HtmlTag = HtmlTag.None,
) extends InvokeExpression

// numeric method invocation expression
case class InvokeNumericMethodExpression(
  base: String,
  name: String,
  args: List[Expression],
) extends InvokeExpression

// abstract closure invocation expression
case class InvokeAbstractClosureExpression(
  ref: Variable,
  args: List[Expression],
) extends InvokeExpression

// method invocation expressions
case class InvokeMethodExpression(
  access: Access,
  args: List[Expression],
  tag: HtmlTag,
) extends InvokeExpression

// syntax-directed operation (SDO) invocation expressions
case class InvokeSyntaxDirectedOperationExpression(
  base: Expression,
  name: String,
  args: List[Expression],
  prefix: Option[String], // `the result of` or `the`
  tag: HtmlTag,
) extends InvokeExpression

// -----------------------------------------------------------------------------
// metalanguage calculation expressions
// -----------------------------------------------------------------------------
sealed trait CalcExpression extends Expression {
  import BinaryExpressionOperator.*

  /** level of calculation expressions */
  def level: Int = this match
    case BinaryExpression(_, Add | Sub, _, _)       => 0
    case BinaryExpression(_, Mul | Div | Mod, _, _) => 1
    case UnaryExpression(_, _)                      => 2
    case _                                          => 3
}
object CalcExpression extends Parser.From(Parser.calcExpr)

// return-if-abrupt expressions
case class ReturnIfAbruptExpression(
  expr: Expression,
  check: Boolean,
) extends CalcExpression

// reference expressions
case class ReferenceExpression(ref: Reference) extends CalcExpression

// mathematical function expressions
case class MathFuncExpression(
  op: MathFuncExpressionOperator,
  args: List[CalcExpression],
) extends CalcExpression
object MathFuncExpression extends Parser.From(Parser.mathFuncExpr)
enum MathFuncExpressionOperator extends LangElem:
  case Max, Min, Abs, Floor, Log10, Log2, Log, Truncate

// exponentiation expressions
case class ExponentiationExpression(
  base: CalcExpression,
  power: CalcExpression,
) extends CalcExpression

// binary expressions
case class BinaryExpression(
  left: CalcExpression,
  op: BinaryExpressionOperator,
  right: CalcExpression,
  form: BinaryExpressionForm = BinaryExpressionForm.Symbolic,
) extends CalcExpression
enum BinaryExpressionOperator extends LangElem:
  case Add, Sub, Mul, Div, Mod
enum BinaryExpressionForm:
  case Symbolic // `+`, `-`, `×`, `/`, `modulo`
  case Textual // `plus`, `times`

// unary expressions
case class UnaryExpression(
  op: UnaryExpressionOperator,
  expr: CalcExpression,
) extends CalcExpression
enum UnaryExpressionOperator extends LangElem:
  case Neg

// conversion expressions
case class ConversionExpression(
  op: ConversionExpressionOperator,
  expr: Expression,
  form: ConversionExpressionForm,
) extends CalcExpression
enum ConversionExpressionOperator extends LangElem:
  case ToApproxNumber, ToNumber, ToBigInt, ToMath, ToCodeUnit
enum ConversionExpressionForm:
  case SyntaxLiteral
  // e.g. the {{ op }} value that corresponds to {{ expr }}"
  // `the`: article, `that corresponds to`: pre
  case Text(article: String, pre: String)

// -----------------------------------------------------------------------------
// clamp expressions
// -----------------------------------------------------------------------------
case class ClampExpression(
  target: Expression,
  lower: Expression,
  upper: Expression,
) extends Expression
object ClampExpression extends Parser.From(Parser.clampExpr)

// -----------------------------------------------------------------------------
// mathematical operation expressions
// -----------------------------------------------------------------------------
case class MathOpExpression(
  op: MathOpExpressionOperator,
  args: List[CalcExpression],
) extends Expression
object MathOpExpression extends Parser.From(Parser.mathOpExpr)
enum MathOpExpressionOperator extends LangElem:
  case Neg, Add, Sub, Mul, Pow
  case Expm1, Cos, Cbrt, Exp, Cosh, Sinh, Tanh, Acos, Acosh
  case Asinh, Atanh, Asin, Atan2, Atan, Sin, Sqrt, Tan

// -----------------------------------------------------------------------------
// bitwise expressions
// -----------------------------------------------------------------------------
case class BitwiseExpression(
  left: Expression,
  op: BitwiseExpressionOperator,
  right: Expression,
) extends Expression
object BitwiseExpression extends Parser.From(Parser.bitwiseExpr)
enum BitwiseExpressionOperator extends LangElem:
  case BAnd, BOr, BXOr

// -----------------------------------------------------------------------------
// metalanguage expressions with multiline
// -----------------------------------------------------------------------------
sealed trait MultilineExpression extends Expression

// abstract closure expressions
case class AbstractClosureExpression(
  params: List[Variable],
  captured: List[Variable],
  body: Step,
) extends MultilineExpression

// -----------------------------------------------------------------------------
// metalanguage literals
// -----------------------------------------------------------------------------
sealed trait Literal extends CalcExpression
object Literal extends Parser.From(Parser.literal)

// `this` literals
case class ThisLiteral(
  hasArticle: Boolean = false,
) extends Literal

case class ThisParseNodeLiteral(desc: Option[NonterminalLiteral])
  extends Literal

// NewTarget literals
case class NewTargetLiteral() extends Literal

// code unit literals with hexadecimal numbers
case class HexLiteral(
  hex: Int,
  hasCodeUnitDescription: Boolean,
  isUnicodePrefix: Boolean,
  name: Option[String],
) extends Literal

// code literals
case class CodeLiteral(code: String) extends Literal

// grammar symbol literals
case class GrammarSymbolLiteral(
  name: String,
  flags: List[String],
) extends Literal

// nonterminal literals
case class NonterminalLiteral(
  ordinal: Option[Int],
  name: String,
  flags: List[String],
  hasArticle: Boolean = false,
) extends Literal

// enum literals
case class EnumLiteral(name: String) extends Literal

// string literals
case class StringLiteral(
  s: String,
  form: StringLiteralForm = StringLiteralForm.SyntaxLiteral,
) extends Literal

// Normal: "{{ string value }}"
// EmptyString: "the empty String"
// EmptyUnicode: "the empty sequence of Unicode code points"
// Code: <code>{{ string value }}</code>
enum StringLiteralForm:
  case SyntaxLiteral, EmptyString, EmptyUnicode, Code

// field literals
case class FieldLiteral(name: String) extends Literal

// production literals
// XXX need to be generalized?
case class ProductionLiteral(lhs: String, rhs: String) extends Literal

// error object literals
case class ErrorObjectLiteral(name: String) extends Literal

// symbol literals
case class SymbolLiteral(sym: String) extends Literal

// numeric literals
sealed trait NumericLiteral extends Literal
sealed trait MathValueLiteral extends NumericLiteral
case class PositiveInfinityMathValueLiteral() extends MathValueLiteral
case class NegativeInfinityMathValueLiteral() extends MathValueLiteral
case class DecimalMathValueLiteral(n: BigDecimal) extends MathValueLiteral
case class MathConstantLiteral(pre: Int, name: String) extends MathValueLiteral
case class NumberLiteral(double: Double)
  extends NumericLiteral
  with DoubleEquals
case class BigIntLiteral(bigInt: BigInt) extends NumericLiteral

/** references to constants defined by `emu-eqn` elements */
case class ConstantLiteral(name: String) extends Literal

// boolean literals
sealed trait BooleanLiteral extends Literal
case class TrueLiteral() extends BooleanLiteral
case class FalseLiteral() extends BooleanLiteral

// other special literals
case class UndefinedLiteral() extends Literal
case class NullLiteral() extends Literal

// ECMAScript type literals
sealed trait ESTypeLiteral extends Literal
case class UndefinedTypeLiteral() extends ESTypeLiteral
case class NullTypeLiteral() extends ESTypeLiteral
case class BooleanTypeLiteral() extends ESTypeLiteral
case class StringTypeLiteral() extends ESTypeLiteral
case class SymbolTypeLiteral() extends ESTypeLiteral
case class NumberTypeLiteral() extends ESTypeLiteral
case class BigIntTypeLiteral() extends ESTypeLiteral
case class ObjectTypeLiteral() extends ESTypeLiteral

// -----------------------------------------------------------------------------
// polyfill DSL
// -----------------------------------------------------------------------------
case class MetaExpression(name: String, variant: Int = 0) extends Expression
