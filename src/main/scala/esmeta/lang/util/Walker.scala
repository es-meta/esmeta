package esmeta.lang.util

import esmeta.util.BasicWalker
import esmeta.lang.*
import esmeta.spec.Production

/** a walker for metalanguage
  *
  * Each `walk` below is a hook that subclasses can override. A hook visits the
  * fields of its node according to their types: a field whose type has a hook
  * goes to that hook, lists, options, and pairs are visited element-wise, and
  * the remaining values are kept as they are. A new node needs no change here.
  */
trait Walker extends BasicWalker {
  import Walker.given, BasicWalker.fields

  def walk(elem: LangElem): LangElem = elem match {
    case elem: Syntax                  => walk(elem)
    case elem: ContainsConditionTarget => walk(elem)
    case _                             => elem
  }

  def walk(syn: Syntax): Syntax = syn match {
    case syn: Block      => walk(syn)
    case syn: SubStep    => walk(syn)
    case syn: Step       => walk(syn)
    case syn: Expression => walk(syn)
    case syn: Condition  => walk(syn)
    case syn: Reference  => walk(syn)
    case syn: Type       => walk(syn)
    case syn: Intrinsic  => walk(syn)
  }

  // hooks that visit the fields of a node
  def walk(block: Block): Block = fields(this, block)
  def walk(subStep: SubStep): SubStep = fields(this, subStep)
  def walk(step: Step): Step = fields(this, step)
  def walk(expr: Expression): Expression = fields(this, expr)
  def walk(expr: CalcExpression): CalcExpression = fields(this, expr)
  def walk(multi: MultilineExpression): MultilineExpression =
    fields(this, multi)
  def walk(cond: Condition): Condition = fields(this, cond)
  def walk(target: ContainsConditionTarget): ContainsConditionTarget =
    fields(this, target)
  def walk(ref: Reference): Reference = fields(this, ref)
  def walk(x: Variable): Variable = fields(this, x)

  def walk(intr: Intrinsic): Intrinsic = intr
  def walk(ty: Type): Type = Type(ty.ty)

  // TODO the prefix of a syntax-directed operation invocation is dropped
  def walk(invoke: InvokeExpression): InvokeExpression =
    fields(this, invoke) match
      case sdo: InvokeSyntaxDirectedOperationExpression =>
        sdo.copy(prefix = None)
      case invoke => invoke
}

object Walker {

  type Hook[T] = BasicWalker.Hook[Walker, T]

  given Hook[Block] = _.walk(_)
  given Hook[SubStep] = _.walk(_)
  given Hook[Step] = _.walk(_)
  given Hook[Expression] = _.walk(_)
  given Hook[CalcExpression] = _.walk(_)
  given Hook[MultilineExpression] = _.walk(_)
  given Hook[InvokeExpression] = _.walk(_)
  given Hook[Condition] = _.walk(_)
  given Hook[ContainsConditionTarget] = _.walk(_)
  given Hook[Reference] = _.walk(_)
  given Hook[Variable] = _.walk(_)
  given Hook[Intrinsic] = _.walk(_)
  given Hook[Type] = _.walk(_)
  given Hook[Production] = (_, x) => x
  given [T <: Literal]: Hook[T] = (_, x) => x
}
