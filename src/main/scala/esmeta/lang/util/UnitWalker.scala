package esmeta.lang.util

import esmeta.util.BasicUnitWalker
import esmeta.lang.*
import esmeta.spec.Production

/** a unit walker for metalanguage
  *
  * Each `walk` below is a hook that subclasses can override. A hook visits the
  * fields of its node according to their types: a field whose type has a hook
  * goes to that hook, lists, options, and pairs are visited element-wise, and
  * the remaining values are skipped. A new node needs no change here.
  */
trait UnitWalker extends BasicUnitWalker {
  import UnitWalker.given, BasicUnitWalker.fields

  def walk(elem: LangElem): Unit = elem match {
    case elem: Syntax                  => walk(elem)
    case elem: ContainsConditionTarget => walk(elem)
    case _                             => ()
  }

  def walk(syn: Syntax): Unit = syn match {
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
  def walk(block: Block): Unit = fields(this, block)
  def walk(subStep: SubStep): Unit = fields(this, subStep)
  def walk(step: Step): Unit = fields(this, step)
  def walk(expr: Expression): Unit = fields(this, expr)
  def walk(expr: CalcExpression): Unit = fields(this, expr)
  def walk(multi: MultilineExpression): Unit = fields(this, multi)
  def walk(cond: Condition): Unit = fields(this, cond)
  def walk(target: ContainsConditionTarget): Unit = fields(this, target)
  def walk(ref: Reference): Unit = fields(this, ref)
  def walk(x: Variable): Unit = fields(this, x)

  def walk(intr: Intrinsic): Unit = {}
  def walk(ty: Type): Unit = {}
  def walk(invoke: InvokeExpression): Unit = fields(this, invoke)
}

object UnitWalker {

  type Hook[T] = BasicUnitWalker.Hook[UnitWalker, T]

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
  given Hook[Production] = (_, x) => {}
  given [T <: Literal]: Hook[T] = (_, _) => ()
}
