package esmeta.ir.util

import esmeta.ir.*
import esmeta.util.BasicUnitWalker

/** a unit walker for IR */
trait UnitWalker extends BasicUnitWalker {
  import UnitWalker.given, BasicUnitWalker.fields

  def walk(elem: IRElem): Unit = elem match {
    case elem: Program  => walk(elem)
    case elem: Func     => walk(elem)
    case elem: FuncKind => walk(elem)
    case elem: Param    => walk(elem)
    case elem: Inst     => walk(elem)
    case elem: Expr     => walk(elem)
    case elem: UOp      => walk(elem)
    case elem: BOp      => walk(elem)
    case elem: VOp      => walk(elem)
    case elem: MOp      => walk(elem)
    case elem: COp      => walk(elem)
    case elem: Ref      => walk(elem)
    case elem: Type     => walk(elem)
  }

  // programs
  def walk(program: Program): Unit = walkList(program.funcs, walk)

  // functions
  def walk(func: Func): Unit =
    val Func(main, kind, name, ps, rty, body, _) = func
    walk(main); walk(kind); walk(name);
    walkList(ps, walk); walk(rty); walk(func.body)

  // function kinds
  def walk(kind: FuncKind): Unit = {}

  // function parameters
  def walk(param: Param): Unit =
    val Param(name, opt, ty, _) = param
    walk(name); walk(opt); walk(ty)

  // instructions
  def walk(inst: Inst): Unit = fields(this, inst)

  // expressions
  def walk(expr: Expr): Unit = fields(this, expr)
  def walk(rand: ERandom): Unit = {}
  def walk(ast: AstExpr): Unit = fields(this, ast)
  def walk(alloc: AllocExpr): Unit = fields(this, alloc)
  def walk(lit: LiteralExpr): Unit = {}

  // operators
  def walk(uop: UOp): Unit = {}
  def walk(bop: BOp): Unit = {}
  def walk(vop: VOp): Unit = {}
  def walk(mop: MOp): Unit = {}
  def walk(cop: COp): Unit = fields(this, cop)

  // references
  def walk(ref: Ref): Unit = fields(this, ref)
  def walk(x: Var): Unit = x match
    case Global(x) => walk(x)
    case x: Name   => walk(x)
    case Temp(k)   => walk(k)
  def walk(x: Name): Unit = walk(x.name)

  // TODO types
  def walk(ty: Type): Unit = {}
}

object UnitWalker {

  type Hook[T] = BasicUnitWalker.Hook[UnitWalker, T]

  given Hook[Inst] = _.walk(_)
  given Hook[Expr] = _.walk(_)
  given Hook[ERandom] = _.walk(_)
  given Hook[AstExpr] = _.walk(_)
  given Hook[AllocExpr] = _.walk(_)
  given Hook[LiteralExpr] = _.walk(_)
  given Hook[UOp] = _.walk(_)
  given Hook[BOp] = _.walk(_)
  given Hook[VOp] = _.walk(_)
  given Hook[MOp] = _.walk(_)
  given Hook[COp] = _.walk(_)
  given Hook[Ref] = _.walk(_)
  given Hook[Var] = _.walk(_)
  given Hook[Local] = _.walk(_: Var)
  given Hook[Name] = _.walk(_)
  given Hook[Type] = _.walk(_)
}
