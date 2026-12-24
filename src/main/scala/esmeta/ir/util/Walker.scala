package esmeta.ir.util

import esmeta.util.BasicWalker
import esmeta.ir.*

/** a walker for IR
  *
  * Each `walk` below is a hook that subclasses can override. The fields of
  * instructions, expressions, and references are walked according to their
  * types (see `BasicWalker`), so a new node needs no change here.
  */
trait Walker extends BasicWalker {
  import Walker.given, BasicWalker.fields

  def walk(elem: IRElem): IRElem = elem match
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

  // programs
  def walk(program: Program): Program =
    Program(walkList(program.funcs, walk), program.spec)

  // functions
  def walk(func: Func): Func =
    val Func(main, kind, name, ps, rty, body, algo) = func
    Func(
      walk(main),
      walk(kind),
      walk(name),
      walkList(ps, walk),
      walk(rty),
      walk(func.body),
      algo,
    )

  // function kinds
  def walk(kind: FuncKind): FuncKind = kind

  // function parameters
  def walk(param: Param): Param =
    val Param(name, ty, opt, specParam) = param
    Param(walk(name), walk(ty), walk(opt), specParam)

  // instructions
  // TODO `isAbruptInst` of a walked `IIf` is reset
  def walk(inst: Inst): Inst = (fields(this, inst) match
    case inst: IIf => inst.copy(isAbruptInst = false)
    case inst      => inst
  ).setLangOpt(inst.langOpt)

  // expressions
  def walk(expr: Expr): Expr = fields(this, expr).setLangOpt(expr.langOpt)
  def walk(rand: ERandom): ERandom = ERandom()
  def walk(ast: AstExpr): AstExpr = fields(this, ast)
  def walk(alloc: AllocExpr): AllocExpr = fields(this, alloc)
  def walk(lit: LiteralExpr): LiteralExpr = lit

  // operators
  def walk(uop: UOp): UOp = uop
  def walk(bop: BOp): BOp = bop
  def walk(vop: VOp): VOp = vop
  def walk(mop: MOp): MOp = mop
  def walk(cop: COp): COp = fields(this, cop)

  // references
  def walk(ref: Ref): Ref = fields(this, ref).setLangOpt(ref.langOpt)
  def walk(x: Var): Var = fields(this, x)
  def walk(x: Local): Local = fields(this, x)
  def walk(x: Name): Name = Name(walk(x.name))
  def walk(x: Temp): Temp = Temp(walk(x.idx))

  // types
  def walk(ty: Type): Type = Type(ty.ty)
}

object Walker {

  type Hook[T] = BasicWalker.Hook[Walker, T]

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
  given Hook[Local] = _.walk(_)
  given Hook[Name] = _.walk(_)
  given Hook[Temp] = _.walk(_)
  given Hook[Type] = _.walk(_)
}
