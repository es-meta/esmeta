package esmeta.analyzer.tychecker

import esmeta.ir.*
import esmeta.ty.{*, given}
import esmeta.state.*
import esmeta.util.*
import esmeta.util.Appender.*
import esmeta.util.Appender.{*, given}
import esmeta.util.BaseUtils.*

/** abstract states */
trait AbsStateDecl { self: TyChecker =>
  import tyStringifier.given

  case class AbsState(
    reachable: Boolean,
    locals: Map[Local, AbsValue],
    symEnv: Map[Sym, ValueTy],
    prop: TypeProp,
    effect: Effect,
  ) extends AbsStateLike {
    import AbsState.*

    given AbsState = this

    /** bottom check */
    def isBottom: Boolean = !reachable

    /** bottom inclusion check */
    def hasBottom: Boolean = locals.values.exists(_.isBottom)

    /** partial order */
    def ⊑(that: AbsState): Boolean = (this, that) match
      case _ if this.isBottom => true
      case _ if that.isBottom => false
      case (
            AbsState(_, llocals, lsymEnv, lprop, leffect),
            AbsState(_, rlocals, rsymEnv, rprop, reffect),
          ) =>
        llocals.forall { (x, lv) =>
          rlocals.get(x).fold(false) { rv =>
            AbsValue.orderHelper(lv, this, rv, that)
          }
        } &&
        lsymEnv.forall { (sym, ty) => rsymEnv.get(sym).fold(false)(ty <= _) } &&
        lprop <= rprop &&
        leffect ⊑ reffect

    /** not partial order */
    def !⊑(that: AbsState): Boolean = !(this ⊑ that)

    /** join operator */
    def ⊔(that: AbsState): AbsState = (this, that) match
      case _ if this.isBottom => that
      case _ if that.isBottom => this
      case _ =>
        val (l, r) =
          if (this.prop != that.prop)
            val lxs = this.getImprecBases(that)
            val rxs = that.getImprecBases(this)
            (this.weaken(lxs, update = false), that.weaken(rxs, update = false))
          else (this, that)
        val newLocals = (for {
          x <- (this.locals.keySet ++ that.locals.keySet).toList
          v = {
            val lv = this.get(x)
            val rv = that.get(x)
            if (lv == rv) lv
            else AbsValue.joinHelper(l.get(x), l, r.get(x), r)
          }
        } yield x -> v).toMap
        val newSymEnv = (for {
          sym <- (l.symEnv.keySet ++ r.symEnv.keySet).toList
          ty = l.get(sym) || r.get(sym)
        } yield sym -> ty).toMap
        val newProp = l.prop || r.prop
        val newEffect = l.effect ⊔ r.effect
        AbsState(true, newLocals, newSymEnv, newProp, newEffect)

    /** get imprecise bases compared with another state */
    def getImprecBases(that: AbsState): Set[Base] =
      val locals = (for {
        (x, lv) <- this.locals
        if that.locals.get(x) match
          case None     => true
          case Some(rv) => !(rv.ty(using that) <= lv.ty(using this))
      } yield x).toSet
      val syms = (for {
        (x, lty) <- this.symEnv
        if that.symEnv.get(x) match
          case None      => true
          case Some(rty) => !(rty <= lty)
      } yield x).toSet
      locals ++ syms

    /** meet operator */
    def ⊓(that: AbsState): AbsState = (this, that) match
      case _ if this.isBottom || that.isBottom => Bot
      case (l, r) =>
        val newLocals = (for {
          x <- (l.locals.keySet intersect r.locals.keySet).toList
          v = this.get(x) ⊓ that.get(x)
        } yield x -> v).toMap
        val newSymEnv = (for {
          sym <- (l.symEnv.keySet intersect r.symEnv.keySet).toList
          ty = l.get(sym) ⊓ r.get(sym)
        } yield sym -> ty).toMap
        val newProp = l.prop && r.prop
        val newEffect = l.effect ⊓ r.effect
        AbsState(true, newLocals, newSymEnv, newProp, newEffect)

    /** weaken bases */
    def weaken(bases: Set[Base], update: Boolean): AbsState =
      val newLocals =
        for { (x, v) <- locals } yield x -> v.weaken(bases, update)
      val newProp = if (update) prop.weaken(bases) else prop
      AbsState(reachable, newLocals, symEnv, newProp, effect)

    /** weaken effect */
    def weaken(ef: Effect): AbsState =
      if (ef.isBottom) this
      else
        val newLocals = for { (x, v) <- locals } yield x -> v.weaken(ef)
        val newSymEnv = for { (sym, ty) <- symEnv } yield sym -> ef(ty)
        val newProp = prop.weaken(ef)
        AbsState(reachable, newLocals, newSymEnv, newProp, effect ⊔ ef)

    /** has imprecise elements */
    def hasImprec: Boolean = locals.values.exists(_.ty.isImprec)

    /** getter */
    def get(x: Var): AbsValue = x match
      case x: Global => base.getOrElse(x, AbsValue.Bot)
      case x: Local  => locals.getOrElse(x, AbsValue.Bot)

    def get(sym: Sym): ValueTy = symEnv.getOrElse(sym, BotT)

    def get(sty: SymTy): AbsValue = AbsValue(sty)

    def getTy(sty: SymTy): ValueTy = sty.upper

    def getTy(base: Base): ValueTy = base match
      case l: Local => get(l).ty
      case s: Sym   => get(s)

    /** getter for symbolic expressions */
    def getTy(expr: SymExpr): ValueTy = {
      import SymExpr.*
      expr match
        case SEBool(b)             => BoolT(b)
        case SERef(ref)            => getTy(ref)
        case SEExists(ref)         => BoolT
        case SETypeCheck(base, ty) => BoolT
        case SETypeOf(base)        => BoolT
        case SEEq(left, right)     => BoolT
    }

    /** getter */
    def get(base: AbsValue, field: AbsValue)(using AbsState): AbsValue = {
      import SymExpr.*, SymTy.*
      val guard = field.ty.str.getSingle match
        case One(s) => base.guard.fieldLookup(s, base.ty)
        case _      => TypeGuard.Empty
      (base.symty, field.ty.getSingle) match
        case (ref: SymRef, One(Str(f))) =>
          AbsValue(SField(ref, STy(StrT(f))), guard)
        case _ =>
          AbsValue(STy(get(base.ty, field.ty)), guard)
    }
    def get(baseTy: ValueTy, fieldTy: ValueTy)(using AbsState): ValueTy =
      lookupAst(baseTy.ast, fieldTy) ||
      lookupStr(baseTy.str, fieldTy) ||
      lookupList(baseTy.list, fieldTy) ||
      lookupRecord(baseTy.record, fieldTy) ||
      lookupMap(baseTy.map, fieldTy)
    // AST lookup
    private def lookupAst(ast: AstTy, field: ValueTy): ValueTy =
      import AstTy.*
      ast match
        case AstTy.Bot => BotT
        case Detail(name, idx) =>
          lookupAstIdxField(name, idx)(field) ||
          lookupAstStrField(field)
        case Simple(names) =>
          if (!field.math.isBottom) AstT // TODO more precise
          else lookupAstStrField(field)
        case _ => AstT

    // lookup index fields of ASTs
    private def lookupAstIdxField(
      name: String,
      idx: Int,
    )(field: ValueTy): ValueTy = field.math.getSingle match
      case Zero => BotT
      case One(k) =>
        (for {
          prod <- cfg.grammar.nameMap.get(name)
          rhs <- prod.rhsVec.lift(idx)
          nt <- rhs.nts.lift(k.toInt)
        } yield AstT(nt.name)).getOrElse(BotT)
      case Many => AstT

    // lookup string fields of ASTs
    private def lookupAstStrField(field: ValueTy): ValueTy =
      val nameMap = cfg.grammar.nameMap
      field.str.getSingle match
        case Zero                               => BotT
        case One(name) if nameMap contains name => AstT(name)
        case _ => AstT // TODO warning(s"invalid access: $name of $ast")

    // string lookup
    private def lookupStr(str: BSet[String], field: ValueTy): ValueTy =
      if (str.isBottom) BotT
      else {
        var res = BotT
        if (field.str.contains("length")) res ||= NonNegIntT
        if (!field.math.isBottom) res ||= CodeUnitT
        res
      }

    // record lookup
    private def lookupRecord(record: RecordTy, field: ValueTy): ValueTy =
      val str = field.str
      var res = BotT
      def add(fieldStr: String): Unit = res ||= record(fieldStr).value
      if (!record.isBottom) for (fieldStr <- str) add(fieldStr)
      res

    // list lookup
    private def lookupList(list: ListTy, field: ValueTy): ValueTy = list match
      case ListTy.Top        => AnyT
      case ListTy.Elem(elem) => elem
      case ListTy.Bot        => BotT

    // symbol lookup
    private def lookupSymbol(symbol: Boolean, field: ValueTy): ValueTy =
      if (symbol && field.str.contains("Description")) StrT
      else BotT

    // map lookup
    private def lookupMap(map: MapTy, field: ValueTy): ValueTy = map match
      case MapTy.Top              => AnyT
      case MapTy.Elem(key, value) => value
      case MapTy.Bot              => BotT

    /** define variables */
    def define(x: Var, value: AbsValue): AbsState = x match
      case x: Local  => this.update(x, value)
      case x: Global => raise("do not support defining global variables")

    /** identifier setter */
    def update(x: Var, value: AbsValue): AbsState = x match
      case x: Local =>
        val newSt = this.weaken(Set(x), update = true)
        val newV = value.weaken(Set(x), update = true)
        newSt.copy(locals = newSt.locals + (x -> newV), prop = newSt.prop)
      case x: Global => this

    // state[x |-> value]
    def strongUpdate(x: Var, value: AbsValue): AbsState = x match
      case x: Local =>
        val newV =
          if value.hasLocalBase(x) then value.weaken(Set(x), update = false)
          else value
        this.copy(locals = locals + (x -> newV))
      case x: Global => this

    /** field update */
    def update(lx: Local, fld: String, value: AbsValue): AbsState = {
      val writeEffect = Effect.Empty.fieldUpdate(fld, this.get(lx).ty)
      // Stored values and the RHS still describe the heap before this write.
      val weakenedSt = this.weaken(writeEffect)
      val weakenedValue = value.weaken(writeEffect)
      val newValue =
        weakenedSt.get(lx).fieldUpdate(fld, weakenedValue)(using weakenedSt)
      val newEffect = if (useEffect) effect ⊔ writeEffect else effect
      weakenedSt.copy(
        locals = weakenedSt.locals.updated(lx, newValue),
        effect = newEffect,
      )
    }

    /** type check */
    def typeCheck(value: AbsValue, givenTy: ValueTy): ValueTy =
      val ty = value.ty
      if (ty <= givenTy) TrueT
      else if (!(ty `overlaps` givenTy)) FalseT
      else BoolT

    /** variable existence check */
    def exists(ref: Ref): AbsValue = AbsValue.BoolTop

    /** expand a field of a record object */
    def expand(base: AbsValue, field: AbsValue): AbsState = this

    /** delete a key from an map object */
    def delete(base: AbsValue, field: AbsValue): AbsState = this

    /** push a value to a list */
    def push(list: AbsValue, value: AbsValue, front: Boolean): AbsState = this

    /** pop a value from a list */
    def pop(list: AbsValue, front: Boolean): (AbsValue, AbsState) =
      (AbsValue(list.ty.list.elem), this)

    /** copy object */
    def copy(from: AbsValue): (AbsValue, AbsState) = (from, this)

    /** get keys of a record/map object as a list */
    def keys(
      base: AbsValue,
      intSorted: Boolean,
    ): (AbsValue, AbsState) =
      val ty = base.ty
      var elemTy = BotT
      if (!ty.record.isBottom) elemTy ||= ty.record.getKey
      if (!ty.map.isBottom) elemTy ||= ty.map.getKey
      if (elemTy.isBottom) (AbsValue.Bot, Bot)
      else (AbsValue(ListT(elemTy)), this)

    /** allocate a record object */
    def allocRecord(
      tname: String,
      pairs: Iterable[(String, AbsValue)] = Nil,
    ): (AbsValue, AbsState) =
      (AbsValue(RecordT(tname, pairs.map(_ -> _.ty).toMap)), this)

    /** allocate a map object */
    def allocMap(
      pairs: Iterable[(AbsValue, AbsValue)] = Nil,
    ): (AbsValue, AbsState) =
      val (keys, values) = pairs.unzip
      val key = keys.foldLeft(BotT)(_ || _.ty)
      val value = values.foldLeft(BotT)(_ || _.ty)
      (AbsValue(MapT(key, value)), this)

    /** allocate a list object */
    def allocList(
      vs: Iterable[AbsValue] = Nil,
    ): (AbsValue, AbsState) =
      (AbsValue(ListT(vs.foldLeft(BotT)(_ || _.ty))), this)
  }
  object AbsState extends DomainLike[AbsState] {

    /** top element */
    lazy val Top: AbsState = exploded("top abstract state")

    /** bottom element */
    lazy val Bot: AbsState =
      AbsState(false, Map(), Map(), TypeProp(), Effect())

    /** empty element */
    lazy val Empty: AbsState =
      AbsState(true, Map(), Map(), TypeProp(), Effect())

    /** appender */
    given rule: Rule[AbsState] = mkRule(true)

    // appender generator
    private def mkRule(detail: Boolean): Rule[AbsState] = (app, elem) =>
      import SymTy.given
      if (!elem.isBottom) {
        val AbsState(reachable, locals, symEnv, prop, effect) = elem
        given localsRule: Rule[Map[Local, AbsValue]] = sortedMapRule(sep = ": ")
        given symEnvRule: Rule[Map[Sym, ValueTy]] = sortedMapRule(sep = ": ")
        given propRule: Rule[Map[Base, ValueTy]] = sortedMapRule(sep = " <: ")
        if (locals.nonEmpty) app >> locals
        if (symEnv.nonEmpty) app >> symEnv
        app >> prop
        if (effect.nonEmpty) app >> effect
        app
      } else app >> "⊥"
  }
}
