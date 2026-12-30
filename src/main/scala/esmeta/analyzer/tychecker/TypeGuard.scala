package esmeta.analyzer.tychecker

import esmeta.cfg.*
import esmeta.ir.{Func => _, *}
import esmeta.ty.*
import esmeta.util.{*, given}
import esmeta.util.Appender.*
import esmeta.util.BaseUtils.*
import esmeta.util.SystemUtils.exists

/** type guards */
trait TypeGuardDecl { self: TyChecker =>

  /** type guard */
  case class TypeGuard(map: Map[TargetType, TypeProp] = Map()) {
    def isEmpty: Boolean = map.isEmpty
    def nonEmpty: Boolean = !isEmpty
    def ttys: Set[TargetType] = map.keySet

    private def get(tty: TargetType): Option[TypeProp] = map.get(tty)

    def apply(ty: ValueTy): TypeProp = lookup(ty)

    def lookup(ty: ValueTy): TypeProp =
      if (map.isEmpty) TypeProp()
      else
        var acc: TypeProp = null
        for ((tty, p) <- map if ty <= tty.ty)
          acc = if (acc eq null) p else acc && p
        if (acc eq null) TypeProp() else acc

    def update(ty: ValueTy, prop: TypeProp): TypeGuard =
      val r = for tty <- TargetType.all yield tty -> {
        val p = map.getOrElse(tty, TypeProp())
        if ty <= tty.ty then prop && p
        else p
      }
      TypeGuard(r.toMap)

    def refine(ty: ValueTy): TypeGuard =
      if (map.isEmpty) this
      else
        TypeGuard(for {
          (tty, p) <- map
          if TargetType.from(ty).contains(tty)
        } yield tty -> this.lookup(tty.ty))

    def fieldLookup(fld: String, baseTy: ValueTy): TypeGuard =
      if (map.isEmpty) this
      else
        TypeGuard((for {
          tty <- TargetType.all
          // Keep known base conditions; add the field condition before lookup.
          ty = baseTy.copied(record =
            baseTy.record.update(fld, tty.ty, refine = true),
          )
          if !ty.isBottom
          prop = lookup(ty)
          if prop.nonTop
        } yield tty -> prop).toMap)

    def fieldUpdate(fld: String, ty: ValueTy): TypeGuard =
      val m = for {
        (tty, p) <- map.toList
        newTy = tty.ty.record.update(fld, ty, refine = false)
        newProp = p.fieldUpdate(fld, ty)
      } yield tty -> newProp
      m.foldLeft(TypeGuard.Empty) {
        case (acc, curr) =>
          val (tty, p) = curr
          acc.update(tty.ty, p)
      }

    def apply(tty: TargetType): TypeProp =
      map.getOrElse(tty, TypeProp())

    def bases: Set[Base] = map.values.flatMap(_.bases).toSet

    def weaken(bases: Set[Base])(using AbsState): TypeGuard = TypeGuard(for {
      (tty, prop) <- map
      newProp = prop.weaken(bases)
      if newProp.nonTop
    } yield tty -> newProp)

    def weaken(effect: Effect)(using AbsState): TypeGuard = transport(effect)

    /** transport an argument guard across a call's heap changes */
    def transport(effect: Effect)(using AbsState): TypeGuard =
      if (effect.isBottom) this
      else
        TypeGuard(for {
          (tty, prop) <- map
          // A changed target could admit values the old guard did not cover.
          if SymTy.STy(tty.ty).isStable(effect)
          newProp = prop.weaken(effect)
          if newProp.nonTop
        } yield tty -> newProp)

    def forReturn(symEnv: Map[Sym, ValueTy]): TypeGuard = TypeGuard(for {
      (tty, prop) <- map
      newProp = prop.forReturn(symEnv)
      if newProp.nonTop
    } yield tty -> newProp)

    def bind(ty: ValueTy = ValueTy.Top)(using st: AbsState): TypeGuard =
      // the bound property does not depend on the target type
      val prop = TypeProp().bind
      if (prop.isTop) this
      else this && TypeGuard(TargetType.from(ty).map(_ -> prop).toMap)

    def has(x: Base): Boolean = map.values.exists(_.has(x))

    def <=(that: TypeGuard): Boolean = that.map.forall { (tty, r) =>
      this.map.get(tty) match
        case Some(l) => l <= r
        case None    => false
    }

    def ||(that: TypeGuard)(lty: ValueTy, rty: ValueTy): TypeGuard =
      val (lttys, rttys) = (this.ttys, that.ttys)
      val (lpossible, rpossible) = (TargetType.from(lty), TargetType.from(rty))
      val ttys =
        lttys.filter(k => !rpossible.contains(k) || rttys.contains(k)) ++
        rttys.filter(k => !lpossible.contains(k) || lttys.contains(k))
      TypeGuard((for {
        tty <- ttys.toList
        prop = (this(tty.ty), that(tty.ty)) match
          case (l, r) if !lpossible.contains(tty) => r
          case (l, r) if !rpossible.contains(tty) => l
          case (l, r)                             => l || r
        if !prop.isTop
      } yield tty -> prop).toMap)

    def &&(that: TypeGuard): TypeGuard =
      if (this.map.isEmpty) that
      else if (that.map.isEmpty) this
      else
        TypeGuard((for {
          tty <- (this.ttys ++ that.ttys).toList
          prop = this(tty) && that(tty)
          if !prop.isTop
        } yield tty -> prop).toMap)

    override def toString: String = stringify(this)
  }
  object TypeGuard {
    val Empty: TypeGuard = TypeGuard()
    def apply(ps: (TargetType, TypeProp)*): TypeGuard = TypeGuard(
      ps.toMap,
    )
  }

  /** type refinement target */
  enum RefinementTarget:
    case BranchTarget(branch: Branch, isTrue: Boolean)
    case AssertTarget(block: Block, idx: Int)
    case NodeTarget(nd: Node)
    def node: Node = this match
      case BranchTarget(branch, _) => branch
      case AssertTarget(block, _)  => block
      case NodeTarget(nd)          => nd
    def func: Func = cfg.funcOf(node)

  case class TargetType(private val _ty: ValueTy) {
    def ty: ValueTy = _ty
  }

  object TargetType {
    val set: Set[ValueTy] =
      if (useBooleanGuard) Set(TrueT, FalseT)
      else
        Set(
          TrueT,
          FalseT,
          NormalT,
          AbruptT,
          NormalT(TrueT),
          NormalT(FalseT),
          ENUMT_SYNC,
          ENUMT_ASYNC,
        )

    def apply(ty: ValueTy): TargetType =
      if (TargetType.set.contains(ty)) new TargetType(ty)
      else {
        Thread.dumpStack()
        throw notSupported(s"Unsupported TargetType: $ty")
      }

    /** the target types, built once, since `set` is fixed */
    val all: Set[TargetType] = set.map(new TargetType(_))

    /** the target types that overlap with a given type */
    val from: ValueTy => Set[TargetType] = cached { givenTy =>
      all.filter(tty => givenTy `overlaps` tty.ty)
    }
  }

  case class TypeProp(
    localEnv: Map[Local, (ValueTy, Provenance)] = Map(),
    symEnv: Map[Sym, (ValueTy, Provenance)] = Map(),
    sexpr: Option[SymExpr] = None,
  ) {
    private type Binding[A] = Map[A, (ValueTy, Provenance)]

    // Combined view for existing call sites that expect a single map
    lazy val map: Map[Base, (ValueTy, Provenance)] =
      localEnv.map { case (l, v) => (l: Base) -> v } ++
      symEnv.map { case (s, v) => (s: Base) -> v }

    def isTop: Boolean = localEnv.isEmpty && symEnv.isEmpty && sexpr.isEmpty

    def nonTop: Boolean = !isTop

    def <=(that: TypeProp): Boolean =
      that.localEnv.forall {
        case (x, (rty, rprov)) =>
          this.localEnv.get(x).fold(false) {
            case (lty, lprov) =>
              if (lty == rty) lprov <= rprov
              else lty <= rty
          }
      } && that.symEnv.forall {
        case (sym, (rty, rprov)) =>
          this.symEnv.get(sym).fold(false) {
            case (lty, lprov) =>
              if (lty == rty) lprov <= rprov
              else lty <= rty
          }
      } && (this.sexpr == that.sexpr)

    def ||(that: TypeProp): TypeProp =
      TypeProp(
        localEnv = orEnv(this.localEnv, that.localEnv),
        symEnv = orEnv(this.symEnv, that.symEnv),
        sexpr = this.sexpr || that.sexpr,
      )

    def &&(that: TypeProp): TypeProp =
      TypeProp(
        localEnv = andEnv(this.localEnv, that.localEnv),
        symEnv = andEnv(this.symEnv, that.symEnv),
        sexpr = this.sexpr && that.sexpr,
      )

    private def orEnv[A](left: Binding[A], right: Binding[A]): Binding[A] =
      (for {
        x <- (left.keySet intersect right.keySet).toList
        (lty, lprov) = left(x)
        (rty, rprov) = right(x)
        pair = {
          if (lty <= rty) (rty, rprov)
          else if (rty <= lty) (lty, lprov)
          else (lty || rty, lprov || rprov)
        }
      } yield x -> pair).toMap

    private def andEnv[A](left: Binding[A], right: Binding[A]): Binding[A] =
      // an absent binding stands for the top type, which the meet keeps, so an
      // empty side leaves the other one alone
      if (right.isEmpty) left
      else if (left.isEmpty)
        right.map {
          case (x, (rty, rprov)) =>
            x -> (if (rty.isTop) (ValueTy.Top, Provenance.Top)
                  else (rty, rprov))
        }
      else
        (for {
          x <- (left.keySet ++ right.keySet).toList
          (lty, lprov) = left.getOrElse(x, (ValueTy.Top, Provenance.Top))
          (rty, rprov) = right.getOrElse(x, (ValueTy.Top, Provenance.Top))
          pair = {
            if (lty <= rty) (lty, lprov)
            else if (rty <= lty) (rty, rprov)
            else (lty && rty, lprov && rprov)
          }
        } yield x -> pair).toMap

    def has(x: Base): Boolean =
      map.contains(x) || sexpr.fold(false)(_.has(x))

    def bases: Set[Base] =
      symEnv.keySet ++
      sexpr.fold(Set[Base]())(_.bases)

    def weaken(bases: Set[Base])(using AbsState): TypeProp =
      this.copy(
        localEnv = localEnv.filter { case (x, _) => !bases.contains(x) },
        symEnv = symEnv.filter { case (x, _) => !bases.contains(x) },
        sexpr = sexpr.fold(None)(_.weaken(bases)),
      )

    def weaken(effect: Effect): TypeProp =
      TypeProp(
        localEnv = localEnv.map {
          case (x, (ty, prov)) => x -> (effect(ty), prov)
        },
        symEnv = symEnv.map { case (x, (ty, prov)) => x -> (effect(ty), prov) },
      )

    def forReturn(symEnv: Map[Sym, ValueTy]): TypeProp = TypeProp(
      symEnv = for {
        (x, (ty, prov)) <- this.symEnv
        origTy = symEnv.getOrElse(x, BotT)
      } yield x -> (origTy && ty, prov),
      sexpr = None,
    )

    def fieldUpdate(fld: String, ty: ValueTy): TypeProp =
      val newLocal = for {
        (x, (origTy, prov)) <- localEnv
      } yield {
        val newTy = origTy.record.update(fld, ty, refine = false)
        x -> (ValueTy(record = newTy), prov)
      }
      val newSym = for {
        (x, (origTy, prov)) <- symEnv
      } yield {
        val newTy = origTy.record.update(fld, ty, refine = false)
        x -> (ValueTy(record = newTy), prov)
      }
      TypeProp(newLocal, newSym, None) // FIXME: None -> erased symexpr

    def depth: Int =
      (localEnv.values.map(_._2.depth) ++ symEnv.values.map(
        _._2.depth,
      )).maxOption
        .getOrElse(0)

    def bind(using st: AbsState): TypeProp =
      this && st.prop

    override def toString: String = (new Appender >> this).toString
  }
  object TypeProp {
    def apply(sexpr: SymExpr): TypeProp =
      TypeProp(sexpr = Some(sexpr))
    def apply(pairs: (Base, (ValueTy, Provenance))*): TypeProp =
      apply(pairs.toMap)
    def apply(map: Map[Base, (ValueTy, Provenance)]): TypeProp =
      val localEnv = map.collect { case (l: Local, v) => l -> v }
      val symEnv = map.collect { case (s: Sym, v) => s -> v }
      TypeProp(localEnv, symEnv, None)
  }

  /** symbolic expressions */
  enum SymExpr {
    case SEBool(b: Boolean)
    case SERef(ref: SymRef)
    case SEExists(ref: SymRef)
    case SETypeCheck(base: SymExpr, ty: ValueTy)
    case SETypeOf(base: SymExpr)
    case SEEq(left: SymExpr, right: SymExpr)
    def ||(that: SymExpr): SymExpr = (this, that) match
      case _ if this == that                     => this
      case (SEBool(false), _)                    => that
      case (_, SEBool(false))                    => this
      case (SEBool(true), _) | (_, SEBool(true)) => SEBool(true)
      case _                                     => SEBool(true)
    def &&(that: SymExpr): SymExpr = (this, that) match
      case _ if this == that                       => this
      case (SEBool(true), _)                       => that
      case (_, SEBool(true))                       => this
      case (SEBool(false), _) | (_, SEBool(false)) => SEBool(false)
      case _                                       => SEBool(true)
    def has(x: Base): Boolean = this match
      case SEBool(b)             => false
      case SERef(ref)            => ref.has(x)
      case SEExists(ref)         => ref.has(x)
      case SETypeCheck(base, ty) => base.has(x)
      case SETypeOf(base)        => base.has(x)
      case SEEq(left, right)     => left.has(x) || right.has(x)
    def bases: Set[Base] = this match
      case SEBool(b)             => Set()
      case SERef(ref)            => ref.bases
      case SEExists(ref)         => ref.bases
      case SETypeCheck(base, ty) => base.bases
      case SETypeOf(base)        => base.bases
      case SEEq(left, right)     => left.bases ++ right.bases
    def weaken(bases: Set[Base]): Option[SymExpr] = this match
      case SEBool(b) => Some(this)
      case SERef(ref) =>
        ref.weakenRef(ref, bases, true).map(SERef(_)) // FIXME: check later
      case SEExists(ref) => ref.weakenRef(ref, bases, true).map(SEExists(_))
      case SETypeCheck(base, ty) => base.weaken(bases).map(SETypeCheck(_, ty))
      case SETypeOf(base)        => base.weaken(bases).map(SETypeOf(_))
      case SEEq(left, right) =>
        for {
          l <- left.weaken(bases)
          r <- right.weaken(bases)
        } yield SEEq(l, r)
    override def toString: String = (new Appender >> this).toString
  }
  object SymExpr {
    // val T: SymExpr = SEBool(true)
    // val F: SymExpr = SEBool(false)
    extension (l: Option[SymExpr])
      def &&(
        r: Option[SymExpr],
      ): Option[SymExpr] = (l, r) match
        case (Some(le), Some(re)) => Some(le && re)
        case (Some(l), None)      => Some(l)
        case (None, Some(r))      => Some(r)
        case _                    => None
      def ||(
        r: Option[SymExpr],
      ): Option[SymExpr] = (l, r) match
        case (Some(le), Some(re)) => Some(le || re)
        case _                    => None
  }

  /** Provenance */

  sealed trait Provenance {
    import Provenance.*

    def ty: ValueTy
    def size: Int
    def depth: Int
    def leafCnt: Int

    // Infer a consistent boolean truth value from leaves, when available.
    // Returns Some(true/false) only if all annotated leaves agree; otherwise None.
    final def truthOpt: Option[Boolean] = this match
      case Leaf(_, _, _, truth)  => truth
      case CallPath(_, _, child) => child.truthOpt
      case Join(children) =>
        val ts = children.flatMap(_.truthOpt)
        if (ts.isEmpty) None
        else if (ts.forall(_ == ts.head)) Some(ts.head)
        else None
      case Meet(children) =>
        val ts = children.flatMap(_.truthOpt)
        if (ts.isEmpty) None
        else if (ts.forall(_ == ts.head)) Some(ts.head)
        else None
      case RefinePoint(_, child, _, _, _, _) => child.truthOpt
      case Provenance.Bot | Provenance.Top   => None
      case Placeholder(_)                    => ???

    // simple explanation is bigger (imprecise)
    def <=(that: Provenance): Boolean = {
      if this == that then true
      else if this == Bot then true
      else if that == Bot then false
      else if this == Top then false
      else if that == Top then true
      else // this and that are not Bot or Top
        (this, that) match
          case (Leaf(lnode, _, lty, _), Leaf(rnode, _, rty, _)) =>
            if lty == rty then lnode == rnode
            else lty <= rty
          case (CallPath(lcall, lty, lchild), CallPath(rcall, rty, rchild)) =>
            if lty == rty then lcall == rcall && lchild <= rchild
            else lty <= rty
          case (l @ Join(lchild), r @ Join(rchild)) =>
            if l.ty == r.ty then rchild.forall(l => lchild.exists(l <= _))
            else l.ty <= r.ty
          case (l @ Meet(lchild), r @ Meet(rchild)) =>
            if l.ty == r.ty then rchild.forall(l => lchild.exists(l <= _))
            else l.ty <= r.ty
          case _ => false
    }

    def ||(that: Provenance): Provenance = join(that).bounded

    private def join(that: Provenance): Provenance = {
      if this == Bot then return that
      else if that == Bot then return this
      else if this == Top || that == Top then return Top
      else // this and that are not Bot or Top
      if this.ty <= that.ty then return that
      else if that.ty <= this.ty then return this

      // this and that are not subsumption of each other
      (this, that) match
        case (
              Leaf(lnode, lbase, lty, ltruth),
              Leaf(rnode, rbase, rty, rtruth),
            ) =>
          if lnode == rnode then
            val base = if (lbase == rbase) lbase else None
            val truth = if (ltruth == rtruth) ltruth else None
            Leaf(lnode, base, lty || rty, truth)
          else Join(Set(this, that)).canonical
        case (CallPath(lcall, lty, lchild), CallPath(rcall, rty, rchild)) =>
          if lcall == rcall then CallPath(lcall, lty || rty, lchild || rchild)
          else Join(Set(this, that)).canonical
        case (prov: (Leaf | CallPath), Join(child)) =>
          Join(child + prov).canonical
        case (Join(child), prov: (Leaf | CallPath)) =>
          Join(child + prov).canonical
        case (Join(lchild), Join(rchild)) =>
          Join(lchild ++ rchild).canonical
        case _ => Join(Set(this, that)).canonical
    }

    def &&(that: Provenance): Provenance = meet(that).bounded

    private def meet(that: Provenance): Provenance = {
      if this == Bot || that == Bot then return Bot
      else if this == Top then return that
      else if that == Top then return this
      else // this and that are not Bot or Top
      if this.ty <= that.ty then return this
      else if that.ty <= this.ty then return that

      // this and that are not subsumption of each other
      (this, that) match
        case (
              Leaf(lnode, lbase, lty, ltruth),
              Leaf(rnode, rbase, rty, rtruth),
            ) =>
          if lnode == rnode then
            val base = if (lbase == rbase) lbase else None
            val truth = if (ltruth == rtruth) ltruth else None
            Leaf(lnode, base, lty && rty, truth)
          else Meet(Set(this, that)).canonical
        case (CallPath(lcall, lty, lchild), CallPath(rcall, rty, rchild)) =>
          if lcall == rcall then CallPath(lcall, lty && rty, lchild && rchild)
          else Meet(Set(this, that)).canonical
        case (prov: (Leaf | CallPath), Meet(child)) =>
          Meet(child + prov).canonical
        case (Meet(child), prov: (Leaf | CallPath)) =>
          Meet(child + prov).canonical
        case (Meet(lchild), Meet(rchild)) =>
          Meet(lchild ++ rchild).canonical
        case _ => Meet(Set(this, that)).canonical
    }

    def existsDuplicateCall(c: Call): Boolean =
      this match
        case CallPath(call, _, child) =>
          if call == c then true
          else child.existsDuplicateCall(c)
        case Join(child) => child.exists(_.existsDuplicateCall(c))
        case Meet(child) => child.exists(_.existsDuplicateCall(c))
        case _           => false

    def replaceCall(
      call: Call,
      ty: ValueTy,
    ): Provenance = // ONLY WORKS WITH NO VIEW
      this match
        case CallPath(c, _, child) =>
          if c == call then CallPath(c, ty, child)
          else CallPath(c, ty, child.replaceCall(call, ty))
        case Join(child) => Join(child.map(_.replaceCall(call, ty)))
        case Meet(child) => Meet(child.map(_.replaceCall(call, ty)))
        case _           => this

    def canonical: Provenance =
      this match
        case Join(set) =>
          val group = set
            .groupBy(_.ty)
            .map {
              case (ty, dupl) =>
                ty -> dupl.minBy(_.depth)
            }
            .toMap
          Join(
            group
              .filterNot {
                case (ty, _) =>
                  group.keySet.exists(otherTy =>
                    (ty <= otherTy && otherTy != ty),
                  )
              }
              .values
              .toSet,
          )
        case Meet(set) =>
          val group = set
            .groupBy(_.ty)
            .map {
              case (ty, dupl) =>
                ty -> dupl.minBy(_.depth)
            }
            .toMap
          Meet(
            group
              .filterNot {
                case (ty, _) =>
                  group.keySet.exists(otherTy =>
                    (otherTy <= ty && otherTy != ty),
                  )
              }
              .values
              .toSet,
          )
        case _ => this

    /** prepend a call to this tree. If the call site already occurs in the tree
      * (e.g., through a recursive function), the tree is not nested again: only
      * the type of the existing call node is updated. Hence, a call site occurs
      * at most once on each path of a tree.
      */
    def forReturn(call: Call, ty: ValueTy): Provenance =
      if this == Bot then Bot
      else if this == Top then Top
      else if this.existsDuplicateCall(call) then this.replaceCall(call, ty)
      else CallPath(call, ty, this).bounded

    /** bound the depth of a tree: a tree deeper than `maxDepth` is replaced by
      * the top element (no explanation), which is above every tree in the
      * order. With finitely many call sites, leaves, and types, there are only
      * finitely many trees of a bounded depth because `Join` and `Meet` have
      * sets of children.
      */
    def bounded: Provenance =
      if (this != Bot && depth > maxDepth) Top else this

    def usedForRefine(
      target: RefinementTarget,
      base: Base,
      refinedTo: ValueTy,
      refinedVarTy: ValueTy,
    ): Provenance =
      val branch: Option[Boolean] = target match
        case RefinementTarget.BranchTarget(_, isTrue) => Some(isTrue)
        case _                                        => None
      RefinePoint(
        target = target,
        child = this,
        base = Some(base),
        branch = branch,
        refined = Some(refinedTo),
        varRefined = Some(refinedVarTy),
      )

    def toTree(indent: Int): String
    def toTree: String = toTree(0)
  }

  // Provenance placeholder used to mask complex functions like GetFunctionRealm
  case class Placeholder(name: String) extends Provenance {
    lazy val ty: ValueTy = BotT
    def size: Int = 0
    def depth: Int = 0
    def leafCnt: Int = 0
    override def toString: String =
      s"$name: No explanation provided (too complex)"
    def toTree(indent: Int): String = s"${"  " * indent}$toString"
  }

  // Leaf provenance: attach base and node to recover spec text later
  case class Leaf(
    node: Node,
    base: Option[Base],
    ty: ValueTy,
    truth: Option[Boolean] = None,
  ) extends Provenance {
    def size: Int = 0
    def depth: Int = 0
    def leafCnt: Int = 1

    override def toString =
      s"Leaf(${cfg.funcOf(node).nameWithId}:${node.id}, $ty)"
    def toTree(indent: Int): String = s"${"  " * indent}$this"
  }
  case class CallPath(call: Call, ty: ValueTy, child: Provenance)
    extends Provenance {
    def size: Int = child.size + 1
    def depth: Int = child.depth + 1
    def leafCnt: Int = child.leafCnt

    override def toString =
      s"CallPath(${cfg.funcOf(call).nameWithId}:${call.id}, $ty, ${child.toString})"
    def toTree(indent: Int): String =
      s"${"  " * indent}CallPath(${cfg.funcOf(call).nameWithId}:${call.id}, $ty)\n${child
        .toTree(indent + 1)}"
  }
  case class Join(child: Set[Provenance]) extends Provenance {
    lazy val ty: ValueTy = child.toList.map(_.ty).reduce(_ || _)
    def size: Int = child.toList.map(_.size).sum + 1
    def depth: Int = child.toList.map(_.depth).max + 1
    def leafCnt: Int = child.toList.map(_.leafCnt).sum

    override def toString = s"Join(${child.toList.map(_.toString)})"
    def toTree(indent: Int): String =
      s"${"  " * indent}Join($ty)\n${child.toList.map(_.toTree(indent + 1)).mkString("\n")}"
  }

  case class Meet(child: Set[Provenance]) extends Provenance {
    lazy val ty: ValueTy = child.toList.map(_.ty).reduce(_ && _)
    def size: Int = child.toList.map(_.size).sum + 1
    def depth: Int = child.toList.map(_.depth).max + 1
    def leafCnt: Int = child.toList.map(_.leafCnt).sum

    override def toString = s"Meet(${child.toList.map(_.toString)})"
    def toTree(indent: Int): String =
      s"${"  " * indent}Meet($ty)\n${child.toList.map(_.toTree(indent + 1)).mkString("\n")}"
  }

  case class RefinePoint(
    target: RefinementTarget,
    child: Provenance,
    base: Option[Base] = None,
    branch: Option[Boolean] = None,
    refined: Option[ValueTy] = None, // e.g., True/False for branch condition
    varRefined: Option[ValueTy] =
      None, // refined variable type to show in header
  ) extends Provenance {
    lazy val ty: ValueTy = child.ty
    def size: Int = child.size
    def depth: Int = child.depth
    def leafCnt: Int = child.leafCnt

    override def toString = s"RefinePoint($target, $child)"
    def toTree(indent: Int): String =
      s"${"  " * indent}RefinePoint($target)\n${child.toTree(indent + 1)}"
  }
  object Provenance {

    /** maximum depth of provenance trees */
    val maxDepth: Int = 32

    case object Bot extends Provenance {
      lazy val ty: ValueTy = BotT
      val INF = 1e8.toInt
      def size: Int = INF
      def depth: Int = INF
      def leafCnt: Int = INF

      override def toString = "Bot"
      def toTree(indent: Int): String = s"${"  " * indent}$this"
    }
    case object Top extends Provenance {
      lazy val ty: ValueTy = BotT
      def size: Int = 0
      def depth: Int = 0
      def leafCnt: Int = 0

      override def toString = "Top"
      def toTree(indent: Int): String = s"${"  " * indent}$this"
    }

    // Create a leaf provenance without base information
    def apply(ty: ValueTy)(using nd: Node): Provenance =
      if useProvenance then Leaf(nd, None, ty, None) else Bot

    // Overloaded constructor that requires a base
    def apply(
      base: Base,
      ty: ValueTy,
      truth: Option[Boolean] = None,
    )(using nd: Node): Provenance =
      if useProvenance then Leaf(nd, Some(base), ty, truth) else Bot

    // Check whether a provenance tree involves a function by name
    def involvesFunc(prov: Provenance, fname: String): Boolean = prov match
      case Leaf(node, _, _, _) =>
        val f = cfg.funcOf(node)
        f.name == fname || f.irFunc.name == fname
      case CallPath(call, _, child) =>
        // Detect direct calls to a target algorithm by closure name or SDO method
        val direct = call.callInst match
          case ICall(_, fexpr, _) =>
            fexpr match
              case EClo(fn, _) => fn == fname
              case ECont(_)    => false
              case _           => false
          case ISdoCall(_, _, method, _) => method == fname
        direct || involvesFunc(child, fname)
      case Join(children) => children.exists(involvesFunc(_, fname))
      case Meet(children) => children.exists(involvesFunc(_, fname))
      case RefinePoint(target, child, _, _, _, _) =>
        val f = target.func
        f.name == fname || f.irFunc.name == fname || involvesFunc(child, fname)
      case Bot | Top      => false
      case Placeholder(_) => ???

    // Mask provenance tree with a placeholder if it involves an exception function
    private val ExceptionFuncs: Set[String] = Set("GetFunctionRealm")
    def isExceptionName(name: String): Boolean = ExceptionFuncs.contains(name)
    def maskExceptions(prov: Provenance): Provenance =
      ExceptionFuncs.collectFirst { case n if involvesFunc(prov, n) => n } match
        case Some(name) => Placeholder(name)
        case None       => prov
  }
  // -----------------------------------------------------------------------------
  // helpers
  // -----------------------------------------------------------------------------
  import tyStringifier.given

  /** SymExpr */
  private def symExprRule(app: Appender, expr: SymExpr): Appender =
    import SymExpr.*
    expr match
      case SEBool(bool)  => app >> bool
      case SERef(ref)    => app >> ref
      case SEExists(ref) => app >> "(exists " >> ref >> ")"
      case SETypeCheck(e, ty) =>
        symExprRule(app >> "(? ", e) >> ": " >> ty >> ")"
      case SETypeOf(base) =>
        symExprRule(app >> "(typeof ", base) >> ")"
      case SEEq(left, right) =>
        val a = symExprRule(app >> "(= ", left)
        symExprRule(a >> " ", right) >> ")"

  // Expose the helper as the given instance, avoiding self-referential implicit search issues.
  given Rule[SymExpr] = symExprRule

  /** Provenance pretty printer (spec-like) */
  given Rule[Provenance] = (app, prov) => ProvTextPrinter.print(app, prov)

  /** TypeConstr */
  given Rule[TypeProp] = (app, prop) =>
    import TypeProp.*
    given Rule[(ValueTy, Provenance)] =
      case (app, (ty, prov)) if useProvenance => app >> ty >> " ~~\n" >> prov
      case (app, (ty, prov))                  => app >> ty
    import SymTy.given
    given Rule[Map[Base, (ValueTy, Provenance)]] = sortedMapRule(sep = ": ")
    if (prop.map.nonEmpty) app >> prop.map
    prop.sexpr.fold(app) { app >> _ }

  /** TypeGuard */
  given Rule[TypeGuard] = (app, guard) =>
    given Ordering[TargetType] = Ordering.by(_.toString)
    given Rule[TargetType] = (app, tty) => app >> tty.ty
    given Rule[Map[TargetType, TypeProp]] =
      sortedMapRule("{", "}", " => ")
    def simple(g: TypeGuard): TypeGuard =
      TypeGuard(g.map.filterNot { (tty, prop) =>
        g.map.exists { (ttty, tconstr) =>
          (tty.ty != ttty.ty && tty.ty <= ttty.ty && tconstr <= prop)
        }
      })
    app >> simple(guard).map

  /** RefinementTarget */
  given Rule[RefinementTarget] = (app, target) =>
    import RefinementTarget.*
    val node = target.node
    val func = target.func
    app >> func.nameWithId >> ":" >> node.name >> ":"
    target match
      case BranchTarget(branch, isTrue) =>
        app >> (if (isTrue) "T" else "F")
      case AssertTarget(block, idx) =>
        app >> idx
      case NodeTarget(nd) => app
  given Ordering[RefinementTarget] = Ordering.by { target =>
    import RefinementTarget.*
    target match
      case BranchTarget(branch, isTrue) => (branch.id, if (isTrue) 1 else 0)
      case AssertTarget(block, idx)     => (block.id, idx)
      case NodeTarget(nd)               => (nd.id, 0)
  }

  // ---------------------------------------------------------------------------
  // Provenance Text Printer
  // ---------------------------------------------------------------------------
  object ProvTextPrinter {
    import Provenance.*
    import RefinementTarget.*
    import SymTy.*

    private def humanizeRecordNames(s: String): String =
      s.replaceAll("""\bRecord\[([A-Za-z0-9_]+)\]""", "$1")
    private def showTy(ty: ValueTy): String = humanizeRecordNames(ty.toString)

    // -----------------------------------------------------------------------
    // Ordering helpers for consistent printing
    // -----------------------------------------------------------------------
    private def stepSeqOf(node: Node): Option[List[Int]] = node.loc.map(_.steps)
    private def stepSeqOf(prov: Provenance): Option[List[Int]] = prov match
      case RefinePoint(target, child, _, _, _, _) => stepSeqOf(target.node)
      case Leaf(node, _, _, _)                    => stepSeqOf(node)
      case CallPath(call, _, child) => stepSeqOf(call).orElse(stepSeqOf(child))
      case Join(children) =>
        val seqs = children.toList.flatMap(stepSeqOf)
        if seqs.isEmpty then None else Some(seqs.minBy(stepsCode))
      case Meet(children) =>
        val seqs = children.toList.flatMap(stepSeqOf)
        if seqs.isEmpty then None else Some(seqs.minBy(stepsCode))
      case Provenance.Bot | Provenance.Top => None
      case Placeholder(_)                  => ???
    private def stepsCode(steps: List[Int]): BigInt =
      steps.foldLeft(BigInt(0))((acc, s) => acc * 1000 + BigInt(s))
    private def stepRankOf(prov: Provenance): BigInt =
      stepSeqOf(prov).map(stepsCode).getOrElse(BigInt(Long.MaxValue))

    def print(app: Appender, prov: Provenance): Appender =
      // Short-circuit for masked exception functions
      prov match
        case Placeholder(name) =>
          app :> s"$name: No explanation provided (too complex)"
        case rp: RefinePoint if containsPlaceholder(rp) =>
          // If inner provenance was masked, print placeholder only
          findPlaceholderName(rp).foreach { name =>
            app :> s"$name: No explanation provided (too complex)"
          }
        case rp: RefinePoint =>
          val func = cfg.funcOf(rp.target.node)
          val params = func.irFunc.params.map(_.lhs.toString).mkString(", ")
          app :> s"${func.irFunc.name} ( $params )"
          render(app, prov, 1)
        case _ =>
          // Unexpected, but render without header to be robust
          render(app, prov, 0)
      app

    private def indent(depth: Int): String =
      if depth <= 0 then "" else ("| " * depth)

    private def prettyBase(base: Base, node: Node): String = base match
      case x: Local => x.toString
      case s: Sym =>
        val func = cfg.funcOf(node)
        val entrySt = getResult(NodePoint(func, func.entry, emptyView))
        val opt = entrySt.locals.collectFirst {
          case (lx, v) if (v.symty match
                case SSym(ss) if ss == s => true
                case _                   => false
              ) =>
            lx
        }
        opt.map(_.toString).getOrElse("#" + s.toString)

    // Optionally carry header (node, base) to render concise summaries
    // inside conjunction blocks.
    private def render(
      app: Appender,
      prov: Provenance,
      depth: Int,
      baseCtx: Option[(Node, Base)] = None,
    ): Unit =
      prov match
        case Placeholder(name) =>
          app :> s"${indent(depth)}$name: No explanation provided (too complex)"
        case RefinePoint(
              target,
              child,
              baseOpt,
              branchOpt,
              refinedOpt,
              varRefinedOpt,
            ) =>
          val baseStr =
            baseOpt.map(b => s"`${prettyBase(b, target.node)}`").getOrElse("<>")
          val refinedStr =
            varRefinedOpt
              .orElse(refinedOpt)
              .fold(showTy(child.ty))(showTy)
          val branchStr = branchOpt.map(b => if b then "true" else "false")
          val stepStr = target.node.loc.map(_.stepString)
          val head =
            (indent(depth) + s"$baseStr is $refinedStr" +
            stepStr
              .map(s =>
                s" in the ${branchStr.getOrElse("?")} branch of step $s",
              )
              .getOrElse(""))
          app :> head
          // Print spec excerpt as a comment
          specLine(target.node)
            .map { line =>
              app :> s"${indent(depth)}  // $line"
            }
            .getOrElse(())
          // Pass base context down so Meet can show concise summaries
          render(app, child, depth, baseOpt.map(b => (target.node, b)))

        case Meet(children) =>
          app :> s"${indent(depth)}All the following statements hold:"
          val ordered = children.toList.sortBy(stepRankOf)
          ordered.foreach(render(app, _, depth, baseCtx))

        case Join(children) =>
          app :> s"${indent(depth)}Either of the following statements hold:"
          val ordered = children.toList.sortBy(stepRankOf)
          ordered.foreach(render(app, _, depth, baseCtx))

        case cp @ CallPath(call, cty, child) =>
          baseCtx.foreach { (nd, base) =>
            cp.truthOpt.foreach { b =>
              val baseStr = s"`${prettyBase(base, nd)}`"
              val truthWord = if b then "True" else "False"
              app :> s"${indent(depth)}* $baseStr is ${showTy(cty)} because `${callSig(call)}` is $truthWord"
              specLine(call)
                .map { line =>
                  app :> s"${indent(depth)}  // $line"
                }
                .getOrElse(())
            }
          }
          val callLine = callSig(call)
          app :> s"${indent(depth)}  $callLine"
          render(app, child, depth + 1, baseCtx)

        case Leaf(node, baseOpt, ty, truthOpt) =>
          val baseStr =
            baseOpt.map(b => s"`${prettyBase(b, node)}`").getOrElse("<>")
          val line = specLine(node)
          val reason = originSnippet(node)
            .orElse(
              line.flatMap(extractCond).orElse(line.map(Loc.dropStepPrefix)),
            )
          val suffix = truthOpt
            .map(b => if b then " is True" else " is False")
            .getOrElse("")
          val because = reason.map(c => s" because `$c`$suffix").getOrElse("")
          app :> s"${indent(depth)}* [ORIGIN] $baseStr is ${showTy(ty)}$because"
          // spec comment
          line
            .map { line =>
              app :> s"${indent(depth)}  // $line"
            }
            .getOrElse(())

        case _ => ()

    private def containsPlaceholder(prov: Provenance): Boolean = prov match
      case Placeholder(_)                    => true
      case RefinePoint(_, child, _, _, _, _) => containsPlaceholder(child)
      case CallPath(_, _, child)             => containsPlaceholder(child)
      case Join(children) => children.exists(containsPlaceholder)
      case Meet(children) => children.exists(containsPlaceholder)
      case _              => false

    private def findPlaceholderName(prov: Provenance): Option[String] =
      prov match
        case Placeholder(name)                 => Some(name)
        case RefinePoint(_, child, _, _, _, _) => findPlaceholderName(child)
        case CallPath(_, _, child)             => findPlaceholderName(child)
        case Join(children) =>
          children.toList.flatMap(findPlaceholderName).headOption
        case Meet(children) =>
          children.toList.flatMap(findPlaceholderName).headOption
        case _ => None

    private def algoCode(func: Func): Option[String] =
      // Prefer raw spec text to preserve wording like "If ... then".
      cfg.spec.fnameMap
        .get(func.irFunc.name)
        .map(_.code)
        .orElse(func.irFunc.algo.map(_.code))

    // Remove ecmarkup decorations (e.g., [id="..."], <emu-...> wrappers) while preserving inner text
    private def sanitizeSpec(s: String): String =
      var t = s
      // Remove bracketed id labels like [id="..."]
      t = t.replaceAll("""\s*\[id\s*=\s*(['"]).*?\1\s*]""", "")
      // Unwrap <emu-...>...</emu-...> while keeping inner text
      t = t.replaceAll(
        """<emu-[A-Za-z0-9\-]+(?:\s[^>]*?)?>(.*?)</emu-[A-Za-z0-9\-]+>""",
        "$1",
      )
      // Remove self-closing or stray emu tags
      t = t.replaceAll("""<emu-[A-Za-z0-9\-]+(?:\s[^>]*?)?/>""", "")
      t = t.replaceAll("""</?emu-[A-Za-z0-9\-]+(?:\s[^>]*?)?>""", "")
      // Remove empty references like "(see )" possibly left by empty xrefs
      t = t.replaceAll("""\(\s*see\s*\)""", "")
      // Normalize whitespace and punctuation spacing
      t = t.replaceAll("""\s+([.,;:])""", "$1").replaceAll("""\s+""", " ").trim
      t

    private def specLine(node: Node): Option[String] = for {
      loc <- node.loc
      func = cfg.funcOf(node)
      code <- algoCode(func)
      line <- loc.findStepFullLine(code)
    } yield sanitizeSpec(line)

    private def originSnippet(node: Node): Option[String] = for {
      loc <- node.loc
      func = cfg.funcOf(node)
      code <- algoCode(func)
    } yield sanitizeSpec(Loc.oneLine(loc.getString(code)))

    // Try to extract the condition from an "If <cond>, ..." line
    private def extractCond(s: String): Option[String] =
      val IfCond = "(?is).*?If\\s+(.+?)(?:,\\s*(?:then|return)|\\.)".r
      s match
        case IfCond(cond) => Some(cond.trim)
        case _            => None

    // Show a concise call signature from a call node
    private def callSig(call: Call): String = call.callInst match
      case ICall(_, fexpr, args) =>
        val as = args.map(_.toString).mkString(", ")
        // Prefer readable function name for closures/continuations
        val fname = fexpr match
          case EClo(fn, _) => fn
          case ECont(fn)   => fn
          case _           => fexpr.toString
        s"$fname ( $as )"
      case ISdoCall(_, base, method, args) =>
        val as = (base :: args).map(_.toString).mkString(", ")
        s"$method ( $as )"
  }
}
