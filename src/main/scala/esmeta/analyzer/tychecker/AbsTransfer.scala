package esmeta.analyzer.tychecker

import esmeta.cfg.{util => _, *}
import esmeta.ir.{Func => _, util => _, *}
import esmeta.state.*
import esmeta.ty.*
import esmeta.util.*
import esmeta.util.BaseUtils.*
import scala.annotation.tailrec
import esmeta.es.builtin.JOB_QUEUE

trait AbsTransferDecl { analyzer: TyChecker =>

  /** abstract transfer function */
  class AbsTransfer extends AbsTransferLike {

    // Current refinement context: used so notice() can attach branch info.
    private var currentTarget: Option[RefinementTarget] = None

    /** loading monads */
    import monad.*

    /** loading predefined abstract values */
    import AbsValue.*

    /** loading constructors */
    import SymExpr.*, SymTy.*

    // =========================================================================
    // Implementation for General AbsTransfer
    // =========================================================================
    /** transfer function for node points */
    def apply(np: NodePoint[?]): Unit =
      // record current control point for alarm
      val st = getResult(np)
      given NodePoint[?] = np
      given AbsState = st
      val NodePoint(func, node, view) = np
      node match
        case Block(_, insts, next) =>
          val newSt = insts.zipWithIndex.foldLeft(st) {
            case (nextSt, _) if nextSt.isBottom => nextSt
            case (nextSt, (inst, idx))          => transfer(inst, idx)(nextSt)
          }
          next.foreach(to => analyzer += getNextNp(np, to) -> newSt)
        case call: Call =>
          val (_, newSt) = (for {
            v <- transfer(call)
            _ <-
              if (v.isBottom) put(AbsState.Bot)
              else modify(_.define(call.lhs, v))
          } yield ())(st)
          call.next.foreach(to => analyzer += getNextNp(np, to) -> newSt)
        case br @ Branch(_, kind, c, _, thenNode, elseNode) =>
          import RefinementTarget.*
          import TargetType.*
          (for { v <- transfer(c); newSt <- get } yield {
            if (v.ty.bool.contains(true))
              val rst = refine(c, v, TrueT, Some(BranchTarget(br, true)))(newSt)
              val prop = v.guard(TrueT)
              if (detail) logRefined(BranchTarget(br, true), prop, newSt, rst)
              thenNode.map(analyzer += getNextNp(np, _) -> rst)
            if (v.ty.bool.contains(false))
              val rst =
                refine(c, v, FalseT, Some(BranchTarget(br, false)))(newSt)
              val prop = v.guard(FalseT)
              if (detail)
                logRefined(BranchTarget(br, false), prop, newSt, rst)
              elseNode.map(analyzer += getNextNp(np, _) -> rst)
          })(st)

    def logRefined(
      target: RefinementTarget,
      prop: TypeProp,
      st: AbsState,
      refinedSt: AbsState,
    ): Unit =
      val xs = for {
        (x, v) <- st.locals
        ty = v.ty(using st)
        refinedTy = refinedSt.get(x).ty(using refinedSt)
        if refinedTy != ty
      } yield x
      if (xs.isEmpty) refined -= target
      else refined += target -> (xs.toSet, prop.depth)

    def logProvenance(
      target: RefinementTarget,
      prop: TypeProp,
      st: AbsState,
      refinedSt: AbsState,
      refinedTo: ValueTy,
    ): Unit = {
      // Skip recording provenance when the refinement target function itself
      // is an exception (e.g., GetFunctionRealm). This prevents creating a
      // per-function provenance log file for those functions.
      val tname = target.func.name
      val irname = target.func.irFunc.name
      if (
        Provenance.isExceptionName(tname) || Provenance.isExceptionName(irname)
      ) return
      for {
        (x, v) <- st.locals
        ty = v.ty(using st)
        refinedTy = refinedSt.get(x).ty(using refinedSt)
        if refinedTy != ty
      } do {
        prop.map.get(x) match
          // local variable is directly refined
          case Some((bty, prov)) if ty != bty =>
            // Attach refined variable type for header display.
            val masked = Provenance.maskExceptions(prov)
            masked match
              case Placeholder(_) => () // skip counting/showing
              case _ =>
                provenances += (target, x, refinedTo) -> masked
                  .usedForRefine(target, x, refinedTo, refinedTy)
          case _ => ()
      }

      for {
        (x, v) <- st.symEnv
        ty = v
        refinedTy = refinedSt.get(x)
        if refinedTy != ty
      } do {
        prop.map.get(x) match
          // symbol is directly refined
          case Some((bty, prov)) if ty != bty =>
            refinedSt.locals.foreach { (local, v) =>
              // local variable is indirectly refined
              if st.get(local).symty.bases.contains(x) then
                val localRefinedTy = refinedSt.get(local).ty(using refinedSt)
                val masked = Provenance.maskExceptions(prov)
                masked match
                  case Placeholder(_) => () // skip counting/showing
                  case _ =>
                    provenances += (target, local, refinedTo) -> masked
                      .usedForRefine(target, local, refinedTo, localRefinedTy)
            }
          case _ => ()
      }
    }

    def refine(
      expr: Expr,
      v: AbsValue,
      ty: ValueTy,
      target: Option[RefinementTarget] = None,
    )(using st: AbsState, np: NodePoint[?]): Updater = st =>
      import TargetType.*
      val kind = TargetType(ty)
      if (inferTypeGuard) {
        val prop = v.guard(ty)
        if (detail && target.isDefined) refineWithLog(target.get, prop, ty)(st)
        else refine(prop)(st)
      } else {
        v.guard(ty) match
          case p if !p.isTop => refine(p)(st) // for default type guards
          case _ =>
            ty match // syntactic refinement
              case _ if noRefine => st
              case TrueT         => syntacticRefine(expr, true)(st)
              case FalseT        => syntacticRefine(expr, false)(st)
              case _ => throw new Exception(s"Unsupported type: $ty")
      }

    /** get next node point */
    def getNextNp(fromCp: NodePoint[Node], to: Node): NodePoint[Node] =
      fromCp.copy(node = to)

    /** transfer function for return points */
    def apply(rp: ReturnPoint): Unit = if (!skipReturn(rp.func)) {
      var AbsRet(value, effect) = getResult(rp)
      for {
        callerNps <- retEdges.get(rp)
        callerNp <- callerNps
        nextNp <- getAfterCallNp(callerNp)
      } {
        given callerSt: AbsState = callInfo(callerNp)
        val retTy = rp.func.retTy.ty.toValue
        val weakenedSt = if (useEffect) callerSt.weaken(effect) else callerSt
        val newV = {
          given AbsState = weakenedSt
          if (canUseReturnTy(rp.func))
            typedReturnValue(rp.func, callerNp, effect)
          else instantiate(value, callerNp, effect) ⊓ AbsValue(retTy)
        }
        val nextSt = weakenedSt.update(callerNp.node.lhs, newV)
        analyzer += nextNp -> nextSt
      }
    }

    /** get after call node point */
    def getAfterCallNp(callerNp: NodePoint[Call]): Option[NodePoint[Node]] =
      callerNp.node.next.map(nextNode => callerNp.copy(node = nextNode))

    /** transfer function for call instructions */
    def transfer(
      call: Call,
    )(using np: NodePoint[?]): Result[AbsValue] = {
      val callerNp = NodePoint(np.func, call, np.view)
      call.callInst match {
        case ICall(_, fexpr, args) =>
          for {
            fv <- transfer(fexpr)
            st <- get
            given AbsState = st
            fty = fv.ty
            vs <- join(args.map(transfer(_, forArg = true)))
          } yield {
            val cloRes = fty.clo match
              case CloTopTy           => AnyT
              case CloArrowTy(_, ret) => ret
              case CloSetTy(names) =>
                for {
                  fname <- names
                  f <- cfg.fnameMap.get(fname)
                } {
                  val captured: Map[Name, AbsValue] = Map() // TODO
                  doCall(callerNp, f, st, args, vs, captured, f.isMethod)
                }
                BotT
            val contRes = fty.cont match
              case Inf => AnyT
              case Fin(fids) =>
                for {
                  fid <- fty.cont.toIterable(stop = false)
                  f <- cfg.funcMap.get(fid)
                  view = if (typeSens) View(vs.map(_.ty)) else emptyView
                  tgt = Some(NodePoint(f, f.entry, view))
                } {
                  val captured: Map[Name, AbsValue] = Map() // TODO
                  doCall(callerNp, f, st, args, vs, captured, f.isMethod, tgt)
                }
                BotT
            AbsValue(cloRes || contRes)
          }
        case ISdoCall(_, base, method, args) =>
          for {
            bv <- transfer(base)
            vs <- join(args.map(transfer(_, forArg = true)))
            st <- get
            given AbsState = st
            bty = bv.ty
          } yield {
            var newV: AbsValue = AbsValue.Bot
            // lexical sdo
            newV ⊔= bv.getLexical(method)

            // syntactic sdo
            for ((sdo, ast) <- bv.getSdo(method))
              doCall(callerNp, sdo, st, base :: args, ast :: vs, method = true)

            newV
          }
      }
    }

    /** handle calls */
    def doCall(
      callerNp: NodePoint[Call],
      callee: Func,
      callerSt: AbsState,
      args: List[Expr],
      vs: List[AbsValue],
      captured: Map[Name, AbsValue] = Map(),
      method: Boolean = false,
      contTarget: Option[NodePoint[Node]] = None,
    ): Unit = {
      given AbsState = callerSt
      callInfo += callerNp -> callerSt
      analyzer.argsInfo += callerNp -> vs
      if (skipReturn(callee)) {
        val call = callerNp.node
        val retTy = callee.retTy.ty.toValue
        var newRetV = (for {
          refiner <- manualRefiners.get(callee.name)
          v = refiner(callee, vs, retTy, callerSt)
          newV = instantiate(v, callerNp)
        } yield newV).getOrElse {
          val v = AbsValue(retTy)
          v.bind
        }
        if (useSyntacticweaken) newRetV = newRetV.weakenMutable(using callerNp)
        for {
          nextNp <- getAfterCallNp(callerNp)
          newSt = callerSt.define(call.lhs, newRetV)
        } analyzer += nextNp -> newSt
      }
      // get locals
      val locals = getLocals(callerNp, callee, method, vs) ++ captured
      // keep caller state to restore it
      contTarget match
        case Some(target) =>
          analyzer += target -> getCalleeState(callerSt, locals, callee)
        case None =>
          for {
            (calleeView, newLocals) <- getCalleeEntries(callerNp, locals)
            calleeSt = getCalleeState(callerSt, newLocals, callee)
            calleeNp = NodePoint(callee, callee.entry, calleeView)
          } {
            // add callee to worklist
            analyzer += calleeNp -> calleeSt
            // add return edges from callee to caller
            val rp = ReturnPoint(callee, calleeNp.view)
            val set = retEdges.getOrElse(rp, Set())
            retEdges += rp -> (set + callerNp)
            // propagate callee analysis result
            propagate(rp, callerNp)
          }
    }

    /** conversion to symbolic references */
    def toSymRef(expr: Expr, value: AbsValue): Option[SymRef] =
      value.symty match
        case ref: SymRef => Some(ref)
        case _ =>
          expr match
            case ERef(ref) => toSymRef(ref)
            case _         => None

    /** conversion to symbolic references */
    def toSymRef(ref: Ref, value: AbsValue): Option[SymRef] =
      value.symty match
        case ref: SymRef => Some(ref)
        case _           => toSymRef(ref)

    /** conversion to symbolic references */
    def toSymRef(ref: Ref): Option[SymRef] = ref match
      case x: Local => Some(SVar(x))
      case Field(base, EStr(field)) =>
        for {
          b <- toSymRef(base)
        } yield SField(b, STy(StrT(field)))
      case _ => None

    def reduce(expr: Expr, value: AbsValue): AbsValue =
      toSymRef(expr, value).map(AbsValue(_)).getOrElse(value)

    /** get local variables */
    def getLocals(
      callerNp: NodePoint[Call],
      callee: Func,
      method: Boolean,
      vs: List[AbsValue],
    ): List[(Local, AbsValue)] = {
      val arity @ (from, to) = callee.arity
      val len = vs.length
      if (config.checkArity && (len < from || to < len))
        val callPoint = CallPoint(callerNp.func, callerNp.node, callee)
        addError(ArityMismatch(callPoint, len))
      // get parameters
      val params: List[Param] = callee.irFunc.params
      // full arguments with optional parameters
      // construct local type environment
      (for {
        ((param, arg), idx) <- (params zip vs).zipWithIndex
      } yield param.lhs -> assignArg(callerNp, callee, method, idx, param, arg))
    }

    /** assign argument to parameter */
    def assignArg(
      callerNp: NodePoint[Call],
      callee: Func,
      method: Boolean,
      idx: Int,
      param: Param,
      arg: AbsValue,
    ): AbsValue =
      given AbsState = getResult(callerNp)
      val paramTy = param.ty.ty.toValue
      val argTy = arg.ty
      if (method && idx == 0) () /* ignore `this` for method calls */
      else if (config.checkParamType && !(argTy <= paramTy))
        val callPoint = CallPoint(callerNp.func, callerNp.node, callee)
        addError(ParamTypeMismatch(ArgAssignPoint(callPoint, idx), argTy))
      AbsValue(paramTy && argTy)

    /** callee entries */
    def getCalleeEntries(
      callerNp: NodePoint[Call],
      locals: List[(Local, AbsValue)],
    ): List[(View, List[(Local, AbsValue)])] = {
      given AbsState = getResult(callerNp)
      if (typeSens) {
        val tys = locals.map { (_, value) => value.ty }
        val xs = locals.map { (x, _) => x }
        for {
          ts <- toAtomic(tys)
          view = View(ts)
          newLocals = xs zip ts.map(AbsValue(_))
        } yield view -> newLocals
      } else List(emptyView -> locals.map { (x, v) => x -> AbsValue(v.ty) })
    }

    def toAtomic(tys: List[ValueTy]): List[List[ValueTy]] = tys match
      case Nil => List(Nil)
      case head :: tail =>
        val tails = toAtomic(tail)
        for {
          h <- head.toAtomicTys
          t <- tails
        } yield h :: t

    /** propagate callee analysis result */
    def propagate(rp: ReturnPoint, callerNp: NodePoint[Call]): Unit = {
      if (!skipReturn(rp.func)) {
        val AbsRet(value, effect) = getResult(rp)
        (for {
          nextNp <- getAfterCallNp(callerNp)
          callerSt = callInfo(callerNp)
          given AbsState = callerSt
          retTy = rp.func.retTy.ty.toValue
          weakenedSt = if (useEffect) callerSt.weaken(effect) else callerSt
          newV = {
            given AbsState = weakenedSt
            if (canUseReturnTy(rp.func))
              typedReturnValue(rp.func, callerNp, effect)
            else instantiate(value, callerNp, effect) ⊓ AbsValue(retTy)
          }
          if !newV.isBottom
        } yield analyzer += nextNp -> weakenedSt.define(
          callerNp.node.lhs,
          newV,
        ))
          .getOrElse {
            if (!getResult(rp).isBottom) worklist += rp
          }
      }
    }

    /** weaken the state by a write to the field reference `ref` */
    private def weaken(
      ref: Ref,
      delete: Boolean = false,
    )(using np: NodePoint[?]): Updater =
      def effectOf(ref: Ref, delete: Boolean): Result[Effect] = ref match
        case Field(base, fexpr) =>
          for {
            bv <- transfer(ERef(base))
            fv <- transfer(fexpr)
            given AbsState <- get
            // unknown field name: every field of the base object
            own = (fv.ty.str.getSingle, delete) match
              case (One(f), false) => Effect.Empty.fieldUpdate(f, bv.ty)
              case (One(f), true)  => Effect.Empty.fieldDelete(f, bv.ty)
              case (_, false)      => Effect.Empty.allFieldsUpdate(bv.ty)
              case (_, true)       => Effect.Empty.allFieldsDelete(bv.ty)
            // a list or map in a field is changed in place
            outer <-
              if (bv.ty.list.isBottom && bv.ty.map.isBottom) pure(Effect.Empty)
              else effectOf(base, delete = false)
          } yield own ⊔ outer
        case _ => pure(Effect.Empty)
      for {
        effect <- effectOf(ref, delete)
        _ <- modify(weakenBy(effect))
      } yield ()

    /** weaken the state by a write effect, which is recorded for the callers
      * only when the effect system is enabled
      */
    private def weakenBy(effect: Effect)(st: AbsState): AbsState =
      val weakened = st.weaken(effect)
      if (useEffect) weakened else weakened.copy(effect = st.effect)

    /** transfer function for normal instructions */
    def transfer(
      inst: NormalInst,
    )(using np: NodePoint[?]): Updater = transfer(inst, -1)

    /** transfer function for normal instructions */
    def transfer(
      inst: NormalInst,
      idx: Int,
    )(using np: NodePoint[?]): Updater = inst match {
      case IExpr(expr) =>
        for {
          v <- transfer(expr)
          _ <- if (v.isBottom) put(AbsState.Bot) else pure(())
        } yield ()
      case ILet(id, expr) =>
        for {
          v <- transfer(expr)
          _ <- modify(_.define(id, v))
          st <- get
        } yield ()
      case IAssign(x: Local, expr) =>
        for {
          given AbsState <- get
          tv <- transfer(expr)
          v =
            if (useSyntacticweaken) AbsValue(tv.ty)
            else tv
          _ <- modify(_.update(x, v))
        } yield ()
      case IAssign(Field(x: Local, EStr(f)), expr) =>
        for {
          v <- transfer(expr)
          given AbsState <- get
          _ <- modify(_.update(x, f, v))
        } yield ()
      case IAssign(ref @ Field(x: Local, _), expr) =>
        for {
          v <- transfer(expr)
          _ <- weaken(ref)
          // writing an element of a local list joins its element type
          given AbsState <- get
          l <- transfer(ERef(x))
          _ <-
            if (l.ty.list.isBottom) pure(())
            else
              val lty = l.ty.copied(list = ListT(l.ty.list.elem || v.ty).list)
              modify(_.update(x, AbsValue(lty)))
        } yield ()
      case IAssign(ref, expr)  => weaken(ref)
      case IExpand(base, expr) => weaken(Field(base, expr))
      case IDelete(base, expr) => weaken(Field(base, expr), delete = true)
      case IPush(expr, ERef(list: Local), _) =>
        for {
          given AbsState <- get
          l <- transfer(list)
          v <- transfer(expr)
          elem = l.ty.list.elem || v.ty
          newV = AbsValue(ListT(elem))
          _ <- modify(_.update(list, newV))
        } yield ()
      case IPush(expr, ERef(list), _) => weaken(list)
      case IPush(expr, list, _)       => modify(weakenBy(Effect.All))
      case IPop(lhs, list, front) =>
        for {
          v <- transfer(list)
          pv <- id(_.pop(v, front))
          _ <- modify(_.define(lhs, pv))
        } yield ()
      case inst @ IReturn(expr) =>
        for {
          v <- transfer(expr)
          st <- get
          ef <- get(_.effect)
          _ <- doReturn(inst, st, v, if (useEffect) ef else Effect.Bot)
          _ <- put(AbsState.Bot)
        } yield ()
      case IAssert(expr: EYet) =>
        st => st /* skip not yet compiled assertions */
      case IAssert(expr) =>
        for {
          v <- transfer(expr)
          st <- get
          prop = v.guard(TrueT)
          block = np.node match
            case block: Block => Some(block)
            case _            => None
          _ <- modify(
            refine(
              expr,
              v,
              TrueT,
              block.map(b => RefinementTarget.AssertTarget(b, idx)),
            )(using st),
          )
          refinedSt <- get
          given AbsState = refinedSt
          _ = if (detail) np.node match
            case block: Block =>
              logRefined(
                RefinementTarget.AssertTarget(block, idx),
                prop,
                st,
                refinedSt,
              )
            case _ =>
          _ <- if (v ⊑ False) put(AbsState.Bot) else pure(())
        } yield ()
      case IPrint(expr) => st => st /* skip */
      case INop()       => st => st /* skip */
    }

    /** update return points */
    def doReturn(
      irReturn: Return,
      givenSt: AbsState,
      v: AbsValue,
      effect: Effect,
    )(using np: NodePoint[Node]): Unit =
      val NodePoint(func, node, view) = np
      val irp = InternalReturnPoint(func, node, irReturn)
      val entryView = getEntryView(view)
      val entryNp = NodePoint(func, func.entry, entryView)
      val entrySt = getResult(entryNp)
      val givenV = v.forReturn(givenSt, func, entrySt)
      val rp = ReturnPoint(func, entryView)
      given AbsState = entrySt
      val newV = func.retTy.ty match
        case _: UnknownTy        => givenV
        case expectedTy: ValueTy =>
          // return type check when it is a known type
          val givenTy = givenV.ty(using entrySt)
          if (givenTy <= expectedTy) givenV
          else
            if (config.checkReturnType)
              addError(ReturnTypeMismatch(irp, givenTy))
            AbsValue(STy(givenTy && expectedTy), givenV.guard)

      val newRet = AbsRet(newV, effect)
      if (!newV.isBottom)
        val oldRet @ AbsRet(oldV, oldEffect) = getResult(rp)
        if (!oldRet.isBottom && useRepl) Repl.merged = true
        if (newRet !⊑ oldRet) {
          val v = (oldV ⊔ newV)
          rpMap += rp -> AbsRet(v, oldEffect ⊔ effect)
          worklist += rp
        }

    /** transfer function for expressions */
    def transfer(expr: Expr)(using np: NodePoint[Node]): Result[AbsValue] =
      transfer(expr, forArg = false)

    /** transfer function for expressions */
    def transfer(
      expr: Expr,
      forArg: Boolean,
    )(using np: NodePoint[Node]): Result[AbsValue] = st => {
      val (v, newSt) = (for {
        v <- basicTransfer(expr, forArg)
        given AbsState <- get
        guard <- if (inferTypeGuard) inferGuard(expr) else pure(TypeGuard())
        newV = if (inferTypeGuard) v.addGuard(guard).bind else v
      } yield
        if (!useSyntacticweaken) newV
        else newV.weakenMutable)(st)
      // No propagation if the result of the expression is bottom
      if (v.isBottom) (v, AbsState.Bot) else (v, newSt)
    }

    /** transfer function for expressions */
    def basicTransfer(
      expr: Expr,
      forArg: Boolean,
    )(using np: NodePoint[Node]): Result[AbsValue] = expr match {
      case EParse(code, rule) =>
        for {
          c <- transfer(code)
          r <- transfer(rule)
          given AbsState <- get
        } yield c.parse(r)
      case EGrammarSymbol(name, params) =>
        val s = GrammarSymbol(name, params)
        AbsValue(GrammarSymbolT(s))
      case ESourceText(expr) =>
        for {
          v <- transfer(expr)
        } yield StrTop
      case EYet(msg) =>
        if (yetThrow) notSupported(msg)
        else AbsValue.Bot
      case EContains(list, elem) =>
        for {
          l <- transfer(list)
          v <- transfer(elem)
          given AbsState <- get
        } yield
          if (l.ty.list.isBottom) AbsValue.Bot
          else BoolTop
      case ESubstring(expr, from, None) =>
        for {
          v <- transfer(expr)
          f <- transfer(from)
        } yield v.substring(f)
      case ESubstring(expr, from, Some(to)) =>
        for {
          v <- transfer(expr)
          f <- transfer(from)
          t <- transfer(to)
        } yield v.substring(f, t)
      case ETrim(expr, isStarting) =>
        for {
          v <- transfer(expr)
        } yield v.trim(isStarting)
      case ERef(ref) =>
        for {
          v <- transfer(ref, forArg)
        } yield v
      case unary @ EUnary(_, expr) =>
        for {
          v <- transfer(expr)
          st <- get
          v0 <- transfer(st, unary, v)
        } yield v0
      case binary @ EBinary(BOp.And | BOp.Or, left, right) =>
        shortCircuit(binary, left, right)
      case binary @ EBinary(_, left, right) =>
        for {
          lv <- transfer(left)
          rv <- transfer(right)
          st <- get
          v <- transfer(st, binary, lv, rv)
        } yield v
      case EVariadic(vop, exprs) =>
        for {
          vs <- join(exprs.map(transfer))
          st <- get
        } yield transfer(st, vop, vs)
      case EMathOp(mop, exprs) =>
        for {
          vs <- join(exprs.map(transfer))
          st <- get
        } yield transfer(st, mop, vs)
      case EConvert(cop, expr) =>
        import COp.*
        for {
          v <- transfer(expr)
          r <- cop match
            case ToStr(Some(radix)) => transfer(radix)
            case ToStr(None)        => pure(AbsValue(MathT(10)))
            case _                  => pure(AbsValue.Bot)
          given AbsState <- get
        } yield v.convertTo(cop, r)
      case EExists(ref) =>
        for {
          v <- get(_.exists(ref))
        } yield v
      case ETypeOf(base) =>
        for {
          v <- transfer(base)
          given AbsState <- get
        } yield v.typeOf
      case EInstanceOf(expr, target) =>
        for {
          v <- transfer(expr)
          t <- transfer(target)
        } yield v.instanceOf(t)
      case ETypeCheck(expr, ty) =>
        for {
          v <- transfer(expr)
          b <- get(_.typeCheck(v, ty.toValue))
        } yield AbsValue(b)
      case ESizeOf(expr) =>
        for {
          v <- transfer(expr)
          given AbsState <- get
        } yield v.sizeOf
      case EClo(fname, captured) => AbsValue(CloT(fname))
      // TODO for {
      //   given AbsState <- get
      //   vs <- join(captured.map(transfer))
      //   pairs = captured zip vs
      //   _ <- join(pairs.map { (x, v) =>
      //     val record = v.ty.record match
      //       case RecordTy.Top => RecordTy.Top
      //       case RecordTy.Elem(map) =>
      //         RecordTy.Elem(map.map { (x, fm) => x -> FieldMap.Top })
      //     val newV = AbsValue(ValueTy(record = record))
      //     modify(_.update(x, newV, refine = true))
      //   })
      // } yield AbsValue(CloT(fname))
      case ECont(fname) => AbsValue(ContT(cfg.fnameMap(fname).id))
      case EDebug(expr) =>
        for {
          v <- transfer(expr)
          st <- get
          _ = debug(s"[[ $expr @ $np ]]($st) = $v")
        } yield v
      case ERandom() => pure(NumberTop)
      case EResolvePath(base, path) =>
        for {
          _ <- transfer(base)
          _ <- transfer(path)
        } yield StrTop
      case EReadFile(path) =>
        for {
          _ <- transfer(path)
        } yield AbsValue(StrT || UndefT)
      case ESyntactic(name, _, rhsIdx, _) =>
        pure(AbsValue(AstT(name, rhsIdx)))
      case ELexical(name, expr) => pure(AbsValue(AstT))
      case ERecord(
            tname @ "CompletionRecord",
            List(
              ("Type", EEnum("normal")),
              ("Value", expr),
              ("Target", EEnum("empty")),
            ),
          ) if inferTypeGuard =>
        for {
          v <- transfer(expr)
          given AbsState <- get
          newV = v.symty match
            case STy(sty) => AbsValue(NormalT(sty))
            case s        => AbsValue(SNormal(s))
        } yield newV
      case ERecord(tname, fields) =>
        for {
          pairs <- join(fields.map {
            case (f, expr) =>
              for {
                v <- transfer(expr)
              } yield (f, v)
          })
          lv <- id(_.allocRecord(tname, pairs))
        } yield lv
      case EMap((kty, vty), _) => AbsValue(MapT(kty.toValue, vty.toValue))
      case EList(exprs) =>
        for {
          vs <- join(exprs.map(transfer))
          lv <- id(_.allocList(vs))
        } yield lv
      case ECopy(obj) =>
        for {
          v <- transfer(obj)
          lv <- id(_.copy(v))
        } yield lv
      case EKeys(map, intSorted) =>
        for {
          v <- transfer(map)
          lv <- id(_.keys(v, intSorted))
        } yield lv
      case EMath(n)              => AbsValue(MathT(n))
      case EInfinity(pos)        => AbsValue(InfinityT(pos))
      case ENumber(n) if n.isNaN => AbsValue(NumberT(Number(Double.NaN)))
      case ENumber(n)            => AbsValue(NumberT(Number(n)))
      case EBigInt(n)            => AbsValue(BigIntT)
      case EStr(str)             => AbsValue(StrT(str))
      case EBool(b)              => AbsValue(BoolT(b))
      case EUndef()              => AbsValue(UndefT)
      case ENull()               => AbsValue(NullT)
      case EEnum(name)           => AbsValue(EnumT(name))
      case ECodeUnit(c)          => AbsValue(CodeUnitT)
    }

    // short circuit evaluation
    def shortCircuit(
      binary: EBinary,
      left: Expr,
      right: Expr,
    )(using np: NodePoint[Node]): Result[AbsValue] = for {
      l <- transfer(left)
      given AbsState <- get
      v <- binary.bop match {
        case BOp.And =>
          val r: Result[AbsValue] = (st: AbsState) =>
            var bools = Set[Boolean]()
            val lbools = l.ty.bool.set
            if (lbools.contains(false)) bools += false
            if (lbools.contains(true)) {
              val block = np.node match
                case block: Block => Some(block)
                case _            => None
              val (r, _) = transfer(right)(refine(left, l, TrueT)(st))
              bools ++= r.ty.bool.set
            }
            (AbsValue(BoolT(bools)), st)
          r
        case BOp.Or =>
          val r: Result[AbsValue] = (st: AbsState) =>
            var bools = Set[Boolean]()
            val lbools = l.ty.bool.set
            if (lbools.contains(true)) bools += true
            if (lbools.contains(false))
              val (r, _) = transfer(right)(refine(left, l, FalseT)(st))
              bools ++= r.ty.bool.set
            (AbsValue(BoolT(bools)), st)
          r
        case _ =>
          for {
            r <- transfer(right)
            st <- get
            v = transfer(st, binary, l, r)
          } yield v
      }
    } yield v

    /** get a type guard */
    def inferGuard(expr: Expr)(using np: NodePoint[?]): Result[TypeGuard] = {
      import TargetType.*
      given Node = np.node
      expr match {
        case ERecord(tname @ "CompletionRecord", fields) =>
          for {
            pairs <- join(fields.map {
              case (f, expr) =>
                for {
                  v <- transfer(expr)
                } yield (f, v)
            })
            v <- id(_.allocRecord(tname, pairs))
            given AbsState <- get
          } yield v.guard
        case EBinary(BOp.Lt, l, r) =>
          for {
            lv <- transfer(l)
            rv <- transfer(r)
            given AbsState <- get
          } yield {
            val lty = lv.ty
            val rty = rv.ty
            val lmath = lty.math
            val rmath = rty.math
            def aux(
              lty: ValueTy,
              rty: ValueTy,
              pos: Boolean,
              isLt: Boolean,
            ): Option[ValueTy] = {
              var math = lty.math
              val infinity = lty.infinity --
                (if (!(isLt ^ pos)) InfinityTy.Pos else InfinityTy.Neg)
              var number = lty.number
              if (lty.math <= MathTy.Int) rty.getSingle match
                case One(Math(0)) =>
                  math = (isLt, pos) match
                    case (true, true)   => /* x < 0 */ MathTy.NegInt
                    case (true, false)  => /* x >= 0 */ MathTy.NonNegInt
                    case (false, true)  => /* x > 0 */ MathTy.PosInt
                    case (false, false) => /* x <= 0 */ MathTy.NonPosInt
                case One(Math(v)) if v < 0 =>
                  math = (isLt, pos) match
                    case (true, true)   => /* x < N */ MathTy.NegInt
                    case (true, false)  => /* x >= N */ MathTy.Int
                    case (false, true)  => /* x > N */ MathTy.Int
                    case (false, false) => /* x <= N */ MathTy.NegInt
                case One(Math(v)) if v > 0 =>
                  math = (isLt, pos) match
                    case (true, true)   => /* x < P */ MathTy.Int
                    case (true, false)  => /* x >= P */ MathTy.PosInt
                    case (false, true)  => /* x > P */ MathTy.PosInt
                    case (false, false) => /* x <= P */ MathTy.Int
                case _ =>
              if (lty.number <= NumberTy.Int) rty.getSingle match
                case One(Number(0)) =>
                  number = (isLt, pos) match
                    case (true, true)   => /* x < 0 */ NumberTy.NegInt
                    case (true, false)  => /* x >= 0 */ NumberTy.NonNegInt
                    case (false, true)  => /* x > 0 */ NumberTy.PosInt
                    case (false, false) => /* x <= 0 */ NumberTy.NonPosInt
                case One(Number(v)) if v < 0 =>
                  number = (isLt, pos) match
                    case (true, true)   => /* x < N */ NumberTy.NegInt
                    case (true, false)  => /* x >= N */ NumberTy.Int
                    case (false, true)  => /* x > N */ NumberTy.Int
                    case (false, false) => /* x <= N */ NumberTy.NegInt
                case One(Number(v)) if v > 0 =>
                  number = (isLt, pos) match
                    case (true, true)   => /* x < P */ NumberTy.Int
                    case (true, false)  => /* x >= P */ NumberTy.PosInt
                    case (false, true)  => /* x > P */ NumberTy.PosInt
                    case (false, false) => /* x <= P */ NumberTy.Int
                case _ =>
              val refinedTy = ValueTy(
                math = math,
                infinity = infinity,
                number = number,
                bigInt = lty.bigInt,
              )
              if (lty != refinedTy) Some(refinedTy) else None
            }
            var lmap: Map[TargetType, TypeProp] = Map()
            toSymRef(l, lv).map { ref =>
              aux(lty, rty, true, true).map { thenTy =>
                if (lty != thenTy && !thenTy.isBottom)
                  toBase(ref -> thenTy, np, Some(true)).map { pair =>
                    lmap += TargetType(TrueT) -> TypeProp(pair)
                  }
              }
              aux(lty, rty, false, true).map { elseTy =>
                if (lty != elseTy && !elseTy.isBottom)
                  toBase(ref -> elseTy, np, Some(false)).map { pair =>
                    lmap += TargetType(FalseT) -> TypeProp(pair)
                  }
              }
            }
            var rmap: Map[TargetType, TypeProp] = Map()
            toSymRef(r, rv).map { ref =>
              aux(rty, lty, true, false).map { thenTy =>
                if (rty != thenTy && !thenTy.isBottom)
                  toBase(ref -> thenTy, np, Some(true)).map { pair =>
                    rmap += TargetType(TrueT) -> TypeProp(pair)
                  }
              }
              aux(rty, lty, false, false).map { elseTy =>
                if (rty != elseTy && !elseTy.isBottom)
                  toBase(ref -> elseTy, np, Some(false)).map { pair =>
                    rmap += TargetType(FalseT) -> TypeProp(pair)
                  }
              }
            }
            val lguard = TypeGuard(lmap)
            val rguard = TypeGuard(rmap)
            val guard = (for {
              tty <- List(TargetType(TrueT), TargetType(FalseT))
              prop = {
                lguard(tty) &&
                rguard(tty)
              }
              newProp = prop
              if newProp.nonTop
            } yield tty -> newProp).toMap
            TypeGuard(guard)
          }
        case EBinary(BOp.Eq, ERef(ref), r) =>
          for {
            lv <- transfer(ref)
            rv <- transfer(r)
            given AbsState <- get
          } yield {
            val lty = lv.ty
            val rty = rv.ty
            val thenTy = lty && rty
            val elseTy = if (rty.isSingle) lty -- rty else lty
            var guard: Map[TargetType, TypeProp] = Map()
            var bools = Set(true, false)
            toSymRef(ref, lv).map { ref =>
              if (thenTy.isBottom) bools -= true
              else
                toBase(ref -> thenTy, np, Some(true)).map { pair =>
                  guard += TargetType(TrueT) -> TypeProp(pair)
                }
              if (elseTy.isBottom) bools -= false
              else
                toBase(ref -> elseTy, np, Some(false)).map { pair =>
                  guard += TargetType(FalseT) -> TypeProp(pair)
                }
            }
            TypeGuard(guard)
          }
        case ETypeCheck(ERef(ref), givenTy) =>
          for {
            lv <- transfer(ref)
            given AbsState <- get
          } yield {
            val lty = lv.ty
            val rty = givenTy.toValue
            val thenTy = lty && rty
            val elseTy = lty -- rty
            var guard: Map[TargetType, TypeProp] = Map()
            var bools = Set(true, false)
            toSymRef(ref, lv).map { ref =>
              if (lty != thenTy)
                if (thenTy.isBottom) bools -= true
                else
                  toBase(ref -> thenTy, np, Some(true)).map { pair =>
                    guard += TargetType(TrueT) -> TypeProp(pair)
                  }
              if (lty != elseTy)
                if (elseTy.isBottom) bools -= false
                else
                  toBase(ref -> elseTy, np, Some(false)).map { pair =>
                    guard += TargetType(FalseT) -> TypeProp(pair)
                  }
            }
            TypeGuard(guard)
          }
        case EExists(Field(x: Local, EStr(field))) =>
          val binding = Binding.Exist
          for {
            lv <- transfer(x)
            given AbsState <- get
          } yield {
            val lty = lv.ty
            def aux(binding: Binding) = ValueTy(
              ast = lty.ast,
              record = lty.record.update(field, binding, refine = true),
            )
            val thenTy = aux(binding)
            val elseTy = aux(lty.record(field) -- binding)
            var guard: Map[TargetType, TypeProp] = Map()
            var bools = Set(true, false)
            toSymRef(x, lv).map { ref =>
              if (lty != thenTy)
                if (thenTy.isBottom) bools -= true
                else
                  toBase(ref -> thenTy, np, Some(true)).map { pair =>
                    guard += TargetType(TrueT) -> TypeProp(pair)
                  }
              if (lty != elseTy)
                if (elseTy.isBottom) bools -= false
                else
                  toBase(ref -> elseTy, np, Some(false)).map { pair =>
                    guard += TargetType(FalseT) -> TypeProp(pair)
                  }
            }
            TypeGuard(guard)
          }
        case EExists(Field(x: Local, field)) =>
          for {
            bv <- transfer(x)
            fv <- transfer(field)
            given AbsState <- get
          } yield {
            var guard: Map[TargetType, TypeProp] = Map()
            for {
              bref <- toSymRef(x, bv)
              fref <- toSymRef(field, fv)
              pexpr = SEExists(SField(bref, fref))
            } guard += TargetType(TrueT) -> TypeProp(pexpr)
            TypeGuard(guard)
          }
        case EBinary(BOp.Eq, ETypeOf(l), ETypeOf(r)) =>
          for {
            lv <- transfer(l)
            rv <- transfer(r)
          } yield {
            var guard: Map[TargetType, TypeProp] = Map()
            for {
              lref <- toSymRef(l, lv)
              rref <- toSymRef(r, rv)
              ltypeOf = SETypeOf(SERef(lref))
              rtypeOf = SETypeOf(SERef(rref))
              pexpr = SEEq(ltypeOf, rtypeOf)
            } guard += TargetType(TrueT) -> TypeProp(pexpr)
            TypeGuard(guard)
          }
        case EBinary(BOp.Eq, ETypeOf(ERef(ref)), r) =>
          for {
            lv <- transfer(ref)
            rv <- transfer(r)
            given AbsState <- get
          } yield {
            val lty = lv.ty
            val rty = rv.ty
            def aux(positive: Boolean): ValueTy = rty.str.getSingle match
              case One(tname) =>
                val vty = ValueTy.fromTypeOf(tname)
                if (positive) lty && vty else lty -- vty
              case _ => lty
            val thenTy = aux(true)
            val elseTy = aux(false)
            var guard: Map[TargetType, TypeProp] = Map()
            var bools = Set(true, false)
            toSymRef(ref, lv).map { ref =>
              if (lty != thenTy)
                if (thenTy.isBottom) bools -= true
                else
                  toBase(ref -> thenTy, np, Some(true)).map { pair =>
                    guard += TargetType(TrueT) -> TypeProp(pair)
                  }
              if (lty != elseTy)
                if (elseTy.isBottom) bools -= false
                else
                  toBase(ref -> elseTy, np, Some(false)).map { pair =>
                    guard += TargetType(FalseT) -> TypeProp(pair)
                  }
            }
            TypeGuard(guard)
          }
        case EUnary(UOp.Not, e) =>
          for {
            v <- transfer(e)
            given AbsState <- get
            ty = v.ty
            guard = v.guard
            lt = guard(TargetType(TrueT))
            lf = guard(TargetType(FalseT))
          } yield {
            var guard: Map[TargetType, TypeProp] = Map()
            guard += TargetType(TrueT) -> lf
            guard += TargetType(FalseT) -> lt
            TypeGuard(guard)
          }
        case EBinary(BOp.Or, l, r) =>
          for {
            lv <- transfer(l)
            st <- get
            given AbsState = st
            lty = lv.ty
            rv <- transfer(r)
            rty = rv.ty
            hasT = lty.bool.contains(true)
            lguard = lv.guard
            lt = lguard(TargetType(TrueT))
            lf = lguard(TargetType(FalseT))
          } yield {
            var guard: Map[TargetType, TypeProp] = Map()
            val refinedSt = if (lf.isTop) st else refine(lf)(st)
            val (thenProp, _) = (for {
              rv <- transfer(r)
              rt = rv.guard(TargetType(TrueT))
            } yield if (hasT) lt || rt else rt)(refinedSt)
            if (thenProp.nonTop)
              guard += TargetType(TrueT) -> thenProp
            val (elseProp, _) = (for {
              rv <- transfer(r)
              rf = rv.guard(TargetType(FalseT))
              hasF = lty.bool.contains(false)
            } yield lf && rf)(refinedSt)
            if (elseProp.nonTop)
              guard += TargetType(FalseT) -> elseProp
            TypeGuard(guard)
          }
        case EBinary(BOp.And, l, r) =>
          for {
            lv <- transfer(l)
            st <- get
            given AbsState = st
            lty = lv.ty
            rv <- transfer(r)
            rty = rv.ty
            hasF = lty.bool.contains(false)
            lguard = lv.guard
            lt = lguard(TargetType(TrueT))
            lf = lguard(TargetType(FalseT))
          } yield {
            var guard: Map[TargetType, TypeProp] = Map()
            val refinedSt = if (lt.isTop) st else refine(lt)(st)
            val (thenProp, _) = (for {
              rv <- transfer(r)
              rt = rv.guard(TargetType(TrueT))
            } yield lt && rt)(refinedSt)
            if (thenProp.nonTop)
              guard += TargetType(TrueT) -> thenProp
            val (elseProp, _) = (for {
              rv <- transfer(r)
              rf = rv.guard(TargetType(FalseT))
            } yield if (hasF) lf || rf else rf)(refinedSt)
            if (elseProp.nonTop)
              guard += TargetType(FalseT) -> elseProp
            TypeGuard(guard)
          }
        case _ => TypeGuard.Empty
      }
    }

    /** transfer function for references */
    def transfer(ref: Ref)(using np: NodePoint[Node]): Result[AbsValue] =
      transfer(ref, forArg = false)

    /** transfer function for references */
    def transfer(
      ref: Ref,
      forArg: Boolean,
    )(using np: NodePoint[Node]): Result[AbsValue] = ref match
      // a precise type of `the active function object` in built-in functions
      case Field(
            Field(Global("EXECUTION_STACK"), EMath(0)),
            EStr("Function"),
          ) if np.func.isBuiltin =>
        AbsValue(RecordT("Constructor"))
      // a precise type for intrinsic objects
      case Field(Field(base, EStr("Intrinsics")), EStr(name)) =>
        for {
          b <- transfer(base)
          given AbsState <- get
          v <-
            if (b.ty <= RealmT) {
              val ty = cfg.init.intrTypes.getOrElse(
                name,
                if (name.startsWith("%Symbol.")) SymbolT else ObjectT,
              )
              pure(AbsValue(ty))
            } else transfer(base)
        } yield v
      case x: Global =>
        for {
          v <- get(_.get(x))
        } yield v
      case x: Local =>
        for {
          v <- get(_.get(x))
        } yield {
          if (v.isSymbolic) v
          else AbsValue(SVar(x), v.guard)
        }
      case field @ Field(base, expr) =>
        for {
          b <- transfer(base)
          p <- transfer(expr)
          given AbsState <- get
          v <- get(_.get(b, p))
        } yield v

    /** transfer function for unary operators */
    def transfer(
      st: AbsState,
      unary: EUnary,
      operand: AbsValue,
    )(using np: NodePoint[Node]): AbsValue = {
      import UOp.*
      given AbsState = st
      if (config.checkUnaryOp)
        val operandTy = operand.ty
        unary.uop match
          case Abs | Floor =>
            checkUnary(unary, operandTy, MathT)
          case Neg =>
            checkUnary(unary, operandTy, ExtMathT || NumberT || BigIntT)
          case BNot =>
            checkUnary(unary, operandTy, MathT || NumberT || BigIntT)
          case Not =>
            checkUnary(unary, operandTy, BoolT)
      unary.uop match
        case Neg   => -operand
        case Not   => !operand
        case BNot  => ~operand
        case Abs   => operand.abs
        case Floor => operand.floor
    }

    private def checkUnary(
      unary: EUnary,
      operandTy: ValueTy,
      expectedTys: ValueTy,
    )(using np: NodePoint[Node]): Unit = if (!(operandTy <= expectedTys))
      val NodePoint(func, node, _) = np
      addError(UnaryOpTypeMismatch(UnaryOpPoint(func, node, unary), operandTy))

    /** transfer function for binary operators */
    def transfer(
      st: AbsState,
      binary: EBinary,
      left: AbsValue,
      right: AbsValue,
    )(using np: NodePoint[Node]): AbsValue = {
      import BOp.*
      given AbsState = st
      if (config.checkBinaryOp)
        val (lhsTy, rhsTy) = (left.ty, right.ty)
        binary.bop match
          case Add | Sub | Mul | Pow | Div | Mod | Lt | Equal =>
            checkBinary(binary, lhsTy, rhsTy, Set(ExtMathT, NumberT, BigIntT))
          case LShift | RShift | BAnd | BOr | BXOr =>
            checkBinary(binary, lhsTy, rhsTy, Set(MathT, BigIntT))
          case And | Or | Xor =>
            checkBinary(binary, lhsTy, rhsTy, Set(BoolT))
          case Eq =>
      binary.bop match {
        case BAnd   => left & right
        case BOr    => left | right
        case BXOr   => left ^ right
        case Eq     => left =^= right
        case Equal  => left ==^== right
        case Lt     => left < right
        case And    => left && right
        case Or     => left || right
        case Xor    => left ^^ right
        case Add    => left + right
        case Sub    => left.sub(right)
        case Div    => left / right
        case Mul    => left * right
        case Mod    => left % right
        case Pow    => left ** right
        case LShift => left << right
        case RShift => left >> right
      }
    }

    private def checkBinary(
      binary: EBinary,
      lhsTy: ValueTy,
      rhsTy: ValueTy,
      expectedTys: Set[ValueTy],
    )(using np: NodePoint[Node]): Unit =
      if (!expectedTys.exists(ty => lhsTy <= ty || rhsTy <= ty))
        val NodePoint(func, node, _) = np
        val binaryPoint = BinaryOpPoint(func, node, binary)
        addError(BinaryOpTypeMismatch(binaryPoint, lhsTy, rhsTy))

    /** transfer for variadic operators */
    def transfer(
      st: AbsState,
      vop: VOp,
      vs: List[AbsValue],
    )(using np: NodePoint[Node]): AbsValue =
      given AbsState = st
      vop match
        case VOp.Min =>
          val math = vs.map(_.ty.math).reduce((x, y) => x.min(y))
          val inf = vs.map(_.ty.infinity).reduce(_ || _)
          AbsValue(
            ValueTy(
              math = math,
              infinity = if (math.isBottom) inf else inf && InfinityTy.Neg,
            ),
          )

        case VOp.Max =>
          val math = vs.map(_.ty.math).reduce((x, y) => x.max(y))
          val inf = vs.map(_.ty.infinity).reduce(_ || _)
          AbsValue(
            ValueTy(
              math = math,
              infinity = if (math.isBottom) inf else inf && InfinityTy.Pos,
            ),
          )
        case VOp.Concat => StrTop

    /** transfer for mathematical operators */
    def transfer(
      st: AbsState,
      mop: MOp,
      vs: List[AbsValue],
    )(using np: NodePoint[Node]): AbsValue = ExtMathTop

    // =========================================================================
    // Implementation for TyChecker
    // =========================================================================

    // -------------------------------------------------------------------------
    // Instantiation
    // -------------------------------------------------------------------------
    /** instantiation of return value */
    def instantiate(
      value: AbsValue,
      callerNp: NodePoint[Call],
      effect: Effect = Effect.Empty,
    ): AbsValue =
      import TargetType.*
      given callerSt: AbsState = callInfo(callerNp)
      val call = callerNp.node
      val vs = analyzer.argsInfo.getOrElse(callerNp, Nil)
      val map = vs.zipWithIndex.map {
        case (v, i) => i -> v
      }.toMap
      val newV = instantiate(call, value, map, effect)
      val weakenedSt = if (useEffect) callerSt.weaken(effect) else callerSt
      if (inferTypeGuard && useSyntacticweaken)
        newV.bind(using weakenedSt).weakenMutable(using callerNp, weakenedSt)
      else if (inferTypeGuard) newV.bind(using weakenedSt)
      else newV

    /** instantiation of abstract values */
    def instantiate(
      call: Call,
      value: AbsValue,
      map: Map[Sym, AbsValue],
      effect: Effect,
    )(using st: AbsState): AbsValue =
      val AbsValue(symty, guard) = value
      val newGuard = TypeGuard((for {
        (tty, prop) <- guard.map
        newProp = instantiate(call, prop, map, effect)
        if newProp.nonTop
      } yield tty -> newProp).toMap)
      // Transport argument guards before substituting the symbolic shape.
      val transported = map.map { (sym, value) =>
        sym -> stableArgument(value, effect)
          .copy(guard = value.guard.transport(effect))
      }
      val ivalue @ AbsValue(isymty, iguard) = instantiate(symty, transported)
      AbsValue(isymty, newGuard && iguard)

    /** keep an argument description only if it still denotes the argument value
      * after the call; otherwise, fall back to its type weakened by the callee
      * effect
      */
    private def stableArgument(value: AbsValue, effect: Effect)(using
      st: AbsState,
    ): AbsValue =
      if (value.symty.isStable(effect)) value
      else value.copy(symty = STy(effect(value.ty)))

    /** instantiation of type proposition */
    def instantiate(
      call: Call,
      prop: TypeProp,
      map: Map[Sym, AbsValue],
      effect: Effect,
    )(using st: AbsState): TypeProp =
      val newEnv = (for {
        case (x: Sym, (ty, prov)) <- prop.map
        v <- map.get(x)
        y <- v.symty match
          case x: SymRef => Some(x)
          case _         => None
        (z, zty) <- toBase(y -> ty)
        if !(st.getTy(z) <= zty)
      } yield z -> (zty, prov.forReturn(call, zty))).toMap

      val newSexpr = for {
        e <- prop.sexpr
        newExpr <- instantiate(e, map)
      } yield newExpr

      val newProp = TypeProp(newEnv).copy(sexpr = newSexpr)
      // The inferred caller proposition describes the pre-call heap.
      if (effect.isBottom) newProp else newProp.weaken(effect)

    /** instantiation of symbolic expressions */
    def instantiate(
      sexpr: SymExpr,
      map: Map[Sym, AbsValue],
    )(using st: AbsState): Option[SymExpr] = sexpr match {
      case SEBool(b) => Some(sexpr)
      case SERef(ref) =>
        instantiate(ref, map).symty match
          case x: SymRef => Some(SERef(x))
          case _         => None
      case SEExists(ref) => None
      case SETypeCheck(base, ty) =>
        instantiate(base, map) match
          case Some(e) => Some(SETypeCheck(e, ty))
          case _       => None
      case SETypeOf(base) =>
        instantiate(base, map) match
          case Some(e) => Some(SETypeOf(e))
          case _       => None
      case SEEq(left, right) =>
        val l = instantiate(left, map)
        val r = instantiate(right, map)
        (l, r) match
          case (Some(l), Some(r)) => Some(SEEq(l, r))
          case _                  => None
    }

    /** instantiation of symbolic type */
    def instantiate(
      symty: SymTy,
      map: Map[Sym, AbsValue],
    )(using st: AbsState): AbsValue = symty match
      case STy(ty)      => AbsValue(ty)
      case SVar(x)      => AbsValue.Bot
      case SSym(s)      => map.getOrElse(s, AbsValue.Bot)
      case SField(b, f) => st.get(instantiate(b, map), instantiate(f, map))
      case SNormal(symty) =>
        val ty = instantiate(symty, map).symty match
          case STy(ty) => STy(NormalT(ty))
          case s       => SNormal(s)
        AbsValue(ty)

    // -------------------------------------------------------------------------
    // Syntactic Type Refinement
    // -------------------------------------------------------------------------
    /** refine condition */
    def syntacticRefine(
      cond: Expr,
      positive: Boolean,
    )(using np: NodePoint[?]): Updater = cond match {
      // refine inequality
      case EBinary(BOp.Lt, l, r) =>
        def toLocal(e: Expr): Option[Local] = e match
          case ERef(x: Local) => Some(x)
          case _              => None
        for {
          lv <- transfer(l)
          rv <- transfer(r)
          given AbsState <- get
          lmath = lv.ty.math
          rmath = rv.ty.math
          _ <- modify { st =>
            val lst = toLocal(l).fold(st) { x =>
              var math = lmath
              var infinity = lv.ty.infinity --
                (if (positive) InfinityTy.Pos else InfinityTy.Neg)
              val refined = (r, rmath) match
                case (EMath(0), _) =>
                  math = if (positive) MathTy.NegInt else MathTy.NonNegInt
                case l =>
              st.strongUpdate(
                x,
                AbsValue(
                  ValueTy(
                    math = math,
                    infinity = infinity,
                    number = lv.ty.number,
                    bigInt = lv.ty.bigInt,
                  ),
                ),
              )
            }
            toLocal(r).fold(lst) { x =>
              var math = rmath
              var infinity = rv.ty.infinity --
                (if (positive) InfinityTy.Neg else InfinityTy.Pos)
              val refined = (l, lmath) match
                case (EMath(0), _) =>
                  math = if (positive) MathTy.PosInt else MathTy.NonPosInt
                case _ => rmath
              lst.strongUpdate(
                x,
                AbsValue(
                  ValueTy(
                    math = math,
                    infinity = infinity,
                    number = rv.ty.number,
                    bigInt = rv.ty.bigInt,
                  ),
                ),
              )
            }
          }
        } yield ()
      // refine local variables
      case EBinary(BOp.Eq, ERef(x: Local), expr) =>
        refineLocal(x, expr, positive)
      // refine field equality
      case EBinary(BOp.Eq, ERef(Field(x: Local, EStr(field))), expr) =>
        refineField(x, field, expr, positive)
      // refine field existence
      case EExists(Field(x: Local, EStr(field))) =>
        refineExistField(x, field, positive)
      // refine types
      case EBinary(BOp.Eq, ETypeOf(ERef(x: Local)), expr) =>
        refineType(x, expr, positive)
      // refine type checks
      case ETypeCheck(ERef(ref), ty) =>
        refineTypeCheck(ref, ty.ty.toValue, positive)
      // refine logical negation
      case EUnary(UOp.Not, e) =>
        syntacticRefine(e, !positive)
      // refine logical disjunction
      case EBinary(BOp.Or, l, r) =>
        st =>
          if (positive)
            syntacticRefine(l, true)(st) ⊔ syntacticRefine(r, true)(st)
          else syntacticRefine(r, false)(syntacticRefine(l, false)(st))
      // refine logical conjunction
      case EBinary(BOp.And, l, r) =>
        st =>
          if (positive) syntacticRefine(r, true)(syntacticRefine(l, true)(st))
          else syntacticRefine(l, false)(st) ⊔ syntacticRefine(r, false)(st)
      // no pruning
      case _ => st => st
    }

    /** refine types */
    def notice(
      value: AbsValue,
      refinedValue: AbsValue,
    )(using np: NodePoint[?]): Updater =
      import TargetType.*
      given AbsState = getResult(np)
      val refined = refinedValue.ty

      join(
        for {
          (tty, prop) <- value.guard.map
          if refined <= tty.ty
        } yield
          if (detail)
            // Prefer branch/assert target when available for clearer provenance.
            refineWithLog(
              currentTarget.getOrElse(RefinementTarget.NodeTarget(np.node)),
              prop,
              refined,
            )
          else refine(prop),
      )

    def refineWithLog(
      target: RefinementTarget,
      prop: TypeProp,
      refinedTo: ValueTy,
    )(using np: NodePoint[?]): Updater =
      // Ensure nested notice() calls see this target.
      val saved = currentTarget
      currentTarget = Some(target)
      for {
        st <- get
        _ <- refine(prop)
        refinedSt <- get
      } yield {
        logProvenance(target, prop, st, refinedSt, refinedTo)
        currentTarget = saved
      }

    /** refine types using type constraints */
    def refine(
      prop: TypeProp,
    )(using np: NodePoint[?]): Updater =
      val (map, expr) = (prop.map, prop.sexpr)

      /** Alias handling */
      val alias: Map[Base, Base] = expr.fold(Map()) {
        case SEEq(SETypeOf(SERef(x: SymBase)), SETypeOf(SERef(y: SymBase))) =>
          Map(x.toBase -> y.toBase, y.toBase -> x.toBase)
        case _ => Map()
      }
      def typeOfType(givenTy: ValueTy): ValueTy = {
        var ty = BotT
        givenTy.typeOfNames.map {
          case "Number"    => ty ||= NumberT
          case "BigInt"    => ty ||= BigIntT
          case "String"    => ty ||= StrT
          case "Boolean"   => ty ||= BoolT
          case "Undefined" => ty ||= UndefT
          case "Null"      => ty ||= NullT
          case "Object"    => ty ||= ObjectT
          case "Symbol"    => ty ||= SymbolT
          case _           =>
        }
        ty
      }

      for {
        _ <- join(map.map {
          case (x, (ty, prov)) =>
            for {
              _ <- modify(refine(x, ty))
              _ <- alias.get(x) match
                case Some(y) => modify(refine(y, typeOfType(ty)))
                case None    => pure(())
            } yield ()
        })
        _ <- modify(st => st.copy(prop = prop.bind(using st)))
      } yield ()

    /** refine references using types */
    def refine(
      ref: Base,
      ty: ValueTy,
    )(using np: NodePoint[?]): Updater = ref match
      case sym: Sym =>
        st =>
          val refinedTy = st.symEnv.get(sym).fold(ty)(_ && ty)
          st.copy(symEnv = st.symEnv + (sym -> refinedTy))
      case x: Local =>
        for {
          v <- get(_.get(x))
          given AbsState <- get
          refinedV = v.refine(ty)
          _ <- modify(_.strongUpdate(x, refinedV))
          // Query with accumulated facts so earlier checks also enable guards.
          refinedTy <- get(st => st.get(x).ty(using st))
          prop = v.guard(refinedTy)
          _ <- currentTarget match
            case Some(target) if detail =>
              refineWithLog(target, prop, refinedTy)
            case _ => refine(prop)
        } yield ()

    def toBase(
      pair: (SymRef, ValueTy),
      np: NodePoint[?],
      truth: Option[Boolean] = None,
    )(using
      st: AbsState,
    ): Option[(Base, (ValueTy, Provenance))] =
      toBase(pair).map { (base, ty) =>
        base -> (ty, Provenance(base, ty, truth)(using np.node))
      }

    def toBase(
      pair: (SymRef, ValueTy),
    )(using st: AbsState): Option[(Base, ValueTy)] = {
      val (ref, givenTy) = pair
      ref match
        case v @ SVar(x) =>
          val ty = v.upper
          if (ty <= givenTy) None else Some(x -> givenTy)
        case v @ SSym(s) =>
          val ty = st.get(s)
          if (ty <= givenTy) None else Some(s -> givenTy)
        case SField(base, STy(x)) if x <= StrT && x.isSingle =>
          val bty = base.upper
          val field = x.str.getSingle match
            case One(elem) => elem
            case _         => return None
          val refinedTy = ValueTy(
            ast = bty.ast,
            record = bty.record.update(field, givenTy, refine = true),
          )
          toBase(base -> refinedTy)
        case _ => None
    }

    /** refine types of local variables with equality */
    def refineLocal(
      x: Local,
      expr: Expr,
      positive: Boolean,
    )(using np: NodePoint[?]): Updater = for {
      rv <- transfer(expr)
      lv <- transfer(x)
      given AbsState <- get
      refinedV =
        if (positive) lv ⊓ rv
        else if (rv.isSingle) lv -- rv
        else lv
      _ <- modify(_.strongUpdate(x, refinedV))
      _ <- notice(lv, refinedV)
    } yield ()

    /** TODO refine types with field equality */
    def refineField(
      x: Local,
      field: String,
      expr: Expr,
      positive: Boolean,
    )(using np: NodePoint[?]): Updater = for {
      rv <- transfer(expr)
      given AbsState <- get
      _ <- refineField(x, field, Binding(rv.ty), positive)
    } yield ()

    def refineField(
      x: Local,
      field: String,
      rbinding: Binding,
      positive: Boolean,
    )(using np: NodePoint[?]): Updater = for {
      lv <- transfer(x)
      given AbsState <- get
      lty = lv.ty
      binding = if (positive) rbinding else lty.record(field) -- rbinding
      refinedTy = ValueTy(
        ast = lty.ast,
        record = lty.record.update(field, binding, refine = true),
      )
      refinedV = AbsValue(refinedTy)
      _ <- modify(_.strongUpdate(x, refinedV))
      _ <- notice(lv, refinedV)
    } yield ()

    /** refine types with field existence */
    def refineExistField(
      x: Local,
      field: String,
      positive: Boolean,
    )(using np: NodePoint[?]): Updater =
      refineField(x, field, Binding.Exist, positive)

    /** refine types with `typeof` constraints */
    def refineType(
      x: Local,
      expr: Expr,
      positive: Boolean,
    )(using np: NodePoint[?]): Updater = for {
      lv <- transfer(x)
      rv <- transfer(expr)
      given AbsState <- get
      lty = lv.ty
      rty = rv.ty
      refinedV = rty.str.getSingle match
        case One(tname) =>
          val value = AbsValue(ValueTy.fromTypeOf(tname))
          if (positive) lv ⊓ value else lv -- value
        case _ => lv
      _ <- modify(_.strongUpdate(x, refinedV))
    } yield ()

    /** refine types with type checks */
    def refineTypeCheck(
      ref: Ref,
      ty: ValueTy,
      positive: Boolean,
    )(using np: NodePoint[?]): Updater = for {
      v <- transfer(ref)
      given AbsState <- get
      refinedV =
        if (positive)
          if (v.ty <= ty.toValue) v
          else v ⊓ AbsValue(ty)
        else v -- AbsValue(ty)
      _ <- modify(ref match
        case x: Local => _.update(x, refinedV)
        case Field(x: Local, EStr(field)) =>
          refineField(x, field, Binding(ty), positive)
        case _ => identity,
      )
      _ <- notice(v, refinedV)
    } yield ()

    /** whether the callers of a function use its declared return type without
      * waiting for its analysis, which they can do only when they need no
      * effect of the function
      */
    private def skipReturn(func: Func): Boolean =
      canUseReturnTy(func) && !useEffect

    /** the return value of a callee with a declared return type, used after
      * applying the callee effect to the caller state (the same value as the
      * one used at the call site when effects are disabled)
      */
    private def typedReturnValue(
      callee: Func,
      callerNp: NodePoint[Call],
      effect: Effect,
    )(using st: AbsState): AbsValue =
      val retTy = callee.retTy.ty.toValue
      val vs = analyzer.argsInfo.getOrElse(callerNp, Nil)
      val v = manualRefiners.get(callee.name) match
        case Some(refiner) =>
          instantiate(refiner(callee, vs, retTy, st), callerNp, effect)
        case None => AbsValue(retTy).bind
      if (useSyntacticweaken) v.weakenMutable(using callerNp) else v

    /** check if the return type can be used */
    private lazy val canUseReturnTy: Func => Boolean = cached { func =>
      manualRefiners.contains(func.name) || (
        !func.retTy.isImprec &&
        TargetType.from(func.retTy.ty.toValue).isEmpty
      )
    }

    /** default type guards */
    type Refinements = Map[TargetType, Map[Local, ValueTy]]
    type Refinement = (Func, List[AbsValue], ValueTy, AbsState) => AbsValue
    val manualRefiners: Map[String, Refinement] = {
      import TargetType.*, SymExpr.*, SymTy.*
      Map(
        "__APPEND_LIST__" -> { (func, vs, retTy, st) =>
          given AbsState = st
          AbsValue(vs(0).ty || vs(1).ty)
        },
        "__FLAT_LIST__" -> { (func, vs, retTy, st) =>
          given AbsState = st
          AbsValue(vs(0).ty.list.elem)
        },
        "__SORT__" -> { (func, vs, retTy, st) =>
          given AbsState = st
          AbsValue(vs(0).ty)
        },
        "__GET_ITEMS__" -> { (func, vs, retTy, st) =>
          given AbsState = st
          val ast = vs(1).ty.toValue.grammarSymbol match
            case Fin(set) => AstT(set.map(_.name))
            case Inf      => AstT
          AbsValue(ListT(ast))
        },
        "__CLAMP__" -> { (func, vs, retTy, st) =>
          given AbsState = st
          val refined =
            if (vs(0).ty.toValue <= (IntT || InfinityT))
              if (vs(1).ty.toValue <= MathT(0)) NonNegIntT
              else IntT
            else retTy
          AbsValue(refined)
        },
        "Completion" -> { (func, vs, retTy, st) =>
          given AbsState = st
          AbsValue(SSym(0))
        },
        "NormalCompletion" -> { (func, vs, retTy, st) =>
          given AbsState = st
          AbsValue(SNormal(SSym(0)))
        },
        "UpdateEmpty" -> { (func, vs, retTy, st) =>
          given AbsState = st
          val record = vs(0).ty.record
          val valueField = record("Value").value
          val updated = record.update(
            "Value",
            vs(1).ty || (valueField -- EnumT("empty")),
            refine = false,
          )
          AbsValue(ValueTy(record = updated))
        },
        "IteratorClose" -> { (func, vs, retTy, st) =>
          given AbsState = st
          // Throw | #1
          AbsValue(vs(1).ty || ThrowT)
        },
        "AsyncIteratorClose" -> { (func, vs, retTy, st) =>
          given AbsState = st
          // Throw | #1
          AbsValue(vs(1).ty || ThrowT)
        },
        "Await" -> { (func, vs, retTy, st) =>
          given AbsState = st
          AbsValue(NormalT(ESValueT) || ThrowT)
        },
        "RequireInternalSlot" -> { (func, vs, retTy, st) =>
          given AbsState = st
          val refined = vs(1).ty.str.getSingle match
            case One(f) =>
              ValueTy(
                record = ObjectT.record.update(f, Binding.Exist, refine = true),
              )
            case _ => ObjectT
          val prov = Provenance(0, refined)(using func.entry)
          val guard =
            if (useBooleanGuard) TypeGuard()
            else
              TypeGuard(
                TargetType(NormalT) -> TypeProp(0 -> (refined, prov)),
              )
          AbsValue(STy(retTy), guard)
        },
        "NewPromiseCapability" -> { (func, vs, retTy, st) =>
          given AbsState = st
          val prov = Provenance(0, ConstructorT)(using func.entry)
          val guard =
            if (useBooleanGuard) TypeGuard()
            else
              TypeGuard(
                TargetType(NormalT) -> TypeProp(0 -> (ConstructorT, prov)),
              )
          AbsValue(STy(retTy), guard)
        },
        "CreateListFromArrayLike" -> { (func, vs, retTy, st) =>
          given AbsState = st
          AbsValue(
            (for {
              v <- vs.lift(1)
              str = v.ty.list.elem.str
              ss <- str match
                case Inf     => None
                case Fin(ss) => Some(ss)
              ty = ss.map(ValueTy.fromTypeOf).foldLeft(BotT)(_ || _)
              refined = retTy.toValue && NormalT(ListT(ty))
            } yield refined).getOrElse(retTy),
          )
        },
        "SameType" -> { (func, vs, retTy, st) =>
          given AbsState = st
          val expr = SEEq(SETypeOf(SERef(SSym(0))), SETypeOf(SERef(SSym(1))))
          AbsValue(
            STy(BoolT),
            TypeGuard(TargetType(TrueT) -> TypeProp(expr)),
          )
        },
        "TypedArrayElementType" -> { (func, vs, retTy, st) =>
          AbsValue(
            EnumT(
              "int8",
              "uint8",
              "uint8clamped",
              "int16",
              "uint16",
              "int32",
              "uint32",
              "bigint64",
              "biguint64",
              "float32",
              "float64",
            ),
          )
        },
        "TypedArrayElementSize" -> { (func, vs, retTy, st) =>
          AbsValue(PosIntT)
        },
      )
    }
  }
}
