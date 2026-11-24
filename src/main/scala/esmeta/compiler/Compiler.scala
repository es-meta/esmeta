package esmeta.compiler

import esmeta.MANUALS_DIR
import esmeta.es.builtin.*
import esmeta.ir.{
  Type => IRType,
  UnknownType => IRUnknownType,
  Param => IRParam,
  *,
}
import esmeta.ir.util.{Walker => IRWalker}
import esmeta.lang.*
import esmeta.lang.util.{UnitWalker => LangUnitWalker}
import esmeta.spec.*
import esmeta.ty.*
import esmeta.util.ManualInfo
import esmeta.util.BaseUtils.*
import esmeta.util.SystemUtils.*
import java.math.MathContext.UNLIMITED
import scala.collection.mutable.ListBuffer

/** compiler from metalangauge to IR */
object Compiler:
  def apply(
    spec: Spec,
    log: Boolean = false,
    opt: Boolean = false,
  ): Program = new Compiler(spec, log, opt).result

/** extensible helper of compiler from metalangauge to IR */
class Compiler(
  spec: Spec,
  log: Boolean = false,
  opt: Boolean = false,
) {

  /** compiled specification */
  lazy val result: Program =
    for (algo <- spec.algorithms) compile(algo)
    Program(funcs.toList, spec)

  /** load manually created IR functions */
  val manualFuncs: List[Func] = ManualInfo.funcFiles.map(Func.fromFile)

  /** load manually created IR functions for functions without algorithms */
  val fallbackFuncs: List[Func] =
    ManualInfo.fallbackFuncFiles.map(Func.fromFile)

  /** load manually created IR functions */
  val manualFuncMap = manualFuncs.map(func => func.name -> func).toMap

  /** load manually created IR functions for functions without algorithms */
  val fallbackFuncMap = fallbackFuncs.map(func => func.name -> func).toMap

  /** compiled algorithms */
  val funcs: ListBuffer[Func] =
    ListBuffer.from((manualFuncs ++ fallbackFuncs).sortBy(_.name))

  /** load manual compile rules */
  val manualRules: ManualInfo.CompileRule = ManualInfo.compileRule

  /** load manual compile rules */
  val tyModel: TyModel = ManualInfo.tyModel

  /** load manual compile rules for expressions */
  val exprRules: Map[String, Expr] = for {
    (yet, str) <- manualRules.getOrElse("expr", Map())
  } yield yet -> Expr.from(str)

  /** load manual compile rules for instructions */
  val instRules: Map[String, Inst] = for {
    (yet, str) <- manualRules.getOrElse("inst", Map())
  } yield yet -> Inst.from(str)

  /** get unused manual compile rules */
  var unusedRules: Set[String] = exprRules.keySet ++ instRules.keySet

  /** grammar */
  def grammar: Grammar = spec.grammar

  /** list of function names which need to replace head to built-in when
    * creating closure (ex: Await)
    */
  val fixClosurePrefixAOs: List[scala.util.matching.Regex] =
    List(
      "Await".r,
      "MakeArg.*".r, // MakeArgGetter, MakeArgSetter
      "ClassTail\\[\\d,\\d\\]\\.ClassDefinitionEvaluation".r,
      "ExecuteAsyncModule".r,
      "FinishDynamicImport".r,
      "INTRINSICS\\.Object\\.fromEntries".r,
      "AsyncFromSyncIteratorContinuation".r,
      "CreateResolvingFunctions".r,
      "NewPromiseCapability".r,
      "PerformPromise.*".r, // All|Any|Race|Then|AllSettled
      "INTRINSICS.Promise.prototype.finally".r,
      "AsyncGeneratorAwaitReturn".r,
      "INTRINSICS.Proxy.revocable".r,
    )

  /* set of shorthands
   *
   * NOTE: https://github.com/tc39/ecma262/issues/2384
   */
  val shorthands = Set(
    "IfAbruptCloseIterator",
    "IfAbruptRejectPromise",
    "IfAbruptCloseAsyncIterator",
  )

  private def isObject(tname: String): Boolean =
    tname `endsWith` "Object"
  private def isEnvRec(tname: String): Boolean =
    tname `endsWith` "EnvironmentRecord"
  private def getMapTy(tname: String): Option[(Ty, Ty)] =
    if (isObject(tname))
      Some((StrT || SymbolT) -> RecordT("PropertyDescriptor"))
    else if (isEnvRec(tname)) Some(StrT -> RecordT("Binding"))
    else None

  /* set of function names not to compile */
  val excluded = manualFuncMap.keySet ++ shorthands

  /* get function kind */
  def getKind(head: Head): FuncKind = {
    import FuncKind.*
    head match {
      case head: AbstractOperationHead       => AbsOp
      case head: NumericMethodHead           => NumMeth
      case head: SyntaxDirectedOperationHead => SynDirOp
      case head: ConcreteMethodHead          => ConcMeth
      case head: InternalMethodHead          => InternalMeth
      case head: BuiltinHead                 => Builtin
    }
  }

  /** get prefix instructions for builtin functions */
  def getBuiltinPrefix(fb: FuncBuilder, ps: List[Param]): List[Inst] =
    import ParamKind.*
    // add bindings for original arguments
    val argsLen = ESizeOf(toERef(NAME_ARGS_LIST))
    var remaining = ps.count(_.kind == Normal)
    fb.builtinBindings = ps.map(_.name).toSet
    ILet(NAME_ARGS, ERecord("", Nil)) :: ps.flatMap {
      case Param(name, _, Variadic) if remaining == 0 =>
        List(ILet(Name(name), ENAME_ARGS_LIST))
      case Param(name, _, Variadic) =>
        val (x, xExpr) = fb.newTIdWithExpr
        List(
          ILet(Name(name), EList(Nil)),
          IWhile(
            lessThan(EMath(BigDecimal(remaining, UNLIMITED)), argsLen),
            ISeq(
              List(
                IPop(x, ENAME_ARGS_LIST, true),
                IPush(xExpr, toERef(Name(name)), false),
              ),
            ),
          ),
        )
      case Param(name, _, kind) =>
        if (kind == Normal) remaining -= 1
        List(
          IIf(
            lessThan(zero, argsLen),
            ISeq(
              List(
                IPop(Name(name), ENAME_ARGS_LIST, true),
                IExpand(NAME_ARGS, EStr(name)),
              ),
            ),
            ILet(Name(name), EUndef()),
          ),
        )
    }

  /** compile with a new scope and convert it into an instruction */
  def compileWithScope(fb: FuncBuilder, step: Step): Inst =
    fb.newScope(compile(fb, step))

  /** get body instruction */
  def addFunc(
    fb: FuncBuilder,
    body: Step,
    prefix: List[Inst] = Nil,
  ): Unit =
    val name = fb.name
    manualFuncMap.get(name).map(_.algo = Some(fb.algo))
    fallbackFuncMap.get(name).map(func => funcs.filterInPlace(_ ne func))
    if (!excluded.contains(name))
      val inst = compileWithScope(fb, body)
      funcs += fb.getFunc(prefix match
        case Nil => inst
        case _   => ISeq(prefix ++ inst.toList),
      )

  val noReturnComp: Set[String] = Set(
    "Completion",
    "NormalCompletion",
  )

  /** compile an algorithm to an IR function */
  def compile(algo: Algorithm): Unit =
    import FuncKind.*
    val kind = getKind(algo.head)
    val name = normalize(algo.head.fname)
    val params = algo.head.funcParams.map(compile)
    val retTy = compile(algo.retTy)
    val needRetComp = kind match
      case SynDirOp if name.endsWith(".Evaluation") => true
      case Builtin                                  => true
      case _ if noReturnComp contains name          => false
      case _                                        => retTy.isCompletion
    val fb =
      FuncBuilder(spec, kind, name, params, retTy, algo, needRetComp)
    val prefix = algo.head match
      case head: BuiltinHead => getBuiltinPrefix(fb, head.params)
      case _                 => Nil
    addFunc(fb, algo.body, prefix)

  /** compile algorithm steps */
  def compile(
    fb: FuncBuilder,
    step: Step,
  ): Unit = fb.withLang(step)(step match {
    case LetStep(x, expr) =>
      fb.addInst(ILet(compile(x), compile(fb, expr)))
    case SetStep(ref, expr) =>
      fb.addInst(IAssign(compile(fb, ref), compile(fb, expr)))
    case SetAsStep(ref, verb, id) =>
      val expr = EClo(normalize(spec.getAlgoById(id).head.fname), Nil)
      fb.addInst(IAssign(compile(fb, ref), expr))
    case SetEvaluationStateStep(context, func, args) =>
      val ctxt = compile(fb, context)
      val contName = fb.nextContName
      val contFB = FuncBuilder(
        spec,
        FuncKind.Cont,
        contName,
        Nil,
        fb.retTy,
        fb.algo,
        fb.needRetComp,
      )
      val inst = contFB.newScope {
        val x = compile(contFB, InvokeAbstractClosureExpression(func, args))
        contFB.addReturnToResume(ctxt, x)
      }
      funcs += contFB.getFunc(inst)
      fb.addInst(IAssign(toStrRef(ctxt, RESUME_CONT), ECont(contName)))
    case PerformStep(expr) =>
      val e = compile(fb, expr)
      if (!e.isPure) fb.addInst(IExpr(e))
    case InvokeShorthandStep(name, args) =>
      val as = args.map(compile(fb, _))
      val e = compileShorthand(fb, name, as)
      if (!e.isPure) fb.addInst(IExpr(e))
    case AppendStep(expr, ref) =>
      fb.addInst(IPush(compile(fb, expr), ERef(compile(fb, ref)), false))
    case PrependStep(expr, ref) =>
      fb.addInst(IPush(compile(fb, expr), ERef(compile(fb, ref)), true))
    case InsertStep(expr, ref) =>
      fb.addInst(IPush(compile(fb, expr), ERef(compile(fb, ref)), true))
    case AddStep(expr, ref) =>
      // TODO: current IR does not support a set data structure.
      // AddStep represents an element addition to a set.
      // We need to refactor this later.
      fb.addInst(IPush(compile(fb, expr), ERef(compile(fb, ref)), false))
    case ReplaceStep(oldElem, newElem, ref, _) =>
      val (list, listExpr) = fb.newTIdWithExpr
      val (oldE, oldEExpr) = fb.newTIdWithExpr
      val (newE, newEExpr) = fb.newTIdWithExpr
      val (i, iExpr) = fb.newTIdWithExpr

      fb.addInst(
        IAssign(list, ERef(compile(fb, ref))),
        IAssign(oldE, compile(fb, oldElem)),
        IAssign(newE, compile(fb, newElem)),
        IAssign(i, zero),
        IWhile(
          lessThan(iExpr, ESizeOf(listExpr)),
          fb.newScope {
            fb.addInst(
              IIf(
                is(toERef(list, iExpr), oldEExpr),
                IAssign(Field(list, iExpr), newEExpr),
                emptyInst,
              ),
              IAssign(i, inc(iExpr)),
            )
          },
        ),
      )
    case RemoveStep(target, prep, list) =>
      import RemoveStep.Target.*
      lazy val x = fb.newTId
      lazy val l = compile(fb, list)
      def aux(count: Option[Expression], front: Boolean): Unit = count match {
        case None => fb.addInst(IPop(x, l, front))
        case Some(expr) =>
          val (i, iExpr) = fb.newTIdWithExpr
          val (len, lenExpr) = fb.newTIdWithExpr
          fb.addInst(
            IAssign(i, zero),
            IAssign(len, compile(fb, expr)),
            IWhile(
              lessThan(iExpr, lenExpr),
              fb.newScope {
                fb.addInst(
                  IPop(x, l, front),
                  IAssign(i, inc(iExpr)),
                )
              },
            ),
          )
      }
      target match
        case First(count) => aux(count, front = true)
        case Last(count)  => aux(count, front = false)
        case Element(elem) =>
          fb.addInst(ICall(x, AUX_REMOVE_ELEM, List(compile(fb, elem), l)))
    case PushContextStep(ref) =>
      fb.addInst(IPush(ERef(compile(fb, ref)), EGLOBAL_EXECUTION_STACK, true))
    case SuspendStep(context, false) =>
      fb.addInst(INop())
    case SuspendStep(context, true) =>
      val x = fb.newTId
      fb.addInst(IPop(x, EGLOBAL_EXECUTION_STACK, true))
    case RemoveContextStep(_, _) =>
      fb.addInst(IPop(fb.newTId, EGLOBAL_EXECUTION_STACK, true))
    case AssertStep(cond) =>
      if needsShortCircuit(cond) then
        val (x, xExpr) = fb.newTIdWithExpr
        fb.addInst(
          compileShortCircuit(fb, x, cond),
          IAssert(xExpr),
        )
      else fb.addInst(IAssert(compile(fb, cond)))
    case IfStep(cond, thenStep, elseStep, _) =>
      if needsShortCircuit(cond) then
        val (x, xExpr) = fb.newTIdWithExpr
        fb.addInst(
          compileShortCircuit(fb, x, cond),
          IIf(
            xExpr,
            compileWithScope(fb, thenStep),
            elseStep.fold(emptyInst)(compileWithScope(fb, _)),
          ),
        )
      else
        fb.addInst(
          IIf(
            compile(fb, cond),
            compileWithScope(fb, thenStep),
            elseStep.fold(emptyInst)(compileWithScope(fb, _)),
          ),
        )
    case RepeatStep(cond, body) =>
      import RepeatStep.LoopCondition.*
      val expr = cond match
        case NoCondition => EBool(true)
        case While(cond) => compile(fb, cond)
        case Until(cond) => not(compile(fb, cond))
      fb.addInst(IWhile(expr, compileWithScope(fb, body)))
    case ForEachStep(ty, variable, expr, forward, body) =>
      val (i, iExpr) = fb.newTIdWithExpr
      val (list, listExpr) = fb.newTIdWithExpr
      fb.addInst(
        IAssign(list, compile(fb, expr)),
        IAssign(i, if (forward) zero else dec(ESizeOf(listExpr))),
        IWhile(
          if (forward) lessThan(iExpr, ESizeOf(listExpr))
          else not(lessThan(iExpr, zero)),
          fb.newScope {
            val x = compile(variable)
            fb.addInst(ILet(x, toERef(list, iExpr)))
            ty.fold(compile(fb, body)) { ty =>
              fb.addInst(
                IIf(
                  ETypeCheck(ERef(x), compile(ty)),
                  compileWithScope(fb, body),
                  emptyInst,
                ),
              )
            }
            fb.addInst(IAssign(i, if (forward) inc(iExpr) else dec(iExpr)))
          },
        ),
      )
    case ForEachIntegerStep(x, low, lowInc, high, highInc, ascending, body) =>
      val (start, startInc, end, endInc) =
        if (ascending) (low, lowInc, high, highInc)
        else (high, highInc, low, lowInc)
      val (i, iExpr) = compileWithExpr(x)
      val (y, yExpr) = fb.newTIdWithExpr
      val s = compile(fb, start)
      val e = compile(fb, end)
      fb.addInst(
        ILet(i, if (startInc) s else if (ascending) dec(s) else inc(s)),
        IAssign(y, e),
        IWhile(
          if (ascending)
            if (endInc) not(lessThan(yExpr, iExpr))
            else lessThan(iExpr, yExpr)
          else if (endInc) not(lessThan(iExpr, yExpr))
          else lessThan(yExpr, iExpr),
          fb.newScope {
            compile(fb, body)
            fb.addInst(IAssign(i, if (ascending) inc(iExpr) else dec(iExpr)))
          },
        ),
      )
    case ForEachOwnPropertyKeyStep(x, obj, cond, ascending, order, body) =>
      val (i, iExpr) = fb.newTIdWithExpr
      val (list, listExpr) = fb.newTIdWithExpr
      val (key, keyExpr) = compileWithExpr(x)
      val intSorted = order == ForEachOwnPropertyKeyStepOrder.NumericIndexOrder
      fb.addInst(
        IAssign(list, EKeys(toStrERef(compile(fb, obj), INNER_MAP), intSorted)),
        if (ascending) IAssign(i, zero)
        else IAssign(i, ESizeOf(listExpr)),
        IWhile(
          if (ascending) lessThan(iExpr, ESizeOf(listExpr))
          else lessThan(zero, iExpr),
          fb.newScope {
            if (!ascending) fb.addInst(IAssign(i, sub(iExpr, one)))
            fb.addInst(ILet(key, toERef(list, iExpr)))
            fb.addInst(
              IIf(
                compile(fb, cond),
                compileWithScope(fb, body),
                emptyInst,
              ),
            )
            if (ascending) fb.addInst(IAssign(i, inc(iExpr)))
          },
        ),
      )
    case ForEachParseNodeStep(x, expr, body) =>
      val (i, iExpr) = fb.newTIdWithExpr
      val (ast, astExpr) = fb.newTIdWithExpr
      val (size, sizeExpr) = fb.newTIdWithExpr
      fb.addInst(
        IAssign(ast, compile(fb, expr)),
        IAssign(i, zero),
        IAssign(size, ESizeOf(astExpr)),
      )
      fb.addInst(
        IWhile(
          lessThan(iExpr, sizeExpr),
          fb.newScope {
            fb.addInst(
              IIf(
                exists(toRef(ast, iExpr)),
                fb.newScope {
                  fb.addInst(ILet(compile(x), toERef(ast, iExpr)))
                  compile(fb, body)
                },
                emptyInst,
              ),
            )
            fb.addInst(IAssign(i, inc(iExpr)))
          },
        ),
      )
    case ReturnStep(ReturnIfAbruptExpression(expr, check)) if fb.needRetComp =>
      val e = compile(fb, expr)
      if (check && !opt) returnIfAbrupt(fb, e, check, false, true)
      else fb.addInst(IReturn(returnIfAbrupt(fb, e, check, true)))
      ()
    case ReturnStep(expr) if fb.needRetComp =>
      val e = compile(fb, expr)
      val x = if (isPure(e)) e else fb.newTIdWithExpr(e)._2
      val (y, yExpr) = fb.newTIdWithExpr
      if (!x.isLiteral)
        fb.addInst(IIf(isCompletion(x), IReturn(x), emptyInst))
      fb.addInst(
        ICall(y, EClo("NormalCompletion", Nil), List(x)),
        IReturn(yExpr),
      )
    case ReturnStep(expr) =>
      fb.addInst(IReturn(compile(fb, expr)))
    case ThrowStep(name) =>
      val (x, xExpr) = fb.newTIdWithExpr
      val (y, yExpr) = fb.newTIdWithExpr
      val proto = EStr(Intrinsic(name, List("prototype")).toString(true, false))
      fb.addInst(
        ICall(x, AUX_NEW_ERROR_OBJ, List(proto)),
        ICall(y, EClo("ThrowCompletion", Nil), List(xExpr)),
        IReturn(yExpr),
      )
    case ResumeStep(_, arg, context, param, steps) =>
      val ctxt = compile(fb, context)
      val contName = fb.nextContName
      addFunc(
        fb = FuncBuilder(
          spec,
          FuncKind.Cont,
          contName,
          List(toParam(param)),
          fb.retTy,
          fb.algo,
          fb.needRetComp,
        ),
        body = BlockStep(StepBlock(steps)),
      )
      fb.addInst(IAssign(toStrRef(ctxt, RESUME_CONT), ECont(contName)))
      fb.addReturnToResume(compile(fb, context), compile(fb, arg))
    case ResumeEvaluationStep(context, argOpt, paramOpt, steps) =>
      val ctxt = compile(fb, context)
      val returnCont = toStrRef(ctxt, RETURN_CONT)
      val (eResumeCont, eReturnCont) =
        (toStrERef(ctxt, RESUME_CONT), ERef(returnCont))
      val contName = fb.nextContName
      val ps = toParams(paramOpt.map(_._1))
      val bodyStep = BlockStep(StepBlock(steps))
      addFunc(
        fb = FuncBuilder(
          spec,
          FuncKind.Cont,
          contName,
          ps,
          fb.retTy,
          fb.algo,
          fb.needRetComp,
        ),
        body = bodyStep,
      )
      fb.addInst(
        IIf(
          not(exists(returnCont)),
          IAssign(returnCont, emptyList),
          emptyInst,
        ),
        IPush(ECont(contName), eReturnCont, true),
        ICall(fb.newTId, eResumeCont, argOpt.map(compile(fb, _)).toList),
      )
    case ResumeTopContextStep() =>
      fb.addInst(INop())
    case NoteStep(note) =>
      fb.addInst(INop())
    case BlockStep(StepBlock(steps)) =>
      for (substep <- steps) compile(fb, substep.step)
    case YetStep(yet) =>
      val yetStr = yet.toString(true, false)
      var inst = instRules.get(yetStr).getOrElse(IExpr(EYet(yetStr)))
      if (fb.needRetComp) inst = fb.returnModifier.walk(inst)
      unusedRules -= yetStr
      fb.addInst(inst)
    // -------------------------------------------------------------------------
    // special steps rarely used in the spec
    // -------------------------------------------------------------------------
    case SetFieldsWithIntrinsicsStep(ref, _) =>
      fb.addInst(IAssign(compile(fb, ref), EGLOBAL_INTRINSICS))
    case PerformBlockStep(block, desc) =>
      for (substep <- block.steps) compile(fb, substep.step)

    case MetaStep(name, _, _) =>
      raise(s"polyfill DSL meta-variable cannot be compiled: $name")
  })

  /** compile local variable */
  def compile(x: Variable): Name = Name(x.name)
  def compileWithExpr(x: Variable): (Name, Expr) =
    val n = Name(x.name); (n, ERef(n))

  /** compile references */
  def compile(fb: FuncBuilder, ref: Reference): Ref =
    fb.withLang(ref)(ref match {
      case x: Variable              => compile(x)
      case Access(base, name, _, _) => Field(compile(fb, base), EStr(name))
      case ValueOf(base)            => compile(fb, base)
      case IntrinsicField(base, intr) =>
        toIntrinsic(compile(fb, base), intr)
      case IndexLookup(base, index) =>
        Field(compile(fb, base), compile(fb, index))
      case BindingLookup(base, binding) =>
        Field(toStrRef(compile(fb, base), INNER_MAP), compile(fb, binding))
      case NonterminalLookup(base, nt) =>
        Field(compile(fb, base), EStr(nt))
      case PositionalElement(base, true) =>
        Field(compile(fb, base), zero)
      case PositionalElement(base, isFirst) =>
        val (x, xExpr) = fb.newTIdWithExpr
        fb.addInst(IAssign(x, ERef(compile(fb, base))))
        Field(x, dec(ESizeOf(xExpr)))
      case IntrinsicObject(base, expr) =>
        Field(Field(compile(fb, base), EStr("Intrinsics")), compile(fb, expr))
      case RunningExecutionContext() => GLOBAL_CONTEXT
      case SecondExecutionContext()  => toRef(GLOBAL_EXECUTION_STACK, EMath(1))
      case CurrentRealmRecord()      => currentRealm
      case ActiveFunctionObject()    => toStrRef(GLOBAL_CONTEXT, "Function")
      case AgentRecord()             => GLOBAL_AGENT_RECORD
      case MetaReference(name, _) =>
        raise(s"polyfill DSL meta-variable cannot be compiled: $name")
    })

  /** compile expressions */
  def compile(fb: FuncBuilder, expr: Expression): Expr =
    fb.withLang(expr)(expr match {
      case StringConcatExpression(exprs) =>
        EVariadic(VOp.Concat, exprs.map(compile(fb, _)))
      case ListConcatExpression(es) =>
        val (x, xExpr) = fb.newTIdWithExpr
        fb.addInst(ICall(x, AUX_FLAT_LIST, List(EList(es.map(compile(fb, _))))))
        xExpr
      case CopyExpression(expr, _) => ECopy(compile(fb, expr))
      case RecordExpression(rawName, fields, _) =>
        val tname = Type.normalizeName(rawName)
        var props = (for {
          (name, f) <- tyModel.methodOf(tname).toList.sortBy(_._1)
        } yield name -> EClo(f, Nil)) ++ (for {
          (FieldLiteral(f), e) <- fields
        } yield f -> compile(fb, e))
        getMapTy(tname).map { (k, v) =>
          props :+= INNER_MAP -> EMap(IRType(k) -> IRType(v), Nil)
        }
        if (isObject(tname)) props :+= PRIVATE_ELEMENTS -> EList(Nil)
        ERecord(if (tname == "Record") "" else tname, props.toList)
      case LengthExpression(ReferenceExpression(ref)) =>
        ESizeOf(ERef(compile(fb, ref)))
      case LengthExpression(expr) =>
        val (x, xExpr) = fb.newTIdWithExpr
        fb.addInst(IAssign(x, compile(fb, expr)))
        ESizeOf(xExpr)
      case SubstringExpression(expr, from, to, _) =>
        ESubstring(
          compile(fb, expr),
          compile(fb, from),
          to.map(compile(fb, _)),
        )
      case RepeatExpression(expr, count, form) =>
        val (s, sExpr) = fb.newTIdWithExpr
        val (n, nExpr) = fb.newTIdWithExpr
        val (r, rExpr) = fb.newTIdWithExpr
        lazy val append = IAssign(r, EVariadic(VOp.Concat, List(rExpr, sExpr)))
        // skip the loop for the empty string (e.g., `"".repeat(2 ** 31 - 1)`)
        lazy val nonEmpty = lessThan(zero, ESizeOf(sExpr))
        fb.addInst(
          IAssign(s, EVariadic(VOp.Concat, List(compile(fb, expr)))),
          IAssign(n, compile(fb, count)),
          IAssign(r, EStr("")),
        )
        if (form == RepeatExpressionForm.Truncated)
          // repeat until long enough, and then truncate
          fb.addInst(
            IWhile(
              and(nonEmpty, lessThan(ESizeOf(rExpr), nExpr)),
              append,
            ),
          )
          ESubstring(rExpr, zero, Some(nExpr))
        else
          val (i, iExpr) = fb.newTIdWithExpr
          fb.addInst(
            IAssign(i, zero),
            IWhile(
              and(nonEmpty, lessThan(iExpr, nExpr)),
              ISeq(List(append, IAssign(i, inc(iExpr)))),
            ),
          )
          rExpr
      case CodeUnitsExpression(expr, form) =>
        // code units are represented as Strings of length 1 in Lists because
        // they are used as ECMAScript language values (e.g., `String.prototype.split`)
        val fromList = form == CodeUnitsExpressionForm.FromList
        val (x, xExpr) = fb.newTIdWithExpr
        val (r, rExpr) = fb.newTIdWithExpr
        val (i, iExpr) = fb.newTIdWithExpr
        val next =
          if (fromList)
            IAssign(r, EVariadic(VOp.Concat, List(rExpr, toERef(x, iExpr))))
          else IPush(ESubstring(xExpr, iExpr, Some(inc(iExpr))), rExpr, false)
        fb.addInst(
          IAssign(x, compile(fb, expr)),
          IAssign(r, if (fromList) EStr("") else EList(Nil)),
          IAssign(i, zero),
          IWhile(
            lessThan(iExpr, ESizeOf(xExpr)),
            ISeq(List(next, IAssign(i, inc(iExpr)))),
          ),
        )
        rExpr
      case PartialCodeUnitsExpression(expr, count, form) =>
        import PartialCodeUnitsExpressionForm.*
        val x = getRef(fb, compile(fb, expr))
        lazy val last = EBinary(BOp.Sub, ESizeOf(ERef(x)), one)
        (form, count.map(compile(fb, _))) match
          // a single code unit
          case (First, None) => toERef(x, zero)
          case (Last, None)  => toERef(x, last)
          // a String consisting of the first or last _n_ code units
          case (First, Some(n)) => ESubstring(ERef(x), zero, Some(n))
          case (_, Some(n)) =>
            ESubstring(ERef(x), EBinary(BOp.Sub, ESizeOf(ERef(x)), n), None)
          case _ => EYet(expr.toString)
      case DecimalDigitsExpression(expr) =>
        EConvert(COp.ToStr(None), compile(fb, expr))
      case FirstSuchIndexExpression(_) =>
        fb.firstSuchIndex.getOrElse(EYet(expr.toString))
      case RadixIntegerExpression(expr, radix) =>
        val z = getRef(fb, compile(fb, expr))
        val (r, rExpr) = fb.newTIdWithExpr
        val (n, nExpr) = fb.newTIdWithExpr
        val (i, iExpr) = fb.newTIdWithExpr
        val (d, dExpr) = fb.newTIdWithExpr
        def setDigit(offset: Int) = IAssign(d, sub(dExpr, EMath(offset)))
        fb.addInst(
          IAssign(r, compile(fb, radix)),
          IAssign(n, zero),
          IAssign(i, zero),
          IWhile(
            lessThan(iExpr, ESizeOf(ERef(z))),
            ISeq(
              List(
                IAssign(d, EConvert(COp.ToMath, toERef(z, iExpr))),
                // `0`-`9`, `A`-`Z`, and `a`-`z`
                IIf(
                  lessThan(dExpr, EMath('9'.toInt + 1)),
                  setDigit('0'.toInt),
                  IIf(
                    lessThan(dExpr, EMath('Z'.toInt + 1)),
                    setDigit('A'.toInt - 10),
                    setDigit('a'.toInt - 10),
                  ),
                ),
                IAssign(n, add(mul(nExpr, rExpr), dExpr)),
                IAssign(i, inc(iExpr)),
              ),
            ),
          ),
        )
        nExpr
      case TrimExpression(expr, leading, trailing) =>
        (leading, trailing) match {
          case (false, false) => compile(fb, expr)
          case (true, false)  => ETrim(compile(fb, expr), true)
          case (false, true)  => ETrim(compile(fb, expr), false)
          case (true, true)   => ETrim(ETrim(compile(fb, expr), true), false)
        }
      case NumberOfExpression(_, _, expr, _) =>
        ESizeOf(compile(fb, expr))
      case IntrinsicExpression(intr) =>
        toEIntrinsic(currentIntrinsics, intr)
      case SourceTextExpression(expr) =>
        ESourceText(compile(fb, expr))
      case CoveredByExpression(code, rule) =>
        EParse(compile(fb, code), compile(fb, rule))
      case GetItemsExpression(nt, l @ NonterminalLiteral(_, name, flags, _)) =>
        val n = compile(fb, nt)
        val e = compile(fb, l)
        val args =
          List(e, n, EGrammarSymbol(name, flags.map(_ `startsWith` "+")))
        val (x, xExpr) = fb.newTIdWithExpr
        fb.addInst(ICall(x, AUX_GET_ITEMS, args))
        xExpr
      case expr: GetItemsExpression =>
        EYet(expr.toString(true, false))
      case InvokeAbstractOperationExpression(name, args, _) =>
        val as = args.map(compile(fb, _))
        if (simpleOps contains name) simpleOps(name)(fb, as)
        else if (shorthands contains name) compileShorthand(fb, name, as)
        else
          val (x, xExpr) = fb.newTIdWithExpr
          val f = EClo(normalize(name), Nil)
          fb.addInst(ICall(x, f, as))
          xExpr
      case InvokeNumericMethodExpression(ty, name, args) =>
        val (x, xExpr) = fb.newTIdWithExpr
        val f = EClo(normalize(s"$ty::$name"), Nil)
        fb.addInst(ICall(x, f, args.map(compile(fb, _))))
        xExpr
      case InvokeAbstractClosureExpression(ref, args) =>
        val (x, xExpr) = fb.newTIdWithExpr
        fb.addInst(ICall(x, ERef(compile(fb, ref)), args.map(compile(fb, _))))
        xExpr
      case InvokeMethodExpression(access, args, _) =>
        val base = compile(fb, access.base)
        val method = EStr(access.name)
        val (b, bExpr) =
          if (base.isPure) (base, ERef(base))
          else fb.newTIdWithExpr(ERef(base))
        val fexpr = ERef(Field(b, method))
        val (x, xExpr) = fb.newTIdWithExpr
        fb.addInst(ICall(x, fexpr, bExpr :: args.map(compile(fb, _))))
        xExpr
      case InvokeSyntaxDirectedOperationExpression(base, name, args, _, _) =>
        // XXX BUG in Static Semantics: CharacterValue
        val baseExpr = compile(fb, base)
        val (x, xExpr) = fb.newTIdWithExpr
        fb.addInst(ISdoCall(x, baseExpr, name, args.map(compile(fb, _))))
        xExpr
      case ReturnIfAbruptExpression(expr, check) =>
        returnIfAbrupt(fb, compile(fb, expr), check, false)
      case ListExpression(form) =>
        import ListExpressionForm.*
        form match {
          case LiteralSyntax(entries) =>
            EList(entries.map(compile(fb, _)))
          case SoleElement(entry) =>
            EList(List(compile(fb, entry)))
          case EmptyList(_, _) =>
            EList(Nil)
          case IntRange(from, fInc, to, tInc, asc) =>
            val (f, fExpr) = fb.newTIdWithExpr
            val (t, tExpr) = fb.newTIdWithExpr
            val (i, iExpr) = fb.newTIdWithExpr
            val (list, listExpr) = fb.newTIdWithExpr
            fb.addInst(
              IAssign(f, compile(fb, from)),
              IAssign(t, compile(fb, to)),
              IAssign(
                i,
                if (asc) (if (fInc) fExpr else inc(fExpr))
                else if (tInc) tExpr
                else dec(tExpr),
              ),
              IAssign(list, EList(Nil)),
            )
            fb.addInst(
              IWhile(
                if (asc) lessThan(iExpr, if (tInc) inc(tExpr) else tExpr)
                else lessThan(if (fInc) dec(fExpr) else fExpr, iExpr),
                fb.newScope {
                  fb.addInst(IPush(iExpr, listExpr, false))
                  fb.addInst(IAssign(i, if (asc) inc(iExpr) else dec(iExpr)))
                },
              ),
            )
            listExpr
        }
      case yet: YetExpression =>
        val yetStr = yet.toString(true, false)
        unusedRules -= yetStr
        exprRules.get(yetStr).getOrElse(EYet(yetStr))
      case ReferenceExpression(ref) =>
        ERef(compile(fb, ref))
      case MathFuncExpression(op, args) =>
        import MathFuncExpressionOperator.*
        (op, args) match
          case (Max, _)         => EVariadic(VOp.Max, args.map(compile(fb, _)))
          case (Min, _)         => EVariadic(VOp.Min, args.map(compile(fb, _)))
          case (Abs, List(arg)) => EUnary(UOp.Abs, compile(fb, arg))
          case (Floor, List(arg)) => EUnary(UOp.Floor, compile(fb, arg))
          case (Log10, List(arg)) => EMathOp(MOp.Log10, List(compile(fb, arg)))
          case (Log2, List(arg))  => EMathOp(MOp.Log2, List(compile(fb, arg)))
          case (Log, List(arg))   => EMathOp(MOp.Log, List(compile(fb, arg)))
          case (Truncate, List(arg)) =>
            val (x, xExpr) = fb.newTIdWithExpr
            fb.addInst(
              IAssign(x, compile(fb, arg)),
              IIf(
                lessThan(ERef(x), zero),
                IAssign(x, neg(floor(neg(xExpr)))),
                IAssign(x, floor(xExpr)),
              ),
            )
            xExpr
          case _ => raise(s"invalid math operation: $expr")
      case ConversionExpression(op, expr, _) =>
        import ConversionExpressionOperator.*
        op match
          case ToApproxNumber => EConvert(COp.ToApproxNumber, compile(fb, expr))
          case ToNumber       => EConvert(COp.ToNumber, compile(fb, expr))
          case ToBigInt       => EConvert(COp.ToBigInt, compile(fb, expr))
          case ToMath         => EConvert(COp.ToMath, compile(fb, expr))
          case ToCodeUnit     => EConvert(COp.ToCodeUnit, compile(fb, expr))
      case ExponentiationExpression(base, power) =>
        EBinary(BOp.Pow, compile(fb, base), compile(fb, power))
      case BinaryExpression(left, op, right, _) =>
        EBinary(compile(op), compile(fb, left), compile(fb, right))
      case UnaryExpression(op, expr) =>
        EUnary(compile(op), compile(fb, expr))
      case ClampExpression(target, lower, upper) =>
        val t = compile(fb, target)
        val l = compile(fb, lower)
        val u = compile(fb, upper)
        val (x, xExpr) = fb.newTIdWithExpr
        fb.addInst(ICall(x, AUX_CLAMP, List(t, l, u)))
        xExpr
      case expr: MathOpExpression => compile(fb, expr)
      case BitwiseExpression(left, op, right) =>
        EBinary(compile(op), compile(fb, left), compile(fb, right))
      case AbstractClosureExpression(params, captured, body) =>
        val algoName = normalize(fb.algo.head.fname)
        val hasPrefix = fixClosurePrefixAOs.exists(_.matches(algoName))
        val kind = FuncKind.Clo
        val name = fb.nextCloName
        val ps =
          if (hasPrefix) List(PARAM_THIS, PARAM_ARGS_LIST, PARAM_NEW_TARGET)
          else params.map(x => IRParam(compile(x), IRUnknownType, false))
        val retTy = IRUnknownType
        val cloFB = FuncBuilder(spec, kind, name, ps, retTy, fb.algo, true)
        val prefix =
          if (hasPrefix)
            getBuiltinPrefix(cloFB, params.map(x => Param(x.name, UnknownType)))
          else Nil
        addFunc(
          fb = cloFB,
          body = body,
          prefix = prefix,
        )
        EClo(name, captured.map(compile))
      case XRefExpression(
            XRefExpressionOperator.Algo | XRefExpressionOperator.Definition |
            XRefExpressionOperator.InternalMethod,
            id,
          ) =>
        EClo(normalize(normalize(spec.getAlgoById(id).head.fname)), Nil)
      case XRefExpression(XRefExpressionOperator.ParamLength, id) =>
        EMath(spec.getAlgoById(id).head.originalParams.length)
      case XRefExpression(XRefExpressionOperator.InternalSlots, id) =>
        // TODO properly handle table column
        EList(for {
          row <- spec.tables(id).rows
          slot = row.head if slot.startsWith("[[") && slot.endsWith("]]")
        } yield EStr(slot.substring(2, slot.length - 2)))
      case SoleElementExpression(list) =>
        toERef(fb, compile(fb, list), zero)
      case CodeUnitAtExpression(base, index) =>
        toERef(fb, compile(fb, base), compile(fb, index))
      // a String consisting solely of a code unit
      case StringExpression(lit: HexLiteral, _) =>
        EVariadic(VOp.Concat, List(ECodeUnit(lit.hex.toChar)))
      case StringExpression(expr, _) =>
        compile(fb, expr)
      case lit: Literal => compile(fb, lit)
      case MetaExpression(name, _) =>
        raise(s"polyfill DSL meta-variable cannot be compiled: $name")
    })

  /** compile mathematical operators */
  def compile(fb: FuncBuilder, expr: MathOpExpression): Expr =
    import MathOpExpressionOperator.*
    val MathOpExpression(op, args) = expr
    (op, args.map(compile(fb, _))) match
      case (Neg, List(e))      => EUnary(UOp.Neg, e)
      case (Add, List(l, r))   => EBinary(BOp.Add, l, r)
      case (Mul, List(l, r))   => EBinary(BOp.Mul, l, r)
      case (Sub, List(l, r))   => EBinary(BOp.Sub, l, r)
      case (Pow, List(l, r))   => EBinary(BOp.Pow, l, r)
      case (Expm1, List(e))    => EMathOp(MOp.Expm1, List(e))
      case (Cos, List(e))      => EMathOp(MOp.Cos, List(e))
      case (Cbrt, List(e))     => EMathOp(MOp.Cbrt, List(e))
      case (Exp, List(e))      => EMathOp(MOp.Exp, List(e))
      case (Cosh, List(e))     => EMathOp(MOp.Cosh, List(e))
      case (Sinh, List(e))     => EMathOp(MOp.Sinh, List(e))
      case (Tanh, List(e))     => EMathOp(MOp.Tanh, List(e))
      case (Acos, List(e))     => EMathOp(MOp.Acos, List(e))
      case (Acosh, List(e))    => EMathOp(MOp.Acosh, List(e))
      case (Asinh, List(e))    => EMathOp(MOp.Asinh, List(e))
      case (Atanh, List(e))    => EMathOp(MOp.Atanh, List(e))
      case (Asin, List(e))     => EMathOp(MOp.Asin, List(e))
      case (Atan2, List(x, y)) => EMathOp(MOp.Atan2, List(x, y))
      case (Atan, List(e))     => EMathOp(MOp.Atan, List(e))
      case (Sin, List(e))      => EMathOp(MOp.Sin, List(e))
      case (Sqrt, List(e))     => EMathOp(MOp.Sqrt, List(e))
      case (Tan, List(e))      => EMathOp(MOp.Tan, List(e))
      case _ => raise(s"invalid math operationr: $op with $args")

  /** compile binary operators */
  def compile(op: BinaryExpressionOperator): BOp = op match
    case BinaryExpressionOperator.Add => BOp.Add
    case BinaryExpressionOperator.Sub => BOp.Sub
    case BinaryExpressionOperator.Mul => BOp.Mul
    case BinaryExpressionOperator.Div => BOp.Div
    case BinaryExpressionOperator.Mod => BOp.Mod

  /** compile unary operators */
  def compile(op: UnaryExpressionOperator): UOp = op match
    case UnaryExpressionOperator.Neg => UOp.Neg

  /** compile literals */
  def compile(fb: FuncBuilder, lit: Literal): Expr = lit match {
    case ThisLiteral(_)          => ENAME_THIS
    case ThisParseNodeLiteral(_) => ENAME_THIS
    case NewTargetLiteral()      => ENAME_NEW_TARGET
    case HexLiteral(hex, _, _, name) =>
      if (name.isDefined) ECodeUnit(hex.toChar) else EMath(hex)
    case CodeLiteral(code) => EStr(code)
    case GrammarSymbolLiteral(name, flags) =>
      EGrammarSymbol(name, flags.map(_ `startsWith` "+"))
    case NonterminalLiteral(ordinal, name, flags, _) =>
      val ntNames = fb.ntBindings.map(_._1)
      // TODO ClassTail[0,3].Contains
      if (ntNames contains name) {
        val xs = fb.ntBindings.filter(_._1 == name)
        xs(ordinal.getOrElse(1) - 1) match
          case (_, base, None)      => base
          case (_, base, Some(idx)) => toERef(fb, base, EMath(idx))
      } else EGrammarSymbol(name, flags.map(_ `startsWith` "+"))
    case EnumLiteral(name)   => EEnum(name)
    case StringLiteral(s, _) => EStr(s)
    case FieldLiteral(field) => EStr(field)
    case SymbolLiteral(sym)  => toERef(GLOBAL_SYMBOL, EStr(sym))
    case ProductionLiteral(lhsName, rhsName) =>
      getProductionData(lhsName, rhsName) match
        case Some((lhs, rhsIdx)) =>
          ESyntactic(lhsName, lhs.params.map(_ => true), rhsIdx, Vector.empty)
        case None =>
          EYet(lit.toString(true, false))
    case ErrorObjectLiteral(name) =>
      val proto = EStr(Intrinsic(name, List("prototype")).toString(true, false))
      val (x, xExpr) = fb.newTIdWithExpr
      fb.addInst(ICall(x, AUX_NEW_ERROR_OBJ, List(proto)))
      xExpr
    case _: PositiveInfinityMathValueLiteral => EInfinity(pos = true)
    case _: NegativeInfinityMathValueLiteral => EInfinity(pos = false)
    case DecimalMathValueLiteral(n)          => EMath(n)
    case MathConstantLiteral(pre, name) =>
      val expr = name match
        case "π" => EGLOBAL_MATH_PI
        case _   => EYet(s"<mathematical constant: $name>")
      if (pre == 1) expr else EBinary(BOp.Mul, EMath(pre), expr)
    case ConstantLiteral(name) =>
      spec.constantMap.get(name) match
        case Some(const) => compile(fb, const.value)
        case None        => EYet(s"<constant: $name>")
    case NumberLiteral(n)       => ENumber(n)
    case BigIntLiteral(n)       => EBigInt(n)
    case TrueLiteral()          => EBool(true)
    case FalseLiteral()         => EBool(false)
    case UndefinedLiteral()     => EUndef()
    case NullLiteral()          => ENull()
    case UndefinedTypeLiteral() => EGLOBAL_UNDEF_TYPE
    case NullTypeLiteral()      => EGLOBAL_NULL_TYPE
    case BooleanTypeLiteral()   => EGLOBAL_BOOL_TYPE
    case StringTypeLiteral()    => EGLOBAL_STRING_TYPE
    case SymbolTypeLiteral()    => EGLOBAL_SYMBOL_TYPE
    case NumberTypeLiteral()    => EGLOBAL_NUMBER_TYPE
    case BigIntTypeLiteral()    => EGLOBAL_BIGINT_TYPE
    case ObjectTypeLiteral()    => EGLOBAL_OBJECT_TYPE
  }

  /** compile bitwise operations */
  def compile(op: BitwiseExpressionOperator): BOp = op match {
    case BitwiseExpressionOperator.BAnd => BOp.BAnd
    case BitwiseExpressionOperator.BOr  => BOp.BOr
    case BitwiseExpressionOperator.BXOr => BOp.BXOr
  }

  /** compile branch conditions */
  def compile(fb: FuncBuilder, cond: Condition): Expr =
    fb.withLang(cond)(cond match {
      case ExpressionCondition(expr) =>
        compile(fb, expr)
      case TypeCheckCondition(expr, neg, tys) =>
        val e = compile(fb, expr)
        val c = tys.map(t => ETypeCheck(e, compile(t))).reduce[Expr](or(_, _))
        if (neg) not(c) else c
      case HasFieldCondition(ref, neg, field, _, tyOpt) =>
        val r = compile(fb, ref)
        val el = field.map { f =>
          val e = toRef(r, compile(fb, f))
          val ex = exists(e)
          val tc = tyOpt.fold(ex)(t => and(ex, ETypeCheck(ERef(e), compile(t))))
          if (neg) not(tc) else tc
        }
        el.reduce(and(_, _))
      case HasBindingCondition(ref, neg, binding) =>
        val e = exists(
          toRef(compile(fb, ref), EStr(INNER_MAP), compile(fb, binding)),
        )
        if (neg) not(e) else e
      // XXX need to be generalized?
      case ProductionCondition(nt, lhsName, rhsName) =>
        val base = compile(fb, nt)
        getProductionData(lhsName, rhsName) match
          case Some((_, rhsIdx)) =>
            fb.ntBindings ++= List((rhsName, base, Some(0)))
            ETypeCheck(base, IRType(AstT(lhsName, rhsIdx)))
          case None => EYet(cond.toString(true, false))
      case PredicateCondition(exprs, neg, op) =>
        import PredicateConditionOperator.*
        val es = for (expr <- exprs) yield {
          val x = compile(fb, expr)
          val cond = op match {
            case Abrupt =>
              val tv = toERef(fb, x, EStr("Type"))
              and(isCompletion(x), not(is(tv, EENUM_NORMAL)))
            case NeverAbrupt =>
              val tv = toERef(fb, x, EStr("Type"))
              or(not(isCompletion(x)), is(tv, EENUM_NORMAL))
            case op @ (Normal | Throw | Return | Break | Continue) =>
              val tv = toERef(fb, x, EStr("Type"))
              val expected = op match
                case Normal   => EENUM_NORMAL
                case Throw    => EENUM_THROW
                case Return   => EENUM_RETURN
                case Break    => EENUM_BREAK
                case Continue => EENUM_CONTINUE
              and(isCompletion(x), is(tv, expected))
            case Finite | FiniteNumber | NonZeroFiniteNumber =>
              def isTy(ty: ValueTy): Expr = ETypeCheck(x, IRType(ty))
              val finiteNum =
                and(isTy(NumberT), not(isTy(InfiniteNumberT || NaNT)))
              op match
                // TODO: "finite" is currently used for all three kinds of
                // numeric values ; once tc39/ecma262#3911 lands and reserves it
                // for mathematical values, keep only `MathT`.
                case Finite => or(finiteNum, isTy(MathT || BigIntT))
                case NonZeroFiniteNumber => and(finiteNum, isTy(NonZeroNumberT))
                case _                   => finiteNum
            case Even | Odd | EvenIntegralNumber | OddIntegralNumber =>
              def checkParity(m: Expr): Expr =
                val even = op == Even || op == EvenIntegralNumber
                is(EBinary(BOp.Mod, m, two), if (even) zero else one)
              op match
                case Even | Odd => checkParity(x)
                case _ =>
                  val m = EConvert(COp.ToMath, x)
                  and(ETypeCheck(x, IRType(NumberIntT)), checkParity(m))
            case Duplicated =>
              val (b, bExpr) = fb.newTIdWithExpr
              fb.addInst(ICall(b, AUX_HAS_DUPLICATE, List(x)))
              bExpr
            case Present =>
              x match
                case ERef(Name(name))
                    if fb.isBuiltin && fb.builtinBindings.contains(name) =>
                  exists(Field(NAME_ARGS, EStr(name)))
                case _ => exists(x)
            case Empty      => is(ESizeOf(x), zero)
            case StrictMode => T // XXX assume strict mode
            case ArrayIndex =>
              val (b, bExpr) = fb.newTIdWithExpr
              fb.addInst(ICall(b, AUX_IS_ARRAY_INDEX, List(x)))
              bExpr
            case FalseToken => is(ESourceText(x), EStr("false"))
            case TrueToken  => is(ESourceText(x), EStr("true"))
            case DataProperty =>
              val (b, bExpr) = fb.newTIdWithExpr
              fb.addInst(ICall(b, dataPropClo, List(x)))
              bExpr
            case AccessorProperty =>
              val (b, bExpr) = fb.newTIdWithExpr
              fb.addInst(ICall(b, accessorPropClo, List(x)))
              bExpr
            case FullyPopulated =>
              val dataFields =
                List("Value", "Writable", "Enumerable", "Configurable")
              val accessorFields =
                List("Get", "Set", "Enumerable", "Configurable")
              or(hasFields(fb, x, dataFields), hasFields(fb, x, accessorFields))
            case Nonterminal =>
              EInstanceOf(x, EGrammarSymbol("", Nil))
          }
          if (neg) not(cond) else cond
        }
        es.reduce(and(_, _))
      case IsAreCondition(left, neg, right) =>
        val es = for (lexpr <- left) yield {
          val l = compile(fb, lexpr)
          val e = right
            .map(r => EBinary(BOp.Eq, l, compile(fb, r)))
            .reduce(or(_, _))
          if (neg) not(e) else e
        }
        es.reduce(and(_, _))
      case BinaryCondition(left, op, right) =>
        import BinaryConditionOperator.*
        lazy val l = compile(fb, left)
        lazy val r = compile(fb, right)
        op match {
          case Eq               => equal(l, r)
          case NEq              => not(equal(l, r))
          case LessThan         => lessThan(l, r)
          case LessThanEqual    => not(lessThan(r, l))
          case GreaterThan      => lessThan(r, l)
          case GreaterThanEqual => not(lessThan(l, r))
          case SameCodeUnits    => EBinary(BOp.Eq, l, r)
        }
      case InclusiveIntervalCondition(left, neg, from, to, _) =>
        lazy val l = compile(fb, left)
        lazy val f = compile(fb, from)
        lazy val t = compile(fb, to)
        val cond = not(or(lessThan(l, f), lessThan(t, l)))
        if (neg) not(cond) else cond
      case ContainsCondition(list, neg, target) =>
        import ContainsConditionTarget.*
        lazy val l = compile(fb, list)
        val e = target match
          case Expr(expr) =>
            EContains(l, compile(fb, expr))
          case WhoseField(tyOpt, fieldName, expr) =>
            val x = fb.newTId
            lazy val c = is(toStrERef(x, fieldName), compile(fb, expr))
            compile(fb, l, tyOpt, x, c)
          case SuchThat(tyOpt, x, cond) =>
            lazy val c = compile(fb, cond)
            compile(fb, l, tyOpt, Name(x.name), c)
          case NonRadixDigit(radix) =>
            // find the index of the first code unit that is not a digit
            val s = getRef(fb, l)
            val (r, rExpr) = fb.newTIdWithExpr
            val (i, iExpr) = fb.newTIdWithExpr
            val isDigit =
              isRadixDigit(EConvert(COp.ToMath, toERef(s, iExpr)), rExpr)
            fb.addInst(
              IAssign(r, compile(fb, radix)),
              IAssign(i, zero),
              IWhile(
                and(lessThan(iExpr, ESizeOf(ERef(s))), isDigit),
                IAssign(i, inc(iExpr)),
              ),
            )
            fb.firstSuchIndex = Some(iExpr)
            lessThan(iExpr, ESizeOf(ERef(s)))
        if (neg) not(e) else e
      case StartsWithCondition(expr, prefix, minDigits) =>
        val s = compile(fb, expr)
        val p = compile(fb, prefix)
        val pLen = ESizeOf(p)
        // NOTE: the end index of `ESubstring` is clamped to the length
        val starts = is(ESubstring(s, zero, Some(pLen)), p)
        minDigits.fold(starts) { n =>
          val digits = EList(('0' to '9').map(c => EStr(c.toString)).toList)
          val enough = not(lessThan(ESizeOf(s), add(pLen, EMath(n))))
          val isDigits = (0 until n).map { i =>
            val from = add(pLen, EMath(i))
            EContains(digits, ESubstring(s, from, Some(inc(from))))
          }
          (starts :: enough :: isDigits.toList).reduce(and(_, _))
        }
      case CompoundCondition(left, op, right) =>
        lazy val l = compile(fb, left)
        lazy val r = compile(fb, right)
        op match
          case CompoundConditionOperator.And   => and(l, r)
          case CompoundConditionOperator.Or    => or(l, r)
          case CompoundConditionOperator.Imply => or(not(l), r)
      case MetaCondition(name, _) =>
        raise(s"polyfill DSL meta-variable cannot be compiled: $name")
    })

  /** compile contains condition with additional constraints */
  def compile(
    fb: FuncBuilder,
    list: Expr,
    tyOpt: Option[Type],
    x: Local,
    givenCond: => Expr,
  ): Expr =
    lazy val cond = givenCond
    val (l, lExpr) = fb.newTIdWithExpr
    val (i, iExpr) = fb.newTIdWithExpr
    val (b, bExpr) = fb.newTIdWithExpr
    fb.addInst(
      IAssign(l, list),
      IAssign(i, zero),
      IAssign(b, F),
      IWhile(
        and(not(bExpr), lessThan(iExpr, ESizeOf(lExpr))),
        fb.newScope {
          fb.addInst(
            x match
              case x: Name => ILet(x, toERef(l, iExpr))
              case x: Temp => IAssign(x, toERef(l, iExpr)),
          )
          fb.addInst(
            IAssign(
              b,
              tyOpt.fold(cond)(t => and(ETypeCheck(ERef(x), compile(t)), cond)),
            ),
            IAssign(i, add(iExpr, one)),
          )
        },
      ),
    )
    bExpr

  /** compile algorithm parameters */
  def compile(param: Param): IRParam = {
    val Param(name, ty, skind) = param
    val optional = skind == ParamKind.Optional
    IRParam(Name(name), compile(ty), optional, Some(param))
  }

  /** compile types */
  def compile(ty: Type): IRType =
    IRType(TyCompiler.walk(ty.ty), Some(ty))

  /** compile shorthands */
  // NOTE: arguments for shorthands are named local identifiers
  def compileShorthand(
    fb: FuncBuilder,
    fname: String,
    args: List[Expr],
  ): Expr =
    val algo = spec.fnameMap(fname)
    val names = args.map {
      case ERef(name: Name) => name
      case e                => raise(s"invalid arguments for shorthands: $e")
    }
    val nameMap = (algo.head.funcParams.map(p => Name(p.name)) zip names).toMap
    val renameWalker = new IRWalker {
      override def walk(x: Name) = nameMap.get(x) match
        case Some(x0) => x0
        case None     => x
    }
    val renamed = renameWalker.walk(compileWithScope(fb, algo.body))
    fb.backEdgeWalker(renamed, overriden = true)
    fb.addInst(renamed)
    EUndef() // NOTE: unused expression

  /** evaluate a condition with short-circuit semantics and store it in `x` */
  def compileShortCircuit(
    fb: FuncBuilder,
    x: Ref,
    cond: Condition,
  ): Inst = fb.withLang(cond) {
    val xExpr = toERef(x)
    import CompoundConditionOperator.*
    fb.newScope {
      cond match
        case CompoundCondition(left, And, right) =>
          fb.addInst(
            compileShortCircuit(fb, x, left),
            IIf(
              xExpr,
              compileShortCircuit(fb, x, right),
              emptyInst,
            ),
          )
        case CompoundCondition(left, Or, right) =>
          fb.addInst(
            compileShortCircuit(fb, x, left),
            IIf(
              xExpr,
              emptyInst,
              compileShortCircuit(fb, x, right),
            ),
          )
        case CompoundCondition(left, Imply, right) =>
          fb.addInst(
            compileShortCircuit(fb, x, left),
            IIf(
              xExpr,
              compileShortCircuit(fb, x, right),
              // the implication vacuously holds when the premise is false
              IAssign(x, EBool(true)),
            ),
          )
        case _ => fb.addInst(IAssign(x, compile(fb, cond)))
    }
  }

  /** check whether an invoke expression is conditionally evaluated */
  def needsShortCircuit(cond: Condition): Boolean = cond match
    case CompoundCondition(left, _, right) =>
      hasInvokeExpr(right) || needsShortCircuit(left)
    case _ => false

  /** check if condition contains invoke expression */
  def hasInvokeExpr(cond: Condition): Boolean = {
    var found = false
    val walker = new LangUnitWalker {
      override def walk(invoke: InvokeExpression): Unit = invoke match
        case InvokeAbstractOperationExpression(name, _, _)
            if simpleOps contains name =>
        case _ => found = true
    }
    walker.walk(cond)
    found
  }

  /** production helpers */
  def getProductionData(lhsName: String, rhsName: String): Option[(Lhs, Int)] =
    val prod = grammar.nameMap(lhsName)
    val rhsVec = prod.rhsVec.zipWithIndex.filter {
      case (rhs, _) if rhsName == "[empty]" => rhs.isEmpty
      case (rhs, _)                         => rhs.allNames contains rhsName
    }
    rhsVec match
      case (rhs, idx) :: Nil => Some(prod.lhs, idx)
      case _                 => None

  /** literal helpers */
  def zero = EMath(BigDecimal(0, UNLIMITED))
  def one = EMath(BigDecimal(1, UNLIMITED))
  def two = EMath(BigDecimal(2, UNLIMITED))
  def posInf = ENumber(Double.PositiveInfinity)
  def negInf = ENumber(Double.NegativeInfinity)
  def T = EBool(true)
  def F = EBool(false)

  /** operation helpers */
  inline def exists(r: Ref): Expr = EExists(r)
  inline def exists(e: Expr): Expr = e match
    case ERef(r) => exists(r)
    case _       => EYet(s"exists($e)")
  inline def isIntegral(x: Expr) =
    val m = EConvert(COp.ToMath, x)
    and(ETypeCheck(x, IRType(NumberT)), is(m, floor(m)))
  inline def equal(l: Expr, r: Expr) = EBinary(BOp.Equal, l, r)
  def not(expr: Expr) = expr match
    case EBool(b)              => EBool(!b)
    case EUnary(UOp.Not, expr) => expr
    case _                     => EUnary(UOp.Not, expr)
  inline def neg(expr: Expr) = EUnary(UOp.Neg, expr)
  inline def floor(expr: Expr) = EUnary(UOp.Floor, expr)
  inline def lessThan(l: Expr, r: Expr) = EBinary(BOp.Lt, l, r)
  inline def inc(e: Expr) = add(e, one)
  inline def mul(l: Expr, r: Expr) = EBinary(BOp.Mul, l, r)

  /** check whether a numeric code unit value is a radix-_r_ digit */
  def isRadixDigit(m: Expr, r: Expr): Expr =
    def inRange(lo: Char, len: Expr) =
      and(
        not(lessThan(m, EMath(lo.toInt))),
        lessThan(m, add(EMath(lo.toInt), len)),
      )
    val decLen = EVariadic(VOp.Min, List(r, EMath(10)))
    val alphaLen = sub(r, EMath(10))
    or(inRange('0', decLen), or(inRange('a', alphaLen), inRange('A', alphaLen)))
  inline def dec(e: Expr) = sub(e, one)
  inline def add(l: Expr, r: Expr) = EBinary(BOp.Add, l, r)
  inline def sub(l: Expr, r: Expr) = EBinary(BOp.Sub, l, r)
  inline def and(l: Expr, r: Expr) = EBinary(BOp.And, l, r)
  inline def or(l: Expr, r: Expr) = EBinary(BOp.Or, l, r)
  inline def is(l: Expr, r: Expr) = EBinary(BOp.Eq, l, r)
  inline def hasFields(
    fb: FuncBuilder,
    base: Expr,
    fs: List[String],
  ): Expr = fs.map(f => exists(toRef(fb, base, EStr(f)))).reduce(and(_, _))

  /** simple operations */
  type SimpleOp = PartialFunction[(FuncBuilder, List[Expr]), Expr]
  def arityCheck(pair: (String, SimpleOp)): (String, SimpleOp) = {
    val (name, f) = pair
    name -> { (fb, args) =>
      optional(f(fb, args)).getOrElse(
        raise(s"invalid arguments: $name(${args.mkString(", ")})"),
      )
    }
  }
  def returnIfAbrupt(
    fb: FuncBuilder,
    expr: Expr,
    check: Boolean,
    immediateReturn: Boolean = false,
    returnAbrupt: Boolean = false,
  ): Expr =
    val (x, xExpr) = expr match
      case ERef(local: Local) => (local, expr)
      case _                  => fb.newTIdWithExpr
    fb.addInst(
      if (check) IAssert(ETypeCheck(xExpr, IRType(CompT)))
      else IAssert(ETypeCheck(xExpr, IRType(NormalT))),
    )
    if (!immediateReturn)
      fb.addInst(
        if (check)
          IIf(
            ETypeCheck(xExpr, IRType(AbruptT)),
            IReturn(xExpr),
            if (returnAbrupt) IReturn(xExpr)
            else IAssign(x, ERef(Field(x, EStr("Value")))),
            true,
          )
        else IAssign(x, ERef(Field(x, EStr("Value")))),
      )
    xExpr
  val simpleOps: Map[String, SimpleOp] = Map(
    arityCheck("ParseText" -> {
      case (_, List(code, rule)) => EParse(code, rule)
    }),
    arityCheck("Type" -> {
      case (_, List(expr)) => ETypeOf(expr)
    }),
    arityCheck("ReturnIfAbrupt" -> {
      case (fb, List(expr)) => returnIfAbrupt(fb, expr, true, false)
    }),
  )

  def normalize(name: String): String = name.replace("/", "")
}
