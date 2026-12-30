package esmeta.ty

import esmeta.state.{ListObj, Heap}
import esmeta.ty.util.Parser
import esmeta.util.*

/** list types */
enum ListTy extends TyElem with Lattice[ListTy] {
  case Top
  case Elem(value: ValueTy)
  case Bot

  import ListTy.*

  /** top check */
  def isTop: Boolean = this == Top

  /** bottom check */
  def isBottom: Boolean = this == Bot

  /** partial order/subset operator */
  def <=(that: => ListTy): Boolean = (this eq that) || {
    (this, that) match
      case (Bot, _) | (_, Top) => true
      case (Top, _) | (_, Bot) => false
      case (Elem(l), Elem(r))  => l <= r
  }

  /** union type */
  def ||(that: => ListTy): ListTy =
    if (this eq that) this
    else
      (this, that) match
        case (Bot, _) | (_, Top) => that
        case (Top, _) | (_, Bot) => this
        case (Elem(l), Elem(r))  => Elem(l || r).normalized

  /** intersection type */
  def &&(that: => ListTy): ListTy =
    if (this eq that) this
    else
      (this, that) match
        case (Bot, _) | (_, Top) => this
        case (Top, _) | (_, Bot) => that
        case (Elem(l), Elem(r))  => Elem(l && r).normalized

  /** prune type */
  def --(that: => ListTy): ListTy = if (this <= that) Bot else this

  /** list element type */
  def elem: ValueTy = this match
    case Top      => AnyT
    case Elem(ty) => ty
    case Bot      => BotT

  /** list containment check */
  def contains(l: ListObj, heap: Heap): Boolean = this match
    case Top      => true
    case Bot      => false
    case Elem(ty) => l.values.forall(ty.contains(_, heap))

  /** normalized type (with the bounded nesting depth) */
  def normalized: ListTy = this match
    case Elem(elem) if elem.isTop => Top
    case _                        => boundDepth(maxDepth)

  /** bound the nesting depth of list types: a list type that is nested in more
    * than `depth` list types (counting this one, and looking through record
    * fields and map keys/values) is replaced by the top list type, which is a
    * supertype
    */
  def boundDepth(depth: Int): ListTy = this match
    case Elem(elem) =>
      if (depth <= 0) Top
      else if (depthOf(elem) < depth) this
      else
        val bounded = bound(elem, depth - 1)
        if (bounded.isTop) Top else Elem(bounded)
    case _ => this

  /** mapping function */
  def map(f: ValueTy => ValueTy): ListTy = this match
    case Elem(elem) => Elem(f(elem)).boundDepth(maxDepth)
    case _          => this
}
object ListTy extends Parser.From(Parser.listTy) {
  def apply(elem: ValueTy): ListTy = Elem(elem).normalized
  lazy val Nil: ListTy = ListTy.Elem(ValueTy.Bot)

  /** maximum nesting depth of list types (cf. `RecordTy.maxFieldDepth`) */
  lazy val maxDepth: Int = 2

  /** nesting depth of list types in a value type: the maximum number of `Elem`
    * constructors on a path, looking through record fields and map keys/values
    * (the top list type does not count)
    */
  def depthOf(ty: ValueTy): Int = ty match
    case ValueTopTy => 0
    case v: ValueElemTy =>
      depthOf(v.list) max depthOf(v.record) max depthOf(v.map)
  def depthOf(ty: ListTy): Int = ty match
    case Elem(elem) => 1 + depthOf(elem)
    case _          => 0
  def depthOf(ty: RecordTy): Int = ty match
    case RecordTy.Top => 0
    case RecordTy.Elem(map) =>
      map.valuesIterator
        .flatMap(_.map.valuesIterator)
        .map(b => depthOf(b.value))
        .maxOption
        .getOrElse(0)
  def depthOf(ty: MapTy): Int = ty match
    case MapTy.Elem(key, value) => depthOf(key) max depthOf(value)
    case _                      => 0

  /** bound the nesting depth of list types in a value type by `depth` */
  def bound(ty: ValueTy, depth: Int): ValueTy = ty match
    case v: ValueElemTy if depthOf(v) > depth =>
      v.copy(
        list = v.list.boundDepth(depth),
        record = bound(v.record, depth),
        map = bound(v.map, depth),
      ).norm
    case _ => ty
  private def bound(ty: RecordTy, depth: Int): RecordTy = ty match
    case RecordTy.Top => ty
    case RecordTy.Elem(map) =>
      RecordTy.Elem(map.map { (t, fm) =>
        t -> FieldMap(fm.map.map { (f, b) =>
          f -> b.copy(value = bound(b.value, depth))
        })
      })
  private def bound(ty: MapTy, depth: Int): MapTy = ty match
    case MapTy.Elem(key, value) =>
      MapTy.Elem(bound(key, depth), bound(value, depth)).normalized
    case _ => ty
}
