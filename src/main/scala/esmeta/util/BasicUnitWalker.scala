package esmeta.util

import scala.collection.mutable.{Map => MMap}
import scala.compiletime.*
import scala.deriving.Mirror

/** the basic unit walker */
trait BasicUnitWalker {
  def walkOpt[T](
    opt: Option[T],
    tWalk: T => Unit,
  ): Unit = opt.foreach(tWalk)

  def walkIterable[T](
    set: Iterable[T],
    tWalk: T => Unit,
  ): Unit = set.foreach(tWalk)

  def walkSet[T](
    set: Set[T],
    tWalk: T => Unit,
  ): Unit = set.foreach(tWalk)

  def walkList[T](
    list: List[T],
    tWalk: T => Unit,
  ): Unit = list.foreach(tWalk)

  def walkPair[K, V](
    pair: (K, V),
    kWalk: K => Unit,
    vWalk: V => Unit,
  ): Unit = kWalk(pair._1) -> vWalk(pair._2)

  def walkVector[T](
    vec: Vector[T],
    tWalk: T => Unit,
  ): Unit = vec.foreach(tWalk)

  def walkMap[K, V](
    map: Map[K, V],
    kWalk: K => Unit,
    vWalk: V => Unit,
  ): Unit = map.foreach { case (k, v) => kWalk(k); vWalk(v) }

  def walkMMap[K, V](
    map: MMap[K, V],
    kWalk: K => Unit,
    vWalk: V => Unit,
  ): Unit = map.foreach { case (k, v) => kWalk(k) -> vWalk(v) }

  def walkBSet[T](
    set: BSet[T],
    tWalk: T => Unit,
  ): Unit = set match
    case Inf      =>
    case Fin(set) => set.map(tWalk)

  def walkFlat[T](
    flat: Flat[T],
    tWalk: T => Unit,
  ): Unit = flat match
    case Zero      =>
    case One(elem) => tWalk(elem)
    case Many      =>

  def walk(str: String): Unit = {}
  def walk(bool: Boolean): Unit = {}
  def walk(int: Int): Unit = {}
}

/** visiting the fields of a node according to their static types
  *
  * A field whose type has a hook goes to that hook, lists, options, and pairs
  * are visited element-wise, other nodes are visited field by field, and the
  * remaining values are skipped.
  */
object BasicUnitWalker {

  /** the hook of a walker `W` for values of type `T` */
  trait Hook[-W, T] { def apply(w: W, x: T): Unit }

  /** visits a value found in a field of static type `T` */
  inline def visit[W, T](w: W, x: T): Unit = inline erasedValue[T] match
    case _: List[t]   => x.asInstanceOf[List[t]].foreach(visit[W, t](w, _))
    case _: Option[t] => x.asInstanceOf[Option[t]].foreach(visit[W, t](w, _))
    case _: Vector[t] => x.asInstanceOf[Vector[t]].foreach(visit[W, t](w, _))
    case _: (a, b) =>
      val (l, r) = x.asInstanceOf[(a, b)]
      visit[W, a](w, l); visit[W, b](w, r)
    case _ =>
      summonFrom {
        case hook: Hook[W, T] => hook(w, x)
        case m: Mirror.Of[T]  => fields(w, x)(using m)
        case _                => ()
      }

  /** visits the fields of a node, or the case of a sum type it belongs to */
  inline def fields[W, T](w: W, x: T)(using m: Mirror.Of[T]): Unit =
    node[W, T](w, x)(using m)

  // `x` is passed as `Any` because a cast to a singleton case does not inline
  private inline def node[W, T](w: W, x: Any)(using
    m: Mirror.Of[T],
  ): Unit = inline m match
    case s: Mirror.SumOf[T] =>
      cases[W, s.MirroredElemTypes](w, x, s.ordinal(x.asInstanceOf[T]), 0)
    case p: Mirror.ProductOf[T] =>
      elems[W, p.MirroredElemTypes](w, x.asInstanceOf[Product], 0)

  private inline def cases[W, Ts <: Tuple](
    w: W,
    x: Any,
    ord: Int,
    inline i: Int,
  ): Unit = inline erasedValue[Ts] match
    case _: EmptyTuple => ()
    case _: (t *: ts) =>
      if (ord == i) alt[W, t](w, x) else cases[W, ts](w, x, ord, i + 1)

  private inline def alt[W, T](w: W, x: Any): Unit = summonFrom {
    case hook: Hook[W, T] => hook(w, x.asInstanceOf[T])
    case m: Mirror.Of[T]  => node[W, T](w, x)(using m)
  }

  private inline def elems[W, Ts <: Tuple](
    w: W,
    x: Product,
    inline i: Int,
  ): Unit = inline erasedValue[Ts] match
    case _: EmptyTuple => ()
    case _: (t *: ts) =>
      visit[W, t](w, x.productElement(i).asInstanceOf[t])
      elems[W, ts](w, x, i + 1)
}
