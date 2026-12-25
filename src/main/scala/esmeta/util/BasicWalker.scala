package esmeta.util

import scala.collection.mutable.{Map => MMap}
import scala.compiletime.*
import scala.deriving.Mirror

/** the basic walker */
trait BasicWalker {
  def walkOpt[T](
    opt: Option[T],
    tWalk: T => T,
  ): Option[T] = opt.map(tWalk)

  def walkIterable[T](
    set: Iterable[T],
    tWalk: T => T,
  ): Iterable[T] = set.map(tWalk)

  def walkSet[T](
    set: Set[T],
    tWalk: T => T,
  ): Set[T] = set.map(tWalk)

  def walkList[T](
    list: List[T],
    tWalk: T => T,
  ): List[T] = list.map(tWalk)

  def walkPair[K, V](
    pair: (K, V),
    kWalk: K => K,
    vWalk: V => V,
  ): (K, V) = (kWalk(pair._1), vWalk(pair._2))

  def walkVector[T](
    vec: Vector[T],
    tWalk: T => T,
  ): Vector[T] = vec.map(tWalk)

  def walkMap[K, V](
    map: Map[K, V],
    kWalk: K => K,
    vWalk: V => V,
  ): Map[K, V] = map.map { case (k, v) => kWalk(k) -> vWalk(v) }

  def walkMMap[K, V](
    map: MMap[K, V],
    kWalk: K => K,
    vWalk: V => V,
  ): MMap[K, V] = map.map { case (k, v) => kWalk(k) -> vWalk(v) }

  def walkBSet[T](
    set: BSet[T],
    tWalk: T => T,
  ): BSet[T] = set match
    case Inf      => Inf
    case Fin(set) => Fin(set.map(tWalk))

  def walkFlat[T](
    flat: Flat[T],
    tWalk: T => T,
  ): Flat[T] = flat match
    case Zero      => Zero
    case One(elem) => One(tWalk(elem))
    case Many      => Many

  def walk(str: String): String = str
  def walk(bool: Boolean): Boolean = bool
  def walk(int: Int): Int = int
}

/** walking the fields of a node according to their static types
  *
  * A field whose type has a hook goes to that hook, lists, options, and pairs
  * are walked element-wise, other nodes are walked field by field, and the
  * remaining values are kept as they are.
  */
object BasicWalker {

  /** the hook of a walker `W` for values of type `T` */
  trait Hook[-W, T] { def apply(w: W, x: T): T }

  /** walks a value found in a field of static type `T` */
  inline def visit[W, T](w: W, x: T): T = (inline erasedValue[T] match
    case _: List[t]   => x.asInstanceOf[List[t]].map(visit[W, t](w, _))
    case _: Option[t] => x.asInstanceOf[Option[t]].map(visit[W, t](w, _))
    case _: Vector[t] => x.asInstanceOf[Vector[t]].map(visit[W, t](w, _))
    case _: (a, b) =>
      val (l, r) = x.asInstanceOf[(a, b)]
      (visit[W, a](w, l), visit[W, b](w, r))
    case _ =>
      summonFrom {
        case hook: Hook[W, T] => hook(w, x)
        case m: Mirror.Of[T]  => fields(w, x)(using m)
        case _                => x
      }
  ).asInstanceOf[T]

  /** rebuilds a node from its walked fields, or the case of a sum type */
  inline def fields[W, T](w: W, x: T)(using m: Mirror.Of[T]): T =
    node[W, T](w, x)(using m)

  // `x` is passed as `Any` because a cast to a singleton case does not inline
  private inline def node[W, T](w: W, x: Any)(using m: Mirror.Of[T]): T =
    inline m match
      case s: Mirror.SumOf[T] =>
        cases[W, T, s.MirroredElemTypes](w, x, s.ordinal(x.asInstanceOf[T]), 0)
      case p: Mirror.ProductOf[T] =>
        val elems =
          elemsOf[W, p.MirroredElemTypes](w, x.asInstanceOf[Product], 0)
        p.fromProduct(Tuple.fromArray(elems.toArray[Any]))

  private inline def cases[W, T, Ts <: Tuple](
    w: W,
    x: Any,
    ord: Int,
    inline i: Int,
  ): T = inline erasedValue[Ts] match
    case _: EmptyTuple => x.asInstanceOf[T]
    case _: (t *: ts) =>
      if (ord == i) alt[W, t](w, x).asInstanceOf[T]
      else cases[W, T, ts](w, x, ord, i + 1)

  private inline def alt[W, T](w: W, x: Any): T = summonFrom {
    case hook: Hook[W, T] => hook(w, x.asInstanceOf[T])
    case m: Mirror.Of[T]  => node[W, T](w, x)(using m)
  }

  private inline def elemsOf[W, Ts <: Tuple](
    w: W,
    x: Product,
    inline i: Int,
  ): List[Any] = inline erasedValue[Ts] match
    case _: EmptyTuple => Nil
    case _: (t *: ts) =>
      visit[W, t](w, x.productElement(i).asInstanceOf[t]) ::
      elemsOf[W, ts](w, x, i + 1)
}
