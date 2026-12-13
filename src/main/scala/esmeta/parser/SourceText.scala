package esmeta.parser

import esmeta.util.{Pos, ReadTracker}
import scala.util.parsing.input.{
  CharSequenceReader,
  OffsetPosition,
  Position,
  Reader,
}

/** ECMAScript source text with automatically inserted semicolons
  *
  * The parser reads this character sequence, in which every insertion is
  * visible, while the original text is kept untouched. Offsets in the view with
  * insertions are mapped back to the original text with `toOriginal`, so that
  * the locations of an AST point into the program as it was written.
  *
  * @param original
  *   the original text
  * @param insertions
  *   the inserted strings, each paired with the offset in the original text it
  *   is inserted at, in the order they appear in the view
  */
final class SourceText private (
  val original: String,
  val insertions: Vector[(Int, String)],
) extends CharSequence {

  /** whether any string is inserted */
  def isInserted: Boolean = insertions.nonEmpty

  /** the offsets in the view where insertions start */
  private val starts: Array[Int] =
    var shift = 0
    insertions.map {
      case (offset, str) =>
        val start = offset + shift
        shift += str.length
        start
    }.toArray

  /** the total length of the insertions before the i-th one */
  private val shifts: Array[Int] =
    insertions.scanLeft(0)(_ + _._2.length).toArray

  /** the index of the last insertion that starts at or before an offset in the
    * view, or -1 if there is none
    */
  private def lastStartedAt(offset: Int): Int =
    var (lo, hi) = (0, starts.length - 1)
    var res = -1
    while (lo <= hi)
      val mid = (lo + hi) >>> 1
      if (starts(mid) <= offset) { res = mid; lo = mid + 1 }
      else hi = mid - 1
    res

  /** the index of the insertion covering an offset in the view, if any */
  private def insertionAt(offset: Int): Option[Int] =
    val k = lastStartedAt(offset)
    Option.when(k >= 0 && offset < starts(k) + insertions(k)._2.length)(k)

  /** the offset in the original text that an offset in the view stands for
    *
    * An offset inside an inserted string stands for the place of the insertion.
    */
  def toOriginal(offset: Int): Int =
    if (!isInserted) offset
    else
      val k = lastStartedAt(offset)
      if (k >= 0 && offset < starts(k) + insertions(k)._2.length)
        insertions(k)._1
      else offset - shifts(k + 1)

  /** the position in the original text that an offset in the view stands for
    */
  def originalPos(offset: Int): Pos =
    val orig = toOriginal(offset)
    val pos = OffsetPosition(original, orig)
    Pos(pos.line, pos.column, orig)

  /** insert a string at an offset in the view */
  def insert(offset: Int, str: String): SourceText =
    val idx = starts.count(_ < offset)
    val entry = (toOriginal(offset), str)
    new SourceText(original, insertions.patch(idx, List(entry), 0))

  // ---------------------------------------------------------------------------
  // character sequence of the view
  // ---------------------------------------------------------------------------
  def length: Int = original.length + shifts.last

  def charAt(offset: Int): Char =
    if (!isInserted) original.charAt(offset)
    else
      insertionAt(offset) match
        case Some(k) => insertions(k)._2.charAt(offset - starts(k))
        case None =>
          original.charAt(offset - shifts(lastStartedAt(offset) + 1))

  def subSequence(start: Int, end: Int): CharSequence =
    if (!isInserted) original.substring(start, end)
    else
      val sb = new StringBuilder(end - start)
      for (i <- start until end) sb.append(charAt(i))
      sb.toString

  override def toString: String = subSequence(0, length).toString
}
object SourceText {

  /** source text without insertions */
  def apply(original: String): SourceText = new SourceText(original, Vector())
}

/** the source text being parsed, which tracks the furthest offset read
  *
  * Semicolons are inserted by replacing its text, so that the readers and the
  * memoized results of the parser stay valid up to the inserted semicolon.
  *
  * @param text
  *   the current source text
  */
final class TrackedSource(var text: SourceText)
  extends CharSequence
  with ReadTracker {

  /** the furthest offset read */
  var furthest: Int = -1

  def length: Int = text.length

  def charAt(offset: Int): Char =
    if (offset > furthest) furthest = offset
    text.charAt(offset)

  def subSequence(start: Int, end: Int): CharSequence =
    if (end - 1 > furthest) furthest = end - 1
    text.subSequence(start, end)

  override def toString: String = text.toString
}

/** a reader of a tracked source at an offset */
final class SourceReader(src: TrackedSource, override val offset: Int)
  extends Reader[Char] {
  override def source: CharSequence = src
  def first: Char =
    if (offset < src.length) src.charAt(offset) else CharSequenceReader.EofCh
  def rest: SourceReader =
    if (offset < src.length) SourceReader(src, offset + 1) else this
  def atEnd: Boolean = offset >= src.length
  def pos: SourcePos = SourcePos(src, offset)
  override def drop(n: Int): SourceReader = SourceReader(src, offset + n)
}

/** a position in a tracked source
  *
  * Its line and column are the ones in the original text, which stay the same
  * when a semicolon is inserted later, but positions are ordered by their
  * offsets, as an inserted semicolon is at the same place in the original text
  * as the character after it.
  */
final case class SourcePos(src: TrackedSource, offset: Int) extends Position {
  private def orig: Pos = src.text.originalPos(offset)
  def line: Int = orig.line
  def column: Int = orig.column
  protected def lineContents: String =
    val text = src.text.original
    val o = orig.offset
    val start = text.lastIndexWhere(c => c == '\n' || c == '\r', o - 1) + 1
    val end = text.indexWhere(c => c == '\n' || c == '\r', o) match
      case -1 => text.length
      case e  => e
    text.substring(start, end)
  override def equals(that: Any): Boolean = that match
    case that: SourcePos => (that.src eq src) && offset == that.offset
    case _               => false
  override def hashCode: Int = System.identityHashCode(src) * 31 + offset
  override def <(that: Position): Boolean = that match
    case that: SourcePos if that.src eq src => offset < that.offset
    case _                                  => super.<(that)
}

/** the characters of a text before an offset, in reverse order */
final class Reversed(text: CharSequence, end: Int) extends CharSequence {
  def length: Int = end
  def charAt(i: Int): Char = text.charAt(end - 1 - i)
  def subSequence(start: Int, until: Int): CharSequence =
    val sb = new StringBuilder(until - start)
    for (i <- start until until) sb.append(charAt(i))
    sb.toString
  override def toString: String = subSequence(0, end).toString
}
