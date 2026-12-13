package esmeta.es

import esmeta.ESMetaTest
import esmeta.parser.SourceText
import esmeta.util.{Loc, Pos}

/** source text with automatically inserted semicolons */
class SourceTextTinyTest extends ESTest {
  val name: String = "esSourceTextTest"

  // registration
  def init: Unit = {
    val original = "a\nb\r\nc"

    check("no insertion") {
      val src = SourceText(original)
      assert(!src.isInserted)
      assert(src.toString == original)
      assert((0 to original.length).forall(i => src.toOriginal(i) == i))
    }

    check("insertions") {
      // `a;\nb;\r\nc` with a final `\n;`
      val src = SourceText(original)
        .insert(1, ";")
        .insert(4, ";")
        .insert(8, "\n;")
      assert(src.toString == "a;\nb;\r\nc\n;")
      assert(src.length == original.length + 4)
      assert(src.subSequence(2, 6).toString == "\nb;\r")
      // the original text is kept untouched
      assert(src.original == original)
      // an offset inside an insertion stands for the place of the insertion
      assert(
        List(0, 1, 2, 3, 4, 5).map(src.toOriginal) == List(0, 1, 1, 2, 3, 3),
      )
      assert(List(8, 9, 10).map(src.toOriginal) == List(6, 6, 6))
      // positions are those of the original text
      assert(src.originalPos(6) == Pos(2, 3, 4))
      assert(src.originalPos(7) == Pos(3, 1, 5))
    }

    check("insertions in any order") {
      val forward = SourceText(original).insert(1, ";").insert(4, ";")
      val backward = SourceText(original).insert(3, ";").insert(1, ";")
      assert(forward.toString == backward.toString)
      assert(forward.insertions == backward.insertions)
    }

    check("parsing keeps the original text") {
      val code = "var f = function () { return 1 }\nf()"
      val (ast, text) = ESMetaTest.spec.scriptParser.fromWithCode(code)
      assert(text == code)
      // the inserted semicolons are not part of the source text
      assert(ast.toString(grammar = Some(ESMetaTest.grammar)) == code)
    }

    check("parsing reuses results after insertions") {
      // more insertions than the previous limit of 100
      val code = (0 until 55)
        .map(i => s"var x$i = f(x${i - 1}, [$i])\n  .g()\nx$i++")
        .mkString("\n")
      val parser = ESMetaTest.spec.esParser
      def parse(reuse: Boolean): (String, List[Option[Loc]]) =
        parser.reuseResults = reuse
        try
          val (ast, text) = parser("Script").fromWithCode(code)
          assert(text == code)
          (ast.toString(grammar = Some(ESMetaTest.grammar)), locs(ast))
        finally parser.reuseResults = true
      def locs(ast: Ast): List[Option[Loc]] = ast.loc :: (ast match
        case ast: Syntactic => ast.children.flatten.toList.flatMap(locs)
        case _              => Nil
      )
      assert(parse(reuse = true) == parse(reuse = false))
    }
  }

  init
}
