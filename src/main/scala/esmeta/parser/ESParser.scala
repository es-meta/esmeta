package esmeta.parser

import esmeta.LINE_SEP
import esmeta.error.*
import esmeta.es.*
import esmeta.spec.*
import esmeta.util.*
import esmeta.util.BaseUtils.*
import esmeta.util.SystemUtils.*
import scala.util.parsing.combinator.*
import scala.util.parsing.input.*
import scala.util.matching.Regex
import scala.annotation.tailrec
import scala.collection.mutable.ArrayBuffer

/** ECMAScript parser */
case class ESParser(
  val grammar: Grammar,
  val debug: Boolean = false,
) extends LAParsers {

  /** get a parser using its name with boolean arguments
    *
    * @param name
    *   a parser name
    * @param args
    *   boolean arguments
    */
  def apply(name: String, args: List[Boolean] = Nil): AstFrom =
    val parser = parsers(name)(args)
    new AstFrom {
      def fromFile(filename: String): Ast = fromFileWithCode(filename)._1
      def from(str: String): Ast = fromWithCode(str)._1
      def fromFileWithCode(filename: String): (Ast, String) =
        if (debug) println(debugWelcome)
        val (ast, code) = finish(parse(parser, fileReader(filename)))
        updateFilename(ast, filename)
        (ast, code)
      def fromWithCode(str: String): (Ast, String) =
        if (debug) println(debugWelcome)
        finish(parse(parser, str))
    }

  /** the AST of a parsing result with the original text it is parsed from
    *
    * The parser reads the text with the semicolons it inserted, so the
    * locations of the AST are mapped back to the original text, which is the
    * one that the AST keeps as its source text.
    */
  private def finish(res: ParseResult[Ast]): (Ast, String) =
    val ast = res.get
    val code = res.next.source match
      case src: TrackedSource =>
        if (src.text.isInserted) restoreLoc(ast, src.text)
        src.text.original
      case src => src.toString
    updateOriginText(ast, code)
    (ast, code)

  /** map the locations of an AST to the original text */
  private def restoreLoc(ast: Ast, src: SourceText): Unit =
    foreachNode(ast) { ast =>
      ast.loc = ast.loc.map { loc =>
        loc.copy(
          start = src.originalPos(loc.start.offset),
          end = src.originalPos(loc.end.offset),
        )
      }
    }

  // parsers
  lazy val parsers: Map[String, ESParser[Ast]] = (for {
    prod <- grammar.prods
  } yield {
    val name = prod.lhs.name
    val parser =
      if (prod.kind == ProductionKind.Syntactic)
        // TODO handle in a more general way for indirect left-recursion
        if (name == "CoalesceExpressionHead") handleLR
        else getParser(prod)
      else (args: List[Boolean]) => nt(name, lexers(name, 0 /* TODO args */ ))
    // `InputElementHashbangOrRegExp` is the goal symbol only for the first
    // token of a Script or a Module; other goals must keep rejecting `#!`.
    val goalParser =
      if (name == "Script" || name == "Module")
        (args: List[Boolean]) => hashbang ~> parser(args)
      else parser
    name -> goalParser
  }).toMap

  /** optional `HashbangComment`, matched before `Skip` so that anything in
    * front of `#!` fails
    */
  private lazy val hashbang: LAParser[String] = new LAParser(
    _ => opt(getLexer("HashbangComment", Nil)) ^^ { _.getOrElse("") },
    emptyFirst,
  )

  /** recursively update the filename in the location information of the AST */
  def updateFilename(ast: Ast, name: String): Unit =
    foreachNode(ast)(_.loc.foreach(_.filename = Some(name)))

  def updateOriginText(ast: Ast, text: String): Unit =
    foreachNode(ast)(_.loc.foreach(_.originText = Some(text)))

  // visit every node of an AST with a loop instead of a recursion, so that a
  // deep AST, such as the statement list of a long script, does not overflow
  // the stack
  private def foreachNode(ast: Ast)(f: Ast => Unit): Unit =
    var stack = List(ast)
    while (stack.nonEmpty)
      val cur = stack.head
      stack = stack.tail
      f(cur)
      cur match
        case cur: Syntactic => stack = cur.children.flatten.toList ++ stack
        case _              =>

  // ---------------------------------------------------------------------------
  // private helpers
  // ---------------------------------------------------------------------------
  // debugger welcome message
  val debugWelcome: String =
    """Please type command:
      |  - "j" or "jump" to the skip the current target
      |  - "q" or "quit" to quit the debugging mode
      |  - other commands to perform one step""".stripMargin
  //
  // create syntactic object
  private def syntactic(
    name: String,
    args: List[Boolean],
    idx: Int,
    children: Vector[Option[Ast]],
  ): Syntactic =
    val syn = Syntactic(name, args, idx, children)
    // set parent edge
    for { childOpt <- children }
      childOpt.foreach(_.parent = Some(syn))
    syn
  def withLoc(
    syn: Syntactic,
    astStart: Ast,
    astEnd: Ast,
  ): Syntactic = syn.setLoc(astStart `mergeLoc` astEnd)

  // get a parser
  private def getParser(prod: Production): ESParser[Ast] = memo(args =>
    locationed {
      val Production(lhs, _, _, rhsVec) = prod
      val Lhs(name, params) = lhs
      val argsSet = getArgs(params, args)

      val lrs = rhsVec.zipWithIndex
        .filter { case (r, _) => isLR(name, r) }
        .map { case (r, i) => getSubParsers(name, args, argsSet, i, r) }

      val nlrs = rhsVec.zipWithIndex
        .filter { case (r, _) => !isLR(name, r) }
        .map { case (r, i) => getParsers(name, args, argsSet, i, r) }

      if (lrs.isEmpty) log(nlrs.reduce(_ | _))(name)
      else
        log(resolveLR(locationed(nlrs.reduce(_ | _)), lrs.reduce(_ | _)))(name)
    },
  )

  // get a sub parser for direct left-recursive cases
  private def getSubParsers(
    name: String,
    args: List[Boolean],
    argsSet: Set[String],
    idx: Int,
    rhs: Rhs,
  ): FLAParser[Ast] =
    val pre: String = s"$name[$idx]: $name [*] "
    log(if (rhs.available(argsSet)) {
      val base: LAParser[List[Option[Ast]]] = MATCH ^^^ Nil
      rhs.symbols.drop(1).foldLeft(base)(appendParser(name, _, _, argsSet)) ^^ {
        cs => (base: Ast) =>
          val children = Some(base) :: cs.reverse
          withLoc(
            syntactic(name, args, idx, children.toVector),
            base,
            cs.flatten.headOption.getOrElse(base),
          )
      }
    } else MISMATCH)(s"$pre${rhs.symbols.drop(1).mkString(" ")}")

  // get parsers
  private def getParsers(
    name: String,
    args: List[Boolean],
    argsSet: Set[String],
    idx: Int,
    rhs: Rhs,
  ): LAParser[Ast] =
    val pre: String = s"$name[$idx]: [*] "
    log(if (rhs.available(argsSet)) {
      val base: LAParser[List[Option[Ast]]] = MATCH ^^^ Nil
      rhs.symbols.foldLeft(base)(appendParser(name, _, _, argsSet)) ^^ {
        case cs => syntactic(name, args, idx, cs.toVector.reverse)
      }
    } else MISMATCH)(s"$pre$rhs$LINE_SEP")

  // append a parser
  private def appendParser(
    name: String,
    prev: LAParser[List[Option[Ast]]],
    symbol: Symbol,
    argsSet: Set[String],
    optional: Boolean = false,
  ): LAParser[List[Option[Ast]]] = symbol match
    case Terminal(")") if name == "DoWhileStatement" => prev <~ doWhileCloseT
    case Terminal(term) =>
      if (optional) prev <~ opt(t(term))
      else prev <~ t(term)
    case symbol: NtBase =>
      lazy val parser = symbol match
        case Nonterminal(name, args) =>
          if (lexNames contains name) nt(name, lexers(name, 0 /* TODO args */ ))
          else parsers(name)(toBools(argsSet, args))
        case ButNot(base, cases) =>
          val name = s"$base \\ ${cases.mkString("(", ", ", ")")}"
          nt(name, getSymbolParser(symbol, argsSet))
        case ButOnlyIf(base, methodName, cond) => ???
      if (optional) prev ~ opt(parser) ^^ { case l ~ s => s :: l }
      else prev ~ parser ^^ { case l ~ s => Some(s) :: l }
    case Optional(symbol) => appendParser(name, prev, symbol, argsSet, true)
    case Lookahead(contains, cases) =>
      lazy val parser = cases
        .map(
          _.map(_ match {
            case Terminal(t) if t.matches("[a-z]+") => keyword(t)
            case symbol => getSymbolParser(symbol, argsSet)
          }).reduce(_ %% _),
        )
        .reduce(_ | _)
      lazy val lookahead = ntl(symbol.toString, parser)
      prev <~ (if (contains) +lookahead else -lookahead)
    case Empty            => prev
    case NoLineTerminator => prev <~ noLineTerminator
    case _                => throw UnexpectedSymbol(symbol)

  // a terminal lexer
  protected val TERMINAL: EPackratParser[String] =
    val ts = (for {
      prod <- grammar.prods
      if prod.kind == ProductionKind.Syntactic
      rhs <- prod.rhsVec
      t <- rhs.symbols.collect { case Terminal(t) => t }
    } yield t).toSet
    // XXX `x ?.1 : y` is `x ? .1 : y` but not `x ?. 1 : y`
    val trie = Trie(ts - "?.")
    def aux(
      trie: Trie,
      in: Input,
      prevRes: ParseResult[String],
      cur: String = "",
    ): ParseResult[String] =
      val res = if (trie.exist) Success(cur, in) else prevRes
      if (!in.atEnd && trie.children.contains(in.first))
        aux(
          trie.children(in.first),
          in.rest,
          res,
          cur + in.first,
        )
      else res
    val parser = Parser { in => aux(trie, in, Failure("", in)) }
    // XXX `x ?.1 : y` is `x ? .1 : y` but not `x ?. 1 : y`
    ("?." <~ not("\\d".r)) ||| parser

  // automatic semicolon insertion
  private def insertSemicolon(
    reader: EPackratReader[Char],
    src: SourceText,
  ): Option[SourceText] = {
    (reader.data.rightmostFailedPos, reader.data.rightmostFailedOffset) match {
      case (Some((pos, _)), Some(offset)) =>
        // the text before the offending token, read backward
        val revStr = Reversed(src, offset min src.length)

        // Interactive debugging for semicolon insertion
        if (debug && keepLog) {
          println(s"----------------------------------------")
          println(s"trying to insert a semicolon")
          println(s"at line: ${pos.line - 1}, column: ${pos.column - 1}:")
          println()
          printLines(src.toString)
          stop(s"""----------------------------------------
                  |Please type command:
                  | - "q" or "quit" to quit the debugging mode
                  | - other commands to parse again after inserting a semicolon
                  |----------------------------------------
                  |parser> """.stripMargin) match {
            case "q" | "quit" => keepLog = false
            case _            => keepLog = true
          }
        }

        // insert a semicolon right before the offending token
        lazy val insert = Some(src.insert(offset, ";"))

        // 2. The end of the input stream of tokens is encountered
        //
        // The semicolon goes on a line of its own, so that it is not swallowed
        // by a single-line comment at the end of the source text.
        if (offset >= src.length) return Some(src.insert(src.length, "\n;"))

        val curChar = src.charAt(offset)

        // A. Additional Rules
        // A semicolon is never inserted automatically if the semicolon
        // would then be parsed as an empty statement or if that semicolon
        // would become one of the two semicolons in the header of a for statement
        // TODO
        if (curChar == ';') return None

        // 1-1. The offending token is separated from the previous token
        //      by at least one LineTerminator
        if (!parse(strNoLineTerminator, revStr).successful) return insert

        // 1-2. The offending token is '}'
        if (curChar == '}') return insert

        // 1-3. The previous token is ')' and the inserted semicolon would then be
        //      parsed as the terminating semicolon of a do-while statement (13.7.2).
        reader.data.rightmostDoWhileClose match {
          case Some(doWhilePos) if doWhilePos == pos => return insert
          case _                                     =>
        }

        // 3. the restricted token is separated from the previous token
        //    by at least one LineTerminator, then a semicolon is automatically
        //    inserted before the restricted token.
        // TODO

        None
      case _ => None
    }
  }

  // print the lines of a source text with their indices
  private def printLines(str: String): Unit =
    str
      .replace("\r\n", "\n")
      .split(Array('\n', '\r'))
      .zipWithIndex
      .foreach { case (x, i) => println(f"$i%4d: $x") }

  // keyword parser that does not match a prefix of an identifier, using the
  // `IdentifierPart` lexer extracted from the specification
  private lazy val identifierPart = lexers(("IdentifierPart", 0))
  private def keyword(t: String): Parser[String] = Parser { in =>
    (t <~ not(identifierPart))(in) match
      // fail at the start of the keyword for correct ASI
      case Failure(msg, _) => Failure(msg, in)
      case res             => res
  }

  // terminal parsers
  private val t = cached[String, LAParser[String]] {
    case t =>
      log(
        LAParser(
          follow => {
            Skip ~> {
              if (t.matches("[a-z]+")) keyword(t)
              else t
            } <~ +follow.parser
          },
          FirstTerms() + t,
        ),
      )(t)
  }
  private val doWhileCloseT: LAParser[String] =
    memoBy(t(")"))(recordDoWhileClose(_, _))
  private val nt = cached[(String, Lexer), LAParser[Lexical]] {
    case (name, nt) =>
      log(
        locationed(
          LAParser(
            follow =>
              (Skip ~> nt <~ +follow.parser) ^^ { case s => Lexical(name, s) },
            FirstTerms() + (name -> nt),
          ),
        ),
      )(name)
  }
  private val ntl = cached[(String, Lexer), LAParser[Lexical]] {
    case (name, nt) =>
      log(
        locationed(
          LAParser(
            follow => (Skip ~> nt) ^^ { case s => Lexical("", s) },
            FirstTerms(),
          ),
        ),
      )(name)
  }

  /** whether to reuse the results of the last parse after inserting a
    * semicolon, which is turned off only to check the reuse
    */
  var reuseResults: Boolean = true

  // parser that supports automatic semicolon insertions
  //
  // The source text is read as a [[SourceText]], which records every inserted
  // semicolon instead of rewriting the text, so that the result can be mapped
  // back to the original text.
  //
  // After a semicolon is inserted, the text is parsed again, but the memoized
  // results that read nothing past the insertion are kept, as the text is the
  // same up to there. The text is read through a [[TrackedSource]], which
  // keeps the readers and positions in those results valid and tells how far
  // each result read.
  override def parse[T](p: LAParser[T], in: Reader[Char]): ParseResult[T] = {
    val src = TrackedSource(
      SourceText(in.source.subSequence(in.offset, in.source.length).toString),
    )
    // a bound on the insertions to stop a parse that keeps failing, as a
    // valid program needs at most one before each character and one at the end
    val maxAddition = src.length + 1
    val reader = EPackratReader(SourceReader(src, 0))
    val data = reader.data

    // forget the results that read past an offset, or all of them
    var lastBound = -1
    def reset(bound: Option[Int]): Unit =
      val b = bound.filter(_ => reuseResults).getOrElse(-1)
      val all = b < lastBound
      forget(reader, b, all)
      val keys = if (all) data.cache.keySet else data.fresh
      data.cache --= keys.filter(data.cache.get(_).exists(_.ext > b))
      data.fresh = Nil
      if (all) data.checkpoints = Map()
      else data.freshCheckpoints.foreach(_.keepUpTo(b))
      data.freshCheckpoints = Nil
      data.rightmostFailedPos = None
      data.rightmostFailedOffset = None
      data.rightmostDoWhileClose = None
      lastBound = b

    @tailrec
    def aux(last: Option[Int], count: Int): ParseResult[T] =
      p(emptyFirst, reader) match
        // the failures in the results kept are not recorded again, so the
        // text is parsed from scratch if the rightmost failure is not after
        // the last insertion
        case f: Failure
            if last.exists(offset =>
              data.rightmostFailedOffset.forall(_ < offset),
            ) =>
          reset(None)
          aux(None, count)
        case f: Failure =>
          insertSemicolon(reader, src.text) match
            case Some(next) =>
              if (count >= maxAddition)
                throw TooManySemicolonInsertion(maxAddition)
              if (debug && keepLog) {
                println("----------------------------------------")
                println("result after inserting a semicolon:")
                println()
                printLines(next.toString)
              }
              val offset =
                data.rightmostFailedOffset.fold(src.length)(_ min src.length)
              src.text = next
              // a result reading the character right before the insertion may
              // have seen the end of the text if it is inserted at the end
              reset(Some(offset - 2))
              aux(Some(offset), count + 1)
            case None =>
              if (debug && keepLog) {
                println("----------------------------------------")
                println("cannot insert a semicolon")
                println("----------------------------------------")
              }
              f
        case r => r

    aux(None, 0)
  }

  // ECMAScript parsers
  type ESParser[+T] = List[Boolean] => LAParser[T]

  // memoization of parametric rules
  private def memo[T](f: ESParser[T]): ESParser[T] =
    cached(args => memo(f(args)))

  // resolve left recursions
  //
  // It behaves as `f ~ p` with `p = s ~ p | MATCH`, calling the same parsers
  // in the same order, but with a loop instead of a recursion, so that a long
  // list, such as the statements of a long script, does not overflow the
  // stack.
  //
  // The results after each item are kept in a checkpoint, so that the list is
  // resumed after the last item that read nothing past an inserted semicolon,
  // instead of going through all the items again.
  private type FLAParser[T] = LAParser[T => T]
  private val CHECKPOINT_SIZE = 8
  private def resolveLR[T <: Ast](
    f: LAParser[T],
    s: FLAParser[T],
  ): LAParser[T] =
    val rest = (s.first ~ emptyFirst) + emptyFirst
    val id = new Object
    LAParser(
      follow => {
        val head = f.parser(rest ~ follow)
        val item = s.parser(rest ~ follow)
        val end = MATCH.parser(follow)
        Parser { rawIn =>
          val in = rawIn.asInstanceOf[EPackratReader[Char]]
          val data = in.data
          val key = (id, follow, in.pos)
          // a checkpoint is kept only for a long list, as a short one is
          // parsed again quickly
          var kept = data.checkpoints.contains(key)
          val cp = data.checkpoints.getOrElse(key, Checkpoint())
          def keep(res: ParseResult[T], ext: Int): Unit =
            cp.add((res.get, res.next), ext)
            if (!kept && cp.size >= CHECKPOINT_SIZE)
              kept = true
              data.checkpoints += key -> cp
            if (kept && !cp.fresh)
              cp.fresh = true
              data.freshCheckpoints ::= cp
          // the results kept are read again
          touch(in, cp.ext)
          val first =
            if (cp.items.nonEmpty) None
            else
              val (res, ext) = tracked(in)(head(in))
              if (res.successful) keep(res, ext)
              Some(res)
          first match
            case Some(ns: NoSuccess) => ns
            case _ =>
              val items = cp.items.asInstanceOf[ArrayBuffer[(T, Input)]]
              var (acc, cur) = items.last
              var (res, ext) = tracked(cur)(item(cur))
              while (res.successful)
                acc = res.get(acc)
                cur = res.next
                keep(Success(acc, cur), ext)
                val (r, e) = tracked(cur)(item(cur))
                res = r; ext = e
              res match
                case err: Error      => err
                case fail: NoSuccess => endItems(items, fail, end)
                case _               => ???
        }
      },
      f.first ~ rest,
    )

  // end a list at the last place where what follows it is found, after as
  // many items as possible
  private def endItems[T](
    items: ArrayBuffer[(T, Input)],
    fail: NoSuccess,
    end: Parser[String],
  ): ParseResult[T] =
    var k = items.length - 1
    var res: ParseResult[T] = fail
    while (k >= 0 && !res.successful)
      val (acc, at) = items(k)
      end(at) match
        case Success(_, next) => res = Success(acc, next)
        case ns: NoSuccess =>
          res = res.append(ns)
          // an error is not backtracked
          if (res.isInstanceOf[Error]) k = 0
      k -= 1
    res

  // record right-most field positions
  protected def record[T](
    parser: Parser[T],
    in: EPackratReader[Char],
  ): ParseResult[T] = {
    val data = in.data
    val res = parser(in)
    (res, data.rightmostFailedPos) match {
      case (f @ Failure(_, cur: EPackratReader[_]), Some((origPos, _)))
          if origPos < cur.pos =>
        data.rightmostFailedPos = Some((cur.pos, cur.rev))
        data.rightmostFailedOffset = Some(cur.offset)
      case (f @ Failure(_, cur: EPackratReader[_]), None) =>
        data.rightmostFailedPos = Some((cur.pos, cur.rev))
        data.rightmostFailedOffset = Some(cur.offset)
      case _ =>
    }
    res
  }

  // record right-most do-while close token positions
  protected def recordDoWhileClose[T](
    parser: Parser[T],
    in: EPackratReader[Char],
  ): ParseResult[T] = {
    val data = in.data
    val res = parser(in)
    (res, data.rightmostDoWhileClose) match {
      case (f @ Failure(_, cur: EPackratReader[_]), Some(origPos))
          if origPos < cur.pos =>
        data.rightmostDoWhileClose = Some(cur.pos)
      case (f @ Failure(_, cur: EPackratReader[_]), None) =>
        data.rightmostDoWhileClose = Some(cur.pos)
      case _ =>
    }
    res
  }

  // no LineTerminator parser
  lazy val noLineTerminator: LAParser[String] = log(
    LAParser(
      follow => strNoLineTerminator,
      FirstTerms(nts = Map("noLineTerminator" -> strNoLineTerminator)),
    ),
  )("noLineTerminator")

  // get fixed length arguments
  private def getArgsN(
    name: String,
    args: List[Boolean],
    n: Int,
  ): List[Boolean] = {
    if (args.length == n) args
    else throw WrongNumberOfParserParams(name, args)
  }

  // check whether it is a left-recursive production
  private def isLR(name: String, rhs: Rhs): Boolean = (for {
    symbol <- rhs.symbols.headOption
    nt <- symbol.getNt
  } yield nt.name == name).getOrElse(false)

  // TODO more general rule
  // handle indirect left-recursive case
  private def handleLR: ESParser[Ast] = memo(args => {
    log(
      locationed(
        resolveLR(
          log(locationed(MATCH ~ parsers("BitwiseORExpression")(args) ^^ {
            case _ ~ x0 =>
              syntactic("CoalesceExpressionHead", args, 1, Vector(Some(x0)))
          }))("CoalesceExpressionHead1"),
          log(
            (MATCH <~ t("??")) ~ parsers("BitwiseORExpression")(args) ^^ {
              case _ ~ x0 => (
                (x: Ast) =>
                  val expr = withLoc(
                    syntactic(
                      "CoalesceExpression",
                      args,
                      0,
                      Vector(Some(x), Some(x0)),
                    ),
                    x,
                    x0,
                  )
                  withLoc(
                    syntactic(
                      "CoalesceExpressionHead",
                      args,
                      0,
                      Vector(Some(expr)),
                    ),
                    expr,
                    expr,
                  ),
              )
            },
          )("CoalesceExpressionHead0"),
        ),
      ),
    )("CoalesceExpressionHead")
  })
}
