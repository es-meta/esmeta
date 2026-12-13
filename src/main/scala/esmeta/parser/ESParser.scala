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
      case src: SourceText =>
        if (src.isInserted) restoreLoc(ast, src)
        src.original
      case src => src.toString
    updateOriginText(ast, code)
    (ast, code)

  /** map the locations of an AST to the original text */
  private def restoreLoc(ast: Ast, src: SourceText): Unit =
    ast.loc = ast.loc.map { loc =>
      loc.copy(
        start = src.originalPos(loc.start.offset),
        end = src.originalPos(loc.end.offset),
      )
    }
    ast match
      case ast: Syntactic => ast.children.flatten.foreach(restoreLoc(_, src))
      case _              =>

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
    for (loc <- ast.loc) {
      loc.filename = Some(name)
    }
    ast match
      case ast: Syntactic => ast.children.map(_.map(updateFilename(_, name)))
      case _              =>

  def updateOriginText(ast: Ast, text: String): Unit =
    for (loc <- ast.loc) {
      loc.originText = Some(text)
    }
    ast match
      case ast: Syntactic => ast.children.map(_.map(updateOriginText(_, text)))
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
      case (Some((pos, rev)), Some(offset)) =>
        val revStr = rev.mkString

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
  private val doWhileCloseT: LAParser[String] = {
    val p = t(")")
    LAParser(
      follow =>
        Parser { rawIn =>
          val in = rawIn.asInstanceOf[EPackratReader[Char]]
          val c = ParseCase(p, follow, in.pos)
          val data = in.data
          data.cache.get(c) match {
            case Some(res) => res.asInstanceOf[ParseResult[String]]
            case None =>
              val res = recordDoWhileClose(p.parser(follow), in)
              data.cache += c -> res
              res
          }
        },
      p.first,
    )
  }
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

  // parser that supports automatic semicolon insertions
  //
  // The source text is read as a [[SourceText]], which records every inserted
  // semicolon instead of rewriting the text, so that the result can be mapped
  // back to the original text.
  override def parse[T](p: LAParser[T], in: Reader[Char]): ParseResult[T] = {
    val MAX_ADDITION = 100
    val init: Either[ParseResult[T], SourceText] =
      Right(SourceText(in.source.subSequence(in.offset, in.source.length).toString))
    (0 until MAX_ADDITION).foldLeft(init) {
      case (Right(src), _) =>
        val reader = EPackratReader(CharSequenceReader(src))
        p(emptyFirst, reader) match {
          case (f: Failure) =>
            insertSemicolon(reader, src) match {
              case Some(next) =>
                if (debug && keepLog) {
                  println("----------------------------------------")
                  println("result after inserting a semicolon:")
                  println()
                  printLines(next.toString)
                }
                Right(next)
              case None =>
                if (debug && keepLog) {
                  println("----------------------------------------")
                  println("cannot insert a semicolon")
                  println("----------------------------------------")
                }
                Left(f)
            }
          case r => Left(r)
        }
      case (res, _) => res
    } match {
      case Left(res) => res
      case _         => throw TooManySemicolonInsertion(MAX_ADDITION)
    }
  }

  // ECMAScript parsers
  type ESParser[+T] = List[Boolean] => LAParser[T]

  // memoization of parametric rules
  private def memo[T](f: ESParser[T]): ESParser[T] =
    cached(args => memo(f(args)))

  // resolve left recursions
  private type FLAParser[T] = LAParser[T => T]
  private def resolveLR[T <: Ast](
    f: LAParser[T],
    s: FLAParser[T],
  ): LAParser[T] = {
    lazy val p: FLAParser[T] = s ~ p ^^ {
      case b ~ f => (x: T) => f(b(x))
    } | MATCH ^^^ { (x: T) => x }
    f ~ p ^^ { case a ~ f => f(a) }
  }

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
