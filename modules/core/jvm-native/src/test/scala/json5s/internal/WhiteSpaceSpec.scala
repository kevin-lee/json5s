package json5s.internal

import hedgehog.*
import hedgehog.runner.*
import json5s.MaxDepth
import json5s.internal.SimpleReader.Failure

import java.nio.charset.StandardCharsets.UTF_8

object WhiteSpaceSpec extends Properties {

  override def tests: List[Test] = List(
    property("white space of JSON", testSpace(DocumentGens.space, Rules.json)),
    property("white space of JSON in JSON5", testSpace(DocumentGens.space, Rules.json5)),
    property("white space and comments of JSON5", testSpace(DocumentGens.json5Space, Rules.json5)),
    example("0 to 100 spaces after each kind of white space", testIndentation),
    example("every character", testCharacters),
    example("each white space character at each place of a document", testPlaces),
    example("comments of each length, at each place of a word", testComments),
    example("each end of a line comment", testLineEnds),
    example("a comment without an end", testUnfinished),
    example("a slash without a comment", testSlash),
    example("JSON has no comments", testNoComments),
    example("100,000 comments need no stack", testManyComments),
    example("the scans stop at the first special byte, at every place", testScans),
  )

  /** Skips white space. The result is the place after it. */
  private def skip(text: String, rules: Rules): Either[Failure, Int] = {
    val reader = new Reader
    val input  = text.getBytes(UTF_8)
    // the buffer keeps bytes of an older text, and a scan must not reach them
    val old    = Array.fill[Byte](input.length + 100)('*')
    reader.load(old, 0, old.length, rules, MaxDepth(1))
    reader.load(input, 0, input.length, rules, MaxDepth(1))
    try {
      reader.skipSpace()
      Right(reader.position)
    } catch {
      case failure: ReadFailure => Left(Failure(failure.position, failure.getMessage))
    }
  }

  private def length(text: String): Int = text.getBytes(UTF_8).length

  /** All of `space` is white space, and the reader stops after it. */
  private def isSpace(space: String, rules: Rules): Result =
    Result
      .all(
        List("", "1", "\"", "\u0000", "€").map(next => skip(space + next, rules) ==== Right(length(space)))
      )
      .log(space)

  private def testSpace(gen: Gen[String], rules: Rules): Property =
    for {
      space <- gen.list(Range.linear(0, 10)).map(_.mkString).log("space")
    } yield isSpace(space, rules)

  def testIndentation: Result =
    Result.all(
      for {
        before <- List("", "\n", "\t", "\r\n", " \n", "\n\n", "\u00a0")
        count  <- List.range(0, 101)
        after  <- List("", "\n")
        rules  <- if (before == "\u00a0") List(Rules.json5) else List(Rules.json, Rules.json5)
      } yield isSpace(before + " " * count + after, rules)
    )

  def testCharacters: Result = {
    val json  = " \t\n\r".toSet
    val json5 = json ++ SimpleDocumentReader.SpaceOfJson5
    val wrong = for {
      c              <- (0 to 0xffff).map(_.toChar)
      if !Character.isSurrogate(c) && c != '/'
      (rules, known) <- List(Rules.json -> json, Rules.json5 -> json5)
      end = if (known(c)) length(c.toString) else 0
      if skip(s"${c}1", rules) != Right(end) || skip(c.toString, rules) != Right(end)
    } yield (c.toInt, rules)
    wrong.toList ==== Nil
  }

  def testPlaces: Result = {
    val expected = Tree.Arr(List(Tree.Obj(List("a" -> Tree.number(1), "b" -> Tree.Arr(Nil))), Tree.Obj(Nil), Tree.Null))
    val pieces   = List("[", "{", "\"a\"", ":", "1", ",", "\"b\"", ":", "[", "]", "}", ",", "{", "}", ",", "null", "]")
    val json     = List(" ", "\n", "\t", "\r", "\n      ")
    Result.all(
      for {
        space <- json ++ SimpleDocumentReader.SpaceOfJson5.map(_.toString) ++ List("/* */", "//\n")
        rules <- if (json.contains(space)) List(Rules.json, Rules.json5) else List(Rules.json5)
        place <- List.range(0, pieces.length + 1)
      } yield {
        val reader = new Reader
        val input  = (pieces.take(place).mkString + space + pieces.drop(place).mkString).getBytes(UTF_8)
        reader.load(input, 0, input.length, rules, MaxDepth(9))
        reader.skipSpace()
        val tree   = Tree.read(reader, rules)
        reader.readEnd()
        tree ==== expected
      }
    )
  }

  def testComments: Result =
    Result.all(
      for {
        before <- List.range(0, 9)
        count  <- List.range(0, 41)
        filler <- List("a", "*", "\u2027", "\u0000")
      } yield Result.all(
        List(
          isSpace(s"${" " * before}/*${filler * count}*/", Rules.json5),
          isSpace(s"${" " * before}//${filler * count}\n", Rules.json5),
          skip(s"${" " * before}//${filler * count}", Rules.json5) ==== Right(
            length(s"${" " * before}//${filler * count}")
          ),
        )
      )
    )

  def testLineEnds: Result =
    Result.all(
      List("\n", "\r", "\u2028", "\u2029").map(end => isSpace(s"// a$end", Rules.json5)) ++
        // the rest is part of the comment
        List("\u000b", "\f", "\u0085", "\u2027", "\u202a", "\u00a8", "*/", "\\\\").map(text =>
          (skip(s"// a${text}1", Rules.json5) ==== Right(length(s"// a${text}1"))).log(text)
        )
    )

  def testUnfinished: Result =
    Result.all(
      for {
        text <-
          List("/*", "/* a", "/**", "/*/", "/* * /", "/* \n", s"/*${"a" * 30}*", "/*\u0000", "/*\u0000*", " /**/ /*")
      } yield (skip(text, Rules.json5) ==== Left(Failure(length(text), "expected the end of the comment"))).log(text)
    )

  def testSlash: Result =
    Result.all(
      List("/", "/ /", "/1", "/ *", " /", "/\u0000", "/**//").map(text =>
        (skip(text, Rules.json5) ==== Left(Failure(slash(text), "expected a comment"))).log(text)
      )
    )

  private def slash(text: String): Int = if (text.startsWith("/**/")) 4 else text.indexOf("/")

  def testNoComments: Result =
    Result.all(List("/**/", "//\n", "/").map(text => skip(s" $text", Rules.json) ==== Right(1)))

  def testManyComments: Result =
    isSpace("/**/" * 100000 + "//\n" * 100000 + "\u00a0" * 100000, Rules.json5)

  /** A scan that stops too early can give the right result, only slower. So this test needs the place. */
  def testScans: Result =
    Result.all(
      for {
        from   <- List.range(0, 9)
        length <- List.range(0, 41)
        before = Array.fill[Byte](from)('*') ++ Array.fill[Byte](length)(' ')
      } yield Result.all(
        List(
          WhiteSpace.endOfJson(before ++ Array.fill[Byte](40)('a'), from) ==== from + length,
          WhiteSpace.endOfLinePart(before ++ Array.fill[Byte](40)('\n'), from) ==== from + length,
          WhiteSpace.nextStar(before ++ Array.fill[Byte](40)('*'), from) ==== from + length,
        )
      )
    )

}
