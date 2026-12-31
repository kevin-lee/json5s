package json5s.internal

import hedgehog.*
import hedgehog.runner.*
import json5s.MaxDepth
import json5s.internal.SimpleReader.{Failure, Success}
import json5s.internal.StringGens.{Piece, Text}

import java.nio.ByteBuffer
import java.nio.charset.CodingErrorAction
import java.nio.charset.StandardCharsets.UTF_8
import scala.util.Try

object ReadStringSpec extends Properties {

  private val bothRules: List[Rules] = List(Rules.json, Rules.json5)

  override def tests: List[Test] = List(
    property("ASCII", testText(StringGens.ascii)),
    property("characters of 2 bytes", testText(StringGens.twoBytes)),
    property("Korean", testText(StringGens.korean)),
    property("characters of 3 bytes", testText(StringGens.threeBytes)),
    property("emoji", testText(StringGens.emoji)),
    property("escapes", testText(StringGens.escape)),
    property("mixed text", testText(StringGens.mixed)),
    property("JSON5 escapes", testJson5Text(StringGens.json5Escape)),
    property("mixed JSON5 text", testJson5Text(StringGens.json5Mixed)),
    example("every length from 0 to 100, for each kind of text", testLengths),
    example("one special piece at every place of a text", testPlaces),
    example("the scans stop at the first special byte, at every place", testScans),
    example("every code point", testCodePoints),
    example("every \\u escape, also half surrogate pairs", testUnicodeEscapes),
    example("every byte after a backslash", testBackslash),
    example("every raw control character at every place of a word", testControlCharacters),
    example("the other quote is a normal character", testOtherQuote),
    example("JSON has no single quotes", testNoSingleQuotes),
    example("every combination of bytes that can start or break a UTF-8 character", testMalformed),
    example("malformed UTF-8 at every place", testMalformedPlaces),
    example("U+FFFD in the input is a normal character", testReplacementCharacter),
    example("malformed UTF-8 next to an escape for half of a surrogate pair", testMalformedNextToSurrogate),
    property("a text that stops at every place", testStops),
    example("each kind of text that stops at every place", testStopsExamples),
    property("random bytes", testRandomBytes),
    property("strings one after the other, in a part of an array", testSequence),
    property("a reader works after a failure and with another input", testReuse),
    example("a failure has no stack trace", testNoStackTrace),
    example("the simple reader accepts the same UTF-8 as the Java library", testSimpleReader),
  )

  /** Reads a string with a new reader. The result has the same form as the one of [[SimpleReader]]. */
  private def read(input: Array[Byte], from: Int, until: Int, rules: Rules): Either[Failure, Success] =
    readWith(new Reader, input, from, until, rules)

  private def readWith(
    reader: Reader,
    input: Array[Byte],
    from: Int,
    until: Int,
    rules: Rules,
  ): Either[Failure, Success] = {
    reader.load(input, from, until, rules, MaxDepth(128))
    readNext(reader)
  }

  private def readNext(reader: Reader): Either[Failure, Success] =
    try {
      val value = reader.readString()
      Right(Success(value, reader.position))
    } catch {
      case failure: ReadFailure => Left(Failure(failure.position, failure.getMessage))
    }

  private def quoted(text: String, quote: Char): Array[Byte] =
    s"${quote.toString}$text${quote.toString}".getBytes(UTF_8)

  private def show(input: Array[Byte]): String = input.map(byte => "%02x".format(byte & 0xff)).mkString(" ")

  /** Compares with the simple reader. It returns the first difference only, so that a loop over many cases stays fast. */
  private def firstDifference(cases: Iterator[(Array[Byte], Rules)]): Result = {
    val reader = new Reader
    cases
      .map {
        case (input, rules) =>
          (
            input,
            rules,
            readWith(reader, input, 0, input.length, rules),
            SimpleReader.read(input, 0, input.length, rules),
          )
      }
      .collectFirst {
        case (input, rules, actual, expected) if actual != expected =>
          (actual ==== expected).log(s"${rules.toString}: ${show(input)}")
      }
      .getOrElse(Result.success)
  }

  private def check(text: Text, quote: Char, rules: Rules): Result = {
    val input    = quoted(text.source, quote)
    val expected = Right(Success(text.value, input.length))
    Result.all(
      List(
        read(input, 0, input.length, rules) ==== expected,
        SimpleReader.read(input, 0, input.length, rules) ==== expected,
      )
    )
  }

  private def testText(piece: Gen[Piece]): Property =
    for {
      text <- StringGens.text(piece).log("text")
    } yield Result.all(
      List(
        check(text, '"', Rules.json),
        check(text, '"', Rules.json5),
        check(text, '\'', Rules.json5),
      )
    )

  private def testJson5Text(piece: Gen[Piece]): Property =
    for {
      text <- StringGens.text(piece).log("text")
    } yield check(text, '"', Rules.json5).and(check(text, '\'', Rules.json5))

  /** One piece of each kind. The piece of JSON5 is not valid in JSON. */
  private val jsonPieces: List[Piece]  = List(
    Piece("a", "a"),
    Piece("é", "é"),
    Piece("한", "한"),
    Piece("😀", "😀"),
    Piece("\\n", "\n"),
    Piece("\\ud83d", "\ud83d"),
    Piece("\\u00e9", "é"),
  )
  private val json5Pieces: List[Piece] =
    List(
      Piece("\\x41", "A"),
      Piece("\\'", "'"),
      Piece("\\\n", ""),
      Piece("\\\r\n", ""),
      Piece("\\\u2028", ""),
      Piece("\\한", "한"),
      Piece("\t", "\t"),
    )

  def testLengths: Result =
    Result.all(
      for {
        length         <- List.range(0, 101)
        (pieces, rule) <- List(jsonPieces -> Rules.json, (jsonPieces ++ json5Pieces) -> Rules.json5)
        piece          <- pieces
        quote          <- if (rule == Rules.json) List('"') else List('"', '\'')
      } yield check(Text(List.fill(length)(piece)), quote, rule)
    )

  def testPlaces: Result =
    Result.all(
      for {
        before <- List.range(0, 41)
        after  <- List(0, 1, 7, 8, 20)
        piece  <- jsonPieces ++ json5Pieces
        quote  <- List('"', '\'')
        ascii = Piece("x", "x")
      } yield check(Text(List.fill(before)(ascii) ++ List(piece) ++ List.fill(after)(ascii)), quote, Rules.json5)
    )

  /** A scan that stops too early does not change a string, but it makes the reader slow. So this test needs the place. */
  def testScans: Result =
    Result.all(
      for {
        from    <- List.range(0, 9)
        length  <- List.range(0, 101)
        special <- List[Byte]('"', '\'', '\\', '\n', 0x80.toByte)
      } yield {
        val start  = InputBuffer.Start + from
        val buffer = new InputBuffer
        val text   = Array.fill[Byte](from + length)('a') ++ Array[Byte](special, 'b', '"', '\'')
        buffer.load(text, 0, text.length)
        val end    = start + length
        Result.all(
          List(
            Reader.endOfPlainDoubleQuotes(buffer.bytes, start) ==== (if (special == '\''.toByte) end + 2 else end),
            Reader.endOfPlainSingleQuotes(buffer.bytes, start) ==== (if (special == '"'.toByte) end + 3 else end),
          )
        )
      }
    )

  def testCodePoints: Result =
    Result.all(
      List
        .range(1, 0x110000)
        .filterNot(c => (c >= 0xd800 && c <= 0xdfff) || c < 0x20 || c == '"' || c == '\\')
        .grouped(1000)
        .toList
        .map { codePoints =>
          val text  = new String(codePoints.toArray, 0, codePoints.length)
          val input = quoted(text, '"')
          Result
            .assert(read(input, 0, input.length, Rules.json) == Right(Success(text, input.length)))
            .log(s"from U+${codePoints.headOption.fold("")(_.toHexString)}")
        }
    )

  def testUnicodeEscapes: Result =
    Result.all(
      List.range(0, 0x10000).grouped(256).toList.map { values =>
        check(Text(values.map(value => Piece("\\u%04x".format(value), value.toChar.toString))), '"', Rules.json)
      }
    )

  def testBackslash: Result =
    firstDifference(
      for {
        byte  <- Iterator.range(0, 256)
        rules <- bothRules.iterator
        rest  <- Iterator("", "0", "00", "0000", "x", "\n", "a\u00e9")
        start <- Iterator("\"\\", "\"1234567\\", "\"한\\", "'\\")
      } yield (start.getBytes(UTF_8) ++ Array(byte.toByte) ++ s"$rest${start.take(1)}".getBytes(UTF_8), rules)
    )

  def testControlCharacters: Result =
    Result.all(
      for {
        byte   <- List.range(0, 32)
        before <- List.range(0, 17)
        rules  <- bothRules
        text  = "x" * before
        input = quoted(s"$text${byte.toChar.toString}y", '"')
      } yield read(input, 0, input.length, rules) ==== (
        if (rules == Rules.json)
          Left(Failure(before + 1, "expected an escape in place of a control character"))
        else if (byte == '\n'.toInt || byte == '\r'.toInt)
          Left(Failure(before + 1, "expected an escape in place of a line end"))
        else Right(Success(s"$text${byte.toChar.toString}y", input.length))
      )
    )

  def testOtherQuote: Result =
    Result.all(
      for {
        before         <- List.range(0, 17)
        (quote, other) <- List('"' -> '\'', '\'' -> '"')
        rules          <- if (quote == '"') bothRules else List(Rules.json5)
        text = s"${"x" * before}${other.toString}é${other.toString}"
      } yield check(Text(List(Piece(text, text))), quote, rules)
    )

  def testNoSingleQuotes: Result =
    Result.all(
      List(
        read("'a'".getBytes(UTF_8), 0, 3, Rules.json) ==== Left(Failure(0, "expected a string")),
        read("a".getBytes(UTF_8), 0, 1, Rules.json5) ==== Left(Failure(0, "expected a string")),
        read(Array.empty, 0, 0, Rules.json5) ==== Left(Failure(0, "expected a string")),
      )
    )

  /** The first and the last byte of each range in the UTF-8 table of the Unicode standard, and their neighbours. */
  private val utf8Edges: List[Int] =
    List(0x22, 0x41, 0x7f, 0x80, 0x8f, 0x90, 0x9f, 0xa0, 0xbf, 0xc0, 0xc1, 0xc2, 0xdf, 0xe0, 0xe1, 0xec, 0xed, 0xee,
      0xef, 0xf0, 0xf1, 0xf3, 0xf4, 0xf5, 0xf7, 0xf8, 0xff)

  private def fourBytes: Iterator[Array[Byte]] =
    for {
      a <- utf8Edges.iterator
      b <- utf8Edges.iterator
      c <- utf8Edges.iterator
      d <- utf8Edges.iterator
    } yield Array(a.toByte, b.toByte, c.toByte, d.toByte)

  def testMalformed: Result =
    firstDifference(
      fourBytes.map(bytes => (Array('"'.toByte) ++ bytes ++ "한글\"".getBytes(UTF_8), Rules.json))
    )

  private val malformed: List[(String, List[Int])] = List(
    "a byte from the middle of a character" -> List(0x80),
    "a long form of U+002F"                 -> List(0xc0, 0xaf),
    "half of a character of 2 bytes"        -> List(0xc3),
    "a long form of 3 bytes"                -> List(0xe0, 0x9f, 0xbf),
    "the first half surrogate"              -> List(0xed, 0xa0, 0x80),
    "the last half surrogate"               -> List(0xed, 0xbf, 0xbf),
    "a pair of half surrogates"             -> List(0xed, 0xa0, 0xbd, 0xed, 0xb8, 0x80),
    "2 of 3 bytes"                          -> List(0xed, 0x95),
    "a long form of 4 bytes"                -> List(0xf0, 0x8f, 0xbf, 0xbf),
    "above U+10FFFF"                        -> List(0xf4, 0x90, 0x80, 0x80),
    "3 of 4 bytes"                          -> List(0xf0, 0x9f, 0x98),
    "a byte that UTF-8 does not have"       -> List(0xff),
  )

  def testMalformedPlaces: Result =
    Result.all(
      for {
        (name, bytes) <- malformed
        before        <- List.range(0, 21)
        filler        <- List("a", "é", "한", "😀", "\\n")
        after         <- List("", "a", "한한한", "\\ud800", "0123456789")
        rules         <- bothRules
        start = s"\"${filler * before}".getBytes(UTF_8)
        input = start ++ bytes.map(_.toByte) ++ s"$after\"".getBytes(UTF_8)
      } yield (read(input, 0, input.length, rules) ==== Left(Failure(start.length, "expected valid UTF-8"))).log(name)
    )

  def testReplacementCharacter: Result =
    Result.all(
      List("\ufffd", "a\ufffd", "\ufffd\ufffd\ufffd", "한\ufffd\\n", "\\ufffd\ufffd").map(text =>
        check(Text(List(Piece(text, text.replace("\\n", "\n").replace("\\ufffd", "\ufffd")))), '"', Rules.json)
      )
    )

  def testMalformedNextToSurrogate: Result =
    Result.all(
      for {
        (name, bytes)   <- malformed
        (before, after) <- List("\\ud83d" -> "", "" -> "\\ude00", "\\ud83d" -> "\\ude00")
        start = s"\"$before".getBytes(UTF_8)
        input = start ++ bytes.map(_.toByte) ++ s"$after\"".getBytes(UTF_8)
      } yield (read(input, 0, input.length, Rules.json) ==== Left(Failure(start.length, "expected valid UTF-8")))
        .log(name)
    )

  /** The array goes on after the place where the text stops, and the buffer of the reader still has an older text. So a
    * reader that looks too far finds the end of the string.
    */
  private def stops(source: String, quote: Char, rules: Rules): Result = {
    val input  = quoted(source, quote)
    val reader = new Reader
    val old    = Array.fill[Byte](input.length + 50)(quote.toByte)
    Result.all(
      List.range(0, input.length).map { until =>
        reader.load(old, 0, old.length, rules, MaxDepth(128))
        val actual = readWith(reader, input, 0, until, rules)
        Result
          .all(List(Result.assert(actual.isLeft), actual ==== SimpleReader.read(input, 0, until, rules)))
          .log(s"until ${until.toString}")
      }
    )
  }

  def testStops: Property =
    for {
      text  <- StringGens.json5Mixed.list(Range.linear(0, 40)).map(Text(_)).log("text")
      quote <- Gen.element1('"', '\'').log("quote")
    } yield stops(text.source, quote, Rules.json5)

  def testStopsExamples: Result =
    Result.all(
      for {
        length <- List(1, 5, 9, 20)
        piece  <- jsonPieces
        rules  <- bothRules
      } yield stops(piece.source * length, '"', rules)
    )

  def testRandomBytes: Property =
    for {
      bytes <- Gen
                 .frequency1(
                   6 -> WordGens.anyByte,
                   6 -> Gen.byte(Range.constant(0x20.toByte, 0x7e.toByte)),
                   3 -> Gen.element1('\\', '"', '\'', 'u', 'x', '0', '\n', '\r').map(_.toByte),
                   3 -> Gen.element1(utf8Edges.map(_.toByte).headOption.getOrElse(0.toByte), utf8Edges.map(_.toByte)*),
                 )
                 .list(Range.linear(0, 60))
                 .log("bytes")
      quote <- Gen.element1('"', '\'').log("quote")
      rules <- StringGens.rules.log("rules")
    } yield {
      val input = (quote.toByte :: bytes).toArray
      read(input, 0, input.length, rules) ==== SimpleReader.read(input, 0, input.length, rules)
    }

  def testSequence: Property =
    for {
      before <- WordGens.anyByte.list(Range.linear(0, 20)).log("before")
      texts  <- StringGens.text(StringGens.mixed).list(Range.linear(1, 10)).log("texts")
      after  <- WordGens.anyByte.list(Range.linear(0, 20)).log("after")
    } yield {
      val sources = texts.map(text => quoted(text.source, '"'))
      val ends    = sources.scanLeft(before.length)(_ + _.length).drop(1)
      val input   = before.toArray ++ sources.flatten ++ after
      val until   = input.length - after.length
      val reader  = new Reader
      reader.load(input, before.length, until, Rules.json, MaxDepth(128))
      val actual  = texts.map(_ => readNext(reader))
      Result.all(
        List(
          actual ==== texts.zip(ends).map { case (text, end) => Right(Success(text.value, end)) },
          readNext(reader) ==== Left(Failure(until, "expected a string")),
        )
      )
    }

  def testReuse: Property =
    for {
      inputs <- Gen
                  .choice1(
                    StringGens.text(StringGens.mixed).map(text => quoted(text.source, '"').toList),
                    StringGens.text(StringGens.json5Mixed).map(text => quoted(text.source, '\'').toList),
                    WordGens.anyByte.list(Range.linear(0, 50)).map('"'.toByte :: _),
                  )
                  .list(Range.linear(1, 10))
                  .log("inputs")
      rules  <- StringGens.rules.list(Range.singleton(10)).log("rules")
    } yield {
      val reader = new Reader
      Result.all(inputs.map(_.toArray).zip(rules).map {
        case (input, rule) =>
          readWith(reader, input, 0, input.length, rule) ==== SimpleReader.read(input, 0, input.length, rule)
      })
    }

  def testNoStackTrace: Result = {
    val reader = new Reader
    reader.load(Array.empty, 0, 0, Rules.json, MaxDepth(128))
    Try(reader.readString()).fold(
      error => error.getStackTrace.length ==== 0,
      value => Result.failure.log(s"it did not fail: $value"),
    )
  }

  def testSimpleReader: Result =
    fourBytes
      .filterNot(_.contains('"'.toByte))
      .collectFirst {
        case bytes if accepts(bytes) != decoded(bytes).isDefined || accepts(bytes) && !same(bytes) =>
          Result.failure.log(show(bytes))
      }
      .getOrElse(Result.success)

  private def simple(bytes: Array[Byte]): Either[Failure, Success] =
    SimpleReader.read(Array('"'.toByte) ++ bytes ++ Array('"'.toByte), 0, bytes.length + 2, Rules.json)

  private def accepts(bytes: Array[Byte]): Boolean = simple(bytes).isRight

  private def same(bytes: Array[Byte]): Boolean = simple(bytes).toOption.map(_.value) == decoded(bytes)

  private def decoded(bytes: Array[Byte]): Option[String] =
    Try(
      UTF_8
        .newDecoder()
        .onMalformedInput(CodingErrorAction.REPORT)
        .onUnmappableCharacter(CodingErrorAction.REPORT)
        .decode(ByteBuffer.wrap(bytes))
        .toString
    ).toOption

}
