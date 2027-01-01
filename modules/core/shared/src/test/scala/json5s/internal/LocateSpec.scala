package json5s.internal

import hedgehog.*
import hedgehog.runner.*
import json5s.{DecodeError, JsonPath, MaxDepth, PathStep}

import java.nio.charset.StandardCharsets.UTF_8

object LocateSpec extends Properties {

  override def tests: List[Test] = List(
    property("one error in a document of JSON", testBroken(Rules.json)).withTests(500),
    property("one error in a document of JSON5", testBroken(Rules.json5)).withTests(1000),
    property("the path of each failure in a document that is almost valid", testAlmost).withTests(1000),
    property("random bytes at every position", testRandomBytes).withTests(300),
    property("random strings at every position", testRandomStrings).withTests(300),
    property("the bytes outside the part do not matter", testPart),
    property("a position in the UTF-8 form of a string", testPositionInString),
    example("the three messages of the design", testDesign),
    example("the path at each place between two values", testBetween),
    example("text in strings and comments does not change the path", testStringsAndComments),
    example("keys with escapes", testKeys),
    example("malformed bytes in a key and in a comment", testMalformed),
    example("each kind of line end", testLineEnds),
    example("the column counts UTF-16 units", testColumn),
    example("the excerpt does not cut a character", testExcerpt),
    example("half of a surrogate pair in a string", testHalfPair),
    example("a position outside the input", testOutside),
    example("the positions of the JSON5 corpus", testCorpus),
    example("very many open brackets", testDeep),
    example("a very long line and a very long key", testLong),
  )

  private def inBytes(input: Array[Byte], from: Int, until: Int, position: Int): DecodeError =
    Locate.inBytes(input, from, until, new ReadFailure(position, "expected a test"))

  private def inString(text: String, position: Int): DecodeError =
    Locate.inString(text, new ReadFailure(position, "expected a test"))

  private def failureIn(input: Array[Byte], rules: Rules)(read: Reader => Unit): Option[ReadFailure] = {
    val reader = new Reader
    reader.load(input, 0, input.length, rules, MaxDepth(128))
    try { read(reader); None }
    catch { case failure: ReadFailure => Some(failure) }
  }

  private def failureOf(input: Array[Byte], rules: Rules): Option[ReadFailure] =
    failureIn(input, rules) { reader =>
      reader.skipSpace()
      val _ = Tree.read(reader, rules)
      reader.readEnd()
    }

  /** One character of the input: its first place, the place after it, and its text. */
  final private case class Piece(from: Int, until: Int, text: String)

  private def piecesOf(input: Array[Byte], from: Int, until: Int): List[Piece] =
    List.unfold(from) { p =>
      Option.when(p < until) {
        SimpleReader.character(i => if (p + i < until) Some(input(p + i) & 0xff) else None) match {
          case Some((code, size)) => (Piece(p, p + size, new String(Character.toChars(code))), p + size)
          case None => (Piece(p, p + 1, "\ufffd"), p + 1)
        }
      }
    }

  private def piecesOf(text: String): List[Piece] =
    List.unfold(0) { p =>
      Option.when(p < text.length) {
        val isPair =
          Character.isHighSurrogate(text.charAt(p)) && text.drop(p + 1).headOption.exists(Character.isLowSurrogate)
        val size   = if (isPair) 2 else 1
        (Piece(p, p + size, text.substring(p, p + size)), p + size)
      }
    }

  /** The longest run of whole characters with at most 36 units. */
  private def firstPart(pieces: List[Piece]): List[Piece] =
    pieces.zip(pieces.scanLeft(0)(_ + _.text.length).drop(1)).takeWhile { case (_, length) => length <= 36 }.map(_._1)

  /** Line, column and excerpt from the characters, in the simplest way. */
  private def simple(pieces: List[Piece], position: Int): (Int, Int, DecodeError.Excerpt) = {
    val (before, after) = pieces.span(_.until <= position)
    val startsWithFeed  = after.headOption.exists(_.text == "\n")
    val text            = before.map(_.text).mkString
    // a carriage return before this line feed does not end a line yet
    val lines  = (if (startsWithFeed && text.endsWith("\r")) text.dropRight(1) + "?" else text).split("\r\n|\r|\n", -1)
    val column = lines.last.length + 1
    val line   = before
      .reverse
      .scanLeft((0, Option.empty[Piece])) {
        case ((length, _), piece) => (length + piece.text.length, Some(piece))
      }
      .drop(1)
      .takeWhile { case (length, _) => length < column }
      .flatMap { case (_, piece) => piece }
    val rest   = after.takeWhile(piece => piece.text != "\n" && piece.text != "\r")
    (
      lines.length,
      column,
      DecodeError.Excerpt(firstPart(line).reverse.map(_.text).mkString, firstPart(rest).map(_.text).mkString),
    )
  }

  private def placeOf(error: DecodeError): (Int, Int, DecodeError.Excerpt) = (error.line, error.column, error.excerpt)

  // Random documents

  /** The reader finds the error at the known place, and both forms of `locate` know where it is. */
  private def testBroken(rules: Rules): Property =
    for {
      broken <- BrokenDocumentGens.broken(rules).log("broken")
    } yield {
      val input    = broken.text.getBytes(UTF_8)
      val position = broken.before.getBytes(UTF_8).length
      val lines    = broken.before.split("\r\n|\r|\n", -1)
      val failure  = failureOf(input, rules)
      Result.all(
        (failure.map(failure => (failure.position, failure.getMessage)) ==== Some((position, broken.message))) ::
          failure.toList.flatMap { failure =>
            val characters = Locate.positionInString(broken.text, failure.position)
            List(
              Locate.inBytes(input, 0, input.length, failure)                               -> position,
              Locate.inString(broken.text, new ReadFailure(characters, failure.getMessage)) -> broken.before.length,
            ).map {
              case (error, expected) =>
                Result.all(
                  List(
                    error.message ==== broken.message,
                    error.path ==== JsonPath(broken.steps),
                    error.line ==== lines.length,
                    error.column ==== lines.last.length + 1,
                    error.position ==== expected,
                    error.excerpt ==== simple(piecesOf(broken.text), broken.before.length)._3,
                  )
                )
            }
          }
      )
    }

  /** Reads a document and remembers where it is. */
  final private class PathReader(reader: Reader, rules: Rules) {

    /** The paths that are right for a failure of the next step. */
    var paths: List[List[PathStep]] = List(Nil)

    def read(path: List[PathStep]): Unit = {
      paths = List(path)
      reader.nextByte.toChar match {
        case '{' =>
          paths = List(path)
          var hasNext = reader.openObject()
          while (hasNext) {
            paths = List(path)
            val field = path :+ PathStep.field(reader.readKey())
            read(field)
            // a comment after the value can be before or after the comma
            paths = List(field, path)
            hasNext = reader.nextField()
          }
        case '[' =>
          var index   = 0
          paths = List(path :+ PathStep.index(0))
          var hasNext = reader.openArray()
          while (hasNext) {
            read(path :+ PathStep.index(index))
            paths = List(path :+ PathStep.index(index), path :+ PathStep.index(index + 1))
            index += 1
            hasNext = reader.nextElement()
          }
        case _ => val _ = Tree.read(reader, rules)
      }
      paths = List(path)
    }
  }

  def testAlmost: Property =
    for {
      rules <- StringGens.rules.log("rules")
      input <- DocumentGens.almost(rules).log("input")
    } yield {
      var paths   = List.empty[List[PathStep]]
      val failure = failureIn(input, rules) { reader =>
        val path = new PathReader(reader, rules)
        try {
          reader.skipSpace()
          path.read(Nil)
          reader.readEnd()
        } finally paths = path.paths
      }
      failure.fold(Result.success) { failure =>
        val path     = Locate.inBytes(input, 0, input.length, failure).path.steps
        val expected = failure.getMessage match {
          case "expected , or }" | "expected , or ]" => paths.take(1)
          case "expected a key" | "expected a value" => paths.takeRight(1)
          case _ => paths
        }
        // `readKey` does not tell the key when the colon is missing
        val isRight  =
          if (failure.getMessage == "expected :") expected.contains(path.dropRight(1)) && path.lastOption.exists {
            case PathStep.Field(_) => true
            case PathStep.Index(_) => false
          }
          else if (failure.getMessage.contains("comment")) expected.exists(path.startsWith(_))
          else expected.contains(path)
        Result
          .assert(isRight && failure.getMessage.startsWith("expected "))
          .log(input.map(_ & 0xff).mkString(" "))
          .log(s"${failure.position.toString} ${failure.getMessage}: ${path.toString}, not ${expected.toString}")
      }
    }

  private val randomByte: Gen[Byte] =
    Gen.choice1(
      Gen.element1('{', "}[],:\"'\\/*\n\r ab1ux$".toList*).map(_.toByte),
      Gen.element1(0xe2, 0x80, 0xa8, 0xa9, 0xf0, 0x9f, 0x98, 0xc2, 0xa0, 0xed, 0xbf, 0xff, 0xf4, 0x90).map(_.toByte),
      Gen.int(Range.constant(0, 255)).map(_.toByte),
    )

  /** It also compares the line, the column and the excerpt with the simple form. */
  def testRandomBytes: Property =
    for {
      bytes <- randomByte.list(Range.linear(0, 120)).log("bytes")
      skip  <- Gen.int(Range.linear(0, 5)).log("skip")
    } yield {
      val input  = bytes.toArray
      val from   = Math.min(skip, input.length)
      val until  = input.length
      val pieces = piecesOf(input, from, until)
      Result.all(
        List.range(from, until + 1).map { position =>
          val error = inBytes(input, from, until, position)
          Result
            .all(List(placeOf(error) ==== simple(pieces, position), error.position ==== position))
            .log(s"position ${position.toString}")
        }
      )
    }

  def testRandomStrings: Property =
    for {
      characters <- Gen
                      .choice1(
                        Gen.element1('{', "}[],:\"'\\/*\n\r ab1ux$\u2028한".toList*),
                        Gen.element1('\ud83d', '\ude00', '\ud800', '\udfff'),
                        Gen.int(Range.constant(0, 0xffff)).map(_.toChar),
                      )
                      .list(Range.linear(0, 120))
                      .log("characters")
    } yield {
      val text   = characters.mkString
      val pieces = piecesOf(text)
      Result.all(
        List.range(0, text.length + 1).map { position =>
          val error = inString(text, position)
          Result
            .all(List(placeOf(error) ==== simple(pieces, position), error.position ==== position))
            .log(s"position ${position.toString}")
        }
      )
    }

  def testPart: Property =
    for {
      input    <- DocumentGens.almost(Rules.json5).log("input")
      before   <- Gen.element1("", "\n", "{\"a\":[", "\"", "/*", "\ud83d\ude00").log("before")
      after    <- Gen.element1("", "x", "\n", "\"", "*/", "]}").log("after")
      position <- Gen.int(Range.constant(0, 1000000)).map(_ % (input.length + 1)).log("position")
    } yield {
      val from  = before.getBytes(UTF_8).length
      val whole = before.getBytes(UTF_8) ++ input ++ after.getBytes(UTF_8)
      val part  = inBytes(whole, from, from + input.length, from + position)
      val alone = inBytes(input, 0, input.length, position)
      Result.all(
        List(
          part.path ==== alone.path,
          placeOf(part) ==== placeOf(alone),
          part.position ==== from + position,
          alone.position ==== position,
        )
      )
    }

  def testPositionInString: Property =
    for {
      pieces <- StringGens.mixed.list(Range.linear(0, 50)).map(_.map(_.source)).log("pieces")
    } yield {
      val text  = pieces.mkString
      val bytes = text.getBytes(UTF_8)
      Result.all(
        piecesOf(text).zip(piecesOf(bytes, 0, bytes.length)).flatMap {
          case (inText, inBytes) =>
            List.range(inBytes.from, inBytes.until).map(Locate.positionInString(text, _) ==== inText.from)
        } ++ List(
          Locate.positionInString(text, bytes.length) ==== text.length,
          Locate.positionInString(text, bytes.length + 1) ==== text.length,
          Locate.positionInString(text, -1) ==== 0,
        )
      )
    }

  // Examples. A `^` in the text shows the position.

  private def at(text: String): DecodeError = {
    val place      = text.indexOf("^")
    val source     = text.take(place) + text.drop(place + 1)
    val input      = source.getBytes(UTF_8)
    val fromString = inString(source, place)
    val fromBytes  = inBytes(input, 0, input.length, source.take(place).getBytes(UTF_8).length)
    // both forms give the same, except the position
    if (fromString.path == fromBytes.path && placeOf(fromString) == placeOf(fromBytes)) fromString
    else throw new AssertionError(s"$text: ${fromString.toString} is not ${fromBytes.toString}")
  }

  private def paths(cases: (String, String)*): Result =
    Result.all(cases.toList.map { case (text, path) => (at(text).path.render ==== path).log(text) })

  def testDesign: Result = {
    val text                                      =
      """{
        |  // the customer
        |  customer: {
        |    vip: true,
        |    address: {
        |      city: 'Busan',
        |    },
        |  },
        |  items: [
        |    {
        |      quantity: 3,
        |    },
        |  ],
        |}""".stripMargin
    def message(from: String, to: String): String = {
      val input = text.replace(from, to).getBytes(UTF_8)
      failureIn(input, Rules.json5) { reader =>
        reader.skipSpace()
        readOrder(reader)
      }.fold("no failure")(Locate.inBytes(input, 0, input.length, _).render)
    }
    Result.all(
      List(
        message("3", "'three'") ====
          """expected a number at $.items[0].quantity (line 11, column 17)
            |        quantity: >>>'three',""".stripMargin,
        message("true,", "true") ====
          """expected , or } at $.customer.vip (line 5, column 5)
            |      >>>address: {""".stripMargin,
        message("Busan", "\\u00zzsan") ==== List(
          "expected a hexadecimal digit at $.customer.address.city (line 6, column 18)",
          "        city: '\\u00>>>zzsan',",
        ).mkString("\n"),
      )
    )
  }

  /** `quantity` is a number, and all other values are skipped. */
  private def readOrder(reader: Reader): Unit =
    if (reader.nextByte == '{') {
      var hasNext = reader.openObject()
      while (hasNext) {
        if (reader.readKey() == "quantity") { val _ = reader.readInt() }
        else readOrder(reader)
        hasNext = reader.nextField()
      }
    } else if (reader.nextByte == '[') {
      var hasNext = reader.openArray()
      while (hasNext) {
        readOrder(reader)
        hasNext = reader.nextElement()
      }
    } else reader.skipValue()

  def testBetween: Result =
    paths(
      "^"                               -> "$",
      "^{\"a\":1}"                      -> "$",
      "{^\"a\":1}"                      -> "$",
      "{\"a^\":1}"                      -> "$",
      "{\"a\"^:1}"                      -> "$.a",
      "{\"a\":^1}"                      -> "$.a",
      "{\"a\":1^,\"b\":2}"              -> "$.a",
      "{\"a\":1,^\"b\":2}"              -> "$",
      "{\"a\":1,\"b\"^:2}"              -> "$.b",
      "{\"a\":1 ^}"                     -> "$.a",
      "{\"a\":1}^"                      -> "$",
      "{\"a\":{\"b\":1 ^\"c\":2}}"      -> "$.a.b",
      "{\"a\":{\"b\":{\"d\":1} ^\"c\"}" -> "$.a.b",
      "{\"a\":{\"b\":1, ^5:2}}"         -> "$.a",
      "{\"a\":{\"b\":1}^}"              -> "$.a",
      // a codec that fails at the brace, before the closing brace and after it
      "{\"a\":^{\"b\":1}}"              -> "$.a",
      "{\"a\":{\"b\":1^}}"              -> "$.a.b",
      "[^"                              -> "$[0]",
      "[1 ^2]"                          -> "$[0]",
      "[1,^2]"                          -> "$[1]",
      "[[1,2],[3,4 ^5]]"                -> "$[1][1]",
      "[[1,2] ^3]"                      -> "$[0]",
      "[1,2]^"                          -> "$",
      "[{\"a\":[1,{\"b\":^"             -> "$[0].a[1].b",
      // keys without quotes
      "{^ab:1}"                         -> "$",
      "{a^b:1}"                         -> "$",
      "{ab^:1}"                         -> "$.ab",
      "{ab^-c:1}"                       -> "$.ab",
      "{ab^"                            -> "$.ab",
      "{ab^\\u0020:1}"                  -> "$",
      "{ab\\^u0063:1}"                  -> "$",
      "{ab\\^-:1}"                      -> "$",
      "{ab\\u^-:1}"                     -> "$",
      "{ab\\u006^-:1}"                  -> "$",
      "{ab\\u0063^-:1}"                 -> "$.abc",
      "{한^글:1}"                         -> "$",
      "{한글\u00a0^1}"                    -> "$.한글",
      // the lowest 16 bits of U+10061 are an a
      "{a\ud800\udc61^:1}"              -> "$.a",
      "{unit price^"                    -> "$.unit",
      "{\"unit price\":^"               -> "$[\"unit price\"]",
      "{\"\":^"                         -> "$[\"\"]",
      "{\"a\":1,\"\":^"                 -> "$[\"\"]",
    )

  def testStringsAndComments: Result =
    paths(
      "{a:'}],:{[\"',b:[^"               -> "$.b[0]",
      "{a:\"}],:{['\",b:[^"              -> "$.b[0]",
      "{a:'\\'}',b:^"                    -> "$.b",
      "{a:\"\\\\\",b:^"                  -> "$.b",
      "{'a:{':[^"                        -> "$[\"a:{\"][0]",
      "{a/*:{[,*/:/*'*/[1//],\"\n,^"     -> "$.a[1]",
      "{a://]}\r[^"                      -> "$.a[0]",
      "{a://]}\u2028[^"                  -> "$.a[0]",
      "{a://]}\u2029[^"                  -> "$.a[0]",
      "{a://]}\u202a[^"                  -> "$.a",
      "{a:/*/ [ */[^"                    -> "$.a[0]",
      "{a:/***/[^"                       -> "$.a[0]",
      "{/* b: */a:^"                     -> "$.a",
      "{/* b^: */a:1}"                   -> "$",
      "{// b^: \na:1}"                   -> "$",
      "{a:[1, /* ] , ^ */"               -> "$.a[1]",
      "{a:[1, '], ^'"                    -> "$.a[1]",
      "{a:[1, '\\^'"                     -> "$.a[1]",
      "{a:[1, /^/"                       -> "$.a[1]",
      "{a:[1, /* *^"                     -> "$.a[1]",
      "{\"a\":/^x"                       -> "$.a",
      "{\ufeffa\u3000:^"                 -> "$.a",
      "{a:-Infinity,b:+.5e-3,c:0xDEF,^d" -> "$",
      "{a:null ^"                        -> "$.a",
    )

  def testKeys: Result =
    Result.all(
      List(
        "\"\\u0061\\u00e9\""                     -> "aé",
        "\"\\ud83d\\ude00\""                     -> "😀",
        "\"\\ud83d\""                            -> "\ud83d",
        "\"\\uD55C😀\""                          -> "한😀",
        "\"\\\"\\\\\\/\\b\\f\\n\\r\\t\""         -> "\"\\/\b\f\n\r\t",
        "'\\'\"\\v\\0\\x41\\xe9\\q'"             -> s"'\"\u000b\u0000Aéq",
        "'a\\\nb\\\rc\\\r\nd\\\u2028e\\\u2029f'" -> "abcdef",
        "'\\\r\r'"                               -> "\r",
        "'\\한\\😀'"                              -> "한😀",
        "\\u0061b\\u0063"                        -> "abc",
        "$_\\u200c한"                             -> "$_\u200c한",
        // not valid, but a name is still there
        "'\\u12'"                                -> "u12",
        "'\\u12g4'"                              -> "u12g4",
        "'\\x4'"                                 -> "x4",
        "'\\u００４１'"                              -> "u００４１",
        "a\\"                                    -> "a\\",
      ).map {
        case (key, name) =>
          (at(s"{$key :^").path ==== JsonPath(List(PathStep.field(name)))).log(key)
      }
    )

  def testMalformed: Result = {
    def path(position: Int, pieces: Any*): JsonPath = {
      val input = pieces.toArray.flatMap {
        case byte: Int => Array(byte.toByte)
        case text => text.toString.getBytes(UTF_8)
      }
      inBytes(input, 0, input.length, if (position < 0) input.length + position + 1 else position).path
    }
    def field(name: String)                         = JsonPath(List(PathStep.field(name)))
    Result.all(
      List(
        path(-1, "{\"a", 0xff, 0xe2, 0x80, "\":") ==== field("a\ufffd\ufffd\ufffd"),
        path(-1, "{\"", 0xed, 0xa0, 0x80, "\":") ==== field("\ufffd\ufffd\ufffd"),
        path(-1, "{/*", 0xff, 0xe2, "*/a:") ==== field("a"),
        // not the whole U+2028
        path(-1, "{//", 0xe2, 0x80, "\na:") ==== field("a"),
        // a malformed character in a name without quotes
        path(3, "{ab", 0xe2, 0x80, ":1}") ==== JsonPath.root,
        path(3, "{ab", 0xe2) ==== JsonPath.root,
        // inside the first character of the name, and inside the second one
        path(2, "{한글:1}") ==== JsonPath.root,
        path(5, "{한글:1}") ==== JsonPath.root,
      )
    )
  }

  def testLineEnds: Result =
    Result.all(
      List(
        "a^"          -> ((1, 2)),
        "a\n^b"       -> ((2, 1)),
        "a\r^b"       -> ((2, 1)),
        "a\r^"        -> ((2, 1)),
        "a\r\n^b"     -> ((2, 1)),
        // the line feed still belongs to the first line
        "a\r^\nb"     -> ((1, 3)),
        "a\n\r^b"     -> ((3, 1)),
        "a\r\r\n\n^b" -> ((4, 1)),
        "a\u2028^b"   -> ((1, 3)),
        "a\u2029^b"   -> ((1, 3)),
        "a\u0085\f^b" -> ((1, 4)),
        "a\n\nbc^d"   -> ((3, 3)),
      ).map {
        case (text, expected) =>
          val error = at(text)
          ((error.line, error.column) ==== expected).log(text)
      }
    )

  def testColumn: Result =
    Result.all(
      List(
        "{\"k\":\"aaa\", ^x}"     -> 13,
        "{\"k\":\"한한한\", ^x}"     -> 13,
        "{\"k\":\"😀😀😀\", ^x}"  -> 16,
        "{\"k\":\"e\u0301\", ^x}" -> 12,
        "\t\t^x"                  -> 3,
        "\ufeff^x"                -> 2,
      ).map { case (text, column) => (at(text).column ==== column).log(text) }
    )

  def testExcerpt: Result = {
    def excerpt(text: String) = at(text).excerpt
    Result.all(
      List(
        excerpt("a" * 40 + "^" + "b" * 40) ==== DecodeError.Excerpt("a" * 36, "b" * 36),
        excerpt("a" * 36 + "^" + "b" * 36) ==== DecodeError.Excerpt("a" * 36, "b" * 36),
        excerpt("😀" * 20 + "^" + "😀" * 20) ==== DecodeError.Excerpt("😀" * 18, "😀" * 18),
        excerpt("😀" * 20 + "a^a" + "😀" * 20) ==== DecodeError.Excerpt("😀" * 17 + "a", "a" + "😀" * 17),
        excerpt("한" * 40 + "^" + "글" * 40) ==== DecodeError.Excerpt("한" * 36, "글" * 36),
        excerpt("line 1\nbefore^after\nline 3") ==== DecodeError.Excerpt("before", "after"),
        excerpt("line 1\rbefore^after\rline 3") ==== DecodeError.Excerpt("before", "after"),
        excerpt("before\u2028^after\u2029") ==== DecodeError.Excerpt("before\u2028", "after\u2029"),
        excerpt("^") ==== DecodeError.Excerpt("", ""),
        // a whole line fits into 80 columns
        at("a" * 40 + "^" + "b" * 40).render.linesIterator.toList.drop(1).map(_.length) ==== List(77),
      )
    )
  }

  def testHalfPair: Result = {
    val error = inString("{\"\ud800\":\"\udc00\ud83d", 8)
    Result.all(
      List(
        error.path ==== JsonPath(List(PathStep.field("\ud800"))),
        error.column ==== 9,
        error.excerpt ==== DecodeError.Excerpt("{\"\ud800\":\"\udc00\ud83d", ""),
        // 3 bytes for each half
        List.range(0, 8).map(Locate.positionInString("\ud800a\udc00", _)) ==== List(0, 0, 0, 1, 2, 2, 2, 3),
        // in the middle of a pair, the whole pair is after the position
        inString("a😀", 2).excerpt ==== DecodeError.Excerpt("a", "😀"),
        inString("a😀", 2).column ==== 2,
      )
    )
  }

  def testOutside: Result = {
    val input = "\n\n[1,2]\n\n".getBytes(UTF_8)
    Result.all(
      List(
        inBytes(input, 2, 7, 0) ==== inBytes(input, 2, 7, 2),
        inBytes(input, 2, 7, Int.MinValue) ==== inBytes(input, 2, 7, 2),
        inBytes(input, 2, 7, 9) ==== inBytes(input, 2, 7, 7),
        inBytes(input, 2, 7, Int.MaxValue) ==== inBytes(input, 2, 7, 7),
        placeOf(inBytes(input, 2, 7, 2)) ==== ((1, 1, DecodeError.Excerpt("", "[1,2]"))),
        placeOf(inBytes(input, 2, 7, 7)) ==== ((1, 6, DecodeError.Excerpt("[1,2]", ""))),
        inBytes(input, 2, 7, 2).position ==== 2,
        inBytes(input, 9, 9, 3) ==== inBytes(input, 9, 9, 9),
        inString("[1", 5) ==== inString("[1", 2),
        inString("[1", -1) ==== inString("[1", 0),
      )
    )
  }

  /** The documents with an `.errorSpec` file, which has the place where another parser stopped. Its position counts from 1,
    * and then all seven are the same. The line and the column differ in two files. In the second one, its column is 67. In
    * the third one, it has already taken the line feed, so it has line 2 and column 0.
    */
  def testCorpus: Result =
    Result.all(
      List(
        ("/*\n    This should fail;\n    comments cannot be the only top-level value.\n*/", (76, 4, 3, "$")),
        ("// This should fail; comments cannot be the only top-level value.", (65, 1, 66, "$")),
        ("\"foo\nbar\"\n", (4, 1, 5, "$")),
        ("{\n    ,\"foo\": \"bar\"\n}", (6, 2, 5, "$")),
        ("{\n    multi-word: \"multi-word\"\n}", (11, 2, 10, "$.multi")),
        ("{\n    10twenty: \"ten twenty\"\n}", (6, 2, 5, "$")),
        ("[\n    true\n    false\n]", (15, 3, 5, "$[0]")),
      ).map {
        case (text, expected) =>
          val input = text.getBytes(UTF_8)
          val found = failureOf(input, Rules.json5).map { failure =>
            val error = Locate.inBytes(input, 0, input.length, failure)
            (error.position, error.line, error.column, error.path.render)
          }
          (found ==== Some(expected)).log(text)
      }
    )

  def testDeep: Result = {
    val count   = 300000
    val arrays  = Array.fill(count)('['.toByte)
    val objects = "{\"a\":" * (count / 5)
    Result.all(
      List(
        inBytes(arrays, 0, count, count).path.steps.length ==== count,
        inString(objects, objects.length).path.steps.length ==== count / 5,
        inBytes(Array.fill(count)(']'.toByte), 0, count, count).path ==== JsonPath.root,
      )
    )
  }

  /** The line has very many short keys, and the long key is open the whole time. */
  def testLong: Result = {
    val key   = "k".repeat(1000000)
    val text  = s"{\"$key\":[${"{\"a\":1},".repeat(100000)}"
    val error = inString(text, text.length)
    Result.all(
      List(
        error.path ==== JsonPath(List(PathStep.field(key), PathStep.index(100000))),
        error.column ==== text.length + 1,
        error.excerpt.before ==== text.takeRight(36),
      )
    )
  }

}
