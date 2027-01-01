package json5s.internal

import hedgehog.*
import hedgehog.runner.*
import json5s.*
import json5s.internal.SimpleReader.Failure

import java.nio.charset.StandardCharsets.UTF_8

/** The entry points with documents of any shape, with broken input, and the readers and writers in the pool. */
object PooledCallsSpec extends Properties {

  override def tests: List[Test] = List(
    property("random bytes give a Left or a Right", testRandomBytes).withTests(1000),
    property("random strings give a Left or a Right", testRandomStrings).withTests(1000),
    property("a document that is almost valid, as a part of an array", testAlmost).withTests(1000),
    property("a string and its bytes give the same result", testStringAndBytes).withTests(1000),
    property("any string is the same after decodeString", testAnyString).withTests(300),
    example("half of a surrogate pair at each place around the limits", testHalfPairs),
    example("a string that needs more bytes than a new reader has", testGrowingReader),
    example("the place of an error after a pair around the limits", testPlaceAfterPair),
    example("half of a surrogate pair outside a text is an error", testHalfPairOutside),
    example("half of a surrogate pair in bytes is an error, also after a string", testHalfPairInBytes),
    example("a wrong range", testRange),
    example("null as input", testNullInput),
    example("NaN and infinity", testNotANumber),
    example("a string that is null", testNullString),
    example("long lists of the longest values", testLongLists),
    example("the path of a failure in encode", testEncodePath),
    example("a failure gives the reader and the writer back", testBackAfterFailure),
    example("an exception of user code passes through, and the next call works", testUserException),
    example("a nested call uses another reader and another writer", testNested),
  )

  private def treeOf(rules: Rules): Decoder[Tree] = new Decoder[Tree] {
    override def read(reader: Reader): Tree = Tree.read(reader, rules)
  }

  private val options = ReadOptions.json

  private def decode(input: Array[Byte], rules: Rules): Either[DecodeError, Tree] =
    PooledCalls.shared.decode(input, 0, input.length, rules, options, treeOf(rules))

  private def decode(text: String, rules: Rules): Either[DecodeError, Tree] =
    PooledCalls.shared.decode(text, rules, options, treeOf(rules))

  private def failure(error: DecodeError): Failure = Failure(error.position, error.message)

  /** Each call must return. The test fails when one throws. */
  private def returns(results: => List[Either[DecodeError, Any]]): Result =
    try {
      val lines = results.collect { case Left(error) => error.render.split('\n').length }
      lines.filter(_ != 2) ==== Nil
    } catch { case error: Throwable => Result.failure.log(s"thrown: ${error.toString}") }

  private def orderResults(input: Array[Byte]): List[Either[DecodeError, Any]] = {
    val strict = options.withUnknownFields(UnknownFields.Reject)
    val loose  = options.withDuplicateKeys(DuplicateKeys.KeepLast)
    List(
      Json.decode[shop.Order](input),
      Json5.decode[List[String]](input),
      Json5.decodeWith[shop.Order](strict)(input),
      Json5.decodeWith[shop.Order](loose)(input),
      Json.decode[List[List[Double]]](input),
      Json5.decode[List[Boolean]](input),
      decode(input, Rules.json),
      decode(input, Rules.json5),
    )
  }

  def testRandomBytes: Property =
    for {
      input <- Gen.bytes(Range.linear(0, 200)).log("input")
    } yield returns(orderResults(input))

  /** Most characters are a part of a document, so the reader comes further. */
  def testRandomStrings: Property =
    for {
      text <- Gen
                .string(
                  Gen.frequency1(
                    9 -> Gen.element('{', "}[]:,\"'\\/* \n0123-+.eExuINtfn$_a".toList),
                    1 -> Gen.element1('\ud800', '\udc00', '한', 'é', '\u2028', '\ufeff', '\u0000'),
                  ),
                  Range.linear(0, 60),
                )
                .log("text")
    } yield returns(
      List(
        decode(text, Rules.json),
        decode(text, Rules.json5),
        Json5.decodeString[shop.Order](text),
        Json.decodeString[List[String]](text),
      )
    )

  /** The simple reader of the tests gives the expected result. */
  def testAlmost: Property =
    for {
      rules  <- StringGens.rules.log("rules")
      input  <- DocumentGens.almost(rules).log("input")
      before <- Gen.bytes(Range.linear(0, 5)).log("before")
      after  <- Gen.bytes(Range.linear(0, 5)).log("after")
    } yield {
      val all    = before ++ input ++ after
      val until  = before.length + input.length
      val actual = PooledCalls.shared.decode(all, before.length, until, rules, options, treeOf(rules))
      actual.left.map(failure) ==== SimpleDocumentReader.read(all, before.length, until, rules, 128)
    }

  /** The position counts characters for a string and bytes for an array. */
  def testStringAndBytes: Property =
    for {
      rules <- StringGens.rules.log("rules")
      input <- DocumentGens.almost(rules).log("input")
    } yield {
      // malformed bytes become U+FFFD here
      val text      = new String(input, UTF_8)
      val inString  = decode(text, rules)
      val inBytes   = decode(text.getBytes(UTF_8), rules)
      val positions = inString.left.map(error => text.substring(0, error.position).getBytes(UTF_8).length)
      Result.all(
        List(
          inString.left.map(_.copy(position = 0)) ==== inBytes.left.map(_.copy(position = 0)),
          positions.left.toOption ==== inBytes.left.map(_.position).left.toOption,
        )
      )
    }

  private def quoted(text: String): String =
    text.flatMap {
      case '"' => "\\\""
      case '\\' => "\\\\"
      case c if c < ' ' => "\\u%04x".format(c.toInt)
      case c => c.toString
    }

  def testAnyString: Property =
    for {
      pieces <- Gen
                  .choice1(
                    Gen.string(Gen.alphaNum, Range.linear(0, 40)),
                    Gen.string(Gen.unicodeAll, Range.linear(0, 10)),
                    Gen.element1("한글", "😀", "?", "é", "\ud800", "\udc00", "\ud83d\ud83d\ude00"),
                  )
                  .list(Range.linear(0, 20))
                  .log("pieces")
      count  <- Gen.element1(1, 1, 1, 20, 100).log("count")
    } yield {
      val text = pieces.mkString * count
      Json.decodeString[String](s"\"${quoted(text)}\"") ==== Right(text)
    }

  /** The readers take the characters in groups of 8 and of 1024. */
  def testHalfPairs: Result = {
    val wrong = for {
      length <- List(1, 7, 8, 9, 1021, 1022, 1023, 1024, 1025, 2047, 2048, 3000)
      filler <- List("a", "é", "한")
      half   <- List("\ud800", "\udfff", "\udc00\ud800", "😀", "\ud83d😀", "?")
      place  <- List(0, 1, 6, 7, 8, 1020, 1021, 1022, 1023, 1024, 2046, length).filter(_ <= length).distinct
      text = filler * place + half + filler * (length - place)
      if Json.decodeString[String](s"\"$text\"") != Right(text) || Json5.decodeString[String](s"'$text'") != Right(text)
    } yield (length, filler, half.map(_.toInt.toHexString), place)
    wrong ==== Nil
  }

  /** A new reader first makes a buffer with one byte for each character. */
  def testGrowingReader: Result = {
    val wrong = for {
      text  <- List("\ud800", "é", "한", "😀", "한😀", "한\ud800", "aaaa한😀é\udc00")
      count <- List(1, 30, 200, 5000)
      lead  <- List(0, 1, 2, 3, 200)
      value = "a" * lead + text * count
      if new PooledCalls().decode(s"\"$value\"", Rules.json, options, Decoder[String]) != Right(value)
    } yield (text, count, lead)
    wrong.map { case (text, count, lead) => (text.map(_.toInt.toHexString), count, lead) } ==== Nil
  }

  def testPlaceAfterPair: Result = {
    val places = List.range(1015, 1030) ++ List.range(2040, 2055)
    places.filter { place =>
      val text = s"\"${"a" * place}😀\""
      decode(s"$text 1", Rules.json).left.map(_.position) != Left(text.length + 1)
    } ==== Nil
  }

  def testHalfPairOutside: Result =
    Result.all(
      List(
        decode("\udc00", Rules.json).left.map(failure) ==== Left(Failure(0, "expected a value")),
        decode("[1\ud800]", Rules.json5).left.map(failure) ==== Left(Failure(2, "expected , or ]")),
        decode("{\udc80:1}", Rules.json5).left.map(failure) ==== Left(Failure(1, "expected a key")),
        decode("{a\udc80:1}", Rules.json5).left.map(failure) ==== Left(Failure(2, "expected :")),
        decode("\"\ud800한\" 1", Rules.json).left.map(failure) ==== Left(Failure(5, "expected the end of the input")),
        decode("/*\ud800*/ 1", Rules.json5) ==== Right(Tree.number(1d)),
        decode("{\"\ud800\":1}", Rules.json) ==== Right(Tree.Obj(List("\ud800" -> Tree.number(1d)))),
      )
    )

  def testHalfPairInBytes: Result = {
    val half  = Array[Byte]('"', -19, -96, -128, '"')
    val two   = Array[Byte]('"', -19, -96, -128, -19, -80, -128, '"')
    val calls = new PooledCalls
    Result.all(
      List(half, two).map { input =>
        val text = calls.decode("\"\ud800\"", Rules.json, options, Decoder[String])
        val read = calls.decode(input, 0, input.length, Rules.json, options, Decoder[String])
        Result.all(
          List(text ==== Right("\ud800"), read.left.map(failure) ==== Left(Failure(1, "expected valid UTF-8")))
        )
      }
    )
  }

  def testRange: Result = {
    val input = "[1]".getBytes(UTF_8)
    Result.all(
      List((-1, 2, 0), (0, 4, 0), (2, 1, 2), (4, 4, 3), (Int.MaxValue, Int.MinValue, 3), (Int.MinValue, 1, 0)).map {
        case (from, until, position) =>
          val message = s"expected a range inside 3 bytes, but it was from ${from.toString} until ${until.toString}"
          Result.all(
            List(
              Json.decodePart[List[Int]](input, from, until) ====
                Left(DecodeError(message, JsonPath.root, 1, 1, position, DecodeError.Excerpt("", ""))),
              Json5.decodePartWith[List[Int]](options)(input, from, until).isLeft ==== true,
            )
          )
      } ++ List(
        Json.decodePart[List[Int]](input, 0, 3) ==== Right(List(1)),
        Json.decodePart[Int](input, 1, 2) ==== Right(1),
        Json.decodePart[Int](input, 3, 3).left.map(failure) ==== Left(Failure(3, "expected a number")),
      )
    )
  }

  def testNullInput: Result = {
    val bytes: Array[Byte] = null
    val text: String       = null
    Result.all(
      List(
        Json.decode[Int](bytes).left.map(_.message) ==== Left("expected bytes, but the input is null"),
        Json.decodePart[Int](bytes, 0, 1).left.map(_.message) ==== Left("expected bytes, but the input is null"),
        Json5.decodeString[Int](text).left.map(_.message) ==== Left("expected a string, but the input is null"),
      )
    )
  }

  def testNotANumber: Result =
    Result.all(
      List(Double.NaN -> "NaN", Double.PositiveInfinity -> "Infinity", Double.NegativeInfinity -> "-Infinity").flatMap {
        case (number, text) =>
          val error = Left(s"$text is not a number of JSON at $$[1]")
          List(
            Json.encodeToString(List(1.5, number)).left.map(_.render) ==== error,
            Json.encode(List(1.5, number)).left.map(_.render) ==== error,
            Json5.encodeToString(number) ==== Right(text),
            Json5.encode(number).map(Json5.decode[Double](_)).map(_.map(_.toString)) ==== Right(Right(number.toString)),
            Json5.decodeString[Double](text).map(_.toString) ==== Right(number.toString),
          )
      }
    )

  def testNullString: Result = {
    val text: String = null
    Result.all(
      List(
        Json.encode(text).left.map(_.render) ==== Left("null is not a string at $"),
        Json5.encode(text).left.map(_.render) ==== Left("null is not a string at $"),
        Json.encodeToString(List("a", text)).left.map(_.render) ==== Left("null is not a string at $[1]"),
        Json5.encodeToString(List("a", text)).left.map(_.render) ==== Left("null is not a string at $[1]"),
      )
    )
  }

  /** Each codec must reserve the space for its own text. The text before the list moves each value to another place, so
    * that one value ends exactly after the space that the buffer has.
    */
  def testLongLists: Result = {
    def check[A](value: A, text: String)(implicit codec: Codec[A]): Result = {
      val count   = 5000 / text.length + 1
      val values  = List.fill(count)(value)
      val list    = List.fill(count)(text).mkString("[", ",", "]")
      val encoder = new Encoder[String] {
        override def write(writer: Writer, before: String): Unit = {
          Encoder[String].write(writer, before)
          Encoder[List[A]].write(writer, values)
        }
      }
      List.range(0, 50).filter { length =>
        val before = "a" * length
        new PooledCalls().encodeToString(before, Rules.json, encoder) != Right(s"\"$before\"$list")
      } ==== Nil
    }
    Result.all(
      List(
        check(Int.MinValue, "-2147483648"),
        check(Long.MinValue, "-9223372036854775808"),
        check(-0.0000015932934140125667, "-0.0000015932934140125667"),
        check(false, "false"),
        check("", "\"\""),
        check("\u0001" * 20, "\"" + "\\u0001" * 20 + "\""),
        check(List.empty[Int], "[]"),
      )
    )
  }

  def testEncodePath: Result = {
    import shop.*
    val address        = Address("a \"b\" {[,", "한글", "'", "KR")
    val item           = LineItem("s", "t", 1, 1d, List("x"))
    val order          = Order(1L, "paid", Customer(1L, "n", "e", vip = true, address), List(item, item), 1d, "c", None)
    val noText: String = null
    def path(order: Order): Either[(String, String), Unit] =
      Json.encode(order).map(_ => ()).left.map(error => (error.message, error.path.render))
    Result.all(
      List(
        path(order) ==== Right(()),
        path(order.copy(items = List(item, item.copy(unitPrice = Double.NaN)))) ====
          Left(("NaN is not a number of JSON", "$.items[1].unitPrice")),
        path(order.copy(total = Double.PositiveInfinity)) ==== Left(("Infinity is not a number of JSON", "$.total")),
        path(order.copy(items = List(item.copy(tags = List("a", "b", noText))))) ====
          Left(("null is not a string", "$.items[0].tags[2]")),
        path(order.copy(customer = order.customer.copy(address = address.copy(country = noText)))) ====
          Left(("null is not a string", "$.customer.address.country")),
        path(order.copy(status = noText)) ==== Left(("null is not a string", "$.status")),
      )
    )
  }

  def testBackAfterFailure: Result = {
    val calls        = new PooledCalls
    val reader       = PoolProbe.readerOf(calls)
    val writer       = PoolProbe.writerOf(calls)
    val bytes        = "[1,x]".getBytes(UTF_8)
    val text: String = null
    val numbers      = Codec[List[Int]]
    Result.all(
      List(
        calls.decode(bytes, 0, 5, Rules.json, options, numbers).isLeft ==== true,
        Result.assert(PoolProbe.readerOf(calls) eq reader).log("bytes"),
        calls.decode("[1,x]", Rules.json, options, numbers).isLeft ==== true,
        Result.assert(PoolProbe.readerOf(calls) eq reader).log("string"),
        calls.decode("[1]", Rules.json, options, numbers) ==== Right(List(1)),
        Result.assert(PoolProbe.readerOf(calls) eq reader).log("success"),
        calls.encode(Double.NaN, Rules.json, Encoder[Double]).isLeft ==== true,
        Result.assert(PoolProbe.writerOf(calls) eq writer).log("NaN"),
        calls.encodeToString(text, Rules.json5, Encoder[String]).isLeft ==== true,
        Result.assert(PoolProbe.writerOf(calls) eq writer).log("null"),
        calls.encodeToString(List(1), Rules.json, numbers) ==== Right("[1]"),
        Result.assert(PoolProbe.writerOf(calls) eq writer).log("success"),
      )
    )
  }

  def testUserException: Result = {
    val calls  = new PooledCalls
    val broken =
      Codec[Int].imap[Int](_ => throw new IllegalStateException("user"))(_ => throw new IllegalStateException("user"))
    val list   = Codec.listCodec(broken)

    def thrown(run: => Any): String =
      try run.toString
      catch { case error: IllegalStateException => error.getMessage }

    Result.all(
      List(
        thrown(calls.decode("[1]", Rules.json, options, list)) ==== "user",
        thrown(calls.encode(List(1), Rules.json, list)) ==== "user",
        calls.decode("[1,2]", Rules.json, options, Codec[List[Int]]) ==== Right(List(1, 2)),
        calls.encodeToString(List(1, 2), Rules.json, Codec[List[Int]]) ==== Right("[1,2]"),
      )
    )
  }

  def testNested: Result = {
    val calls             = new PooledCalls
    val numbers           = Codec[List[Int]]
    val codec: Codec[Int] = Codec[String].emap { text =>
      calls.decode(text, Rules.json, options, numbers).map(_.sum).left.map(_.message)
    }(number => calls.encodeToString(List(number, number), Rules.json, numbers).fold(_.message, identity))
    val list              = Codec.listCodec(codec)
    Result.all(
      List(
        calls.decode("[\"[1,2]\",\"[3]\"]", Rules.json, options, list) ==== Right(List(3, 3)),
        calls.encodeToString(List(1, 2), Rules.json, list) ==== Right("[\"[1,1]\",\"[2,2]\"]"),
        calls.decode("[\"[1,2]\",\"[x]\"]", Rules.json, options, list).left.map(failure) ====
          Left(Failure(9, "expected a number")),
        calls.decode("[\"[1,2]\" 1", Rules.json, options, list).left.map(failure) ==== Left(
          Failure(9, "expected , or ]")
        ),
      )
    )
  }

}
