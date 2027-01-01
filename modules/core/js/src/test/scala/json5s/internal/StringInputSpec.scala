package json5s.internal

import hedgehog.*
import hedgehog.runner.*
import json5s.{JsonPath, MaxDepth}
import json5s.internal.SimpleReader.Failure

import java.nio.charset.StandardCharsets.UTF_8

/** A string as input, and the parts that only the reader for Scala.js has. The shared tests use bytes. */
object StringInputSpec extends Properties {

  override def tests: List[Test] = List(
    property("documents of JSON", testDocuments(Rules.json)),
    property("documents of JSON5", testDocuments(Rules.json5)),
    property("a failure counts characters for a string and bytes for an array", testPositions).withTests(1000),
    property("one error in a string has the right place", testLocate),
    example("half of a surrogate pair stays as it is", testHalfPair),
    example("half of a surrogate pair outside a text is an error", testHalfPairOutside),
    example("a string after malformed bytes, and bytes after a string", testReuse),
    example("the first byte of the next value", testNextByte),
    example("a range outside the array", testRange),
    example("loading does not change the array", testUnchanged),
    example("long texts with one other character at each place around the limits", testLongTexts),
    example("a codec can compare the characters of a key", testCompare),
  )

  private def attempt[A](run: => A): Either[Failure, A] =
    try Right(run)
    catch {
      case failure: ReadFailure => Left(Failure(failure.position, failure.getMessage))
    }

  private def tree(reader: Reader, rules: Rules): Either[Failure, Tree] = attempt {
    reader.skipSpace()
    val tree = Tree.read(reader, rules)
    reader.readEnd()
    tree
  }

  private def skipped(reader: Reader): Either[Failure, Unit] = attempt {
    reader.skipSpace()
    reader.skipValue()
    reader.readEnd()
  }

  private def readText(text: String, rules: Rules): Either[Failure, Tree] = {
    val reader = new Reader
    reader.load(text, rules, MaxDepth(128))
    tree(reader, rules)
  }

  private def skipText(text: String, rules: Rules): Either[Failure, Unit] = {
    val reader = new Reader
    reader.load(text, rules, MaxDepth(128))
    skipped(reader)
  }

  private def testDocuments(rules: Rules): Property =
    for {
      document <- DocumentGens.document(rules).log("document")
    } yield {
      val reader = new Reader
      reader.load(document.text, rules, MaxDepth(128))
      Result.all(
        List(
          tree(reader, rules) ==== Right(document.tree),
          reader.position ==== document.text.length,
          skipText(document.text, rules) ==== Right(()),
        )
      )
    }

  /** The simple reader gives the position in bytes. */
  def testPositions: Property =
    for {
      rules <- StringGens.rules.log("rules")
      input <- DocumentGens.almost(rules).log("input")
    } yield {
      // malformed bytes become U+FFFD here
      val text                               = new String(input, UTF_8)
      val bytes                              = text.getBytes(UTF_8)
      def inBytes(failure: Failure): Failure =
        Failure(text.substring(0, failure.position).getBytes(UTF_8).length, failure.message)
      val expected                           = SimpleDocumentReader.read(bytes, 0, bytes.length, rules, 128)
      Result.all(
        List(
          readText(text, rules).left.map(inBytes) ==== expected,
          skipText(text, rules).left.map(inBytes) ==== expected.map(_ => ()),
        )
      )
    }

  def testLocate: Property =
    for {
      rules  <- StringGens.rules.log("rules")
      broken <- BrokenDocumentGens.broken(rules).log("broken")
    } yield readText(broken.text, rules) match {
      case Left(Failure(position, message)) =>
        val error = Locate.inString(broken.text, new ReadFailure(position, message))
        Result.all(
          List(
            error.message ==== broken.message,
            error.path ==== JsonPath(broken.steps),
            error.position ==== broken.before.length,
          )
        )
      case Right(tree) => Result.failure.log(s"no failure: ${tree.toString}")
    }

  def testHalfPair: Result =
    Result.all(
      for {
        text  <- List("\ud800", "a\udc00b", "\udc00\ud800", "\ud800\ud800\udc00", "한\ud83d\\n")
        quote <- List("\"", "'")
        source = s"$quote$text$quote"
        value  = text.replace("\\n", "\n")
        writer = new Writer
        _      = writer.start(Rules.json)
        _      = writer.writeText(value, 0)
      } yield Result.all(
        List(
          readText(source, Rules.json5) ==== Right(Tree.Text(value)),
          skipText(source, Rules.json5) ==== Right(()),
          // the escape of the writer gives the same text back
          readText(s"\"${writer.toText}\"", Rules.json) ==== Right(Tree.Text(value)),
        )
      )
    )

  def testHalfPairOutside: Result =
    Result.all(
      List(
        readText("\udc00", Rules.json) ==== Left(Failure(0, "expected a value")),
        readText("[1\ud800]", Rules.json5) ==== Left(Failure(2, "expected , or ]")),
        readText("{\udc80:1}", Rules.json5) ==== Left(Failure(1, "expected a key")),
        readText("{a\udc80:1}", Rules.json5) ==== Left(Failure(2, "expected :")),
      )
    )

  def testReuse: Result = {
    val reader    = new Reader
    val malformed = Array[Byte]('"', -1, '"')
    Result.all(
      List.range(0, 2).flatMap { _ =>
        reader.load(malformed, 0, 3, Rules.json, MaxDepth(1))
        val first  = tree(reader, Rules.json)
        // 4 characters and 6 bytes before the error
        reader.load("\"한\" 1", Rules.json, MaxDepth(1))
        val second = tree(reader, Rules.json)
        reader.load("[한,".getBytes(UTF_8), 0, 5, Rules.json, MaxDepth(1))
        val third  = attempt { val _ = reader.openArray(); reader.skipValue() }
        reader.load("\"한\" 1".getBytes(UTF_8), 0, 7, Rules.json, MaxDepth(1))
        val fourth = tree(reader, Rules.json)
        List(
          first ==== Left(Failure(1, "expected valid UTF-8")),
          second ==== Left(Failure(4, "expected the end of the input")),
          third ==== Left(Failure(1, "expected a value")),
          fourth ==== Left(Failure(6, "expected the end of the input")),
        )
      }
    )
  }

  def testNextByte: Result = {
    val reader    = new Reader
    val codes     = List.range(1, 0x110000, 7) ++ List(0x7f, 0x80, 0x7ff, 0x800, 0xffff, 0x10000, 0x10ffff)
    val wrong     = codes.filterNot(code => code >= 0xd800 && code <= 0xdfff).filterNot { code =>
      val text = new String(Character.toChars(code))
      reader.load(text, Rules.json, MaxDepth(1))
      text.getBytes(UTF_8).headOption.contains(reader.nextByte)
    }
    val malformed = List.range(0x80, 0x100).filter { byte =>
      reader.load(Array(byte.toByte), 0, 1, Rules.json, MaxDepth(1))
      reader.nextByte != byte.toByte
    }
    reader.load("", Rules.json, MaxDepth(1))
    Result.all(List(wrong ==== Nil, malformed ==== Nil, reader.nextByte ==== 0.toByte))
  }

  def testRange: Result = {
    val reader = new Reader
    val input  = Array[Byte]('1', '2', '3')
    Result.all(
      List((-1, 2), (0, 4), (2, 1), (4, 4)).map {
        case (from, until) =>
          val failed =
            try { reader.load(input, from, until, Rules.json, MaxDepth(1)); false }
            catch { case _: IndexOutOfBoundsException => true }
          Result.assert(failed).log(s"from ${from.toString} until ${until.toString}")
      }
    )
  }

  def testUnchanged: Result = {
    val input  = "[\"한\",1]".getBytes(UTF_8)
    val before = input.toList
    val reader = new Reader
    reader.load(input, 0, input.length, Rules.json, MaxDepth(1))
    // the reader has its own text
    input(1) = 'x'
    val result = tree(reader, Rules.json)
    Result.all(
      List(
        result ==== Right(Tree.Arr(List(Tree.Text("한"), Tree.number(1)))),
        input.toList ==== before.updated(1, 'x'.toByte),
      )
    )
  }

  /** A long text goes through a regular expression of the engine. */
  def testLongTexts: Result =
    Result.all(
      for {
        length  <- List(99, 100, 101, 102, 130, 205, 310)
        filler  <- List("a", "한")
        special <- List("", "\\n", "\\u0041", "\\\n", "\n", "\u0001", "\"", "'", "\u2028", "😀")
        place   <- List(0, 1, 98, 99, 100, 101, 102, 200, 201, 202, length).distinct.filter(_ <= length)
        quote   <- List("\"", "'")
        source = s"$quote${filler * place}$special${filler * (length - place)}$quote"
        rules <- if (quote == "'") List(Rules.json5) else List(Rules.json, Rules.json5)
      } yield {
        val input  = source.getBytes(UTF_8)
        val reader = new Reader
        reader.load(input, 0, input.length, rules, MaxDepth(1))
        val actual = attempt(reader.readString()).map(text => SimpleReader.Success(text, reader.position))
        (actual ==== SimpleReader.read(input, 0, input.length, rules)).log(s"$length $filler $special $place $quote")
      }
    )

  def testCompare: Result = {
    val reader = new Reader
    reader.load("{\"a\":1}", Rules.json, MaxDepth(1))
    val _      = reader.openObject()
    val at     = reader.nextPlace
    val isKey  = reader.source.startsWith("\"a\":", at) && reader.advance(4)
    val value  = reader.readInt()
    Result.all(
      List(
        isKey ==== true,
        at ==== 1,
        value ==== 1,
        reader.nextPlace ==== 6,
        reader.nextField() ==== false,
        reader.nextPlace ==== reader.source.length,
      )
    )
  }

}
