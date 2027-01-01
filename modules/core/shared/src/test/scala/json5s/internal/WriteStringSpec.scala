package json5s.internal

import hedgehog.*
import hedgehog.runner.*
import json5s.MaxDepth

import java.nio.charset.StandardCharsets.UTF_8
import scala.util.Try

object WriteStringSpec extends Properties {

  override def tests: List[Test] = List(
    property("ASCII text", testText(ascii)),
    property("ASCII text with escapes", testText(Gen.frequency1(8 -> ascii, 1 -> escaped))),
    property("control characters and other characters that need an escape", testText(escaped)),
    property("Korean text", testText(korean)),
    property("Korean text with question marks and escapes", testText(koreanWithAscii)),
    property("characters of 2 bytes", testText(Gen.frequency1(3 -> twoBytes, 1 -> ascii))),
    property("text with U+2028 and U+2029", testText(Gen.frequency1(6 -> threeBytes, 2 -> ascii, 1 -> separator))),
    property("text with emoji", testText(Gen.frequency1(4 -> ascii, 1 -> emoji))),
    property("text with half surrogate pairs", testText(Gen.frequency1(4 -> ascii, 1 -> half, 1 -> question))),
    property("other text with half surrogate pairs", testText(Gen.frequency1(4 -> korean, 1 -> half, 1 -> question))),
    property("text of all kinds", testText(mixed)),
    property("strings, parts and numbers stay in the space that the writer checked", testDocument),
    property("a new text after another one", testStart),
    example("each character up to U+FFFF, alone and at each place around the limits", testCharacters),
    example("each length from 0 to 100, with a special character at each place", testPlaces),
    example("the escapes", testEscapes),
    example("the line separators", testLineSeparators),
    example("null has no text", testNull),
    example("the writer can go on after a failure", testAfterFailure),
    example("true and false", testBoolean),
    example("many strings in one text", testGrowth),
  )

  private def char(from: Int, to: Int): Gen[String] = Gen.int(Range.constant(from, to)).map(_.toChar.toString)

  private def ascii: Gen[String]     = char('a'.toInt, 'z'.toInt)
  private def question: Gen[String]  = Gen.constant("?")
  private def escaped: Gen[String]   = Gen.choice1(char(0, 0x1f), Gen.element1("\"", "\\", "\n", "\u007f", "/"))
  private def twoBytes: Gen[String]  = char(0x80, 0x7ff)
  private def korean: Gen[String]    = Gen.frequency1(4 -> char(0xac00, 0xd7a3), 1 -> Gen.constant(" "))
  private def separator: Gen[String] = Gen.element1("\u2028", "\u2029", "\u2027", "\u202a")
  private def half: Gen[String]      = char(0xd800, 0xdfff)

  private def threeBytes: Gen[String] = Gen.choice1(char(0x800, 0xd7ff), char(0xe000, 0xffff), char(0x2000, 0x20ff))

  private def emoji: Gen[String] =
    Gen.int(Range.constant(0x10000, 0x10ffff)).map(c => new String(Character.toChars(c)))

  private def koreanWithAscii: Gen[String] = Gen.frequency1(9 -> korean, 1 -> question, 1 -> escaped)

  private def mixed: Gen[String] =
    Gen.frequency1(
      9 -> ascii,
      2 -> char(0, 0x7f),
      2 -> twoBytes,
      3 -> korean,
      2 -> threeBytes,
      2 -> emoji,
      1 -> half,
      1 -> question,
      1 -> separator,
    )

  private def text(piece: Gen[String]): Gen[String] =
    Gen
      .frequency1(
        6 -> piece.list(Range.linear(0, 50)),
        2 -> piece.list(Range.linear(0, 300)),
        1 -> piece.list(Range.linear(0, 3000)),
      )
      .map(_.mkString)

  /** Writes the text with a room that is exact, one byte too small, zero and large.
    *
    * With an exact room or more, the writer must not make a new array.
    */
  private def check(value: String, rules: Rules, after: Int): Result = {
    val expected = SimpleStringWriter.write(value, rules)
    val exact    = expected.length + after
    val rooms    = List(exact, Math.max(exact - 1, 0), 0, exact * 6 + 100).distinct
    Result.all(
      rooms.map { room =>
        val probe = new WriterProbe(room, rules)
        probe.writer.writeText(value, after)
        // uses all of the space after the text
        List.fill(after)(()).foreach(_ => probe.writer.writePart("x"))
        Result
          .all(
            List(
              probe.bytes ==== expected ++ List.fill(after)('x'.toByte),
              probe.staysInside,
              probe.hasFirstArrayWhen(room >= exact),
            )
          )
          .log(s"room $room, exact $exact, ${rules.toString}")
      }
    )
  }

  private def checkBoth(value: String): Result =
    check(value, Rules.json, 0).and(check(value, Rules.json5, 0))

  /** The result is right, the text is still the same, and the reader gives it back. */
  def testText(piece: Gen[String]): Property =
    for {
      value <- text(piece).log("value")
      rules <- StringGens.rules.log("rules")
      after <- Gen.int(Range.linear(0, 40)).log("after")
    } yield {
      val before = value.toList
      Result.all(
        List(
          check(value, rules, after),
          value.toList ==== before,
          readBack(value, rules) ==== value,
        )
      )
    }

  private def readBack(value: String, rules: Rules): String = {
    val writer = new Writer
    writer.start(rules)
    writer.reserve(1)
    writer.writePart("\"")
    writer.writeText(value, 1)
    writer.writePart("\"")
    val input  = writer.toBytes
    val reader = new Reader
    reader.load(input, 0, input.length, rules, MaxDepth(128))
    reader.readString()
  }

  /** A thing that a generated encoder writes, with the space that it needs. */
  sealed trait Item
  object Item {
    final case class Text(value: String) extends Item
    final case class Part(value: String) extends Item

    /** A part that generated code writes. */
    final case class GeneratedPart(value: String) extends Item
    final case class AnInt(value: Int) extends Item
    final case class ALong(value: Long) extends Item
    final case class ADouble(value: Double) extends Item
    final case class ABoolean(value: Boolean) extends Item

    def text(value: String): Item      = Text(value)
    def part(value: String): Item      = Part(value)
    def generated(value: String): Item = GeneratedPart(value)
    def anInt(value: Int): Item        = AnInt(value)
    def aLong(value: Long): Item       = ALong(value)
    def aDouble(value: Double): Item   = ADouble(value)
    def aBoolean(value: Boolean): Item = ABoolean(value)

    def gen: Gen[Item] = Gen.choice1(
      WriteStringSpec.text(mixed).map(text),
      ascii.list(Range.linear(0, 30)).map(letters => part(letters.mkString)),
      ascii.list(Range.linear(1, 16)).map(letters => generated(letters.mkString)),
      Gen.choice1(Gen.int(Range.linear(-1000, 1000)), Gen.constant(Int.MinValue)).map(anInt),
      Gen.choice1(Gen.long(Range.linear(-1000L, 1000L)), Gen.constant(Long.MinValue)).map(aLong),
      Gen.element1(0.5, 19.99, 1e21, -0.0000015932934140125667, -1.1125369292536007e-308, 100.0).map(aDouble),
      Gen.boolean.map(aBoolean),
    )

    /** The space that the check before this item must cover. A string checks its own space. */
    def size(item: Item): Int = item match {
      case Text(_) => 0
      case Part(value) => value.length
      case GeneratedPart(value) => value.length
      case AnInt(_) => TextSize.MostIntBytes
      case ALong(_) => TextSize.MostLongBytes
      case ADouble(_) => TextSize.MostDoubleBytes
      case ABoolean(_) => TextSize.MostBooleanBytes
    }

    def expected(item: Item, rules: Rules): List[Byte] = item match {
      case Text(value) => SimpleStringWriter.write(value, rules)
      case Part(value) => value.getBytes(UTF_8).toList
      case GeneratedPart(value) => value.getBytes(UTF_8).toList
      case AnInt(value) => value.toString.getBytes(UTF_8).toList
      case ALong(value) => value.toString.getBytes(UTF_8).toList
      case ADouble(value) => SimpleNumberWriter.write(value).getBytes(UTF_8).toList
      case ABoolean(value) => value.toString.getBytes(UTF_8).toList
    }

    /** `after` is the space up to the next string. */
    def write(item: Item, writer: Writer, after: Int): Unit = item match {
      case Text(value) => writer.writeText(value, after)
      case Part(value) => writer.writePart(value)
      case GeneratedPart(value) => WriterProbe.writeGeneratedPart(writer, value)
      case AnInt(value) => writer.writeInt(value)
      case ALong(value) => writer.writeLong(value)
      case ADouble(value) => writer.writeDouble(value)
      case ABoolean(value) => writer.writeBoolean(value)
    }
  }

  /** The space up to the next string. */
  private def spaceBefore(items: List[Item]): Int =
    items
      .takeWhile {
        case Item.Text(_) => false
        case Item.Part(_) | Item.GeneratedPart(_) | Item.AnInt(_) | Item.ALong(_) | Item.ADouble(_) |
             Item.ABoolean(_) =>
          true
      }
      .map(Item.size)
      .sum

  private def writeAll(items: List[Item], writer: Writer): Unit = {
    writer.reserve(spaceBefore(items))
    items.zip(items.tails.drop(1).toList).foreach { case (item, rest) => Item.write(item, writer, spaceBefore(rest)) }
  }

  /** The first array has every size from too small to large enough. */
  def testDocument: Property =
    for {
      items <- Item.gen.list(Range.linear(0, 12)).log("items")
      rules <- StringGens.rules.log("rules")
      room  <- Gen.int(Range.linear(0, 3000)).log("room")
    } yield {
      val probe = new WriterProbe(room, rules)
      writeAll(items, probe.writer)
      Result.all(
        List(
          probe.bytes ==== items.flatMap(Item.expected(_, rules)),
          probe.staysInside,
        )
      )
    }

  def testStart: Property =
    for {
      texts <- Gen.list(text(mixed), Range.linear(1, 5)).log("texts")
      rules <- StringGens.rules.list(Range.singleton(5)).log("rules")
    } yield {
      val writer = new Writer
      Result.all(
        texts.zip(rules).map {
          case (value, format) =>
            writer.start(format)
            writer.writeText(value, 0)
            writer.toBytes.toList ==== SimpleStringWriter.write(value, format)
        }
      )
    }

  def testCharacters: Result = {
    val wrong = for {
      code   <- List.range(0, 0x10000)
      rules  <- List(Rules.json, Rules.json5)
      before <- List("", "abcdefghijklmno", "가나다라마")
      value   = s"$before${code.toChar.toString}"
      writer  = new Writer
      _       = writer.start(rules)
      _       = writer.writeText(value, 0)
      isRight = java.util.Arrays.equals(writer.toBytes, SimpleStringWriter.write(value, rules).toArray)
      if !isRight
    } yield (code.toHexString, before, rules)
    wrong ==== Nil
  }

  def testPlaces: Result = {
    val specials =
      List("\"", "\\", "\n", "\u0001", "?", "\ud83d", "\ude00", "\ud83d\ude00", "é", "한", "\u2028", "\u2029")
    val failed   = for {
      length  <- List.range(0, 101)
      special <- specials
      place   <- List.range(0, length + 1)
      filler  <- List("a", "한")
      if filler == "a" || length < 40
      value  = filler * place + special + filler * (length - place)
      result = checkBoth(value)
      if !result.success
    } yield result
    Result.all(failed.take(3)).and(Result.all(List.range(0, 101).map(length => checkBoth("a" * length))))
  }

  /** The text, which must be the same as string and as bytes. */
  private def written(value: String, rules: Rules): String = {
    val writer = new Writer
    writer.start(rules)
    writer.writeText(value, 0)
    val text   = new String(writer.toBytes, UTF_8)
    if (writer.toText == text) text else s"toText gives ${writer.toText}"
  }

  /** The texts do not come from code of this project. */
  def testEscapes: Result =
    Result.all(
      for {
        rules             <- List(Rules.json, Rules.json5)
        // a short text, and a text that takes the way for long ones
        filler            <- List("", "abcdefghijklmnopqrstuvwxyz")
        (value, expected) <- List(
                               "\"\\\b\f\n\r\t"           -> "\\\"\\\\\\b\\f\\n\\r\\t",
                               "\u0000\u0001\u000b\u001f" -> "\\u0000\\u0001\\u000b\\u001f",
                               "/'\u007f<é한😀"            -> "/'\u007f<é한😀",
                               "\ud800"                   -> "\\ud800",
                               "\udfff?\udbff"            -> "\\udfff?\\udbff",
                               "\ude00\ud83d"             -> "\\ude00\\ud83d",
                               "\ud83d\ud83d\ude00"       -> "\\ud83d😀",
                               "한?\ud800"                 -> "한?\\ud800",
                             )
      } yield written(filler + value + filler, rules) ==== filler + expected + filler
    )

  def testLineSeparators: Result =
    Result.all(
      List("", "abcdefghijklmnopqrstuvwxyz", "가나다라마바사아자차카타파하").flatMap { filler =>
        val value = s"$filler\u2027\u2028\u2029\u202a$filler"
        List(
          written(value, Rules.json) ==== value,
          written(value, Rules.json5) ==== s"$filler\u2027\\u2028\\u2029\u202a$filler",
        )
      }
    )

  /** The failure and its message, or the text. */
  private def failure(write: => Unit): Either[String, Unit] =
    Try(write).toEither.left.map {
      case failed: WriteFailure => failed.getMessage
      case other => other.toString
    }

  @SuppressWarnings(Array("org.wartremover.warts.Null"))
  def testNull: Result =
    Result.all(
      List(Rules.json, Rules.json5).map { rules =>
        val writer = new Writer
        writer.start(rules)
        failure(writer.writeText(null, 0)) ==== Left("null is not a string")
      }
    )

  def testAfterFailure: Result = {
    val probe  = new WriterProbe(100, Rules.json)
    val writer = probe.writer
    writer.reserve(1 + TextSize.MostDoubleBytes)
    writer.writePart("[")
    val failed = failure(writer.writeDouble(Double.NegativeInfinity))
    writer.start(Rules.json5)
    writer.reserve(TextSize.MostDoubleBytes)
    writer.writeDouble(Double.NegativeInfinity)
    writer.writeText("a\u2028", 0)
    Result.all(
      List(
        failed ==== Left("-Infinity is not a number of JSON"),
        new String(writer.toBytes, UTF_8) ==== "-Infinitya\\u2028",
        probe.staysInside,
      )
    )
  }

  def testBoolean: Result = {
    val writer = new Writer
    writer.start(Rules.json)
    writer.reserve(2 * TextSize.MostBooleanBytes)
    writer.writeBoolean(true)
    writer.writeBoolean(false)
    new String(writer.toBytes, UTF_8) ==== "truefalse"
  }

  def testGrowth: Result = {
    val values = List.range(0, 2000).map(i => s"값 $i ${"x" * (i % 50)}\n")
    val writer = new Writer
    writer.start(Rules.json)
    values.foreach(writer.writeText(_, 0))
    writer.toBytes.toList ==== values.flatMap(SimpleStringWriter.write(_, Rules.json))
  }

}
