package json5s.internal

import hedgehog.*
import hedgehog.runner.*

object WordTestSpec extends Properties {

  /** A test on 8 bytes, and the same test on one byte from 0 to 255. */
  final case class Case(name: String, word: Long => Long, byte: Int => Boolean)

  private def controlOrBackslash(b: Int): Boolean = b < 0x20 || b == '\\'

  private val ignoresNonAscii =
    Case("doubleQuotesIgnoreNonAscii", WordTest.doubleQuotesIgnoreNonAscii(_), b => controlOrBackslash(b) || b == '"')

  private val ignoresNonAsciiInSingleQuotes =
    Case("singleQuotesIgnoreNonAscii", WordTest.singleQuotesIgnoreNonAscii(_), b => controlOrBackslash(b) || b == '\'')

  private val cases = List(
    Case("doubleQuotes", WordTest.doubleQuotes(_), b => controlOrBackslash(b) || b == '"' || b >= 0x80),
    Case("singleQuotes", WordTest.singleQuotes(_), b => controlOrBackslash(b) || b == '\'' || b >= 0x80),
    ignoresNonAscii,
    ignoresNonAsciiInSingleQuotes,
    Case("zeros", WordTest.zeros(_), _ == 0),
  )

  override def tests: List[Test] =
    cases.flatMap(c =>
      List(
        property(s"${c.name}: the lowest marked byte of random words", testLowest(c, WordGens.randomWord)),
        property(s"${c.name}: the lowest marked byte of mostly ASCII words", testLowest(c, WordGens.asciiWord)),
        example(s"${c.name}: each byte value at each place", testEachByte(c)),
      )
    ) ++ List(
      property("doubleQuotesIgnoreNonAscii marks all bytes right", testAllMarks(ignoresNonAscii)),
      property("singleQuotesIgnoreNonAscii marks all bytes right", testAllMarks(ignoresNonAsciiInSingleQuotes)),
    )

  /** The place of the first byte that the simple test accepts, or 8. */
  private def lowest(c: Case, bytes: List[Byte]): Int =
    bytes.indexWhere(b => c.byte(b & 0xff)) match {
      case -1 => 8
      case i => i
    }

  private def marksOnlyHighBits(mask: Long): Result = (mask & ~WordTest.HighBits) ==== 0L

  def testLowest(c: Case, gen: Gen[List[Byte]]): Property =
    for {
      bytes <- gen.log("bytes")
    } yield {
      val mask = c.word(WordGens.join(bytes))
      Result.all(List(WordTest.firstMarked(mask) ==== lowest(c, bytes), marksOnlyHighBits(mask)))
    }

  def testEachByte(c: Case): Result = {
    val wrong =
      for {
        b <- List.range(0, 256)
        i <- List.range(0, 8)
        bytes = List.fill(8)('a'.toByte).updated(i, b.toByte)
        if WordTest.firstMarked(c.word(WordGens.join(bytes))) != lowest(c, bytes)
      } yield (b, i)
    wrong ==== Nil
  }

  def testAllMarks(c: Case): Property =
    for {
      bytes <- WordGens.eightBytes.log("bytes")
    } yield c.word(WordGens.join(bytes)) ====
      WordGens.join(bytes.map(b => if (c.byte(b & 0xff)) 0x80.toByte else 0.toByte))

}
