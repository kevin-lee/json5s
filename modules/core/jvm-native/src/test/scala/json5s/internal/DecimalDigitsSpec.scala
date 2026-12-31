package json5s.internal

import hedgehog.*
import hedgehog.runner.*

import java.nio.charset.StandardCharsets.ISO_8859_1

object DecimalDigitsSpec extends Properties {

  override def tests: List[Test] = List(
    property("the number of 8 digits", testJoin),
    property("8 digits of a number", testSplit),
    example("the first byte that is not a digit", testNotDigits),
    example("the powers of ten", testPowers),
  )

  private def valuesOf(text: Array[Byte]): Long = DecimalDigits.values(Mem.getLong(text, 0))

  def testJoin: Property =
    for {
      number <- Gen.int(Range.linear(0, 99999999)).log("number")
    } yield DecimalDigits.join(valuesOf("%08d".format(number).getBytes(ISO_8859_1))) ==== number.toLong

  def testSplit: Property =
    for {
      number <- Gen.int(Range.linear(0, 99999999)).log("number")
    } yield DecimalDigits.split(number) ==== valuesOf("%08d".format(number).getBytes(ISO_8859_1))

  /** Every byte at every place, with bytes after it that can cause a carry. */
  def testNotDigits: Result =
    Result.all(
      for {
        place <- List.range(0, 8)
        byte  <- List.range(0, 256)
        digit <- List('0', '9')
        other <- List(byte.toByte, '9'.toByte, 0xff.toByte)
      } yield {
        val text     = Array.fill(place)(digit.toByte) ++ Array.fill(8 - place)(other)
        text(place) = byte.toByte
        val expected = text.indexWhere(b => b < '0' || b > '9') match {
          case -1 => 8
          case index => index
        }
        WordTest.firstMarked(DecimalDigits.notDigits(valuesOf(text))) ==== expected
      }
    )

  def testPowers: Result =
    DecimalDigits.powers.toList ==== List.iterate(BigInt(1), 19)(_ * 10).map(_.toLong)

}
