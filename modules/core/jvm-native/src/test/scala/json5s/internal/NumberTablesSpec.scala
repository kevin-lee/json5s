package json5s.internal

import hedgehog.*
import hedgehog.runner.*

import java.math.{BigDecimal, BigInteger}
import java.nio.charset.StandardCharsets.ISO_8859_1
import java.util.SplittableRandom

/** The parts of the numbers that Scala.js does not have, because its engine reads and prints doubles. */
object NumberTablesSpec extends Properties {

  override def tests: List[Test] = List(
    property("a number after another one in an array", testSequence),
    example("the logarithms", testLogarithms),
    example("few numbers with more than 19 digits need a big number", testUndecided),
    example("the table is equal to a computation with big integers", testTable),
  )

  /** The next text overwrites the excess bytes of the text before it. */
  def testSequence: Property =
    for {
      first  <- NumberGens.long(64).log("first")
      second <- Gen.double(Range.constant(-1e6, 1e6)).log("second")
      third  <- NumberGens.long(32).map(_.toInt).log("third")
    } yield {
      val bytes = new Array[Byte](80)
      val a     = NumberWriter.writeLong(bytes, 0, first)
      val b     = NumberWriter.writeDouble(bytes, a, second, Rules.json)
      val c     = NumberWriter.writeInt(bytes, b, third)
      val texts = List(
        BigInteger.valueOf(first).toString,
        SimpleNumberWriter.write(second),
        BigInteger.valueOf(third.toLong).toString,
      )
      new String(bytes, 0, c, ISO_8859_1) ==== texts.mkString
    }

  /** The number of digits before the point, minus 1. It is negative for numbers below 1. */
  private def log10(value: BigDecimal): Int = value.precision - value.scale - 1

  def testLogarithms: Result =
    Result.all(List.range(-1074, 972).flatMap { power =>
      val two   = new BigDecimal(2)
      val value = if (power >= 0) two.pow(power) else BigDecimal.ONE.divide(two.pow(-power))
      List(
        NumberWriter.log10OfTwo(power) ==== log10(value),
        NumberWriter.log10OfThreeQuarters(power) ==== log10(value.multiply(new BigDecimal("0.75"))),
      )
    })

  /** A comparison with big numbers takes much longer, so this checks the speed, not the value. */
  def testUndecided: Result = {
    val source    = new SplittableRandom(13L)
    val undecided = Iterator
      .fill(10000)((1000000000000000000L + source.nextLong(8000000000000000000L), source.nextInt(600) - 320))
      .count { case (digits, power) => Doubles.fromFirstDigits(digits, power).isNaN }
    Result.assert(undecided < 100).log(s"${undecided.toString} of 10000")
  }

  /** 10^power * 2^shift, rounded up to a whole number of 128 bits, as `high * 2^64 - low`. */
  def testTable: Result =
    PowersOfTen.table.toList ==== List.range(PowersOfTen.Lowest, PowersOfTen.Highest + 1).flatMap { power =>
      val size          = BigInteger.TEN.pow(Math.abs(power))
      val (top, bottom) = if (power >= 0) (size, BigInteger.ONE) else (BigInteger.ONE, size)
      val shift         = 128 - top.bitLength + bottom.bitLength
      val rounded       = List(shift - 1, shift).map(roundUp(top, bottom, _)).filter(_.bitLength == 128)
      rounded.take(1).flatMap { value =>
        val high = roundUp(value, BigInteger.ONE, -64)
        List(high.longValue, high.shiftLeft(64).subtract(value).longValue)
      }
    }

  private def roundUp(top: BigInteger, bottom: BigInteger, shift: Int): BigInteger = {
    val parts = top.shiftLeft(Math.max(shift, 0)).divideAndRemainder(bottom.shiftLeft(Math.max(-shift, 0)))
    if (parts(1).signum == 0) parts(0) else parts(0).add(BigInteger.ONE)
  }

}
