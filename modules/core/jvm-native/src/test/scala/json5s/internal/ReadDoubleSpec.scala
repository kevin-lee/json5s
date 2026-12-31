package json5s.internal

import hedgehog.*
import hedgehog.runner.*
import json5s.MaxDepth

import java.math.{BigDecimal, BigInteger}
import java.nio.charset.StandardCharsets.ISO_8859_1
import java.util.SplittableRandom

/** Compares doubles with the Java library. The environment variable `JSON5S_DOUBLES` is the number of random doubles.
  *
  * This is the full run, on the JVM and on Scala Native:
  * {{{
  * JSON5S_DOUBLES=6000000 sbt "coreJVM/testOnly json5s.internal.ReadDoubleSpec"
  * JSON5S_DOUBLES=6000000 sbt "coreNative/testOnly json5s.internal.ReadDoubleSpec"
  * }}}
  */
object ReadDoubleSpec extends Properties {

  private val count: Int = sys.env.get("JSON5S_DOUBLES").flatMap(_.toIntOption).getOrElse(60000)

  override def tests: List[Test] = List(
    example(s"${count.toString} random doubles", testRandomDoubles),
    example(s"${count.toString} random digits with a random exponent", testRandomDigits),
    example("the limits of all powers of two", testPowersOfTwo),
    example("the middle between two doubles, with all digits", testMiddles),
    example("all powers of ten with 1 to 19 digits", testPowersOfTen),
    example("few numbers with more than 19 digits need a big number", testUndecided),
    example("the table is equal to a computation with big integers", testTable),
    example("the simple reader rounds as the Java library does", testSimpleReader),
  )

  private val reader = new Reader

  /** An error message when the text gives another double than `expected`. */
  private def difference(text: String, expected: Double): Option[String] = {
    val input  = text.getBytes(ISO_8859_1)
    reader.load(input, 0, input.length, Rules.json, MaxDepth(128))
    val actual = reader.readDouble()
    if (
      java.lang.Double.doubleToLongBits(actual) == java.lang.Double.doubleToLongBits(expected) &&
      reader.position == input.length
    ) None
    else Some(s"$text: ${actual.toString}, expected ${expected.toString}")
  }

  private def allEqual(cases: Iterator[(String, Double)]): Result =
    cases.flatMap { case (text, expected) => difference(text, expected).iterator }.take(5).toList ==== Nil

  private def equalToJavaLibrary(texts: Iterator[String]): Result =
    allEqual(texts.map(text => (text, java.lang.Double.parseDouble(text))))

  private def random(seed: Long): SplittableRandom = new SplittableRandom(seed)

  /** A third each: any bits, between 0 and 1, and prices. */
  def testRandomDoubles: Result = {
    val source = random(10L)
    equalToJavaLibrary(Iterator.tabulate(count) { index =>
      val value = index % 3 match {
        case 0 => java.lang.Double.longBitsToDouble(source.nextLong())
        case 1 => source.nextDouble()
        case _ => source.nextInt(100000000) / 100.0
      }
      if (value.isNaN || value.isInfinite) "0"
      else if (index % 2 == 0) value.toString
      else if (Math.abs(value) > 1e-30 && Math.abs(value) < 1e30) new BigDecimal(value.toString).toPlainString
      else value.toString
    })
  }

  /** 1 to 40 digits. Most of them are not the text of a double, so they are nearer to the middle between two doubles. */
  def testRandomDigits: Result = {
    val source = random(11L)
    equalToJavaLibrary(Iterator.tabulate(count) { index =>
      val length = 1 + source.nextInt(if (index % 4 == 0) 40 else 19)
      val digits = Iterator.fill(length)(('0' + source.nextInt(10)).toChar).mkString
      val text   = digits.dropWhile(_ == '0')
      val whole  = if (text.isEmpty) "0" else text
      index % 3 match {
        case 0 => s"${whole}e${(source.nextInt(700) - 370).toString}"
        case 1 => s"${whole.take(1)}.${digits}E${(source.nextInt(60) - 30).toString}"
        case _ => s"-${whole.take(1 + source.nextInt(whole.length))}.$digits"
      }
    })
  }

  private def powersOfTwo: Iterator[Double] = Iterator.range(-1074, 1024).map(Math.scalb(1.0, _))

  /** The last text of a value has all its digits, up to 767. */
  def testPowersOfTwo: Result =
    allEqual(
      powersOfTwo
        .flatMap(value => Iterator(value, Math.nextUp(value), Math.nextDown(value)))
        .flatMap { value =>
          Iterator(
            (value.toString, value),
            (s"-${value.toString}", -value),
            (new BigDecimal(value).toString, value),
          )
        }
    )

  /** The exact middle has up to 767 digits. The last bit of one of the two doubles is even, and that one wins. A digit
    * after the middle changes the result.
    *
    * This does not use the Java library, because `strtod` of macOS 27 ends the process for some of these texts.
    */
  def testMiddles: Result = {
    val source = random(12L)
    val values = powersOfTwo ++ Iterator.fill(500)(
      java.lang.Double.longBitsToDouble(source.nextLong() & 0x7fffffffffffffffL)
    )
    allEqual(
      values
        .filter(value => value <= Double.MaxValue)
        .flatMap(value => Iterator(value, Math.nextDown(value)))
        .flatMap { value =>
          val above   = Math.nextUp(value)
          val isEven  = (java.lang.Double.doubleToLongBits(value) & 1L) == 0L
          val even    = if (isEven) value else above
          val half    = new BigDecimal(Math.ulp(value)).divide(new BigDecimal(2))
          val middle  = new BigDecimal(value).add(half)
          val digits  = middle.unscaledValue.toString
          val power   = -middle.scale
          val smaller = middle.unscaledValue.subtract(BigInteger.ONE).toString
          val zeros   = "0" * 800
          Iterator(
            (s"${digits}e${power.toString}", even),
            (s"${digits}0000000000e${(power - 10).toString}", even),
            (s"${digits}0000000001e${(power - 10).toString}", above),
            (s"${digits}${zeros}1e${(power - 801).toString}", above),
            (
              s"${smaller}e${power.toString}",
              if (digits.length > 17) value else java.lang.Double.parseDouble(s"${smaller}e${power.toString}")
            ),
            (s"${smaller}9999999999e${(power - 10).toString}", value),
          )
        }
    )
  }

  def testPowersOfTen: Result =
    equalToJavaLibrary(
      for {
        power  <- Iterator.range(-345, 312)
        digits <- Iterator(
                    "1",
                    "2",
                    "5",
                    "9",
                    "17",
                    "9007199254740992",
                    "9007199254740993",
                    "9223372036854775807",
                    "9223372036854775808",
                    "9999999999999999999",
                    "18446744073709551615",
                    "18446744073709551616"
                  )
      } yield s"${digits}e${power.toString}"
    )

  /** A comparison with big numbers takes much longer, so this checks the speed, not the value. */
  def testUndecided: Result = {
    val source    = random(13L)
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

  def testSimpleReader: Result = {
    val source = random(14L)
    Iterator
      .fill(5000)((source.nextLong() >>> source.nextInt(64), source.nextInt(700) - 370))
      .map {
        case (digits, power) =>
          val text = s"${java.lang.Long.toUnsignedString(digits)}e${power.toString}"
          (
            text,
            SimpleNumberReader.nearest(
              new BigInteger(java.lang.Long.toUnsignedString(digits)),
              BigInteger.valueOf(power.toLong)
            ),
            java.lang.Double.parseDouble(text),
          )
      }
      .filter { case (_, actual, expected) => actual != expected }
      .take(5)
      .toList ==== Nil
  }

}
