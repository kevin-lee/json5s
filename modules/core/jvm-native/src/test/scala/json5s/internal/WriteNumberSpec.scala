package json5s.internal

import hedgehog.*
import hedgehog.runner.*
import json5s.MaxDepth

import java.math.{BigDecimal, BigInteger}
import java.nio.charset.StandardCharsets.ISO_8859_1

object WriteNumberSpec extends Properties {

  override def tests: List[Test] = List(
    property("any Int", testInt),
    property("any Long", testLong),
    property("any double", testDouble),
    property("a decimal number with few digits", testDecimal),
    property("a number after another one", testSequence),
    example("integers with every number of digits, at the limits", testIntegerLimits),
    example("the text of doubles in the format of ECMAScript", testFormat),
    example("the longest texts", testLongest),
    example("whole doubles at the limits", testWholeDoubles),
    example("all prices with up to 3 decimals below 100", testPrices),
    example("the limit of the way for 3 decimals", testThreeDecimals),
    example("digits that are almost a multiple of a power of ten", testAlmostMultiples),
    example("NaN and the infinities in JSON5", testNotFiniteInJson5),
    example("NaN and the infinities are errors in JSON", testNotFiniteInJson),
    example("the logarithms", testLogarithms),
  )

  /** Every number of bits is equally frequent, so short and long numbers are too. */
  private def genLong(bits: Int): Gen[Long] =
    for {
      size  <- Gen.int(Range.constant(0, bits))
      value <- Gen.long(Range.constant(Long.MinValue, Long.MaxValue))
    } yield if (size == 0) 0L else value >> (64 - size)

  def testInt: Property =
    for {
      value <- genLong(32).map(_.toInt).log("value")
    } yield NumberText.int(value) ==== Right(BigInteger.valueOf(value.toLong).toString)

  def testLong: Property =
    for {
      value <- genLong(64).log("value")
    } yield NumberText.long(value) ==== Right(BigInteger.valueOf(value).toString)

  private def isRight(value: Double): Result =
    Result
      .all(
        List(Rules.json, Rules.json5)
          .map(rules => NumberText.double(value, rules) ==== Right(SimpleNumberWriter.write(value))) :+
          (java.lang.Double.doubleToLongBits(read(SimpleNumberWriter.write(value))) ====
            java.lang.Double.doubleToLongBits(value))
      )
      .log(value.toString)

  /** `Reader` does not share the code of `SimpleNumberWriter`. */
  private def read(text: String): Double = {
    val reader = new Reader
    val input  = text.getBytes(ISO_8859_1)
    reader.load(input, 0, input.length, Rules.json, MaxDepth(128))
    reader.readDouble()
  }

  private def isFinite(value: Double): Boolean = !value.isNaN && !value.isInfinite

  def testDouble: Property =
    for {
      bits <- Gen.long(Range.constant(Long.MinValue, Long.MaxValue)).log("bits")
    } yield {
      val value = java.lang.Double.longBitsToDouble(bits)
      if (isFinite(value)) isRight(value) else Result.success
    }

  def testDecimal: Property =
    for {
      digits <- genLong(64).log("digits")
      power  <- Gen.int(Range.linearFrom(0, -30, 30)).log("power")
    } yield isRight(new BigDecimal(BigInteger.valueOf(digits), -power).doubleValue)

  /** The next text overwrites the excess bytes of the text before it. */
  def testSequence: Property =
    for {
      first  <- genLong(64).log("first")
      second <- Gen.double(Range.constant(-1e6, 1e6)).log("second")
      third  <- genLong(32).map(_.toInt).log("third")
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

  private def around(value: BigInteger): List[BigInteger] =
    List(value.subtract(BigInteger.ONE), value, value.add(BigInteger.ONE)).flatMap(number =>
      List(number, number.negate)
    )

  def testIntegerLimits: Result = {
    val numbers =
      (List.range(0, 20).map(BigInteger.TEN.pow) ++ List.range(0, 64).map(BigInteger.ONE.shiftLeft)).flatMap(around)
    val longs   = numbers.filter(_.bitLength < 64)
    val ints    = numbers.filter(_.bitLength < 32)
    Result.all(
      longs.map(number => NumberText.long(number.longValue) ==== Right(number.toString)) ++
        ints.map(number => NumberText.int(number.intValue) ==== Right(number.toString)) ++
        List(
          NumberText.long(Long.MinValue) ==== Right("-9223372036854775808"),
          NumberText.long(Long.MaxValue) ==== Right("9223372036854775807"),
          NumberText.int(Int.MinValue) ==== Right("-2147483648"),
          NumberText.int(Int.MaxValue) ==== Right("2147483647"),
        )
    )
  }

  /** The texts do not come from code of this project. A JS engine prints them, except `-0`. */
  def testFormat: Result =
    Result.all(
      List(
        0.0                     -> "0",
        -0.0                    -> "-0",
        1.0                     -> "1",
        36970.0                 -> "36970",
        0.1                     -> "0.1",
        0.001                   -> "0.001",
        19.99                   -> "19.99",
        0.3                     -> "0.3",
        0.1 + 0.2               -> "0.30000000000000004",
        1.0 / 3.0               -> "0.3333333333333333",
        12345.678901234567      -> "12345.678901234567",
        12345678.123456789      -> "12345678.12345679",
        1e20                    -> "100000000000000000000",
        123456789012345680000.0 -> "123456789012345680000",
        999999999999999900000.0 -> "999999999999999900000",
        1e21                    -> "1e+21",
        1.2e21                  -> "1.2e+21",
        1e-6                    -> "0.000001",
        1.5e-6                  -> "0.0000015",
        9.999999999999997e-7    -> "9.999999999999997e-7",
        1e-7                    -> "1e-7",
        1.234e-7                -> "1.234e-7",
        1e100                   -> "1e+100",
        5e-324                  -> "5e-324",
        2.225073858507201e-308  -> "2.225073858507201e-308",
        2.2250738585072014e-308 -> "2.2250738585072014e-308",
        Double.MaxValue         -> "1.7976931348623157e+308",
        9007199254740991.0      -> "9007199254740991",
        9007199254740992.0      -> "9007199254740992",
        9007199254740994.0      -> "9007199254740994",
        9223372036854775808.0   -> "9223372036854776000",
        18446744073709551616.0  -> "18446744073709552000",
        5e-324 * 2              -> "1e-323",
        2.5e15 + 0.5            -> "2500000000000000.5",
      ).flatMap {
        case (value, text) =>
          val opposite = if (text.startsWith("-")) text.drop(1) else s"-$text"
          List(
            NumberText.double(value, Rules.json) ==== Right(text),
            NumberText.double(-value, Rules.json) ==== Right(opposite),
            SimpleNumberWriter.write(value) ==== text,
          )
      }
    )

  def testLongest: Result =
    Result.all(
      List(-1.5932934140125667e-6, -2.2250738585072014e-308, -1.1125369292536007e-308, -Double.MaxValue).map(isRight) ++
        List(
          NumberText.double(-1.5932934140125667e-6, Rules.json).map(_.length) ==== Right(NumberWriter.MostDoubleBytes),
          NumberText.long(Long.MinValue).map(_.length) ==== Right(NumberWriter.MostLongBytes),
          NumberText.int(Int.MinValue).map(_.length) ==== Right(NumberWriter.MostIntBytes),
        )
    )

  private def neighbors(value: Double, count: Int): List[Double] =
    List.iterate(value, count)(Math.nextUp(_)) ++ List.iterate(value, count)(Math.nextDown(_))

  def testWholeDoubles: Result =
    Result.all(
      List(31, 32, 42, 52, 53, 54, 62, 63, 64).flatMap(power => neighbors(Math.scalb(1.0, power), 100)).flatMap {
        value =>
          List(isRight(value), isRight(-value))
      }
    )

  def testPrices: Result =
    Iterator
      .range(1, 100000)
      .map { thousandths =>
        val text = new BigDecimal(BigInteger.valueOf(thousandths.toLong), 3).stripTrailingZeros.toPlainString
        (text, NumberText.double(thousandths / 1000.0, Rules.json))
      }
      .filterNot { case (text, actual) => actual == Right(text) }
      .take(5)
      .toList ==== Nil

  /** Near 2^42, some doubles have 3 decimals and their neighbors have more. */
  def testThreeDecimals: Result =
    Result.all(
      List.range(-300, 300).map(i => (4398046511104000L + i.toLong) / 1000.0).flatMap(neighbors(_, 2)).map(isRight)
    )

  /** The product that finds zeros at the end of these digits is only a little above its limit, for 8, 4, 2 and 1 zeros. */
  def testAlmostMultiples: Result =
    Result.all(
      List(
        1.000000090448384e-15 -> "1.000000090448384e-15",
        1.000000000008384e-15 -> "1.000000000008384e-15",
        1.000000000000084e-15 -> "1.000000000000084e-15",
        1.000000000000004e-15 -> "1.000000000000004e-15",
      ).map { case (value, text) => NumberText.double(value, Rules.json) ==== Right(text) }
    )

  private val notFinite = List(
    Double.NaN                                             -> "NaN",
    java.lang.Double.longBitsToDouble(-1L)                 -> "NaN",
    java.lang.Double.longBitsToDouble(0x7ff0000000000001L) -> "NaN",
    Double.PositiveInfinity                                -> "Infinity",
    Double.NegativeInfinity                                -> "-Infinity",
  )

  def testNotFiniteInJson5: Result =
    Result.all(notFinite.map { case (value, text) => NumberText.double(value, Rules.json5) ==== Right(text) })

  def testNotFiniteInJson: Result =
    Result.all(notFinite.map {
      case (value, text) =>
        val failure =
          try NumberText.double(value, Rules.json).fold(identity, identity)
          catch { case failure: WriteFailure => s"failure: ${failure.getMessage}" }
        failure ==== s"failure: $text is not a number of JSON"
    })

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

}
