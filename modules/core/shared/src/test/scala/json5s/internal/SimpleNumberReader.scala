package json5s.internal

import java.math.BigInteger
import java.nio.charset.StandardCharsets.ISO_8859_1
import json5s.internal.SimpleReader.Failure
import scala.annotation.tailrec

/** Reads a number in the simplest way, with big integers. The tests compare [[Reader]] with it.
  *
  * It shares no code with `Reader`, and it does not use the Java library to read a number.
  */
object SimpleNumberReader {

  /** The value and the place after it. */
  type Result[A] = Either[Failure, (A, Int)]

  val IntegerNames: Map[Boolean, String] = Map(
    false -> "expected an integer from -2147483648 to 2147483647",
    true  -> "expected an integer from -9223372036854775808 to 9223372036854775807",
  )

  def readInt(input: Array[Byte], from: Int, until: Int, rules: Rules): Result[Int] =
    new SimpleNumberReader(input, from, until, rules)
      .integer(BigInteger.valueOf(Int.MinValue.toLong), BigInteger.valueOf(Int.MaxValue.toLong), IntegerNames(false))
      .map { case (value, next) => (value.intValue, next) }

  def readLong(input: Array[Byte], from: Int, until: Int, rules: Rules): Result[Long] =
    new SimpleNumberReader(input, from, until, rules)
      .integer(BigInteger.valueOf(Long.MinValue), BigInteger.valueOf(Long.MaxValue), IntegerNames(true))
      .map { case (value, next) => (value.longValue, next) }

  def readDouble(input: Array[Byte], from: Int, until: Int, rules: Rules): Result[Double] =
    new SimpleNumberReader(input, from, until, rules).double

  /** The double that is nearest to `digits * 10^power`. When two are equally near, it is the one with an even last bit. */
  def nearest(digits: BigInteger, power: BigInteger): Double = {
    // the value is at least 10^(low - 1) and below 10^low
    val low = power.add(BigInteger.valueOf(digits.toString.length.toLong))
    if (digits.signum == 0 || low.compareTo(BigInteger.valueOf(-330)) < 0) 0.0d
    else if (low.compareTo(BigInteger.valueOf(330)) > 0) Double.PositiveInfinity
    else {
      val exponent = power.intValueExact
      if (exponent >= 0) divide(digits.multiply(BigInteger.TEN.pow(exponent)), BigInteger.ONE)
      else divide(digits, BigInteger.TEN.pow(-exponent))
    }
  }

  /** The double that is nearest to a fraction above 0. */
  def divide(top: BigInteger, bottom: BigInteger): Double = {
    // a double is mantissa * 2^exponent. The mantissa has 53 bits, or less when the exponent is the lowest one.
    @tailrec
    def fit(exponent: Int): Double = {
      val (scaledTop, scaledBottom) =
        if (exponent >= 0) (top, bottom.shiftLeft(exponent)) else (top.shiftLeft(-exponent), bottom)
      val parts                     = scaledTop.divideAndRemainder(scaledBottom)
      if (parts(0).bitLength > 53) fit(exponent + 1)
      else {
        val half    = parts(1).shiftLeft(1).compareTo(scaledBottom)
        val roundUp = half > 0 || (half == 0 && parts(0).testBit(0))
        val rounded = if (roundUp) parts(0).add(BigInteger.ONE) else parts(0)
        // at most 2^53, so the conversion is exact, and `scalb` only gives an infinity when the value is too large
        Math.scalb(rounded.doubleValue, exponent)
      }
    }
    fit(Math.max(-1074, top.bitLength - bottom.bitLength - 54))
  }

}

final private class SimpleNumberReader(input: Array[Byte], from: Int, until: Int, rules: Rules) {
  import SimpleNumberReader.Result

  private val json5    = rules == Rules.json5
  private val text     = new String(input, 0, until, ISO_8859_1)
  private val negative = text.startsWith("-", from)
  private val start    = if (negative || (json5 && text.startsWith("+", from))) from + 1 else from

  private def charAt(place: Int): Option[Char] = text.lift(place)

  private def isOneOf(place: Int, chars: String): Boolean = charAt(place).exists(c => chars.indexOf(c.toInt) >= 0)

  private def run(place: Int, chars: String): String = text.drop(place).takeWhile(c => chars.indexOf(c.toInt) >= 0)

  private val decimal     = "0123456789"
  private val hexadecimal = "0123456789abcdefABCDEF"

  private def fail[A](place: Int, message: String): Result[A] = Left(Failure(place, message))

  private def noDigit[A]: Result[A] = fail(start, if (start == from) "expected a number" else "expected a digit")

  private def hexadecimalValue: Result[BigInteger] = {
    val digits = run(start + 2, hexadecimal)
    if (!json5) fail(start + 1, "expected a decimal number")
    else if (digits.isEmpty) fail(start + 2, "expected a hexadecimal digit")
    else Right((new BigInteger(digits, 16), start + 2 + digits.length))
  }

  private def isHexadecimal: Boolean = isOneOf(start, "0") && isOneOf(start + 1, "xX")

  def integer(lowest: BigInteger, highest: BigInteger, name: String): Result[BigInteger] = {
    val digits    = run(start, decimal)
    val next      = start + digits.length
    val magnitude =
      if (isHexadecimal) hexadecimalValue
      else if (json5 && isOneOf(start, ".IN")) fail(start, "expected an integer")
      else if (digits.isEmpty) noDigit
      else if (digits.startsWith("0") && digits.length > 1) fail(start + 1, "expected no digit after a leading 0")
      else if (isOneOf(next, ".eE")) fail(next, "expected an integer")
      else Right((new BigInteger(digits), next))
    magnitude.flatMap {
      case (size, end) =>
        val value = if (negative) size.negate else size
        if (value.compareTo(lowest) < 0 || value.compareTo(highest) > 0) fail(from, name) else Right((value, end))
    }
  }

  def double: Result[Double] = {
    val size =
      if (isHexadecimal) hexadecimalValue.map {
        case (value, next) =>
          (if (value.signum == 0) 0.0d else SimpleNumberReader.divide(value, BigInteger.ONE), next)
      }
      else if (json5 && isOneOf(start, "I")) word("Infinity", Double.PositiveInfinity)
      else if (json5 && isOneOf(start, "N")) word("NaN", Double.NaN)
      else decimalValue
    size.map { case (value, next) => (if (negative) -value else value, next) }
  }

  private def word(name: String, value: Double): Result[Double] = {
    val same = name.indices.takeWhile(i => charAt(start + i).contains(name.charAt(i))).size
    if (same == name.length) Right((value, start + same)) else fail(start + same, s"expected $name")
  }

  private def decimalValue: Result[Double] = {
    val whole        = run(start, decimal)
    val point        = start + whole.length
    val hasPoint     = isOneOf(point, ".")
    val fraction     = if (hasPoint) run(point + 1, decimal) else ""
    val afterPoint   = if (hasPoint) point + 1 + fraction.length else point
    val hasExponent  = isOneOf(afterPoint, "eE")
    val signLength   = if (hasExponent && isOneOf(afterPoint + 1, "+-")) 1 else 0
    val exponent     = if (hasExponent) run(afterPoint + 1 + signLength, decimal) else ""
    val exponentFrom = afterPoint + 1 + signLength
    if (whole.isEmpty && !(json5 && hasPoint)) noDigit
    else if (whole.startsWith("0") && whole.length > 1) fail(start + 1, "expected no digit after a leading 0")
    else if (hasPoint && fraction.isEmpty && (!json5 || whole.isEmpty)) fail(point + 1, "expected a digit")
    else if (hasExponent && exponent.isEmpty) fail(exponentFrom, "expected a digit")
    else {
      val size  = if (exponent.isEmpty) BigInteger.ZERO else new BigInteger(exponent)
      val power = (if (isOneOf(afterPoint + 1, "-") && hasExponent) size.negate else size)
        .subtract(BigInteger.valueOf(fraction.length.toLong))
      // without the zeros at the start, so that the big number stays small
      val value = (whole + fraction).dropWhile(_ == '0')
      Right(
        (
          SimpleNumberReader.nearest(if (value.isEmpty) BigInteger.ZERO else new BigInteger(value), power),
          if (hasExponent) exponentFrom + exponent.length else afterPoint,
        )
      )
    }
  }

}
