package json5s.internal

import java.lang.Long.{compareUnsigned, numberOfLeadingZeros}
import java.math.BigInteger

/** Turns decimal digits into the nearest double. When two doubles are equally near, the one with an even last bit wins.
  *
  * The method for large powers of ten is from R. Cox, "Floating-Point Printing and Parsing Can Be Simple And Fast",
  * https://research.swtch.com/fp.
  */
private[json5s] object Doubles {

  final private val HighestBit = 0x10000000000000L

  /** Each whole number up to this one has an exact double. */
  final private val LargestExact = 9007199254740992L

  /** The powers of ten that have an exact double. */
  private val exactPowers: Array[Double] = Array(1e0, 1e1, 1e2, 1e3, 1e4, 1e5, 1e6, 1e7, 1e8, 1e9, 1e10, 1e11, 1e12,
    1e13, 1e14, 1e15, 1e16, 1e17, 1e18, 1e19, 1e20, 1e21, 1e22)

  /** The double nearest to `digits * 10^power`. It is an infinity when the value is too large.
    *
    * @param digits a number without a sign, so it can be up to 2^64 - 1
    */
  def fromDecimal(digits: Long, power: Int): Double =
    if (digits >= 0L && digits <= LargestExact && power >= -22 && power <= 22) {
      // both numbers are exact, so the only rounding is the one of the processor
      if (power < 0) digits.toDouble / exactPowers(-power) else digits.toDouble * exactPowers(power)
    } else scaled(digits, power)

  /** The double nearest to a number that starts with `digits` and has more digits after them. The number is above
    * `digits * 10^power` and below `(digits + 1) * 10^power`. The result is `NaN` when these digits are not enough.
    *
    * @param digits a number without a sign, below 2^64 - 1
    */
  def fromFirstDigits(digits: Long, power: Int): Double = {
    val below = fromDecimal(digits, power)
    if (below == fromDecimal(digits + 1L, power)) below else Double.NaN
  }

  /** The double nearest to `digits * 10^power`, which is `below` or the next larger double. It compares the number with
    * the middle between them.
    *
    * `Double.parseDouble` could do this too. But on Scala Native, it calls `strtod` of the C library, and the one of
    * macOS 27 ends the process for some numbers with more than 600 digits.
    */
  def nearMiddle(below: Double, digits: String, power: Int): Double = {
    val bits     = java.lang.Double.doubleToRawLongBits(below)
    val exponent = (bits >>> 52).toInt
    val fraction = bits & (HighestBit - 1L)
    // `below` is mantissa * 2^(twos + 1), so the middle is (2 * mantissa + 1) * 2^twos
    val mantissa = if (exponent == 0) fraction else fraction | HighestBit
    val twos     = Math.max(exponent, 1) - 1076
    val tens     = BigInteger.TEN.pow(Math.abs(power))
    val number   = new BigInteger(digits)
    val middle   = BigInteger.valueOf(2L * mantissa + 1L)
    val left     = if (power >= 0) number.multiply(tens) else number
    val right    = if (power >= 0) middle else middle.multiply(tens)
    val order    =
      if (twos >= 0) left.compareTo(right.shiftLeft(twos)) else left.shiftLeft(-twos).compareTo(right)
    val isAbove  = order > 0 || (order == 0 && (mantissa & 1L) == 1L)
    if (isAbove) java.lang.Double.longBitsToDouble(bits + 1L) else below
  }

  /** The number is `rounded * 2^-shift`, and `rounded` has at most 53 bits. */
  private def scaled(digits: Long, power: Int): Double =
    if (digits == 0L || power < PowersOfTen.Lowest) 0.0d
    else if (power > 308) Double.PositiveInfinity
    else {
      val zeros    = numberOfLeadingZeros(digits)
      val log2     = PowersOfTen.log2(power)
      // 1074 is the shift of the smallest doubles. They have less than 53 bits.
      val shift    = Math.min(zeros - 11 - log2, 1074)
      val index    = (power - PowersOfTen.Lowest) << 1
      val drop     = zeros - shift - log2 - 3
      val quarters =
        if (drop > 63) 1L
        else scale(digits << zeros, drop, PowersOfTen.table(index), PowersOfTen.table(index + 1))
      val rounded  = roundQuarters(quarters)
      // the estimate of the shift can be 1 too high
      if (rounded >= 2 * HighestBit) join(roundQuarters((quarters >>> 1) | (quarters & 1L)), shift - 1)
      else join(rounded, shift)
    }

  /** The double `mantissa * 2^-shift`. The mantissa has at most 54 bits, and with 54 bits it is 2^53. */
  private def join(mantissa: Long, shift: Int): Double =
    if (mantissa < HighestBit) java.lang.Double.longBitsToDouble(mantissa)
    else {
      // when the mantissa is 2^53, the addition moves its highest bit into the exponent
      val exponent = 1074 - shift
      if (exponent > 2045) Double.PositiveInfinity
      else java.lang.Double.longBitsToDouble((exponent.toLong << 52) + mantissa)
    }

  /** Four times the value of `number * 10^power * 2^e`, without the fraction. The lowest bit is also 1 when the fraction
    * is not 0. So the result still tells how to round.
    *
    * `drop` is `-(e + log2(power) + 3)`.
    *
    * @param number a number without a sign. Its highest bit must be 1.
    * @param drop the number of bits to remove from the high word of the product, from 0 to 63
    * @param high the first number of the power in [[PowersOfTen.table]]
    * @param low the second number of the power
    */
  def scale(number: Long, drop: Int, high: Long, low: Long): Long = {
    // the highest bits of both factors are 1, so the high word without signs is the signed one plus both factors
    val product = Math.multiplyHigh(number, high) + number + high
    // `low` can change the product only by 1, so it matters only when all removed bits are 0
    if ((product & ((1L << drop) - 1L)) != 0L) (product >>> drop) | 1L
    else scaleExactly(number, drop, high, low, product)
  }

  private def scaleExactly(number: Long, drop: Int, high: Long, low: Long, product: Long): Long = {
    val middle     = number * high
    val correction = highWord(number, low)
    val exact      = if (compareUnsigned(middle, correction) < 0) product - 1L else product
    (exact >>> drop) | (if (compareUnsigned(middle - correction, 1L) > 0) 1L else 0L)
  }

  /** The high word of a product of two numbers without a sign. Java 17 has no method for it. */
  private def highWord(a: Long, b: Long): Long =
    Math.multiplyHigh(a, b) + ((a >> 63) & b) + ((b >> 63) & a)

  /** Rounds a number of quarters to a whole number. A half goes to the even one. */
  @inline def roundQuarters(quarters: Long): Long = (quarters + 1L + ((quarters >>> 2) & 1L)) >>> 2

}
