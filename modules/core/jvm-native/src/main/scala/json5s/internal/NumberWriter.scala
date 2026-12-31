package json5s.internal

import java.lang.Long.{compareUnsigned, numberOfLeadingZeros, numberOfTrailingZeros, rotateRight}

/** Writes numbers into a byte array. Each method starts at the place `at` and returns the place after the text.
  *
  * The methods do not check the size of the array. The text has at most [[MostIntBytes]], [[MostLongBytes]] or
  * [[MostDoubleBytes]] bytes. The methods store 8 bytes at once, so they can also change up to [[SpareBytes]] bytes after
  * this room. A caller must make sure that the array has the room and the spare bytes. On Scala Native, nothing else
  * protects the memory after the array. The bytes after the text have no meaning, and the next text overwrites them.
  *
  * Doubles have the format of ECMAScript, https://tc39.es/ecma262/#sec-numeric-types-number-tostring, for example `36970`,
  * `0.001` and `1e+21`. One value differs: -0.0 is `-0` and not `0`, so that each double reads back as the same double.
  *
  * The method for the shortest digits is from R. Cox, "Floating-Point Printing and Parsing Can Be Simple And Fast",
  * https://research.swtch.com/fp.
  */
private[json5s] object NumberWriter {

  /** The length of `-2147483648`. */
  final val MostIntBytes = 11

  /** The length of `-9223372036854775808`. */
  final val MostLongBytes = 20

  /** The length of `-0.0000015932934140125667`: a sign, `0.`, 5 zeros and 17 digits. */
  final val MostDoubleBytes = 25

  /** The number of bytes after the room of a number that a store can change. */
  final val SpareBytes = 8

  /** 8 times the digit 0. */
  final private val Zeros = 0x3030303030303030L

  final private val HighestBit = 0x10000000000000L

  /** Each whole number up to this one has an exact double. */
  final private val LargestExact = 9007199254740992L

  def writeInt(bytes: Array[Byte], at: Int, value: Int): Int =
    if (value >= 0) writePositiveInt(bytes, at, value)
    else {
      bytes(at) = '-'
      if (value == Int.MinValue) writePositive(bytes, at + 1, 2147483648L)
      else writePositiveInt(bytes, at + 1, -value)
    }

  def writeLong(bytes: Array[Byte], at: Int, value: Long): Int =
    if (value >= 0L) writePositive(bytes, at, value)
    else {
      bytes(at) = '-'
      if (value == Long.MinValue) {
        val last = writePositive(bytes, at + 1, 922337203685477580L)
        bytes(last) = '8'
        last + 1
      } else writePositive(bytes, at + 1, -value)
    }

  /** Writes a number below 100. This is faster than a word for so few digits. */
  @inline private def writeUpTo2Digits(bytes: Array[Byte], at: Int, number: Int): Int =
    if (number < 10) {
      bytes(at) = ('0' + number).toByte
      at + 1
    } else {
      val tens = (number * 103) >>> 10
      Mem.setShort(bytes, at, (0x3030 | tens | ((number - tens * 10) << 8)).toShort)
      at + 2
    }

  /** Writes a number from 1 to 10^8 - 1. It stores 8 bytes. */
  @inline private def writeUpTo8Digits(bytes: Array[Byte], at: Int, number: Int): Int = {
    val digits = DecimalDigits.split(number)
    // the zeros before the first digit are in the lowest bytes
    val unused = numberOfTrailingZeros(digits) & 0x38
    Mem.setLong(bytes, at, (digits | Zeros) >>> unused)
    at + 8 - (unused >> 3)
  }

  @inline private def write8Digits(bytes: Array[Byte], at: Int, number: Int): Int = {
    Mem.setLong(bytes, at, DecimalDigits.split(number) | Zeros)
    at + 8
  }

  private def writePositiveInt(bytes: Array[Byte], at: Int, number: Int): Int =
    if (number < 100) writeUpTo2Digits(bytes, at, number)
    else if (number < 100000000) writeUpTo8Digits(bytes, at, number)
    else {
      val top = number / 100000000
      write8Digits(bytes, writeUpTo8Digits(bytes, at, top), number - top * 100000000)
    }

  private def writePositive(bytes: Array[Byte], at: Int, number: Long): Int =
    if (number < 100L) writeUpTo2Digits(bytes, at, number.toInt)
    else if (number < 100000000L) writeUpTo8Digits(bytes, at, number.toInt)
    else {
      val top  = number / 100000000L
      val last = (number - top * 100000000L).toInt
      if (top < 100000000L) write8Digits(bytes, writeUpTo8Digits(bytes, at, top.toInt), last)
      else {
        val first  = top / 100000000L
        val middle = (top - first * 100000000L).toInt
        write8Digits(bytes, write8Digits(bytes, writeUpTo8Digits(bytes, at, first.toInt), middle), last)
      }
    }

  /** Writes the fewest digits that give the same double back.
    *
    * With the rules of JSON5, `NaN` and the infinities are `NaN`, `Infinity` and `-Infinity`. JSON has no text for them, so
    * there the method throws a [[WriteFailure]].
    */
  def writeDouble(bytes: Array[Byte], at: Int, value: Double, rules: Rules): Int = {
    val bits  = java.lang.Double.doubleToRawLongBits(value)
    val size  = Math.abs(value)
    val start = if (bits < 0L) { bytes(at) = '-'; at + 1 }
    else at
    val whole = size.toLong
    if (whole.toDouble == size && whole <= LargestExact) writePositive(bytes, start, whole)
    else {
      // below 2^42, two neighbors are less than 0.001 apart, so only one number with 3 decimals can give this double
      val thousandths = if (size < 4398046511104.0) (size * 1000.0 + 0.5).toLong else 0L
      if (thousandths.toDouble / 1000.0 == size) writeThousandths(bytes, start, thousandths)
      else if (size <= Double.MaxValue) writeShortest(bytes, start, bits)
      else writeNotFinite(bytes, at, value, rules)
    }
  }

  private def writeNotFinite(bytes: Array[Byte], at: Int, value: Double, rules: Rules): Int =
    if (rules eq Rules.Json) throw new WriteFailure(s"${value.toString} is not a number of JSON")
    else if (value != value) {
      Mem.setInt(bytes, at, 0x4e614e) // NaN
      at + 3
    } else {
      val start = if (value < 0.0) at + 1 else at
      Mem.setLong(bytes, start, 0x7974696e69666e49L) // Infinity
      start + 8
    }

  /** The text of the 3 decimals from 0 to 999 without zeros at the end. The highest byte is its length.
    *
    * This is a loop, and not `Array.tabulate`, because the first lambda in a new JVM takes about 35 ms.
    */
  private val decimals: Array[Int] = {
    val texts  = new Array[Int](1000)
    var number = 0
    while (number < 1000) {
      val first  = number / 100
      val second = number / 10 % 10
      val third  = number      % 10
      val length = if (third != 0) 3 else if (second != 0) 2 else 1
      texts(number) = 0x303030 | first | (second << 8) | (third << 16) | (length << 24)
      number += 1
    }
    texts
  }

  /** Writes `number / 1000`, which is not a whole number, without zeros at the end. */
  private def writeThousandths(bytes: Array[Byte], at: Int, number: Long): Int = {
    val whole    = number / 1000L
    val fraction = (number - whole * 1000L).toInt
    val point    = writePositive(bytes, at, whole)
    val text     = decimals(fraction)
    bytes(point) = '.'
    Mem.setInt(bytes, point + 1, text)
    point + 1 + (text >>> 24)
  }

  /** The largest whole number that is not above the logarithm of 2^power to the base 10, for a power from -1074 to 971. */
  def log10OfTwo(power: Int): Int = (power * 78913) >> 18

  /** The same for 3/4 * 2^power. */
  def log10OfThreeQuarters(power: Int): Int = (power * 631305 - 261663) >> 21

  /** @param bits the bits of a finite double that is not 0. The sign has no effect. */
  private def writeShortest(bytes: Array[Byte], at: Int, bits: Long): Int = {
    val exponent = (bits >>> 52).toInt & 0x7ff
    val fraction = bits & (HighestBit - 1L)
    val isOdd    = fraction & 1L
    if (exponent == 0) {
      val zeros = numberOfLeadingZeros(fraction)
      val half  = 1L << (zeros - 1)
      writeNearest(bytes, at, fraction << zeros, -1074 - zeros, half, half, -log10OfTwo(-1074), isOdd)
    } else {
      val number = (fraction | HighestBit) << 11
      val twos   = exponent - 1075
      // below a power of two, the next double is only half as far away
      if (fraction == 0L && exponent > 1)
        writeNearest(bytes, at, number, twos - 11, 1L << 10, 1L << 9, -log10OfThreeQuarters(twos), isOdd)
      else writeNearest(bytes, at, number, twos - 11, 1L << 10, 1L << 10, -log10OfTwo(twos), isOdd)
    }
  }

  /** Writes the double `number * 2^twos`. Each number from `number - below` to `number + above` gives this double back.
    *
    * @param number a number without a sign. Its highest bit is 1.
    * @param power with 10^power as factor, this range is at least 1 and less than 10 wide
    * @param isOdd 1 when the last bit of the double is 1. Then the two ends of the range do not give this double.
    */
  private def writeNearest(
    bytes: Array[Byte],
    at: Int,
    number: Long,
    twos: Int,
    above: Long,
    below: Long,
    power: Int,
    isOdd: Long,
  ): Int = {
    val index   = (power - PowersOfTen.Lowest) << 1
    val high    = PowersOfTen.table(index)
    val low     = PowersOfTen.table(index + 1)
    val drop    = -(twos + PowersOfTen.log2(power) + 3)
    // the subtraction can clear the highest bit, but the addition never passes 64 bits
    val lowest  = number - below
    val zeros   = numberOfLeadingZeros(lowest)
    val first   = (Doubles.scale(lowest << zeros, drop + zeros, high, low) + isOdd + 3L) >>> 2
    val last    = (Doubles.scale(number + above, drop, high, low) - isOdd) >>> 2
    val shorter = last / 10L
    if (shorter * 10L >= first) writeWithoutZeros(bytes, at, shorter, 1 - power)
    else if (first == last) writeDecimal(bytes, at, first, -power)
    else writeDecimal(bytes, at, Doubles.roundQuarters(Doubles.scale(number, drop, high, low)), -power)
  }

  /** Writes `digits * 10^power` without the zeros at the end of the digits.
    *
    * A number is a multiple of 10^n when its product with the inverse of 5^n, rotated by n bits, is not above
    * (2^64 - 1) / 10^n. Then this product is the quotient. This is from T. Granlund and P. Montgomery, "Division by
    * Invariant Integers using Multiplication", 1994.
    */
  private def writeWithoutZeros(bytes: Array[Byte], at: Int, digits: Long, power: Int): Int = {
    var number = digits
    var zeros  = 0
    val by8    = rotateRight(number * 0xc767074b22e90e21L, 8)
    if (compareUnsigned(by8, 0x2af31dc461L) <= 0) { number = by8; zeros = 8 }
    val by4    = rotateRight(number * 0xd288ce703afb7e91L, 4)
    if (compareUnsigned(by4, 0x68db8bac710cbL) <= 0) { number = by4; zeros += 4 }
    val by2    = rotateRight(number * 0x8f5c28f5c28f5c29L, 2)
    if (compareUnsigned(by2, 0x28f5c28f5c28f5cL) <= 0) { number = by2; zeros += 2 }
    val by1    = rotateRight(number * 0xcccccccccccccccdL, 1)
    if (compareUnsigned(by1, 0x1999999999999999L) <= 0) { number = by1; zeros += 1 }
    writeDecimal(bytes, at, number, power + zeros)
  }

  /** The number of digits of a number from 1 to 10^18 - 1. */
  @inline private def countDigits(number: Long): Int = {
    val estimate = ((64 - numberOfLeadingZeros(number)) * 1233) >> 12
    if (number >= DecimalDigits.powers(estimate)) estimate + 1 else estimate
  }

  /** Writes `digits * 10^power` in the format of ECMAScript.
    *
    * @param digits 1 to 17 digits. The last one is not 0.
    */
  private def writeDecimal(bytes: Array[Byte], at: Int, digits: Long, power: Int): Int = {
    val count = countDigits(digits)
    // the point is after this number of digits
    val point = count + power
    if (point > 21 || point < -5) writeWithExponent(bytes, at, digits, count, point - 1)
    else if (power >= 0) writeWithZeros(bytes, at, digits, power)
    else if (point > 0) writeWithPoint(bytes, at, digits, -power)
    else {
      Mem.setLong(bytes, at, 0x3030303030302e30L) // 0.000000
      writePositive(bytes, at + 2 - point, digits)
    }
  }

  /** @param decimals the number of digits after the point, from 1 to 16 */
  private def writeWithPoint(bytes: Array[Byte], at: Int, digits: Long, decimals: Int): Int = {
    val unit     = DecimalDigits.powers(decimals)
    val whole    = digits / unit
    val point    = writePositive(bytes, at, whole)
    // the digits after the point as a number of 16 digits
    val fraction = (digits - whole * unit) * DecimalDigits.powers(16 - decimals)
    val top      = fraction / 100000000L
    bytes(point) = '.'
    val next     = write8Digits(bytes, point + 1, top.toInt)
    if (decimals > 8) { val _ = write8Digits(bytes, next, (fraction - top * 100000000L).toInt) }
    point + 1 + decimals
  }

  private def writeWithZeros(bytes: Array[Byte], at: Int, digits: Long, zeros: Int): Int = {
    val start = writePositive(bytes, at, digits)
    val end   = start + zeros
    var next  = start
    while (next < end) {
      Mem.setLong(bytes, next, Zeros)
      next += 8
    }
    end
  }

  private def writeWithExponent(bytes: Array[Byte], at: Int, digits: Long, count: Int, exponent: Int): Int = {
    // one place too far, so that there is room to move the first digit before the point
    val end    = writePositive(bytes, at + 1, digits)
    bytes(at) = bytes(at + 1)
    bytes(at + 1) = '.'
    val letter = if (count == 1) at + 1 else end
    bytes(letter) = 'e'
    bytes(letter + 1) = if (exponent < 0) '-' else '+'
    writePositiveInt(bytes, letter + 2, Math.abs(exponent))
  }

}
