package json5s.internal

import java.math.{BigDecimal, BigInteger}
import scala.annotation.tailrec

/** Writes a double in the simplest way, with big integers. The tests compare [[NumberWriter]] with it.
  *
  * It shares no code with `NumberWriter`, and it does not use the Java library to write a double. It follows the text of
  * ECMAScript, https://tc39.es/ecma262/#sec-numeric-types-number-tostring, with one difference: -0.0 is `-0`.
  */
object SimpleNumberWriter {

  /** The value `digits * 10^power`. The digits do not end with a 0. */
  final case class Decimal(digits: String, power: Int)

  def write(value: Double): String = {
    val sign = if (java.lang.Double.doubleToRawLongBits(value) < 0L) "-" else ""
    sign + (if (value == 0.0d) "0" else format(shortest(Math.abs(value))))
  }

  /** The fewest digits that a reader turns back into the double. When several numbers have so few digits, it is the
    * nearest one, and when two are equally near, the even one.
    *
    * @param value a finite number above 0
    */
  def shortest(value: Double): Decimal = {
    val bits     = java.lang.Double.doubleToRawLongBits(value)
    val exponent = (bits >>> 52).toInt
    val fraction = bits & 0xfffffffffffffL
    val mantissa = if (exponent == 0) fraction else fraction | 0x10000000000000L
    // the unit is a quarter of the distance to the next double
    val twos     = Math.max(exponent, 1) - 1077
    val middle   = BigInteger.valueOf(mantissa).shiftLeft(2)
    // below a power of two, the next double is only half as far away, except at the smallest exponent
    val below    = if (fraction == 0L && exponent > 1) 1L else 2L
    val low      = middle.subtract(BigInteger.valueOf(below))
    val high     = middle.add(BigInteger.valueOf(2L))
    // the ends of the interval belong to the double with an even last bit
    val withEnds = (fraction & 1L) == 0L

    /** The largest power comes first, so the first number has the fewest digits. */
    @tailrec
    def search(power: Int): Decimal = {
      val top    = BigInteger.ONE.shiftLeft(Math.max(twos, 0)).multiply(BigInteger.TEN.pow(Math.max(-power, 0)))
      val bottom = BigInteger.ONE.shiftLeft(Math.max(-twos, 0)).multiply(BigInteger.TEN.pow(Math.max(power, 0)))

      def isInside(number: BigInteger): Boolean = {
        val scaled = number.multiply(bottom)
        val left   = low.multiply(top).compareTo(scaled)
        val right  = scaled.compareTo(high.multiply(top))
        if (withEnds) left <= 0 && right <= 0 else left < 0 && right < 0
      }

      val parts   = middle.multiply(top).divideAndRemainder(bottom)
      val floor   = parts(0)
      val ceiling = floor.add(BigInteger.ONE)
      val half    = parts(1).shiftLeft(1).compareTo(bottom)
      val nearest = if (half > 0 || (half == 0 && floor.testBit(0))) List(ceiling, floor) else List(floor, ceiling)
      nearest.find(number => number.signum > 0 && isInside(number)) match {
        case Some(number) => withoutZeros(number.toString, power)
        case None => search(power - 1)
      }
    }
    // no number inside the interval is a multiple of a power of ten above the value, except perhaps the next one
    val exact                       = new BigDecimal(value)
    search(exact.precision - exact.scale + 1)
  }

  private def withoutZeros(digits: String, power: Int): Decimal = {
    val short = digits.reverse.dropWhile(_ == '0').reverse
    Decimal(short, power + digits.length - short.length)
  }

  private def format(decimal: Decimal): String = {
    val digits = decimal.digits
    // the point is after this number of digits
    val point  = digits.length + decimal.power
    if (point > 21 || point < -5) {
      val exponent = point - 1
      val fraction = if (digits.length == 1) "" else s".${digits.drop(1)}"
      s"${digits.take(1)}${fraction}e${if (exponent < 0) "-" else "+"}${Math.abs(exponent).toString}"
    } else if (point <= 0) s"0.${"0" * -point}$digits"
    else if (point >= digits.length) digits + "0" * (point - digits.length)
    else s"${digits.take(point)}.${digits.drop(point)}"
  }

}
