package json5s.internal

import hedgehog.*
import hedgehog.runner.*

import java.math.BigDecimal
import java.util.SplittableRandom

/** Compares the digits of doubles with `Double.toString`. Before Java 19, it does not always give the shortest digits, so
  * there the test only checks that the Java library never has fewer digits.
  *
  * The environment variable `JSON5S_DOUBLES` is the number of doubles, as in [[WriteDoubleSpec]].
  */
object WriteDoubleJavaSpec extends Properties {

  private val count: Int = sys.env.get("JSON5S_DOUBLES").flatMap(_.toIntOption).getOrElse(60000)

  private val isShortest: Boolean = Runtime.version.feature >= 19

  override def tests: List[Test] = List(
    example(s"${count.toString} random doubles have the digits of the Java library", testDigits),
    example(s"${count.toString} random doubles read back as the same double", testReadBack),
  )

  private def doubles(seed: Long): Iterator[Double] =
    RandomDoubles
      .make(new SplittableRandom(seed), count)
      .filter(value => !value.isNaN && !value.isInfinite && value != 0.0)

  private def text(value: Double): String = NumberText.double(value, Rules.json).fold(identity, identity)

  private def differences(values: Iterator[Double])(isRight: (Double, String) => Boolean): Result =
    values
      .map(value => (value, text(value)))
      .filterNot { case (value, text) => isRight(value, text) }
      .map { case (value, text) => s"$text, Java: ${value.toString}" }
      .take(5)
      .toList ==== Nil

  /** Java prints at least two digits. So where one digit is enough, it can print two digits that are nearer. */
  def testDigits: Result =
    differences(doubles(30L)) { (value, text) =>
      val digits = new BigDecimal(text).stripTrailingZeros
      val java   = new BigDecimal(value.toString).stripTrailingZeros
      if (isShortest) digits == java || (digits.precision == 1 && java.precision == 2)
      else digits.precision <= java.precision
    }

  def testReadBack: Result =
    differences(doubles(31L)) { (value, text) =>
      java.lang.Double.doubleToRawLongBits(java.lang.Double.parseDouble(text)) ==
        java.lang.Double.doubleToRawLongBits(value)
    }

}
