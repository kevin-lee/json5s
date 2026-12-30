package json5s.bench

import java.math.BigDecimal
import java.nio.charset.StandardCharsets
import java.util.Random

/** The kinds of numbers in the benchmarks for numbers. `name` is the value of the JMH parameter `kind`.
  *
  * All numbers are below 0. So the minus sign separates them, and a reader does not have to skip a comma.
  */
sealed abstract class NumberForm(val name: String) {

  protected def number(random: Random): String

  /** The numbers of all documents. The seed is fixed, so that new numbers compare with the old ones. */
  final def documents: List[List[String]] = {
    val random = new Random(NumberForm.Seed)
    List.fill(NumberForm.DocumentCount, NumberForm.NumbersPerDocument)(s"-${number(random)}")
  }

  /** The numbers, one directly after the other. */
  final def bytes(numbers: List[String]): Array[Byte] = numbers.mkString.getBytes(StandardCharsets.US_ASCII)

}

object NumberForm {

  /** As many digits as `digits`, without a zero at the start. */
  private def whole(random: Random, digits: Int): String =
    s"${(1 + random.nextInt(9)).toString}${List.fill(digits - 1)(random.nextInt(10).toString).mkString}"

  /** Each number of digits is equally frequent. */
  sealed abstract class Whole(name: String, fewest: Int, most: Int) extends NumberForm(name) {
    override protected def number(random: Random): String =
      whole(random, fewest + random.nextInt(most - fewest + 1))
  }

  case object Digits1To2 extends Whole("digits-1-2", 1, 2)
  case object Digits1To9 extends Whole("digits-1-9", 1, 9)
  case object Digits10 extends Whole("digits-10", 10, 10)

  /** The first digit is not above 8, so the numbers fit into a `Long`. */
  case object Digits19 extends NumberForm("digits-19") {
    override protected def number(random: Random): String =
      s"${(1 + random.nextInt(8)).toString}${whole(random, 18)}"
  }

  /** From 0.01 to 9999.99, with two decimals. */
  case object Price extends NumberForm("price") {
    override protected def number(random: Random): String =
      BigDecimal.valueOf((1 + random.nextInt(999999)).toLong, 2).toPlainString
  }

  /** From 0.1 to 1. Most of them have 16 or 17 digits, and none has an exponent. */
  case object Digits17 extends NumberForm("digits-16-17") {
    override protected def number(random: Random): String =
      new BigDecimal((0.1 + random.nextDouble() * 0.9).toString).toPlainString
  }

  /** 16 digits, and an exponent from -30 to 29. */
  case object Exponent extends NumberForm("exponent") {
    override protected def number(random: Random): String =
      s"${(1 + random.nextInt(9)).toString}.${whole(random, 15)}e${(random.nextInt(60) - 30).toString}"
  }

  val ints: List[NumberForm]    = List[NumberForm](Digits1To2, Digits1To9)
  val longs: List[NumberForm]   = List[NumberForm](Digits1To2, Digits1To9, Digits10, Digits19)
  val doubles: List[NumberForm] = List[NumberForm](Price, Digits17, Exponent)
  val all: List[NumberForm]     = longs ++ doubles

  def fromName(name: String): Either[String, NumberForm] =
    all
      .find(form => Set(name).contains(form.name))
      .toRight(s"unknown kind of number `$name`, expected one of ${all.map(_.name).mkString(", ")}")

  private val Seed: Long = 2026L

  /** Several documents, so that the processor cannot learn the lengths of the numbers by heart. A power of two. */
  val DocumentCount: Int = 16

  val NumbersPerDocument: Int = 256

}
