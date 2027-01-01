package json5s.internal

import hedgehog.*

/** Texts of numbers. They do not come from the code under test. */
object NumberGens {

  private def digits(from: Int, to: Int): Gen[String] = Gen.string(Gen.digit, Range.linear(from, to))

  private def oneOf(first: String, rest: String*): Gen[String] = Gen.element(first, rest.toList)

  private def among(characters: String): Gen[Char] =
    Gen.int(Range.constant(0, characters.length - 1)).map(characters.charAt)

  /** Digits without a zero at the start, or a single 0. */
  def whole(longest: Int): Gen[String] =
    Gen.frequency1(
      1 -> Gen.constant("0"),
      9 -> (for {
        first <- Gen.char('1', '9')
        rest  <- digits(0, longest - 1)
      } yield first.toString + rest),
    )

  private val exponent: Gen[String] =
    for {
      letter <- oneOf("e", "E")
      sign   <- oneOf("", "+", "-")
      size   <- Gen.choice1(digits(1, 2), Gen.int(Range.linear(0, 345)).map(_.toString), digits(3, 7))
    } yield letter + sign + size

  val integer: Gen[String] =
    for {
      sign  <- oneOf("", "-")
      value <- whole(22)
    } yield sign + value

  /** A number of JSON with 1 to 48 digits. */
  val json: Gen[String] =
    for {
      sign     <- oneOf("", "-")
      value    <- whole(24)
      fraction <- Gen.frequency1(1 -> Gen.constant(""), 3 -> digits(1, 24).map("." + _))
      power    <- Gen.frequency1(1 -> Gen.constant(""), 1 -> exponent)
    } yield sign + value + fraction + power

  /** The forms that only JSON5 has. */
  val json5: Gen[String] =
    for {
      sign  <- oneOf("", "-", "+")
      value <- Gen.choice1(
                 whole(20).map(_ + "."),
                 digits(1, 20).map("." + _),
                 whole(5).flatMap(value => exponent.map(power => s"$value.$power")),
                 Gen.string(among("0123456789abcdefABCDEF"), Range.linear(1, 40)).map("0x" + _),
                 Gen.string(Gen.hexit, Range.linear(1, 17)).map("0X" + _),
                 oneOf("Infinity", "NaN"),
               )
    } yield sign + value

  /** Any text of the characters that a number can have, and some that end it. Most of these texts are not numbers. */
  val broken: Gen[String] =
    Gen.string(among("0011223456789..--++eeEExXabfINinftyN ,]}\u0000\u00e9"), Range.linear(0, 24))

  /** A number with one other character at any place. */
  val almost: Gen[String] =
    for {
      number <- Gen.choice1(json, json5, integer)
      place  <- Gen.int(Range.linear(0, number.length))
      other  <- among("0159.-+eExXIN ,\u0000")
      drop   <- Gen.int(Range.linear(0, 1))
    } yield number.take(place) + other.toString + number.drop(place + drop)

  /** Every number of bits is equally frequent, so short and long numbers are too. */
  def long(bits: Int): Gen[Long] =
    for {
      size  <- Gen.int(Range.constant(0, bits))
      value <- Gen.long(Range.constant(Long.MinValue, Long.MaxValue))
    } yield if (size == 0) 0L else value >> (64 - size)

}
