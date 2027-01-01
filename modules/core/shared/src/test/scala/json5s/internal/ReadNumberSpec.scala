package json5s.internal

import hedgehog.*
import hedgehog.runner.*
import json5s.MaxDepth
import json5s.internal.SimpleReader.Failure

import java.math.BigInteger
import java.nio.charset.StandardCharsets.ISO_8859_1

object ReadNumberSpec extends Properties {

  override def tests: List[Test] = List(
    property("integers", testTexts(NumberGens.integer)),
    property("numbers of JSON", testTexts(NumberGens.json)),
    property("numbers of JSON5", testTexts(NumberGens.json5)),
    property("texts that are almost numbers", testTexts(NumberGens.almost)),
    property("texts of the characters of numbers", testTexts(NumberGens.broken)),
    property("a number that stops at every place", testStops),
    property("every Int and Long", testRandomIntegers),
    property("numbers one after the other", testSequence),
    example("every text of up to 4 characters", testShortTexts),
    example("every number of digits, at the limits", testLimits),
    example("the smallest and the largest values", testSmallestAndLargest),
    example("the forms of JSON5", testJson5Forms),
    example("JSON rejects the forms of JSON5", testNoJson5Forms),
    example("an integer has no point and no exponent", testNotAnInteger),
    example("the sign of zero", testZero),
    example("hexadecimal doubles of any length", testLongHexadecimal),
    example("an exponent can undo a very long text", testVeryLong),
    example("a reader works after a failure", testReuse),
  )

  /** The value of a double as bits, so that -0.0 differs from 0.0, and `NaN` is equal to `NaN`. */
  private def bits(value: Double): Long = java.lang.Double.doubleToLongBits(value)

  private val before = "129"
  private val after  = "7.5e3"

  /** The array has digits before and after the text, and the buffer still has digits of an older text. So a reader that
    * looks too far finds another number.
    */
  private def load(reader: Reader, text: String, rules: Rules): Unit = {
    val old   = Array.fill[Byte](text.length + 60)('8')
    val input = (before + text + after).getBytes(ISO_8859_1)
    reader.load(old, 0, old.length, rules, MaxDepth(128))
    reader.load(input, before.length, before.length + text.length, rules, MaxDepth(128))
  }

  private def result[A](reader: Reader, read: Reader => A): SimpleNumberReader.Result[A] =
    try {
      val value = read(reader)
      Right((value, reader.position - before.length))
    } catch {
      case failure: ReadFailure => Left(Failure(failure.position - before.length, failure.getMessage))
    }

  private def int(text: String, rules: Rules): SimpleNumberReader.Result[Int] = {
    val reader = new Reader
    load(reader, text, rules)
    result(reader, _.readInt())
  }

  private def long(text: String, rules: Rules): SimpleNumberReader.Result[Long] = {
    val reader = new Reader
    load(reader, text, rules)
    result(reader, _.readLong())
  }

  private def double(text: String, rules: Rules): SimpleNumberReader.Result[Long] = {
    val reader = new Reader
    load(reader, text, rules)
    result(reader, reader => bits(reader.readDouble()))
  }

  /** Compares the three methods with the simple reader, with both rules. */
  private def check(text: String): Result = {
    val input = text.getBytes(ISO_8859_1)
    Result.all(
      for {
        rules  <- List(Rules.json, Rules.json5)
        result <- List(
                    int(text, rules) ==== SimpleNumberReader.readInt(input, 0, input.length, rules),
                    long(text, rules) ==== SimpleNumberReader.readLong(input, 0, input.length, rules),
                    double(text, rules) ==== SimpleNumberReader
                      .readDouble(input, 0, input.length, rules)
                      .map { case (value, next) => (bits(value), next) },
                  )
      } yield result.log(s"$text ${rules.toString}")
    )
  }

  private def testTexts(texts: Gen[String]): Property =
    for {
      text <- texts.log("text")
    } yield check(text)

  def testStops: Property =
    for {
      text <- Gen.choice1(NumberGens.json, NumberGens.json5).log("text")
    } yield Result.all(List.range(0, text.length).map(length => check(text.take(length))))

  def testRandomIntegers: Property =
    for {
      value <- Gen.long(Range.constant(Long.MinValue, Long.MaxValue)).log("value")
      shift <- Gen.int(Range.constant(0, 63)).log("shift")
    } yield {
      val small = value >> shift
      Result.all(
        List(
          long(small.toString, Rules.json) ==== Right((small, small.toString.length)),
          int(small.toInt.toString, Rules.json) ==== Right((small.toInt, small.toInt.toString.length)),
        )
      )
    }

  /** The byte after a number belongs to the next value. The minus sign separates the numbers. */
  def testSequence: Property =
    for {
      numbers <- Gen.list(Gen.int(Range.constant(1, Int.MaxValue)), Range.linear(1, 20)).log("numbers")
      prices  <- Gen.list(Gen.int(Range.constant(1, 10000000)), Range.linear(1, 20)).log("prices")
    } yield {
      val reader = new Reader
      val texts  = prices.map(price => java.math.BigDecimal.valueOf(-price.toLong, 2).toPlainString)
      load(reader, (numbers ++ numbers).map(number => s"-${number.toString}").mkString + texts.mkString, Rules.json)
      Result.all(
        List(
          numbers.map(_ => reader.readInt()) ==== numbers.map(number => -number),
          numbers.map(_ => reader.readLong()) ==== numbers.map(number => -number.toLong),
          prices.map(_ => reader.readDouble()) ==== texts.map(java.lang.Double.parseDouble),
        )
      )
    }

  /** Stops at the first failure, so that many cases stay fast. */
  private def checkAll(texts: Iterator[String]): Result =
    texts.map(check).find(result => !result.success).getOrElse(Result.success)

  def testShortTexts: Result = {
    val characters                              = "019.-+eExaIN,\u0000".map(_.toString).toList
    def ofLength(length: Int): Iterator[String] =
      if (length == 0) Iterator("") else ofLength(length - 1).flatMap(text => characters.iterator.map(text + _))
    checkAll(Iterator.range(0, 5).flatMap(ofLength))
  }

  def testLimits: Result = {
    val one    = BigInteger.ONE
    val powers =
      List.range(0, 70).map(one.shiftLeft) ++ List.range(0, 30).map(BigInteger.TEN.pow) ++
        List(3, 5, 9).map(times => one.shiftLeft(64).multiply(BigInteger.valueOf(times.toLong)))
    checkAll(
      for {
        power  <- powers.iterator
        delta  <- Iterator.range(-10, 11)
        sign   <- Iterator("", "-")
        ending <- Iterator("", ",", ".", ".5", "e1", "E", "x", " ")
        value = power.add(BigInteger.valueOf(delta.toLong))
        if value.signum >= 0
      } yield s"$sign${value.toString}$ending"
    )
  }

  def testSmallestAndLargest: Result =
    Result.all(
      List(
        int("-2147483648", Rules.json) ==== Right((Int.MinValue, 11)),
        int("2147483647", Rules.json) ==== Right((Int.MaxValue, 10)),
        int("2147483648", Rules.json) ==== Left(Failure(0, "expected an integer from -2147483648 to 2147483647")),
        int("-2147483649", Rules.json) ==== Left(Failure(0, "expected an integer from -2147483648 to 2147483647")),
        int("-0x80000000", Rules.json5) ==== Right((Int.MinValue, 11)),
        int("0xffffffff", Rules.json5) ==== Left(Failure(0, "expected an integer from -2147483648 to 2147483647")),
        long("-9223372036854775808", Rules.json) ==== Right((Long.MinValue, 20)),
        long("9223372036854775807", Rules.json) ==== Right((Long.MaxValue, 19)),
        long("9223372036854775808", Rules.json) ====
          Left(Failure(0, "expected an integer from -9223372036854775808 to 9223372036854775807")),
        long("-9223372036854775809", Rules.json) ====
          Left(Failure(0, "expected an integer from -9223372036854775808 to 9223372036854775807")),
        long("-0x8000000000000000", Rules.json5) ==== Right((Long.MinValue, 19)),
        long("0x7fffffffffffffff", Rules.json5) ==== Right((Long.MaxValue, 18)),
        double("1.7976931348623157e308", Rules.json) ==== Right((bits(Double.MaxValue), 22)),
        double("1.7976931348623159e308", Rules.json) ==== Right((bits(Double.PositiveInfinity), 22)),
        double("-1e999", Rules.json) ==== Right((bits(Double.NegativeInfinity), 6)),
        double("4.9e-324", Rules.json) ==== Right((1L, 8)),
        double("1e-999", Rules.json) ==== Right((0L, 6)),
      )
    )

  def testJson5Forms: Result =
    Result.all(
      List(
        int("+1", Rules.json5) ==== Right((1, 2)),
        int("0x1F", Rules.json5) ==== Right((31, 4)),
        long("-0XdecaF", Rules.json5) ==== Right((-912559L, 8)),
        double("+1", Rules.json5) ==== Right((bits(1.0), 2)),
        double(".5", Rules.json5) ==== Right((bits(0.5), 2)),
        double("-.5", Rules.json5) ==== Right((bits(-0.5), 3)),
        double("5.", Rules.json5) ==== Right((bits(5.0), 2)),
        double("5.e1", Rules.json5) ==== Right((bits(50.0), 4)),
        double("0x10", Rules.json5) ==== Right((bits(16.0), 4)),
        double("Infinity", Rules.json5) ==== Right((bits(Double.PositiveInfinity), 8)),
        double("+Infinity", Rules.json5) ==== Right((bits(Double.PositiveInfinity), 9)),
        double("-Infinity", Rules.json5) ==== Right((bits(Double.NegativeInfinity), 9)),
        double("NaN", Rules.json5) ==== Right((bits(Double.NaN), 3)),
        double("-NaN", Rules.json5) ==== Right((bits(Double.NaN), 4)),
        double("Infinite", Rules.json5) ==== Left(Failure(7, "expected Infinity")),
        double("Na", Rules.json5) ==== Left(Failure(2, "expected NaN")),
        double(".", Rules.json5) ==== Left(Failure(1, "expected a digit")),
        double("0x", Rules.json5) ==== Left(Failure(2, "expected a hexadecimal digit")),
      )
    )

  def testNoJson5Forms: Result =
    Result.all(
      List(
        ("+1", 0, "expected a number"),
        (".5", 0, "expected a number"),
        ("-.5", 1, "expected a digit"),
        ("5.", 2, "expected a digit"),
        ("0x10", 1, "expected a decimal number"),
        ("Infinity", 0, "expected a number"),
        ("-Infinity", 1, "expected a digit"),
        ("NaN", 0, "expected a number"),
        ("01", 1, "expected no digit after a leading 0"),
        ("-00.5", 2, "expected no digit after a leading 0"),
        ("", 0, "expected a number"),
        ("-", 1, "expected a digit"),
        ("1e", 2, "expected a digit"),
        ("1e+", 3, "expected a digit"),
      ).map { case (text, place, message) => double(text, Rules.json) ==== Left(Failure(place, message)) } ++
        List(
          int("01", Rules.json5) ==== Left(Failure(1, "expected no digit after a leading 0")),
          double("01", Rules.json5) ==== Left(Failure(1, "expected no digit after a leading 0")),
        )
    )

  def testNotAnInteger: Result =
    Result.all(
      for {
        (text, place, rules) <- List(
                                  ("1.5", 1, Rules.json),
                                  ("5.0", 1, Rules.json),
                                  ("5e0", 1, Rules.json),
                                  ("-12345678901E2", 12, Rules.json),
                                  ("5.", 1, Rules.json5),
                                  (".5", 0, Rules.json5),
                                  ("-Infinity", 1, Rules.json5),
                                  ("NaN", 0, Rules.json5),
                                )
        result               <- List(
                                  int(text, rules) ==== Left(Failure(place, "expected an integer")),
                                  long(text, rules) ==== Left(Failure(place, "expected an integer")),
                                )
      } yield result
    )

  def testZero: Result =
    Result.all(
      List("-0", "-0.0", "-0e5", "-0.000000000000000000000000", "-1e-999").map(text =>
        double(text, Rules.json) ==== Right((bits(-0.0d), text.length))
      ) ++ List(
        double("0", Rules.json) ==== Right((bits(0.0d), 1)),
        double("0e999999999999999999999", Rules.json) ==== Right((bits(0.0d), 23)),
        double("-0x0", Rules.json5) ==== Right((bits(-0.0d), 4)),
        int("-0", Rules.json) ==== Right((0, 2)),
      )
    )

  def testLongHexadecimal: Result =
    checkAll(
      for {
        zeros <- Iterator(0, 1, 3, 20, 240, 241, 243, 300)
        start <- Iterator(
                   "1",
                   "fffffffffffff7",
                   "fffffffffffff8",
                   "fffffffffffffc",
                   "10000000000000",
                   "20000000000001",
                   "20000000000002",
                   "20000000000003",
                   "ffffffffffffffff",
                   "8000000000000400",
                   "8000000000000c00",
                   "80000000000004000",
                   "80000000000004001",
                   "8000000000000bfffffff",
                   "0"
                 )
        end   <- Iterator("", "0", "1")
      } yield s"0x$start${"0" * zeros}$end"
    )

  def testVeryLong: Result = {
    val count = 2000000
    val zeros = "0" * count
    Result.all(
      List(
        (s"0.${zeros}1e2000001", 1.0),
        (s"0.${zeros}123456789012345678901234567890e2000001", 1.2345678901234568),
        // half of the way between 1 and the next double, and then above it
        (s"0.${zeros}100000000000000011102230246251565404236316680908203125e2000001", 1.0),
        (s"0.${zeros}100000000000000011102230246251565404236316680908203125${zeros}1e2000001", 1.0000000000000002),
        (s"1${zeros}e-2000000", 1.0),
        (s"1${zeros}e-1999999", 10.0),
        (s"1$zeros", Double.PositiveInfinity),
        (s"1e$zeros", 1.0),
        (s"1e${zeros}2", 100.0),
        (s"1e-1$zeros", 0.0),
        ("1" * count + "e-1999999", 1.1111111111111112),
      ).map {
        case (text, expected) =>
          (double(text, Rules.json) ==== Right((bits(expected), text.length)))
            .log(s"${text.take(40)}...${text.takeRight(20)}")
      } ++ List(
        long("1" * count, Rules.json) ==== Left(Failure(0, SimpleNumberReader.IntegerNames(true))),
        double("0x" + zeros + "1" + zeros, Rules.json5) ==== Right((bits(Double.PositiveInfinity), 2 * count + 3)),
      )
    )
  }

  def testReuse: Result = {
    val reader = new Reader
    Result.all(
      List("1.", "x", "99999999999999999999").map { text =>
        load(reader, text, Rules.json)
        val failed = result(reader, _.readLong())
        load(reader, "12.5", Rules.json)
        Result.assert(failed.isLeft).and(result(reader, _.readDouble()) ==== Right((12.5, 4)))
      }
    )
  }

}
