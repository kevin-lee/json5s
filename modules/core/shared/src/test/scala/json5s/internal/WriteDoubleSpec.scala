package json5s.internal

import hedgehog.*
import hedgehog.runner.*

import java.util.SplittableRandom

/** Compares many doubles with [[SimpleNumberWriter]]. The environment variable `JSON5S_DOUBLES` is the number of random
  * doubles.
  *
  * This is the full run, on the JVM, on Scala Native and on Scala.js:
  * {{{
  * JSON5S_DOUBLES=6000000 sbt "coreJVM/testOnly json5s.internal.WriteDoubleSpec"
  * JSON5S_DOUBLES=6000000 sbt "coreNative/testOnly json5s.internal.WriteDoubleSpec"
  * JSON5S_DOUBLES=6000000 sbt "coreJS/testOnly json5s.internal.WriteDoubleSpec"
  * }}}
  */
object WriteDoubleSpec extends Properties {

  private val count: Int = TestSettings.number("JSON5S_DOUBLES", 60000)

  override def tests: List[Test] = List(
    example(s"${count.toString} random doubles", testRandomDoubles),
    example("all powers of two and their neighbors", testPowersOfTwo),
    example("all powers of ten and their neighbors", testPowersOfTen),
    example("doubles in the middle between two texts", testTies),
  )

  private def allRight(values: Iterator[Double]): Result =
    values
      .filter(value => !value.isNaN && !value.isInfinite)
      .flatMap { value =>
        val expected = SimpleNumberWriter.write(value)
        val actual   = NumberText.double(value, Rules.json)
        if (actual == Right(expected)) None.iterator
        else
          Iterator(s"${java.lang.Double.doubleToRawLongBits(value).toString}: ${actual.toString}, expected $expected")
      }
      .take(5)
      .toList ==== Nil

  def testRandomDoubles: Result = allRight(RandomDoubles.make(new SplittableRandom(20L), count))

  private def withNeighbors(value: Double): Iterator[Double] =
    Iterator(value, Math.nextUp(value), Math.nextDown(value), -value)

  def testPowersOfTwo: Result =
    allRight(Iterator.range(-1074, 1024).map(Math.scalb(1.0, _)).flatMap(withNeighbors))

  def testPowersOfTen: Result =
    allRight(
      Iterator
        .range(-323, 309)
        .map(power => java.lang.Double.parseDouble(s"1e${power.toString}"))
        .flatMap(withNeighbors)
    )

  /** Above 2^53, many doubles end with a 5 after the last digit of the text. The even digit is right. */
  def testTies: Result = {
    val source = new SplittableRandom(21L)
    allRight(Iterator.fill(20000)(((1L << 53) + source.nextLong(1L << 53)) * Math.scalb(1.0, source.nextInt(8) - 4)))
  }

}
