package json5s.internal

import hedgehog.*
import hedgehog.runner.*

/** `OpenStringSpec` runs these tests in a JVM with the flag too. */
object StringBytesSpec extends Properties {

  override def tests: List[Test] =
    if (StringBytes.IS_OPEN)
      List(
        property("text up to U+00FF has one byte for each character", testOneByte),
        property("a text with a character above U+00FF has more bytes than characters", testTwoBytes),
      )
    else List(example("without the flag, nothing gives the array", testClosed))

  private def text(to: Int): Gen[String] =
    Gen.int(Range.constant(0, to)).map(_.toChar).list(Range.linear(0, 100)).map(_.mkString)

  def testOneByte: Property =
    for {
      value <- text(0xff).log("value")
    } yield StringBytes.of(value).toList ==== value.toList.map(_.toByte)

  def testTwoBytes: Property =
    for {
      before <- text(0xffff).log("before")
      wide   <- Gen.int(Range.constant(0x100, 0xffff)).map(_.toChar).log("wide")
      after  <- text(0xffff).log("after")
    } yield {
      val value = s"$before${wide.toString}$after"
      StringBytes.of(value).length ==== value.length * 2
    }

  def testClosed: Result =
    scala.util.Try(StringBytes.of("a")).isFailure ==== true

}
