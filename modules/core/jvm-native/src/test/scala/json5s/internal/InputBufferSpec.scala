package json5s.internal

import hedgehog.*
import hedgehog.runner.*

import scala.util.Try

object InputBufferSpec extends Properties {

  override def tests: List[Test] = List(
    example("a new buffer holds an empty text", testNew),
    property("the buffer equals each input, with zero bytes around it", testLoad),
    property("a part of an array", testPart),
    property("a wrong range fails and keeps the text", testWrongRange),
    property("a scan stops at the end of a text without special bytes", testScan),
    property("the capacity is large enough and grows at least twofold", testCapacity),
    example("the capacity at the limits", testCapacityLimits),
  )

  private def genInput: Gen[List[Byte]] =
    Gen.choice1(
      WordGens.anyByte.list(Range.linear(0, 40)),
      WordGens.anyByte.list(Range.linear(0, 1000)),
    )

  private def checkText(buffer: InputBuffer, text: List[Byte]): Result =
    Result.all(
      List(
        buffer.end ==== InputBuffer.Start + text.length,
        buffer.bytes.toList.take(text.length + 40) ==== List.fill[Byte](8)(0) ++ text ++ List.fill[Byte](32)(0),
      )
    )

  def testNew: Result = checkText(new InputBuffer, Nil)

  def testLoad: Property =
    for {
      inputs <- genInput.list(Range.linear(1, 10)).log("inputs")
    } yield {
      val buffer = new InputBuffer
      Result.all(
        inputs.map { input =>
          val source = input.toArray
          buffer.load(source, 0, source.length)
          checkText(buffer, input).and(source.toList ==== input)
        }
      )
    }

  def testPart: Property =
    for {
      before <- genInput.log("before")
      text   <- genInput.log("text")
      after  <- genInput.log("after")
    } yield {
      val buffer = new InputBuffer
      buffer.load((before ++ text ++ after).toArray, before.length, before.length + text.length)
      checkText(buffer, text)
    }

  def testWrongRange: Property =
    for {
      text  <- genInput.log("text")
      range <- Gen
                 .element1((-1, 0), (-1, text.length), (0, text.length + 1), (text.length + 1, text.length + 1), (1, 0))
                 .log("range")
    } yield {
      val buffer        = new InputBuffer
      val source        = text.toArray
      val (from, until) = range
      buffer.load(source, 0, source.length)
      Result
        .assert(Try(buffer.load(source, from, until)).isFailure)
        .log("it did not fail")
        .and(checkText(buffer, text))
    }

  /** The older and longer text has a quote at each place, so a scan that uses old bytes stops at the wrong place. */
  def testScan: Property =
    for {
      length <- Gen.int(Range.linear(0, 100)).log("length")
      from   <- Gen.int(Range.linear(0, length)).log("from")
    } yield {
      val buffer = new InputBuffer
      buffer.load(Array.fill[Byte](length + 100)('"'), 0, length + 100)
      buffer.load(Array.fill[Byte](length)('a'), 0, length)
      TextScan.end(buffer.bytes, InputBuffer.Start + from) ==== buffer.end
    }

  def testCapacity: Property =
    for {
      current <- Gen.int(Range.linear(0, InputBuffer.MaxCapacity)).log("current")
      length  <- Gen
                   .choice1(
                     Gen.int(Range.linear(0, InputBuffer.MaxLength)),
                     Gen.int(Range.constant(0, InputBuffer.MaxLength)),
                   )
                   .log("length")
    } yield {
      val capacity = InputBuffer.capacityFor(current, length.toLong)
      Result.all(
        List(
          Result.assert(capacity >= length + 40).log("too small"),
          Result.assert(capacity <= InputBuffer.MaxCapacity).log("too large"),
          Result
            .assert(capacity == current || capacity >= Math.min(current * 2L, InputBuffer.MaxCapacity.toLong))
            .log("grows too slowly"),
          Result.assert((capacity == current) == (length + 40 <= current)).log("a new array without a need"),
        )
      )
    }

  def testCapacityLimits: Result =
    Result.all(
      List(
        InputBuffer.capacityFor(100, 60) ==== 100,
        InputBuffer.capacityFor(100, 61) ==== 200,
        InputBuffer.capacityFor(100, 1000) ==== 1040,
        InputBuffer.capacityFor(0, InputBuffer.MaxLength) ==== InputBuffer.MaxCapacity,
        Try(InputBuffer.capacityFor(0, InputBuffer.MaxLength + 1)).toEither.left.map(_.getMessage) ====
          Left("The input has 2147483600 bytes, but at most 2147483599 are possible"),
      )
    )

}
