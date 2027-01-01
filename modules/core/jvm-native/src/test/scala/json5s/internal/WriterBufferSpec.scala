package json5s.internal

import hedgehog.*
import hedgehog.runner.*

import scala.util.Try

/** The buffer of [[WriterBase]]. The writer for Scala.js has none. */
object WriterBufferSpec extends Properties {

  override def tests: List[Test] = List(
    property("reserve makes a new buffer only when the space is too small", testReserve),
    example("more space than an array can have", testTooLarge),
    example("the size of a new array", testCapacity),
  )

  /** The failure and its message, or the text. */
  private def failure(write: => Unit): Either[String, Unit] =
    Try(write).toEither.left.map {
      case failed: WriteFailure => failed.getMessage
      case other => other.toString
    }

  def testReserve: Property =
    for {
      length <- Gen.int(Range.linear(0, 300)).log("length")
      size   <- Gen.int(Range.linear(0, 3000)).log("size")
    } yield Result.all(
      List(-1, 0, 1).filter(_ + size >= 0).map { more =>
        val probe  = new WriterProbe(length + size, Rules.json)
        val writer = probe.writer
        writer.writeText("a" * length, 0)
        writer.reserve(size + more)
        Result
          .all(
            List(
              probe.hasFirstArray ==== (more <= 0),
              Result.assert(writer.array.length >= length + size + more + WriterBase.SpareBytes).log("too small"),
              probe.bytes ==== List.fill(length)('a'.toByte),
            )
          )
          .log(more.toString)
      }
    )

  /** Nothing overflows, and the writer does not make a large array first. */
  def testTooLarge: Result = {
    def tooLarge(size: Long): Either[String, Unit] =
      Left(s"The text needs ${size.toString} bytes, but at most 2147483639 are possible")
    val writer                                     = new Writer
    writer.start(Rules.json)
    writer.writeText("abc", 0)
    val spare                                      = WriterBase.SpareBytes.toLong
    Result.all(
      List(
        failure(writer.reserve(Int.MaxValue)) ==== tooLarge(3L + Int.MaxValue + spare),
        failure(writer.writeText("de", Int.MaxValue)) ==== tooLarge(3L + 2L + Int.MaxValue + spare),
        failure(writer.writeText("d" * 20, Int.MaxValue)) ==== tooLarge(3L + 20L + Int.MaxValue + spare),
        failure(writer.writeText("한" * 20, Int.MaxValue)).isLeft ==== true,
        writer.toBytes.toList ==== List[Byte]('a', 'b', 'c'),
      )
    )
  }

  def testCapacity: Result = {
    val largest = WriterBase.MaxCapacity
    Result.all(
      List(
        WriterBase.capacityFor(100, 101L) ==== 200,
        WriterBase.capacityFor(100, 201L) ==== 201,
        WriterBase.capacityFor(0, 1L) ==== 1,
        WriterBase.capacityFor(1 << 30, (1L << 30) + 1L) ==== largest,
        WriterBase.capacityFor(100, largest.toLong) ==== largest,
        failure { val _ = WriterBase.capacityFor(100, largest + 1L) } ====
          Left("The text needs 2147483640 bytes, but at most 2147483639 are possible"),
        failure { val _ = WriterBase.capacityFor(largest, 6L * Int.MaxValue) } ====
          Left("The text needs 12884901882 bytes, but at most 2147483639 are possible"),
      )
    )
  }

}
