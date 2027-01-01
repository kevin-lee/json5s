package json5s.internal

import hedgehog.*
import hedgehog.runner.*

/** Texts near the longest string of V8. The engine joins such strings without copying them, so this needs no memory. */
object LongTextSpec extends Properties {

  override def tests: List[Test] = List(
    example("a text that is too long for the engine is a failure", testTooLong),
    example("a text with many pieces", testManyPieces),
  )

  private def failure(write: => Unit): Either[String, Unit] =
    try Right(write)
    catch {
      case failed: WriteFailure => Left(failed.getMessage)
    }

  def testTooLong: Result = {
    // `*` would join 2^27 strings
    val quarter = "a".repeat(1 << 27)
    val writer  = new Writer
    writer.start(Rules.json)
    List.fill(3)(()).foreach(_ => writer.writePart(quarter))
    writer.writePart("a".repeat((1 << 27) - 24))
    val longest = writer.toText.length
    val tooLong = Left("The text needs 536870889 characters, but at most 536870888 are possible")
    val results = List(
      longest ==== Writer.MostCharacters,
      failure(writer.writePart("")) ==== Right(()),
      failure(writer.writePart("a")) ==== tooLong,
      failure(writer.writeText("a", 0)) ==== tooLong,
      failure(writer.writeText("\n", 0)).isLeft ==== true,
      failure(writer.writeInt(1)) ==== tooLong,
      failure(writer.writeLong(1L)) ==== tooLong,
      failure(writer.writeDouble(1.0)) ==== tooLong,
      failure(writer.writeBoolean(true)).isLeft ==== true,
      writer.toText.length ==== longest,
    )
    writer.start(Rules.json)
    writer.writeText("b", 0)
    Result.all(results :+ (writer.toText ==== "b"))
  }

  def testManyPieces: Result = {
    val writer = new Writer
    writer.start(Rules.json)
    List.range(0, 300000).foreach { _ =>
      writer.writeInt(7)
      writer.writePart(",")
    }
    Result.all(
      List(
        Result.assert(writer.toText == "7," * 300000),
        writer.toBytes.length ==== 600000,
      )
    )
  }

}
