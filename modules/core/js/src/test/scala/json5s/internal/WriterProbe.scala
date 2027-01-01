package json5s.internal

import hedgehog.*

/** The writer of Scala.js joins strings, so it has no space to check. `room` exists for the other platforms. */
final class WriterProbe(room: Int, rules: Rules) {
  require(room >= 0)

  val writer: Writer = new Writer
  writer.start(rules)

  def bytes: List[Byte] = writer.toBytes.toList

  def staysInside: Result = Result.success

  def hasFirstArrayWhen(fits: Boolean): Result = Result.success.log(s"room ${room.toString}, ${fits.toString}")

}

object WriterProbe {

  /** Writes a part as generated code does on this platform. */
  def writeGeneratedPart(writer: Writer, value: String): Unit = writer.writePart(value)

}
