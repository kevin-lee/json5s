package json5s.internal

import hedgehog.*

import java.nio.charset.StandardCharsets.UTF_8

/** A [[Writer]] whose first array ends with guard bytes, so that a test sees each store after the checked space.
  *
  * The guard bytes are inside the array, because nothing checks the bounds on Scala Native.
  *
  * @param room
  *   the number of bytes that a caller can reserve before the writer needs a new array
  */
final class WriterProbe(room: Int, rules: Rules) {

  private val Guard: Byte = 0x55.toByte
  private val last        = room + WriterBase.SpareBytes
  private val first       = Array.fill(last + 64)(Guard)

  val writer: Writer = new Writer(first, room)
  writer.start(rules)

  def hasFirstArray: Boolean = writer.array eq first

  /** The places after the checked space that a store changed. */
  def changed: List[Int] = first.indices.drop(last).filter(first(_) != Guard).map(_ - last).toList

  def bytes: List[Byte] = writer.toBytes.toList

  /** No store went past the space that the caller reserved. */
  def staysInside: Result = changed ==== Nil

  /** The writer makes a new array only when the first one is too small. */
  def hasFirstArrayWhen(fits: Boolean): Result = hasFirstArray ==== fits

}

object WriterProbe {

  /** Writes a part of 1 to 16 ASCII characters as generated code does on this platform. */
  def writeGeneratedPart(writer: Writer, value: String): Unit = {
    def word(part: String): Long = WordGens.join(part.getBytes(UTF_8).toList)
    if (value.length > 8) writer.writePart(word(value.take(8)), word(value.drop(8)), value.length)
    else writer.writePart(word(value), value.length)
  }

}
