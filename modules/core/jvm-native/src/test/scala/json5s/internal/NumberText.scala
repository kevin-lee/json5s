package json5s.internal

import java.nio.charset.StandardCharsets.ISO_8859_1

/** Writes one number into an array that has exactly the room that [[NumberWriter]] asks for, with guard bytes on both
  * sides. The guard bytes are inside the array, because nothing checks the bounds on Scala Native.
  */
object NumberText {

  private val Guard: Byte = 0x55.toByte
  private val Before      = 3
  private val After       = 40

  def int(value: Int): Either[String, String] =
    write(NumberWriter.MostIntBytes, NumberWriter.writeInt(_, _, value))

  def long(value: Long): Either[String, String] =
    write(NumberWriter.MostLongBytes, NumberWriter.writeLong(_, _, value))

  def double(value: Double, rules: Rules): Either[String, String] =
    write(NumberWriter.MostDoubleBytes, NumberWriter.writeDouble(_, _, value, rules))

  /** The text, or a message when the writer changed a byte outside its room or needed more room than `most`. */
  def write(most: Int, writeNumber: (Array[Byte], Int) => Int): Either[String, String] = {
    val room     = most + NumberWriter.SpareBytes
    val bytes    = Array.fill(Before + room + After)(Guard)
    val next     = writeNumber(bytes, Before)
    val outside  = bytes.indices.filter(i => (i < Before || i >= Before + room) && bytes(i) != Guard)
    // the same number at the end of an array without another byte. The JVM throws an exception when a store does not fit.
    val exact    = new Array[Byte](room)
    val exactEnd = if (outside.isEmpty) writeNumber(exact, 0) else 0
    if (outside.nonEmpty) Left(s"changed the bytes ${outside.map(_ - Before).mkString(", ")}")
    else if (next < Before || next > Before + most) Left(s"the text has ${(next - Before).toString} bytes")
    else {
      val text = new String(bytes, Before, next - Before, ISO_8859_1)
      if (new String(exact, 0, exactEnd, ISO_8859_1) == text) Right(text) else Left(s"another text than $text")
    }
  }

}
