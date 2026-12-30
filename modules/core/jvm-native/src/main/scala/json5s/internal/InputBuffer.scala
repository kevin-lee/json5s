package json5s.internal

import java.util.Objects

/** A copy of the input with room around it, so that a reader can load 8 bytes without a check for the end.
  *
  * The text has 8 zero bytes before it and 32 zero bytes after it. A zero byte is a control character, so each scan for
  * the end of a text stops there. Bytes after these 32 can be left over from an older input.
  *
  * A reader uses one buffer again and again. The array grows when an input needs more room, and it never shrinks. The
  * buffer is not safe for more than one thread.
  */
final private[json5s] class InputBuffer {

  private var array   = new Array[Byte](InputBuffer.Start + InputBuffer.ZerosAfter)
  private var textEnd = InputBuffer.Start

  /** The array with the text. [[load]] can replace it, so do not keep it over a call of `load`. */
  def bytes: Array[Byte] = array

  /** The place after the last byte of the text. The first byte is at [[InputBuffer.Start]]. */
  def end: Int = textEnd

  /** Replaces the text with the bytes of `source` from `from` until `until`. It does not change `source`.
    *
    * It throws an exception when the range is not inside `source`, or when the text is longer than
    * [[InputBuffer.MaxLength]]. The buffer then keeps its old text.
    */
  def load(source: Array[Byte], from: Int, until: Int): Unit = {
    // `System.arraycopy` of Scala Native accepts an empty range outside the array
    val _        = Objects.checkFromToIndex(from, until, source.length)
    val length   = until - from
    val capacity = InputBuffer.capacityFor(array.length, length)
    val target   = if (capacity == array.length) array else new Array[Byte](capacity)
    System.arraycopy(source, from, target, InputBuffer.Start, length)
    val newEnd   = InputBuffer.Start + length
    Mem.setLong(target, newEnd, 0L)
    Mem.setLong(target, newEnd + 8, 0L)
    Mem.setLong(target, newEnd + 16, 0L)
    Mem.setLong(target, newEnd + 24, 0L)
    array = target
    textEnd = newEnd
  }

}

private[json5s] object InputBuffer {

  /** The place of the first byte of the text. A reader can load up to 8 bytes before it. */
  final val Start = 8

  final val ZerosAfter = 32

  /** Some JVMs cannot make a larger array. */
  final val MaxCapacity = Int.MaxValue - 8

  /** The length of the longest text that fits into the buffer. */
  final val MaxLength = MaxCapacity - Start - ZerosAfter

  /** The size of the array for a text. It is `current` when the text fits, and else at least twice as large, so that a
    * series of growing inputs does not make a new array each time.
    */
  def capacityFor(current: Int, length: Int): Int =
    if (length > MaxLength)
      throw new IllegalArgumentException(
        s"The input has ${length.toString} bytes, but at most ${MaxLength.toString} are possible"
      )
    else {
      val needed = Start + length + ZerosAfter
      if (needed <= current) current
      else Math.max(needed, Math.min(current * 2L, MaxCapacity.toLong).toInt)
    }

}
