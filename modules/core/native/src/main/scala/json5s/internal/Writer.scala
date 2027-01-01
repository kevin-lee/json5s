package json5s.internal

import scala.scalanative.annotation.alwaysinline
import scala.scalanative.libc.string.memcpy
import scala.scalanative.runtime.CharArray
import scala.scalanative.unsafe.*
import scala.scalanative.unsigned.*

/** Writes one JSON or JSON5 text as UTF-8. [[WriterBase]] has the rules for the space and for failures.
  *
  * '''Not stable.''' This class is public, because generated code calls it from the package of a user. Its methods can change in
  * every release.
  *
  * This class has the way to copy a string on Scala Native.
  */
final class Writer private[internal] (initial: Array[Byte], initialLimit: Int)
    extends WriterBase(initial, initialLimit) {

  private[json5s] def this() =
    this(new Array[Byte](WriterBase.FirstCapacity), WriterBase.FirstCapacity - WriterBase.SpareBytes)

  /** A part of the text of a string. */
  private val characters = new Array[Char](Writer.ChunkSize)

  /** Writes the text of a string without its quotes, and reserves `after` bytes for everything up to the next string.
    *
    * Half of a surrogate pair becomes an escape. In JSON5, U+2028 and U+2029 do too. It throws a `WriteFailure` for
    * `null`, and when the text does not fit into an array.
    */
  def writeText(text: String, after: Int): Unit = {
    if (text eq null) throw new WriteFailure("null is not a string")
    val length  = text.length
    if (length + after.toLong > limit - place) grow(length + after.toLong)
    var isPlain = true
    var from    = 0
    while (from < length) {
      val start = from
      val count = Math.min(length - start, Writer.ChunkSize)
      text.getChars(start, start + count, characters, 0)
      while (from < start + count) {
        val done = Writer.copyPlain(characters, from - start, count, bytes, place)
        place += done
        from += done
        if (from < start + count) {
          if (isPlain) {
            // the space is for the whole text, so the place must be the start of the text
            place -= from
            reserveText(text, after)
            place += from
            isPlain = false
          }
          from = writeCharacters(text, from, Math.min(from + Writer.groupSize(characters(from - start)), length))
        }
      }
    }
  }

}

private[json5s] object Writer {

  final private val ChunkSize = 1024

  /** The number of characters that go one by one, after a character that is not plain ASCII. After a character of 3 bytes,
    * more of them often follow, for example in Korean text. An emoji or an escape is often alone.
    */
  private def groupSize(c: Char): Int = if (c < 0x800 || Character.isSurrogate(c)) 8 else 32

  /** Copies ASCII characters that need no escape, from the character `from` on. It stops at another character or up to 7
    * characters before it.
    *
    * @return the number of characters that it copied
    */
  private def copyPlain(characters: Array[Char], from: Int, count: Int, bytes: Array[Byte], at: Int): Int = {
    val shift = at - from
    val last  = count - 8
    var index = from
    while (index <= last) {
      val word = pack(characters, index)
      if (word == 0L || WordTest.doubleQuotes(word) != 0L) return index - from
      Mem.setLong(bytes, shift + index, word)
      index += 8
    }
    if (index < count && last >= 0) {
      // The last word overlaps characters that are already written. When they are plain too, it writes the same bytes.
      val word = pack(characters, last)
      if (word != 0L && WordTest.doubleQuotes(word) == 0L) {
        Mem.setLong(bytes, shift + last, word)
        index = count
      }
    }
    while (index < count) {
      val c = characters(index)
      if (c >= 0x20 && c < 0x80 && c != '"' && c != '\\') {
        bytes(shift + index) = c.toByte
        index += 1
      } else return index - from
    }
    index - from
  }

  /** The 8 characters from `index` on as 8 bytes, or 0 when one of them is not ASCII. */
  @alwaysinline private[internal] def pack(characters: Array[Char], index: Int): Long = {
    val first  = load(characters, index)
    val second = load(characters, index + 4)
    if (((first | second) & 0xff80ff80ff80ff80L) != 0L) 0L
    else narrow(first) | (narrow(second) << 32)
  }

  /** Moves the low bytes of 4 characters next to each other. */
  @alwaysinline private def narrow(word: Long): Long = {
    val pairs = (word | (word >>> 8)) & 0x0000ffff0000ffffL
    (pairs | (pairs >>> 16)) & 0xffffffffL
  }

  /** 4 characters as one word. `Mem` tells why it uses `memcpy`. */
  @alwaysinline private def load(characters: Array[Char], index: Int): Long = {
    val word = stackalloc[Long]()
    val _    = memcpy(word, characters.asInstanceOf[CharArray].atUnsafe(index).asInstanceOf[Ptr[Byte]], 8.toCSize)
    !word
  }

}
