package json5s.internal

import json5s.JsonPath

import java.nio.charset.StandardCharsets.UTF_8
import java.util.Arrays

/** The part of [[Writer]] that is the same on the JVM and Scala Native: a buffer that grows, constant parts, numbers, and
  * the text that needs one step for each character.
  *
  * '''Space.''' Most methods do not check the size of the buffer. A caller reserves the space first, with [[reserve]]
  * before the first string, and with the parameter `after` of `writeText` for everything between two strings. So a
  * document needs one check for each string. On Scala Native, nothing else protects the memory after the array.
  *
  * The methods store 8 bytes at once, so they can also change bytes after the text that they write. The next text
  * overwrites them, and the buffer has `WriterBase.SpareBytes` bytes after the space that a caller can reserve.
  *
  * '''Failures.''' A value without a text in the format throws a `WriteFailure`. The text is not complete then, and the
  * writer is ready for the next `start`.
  *
  * One writer can be used again and again. It is not safe for more than one thread. The buffer never shrinks.
  *
  * @param initial the first buffer. A larger one can replace it.
  * @param initialLimit
  *   the end of the space that a caller can reserve in it. The buffer has at least `WriterBase.SpareBytes` bytes after it.
  */
abstract class WriterBase private[internal] (initial: Array[Byte], initialLimit: Int) {

  protected var bytes: Array[Byte] = initial

  /** The end of the space that a caller can reserve. The spare bytes are after it. */
  protected var limit: Int = initialLimit

  /** The place after the last byte of the text. */
  protected var place: Int = 0

  protected var rules: Rules = Rules.json

  /** The buffer, for the tests. */
  private[internal] def array: Array[Byte] = bytes

  /** Starts a new text and forgets the old one, also after a failure. */
  private[json5s] def start(newRules: Rules): Unit = {
    rules = newRules
    place = 0
  }

  /** A copy of the text. */
  private[json5s] def toBytes: Array[Byte] = Arrays.copyOf(bytes, place)

  /** The text as a string. */
  private[json5s] def toText: String = new String(bytes, 0, place, UTF_8)

  /** After a failure, the path of the value that the writer could not write. */
  private[json5s] def path: JsonPath = Locate.pathInBytes(bytes, place)

  /** Ends the use of the writer.
    *
    * @return true when it can wait in the pool for the next call. It keeps the bytes of its last text until another text
    *   overwrites them. With a large buffer it cannot wait (see `Pool.LargestBuffer`).
    */
  private[json5s] def endUse(): Boolean = bytes.length <= Pool.LargestBuffer

  // Space

  /** Makes sure that there is space for `size` more bytes. */
  def reserve(size: Int): Unit = if (size > limit - place) grow(size.toLong)

  /** Replaces the buffer, so that it has space for `size` more bytes. */
  protected def grow(size: Long): Unit = {
    val needed = place + size + WriterBase.SpareBytes
    val larger = Arrays.copyOf(bytes, WriterBase.capacityFor(bytes.length, needed))
    bytes = larger
    limit = larger.length - WriterBase.SpareBytes
  }

  // Constant parts, numbers and Booleans. The caller has reserved the space.

  /** Writes a part of any length. It can have only ASCII characters.
    *
    * Codecs that all platforms share use this method, because a word of 8 bytes is slow in a JavaScript engine. Generated
    * code for the JVM and Scala Native uses the methods with words.
    */
  def writePart(text: String): Unit = {
    val target = bytes
    val at     = place
    val length = text.length
    var index  = 0
    while (index < length) {
      target(at + index) = text.charAt(index).toByte
      index += 1
    }
    place = at + length
  }

  /** Writes a part of up to 8 bytes. The first byte is the lowest one of the word. */
  def writePart(word: Long, length: Int): Unit = {
    val at = place
    Mem.setLong(bytes, at, word)
    place = at + length
  }

  /** Writes a part of 8 to 16 bytes. The first byte is the lowest one of the first word. */
  def writePart(first: Long, second: Long, length: Int): Unit = {
    val at     = place
    val target = bytes
    Mem.setLong(target, at, first)
    Mem.setLong(target, at + 8, second)
    place = at + length
  }

  /** Needs [[TextSize.MostIntBytes]] bytes. */
  def writeInt(value: Int): Unit = place = NumberWriter.writeInt(bytes, place, value)

  /** Needs [[TextSize.MostLongBytes]] bytes. */
  def writeLong(value: Long): Unit = place = NumberWriter.writeLong(bytes, place, value)

  /** Needs [[TextSize.MostDoubleBytes]] bytes. In JSON, it throws a `WriteFailure` for `NaN` and the infinities. */
  def writeDouble(value: Double): Unit = place = NumberWriter.writeDouble(bytes, place, value, rules)

  /** Needs [[TextSize.MostBooleanBytes]] bytes. */
  def writeBoolean(value: Boolean): Unit =
    if (value) writePart(0x65757274L, 4) // true
    else writePart(0x65736c6166L, 5) // false

  // Text with characters that need their own step

  /** Makes sure that there is space for the whole text and `after` more bytes, also when each character is an escape.
    *
    * It counts the bytes only when the largest possible text does not fit. So a text fails only when it is really too long.
    */
  final protected def reserveText(text: String, after: Int): Unit =
    if (text.length * WriterBase.MostCharacterBytes + after > limit - place) {
      val size = WriterBase.textLength(text, rules) + after
      if (size > limit - place) grow(size) else ()
    } else ()

  /** Writes the text from the character `from` on. The characters before it are ASCII, and they are already after `place`.
    *
    * It reserves the space for the whole text and `after` more bytes.
    */
  final protected def writeRest(text: String, from: Int, after: Int): Unit = {
    reserveText(text, after)
    place += from
    val _ = writeCharacters(text, from, text.length)
  }

  /** Writes the characters from `from` until `until` one by one, and two characters of 3 bytes at once. The caller has
    * reserved the space.
    *
    * @return the place in `text` after the last character. It is after `until` when a pair starts before `until`.
    */
  final protected def writeCharacters(text: String, from: Int, until: Int): Int = {
    val target = bytes
    val json5  = rules eq Rules.Json5
    val length = text.length
    var index  = from
    var at     = place
    while (index < until) {
      val c    = text.charAt(index).toInt
      index += 1
      val next = if (c >= 0x800 && index < length) text.charAt(index).toInt else 0
      if (c < 0x80) {
        if (c >= 0x20 && c != '"' && c != '\\') {
          target(at) = c.toByte
          at += 1
        } else at = WriterBase.writeEscape(target, at, c)
      } else if (c < 0x800) {
        Mem.setShort(target, at, (0x80c0 | (c >> 6) | ((c & 0x3f) << 8)).toShort)
        at += 2
      } else if (WriterBase.hasThreeBytes(c, json5)) {
        if (WriterBase.hasThreeBytes(next, json5)) {
          Mem.setLong(target, at, WriterBase.threeBytes(c) | (WriterBase.threeBytes(next).toLong << 24))
          index += 1
          at += 6
        } else {
          Mem.setInt(target, at, WriterBase.threeBytes(c))
          at += 3
        }
      } else if (Character.isSurrogatePair(c.toChar, next.toChar)) {
        val codePoint = Character.toCodePoint(c.toChar, next.toChar)
        Mem.setInt(
          target,
          at,
          0x808080f0 | (codePoint >> 18) | ((codePoint >> 12 & 0x3f) << 8) | ((codePoint >> 6 & 0x3f) << 16) |
            ((codePoint & 0x3f) << 24),
        )
        index += 1
        at += 4
      } else at = WriterBase.writeUnicodeEscape(target, at, c)
    }
    place = at
    index
  }

}

private[json5s] object WriterBase {

  /** The number of bytes after the reserved space that a store can change. A part of 8 bytes needs up to 8 of them, and a
    * number up to `NumberWriter.SpareBytes`.
    */
  final val SpareBytes = 16

  /** Some JVMs cannot make a larger array. */
  final val MaxCapacity = Int.MaxValue - 8

  final val FirstCapacity = 4096

  /** The length of an escape such as `\u001f`. It is a `Long`, so that a product with a length cannot overflow. */
  final val MostCharacterBytes = 6L

  /** The size of a new buffer. It is at least twice as large as the current one, if that is possible, so that a growing
    * text does not need a new buffer each time.
    *
    * It throws a `WriteFailure` when no array is large enough.
    */
  def capacityFor(current: Int, needed: Long): Int =
    if (needed > MaxCapacity)
      throw new WriteFailure(
        s"The text needs ${needed.toString} bytes, but at most ${MaxCapacity.toString} are possible"
      )
    else Math.max(needed, Math.min(current * 2L, MaxCapacity.toLong)).toInt

  /** The number of bytes of a text without its quotes. */
  def textLength(text: String, rules: Rules): Long = {
    val json5  = rules eq Rules.Json5
    val length = text.length
    var size   = 0L
    var index  = 0
    while (index < length) {
      val c = text.charAt(index)
      index += 1
      if (c < 0x80) {
        if (c >= 0x20 && c != '"' && c != '\\') size += 1L
        else size += (if (shortEscape(c.toInt) != 0) 2L else 6L)
      } else if (c < 0x800) size += 2L
      else if (hasThreeBytes(c.toInt, json5)) size += 3L
      else if (index < length && Character.isSurrogatePair(c, text.charAt(index))) {
        size += 4L
        index += 1
      } else size += 6L
    }
    size
  }

  /** Tells if a character is written as its 3 bytes of UTF-8. The others from U+0800 on are half of a pair, or they need an
    * escape in JSON5.
    */
  @inline private def hasThreeBytes(c: Int, json5: Boolean): Boolean =
    c >= 0x800 && (c < 0xd800 || c > 0xdfff) && !(json5 && (c | 1) == 0x2029)

  /** The UTF-8 bytes of a character from U+0800 to U+FFFF. The first byte is the lowest one, and the highest one is 0. */
  @inline private def threeBytes(c: Int): Int = 0x8080e0 | (c >> 12) | ((c >> 6 & 0x3f) << 8) | ((c & 0x3f) << 16)

  /** The letter after the backslash, or 0 when a character needs an escape with 4 digits. */
  private def shortEscape(c: Int): Int =
    c match {
      case '"' | '\\' => c
      case '\n' => 'n'
      case '\r' => 'r'
      case '\t' => 't'
      case '\b' => 'b'
      case '\f' => 'f'
      case _ => 0
    }

  /** Writes the escape of a quote, a backslash or a control character, and returns the place after it. */
  def writeEscape(bytes: Array[Byte], at: Int, c: Int): Int = {
    val letter = shortEscape(c)
    if (letter != 0) {
      Mem.setShort(bytes, at, ('\\' | (letter << 8)).toShort)
      at + 2
    } else writeUnicodeEscape(bytes, at, c)
  }

  private def digit(value: Int): Int = if (value < 10) '0' + value else 'a' - 10 + value

  /** Writes an escape such as `\ud800`, and returns the place after it. */
  def writeUnicodeEscape(bytes: Array[Byte], at: Int, c: Int): Int = {
    Mem.setShort(bytes, at, 0x755c) // \u
    Mem.setInt(
      bytes,
      at + 2,
      digit(c >> 12) | (digit(c >> 8 & 15) << 8) | (digit(c >> 4 & 15) << 16) | (digit(c & 15) << 24),
    )
    at + 6
  }

}
