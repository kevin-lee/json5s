package json5s.internal

import java.util.Arrays
import scala.scalajs.js
import scala.scalajs.js.typedarray.*

/** Turns UTF-8 bytes into a string of the engine and back.
  *
  * The decoder of the engine rejects malformed bytes, but it does not tell where they are. So [[decodeMalformed]] gives a
  * string with a mark for each of them. The mark is the second half of a surrogate pair without the first half. Valid
  * UTF-8 never gives such a character, so the reader can find the marks. It reports them where they matter, and it ignores
  * them in comments and in skipped strings, as the reader for the other platforms does.
  */
private[json5s] object Utf8 {

  /** By default, the decoder puts a replacement character in place of malformed bytes, and it leaves out a byte order mark
    * at the start. In JSON that mark is an error, and in JSON5 it is white space.
    */
  private lazy val decoder = js
    .Dynamic
    .newInstance(js.Dynamic.global.TextDecoder)(
      "utf-8",
      js.Dynamic.literal(fatal = true, ignoreBOM = true),
    )

  private lazy val encoder = js.Dynamic.newInstance(js.Dynamic.global.TextEncoder)()

  /** The text, or `null` when a byte is malformed.
    *
    * It throws an exception when the range is not inside `source`, or when the engine cannot have such a long string.
    */
  def decode(source: Array[Byte], from: Int, until: Int): String = {
    if (from < 0 || from > until || until > source.length)
      throw new IndexOutOfBoundsException(
        s"The range from ${from.toString} until ${until.toString} is outside an array of ${source.length.toString} bytes"
      )
    val bytes = if (from == 0 && until == source.length) source else Arrays.copyOfRange(source, from, until)
    try decoder.decode(bytes.toTypedArray).asInstanceOf[String]
    catch {
      case _: js.JavaScriptException =>
        if (hasMalformedByte(source, from, until)) null
        else
          throw new IllegalArgumentException(
            s"The input has ${(until - from).toString} bytes, and this JavaScript engine has no string for them"
          )
    }
  }

  private def hasMalformedByte(source: Array[Byte], from: Int, until: Int): Boolean = {
    var p    = from
    var size = 1
    while (p < until && size > 0) {
      size = sizeAt(source, p, until)
      p += size
    }
    size == 0
  }

  /** The number of bytes of the character at `p`, or 0 when it is malformed. */
  private def sizeAt(source: Array[Byte], p: Int, until: Int): Int = {
    val first = source(p) & 0xff
    val size  = if (first < 0x80) 1 else if (first < 0xc2) 0 else if (first < 0xe0) 2 else if (first < 0xf0) 3 else 4
    if (p + size > until || !hasTail(source, p, size)) 0
    else if (size < 3) size
    else {
      // a long form, half of a surrogate pair, or more than U+10FFFF
      val code = codePointAt(source, p, size)
      if (size == 3) { if (code < 0x800 || (code & 0xf800) == 0xd800) 0 else 3 }
      else if (first > 0xf4 || code < 0x10000 || code > 0x10ffff) 0
      else 4
    }
  }

  private def hasTail(source: Array[Byte], p: Int, size: Int): Boolean = {
    var i = 1
    while (i < size && (source(p + i) & 0xc0) == 0x80) i += 1
    i >= size
  }

  private def codePointAt(source: Array[Byte], p: Int, size: Int): Int = {
    var code = if (size == 1) source(p).toInt else source(p) & (0x7f >> size)
    var i    = 1
    while (i < size) {
      code = code << 6 | source(p + i) & 0x3f
      i += 1
    }
    code
  }

  /** The text with a mark for each malformed byte. It needs 1 character for each byte at most. */
  def decodeMalformed(source: Array[Byte], from: Int, until: Int): String = {
    val characters = new Array[Char](until - from)
    var count      = 0
    var p          = from
    while (p < until) {
      val size = sizeAt(source, p, until)
      val code = if (size == 0) FirstMark | source(p) & 0xff else codePointAt(source, p, size)
      if (size == 4) {
        characters(count) = Character.highSurrogate(code)
        characters(count + 1) = Character.lowSurrogate(code)
        count += 2
      } else {
        characters(count) = code.toChar
        count += 1
      }
      p += Math.max(size, 1)
    }
    new String(characters, 0, count)
  }

  final private val FirstMark = 0xdc00

  /** Tells if the character at `p` stands for a malformed byte. The text comes from [[decodeMalformed]]. */
  def isMark(text: String, p: Int): Boolean =
    p < text.length && Character.isLowSurrogate(text.charAt(p)) && !(p > 0 && Character.isHighSurrogate(
      text.charAt(p - 1)
    ))

  /** The number of bytes that the characters before `until` had. */
  def length(text: String, until: Int): Int = {
    var size = 0
    var p    = 0
    while (p < until) {
      val c = text.charAt(p).toInt
      size += (if (c < 0x80) 1
               else if (c < 0x800) 2
               else if (!Character.isSurrogate(c.toChar)) 3
               else if (isMark(text, p)) 1
               else 2) // each half of a pair
      p += 1
    }
    size
  }

  /** The first byte of a character. `c` is a mark or the first half of a pair when it is a surrogate. */
  def firstByte(c: Int): Byte =
    (if (c < 0x80) c
     else if (c < 0x800) 0xc0 | c >> 6
     else if (!Character.isSurrogate(c.toChar)) 0xe0 | c >> 12
     else if (c < FirstMark) 0xf0 | (c - 0xd800 + 0x40) >> 8
     else c).toByte

  /** The bytes of a text without half surrogate pairs. */
  def encode(text: String): Array[Byte] = {
    val bytes = encoder.encode(text).asInstanceOf[Uint8Array]
    new Int8Array(bytes.buffer, bytes.byteOffset, bytes.length).toArray
  }

}
