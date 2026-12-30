package json5s.internal

import java.nio.charset.StandardCharsets.ISO_8859_1
import java.util.Arrays

/** Reads values from UTF-8 bytes, with the rules of JSON or JSON5.
  *
  * A fast method accepts only what most documents have. It leaves for a slower method at the first byte that it does not
  * expect, and only the slower methods look at the rules. So plain JSON is as fast with the JSON5 rules as with the JSON
  * rules.
  *
  * A method throws a [[ReadFailure]] at the first error. After that, only [[load]] makes the reader usable again.
  *
  * A reader uses its buffers again and again, and it is not safe for more than one thread.
  */
final private[json5s] class Reader {
  import Reader.*

  private val input = new InputBuffer
  private var bytes = input.bytes
  private var place = InputBuffer.Start

  /** A place in the buffer minus this number is a position in the input of the caller. */
  private var shift = InputBuffer.Start
  private var json5 = false

  /** The characters of a text that is not plain ASCII. */
  private var characters = new Array[Char](FirstCapacity)

  /** Starts to read the bytes of `source` from `from` until `until`. It copies them. */
  def load(source: Array[Byte], from: Int, until: Int, rules: Rules): Unit = {
    input.load(source, from, until)
    bytes = input.bytes
    place = InputBuffer.Start
    shift = InputBuffer.Start - from
    json5 = rules match {
      case Rules.Json => false
      case Rules.Json5 => true
    }
  }

  /** The place of the next byte in `source`. */
  def position: Int = place - shift

  private def fail(at: Int, message: String): Nothing = throw new ReadFailure(at - shift, message)

  // Strings

  /** Reads a string. Its first quote must be the next byte.
    *
    * An escape can stand for half of a surrogate pair. The result keeps it, as JavaScript does.
    */
  def readString(): String = {
    val first = bytes(place)
    if (first == '"') {
      place += 1
      textInDoubleQuotes()
    } else if (first == '\'' && json5) {
      place += 1
      textInSingleQuotes()
    } else fail(place, "expected a string")
  }

  private def textInDoubleQuotes(): String = {
    val from = place
    val end  = endOfPlainDoubleQuotes(bytes, from)
    if (bytes(end) == '"') {
      place = end + 1
      new String(bytes, from, end - from, ISO_8859_1)
    } else decodeText(from, end, '"')
  }

  private def textInSingleQuotes(): String = {
    val from = place
    val end  = endOfPlainSingleQuotes(bytes, from)
    if (bytes(end) == '\'') {
      place = end + 1
      new String(bytes, from, end - from, ISO_8859_1)
    } else decodeText(from, end, '\'')
  }

  /** Decodes a text into [[characters]] and makes a `String` from them.
    *
    * It tests for two characters of 3 bytes first, because Chinese, Japanese and Korean texts have many of them. Then it
    * takes up to 8 ASCII characters. The byte after them selects the next step.
    *
    * @param from the place after the first quote
    * @param at the first byte that is not a plain ASCII character. All bytes before it are.
    */
  private def decodeText(from: Int, at: Int, quote: Byte): String = {
    val b     = bytes
    var chars = withRoomFor(at - from)
    var count = 0
    while (count < at - from) {
      chars(count) = b(from + count).toChar
      count += 1
    }
    var p     = at
    while (true) {
      chars = withRoomFor(count)
      val word = Mem.getLong(b, p)
      if ((word & 0xc0c0f0c0c0f0L) == 0x8080e08080e0L) {
        val first  = threeBytes(word)
        val second = threeBytes(word >>> 24)
        if (isMalformed(first)) fail(p, NotUtf8)
        if (isMalformed(second)) fail(p + 3, NotUtf8)
        chars(count) = first.toChar
        chars(count + 1) = second.toChar
        count += 2
        p += 6
      } else if ((word & 0xc0c0f0L) == 0x8080e0L) {
        val character = threeBytes(word)
        if (isMalformed(character)) fail(p, NotUtf8)
        chars(count) = character.toChar
        count += 1
        p += 3
      } else {
        val mask  = if (quote == '"') WordTest.doubleQuotes(word) else WordTest.singleQuotes(word)
        val clean = WordTest.firstMarked(mask)
        if (clean > 0) {
          putEight(chars, count, word)
          count += clean
          p += clean
        }
        if (clean < 8) {
          val byte = b(p)
          if (byte == quote) {
            place = p + 1
            return new String(chars, 0, count)
          } else if (byte == '\\') {
            val character = escape(p + 1)
            if (character != NoCharacter) {
              chars(count) = character.toChar
              count += 1
            }
            p = place
          } else if (byte >= 0) {
            checkControlCharacter(p, byte)
            chars(count) = byte.toChar
            count += 1
            p += 1
          } else if (byte >= FirstOfFourBytes) {
            val character = fourBytes(p)
            chars(count) = Character.highSurrogate(character)
            chars(count + 1) = Character.lowSurrogate(character)
            count += 2
            p += 4
          } else if (byte < FirstOfThreeBytes) {
            chars(count) = twoBytes(p)
            count += 1
            p += 2
          } else if (clean == 0) fail(p, NotUtf8)
          // else a character of 3 bytes starts here, and the next step reads it
        }
      }
    }
    ""
  }

  /** The array for the characters, with room for the largest step after the first `count` characters. */
  @inline private def withRoomFor(count: Int): Array[Char] =
    if (count + LargestStep <= characters.length) characters else grow(count + LargestStep)

  private def grow(needed: Int): Array[Char] = {
    val doubled = Math.min(characters.length * 2L, InputBuffer.MaxCapacity.toLong).toInt
    characters = Arrays.copyOf(characters, Math.max(needed, doubled))
    characters
  }

  /** The character of 2 bytes at `p`. */
  private def twoBytes(p: Int): Char = {
    val first  = bytes(p)
    val second = bytes(p + 1)
    if (first < FirstOfTwoBytes || (second & 0xc0) != 0x80) fail(p, NotUtf8)
    else ((first & 0x1f) << 6 | second & 0x3f).toChar
  }

  /** The code point of 4 bytes at `p`. */
  private def fourBytes(p: Int): Int = {
    val word      = Mem.getInt(bytes, p)
    val codePoint = (word & 0x07) << 18 | (word >>> 8 & 0x3f) << 12 | (word >>> 16 & 0x3f) << 6 | word >>> 24 & 0x3f
    if ((word & 0xc0c0c0f8) != 0x808080f0 || codePoint < 0x10000 || codePoint > 0x10ffff) fail(p, NotUtf8)
    else codePoint
  }

  /** `p` is the place of a raw control character. */
  private def checkControlCharacter(p: Int, byte: Byte): Unit =
    if (p >= input.end) fail(p, NoEnd)
    else if (!json5) fail(p, "expected an escape in place of a control character")
    else if (byte == '\n' || byte == '\r') fail(p, "expected an escape in place of a line end")
    else ()

  /** Reads the escape after a backslash, and sets [[place]] to the byte after it.
    *
    * @param p the place after the backslash
    * @return the character, or [[NoCharacter]] when the escape adds nothing to the text
    */
  private def escape(p: Int): Int = {
    place = p + 1
    bytes(p).toInt match {
      case '"' => '"'.toInt
      case '\\' => '\\'.toInt
      case '/' => '/'.toInt
      case 'b' => '\b'.toInt
      case 'f' => '\f'.toInt
      case 'n' => '\n'.toInt
      case 'r' => '\r'.toInt
      case 't' => '\t'.toInt
      case 'u' => hexadecimal(p + 1, 4)
      case byte =>
        if (p >= input.end) fail(p, NoEnd)
        else if (json5) json5Escape(p, byte)
        else fail(p, NotAnEscape)
    }
  }

  private def json5Escape(p: Int, byte: Int): Int =
    byte match {
      case 'v' => 0x0b
      case 'x' => hexadecimal(p + 1, 2)
      case '0' =>
        val next = bytes(p + 1)
        if (next >= '0' && next <= '9') fail(p + 1, "expected no digit after \\0") else 0
      case '\n' => NoCharacter
      case '\r' =>
        if (bytes(p + 1) == '\n') place = p + 2
        NoCharacter
      case _ =>
        if (byte >= '1' && byte <= '9') fail(p, NotAnEscape)
        else if (byte >= 0) byte
        else {
          // U+2028 and U+2029 continue the line. Any other character stands for itself, so the caller reads it.
          val lineEnd = (Mem.getInt(bytes, p) & 0xfeffff) == 0xa880e2
          place = if (lineEnd) p + 3 else p
          NoCharacter
        }
    }

  /** Reads the digits of an escape, and sets [[place]] to the byte after them. */
  private def hexadecimal(from: Int, count: Int): Int = {
    var value = 0
    var p     = from
    while (p < from + count) {
      val digit = hexadecimalDigit(bytes(p))
      if (digit < 0) fail(p, if (p >= input.end) NoEnd else "expected a hexadecimal digit")
      value = value << 4 | digit
      p += 1
    }
    place = p
    value
  }

}

private[json5s] object Reader {

  final private val FirstCapacity = 256

  /** 7 ASCII characters and then a surrogate pair. */
  final private val LargestStep = 9

  /** An escape that adds nothing to the text, for example a backslash before a line end. */
  final private val NoCharacter = -1

  // The lowest first byte of a character of 2, 3 and 4 bytes. Lower negative bytes cannot start a character.
  final private val FirstOfTwoBytes   = 0xc2.toByte
  final private val FirstOfThreeBytes = 0xe0.toByte
  final private val FirstOfFourBytes  = 0xf0.toByte

  final private val NotUtf8     = "expected valid UTF-8"
  final private val NoEnd       = "expected the end of the string"
  final private val NotAnEscape = "expected a valid escape"

  /** The place of the first byte from `from` that ends or interrupts a text in double quotes.
    *
    * It needs no check for the end, because the zero bytes after the text stop it.
    *
    * It takes four words per step, because the JIT compiler of the JVM does not unroll a loop without a fixed end. With
    * one word per step, a string of 256 characters needs 47 ns and not 33 ns. A loop that counts to a fixed end is as
    * fast for long strings, but it needs up to 2 ns more for short ones.
    */
  def endOfPlainDoubleQuotes(bytes: Array[Byte], from: Int): Int = {
    var p = from
    while (true) {
      val first  = WordTest.doubleQuotes(Mem.getLong(bytes, p))
      if (first != 0L) return p + WordTest.firstMarked(first)
      val second = WordTest.doubleQuotes(Mem.getLong(bytes, p + 8))
      if (second != 0L) return p + 8 + WordTest.firstMarked(second)
      val third  = WordTest.doubleQuotes(Mem.getLong(bytes, p + 16))
      if (third != 0L) return p + 16 + WordTest.firstMarked(third)
      val fourth = WordTest.doubleQuotes(Mem.getLong(bytes, p + 24))
      if (fourth != 0L) return p + 24 + WordTest.firstMarked(fourth)
      p += 32
    }
    p
  }

  /** The same as [[endOfPlainDoubleQuotes]] for a text in single quotes. */
  def endOfPlainSingleQuotes(bytes: Array[Byte], from: Int): Int = {
    var p = from
    while (true) {
      val first  = WordTest.singleQuotes(Mem.getLong(bytes, p))
      if (first != 0L) return p + WordTest.firstMarked(first)
      val second = WordTest.singleQuotes(Mem.getLong(bytes, p + 8))
      if (second != 0L) return p + 8 + WordTest.firstMarked(second)
      val third  = WordTest.singleQuotes(Mem.getLong(bytes, p + 16))
      if (third != 0L) return p + 16 + WordTest.firstMarked(third)
      val fourth = WordTest.singleQuotes(Mem.getLong(bytes, p + 24))
      if (fourth != 0L) return p + 24 + WordTest.firstMarked(fourth)
      p += 32
    }
    p
  }

  /** The value of the lowest 3 bytes of a word. */
  @inline private def threeBytes(word: Long): Int =
    ((word & 0x0fL) << 12 | (word >>> 8 & 0x3fL) << 6 | word >>> 16 & 0x3fL).toInt

  /** A character of 3 bytes below U+0800 has a shorter form, and half of a surrogate pair is not a character. */
  @inline private def isMalformed(threeBytes: Int): Boolean =
    threeBytes < 0x800 || (threeBytes & 0xf800) == 0xd800

  /** Writes the 8 bytes of a word as characters. */
  @inline private def putEight(chars: Array[Char], at: Int, word: Long): Unit = {
    chars(at) = (word & 0xffL).toChar
    chars(at + 1) = (word >>> 8 & 0xffL).toChar
    chars(at + 2) = (word >>> 16 & 0xffL).toChar
    chars(at + 3) = (word >>> 24 & 0xffL).toChar
    chars(at + 4) = (word >>> 32 & 0xffL).toChar
    chars(at + 5) = (word >>> 40 & 0xffL).toChar
    chars(at + 6) = (word >>> 48 & 0xffL).toChar
    chars(at + 7) = (word >>> 56).toChar
  }

  private def hexadecimalDigit(byte: Byte): Int = {
    val lower = byte | 0x20
    if (byte >= '0' && byte <= '9') byte - '0'
    else if (lower >= 'a' && lower <= 'f') lower - 'a' + 10
    else -1
  }

}
