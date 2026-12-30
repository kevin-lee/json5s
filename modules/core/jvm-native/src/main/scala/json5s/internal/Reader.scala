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
      if (digit < 0) fail(p, if (p >= input.end) NoEnd else NoHexadecimalDigit)
      value = value << 4 | digit
      p += 1
    }
    place = p
    value
  }

  // Numbers

  /** Reads a number without a point and without an exponent. Its first byte must be the next byte. */
  def readInt(): Int = readInteger(Int.MinValue.toLong, Int.MaxValue.toLong).toInt

  /** The same as [[readInt]] for a `Long`. */
  def readLong(): Long = readInteger(Long.MinValue, Long.MaxValue)

  /** It takes 1 or 2 digits one by one, and it takes more digits in words. On the JVM, a number of 1 or 2 digits then
    * needs 1 ns and not 4 ns, and longer numbers need up to 0.3 ns more. A loop over all digits is 2 times as slow as
    * words for 10 digits.
    */
  private def readInteger(lowest: Long, highest: Long): Long = {
    val b        = bytes
    val from     = place
    val negative = b(from) == '-'
    val start    = if (negative) from + 1 else from
    val first    = b(start) - '0'
    if (first <= 0 || first > 9) return readIntegerInWords(start, negative, lowest, highest)
    val second   = b(start + 1) - '0'
    var value    = first.toLong
    var p        = start + 1
    var next     = second
    if (second >= 0 && second <= 9) {
      value = first * 10L + second
      p += 1
      next = b(p) - '0'
      if (next >= 0 && next <= 9) return readIntegerInWords(start, negative, lowest, highest)
    }
    // a point, `e` or `E`
    if (next == -2 || (next | 0x20) == 0x35) return readIntegerSlowly(lowest, highest)
    place = p
    if (negative) -value else value
  }

  /** Up to 19 digits, 8 per step. */
  private def readIntegerInWords(start: Int, negative: Boolean, lowest: Long, highest: Long): Long = {
    val b      = bytes
    val values = DecimalDigits.values(Mem.getLong(b, start))
    var count  = WordTest.firstMarked(DecimalDigits.notDigits(values))
    // without a digit this value is wrong, but then the slower method reads the number
    var value  = DecimalDigits.join(values << (64 - (count << 3)))
    if (count == 8) {
      val more = DecimalDigits.values(Mem.getLong(b, start + 8))
      val rest = WordTest.firstMarked(DecimalDigits.notDigits(more))
      if (rest > 0) {
        value = value * DecimalDigits.powers(rest) + DecimalDigits.join(more << (64 - (rest << 3)))
        count += rest
      }
      if (rest == 8) {
        var digit = b(start + count) - '0'
        while (digit >= 0 && digit <= 9 && count < MostDigits) {
          value = value * 10 + digit
          count += 1
          digit = b(start + count) - '0'
        }
      }
    }
    val next   = b(start + count)
    // 19 digits can be more than a `Long` holds, and then the value is negative here
    if (
      count == 0 || (count > 1 && b(start) == '0') || value < 0L || value > highest ||
      next == '.' || (next | 0x20) == 'e' || (next | 0x20) == 'x' || (next >= '0' && next <= '9')
    ) readIntegerSlowly(lowest, highest)
    else {
      place = start + count
      if (negative) -value else value
    }
  }

  /** The forms of JSON5, more than 19 digits, `Long.MinValue`, and all errors. */
  private def readIntegerSlowly(lowest: Long, highest: Long): Long = {
    val b          = bytes
    val from       = place
    val negative   = b(from) == '-'
    val start      = afterSign(from)
    val first      = b(start)
    if (json5 && (first == '.' || first == 'I' || first == 'N')) fail(start, NotAnInteger)
    val isHex      = isHexadecimal(start)
    if (!isHex) checkFirstDigits(from, start)
    val base       = if (isHex) 16 else 10
    // the number is negative here, because `Long.MinValue` has no positive form
    val limit      = Long.MinValue / base
    var value      = 0L
    var isTooLarge = false
    var p          = if (isHex) start + 2 else start
    var digit      = digitAt(p, base)
    while (digit >= 0) {
      isTooLarge ||= value < limit || value * base < Long.MinValue + digit
      value = value * base - digit
      p += 1
      digit = digitAt(p, base)
    }
    if (!isHex && (b(p) == '.' || (b(p) | 0x20) == 'e')) fail(p, NotAnInteger)
    if (isTooLarge || (if (negative) value < lowest else value < -highest))
      fail(from, s"expected an integer from ${lowest.toString} to ${highest.toString}")
    place = p
    if (negative) value else -value
  }

  /** Reads a number. Its first byte must be the next byte.
    *
    * The result is the nearest double, and an infinity when the number is too large.
    */
  def readDouble(): Double = {
    val b        = bytes
    val from     = place
    val negative = b(from) == '-'
    val start    = if (negative) from + 1 else from
    var p        = start
    var digits   = 0L
    var digit    = b(p) - '0'
    while (digit >= 0 && digit <= 9 && p - start < 18) {
      digits = digits * 10 + digit
      p += 1
      digit = b(p) - '0'
    }
    var count    = p - start
    if (count == 0 || (digit >= 0 && digit <= 9) || (count > 1 && b(start) == '0')) return readDoubleSlowly()
    var power    = 0
    if (b(p) == '.') {
      // the 0 of 0.5 is not one of the 19 digits that fit
      if (digits == 0L) count = 0
      p += 1
      val point  = p
      var values = DecimalDigits.values(Mem.getLong(b, p))
      var others = DecimalDigits.notDigits(values)
      while (others == 0L && count <= MostDigits - 8) {
        digits = digits * 100000000L + DecimalDigits.join(values)
        count += 8
        p += 8
        values = DecimalDigits.values(Mem.getLong(b, p))
        others = DecimalDigits.notDigits(values)
      }
      val more   = WordTest.firstMarked(others)
      if (count + more > MostDigits) return readDoubleSlowly()
      if (more > 0) {
        digits = digits * DecimalDigits.powers(more) + DecimalDigits.join(values << (64 - (more << 3)))
        p += more
      }
      if (p == point) return readDoubleSlowly()
      power = point - p
    }
    val next     = b(p) | 0x20
    if (next == 'x') return readDoubleSlowly()
    val value    =
      if (next == 'e') Doubles.fromDecimal(digits, nearPower(power + readExponent(p + 1)))
      else {
        place = p
        Doubles.fromDecimal(digits, power)
      }
    if (negative) -value else value
  }

  /** More than 19 digits, the forms of JSON5, and all errors. */
  private def readDoubleSlowly(): Double = {
    val from  = place
    val start = afterSign(from)
    val first = bytes(start)
    val value =
      if (json5 && first == 'I') readName("Infinity", start, Double.PositiveInfinity)
      else if (json5 && first == 'N') readName("NaN", start, Double.NaN)
      else if (isHexadecimal(start)) readHexadecimalDouble(start + 2)
      else {
        if (!(json5 && first == '.')) checkFirstDigits(from, start)
        readDecimalDouble(start)
      }
    if (bytes(from) == '-') -value else value
  }

  private def readName(name: String, start: Int, value: Double): Double = {
    var i = 0
    while (i < name.length) {
      if (bytes(start + i) != name.charAt(i)) fail(start + i, s"expected $name")
      i += 1
    }
    place = start + i
    value
  }

  /** `start` is the place of the first digit, or of the point in JSON5. */
  private def readDecimalDouble(start: Int): Double = {
    val b         = bytes
    // the first 19 digits without the zeros at the start. The number is about digits * 10^power.
    var digits    = 0L
    var count     = 0
    var power     = 0L
    var isCut     = false
    var p         = start
    var digit     = decimalDigit(b(p))
    while (digit >= 0) {
      if (count < MostDigits) {
        digits = digits * 10 + digit
        if (digits != 0L) count += 1
      } else {
        power += 1
        isCut ||= digit != 0
      }
      p += 1
      digit = decimalDigit(b(p))
    }
    if (b(p) == '.') {
      val point = p
      p += 1
      digit = decimalDigit(b(p))
      if (digit < 0 && (!json5 || point == start)) fail(p, NoDigit)
      while (digit >= 0) {
        if (count < MostDigits) {
          digits = digits * 10 + digit
          power -= 1
          if (digits != 0L) count += 1
        } else isCut ||= digit != 0
        p += 1
        digit = decimalDigit(b(p))
      }
    }
    val digitsEnd = p
    if ((b(p) | 0x20) == 'e') power += readExponent(p + 1) else place = p
    if (!isCut) Doubles.fromDecimal(digits, nearPower(power))
    else {
      val value = Doubles.fromFirstDigits(digits, nearPower(power))
      if (value.isNaN) fromAllDigits(digits, start, digitsEnd, nearPower(power)) else value
    }
  }

  /** Reads the exponent after an `e`, and sets [[place]] to the byte after it. */
  private def readExponent(from: Int): Long = {
    val b          = bytes
    val isNegative = b(from) == '-'
    var p          = if (isNegative || b(from) == '+') from + 1 else from
    var digit      = decimalDigit(b(p))
    var exponent   = 0L
    if (digit < 0) fail(p, NoDigit)
    while (digit >= 0) {
      // a text has less than 2^31 digits, so no text can undo an exponent of 10^17
      if (exponent < 100000000000000000L) exponent = exponent * 10 + digit
      p += 1
      digit = decimalDigit(b(p))
    }
    place = p
    if (isNegative) -exponent else exponent
  }

  /** Reads a number again that is very near to the middle between two doubles.
    *
    * The middle has at most 767 digits. So this takes at most 800 digits, and a 1 in place of all others when one of them
    * is not 0. This limits the time for a very long number.
    *
    * @param first the first 19 digits without the zeros at the start. The number is about first * 10^power.
    * @param start the place of the first digit
    * @param end the place after the last digit
    */
  private def fromAllDigits(first: Long, start: Int, end: Int, power: Int): Double = {
    val digits = new java.lang.StringBuilder
    var isCut  = false
    var p      = start
    while (p < end) {
      val byte = bytes(p)
      if (byte != '.' && (digits.length > 0 || byte != '0')) {
        if (digits.length < 800) { val _ = digits.append(byte.toChar) }
        else isCut ||= byte != '0'
      }
      p += 1
    }
    if (isCut) { val _ = digits.append('1') }
    Doubles.nearMiddle(Doubles.fromDecimal(first, power), digits.toString, power - (digits.length - MostDigits))
  }

  /** `start` is the place after `0x`, and a digit is there. */
  private def readHexadecimalDouble(start: Int): Double = {
    var p     = start
    var value = 0L
    var bits  = 0L
    var digit = hexadecimalDigit(bytes(p))
    while (digit >= 0) {
      // `value` keeps at least 57 bits, and a double has 53. The lowest bit tells if a digit after them is not 0.
      if (value < (1L << 59)) value = value << 4 | digit
      else {
        bits += 4
        if (digit != 0) value |= 1L
      }
      p += 1
      digit = hexadecimalDigit(bytes(p))
    }
    place = p
    Math.scalb(value.toDouble, Math.min(bits, 2000L).toInt)
  }

  /** The value of the digit at `p`, or -1. */
  @inline private def digitAt(p: Int, base: Int): Int =
    if (base == 16) hexadecimalDigit(bytes(p)) else decimalDigit(bytes(p))

  private def afterSign(from: Int): Int =
    if (bytes(from) == '-' || (json5 && bytes(from) == '+')) from + 1 else from

  private def isHexadecimal(start: Int): Boolean =
    if (bytes(start) != '0' || (bytes(start + 1) | 0x20) != 'x') false
    else if (!json5) fail(start + 1, "expected a decimal number")
    else if (hexadecimalDigit(bytes(start + 2)) < 0) fail(start + 2, NoHexadecimalDigit)
    else true

  /** A number starts with a digit after its sign, and no digit follows a 0 there. */
  private def checkFirstDigits(from: Int, start: Int): Unit =
    if (decimalDigit(bytes(start)) < 0) fail(start, if (start == from) "expected a number" else NoDigit)
    else if (bytes(start) == '0' && decimalDigit(bytes(start + 1)) >= 0)
      fail(start + 1, "expected no digit after a leading 0")
    else ()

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

  /** A number without a sign and with 19 digits always fits into the 64 bits of a `Long`. */
  final private val MostDigits = 19

  final private val NotUtf8            = "expected valid UTF-8"
  final private val NoEnd              = "expected the end of the string"
  final private val NotAnEscape        = "expected a valid escape"
  final private val NotAnInteger       = "expected an integer"
  final private val NoDigit            = "expected a digit"
  final private val NoHexadecimalDigit = "expected a hexadecimal digit"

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

  /** A double needs no power outside this range, because at most 19 digits stand before it. */
  private def nearPower(power: Long): Int = Math.max(-1000L, Math.min(1000L, power)).toInt

  @inline private def decimalDigit(byte: Byte): Int = {
    val digit = byte - '0'
    if (digit >= 0 && digit <= 9) digit else -1
  }

  private def hexadecimalDigit(byte: Byte): Int = {
    val lower = byte | 0x20
    if (byte >= '0' && byte <= '9') byte - '0'
    else if (lower >= 'a' && lower <= 'f') lower - 'a' + 10
    else -1
  }

}
