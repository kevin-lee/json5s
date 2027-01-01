package json5s.internal

import json5s.{DecodeError, JsonPath, PathStep}

/** Finds the path, the line and the column of a failure. The readers know only the position, so a successful read does no
  * work for this.
  *
  * It reads the document again from the start. Everything before the position of a [[ReadFailure]] is valid, but these
  * methods accept any input and any position, and they always return. They use no recursion, and the time grows linearly
  * with the input. They also return when another thread changes the array. The result can be wrong then.
  *
  * The path names the value at the position. Between two values, it changes at the comma: before the comma it names the
  * value that just ended, and after it the next element, or the object until its next key is complete.
  *
  * Line feed, carriage return and both together end a line. U+2028 and U+2029 do not, because most editors show no new
  * line there. The column counts UTF-16 units, and each malformed byte is one.
  */
private[json5s] object Locate {

  /** The error for a failure of a reader that got the bytes of `source` from `from` until `until`.
    *
    * The position in the result counts from the start of `source`. The line and the column count from `from`. A position
    * outside the part moves to its nearest end.
    */
  def inBytes(source: Array[Byte], from: Int, until: Int, failure: ReadFailure): DecodeError =
    error(new Bytes(source, from, until), failure.position, failure.getMessage)

  /** The same for a string. The position of the failure counts UTF-16 units. */
  def inString(text: String, failure: ReadFailure): DecodeError =
    error(new Characters(text), failure.position, failure.getMessage)

  /** The path of the value at the end of an unfinished text. A writer has such a text when it cannot write a value. */
  def pathInBytes(source: Array[Byte], until: Int): JsonPath = JsonPath(stepsTo(new Bytes(source, 0, until), until))

  /** The same as [[pathInBytes]] for a string. */
  def pathInString(text: String): JsonPath = JsonPath(stepsTo(new Characters(text), text.length))

  /** Turns a position in the UTF-8 form of a string into a position in the string. A position inside a character gives the
    * start of the character. Half of a surrogate pair counts as 3 bytes.
    */
  def positionInString(text: String, bytePosition: Int): Int = {
    val input = new Characters(text)
    var p     = 0
    var bytes = 0
    while (p < input.until) {
      val character = input.characterAt(p)
      bytes += (if (character < 0x80) 1 else if (character < 0x800) 2 else if (character < 0x10000) 3 else 4)
      if (bytes > bytePosition) return p
      p += input.sizeOf(character)
    }
    p
  }

  /** The longest text on each side of the error. A line of `render` then fits into 80 columns. */
  final val ExcerptLength = 36

  /** A malformed byte. */
  final private val Malformed = -1

  /** The unit is a byte or a UTF-16 unit. */
  sealed abstract private class Input(val from: Int, val until: Int) {

    /** The byte or the UTF-16 unit at `p`, never negative. */
    def unitAt(p: Int): Int

    /** The code point that starts at `p`, or [[Malformed]]. */
    def characterAt(p: Int): Int

    /** The number of units of a character from [[characterAt]]. */
    def sizeOf(character: Int): Int
  }

  final private class Characters(text: String) extends Input(0, text.length) {

    override def unitAt(p: Int): Int = text.charAt(p).toInt

    /** Half of a surrogate pair stays as it is. */
    override def characterAt(p: Int): Int = {
      val first = text.charAt(p)
      if (Character.isHighSurrogate(first) && p + 1 < until && Character.isLowSurrogate(text.charAt(p + 1)))
        Character.toCodePoint(first, text.charAt(p + 1))
      else first.toInt
    }

    override def sizeOf(character: Int): Int = utf16Size(character)
  }

  final private class Bytes(source: Array[Byte], from: Int, until: Int) extends Input(from, until) {

    override def unitAt(p: Int): Int = source(p) & 0xff

    override def characterAt(p: Int): Int = {
      val first = unitAt(p)
      if (first < 0x80) first
      else {
        val size = if (first < 0xc2 || first > 0xf4) 0 else if (first < 0xe0) 2 else if (first < 0xf0) 3 else 4
        if (size == 0 || size > until - p) Malformed
        else {
          var code = first & (0x7f >> size)
          var i    = 1
          while (i < size && (unitAt(p + i) & 0xc0) == 0x80) {
            code = code << 6 | unitAt(p + i) & 0x3f
            i += 1
          }
          // a cut character, a form that is too long, half of a surrogate pair, or more than U+10FFFF
          if (i < size || sizeOf(code) != size || (code & 0xfffff800) == 0xd800 || code > 0x10ffff) Malformed else code
        }
      }
    }

    override def sizeOf(character: Int): Int =
      if (character < 0x80) 1 else if (character < 0x800) 2 else if (character < 0x10000) 3 else 4
  }

  private def utf16Size(character: Int): Int = if (character < 0x10000) 1 else 2

  private def error(input: Input, failedAt: Int, message: String): DecodeError = {
    val position  = Math.max(input.from, Math.min(input.until, failedAt))
    var line      = 1
    var lineStart = input.from
    var column    = 1
    // the start of the character at the position
    var p         = input.from
    var isBefore  = p < position
    while (isBefore) {
      val character = input.characterAt(p)
      val next      = p + input.sizeOf(character)
      if (next > position) isBefore = false
      else {
        p = next
        // a line feed after the carriage return ends the line
        if (character == '\n' || (character == '\r' && !(p < input.until && input.unitAt(p) == '\n'))) {
          line += 1
          lineStart = p
          column = 1
        } else column += utf16Size(character)
        isBefore = p < position
      }
    }
    DecodeError(
      message,
      JsonPath(stepsTo(input, position)),
      line,
      column,
      position,
      DecodeError.Excerpt(textBefore(input, lineStart, p, column - 1), textAfter(input, p)),
    )
  }

  // The excerpt

  /** @param length the number of UTF-16 units from `lineStart` to `end` */
  private def textBefore(input: Input, lineStart: Int, end: Int, length: Int): String = {
    var start = lineStart
    var rest  = length
    // another thread can change the array, and then the line has another length now
    while (rest > ExcerptLength && start < end) {
      val character = input.characterAt(start)
      start += input.sizeOf(character)
      rest -= utf16Size(character)
    }
    val text  = new java.lang.StringBuilder
    while (start < end) {
      val character = input.characterAt(start)
      append(text, character)
      start += input.sizeOf(character)
    }
    text.toString
  }

  private def textAfter(input: Input, start: Int): String = {
    val text   = new java.lang.StringBuilder
    var p      = start
    var isLine = true
    while (isLine && p < input.until) {
      val character = input.characterAt(p)
      isLine = character != '\n' && character != '\r' && text.length + utf16Size(character) <= ExcerptLength
      if (isLine) {
        append(text, character)
        p += input.sizeOf(character)
      }
    }
    text.toString
  }

  private def append(text: java.lang.StringBuilder, character: Int): Unit = {
    val _ = if (character == Malformed) text.append('\ufffd') else text.appendCodePoint(character)
  }

  // The path

  /** An open object or array. It keeps only the place of its last key, so that a long key is decoded at most once. */
  final private class Open(val isObject: Boolean) {
    var keyFrom  = NoKey
    var keyUntil = NoKey
    var index    = 0
  }

  final private val NoKey = -1

  private def stepsTo(input: Input, position: Int): List[PathStep] = {
    // the innermost one is the first
    var opened = List.empty[Open]
    var p      = input.from
    while (p < position) {
      val unit      = input.unitAt(p)
      val needsKey  = opened.nonEmpty && opened.head.isObject && opened.head.keyFrom == NoKey
      val nameUntil = if (needsKey) endOfName(input, p, position) else p
      if (unit == '"' || unit == '\'') {
        val end = endOfQuotes(input, p + 1, position, unit)
        // without the closing quote, the position is inside the key
        if (needsKey && end < position) {
          opened.head.keyFrom = p + 1
          opened.head.keyUntil = end
        }
        p = end + 1
      } else if (nameUntil > p) {
        if (isCompleteName(input, p, nameUntil, position)) {
          opened.head.keyFrom = p
          opened.head.keyUntil = nameUntil
        }
        p = nameUntil
      } else if (unit == '/') p = endOfComment(input, p, position)
      else {
        if (unit == '{') opened = new Open(true) :: opened
        else if (unit == '[') opened = new Open(false) :: opened
        else if (opened.nonEmpty) {
          if (unit == '}' || unit == ']') opened = opened.tail
          else if (unit == ',') {
            opened.head.keyFrom = NoKey
            opened.head.index += 1
          }
        }
        p += 1
      }
    }
    var steps  = List.empty[PathStep]
    while (opened.nonEmpty) {
      val open = opened.head
      if (!open.isObject) steps = PathStep.index(open.index) :: steps
      else if (open.keyFrom != NoKey) steps = PathStep.field(nameOf(input, open.keyFrom, open.keyUntil)) :: steps
      opened = opened.tail
    }
    steps
  }

  /** The place of the closing quote, or `position` when it is not before the position. */
  private def endOfQuotes(input: Input, from: Int, position: Int, quote: Int): Int = {
    var p = from
    while (p < position && input.unitAt(p) != quote) p += (if (input.unitAt(p) == '\\') 2 else 1)
    Math.min(p, position)
  }

  /** The place after a comment. A slash alone is not a comment. */
  private def endOfComment(input: Input, from: Int, position: Int): Int = {
    val second = if (from + 1 < position) input.unitAt(from + 1) else 0
    var p      = from + 2
    if (second == '/') {
      while (p < position && !endsLineComment(input, p)) p += 1
      p
    } else if (second == '*') {
      while (p < position && !(input.unitAt(p) == '*' && p + 1 < position && input.unitAt(p + 1) == '/')) p += 1
      p + 2
    } else from + 1
  }

  private def endsLineComment(input: Input, p: Int): Boolean = {
    val unit = input.unitAt(p)
    unit == '\n' || unit == '\r' || (unit >= 0x80 && {
      val character = input.characterAt(p)
      character == 0x2028 || character == 0x2029
    })
  }

  /** The place after a key without quotes, or `from` when none starts there. */
  private def endOfName(input: Input, from: Int, position: Int): Int = {
    var p = from
    while (p < position && isInName(input.characterAt(p))) p += input.sizeOf(input.characterAt(p))
    p
  }

  /** The digits of an escape are characters of a name too. So only its backslash needs a test. */
  private def isInName(character: Int): Boolean =
    character == '\\' || (character >= 0 && character < 0x10000 && NameCharacters.isPart(character.toChar))

  /** The name is not complete when the position is inside it. The readers report a broken escape at its backslash or at
    * the wrong digit, and a malformed character at its first byte.
    */
  private def isCompleteName(input: Input, from: Int, end: Int, position: Int): Boolean =
    end < position || (end == position && !endsInEscape(input, from, end) && (end == input.until || {
      val next = input.characterAt(end)
      next != Malformed && !isInName(next)
    }))

  /** Tells if one of the last 5 units is a backslash. An escape in a name has 6 units. */
  private def endsInEscape(input: Input, from: Int, end: Int): Boolean = {
    var p = end - 1
    while (p >= from && p > end - 6 && input.unitAt(p) != '\\') p -= 1
    p >= from && p > end - 6
  }

  /** Decodes a key. A broken escape gives its characters, because a key before the position of a failure has none. */
  private def nameOf(input: Input, from: Int, until: Int): String = {
    val name = new java.lang.StringBuilder
    var p    = from
    while (p < until) {
      val character = input.characterAt(p)
      p += input.sizeOf(character)
      if (character != '\\' || p >= until) append(name, character)
      else {
        val escaped = input.characterAt(p)
        p += input.sizeOf(escaped)
        val digits  = if (escaped == 'u') 4 else if (escaped == 'x') 2 else 0
        val value   = if (digits == 0) Malformed else hexadecimal(input, p, until, digits)
        if (value >= 0) {
          val _ = name.append(value.toChar)
          p += digits
        } else if (escaped == '\r') { if (p < until && input.unitAt(p) == '\n') p += 1 }
        else if (escaped != '\n' && escaped != 0x2028 && escaped != 0x2029) append(name, unescaped(escaped))
      }
    }
    name.toString
  }

  private def unescaped(character: Int): Int =
    character match {
      case 'b' => '\b'.toInt
      case 'f' => '\f'.toInt
      case 'n' => '\n'.toInt
      case 'r' => '\r'.toInt
      case 't' => '\t'.toInt
      case 'v' => 0x0b
      case '0' => 0
      case _ => character
    }

  /** The value of the digits, or a negative number when one of them is missing. */
  private def hexadecimal(input: Input, from: Int, until: Int, count: Int): Int = {
    var value = if (count > until - from) Malformed else 0
    var i     = 0
    while (i < count && value >= 0) {
      val unit  = input.unitAt(from + i)
      val digit = if (unit < 0x80) Character.digit(unit.toChar, 16) else Malformed
      value = if (digit < 0) Malformed else value << 4 | digit
      i += 1
    }
    value
  }

}
