package json5s.internal

import json5s.{DuplicateKeys, MaxDepth, UnknownFields}

import java.util.Arrays
import scala.annotation.unused
import scala.scalajs.js

/** Reads values from the string of the JavaScript (JS) engine, with the rules of JSON or JSON5.
  *
  * '''Not stable.''' This class is public, because generated code calls it from the package of a user. Its methods can change in
  * every release. Change an existing codec with `emap` or `imap` if you can.
  *
  * It has the methods of the `Reader` for the JVM and Scala Native, and they leave the reader at the same places. That
  * class works on bytes, because 8 of them fit into a machine word. A JS engine keeps text in its own string type, and a
  * reader on bytes needs 2.5 to 3.3 times as long there.
  *
  * A fast method accepts only what most documents have. It leaves for a slower method at the first character that it does
  * not expect, and only the slower methods look at the rules. The fast methods are short, because the engine copies only a
  * limited amount of code into a caller.
  *
  * The methods for objects and arrays skip white space, and they leave the reader at the first character of the next key or
  * value. A method that reads a value skips no white space. This reads an array of integers:
  *
  * {{{
  * var hasNext = reader.openArray()
  * while (hasNext) {
  *   use(reader.readInt())
  *   hasNext = reader.nextElement()
  * }
  * }}}
  *
  * An object works in the same way, with [[openObject]], a key before each value, and [[nextField]].
  *
  * A method throws a `ReadFailure` at the first error. After that, only `load` makes the reader usable again.
  */
final class Reader private[json5s] () {
  import Reader.*

  /** The whole input. */
  private var text = ""

  /** The place of the next character in [[text]]. */
  private var place = 0

  /** Where the input starts in the array of the caller, or -1 when the input is a string. */
  private var firstByte = NoBytes

  /** True when [[text]] has a mark of `Utf8` for each malformed byte. */
  private var isMalformed = false

  private var json5 = false

  /** The number of open objects and arrays, and the highest number that is possible. */
  private var depth    = 0
  private var maxDepth = 1

  /** What the options say about unknown fields and duplicate keys. */
  private var skipsUnknownFields   = true
  private var allowsRepeatedFields = false

  /** One bit for each open object or array inside a skipped value, at the number that [[depth]] had. 1 is an object. */
  private var kinds = new Array[Int](4)

  /** Starts to read the bytes of `source` from `from` until `until`. They become a string first. */
  private[json5s] def load(source: Array[Byte], from: Int, until: Int, rules: Rules, limit: MaxDepth): Unit = {
    val decoded = Utf8.decode(source, from, until)
    start(if (decoded eq null) Utf8.decodeMalformed(source, from, until) else decoded, rules, limit)
    firstByte = from
    isMalformed = decoded eq null
  }

  /** Starts to read a string. Half of a surrogate pair in a text stays as it is. */
  private[json5s] def load(source: String, rules: Rules, limit: MaxDepth): Unit = {
    start(source, rules, limit)
    firstByte = NoBytes
    isMalformed = false
  }

  private def start(source: String, rules: Rules, limit: MaxDepth): Unit = {
    text = source
    place = 0
    json5 = rules eq Rules.Json5
    depth = 0
    maxDepth = limit.value
  }

  /** Ends the use of the reader. It forgets the input, so that the pool does not keep it in memory.
    *
    * @return true when it can wait in the pool for the next call. After a very deep document it cannot.
    */
  private[json5s] def endUse(): Boolean = {
    text = ""
    kinds.length <= Reader.MostKinds
  }

  /** The place of the next character in the input. It counts bytes when the input is an array, and characters when it is a
    * string. Counting bytes looks at all characters before the place.
    */
  def position: Int = positionOf(place)

  private def positionOf(at: Int): Int = if (firstByte == NoBytes) at else firstByte + Utf8.length(text, at)

  private def fail(at: Int, message: String): Nothing = throw new ReadFailure(positionOf(at), message)

  /** The character at a place, or 0 after the end.
    *
    * The engine would give `NaN` after the end. But one broken document would then make the reader 2 times as slow for all
    * later documents. The length of the string is a faster limit than a field of the reader.
    */
  @inline private def at(p: Int): Int = if (p < text.length) text.charAt(p).toInt else 0

  /** The first byte of the next key or value. It is 0 at the end of the input. */
  def nextByte: Byte = Utf8.firstByte(at(place))

  // For codecs that compare the characters of a key themselves

  /** The whole input. The next character is at [[nextPlace]]. */
  def source: String = text

  /** The place of the next character in [[source]], also for [[failAt]]. Unlike [[position]], it needs no time. */
  def nextPlace: Int = place

  /** Takes `count` characters that the codec has compared. It always returns true. */
  @inline def advance(count: Int): Boolean = {
    place += count
    true
  }

  /** Sets what [[skipUnknownField]] and [[repeatedField]] do. Call it after each `load`. */
  private[json5s] def setFieldRules(unknownFields: UnknownFields, duplicateKeys: DuplicateKeys): Unit = {
    skipsUnknownFields = unknownFields == UnknownFields.Skip
    allowsRepeatedFields = duplicateKeys == DuplicateKeys.KeepLast
  }

  // For decoders of objects

  /** Skips the value of a field that the type does not have, or fails when the options reject such fields.
    *
    * Call it directly after `readKey`, so that the path of the error names the field.
    */
  def skipUnknownField(): Unit = if (skipsUnknownFields) skipValue() else fail(place, "expected a known field")

  /** Call this directly after `readKey` when the object already had the key. It returns when the options keep the last
    * value, and it fails when they reject duplicate keys.
    */
  def repeatedField(): Unit = if (!allowsRepeatedFields) fail(place, "expected each field only once")

  /** Stops the decoder with an error.
    *
    * @param place a result of [[nextPlace]]. It decides the path: the start of a value gives the path of the value.
    * @param message what the decoder expected, for example `expected an email address`
    */
  def failAt(place: Int, message: String): Nothing = fail(place, message)

  // White space

  /** Skips the white space before the first value. The other methods skip all other white space. */
  private[json5s] def skipSpace(): Unit = { val _ = nextToken() }

  /** Checks that nothing follows the value, except white space. */
  private[json5s] def readEnd(): Unit = {
    val _ = nextToken()
    if (place < text.length) fail(place, "expected the end of the input")
  }

  /** Skips white space and returns the first character after it, without taking it. It is 0 at the end. */
  @inline private def nextToken(): Int = {
    val c = at(place)
    if (c > ' ' && c < 0x80 && c != '/') c else tokenAfterSpace()
  }

  private def tokenAfterSpace(): Int = {
    place = endOfJsonSpace(place)
    val c = at(place)
    if (c > ' ' && c < 0x80 && c != '/') c else tokenAfterJson5Space()
  }

  /** Comments, more white space, and all characters that cannot start a token. */
  private def tokenAfterJson5Space(): Int = {
    var isSpace = json5
    while (isSpace) {
      val after = endOfJson5Space(place)
      isSpace = after > place
      if (isSpace) place = endOfJsonSpace(after)
    }
    at(place)
  }

  private def endOfJsonSpace(from: Int): Int = {
    val t = text
    val n = t.length
    var p = from
    while (p < n && isJsonSpace(t.charAt(p).toInt)) p += 1
    p
  }

  /** The place after one comment or one white space character that only JSON5 has, or `p` when there is none. */
  private def endOfJson5Space(p: Int): Int = {
    val c = at(p)
    if (c != '/') if (isJson5Space(c)) p + 1 else p
    else if (at(p + 1) == '/') endOfLineComment(p + 2)
    else if (at(p + 1) == '*') {
      val close = text.indexOf("*/", p + 2)
      if (close < 0) fail(text.length, "expected the end of the comment") else close + 2
    } else fail(p, "expected a comment")
  }

  /** The line end after a line comment, or the end of the input. */
  private def endOfLineComment(from: Int): Int = {
    val t = text
    val n = t.length
    var p = from
    while (p < n && !isLineEnd(t.charAt(p).toInt)) p += 1
    p
  }

  // Objects and arrays

  /** Opens an object. Its `{` must be the next character.
    *
    * @return true when a key follows, and false when the object is empty. Then it is closed again.
    */
  def openObject(): Boolean = {
    open('{', "expected an object")
    nextToken() != '}' || close()
  }

  /** Goes on after the value of a field.
    *
    * @return true when a key follows, and false when the object is closed
    */
  def nextField(): Boolean = {
    val c = nextToken()
    if (c == ',') isAfterComma('}', NoKey)
    else if (c == '}') close()
    else fail(place, "expected , or }")
  }

  /** The same as [[openObject]] for an array. Its `[` must be the next character. */
  def openArray(): Boolean = {
    open('[', "expected an array")
    nextToken() != ']' || close()
  }

  /** The same as [[nextField]] for an array. */
  def nextElement(): Boolean = {
    val c = nextToken()
    if (c == ',') isAfterComma(']', NoValue)
    else if (c == ']') close()
    else fail(place, "expected , or ]")
  }

  /** Takes an opening bracket.
    *
    * @param expected the message when another character is there
    */
  private def open(bracket: Int, expected: String): Unit = {
    if (at(place) != bracket) fail(place, expected)
    if (depth >= maxDepth) failTooDeep()
    depth += 1
    place += 1
  }

  private def failTooDeep(): Nothing =
    fail(place, s"expected at most ${maxDepth.toString} open objects and arrays")

  /** Takes the closing bracket. The result is always false: no key and no element follows. */
  private def close(): Boolean = {
    depth -= 1
    place += 1
    false
  }

  /** Takes a comma and looks for the next item. Only JSON5 allows a comma after the last one.
    *
    * @param expected the message when the closing bracket follows in JSON
    */
  private def isAfterComma(bracket: Int, expected: String): Boolean = {
    place += 1
    nextToken() != bracket || (if (json5) close() else fail(place, expected))
  }

  // Keys

  /** Reads a key and its colon. In JSON5, a key can have single quotes or no quotes.
    *
    * A key without quotes is an `IdentifierName` of ECMAScript 5.1, with the letters of `NameCharacters`.
    */
  def readKey(): String = {
    val key = if (at(place) == '"') readString() else otherKey()
    readColon()
    key
  }

  /** Reads a key and its colon, and looks for the full key in `keys`.
    *
    * @return the number of the field, or -1 when no field has this name
    */
  def readKey(keys: Keys): Int = {
    val number = keys.find(if (at(place) == '"') readString() else otherKey())
    readColon()
    number
  }

  private def readColon(): Unit = {
    if (nextToken() != ':') fail(place, "expected :")
    place += 1
    val _ = nextToken()
  }

  /** A key without double quotes. */
  private def otherKey(): String =
    if (!json5) fail(place, NoKey)
    else if (at(place) == '\'') textInSingleQuotes()
    else {
      val from = place
      skipAsciiName()
      if (place > from) text.substring(from, place) else decodeName()
    }

  /** Skips a name without quotes that has only ASCII characters. It skips nothing when the name has another character. */
  private def skipAsciiName(): Unit = {
    val from = place
    var p    = from
    while (isAsciiNameCharacter(at(p))) p += 1
    val c    = at(p)
    if (p > from && (at(from) > '9' || at(from) == '$') && c < 0x80 && c != '\\') place = p
  }

  /** Decodes any name without quotes, one character after the other. */
  private def decodeName(): String = {
    val from   = place
    var name   = ""
    var isName = true
    while (isName) {
      val p = place
      val c = at(p)
      if (c == '\\') {
        if (at(p + 1) != 'u') fail(p + 1, "expected u after \\")
        val escaped = hexadecimal(p + 2, 4, NoHexadecimalDigit)
        if (!isNameCharacter(escaped, name)) fail(p, "expected an escape for a character of a name")
        name += escaped.toChar.toString
      } else {
        if (isMalformed && Utf8.isMark(text, p)) fail(p, NotUtf8)
        isName = isNameCharacter(c, name)
        if (isName) {
          name += c.toChar.toString
          place = p + 1
        }
      }
    }
    if (name.isEmpty) fail(from, NoKey)
    name
  }

  // true, false and null

  /** Reads `true` or `false`. Its first character must be the next one. */
  def readBoolean(): Boolean = {
    val c = at(place)
    if (c == 't') {
      checkWord("true", place)
      true
    } else if (c == 'f') {
      checkWord("false", place)
      false
    } else fail(place, "expected true or false")
  }

  /** Reads `null` when its first character is the next one. Else it does nothing and returns false. */
  def readNull(): Boolean = at(place) == 'n' && {
    checkWord("null", place)
    true
  }

  /** Checks that `word` is at `start`, and sets [[place]] to the character after it. */
  private def checkWord(word: String, start: Int): Unit = {
    var i = 0
    while (i < word.length) {
      if (at(start + i) != word.charAt(i)) fail(start + i, s"expected $word")
      i += 1
    }
    place = start + i
  }

  // Skipping

  /** Skips a value of any shape. Its first character must be the next one.
    *
    * It accepts the same text as the methods that read a value, with one exception: it does not check that a string or a
    * key in quotes is valid UTF-8. It checks the structure, the numbers, the escapes and the control characters, and it
    * counts the open objects and arrays. It does not look for duplicate keys.
    *
    * It uses no recursion, so a high [[json5s.MaxDepth]] cannot overflow the stack here.
    */
  def skipValue(): Unit = {
    val outside   = depth
    var isAtValue = true
    while (isAtValue) {
      isAtValue = skipStart()
      while (!isAtValue && depth > outside) isAtValue = if (isInObject) nextField() && skipKey() else nextElement()
    }
  }

  /** Skips a value, or only the start of an object or array.
    *
    * @return true when the reader is at the first value inside the object or array
    */
  private def skipStart(): Boolean = {
    val c = at(place)
    if (c == '{') openObject() && {
      setKind(true)
      skipKey()
    }
    else if (c == '[') openArray() && {
      setKind(false)
      true
    }
    else {
      if (c == '"') skipQuotes('"')
      else if (c == '-' || (c >= '0' && c <= '9')) skipNumber()
      else if (c == 't') checkWord("true", place)
      else if (c == 'f') checkWord("false", place)
      else if (c == 'n') checkWord("null", place)
      else if (json5 && c == '\'') skipQuotes('\'')
      else if (json5 && (c == '+' || c == '.' || c == 'I' || c == 'N')) skipNumber()
      else fail(place, NoValue)
      false
    }
  }

  @inline private def isInObject: Boolean = (kinds(depth >> 5) >>> (depth & 31) & 1) != 0

  private def setKind(isObject: Boolean): Unit = {
    val i   = depth >> 5
    if (i >= kinds.length) kinds = Arrays.copyOf(kinds, i * 2)
    val bit = 1 << (depth & 31)
    kinds(i) = if (isObject) kinds(i) | bit else kinds(i) & ~bit
  }

  /** Skips a key and its colon. It always returns true: a value follows. */
  private def skipKey(): Boolean = {
    val c = at(place)
    if (c == '"') skipQuotes('"')
    else if (json5 && c == '\'') skipQuotes('\'')
    else { val _ = otherKey() }
    readColon()
    true
  }

  private def skipQuotes(quote: Int): Unit = {
    var p = endOfPlain(place + 1, quote)
    while (at(p) != quote) {
      if (at(p) == '\\') { val _ = escape(p + 1) }
      else {
        checkControlCharacter(p)
        place = p + 1
      }
      p = endOfPlain(place, quote)
    }
    place = p + 1
  }

  /** Checks a number of any length, and does not compute its value. */
  private def skipNumber(): Unit = {
    val from  = place
    val start = afterSign(from)
    val first = at(start)
    if (json5 && first == 'I') checkWord("Infinity", start)
    else if (json5 && first == 'N') checkWord("NaN", start)
    else if (isHexadecimal(start)) {
      var p = start + 2
      while (hexadecimalDigit(at(p)) >= 0) p += 1
      place = p
    } else skipDecimal(from, start)
  }

  /** `start` is the place after the sign. */
  private def skipDecimal(from: Int, start: Int): Unit = {
    if (!(json5 && at(start) == '.')) checkFirstDigits(from, start)
    val point = endOfDigits(start)
    val after = if (at(point) == '.') endOfDigits(point + 1) else point
    if (after == point + 1 && (!json5 || point == start)) fail(after, NoDigit)
    place = if ((at(after) | 0x20) == 'e') endOfExponent(after + 1) else after
  }

  private def endOfDigits(from: Int): Int = {
    var p = from
    while (isDigit(at(p))) p += 1
    p
  }

  /** `from` is the place after the `e`. */
  private def endOfExponent(from: Int): Int = {
    val start = if (at(from) == '-' || at(from) == '+') from + 1 else from
    val after = endOfDigits(start)
    if (after == start) fail(start, NoDigit)
    after
  }

  // Strings

  /** Reads a string. Its first quote must be the next character.
    *
    * An escape can stand for half of a surrogate pair. The result keeps it, as JS does.
    */
  def readString(): String = {
    val t    = text
    val from = place + 1
    var p    = from
    if (at(place) != '"') return otherString()
    val last = if (isMalformed) from else Math.min(from + LongText, t.length - 1)
    var c    = at(p)
    while (c != '"') {
      if (c == '\\' || c < ' ' || p >= last) return decodeText(from, p, '"')
      p += 1
      c = t.charAt(p).toInt
    }
    place = p + 1
    t.substring(from, p)
  }

  private def otherString(): String =
    if (json5 && at(place) == '\'') textInSingleQuotes() else fail(place, "expected a string")

  /** Only JSON5 has single quotes. The first one is at [[place]]. */
  private def textInSingleQuotes(): String = decodeText(place + 1, place + 1, '\'')

  /** The place of the first character from `from` that ends or interrupts a text, or the end of the input.
    *
    * For a long text, the engine searches with a regular expression.
    */
  private def endOfPlain(from: Int, quote: Int): Int = {
    val t    = text
    val last = Math.min(from + LongText, t.length)
    var p    = from
    while (p < last && { val c = t.charAt(p).toInt; c != quote && c != '\\' && c >= ' ' }) p += 1
    if (p < from + LongText) p
    else {
      val special = if (quote == '"') inDoubleQuotes else inSingleQuotes
      special.lastIndex = p
      if (special.test(t)) special.lastIndex - 1 else t.length
    }
  }

  /** Joins the pieces between the escapes.
    *
    * @param from the place after the first quote
    * @param special the first character that the caller did not accept
    */
  private def decodeText(from: Int, special: Int, quote: Int): String = {
    var done  = ""
    var start = from
    var p     = special
    while (at(p) != quote) {
      val c = at(p)
      if (c == '\\') {
        done += text.substring(start, p)
        val escaped = escape(p + 1)
        if (escaped != NoCharacter) done += escaped.toChar.toString
        start = place
        p = start
      } else if (c < ' ') {
        checkControlCharacter(p)
        p += 1
      } else if (isMalformed && Utf8.isMark(text, p)) fail(p, NotUtf8)
      else p += 1
      if (!isMalformed) p = endOfPlain(p, quote)
    }
    place = p + 1
    if (start == from) text.substring(from, p) else done + text.substring(start, p)
  }

  /** `p` is the place of a raw control character, or the end of the input. */
  private def checkControlCharacter(p: Int): Unit =
    if (p >= text.length) fail(p, NoEnd)
    else if (!json5) fail(p, "expected an escape in place of a control character")
    else if (at(p) == '\n' || at(p) == '\r') fail(p, "expected an escape in place of a line end")
    else ()

  /** Reads the escape after a backslash, and sets [[place]] to the character after it.
    *
    * @param p the place after the backslash
    * @return the character, or [[NoCharacter]] when the escape adds nothing to the text
    */
  private def escape(p: Int): Int = {
    place = p + 1
    at(p) match {
      case '"' => '"'.toInt
      case '\\' => '\\'.toInt
      case '/' => '/'.toInt
      case 'b' => '\b'.toInt
      case 'f' => '\f'.toInt
      case 'n' => '\n'.toInt
      case 'r' => '\r'.toInt
      case 't' => '\t'.toInt
      case 'u' => hexadecimal(p + 1, 4, NoEnd)
      case c =>
        if (p >= text.length) fail(p, NoEnd)
        else if (json5) json5Escape(p, c)
        else fail(p, NotAnEscape)
    }
  }

  private def json5Escape(p: Int, c: Int): Int =
    c match {
      case 'v' => 0x0b
      case 'x' => hexadecimal(p + 1, 2, NoEnd)
      case '0' => if (isDigit(at(p + 1))) fail(p + 1, "expected no digit after \\0") else 0
      case '\n' | 0x2028 | 0x2029 => NoCharacter
      case '\r' =>
        if (at(p + 1) == '\n') place = p + 2
        NoCharacter
      case _ =>
        if (isDigit(c)) fail(p, NotAnEscape)
        else if (c < 0x80) c
        else {
          // it stands for itself, so the caller reads it
          place = p
          NoCharacter
        }
    }

  /** Reads the digits of an escape, and sets [[place]] to the character after them.
    *
    * @param atEnd the message when the input ends before the last digit
    */
  private def hexadecimal(from: Int, count: Int, atEnd: String): Int = {
    var value = 0
    var p     = from
    while (p < from + count) {
      val digit = hexadecimalDigit(at(p))
      if (digit < 0) fail(p, if (p >= text.length) atEnd else NoHexadecimalDigit)
      value = value << 4 | digit
      p += 1
    }
    place = p
    value
  }

  // Numbers

  /** Reads a number without a point and without an exponent. Its first character must be the next one. */
  def readInt(): Int = {
    val from  = place
    val value = smallInteger()
    if (value >= Int.MinValue.toDouble && value <= Int.MaxValue.toDouble) value.toInt
    else {
      place = from
      readIntegerSlowly(Int.MinValue.toLong, Int.MaxValue.toLong).toInt
    }
  }

  /** The same as [[readInt]] for a `Long`. */
  def readLong(): Long = {
    val value = smallInteger()
    if (value.isNaN) readIntegerSlowly(Long.MinValue, Long.MaxValue) else value.toLong
  }

  /** Reads an integer up to 2^53 as a number of the engine. All steps are exact, because no step is larger than the last
    * one. The result is `NaN` when the slow method must read the number, and then [[place]] does not change.
    */
  private def smallInteger(): Double = {
    val t        = text
    val n        = t.length
    var start    = place
    var c        = at(start)
    val negative = c == '-'
    if (negative) {
      start += 1
      c = at(start)
    }
    val first    = c
    var p        = start
    var value    = 0.0
    while (c >= '0' && c <= '9') {
      value = value * 10.0 + (c - '0')
      p += 1
      c = if (p < n) t.charAt(p).toInt else 0
    }
    if (
      p == start || (first == '0' && p > start + 1) || value >= MostExact || c == '.' ||
      (c | 0x20) == 'e' || (c | 0x20) == 'x'
    ) Double.NaN
    else {
      place = p
      if (negative) -value else value
    }
  }

  /** The forms of JSON5, large numbers, and all errors. */
  private def readIntegerSlowly(lowest: Long, highest: Long): Long = {
    val from       = place
    val negative   = at(from) == '-'
    val start      = afterSign(from)
    val first      = at(start)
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
      if (!isTooLarge) {
        isTooLarge = value < limit || value * base < Long.MinValue + digit
        value = value * base - digit
      }
      p += 1
      digit = digitAt(p, base)
    }
    if (!isHex && (at(p) == '.' || (at(p) | 0x20) == 'e')) fail(p, NotAnInteger)
    if (isTooLarge || (if (negative) value < lowest else value < -highest))
      fail(from, s"expected an integer from ${lowest.toString} to ${highest.toString}")
    place = p
    if (negative) value else -value
  }

  /** Reads a number. Its first character must be the next one.
    *
    * The result is the nearest double, and an infinity when the number is too large.
    */
  def readDouble(): Double = {
    val t        = text
    val n        = t.length
    var start    = place
    var c        = at(start)
    val negative = c == '-'
    if (negative) {
      start += 1
      c = at(start)
    }
    val first    = c
    var p        = start
    var value    = 0.0
    while (c >= '0' && c <= '9') {
      value = value * 10.0 + (c - '0')
      p += 1
      c = if (p < n) t.charAt(p).toInt else 0
    }
    if (p == start || (first == '0' && p > start + 1)) return readDoubleSlowly()
    var decimals = 0
    if (c == '.') {
      p += 1
      val point = p
      c = if (p < n) t.charAt(p).toInt else 0
      while (c >= '0' && c <= '9') {
        value = value * 10.0 + (c - '0')
        p += 1
        c = if (p < n) t.charAt(p).toInt else 0
      }
      decimals = p - point
      if (decimals == 0) return readDoubleSlowly()
    }
    // both numbers are exact then, so one division rounds right
    if (value >= MostExact || decimals > MostExactPower || (c | 0x20) == 'e' || (c | 0x20) == 'x') readDoubleSlowly()
    else {
      place = p
      val result = if (decimals == 0) value else value / powersOfTen(decimals)
      if (negative) -result else result
    }
  }

  /** Many digits, an exponent, the forms of JSON5, and all errors. */
  private def readDoubleSlowly(): Double = {
    val from  = place
    val start = afterSign(from)
    val first = at(start)
    val value =
      if (json5 && first == 'I') {
        checkWord("Infinity", start)
        Double.PositiveInfinity
      } else if (json5 && first == 'N') {
        checkWord("NaN", start)
        Double.NaN
      } else if (isHexadecimal(start)) readHexadecimalDouble(start + 2)
      else {
        // the engine accepts more forms than JSON and JSON5, so this method checks the text first
        skipDecimal(from, start)
        toNumber(text.substring(start, place))
      }
    if (at(from) == '-') -value else value
  }

  /** `start` is the place after `0x`, and a digit is there. */
  private def readHexadecimalDouble(start: Int): Double = {
    var p     = start
    var value = 0L
    var scale = 1.0
    var digit = hexadecimalDigit(at(p))
    while (digit >= 0) {
      // `value` keeps at least 57 bits, and a double has 53. The lowest bit tells if a digit after them is not 0.
      if (value < (1L << 59)) value = value << 4 | digit
      else {
        scale *= 16.0
        if (digit != 0) value |= 1L
      }
      p += 1
      digit = hexadecimalDigit(at(p))
    }
    place = p
    value.toDouble * scale
  }

  /** The value of the digit at `p`, or -1. */
  @inline private def digitAt(p: Int, base: Int): Int =
    if (base == 16) hexadecimalDigit(at(p)) else if (isDigit(at(p))) at(p) - '0' else -1

  private def afterSign(from: Int): Int = if (at(from) == '-' || (json5 && at(from) == '+')) from + 1 else from

  private def isHexadecimal(start: Int): Boolean =
    if (at(start) != '0' || (at(start + 1) | 0x20) != 'x') false
    else if (!json5) fail(start + 1, "expected a decimal number")
    else if (hexadecimalDigit(at(start + 2)) < 0) fail(start + 2, NoHexadecimalDigit)
    else true

  /** A number starts with a digit after its sign, and no digit follows a 0 there. */
  private def checkFirstDigits(from: Int, start: Int): Unit =
    if (!isDigit(at(start))) fail(start, if (start == from) "expected a number" else NoDigit)
    else if (at(start) == '0' && isDigit(at(start + 1))) fail(start + 1, "expected no digit after a leading 0")
    else ()

}

private[json5s] object Reader {

  /** 64 KB. The `Pool` for the JVM and Scala Native has the same limit for each buffer. */
  final private val MostKinds = 16 * 1024

  /** A failure after `load(source: String, ...)` already counts characters. */
  def positionInString(@unused text: String, position: Int): Int = position

  final private val NoBytes = -1

  /** An escape that adds nothing to the text, for example a backslash before a line end. */
  final private val NoCharacter = -1

  /** 2^53. Each whole number below it is exact, and a larger number never gives a smaller one. */
  final private val MostExact = 9007199254740992.0

  /** 10^22 is the largest power of ten that is exact. */
  final private val MostExactPower       = 22
  private val powersOfTen: Array[Double] =
    Array(1e0, 1e1, 1e2, 1e3, 1e4, 1e5, 1e6, 1e7, 1e8, 1e9, 1e10, 1e11, 1e12, 1e13, 1e14, 1e15, 1e16, 1e17, 1e18, 1e19,
      1e20, 1e21, 1e22)

  /** After this number of characters, a regular expression is faster than a loop. */
  final private val LongText = 100

  /** They find the next character that ends or interrupts a text. The flag `g` makes them start at `lastIndex`. */
  private val inDoubleQuotes = new js.RegExp("[\"\\\\\\u0000-\\u001f]", "g")
  private val inSingleQuotes = new js.RegExp("['\\\\\\u0000-\\u001f]", "g")

  final private val NoKey              = "expected a key"
  final private val NoValue            = "expected a value"
  final private val NotUtf8            = "expected valid UTF-8"
  final private val NoEnd              = "expected the end of the string"
  final private val NotAnEscape        = "expected a valid escape"
  final private val NotAnInteger       = "expected an integer"
  final private val NoDigit            = "expected a digit"
  final private val NoHexadecimalDigit = "expected a hexadecimal digit"

  /** The engine reads a decimal number. */
  @inline private def toNumber(text: String): Double = (+text.asInstanceOf[js.Dynamic]).asInstanceOf[Double]

  @inline private def isDigit(c: Int): Boolean = c >= '0' && c <= '9'

  private def hexadecimalDigit(c: Int): Int = {
    val lower = c | 0x20
    if (isDigit(c)) c - '0'
    else if (lower >= 'a' && lower <= 'f') lower - 'a' + 10
    else -1
  }

  @inline private def isJsonSpace(c: Int): Boolean = c == ' ' || c == '\n' || c == '\r' || c == '\t'

  private def isLineEnd(c: Int): Boolean = c == '\n' || c == '\r' || c == 0x2028 || c == 0x2029

  private def isJson5Space(c: Int): Boolean =
    c == 0x0b || c == 0x0c || c == 0xa0 || c == 0xfeff || c == 0x1680 || (c >= 0x2000 && c <= 0x200a) ||
      c == 0x2028 || c == 0x2029 || c == 0x202f || c == 0x205f || c == 0x3000

  @inline private def isAsciiNameCharacter(c: Int): Boolean = {
    val lower = c | 0x20
    (lower >= 'a' && lower <= 'z') || isDigit(c) || c == '_' || c == '$'
  }

  /** @param before the name before the character. The first character of a name cannot be a digit or a mark. */
  private def isNameCharacter(c: Int, before: String): Boolean =
    if (before.isEmpty) NameCharacters.isStart(c.toChar) else NameCharacters.isPart(c.toChar)

}
