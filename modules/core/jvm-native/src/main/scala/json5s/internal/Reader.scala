package json5s.internal

import json5s.{DuplicateKeys, MaxDepth, UnknownFields}

import java.nio.charset.StandardCharsets.ISO_8859_1
import java.util.Arrays

/** Reads values from UTF-8 bytes, with the rules of JSON or JSON5.
  *
  * '''Not stable.''' This class is public, because generated code calls it from the package of a user. Its methods can change in
  * every release. Change an existing codec with `emap` or `imap` if you can.
  *
  * A fast method accepts only what most documents have. It leaves for a slower method at the first byte that it does not
  * expect, and only the slower methods look at the rules. So plain JSON is as fast with the JSON5 rules as with the JSON
  * rules.
  *
  * The methods for objects and arrays skip white space, and they leave the reader at the first byte of the next key or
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
  *
  * A reader uses its buffers again and again, and it is not safe for more than one thread.
  */
final class Reader private[json5s] () {
  import Reader.*

  private val input = new InputBuffer
  private var bytes = input.bytes
  private var place = InputBuffer.Start

  /** A place in the buffer minus this number is a position in the input of the caller. */
  private var shift = InputBuffer.Start
  private var json5 = false

  /** True when the input was a string. Then 3 bytes can stand for half of a surrogate pair. */
  private var isString = false

  /** The number of open objects and arrays, and the highest number that is possible. */
  private var depth    = 0
  private var maxDepth = 1

  /** What the options say about unknown fields and duplicate keys. */
  private var skipsUnknownFields   = true
  private var allowsRepeatedFields = false

  /** One bit for each open object or array inside a skipped value, at the number that [[depth]] had. 1 is an object. */
  private var kinds = new Array[Long](2)

  /** The characters of a text that is not plain ASCII. */
  private var characters = new Array[Char](FirstCapacity)

  /** Starts to read the bytes of `source` from `from` until `until`. It copies them. */
  private[json5s] def load(source: Array[Byte], from: Int, until: Int, rules: Rules, limit: MaxDepth): Unit = {
    input.load(source, from, until)
    start(rules, limit)
    shift = InputBuffer.Start - from
    isString = false
  }

  /** Starts to read a string. Half of a surrogate pair in a text stays as it is.
    *
    * All positions count the bytes that the string has in UTF-8, with 3 bytes for half of a pair.
    */
  private[json5s] def load(source: String, rules: Rules, limit: MaxDepth): Unit = {
    input.load(source)
    start(rules, limit)
    shift = InputBuffer.Start
    isString = true
  }

  private def start(rules: Rules, limit: MaxDepth): Unit = {
    bytes = input.bytes
    place = InputBuffer.Start
    json5 = rules match {
      case Rules.Json => false
      case Rules.Json5 => true
    }
    depth = 0
    maxDepth = limit.value
  }

  /** Ends the use of the reader.
    *
    * @return true when it can wait in the pool for the next call. It keeps the bytes of its last document until another
    *   document overwrites them. With a large buffer it cannot wait (see `Pool.LargestBuffer`). `kinds`
    *   needs no check, because it has one bit for each byte of the input at most.
    */
  private[json5s] def endUse(): Boolean =
    bytes.length <= Pool.LargestBuffer && characters.length <= Pool.LargestBuffer / 2

  /** The place of the next byte in `source`. */
  def position: Int = place - shift

  /** The place of the next byte in the buffer, for [[failAt]]. */
  def nextPlace: Int = place

  private def fail(at: Int, message: String): Nothing = throw new ReadFailure(at - shift, message)

  /** The first byte of the next key or value. It is 0 at the end of the input. */
  def nextByte: Byte = bytes(place)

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

  /** Skips the white space before the first value. The other methods skip all other white space.
    *
    * JSON5 has comments. The reader does not check that a comment is valid UTF-8.
    */
  private[json5s] def skipSpace(): Unit = { val _ = nextToken() }

  /** Checks that nothing follows the value, except white space. */
  private[json5s] def readEnd(): Unit = {
    val _ = nextToken()
    // the text can hold a zero byte too, so only the place shows the end
    if (place < input.end) fail(place, "expected the end of the input")
  }

  /** Skips white space and returns the first byte after it, without taking it. The byte is 0 at the end. */
  @inline private def nextToken(): Byte = {
    val byte = bytes(place)
    if (byte > ' ' && byte != '/') byte else tokenAfterSpace()
  }

  private def tokenAfterSpace(): Byte = {
    place = WhiteSpace.endOfJson(bytes, place)
    val byte = bytes(place)
    if (byte > ' ' && byte != '/') byte else tokenAfterJson5Space()
  }

  /** Comments, more white space, and all bytes that cannot start a token. */
  private def tokenAfterJson5Space(): Byte = {
    var isSpace = json5
    while (isSpace) {
      val end = endOfJson5Space(place)
      isSpace = end > place
      if (isSpace) place = WhiteSpace.endOfJson(bytes, end)
    }
    bytes(place)
  }

  /** The place after one comment or one white space character that only JSON5 has, or `p` when there is none. */
  private def endOfJson5Space(p: Int): Int =
    if (bytes(p) != '/') WhiteSpace.endOfJson5Character(bytes, p)
    else if (bytes(p + 1) == '/') WhiteSpace.endOfLineComment(bytes, p + 2, input.end)
    else if (bytes(p + 1) == '*') {
      val end = WhiteSpace.endOfBlockComment(bytes, p + 2, input.end)
      if (end < 0) fail(input.end, "expected the end of the comment") else end
    } else fail(p, "expected a comment")

  // Objects and arrays

  /** Opens an object. Its `{` must be the next byte.
    *
    * @return true when a key follows, and false when the object is empty. Then it is closed again.
    */
  def openObject(): Boolean = {
    if (bytes(place) != '{') fail(place, "expected an object")
    open()
    nextToken() != '}' || close()
  }

  /** Goes on after the value of a field.
    *
    * @return true when a key follows, and false when the object is closed
    */
  def nextField(): Boolean = {
    val byte = nextToken()
    if (byte == ',') {
      place += 1
      nextToken() != '}' || closeAfterComma(NoKey)
    } else if (byte == '}') close()
    else fail(place, "expected , or }")
  }

  /** The same as [[openObject]] for an array. Its `[` must be the next byte. */
  def openArray(): Boolean = {
    if (bytes(place) != '[') fail(place, "expected an array")
    open()
    nextToken() != ']' || close()
  }

  /** The same as [[nextField]] for an array. */
  def nextElement(): Boolean = {
    val byte = nextToken()
    if (byte == ',') {
      place += 1
      nextToken() != ']' || closeAfterComma(NoValue)
    } else if (byte == ']') close()
    else fail(place, "expected , or ]")
  }

  @inline private def open(): Unit = {
    if (depth >= maxDepth) fail(place, s"expected at most ${maxDepth.toString} open objects and arrays")
    depth += 1
    place += 1
  }

  /** Takes the closing bracket. The result is always false: no key and no element follows. */
  @inline private def close(): Boolean = {
    depth -= 1
    place += 1
    false
  }

  /** Only JSON5 allows a comma after the last item. */
  private def closeAfterComma(expected: String): Boolean = if (json5) close() else fail(place, expected)

  // Keys

  /** Reads a key and its colon. In JSON5, a key can have single quotes or no quotes.
    *
    * A key without quotes is an `IdentifierName` of ECMAScript 5.1, with the letters of `NameCharacters`.
    */
  def readKey(): String = {
    val key = if (bytes(place) == '"') readString() else otherKey()
    readColon()
    key
  }

  /** Reads a key and its colon, and looks for the full key in `keys`.
    *
    * @return the number of the field, or -1 when no field has this name
    */
  def readKey(keys: Keys): Int = {
    val from   = place + 1
    val end    = if (bytes(place) == '"') endOfPlainDoubleQuotes(bytes, from) else place
    val number =
      if (end > place && bytes(end) == '"') {
        place = end + 1
        keys.find(bytes, from, end)
      } else findOtherKey(keys)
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
    else if (bytes(place) == '\'') readString()
    else {
      val from = place
      val end  = endOfAsciiName(bytes, from)
      if (isAsciiName(from, end)) {
        place = end
        new String(bytes, from, end - from, ISO_8859_1)
      } else {
        val count = decodeName(from)
        new String(characters, 0, count)
      }
    }

  /** Any key except plain ASCII in double quotes. */
  private def findOtherKey(keys: Keys): Int = {
    val from = place
    val end  = if (json5) endOfAsciiName(bytes, from) else from
    if (isAsciiName(from, end)) {
      place = end
      keys.find(bytes, from, end)
    } else keys.find(if (bytes(from) == '"') readString() else otherKey())
  }

  /** A name has at least one character, and it does not start with a digit. An escape or a character that is not ASCII at
    * `end` can continue it.
    */
  private def isAsciiName(from: Int, end: Int): Boolean =
    end > from && (bytes(from) > '9' || bytes(from) == '$') && bytes(end) >= 0 && bytes(end) != '\\'

  /** Decodes a name into [[characters]], and sets [[place]] to the byte after it.
    *
    * @return the number of characters
    */
  private def decodeName(from: Int): Int = {
    val b      = bytes
    var count  = 0
    var p      = from
    var isName = true
    while (isName) {
      val byte      = b(p)
      var next      = p + 1
      val character =
        if (byte == '\\') {
          if (b(next) != 'u') fail(next, "expected u after \\")
          val escaped = hexadecimal(next + 1, 4, NoHexadecimalDigit)
          if (!isNameCharacter(escaped, count)) fail(p, "expected an escape for a character of a name")
          next = place
          escaped
        } else if (byte >= 0) byte.toInt
        else if (byte < FirstOfThreeBytes) {
          next = p + 2
          twoBytes(p).toInt
        } else if (byte < FirstOfFourBytes) {
          val word = Mem.getInt(b, p)
          val code = threeBytes(word.toLong)
          if ((word & 0xc0c0f0) != 0x8080e0 || (isMalformed(code) && !isHalfPair(code))) fail(p, NotUtf8)
          next = p + 3
          code
        } else {
          val _ = fourBytes(p)
          NoCharacter
        }
      isName = isNameCharacter(character, count)
      if (isName) {
        withRoomFor(count)(count) = character.toChar
        count += 1
        p = next
      }
    }
    if (count == 0) fail(from, NoKey)
    place = p
    count
  }

  // true, false and null

  /** Reads `true` or `false`. Its first byte must be the next byte. */
  def readBoolean(): Boolean = {
    val word = Mem.getInt(bytes, place)
    if (word == True) {
      place += 4
      true
    } else if (word == Fals && bytes(place + 4) == 'e') {
      place += 5
      false
    } else {
      // the word is broken, and `checkWord` reports the first wrong byte
      if (bytes(place) == 't') checkWord("true", place)
      else if (bytes(place) == 'f') checkWord("false", place)
      fail(place, "expected true or false")
    }
  }

  /** Reads `null` when its first byte is the next byte. Else it does nothing and returns false. */
  def readNull(): Boolean = bytes(place) == 'n' && {
    checkWord("null", place)
    true
  }

  /** Checks that `word` is at `start`, and sets [[place]] to the byte after it. */
  private def checkWord(word: String, start: Int): Unit = {
    var i = 0
    while (i < word.length) {
      if (bytes(start + i) != word.charAt(i)) fail(start + i, s"expected $word")
      i += 1
    }
    place = start + i
  }

  // Skipping

  /** Skips a value of any shape. Its first byte must be the next byte.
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
    val byte = bytes(place)
    if (byte == '{') openObject() && {
      setKind(true)
      skipKey()
    }
    else if (byte == '[') openArray() && {
      setKind(false)
      true
    }
    else {
      if (byte == '"') skipDoubleQuotes()
      else if (byte == '-' || (byte >= '0' && byte <= '9')) skipNumber()
      else if (byte == 't') checkWord("true", place)
      else if (byte == 'f') checkWord("false", place)
      else if (byte == 'n') checkWord("null", place)
      else skipJson5Value(byte)
      false
    }
  }

  @inline private def isInObject: Boolean = (kinds(depth >> 6) >>> (depth & 63) & 1L) != 0L

  private def setKind(isObject: Boolean): Unit = {
    val i   = depth >> 6
    if (i >= kinds.length) kinds = Arrays.copyOf(kinds, i * 2)
    val bit = 1L << (depth & 63)
    kinds(i) = if (isObject) kinds(i) | bit else kinds(i) & ~bit
  }

  /** The values that only JSON5 has. */
  private def skipJson5Value(byte: Byte): Unit =
    if (json5 && byte == '\'') skipSingleQuotes()
    else if (json5 && (byte == '+' || byte == '.' || byte == 'I' || byte == 'N')) skipNumberSlowly()
    else fail(place, NoValue)

  /** Skips a key and its colon. It always returns true: a value follows. */
  private def skipKey(): Boolean = {
    if (bytes(place) == '"') skipDoubleQuotes() else skipOtherKey()
    readColon()
    true
  }

  private def skipOtherKey(): Unit =
    if (!json5) fail(place, NoKey)
    else if (bytes(place) == '\'') skipSingleQuotes()
    else {
      val end = endOfAsciiName(bytes, place)
      if (isAsciiName(place, end)) place = end else { val _ = decodeName(place) }
    }

  private def skipDoubleQuotes(): Unit = {
    var p = endOfDoubleQuotes(bytes, place + 1)
    while (bytes(p) != '"') p = endOfDoubleQuotes(bytes, afterSpecial(p))
    place = p + 1
  }

  private def skipSingleQuotes(): Unit = {
    var p = endOfSingleQuotes(bytes, place + 1)
    while (bytes(p) != '\'') p = endOfSingleQuotes(bytes, afterSpecial(p))
    place = p + 1
  }

  /** The place after an escape or a control character in a skipped string. */
  private def afterSpecial(p: Int): Int =
    if (bytes(p) == '\\') {
      val _ = escape(p + 1)
      place
    } else {
      checkControlCharacter(p, bytes(p))
      p + 1
    }

  /** Checks a number of any length, and does not compute its value. */
  private def skipNumber(): Unit = {
    val b     = bytes
    val start = if (b(place) == '-') place + 1 else place
    val point = endOfDigits(b, start)
    val end   = if (b(point) == '.') endOfDigits(b, point + 1) else point
    val next  = b(end) | 0x20
    if (point == start || (point > start + 1 && b(start) == '0') || end == point + 1 || next == 'x') skipNumberSlowly()
    else if (next == 'e') { val _ = readExponent(end + 1) }
    else place = end
  }

  /** The forms of JSON5, and all errors. The checks are the ones of [[readDoubleSlowly]]. */
  private def skipNumberSlowly(): Unit = {
    val from  = place
    val start = afterSign(from)
    val first = bytes(start)
    if (json5 && first == 'I') checkWord("Infinity", start)
    else if (json5 && first == 'N') checkWord("NaN", start)
    else if (isHexadecimal(start)) {
      var p = start + 2
      while (hexadecimalDigit(bytes(p)) >= 0) p += 1
      place = p
    } else {
      if (!(json5 && first == '.')) checkFirstDigits(from, start)
      val point = endOfDigits(bytes, start)
      val end   = if (bytes(point) == '.') endOfDigits(bytes, point + 1) else point
      if (end == point + 1 && (!json5 || point == start)) fail(end, NoDigit)
      if ((bytes(end) | 0x20) == 'e') { val _ = readExponent(end + 1) }
      else place = end
    }
  }

  // Strings

  /** Reads a string. Its first quote must be the next byte.
    *
    * An escape can stand for half of a surrogate pair. The result keeps it, as JavaScript does.
    */
  def readString(): String = {
    if (bytes(place) == '"') {
      place += 1
      textInDoubleQuotes()
    } else textInSingleQuotes()
  }

  private def textInDoubleQuotes(): String = {
    val from = place
    val end  = endOfPlainDoubleQuotes(bytes, from)
    if (bytes(end) == '"') {
      place = end + 1
      new String(bytes, from, end - from, ISO_8859_1)
    } else decodeText(from, end, '"')
  }

  /** Only JSON5 has single quotes. */
  private def textInSingleQuotes(): String = {
    if (!json5 || bytes(place) != '\'') fail(place, "expected a string")
    place += 1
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
        if (isMalformed(first) && !isHalfPair(first)) fail(p, NotUtf8)
        if (isMalformed(second) && !isHalfPair(second)) fail(p + 3, NotUtf8)
        chars(count) = first.toChar
        chars(count + 1) = second.toChar
        count += 2
        p += 6
      } else if ((word & 0xc0c0f0L) == 0x8080e0L) {
        val character = threeBytes(word)
        if (isMalformed(character) && !isHalfPair(character)) fail(p, NotUtf8)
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

  /** Tells if a malformed character of 3 bytes is half of a surrogate pair from a string. */
  private def isHalfPair(character: Int): Boolean = isString && (character & 0xf800) == 0xd800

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
      case 'u' => hexadecimal(p + 1, 4, NoEnd)
      case byte =>
        if (p >= input.end) fail(p, NoEnd)
        else if (json5) json5Escape(p, byte)
        else fail(p, NotAnEscape)
    }
  }

  private def json5Escape(p: Int, byte: Int): Int =
    byte match {
      case 'v' => 0x0b
      case 'x' => hexadecimal(p + 1, 2, NoEnd)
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

  /** Reads the digits of an escape, and sets [[place]] to the byte after them.
    *
    * @param atEnd the message when the input ends before the last digit
    */
  private def hexadecimal(from: Int, count: Int, atEnd: String): Int = {
    var value = 0
    var p     = from
    while (p < from + count) {
      val digit = hexadecimalDigit(bytes(p))
      if (digit < 0) fail(p, if (p >= input.end) atEnd else NoHexadecimalDigit)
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
      if (json5 && first == 'I') {
        checkWord("Infinity", start)
        Double.PositiveInfinity
      } else if (json5 && first == 'N') {
        checkWord("NaN", start)
        Double.NaN
      } else if (isHexadecimal(start)) readHexadecimalDouble(start + 2)
      else {
        if (!(json5 && first == '.')) checkFirstDigits(from, start)
        readDecimalDouble(start)
      }
    if (bytes(from) == '-') -value else value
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

  /** Turns the position of a failure after `load(source: String, ...)` into a position in the string. */
  def positionInString(text: String, position: Int): Int = Locate.positionInString(text, position)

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

  /** The first 4 bytes of `true` and of `false`. */
  final private val True = 0x65757274
  final private val Fals = 0x736c6166

  final private val NoKey              = "expected a key"
  final private val NoValue            = "expected a value"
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

  /** The same as [[endOfPlainDoubleQuotes]], but bytes from 0x80 do not stop it. */
  def endOfDoubleQuotes(bytes: Array[Byte], from: Int): Int = {
    var p = from
    while (true) {
      val first  = WordTest.doubleQuotesIgnoreNonAscii(Mem.getLong(bytes, p))
      if (first != 0L) return p + WordTest.firstMarked(first)
      val second = WordTest.doubleQuotesIgnoreNonAscii(Mem.getLong(bytes, p + 8))
      if (second != 0L) return p + 8 + WordTest.firstMarked(second)
      val third  = WordTest.doubleQuotesIgnoreNonAscii(Mem.getLong(bytes, p + 16))
      if (third != 0L) return p + 16 + WordTest.firstMarked(third)
      val fourth = WordTest.doubleQuotesIgnoreNonAscii(Mem.getLong(bytes, p + 24))
      if (fourth != 0L) return p + 24 + WordTest.firstMarked(fourth)
      p += 32
    }
    p
  }

  /** The same as [[endOfPlainSingleQuotes]], but bytes from 0x80 do not stop it. */
  def endOfSingleQuotes(bytes: Array[Byte], from: Int): Int = {
    var p = from
    while (true) {
      val first  = WordTest.singleQuotesIgnoreNonAscii(Mem.getLong(bytes, p))
      if (first != 0L) return p + WordTest.firstMarked(first)
      val second = WordTest.singleQuotesIgnoreNonAscii(Mem.getLong(bytes, p + 8))
      if (second != 0L) return p + 8 + WordTest.firstMarked(second)
      val third  = WordTest.singleQuotesIgnoreNonAscii(Mem.getLong(bytes, p + 16))
      if (third != 0L) return p + 16 + WordTest.firstMarked(third)
      val fourth = WordTest.singleQuotesIgnoreNonAscii(Mem.getLong(bytes, p + 24))
      if (fourth != 0L) return p + 24 + WordTest.firstMarked(fourth)
      p += 32
    }
    p
  }

  /** The place of the first byte from `from` that is not a decimal digit. */
  private def endOfDigits(bytes: Array[Byte], from: Int): Int = {
    var p     = from
    var count = countDigits(Mem.getLong(bytes, p))
    while (count == 8) {
      p += 8
      count = countDigits(Mem.getLong(bytes, p))
    }
    p + count
  }

  @inline private def countDigits(word: Long): Int =
    WordTest.firstMarked(DecimalDigits.notDigits(DecimalDigits.values(word)))

  /** The place of the first byte from `from` that is not an ASCII letter, a digit, `$` or `_`. */
  private def endOfAsciiName(bytes: Array[Byte], from: Int): Int = {
    var p = from
    while (isAsciiNameByte(bytes(p))) p += 1
    p
  }

  @inline private def isAsciiNameByte(byte: Byte): Boolean = {
    val lower = byte | 0x20
    (lower >= 'a' && lower <= 'z') || (byte >= '0' && byte <= '9') || byte == '_' || byte == '$'
  }

  /** @param count the number of characters before it. The first character of a name cannot be a digit or a mark. */
  private def isNameCharacter(character: Int, count: Int): Boolean =
    character != NoCharacter &&
      (if (count == 0) NameCharacters.isStart(character.toChar) else NameCharacters.isPart(character.toChar))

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
