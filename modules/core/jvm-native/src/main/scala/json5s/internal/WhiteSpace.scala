package json5s.internal

/** Finds the end of white space and comments.
  *
  * No method checks for the end of the array, because the zero bytes after the text stop each scan. A comment can hold a
  * zero byte too, so its scan needs `end`, the place after the text.
  */
private[json5s] object WhiteSpace {

  /** The first place from `from` without a space, a tab, a line feed or a carriage return. */
  def endOfJson(bytes: Array[Byte], from: Int): Int = {
    var p = from
    while (isJson(bytes(p))) {
      p += 1
      // Most of the white space is indentation. Single bytes are up to 8% faster for 2 to 10 spaces, but they need 2.5
      // times as long for 16 spaces.
      if (bytes(p) == ' ') p = endOfSpaces(bytes, p)
    }
    p
  }

  @inline private def isJson(byte: Byte): Boolean = byte == ' ' || byte == '\n' || byte == '\r' || byte == '\t'

  private def endOfSpaces(bytes: Array[Byte], from: Int): Int = {
    var p     = from
    var other = Mem.getLong(bytes, p) ^ 0x2020202020202020L
    while (other == 0L) {
      p += 8
      other = Mem.getLong(bytes, p) ^ 0x2020202020202020L
    }
    // a space gives a byte that is 0, so the lowest bit that is set belongs to the first other byte
    p + WordTest.firstMarked(other)
  }

  /** The place after one white space character that only JSON5 has, or `from` when there is none. */
  def endOfJson5Character(bytes: Array[Byte], from: Int): Int = {
    val byte = bytes(from)
    if (byte == 0x0b || byte == 0x0c) from + 1
    else if (byte >= 0) from
    else {
      val word      = Mem.getInt(bytes, from)
      val character = word & 0xffffff
      if ((word & 0xffff) == 0xa0c2) from + 2 // U+00A0
      else if (
        character == 0xbfbbef || // U+FEFF
        character == 0x809ae1 || // U+1680
        ((word & 0xffff) == 0x80e2 && (word >>> 16 & 0xff) >= 0x80 && (word >>> 16 & 0xff) <= 0x8a) || // U+2000 to U+200A
        isLineOrParagraphSeparator(word) ||
        character == 0xaf80e2 || // U+202F
        character == 0x9f81e2 || // U+205F
        character == 0x8080e3 // U+3000
      ) from + 3
      else from
    }
  }

  /** U+2028 or U+2029. They end a line too. */
  @inline def isLineOrParagraphSeparator(word: Int): Boolean = (word & 0xfeffff) == 0xa880e2

  /** The line end after a line comment, or `end`.
    *
    * @param from the place after `//`
    */
  def endOfLineComment(bytes: Array[Byte], from: Int, end: Int): Int = {
    var p = from
    while (true) {
      p = endOfLinePart(bytes, p)
      val byte = bytes(p)
      if (byte == '\n' || byte == '\r' || p >= end) return p
      if (byte < 0 && isLineOrParagraphSeparator(Mem.getInt(bytes, p))) return p
      p += 1
    }
    p
  }

  /** The next line feed, carriage return, zero byte or 0xe2, the first byte of U+2028 and U+2029.
    *
    * It takes four words per step, as the scans for strings in [[Reader]] do. On the JVM, a comment of 120 characters
    * then needs about 25% less time, and a short one needs the same.
    */
  def endOfLinePart(bytes: Array[Byte], from: Int): Int = {
    var p = from
    while (true) {
      val first  = lineEnds(Mem.getLong(bytes, p))
      if (first != 0L) return p + WordTest.firstMarked(first)
      val second = lineEnds(Mem.getLong(bytes, p + 8))
      if (second != 0L) return p + 8 + WordTest.firstMarked(second)
      val third  = lineEnds(Mem.getLong(bytes, p + 16))
      if (third != 0L) return p + 16 + WordTest.firstMarked(third)
      val fourth = lineEnds(Mem.getLong(bytes, p + 24))
      if (fourth != 0L) return p + 24 + WordTest.firstMarked(fourth)
      p += 32
    }
    p
  }

  @inline private def lineEnds(word: Long): Long =
    WordTest.zeros(word) | WordTest.zeros(word ^ 0x0a0a0a0a0a0a0a0aL) | WordTest.zeros(word ^ 0x0d0d0d0d0d0d0d0dL) |
      WordTest.zeros(word ^ 0xe2e2e2e2e2e2e2e2L)

  /** The place after the `*` and `/` that end a block comment, or -1 when the text ends before them.
    *
    * @param from the place after `/` and `*`
    */
  def endOfBlockComment(bytes: Array[Byte], from: Int, end: Int): Int = {
    var p = from
    while (true) {
      p = nextStar(bytes, p)
      if (p >= end) return -1
      if (bytes(p) == '*' && bytes(p + 1) == '/') return p + 2
      p += 1
    }
    p
  }

  /** The next `*` or zero byte, also with four words per step. */
  def nextStar(bytes: Array[Byte], from: Int): Int = {
    var p = from
    while (true) {
      val first  = stars(Mem.getLong(bytes, p))
      if (first != 0L) return p + WordTest.firstMarked(first)
      val second = stars(Mem.getLong(bytes, p + 8))
      if (second != 0L) return p + 8 + WordTest.firstMarked(second)
      val third  = stars(Mem.getLong(bytes, p + 16))
      if (third != 0L) return p + 16 + WordTest.firstMarked(third)
      val fourth = stars(Mem.getLong(bytes, p + 24))
      if (fourth != 0L) return p + 24 + WordTest.firstMarked(fourth)
      p += 32
    }
    p
  }

  @inline private def stars(word: Long): Long = WordTest.zeros(word) | WordTest.zeros(word ^ 0x2a2a2a2a2a2a2a2aL)

}
