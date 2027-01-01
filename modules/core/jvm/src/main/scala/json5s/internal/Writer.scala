package json5s.internal

import java.nio.charset.StandardCharsets.UTF_8

/** Writes one JSON or JSON5 text as UTF-8. [[WriterBase]] has the rules for the space and for failures.
  *
  * '''Not stable.''' This class is public, because generated code calls it from the package of a user. Its methods can change in
  * every release.
  *
  * This class has the two ways to copy a string on the JVM: with public methods only, and from the private array of the
  * string when the user has opened it (see `StringBytes`).
  */
final class Writer private[internal] (initial: Array[Byte], initialLimit: Int)
    extends WriterBase(initial, initialLimit) {

  private[json5s] def this() =
    this(new Array[Byte](WriterBase.FirstCapacity), WriterBase.FirstCapacity - WriterBase.SpareBytes)

  /** Writes the text of a string without its quotes, and reserves `after` bytes for everything up to the next string.
    *
    * Half of a surrogate pair becomes an escape. In JSON5, U+2028 and U+2029 do too. It throws a `WriteFailure` for
    * `null`, and when the text does not fit into an array.
    */
  def writeText(text: String, after: Int): Unit =
    if (text eq null) throw new WriteFailure("null is not a string")
    else if (StringBytes.IS_OPEN) writeOpenText(text, after)
    else writeClosedText(text, after)

  /** Copies from the array of the string. */
  private def writeOpenText(text: String, after: Int): Unit = {
    val source = StringBytes.of(text)
    val length = text.length
    if (source.length != length) {
      // at least one character is above U+00FF
      writeRest(text, 0, after)
      return
    }
    if (length + after.toLong > limit - place) grow(length + after.toLong)
    val target = bytes
    val start  = place
    if (length >= 8) {
      val last  = length - 8
      var index = 0
      // HotSpot unrolls this loop, because it counts to a fixed end
      while (index < last) {
        val word = Mem.getLong(source, index)
        Mem.setLong(target, start + index, word)
        val mask = WordTest.doubleQuotes(word)
        if (mask != 0L) {
          writeRest(text, index + WordTest.firstMarked(mask), after)
          return
        }
        index += 8
      }
      // the last word can overlap the one before it
      val word  = Mem.getLong(source, last)
      Mem.setLong(target, start + last, word)
      val mask  = WordTest.doubleQuotes(word)
      if (mask != 0L) writeRest(text, last + WordTest.firstMarked(mask), after)
      else place = start + length
    } else if (length >= 4) {
      // two words of 4 bytes, and they can overlap
      val last   = length - 4
      val first  = Mem.getInt(source, 0)
      val second = Mem.getInt(source, last)
      Mem.setInt(target, start, first)
      Mem.setInt(target, start + last, second)
      if (WordTest.doubleQuotes((first & 0xffffffffL) | (second.toLong << 32)) != 0L) writeRest(text, 0, after)
      else place = start + length
    } else {
      var index = 0
      while (index < length) {
        val c = source(index)
        if (c >= 0x20 && c != '"' && c != '\\') {
          target(start + index) = c
          index += 1
        } else {
          writeRest(text, index, after)
          return
        }
      }
      place = start + length
    }
  }

  /** Uses only public methods. */
  private def writeClosedText(text: String, after: Int): Unit = {
    val length = text.length
    if (length < Writer.ShortText) {
      if (length + after.toLong > limit - place) grow(length + after.toLong)
      val target = bytes
      val start  = place
      var index  = 0
      while (index < length) {
        val c = text.charAt(index)
        if (c >= 0x20 && c < 0x80 && c != '"' && c != '\\') {
          target(start + index) = c.toByte
          index += 1
        } else {
          writeRest(text, index, after)
          return
        }
      }
      place = start + length
    } else if (length > Writer.LongText || Writer.startsWithThreeBytes(text)) writeRest(text, 0, after)
    else {
      val utf8   = text.getBytes(UTF_8)
      val size   = utf8.length
      if (size + after.toLong > limit - place) grow(size + after.toLong)
      if (size != length) {
        writeOtherText(text, utf8, after)
        return
      }
      val target = bytes
      val start  = place
      val last   = size - 8
      var index  = 0
      // HotSpot unrolls this loop, because it counts to a fixed end
      while (index < last) {
        val word = Mem.getLong(utf8, index)
        Mem.setLong(target, start + index, word)
        if (WordTest.doubleQuotes(word) != 0L || !Writer.hasRealQuestionMarks(text, word, index)) {
          writeRest(text, index, after)
          return
        }
        index += 8
      }
      // the last word can overlap the one before it
      val word   = Mem.getLong(utf8, last)
      Mem.setLong(target, start + last, word)
      if (WordTest.doubleQuotes(word) != 0L || !Writer.hasRealQuestionMarks(text, word, last))
        writeRest(text, last, after)
      else place = start + size
    }
  }

  /** Writes a text that is not ASCII. The caller has reserved the space for `utf8`.
    *
    * @param utf8 the text as `getBytes` gives it. It has a question mark for each half of a surrogate pair.
    */
  private def writeOtherText(text: String, utf8: Array[Byte], after: Int): Unit = {
    val target        = bytes
    val start         = place
    val size          = utf8.length
    val last          = size - 8
    var index         = if ((rules eq Rules.Json5) && Writer.hasLineSeparator(text)) Writer.Stopped else 0
    // The word test also finds question marks, until it is clear that all of them are real.
    var questionMarks = Writer.QuestionMarks
    while (index < size) {
      // the last word can overlap the one before it
      val at   = if (index < last) index else last
      val word = Mem.getLong(utf8, at)
      Mem.setLong(target, start + at, word)
      if (WordTest.doubleQuotesIgnoreNonAscii(word) != 0L) index = Writer.Stopped
      else if (WordTest.zeros(word ^ questionMarks) == 0L) index += 8
      else if (Writer.hasHalfPair(text)) index = Writer.Stopped
      else {
        questionMarks = 0L
        index += 8
      }
    }
    if (index == Writer.Stopped) writeRest(text, 0, after) else place = start + size
  }

}

private[json5s] object Writer {

  /** Below this length, one character after the other is faster than `getBytes`. */
  final private val ShortText = 12

  /** The UTF-8 bytes of a longer text may not fit into one array, and `getBytes` fails then. */
  final private val LongText = WriterBase.MaxCapacity / 3

  final private val QuestionMarks = 0x3f3f3f3f3f3f3f3fL

  /** The place of a loop that found a character that needs its own step. It ends the loop. */
  final private val Stopped = Int.MaxValue

  /** Looks only at the first character. When it needs 3 bytes, `getBytes` takes one character after the other too, and it
    * needs about twice as long as `writeRest`. The result does not depend on this test.
    *
    * A look at a second character in the middle would find more texts, but ASCII text of 256 characters needs 4 ns more
    * then. A pair, for example an emoji, does not count, because the text after it is often ASCII.
    */
  @inline private def startsWithThreeBytes(text: String): Boolean = {
    val first = text.charAt(0)
    first >= 0x800 && first < 0xd800
  }

  /** `indexOf` is fast, and it ends at once when each character of the text needs only one byte. */
  private def hasLineSeparator(text: String): Boolean = text.indexOf(0x2028) >= 0 || text.indexOf(0x2029) >= 0

  /** Tells if each question mark in the word is one in the text too. `getBytes` also writes a question mark for half of a
    * surrogate pair.
    *
    * @param at the place of the word in an ASCII text
    */
  @inline private def hasRealQuestionMarks(text: String, word: Long, at: Int): Boolean =
    WordTest.zeros(word ^ QuestionMarks) == 0L || isAscii(text, at)

  private def isAscii(text: String, at: Int): Boolean = {
    var index = 0
    while (index < 8 && text.charAt(at + index) < 0x80) index += 1
    index == 8
  }

  private def hasHalfPair(text: String): Boolean = {
    var index = 0
    while (index < text.length) {
      val c = text.charAt(index)
      if (Character.isSurrogate(c)) {
        if (index + 1 < text.length && Character.isSurrogatePair(c, text.charAt(index + 1))) index += 1
        else return true
      }
      index += 1
    }
    false
  }

}
