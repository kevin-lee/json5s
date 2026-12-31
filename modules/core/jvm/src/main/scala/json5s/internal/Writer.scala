package json5s.internal

import java.nio.charset.StandardCharsets.UTF_8

/** Writes one JSON or JSON5 text as UTF-8. [[WriterBase]] has the rules for the space and for failures.
  *
  * This class has the way to copy a string on the JVM, with public methods only.
  */
final private[json5s] class Writer private[internal] (initial: Array[Byte], initialLimit: Int)
    extends WriterBase(initial, initialLimit) {

  def this() = this(new Array[Byte](WriterBase.FirstCapacity), WriterBase.FirstCapacity - WriterBase.SpareBytes)

  /** Writes the text of a string without its quotes, and reserves `after` bytes for everything up to the next string.
    *
    * Half of a surrogate pair becomes an escape. In JSON5, U+2028 and U+2029 do too. It throws a [[WriteFailure]] for
    * `null`, and when the text does not fit into an array.
    */
  def writeText(text: String, after: Int): Unit = {
    if (text eq null) throw new WriteFailure("null is not a string")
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
    } else if (length > Writer.LongText) writeRest(text, 0, after)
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
