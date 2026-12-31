package json5s.internal

/** Tests on the 8 bytes of a word at once, with normal 64-bit arithmetic.
  *
  * Each test returns a mask. It sets the highest bit of each byte that the test finds, and no other bit. The first byte
  * of the text is the lowest byte of the word, as [[Mem]] loads it.
  *
  * '''Only the lowest marked byte is exact.''' A carry from a found byte or from a byte from 0x80 can reach the bytes
  * above it, so the marks there can be wrong. The mask is 0 only when the test finds nothing.
  */
private[json5s] object WordTest {

  /** The highest bit of each byte. `word & HighBits` is 0 when all 8 bytes are ASCII. */
  final val HighBits = 0x8080808080808080L

  /** Finds the bytes that end or interrupt a text in double quotes: a double quote, a backslash, a control character and
    * a byte from 0x80.
    *
    * `byte ^ 2` moves the double quote (0x22) to 0x20, next to the control characters. So one addition tests for both.
    */
  @inline def doubleQuotes(word: Long): Long =
    ~(((word ^ 0x0202020202020202L) + 0x5f5f5f5f5f5f5f5fL) &
      ((word ^ 0x5c5c5c5c5c5c5c5cL) + 0x7f7f7f7f7f7f7f7fL) &
      ~word) & HighBits

  /** Finds the bytes that end or interrupt a text in single quotes: a single quote, a backslash, a control character and
    * a byte from 0x80.
    */
  @inline def singleQuotes(word: Long): Long =
    ~(((word ^ 0x2727272727272727L) + 0x7f7f7f7f7f7f7f7fL) &
      ((word ^ 0x5c5c5c5c5c5c5c5cL) + 0x7f7f7f7f7f7f7f7fL) &
      (word + 0x6060606060606060L) &
      ~word) & HighBits

  /** The same as [[doubleQuotes]], but it never marks a byte from 0x80.
    *
    * It clears the highest bits before it adds, so there is no carry between bytes, and all marks are exact.
    */
  @inline def doubleQuotesIgnoreNonAscii(word: Long): Long = {
    val low = word & 0x7f7f7f7f7f7f7f7fL
    ~(((low ^ 0x0202020202020202L) + 0x5f5f5f5f5f5f5f5fL) &
      ((low ^ 0x5c5c5c5c5c5c5c5cL) + 0x7f7f7f7f7f7f7f7fL)) & ~word & HighBits
  }

  /** The same as [[singleQuotes]], but it never marks a byte from 0x80. All marks are exact. */
  @inline def singleQuotesIgnoreNonAscii(word: Long): Long = {
    val low = word & 0x7f7f7f7f7f7f7f7fL
    ~(((low ^ 0x2727272727272727L) + 0x7f7f7f7f7f7f7f7fL) &
      ((low ^ 0x5c5c5c5c5c5c5c5cL) + 0x7f7f7f7f7f7f7f7fL) &
      (low + 0x6060606060606060L)) & ~word & HighBits
  }

  /** Finds the bytes that are 0. To find another byte, flip its bits first: `zeros(word ^ 0x2a2a2a2a2a2a2a2aL)` finds
    * each `*`.
    */
  @inline def zeros(word: Long): Long = (word - 0x0101010101010101L) & ~word & HighBits

  /** The place of the lowest marked byte, from 0 to 7. It is 8 when the mask is 0. */
  @inline def firstMarked(mask: Long): Int = java.lang.Long.numberOfTrailingZeros(mask) >>> 3

}
