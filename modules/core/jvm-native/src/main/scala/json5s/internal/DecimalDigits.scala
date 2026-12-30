package json5s.internal

/** Works on the 8 bytes of a word as decimal digits, with normal 64-bit arithmetic.
  *
  * The first byte of the text is the lowest byte of the word, as [[Mem]] loads it.
  */
private[json5s] object DecimalDigits {

  /** The powers of ten that fit into a `Long`. 10^n is at place n. */
  val powers: Array[Long] = Array(1L, 10L, 100L, 1000L, 10000L, 100000L, 1000000L, 10000000L, 100000000L, 1000000000L,
    10000000000L, 100000000000L, 1000000000000L, 10000000000000L, 100000000000000L, 1000000000000000L,
    10000000000000000L, 100000000000000000L, 1000000000000000000L)

  /** Turns each digit of a text into its value, from 0 to 9. Any other byte gets a value above 9. */
  @inline def values(text: Long): Long = text ^ 0x3030303030303030L

  /** Marks the values above 9 with their highest bit. As in [[WordTest]], only the lowest marked byte is exact. */
  @inline def notDigits(values: Long): Long = ((values + 0x7676767676767676L) | values) & WordTest.HighBits

  /** The number with these 8 digits. Each multiplication joins two neighbors: digits, then pairs, then groups of 4. */
  @inline def join(values: Long): Long = {
    val pairs = (values * 2561L >>> 8) & 0x00ff00ff00ff00ffL
    val fours = (pairs * 6553601L >>> 16) & 0x0000ffff0000ffffL
    fours * 42949672960001L >>> 32
  }

}
