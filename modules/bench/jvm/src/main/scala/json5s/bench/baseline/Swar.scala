package json5s.bench.baseline

/** Word tests. Every test sets bit 7 of a byte lane. The lowest set lane is exact, higher lanes can be wrong when a byte is >= 0x80. */
object Swar {
  final val High = 0x8080808080808080L

  /** Lanes that hold a quote, a backslash, a control char or a non-ASCII byte. (b ^ 2) < 0x21 joins the quote and control tests. */
  @inline final def special(w: Long): Long =
    ~(((w ^ 0x0202020202020202L) + 0x5f5f5f5f5f5f5f5fL) & ((w ^ 0x5c5c5c5c5c5c5c5cL) + 0x7f7f7f7f7f7f7f7fL) & ~w) & High

  /** The same for text in single quotes. */
  @inline final def specialSingle(w: Long): Long =
    ~(((w ^ 0x2727272727272727L) + 0x7f7f7f7f7f7f7f7fL) & ((w ^ 0x5c5c5c5c5c5c5c5cL) + 0x7f7f7f7f7f7f7f7fL) & (w + 0x6060606060606060L) & ~w) & High

  /** The same without the non-ASCII test. Lanes with bit 7 set are never reported. */
  @inline final def specialAscii(w: Long): Long = {
    val x = w & 0x7f7f7f7f7f7f7f7fL
    ~(((x ^ 0x0202020202020202L) + 0x5f5f5f5f5f5f5f5fL) & ((x ^ 0x5c5c5c5c5c5c5c5cL) + 0x7f7f7f7f7f7f7f7fL)) & ~w & High
  }

  /** Lanes that are zero. The lowest set lane is exact. */
  @inline final def zero(x: Long): Long = (x - 0x0101010101010101L) & ~x & High

  @inline final def firstLane(m: Long): Int = java.lang.Long.numberOfTrailingZeros(m) >>> 3
}
