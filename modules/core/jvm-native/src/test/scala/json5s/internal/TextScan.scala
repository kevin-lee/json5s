package json5s.internal

/** The smallest scan with the parts of this package. The machine code of [[end]] shows the number of loads. */
object TextScan {

  /** The place of the first byte that ends or interrupts a text in double quotes. */
  @noinline def end(bytes: Array[Byte], from: Int): Int = {
    var p    = from
    var mask = WordTest.doubleQuotes(Mem.getLong(bytes, p))
    while (mask == 0L) {
      p += 8
      mask = WordTest.doubleQuotes(Mem.getLong(bytes, p))
    }
    p + WordTest.firstMarked(mask)
  }

}
