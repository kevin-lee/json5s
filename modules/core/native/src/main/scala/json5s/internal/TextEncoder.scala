package json5s.internal

/** Writes the characters of a string as UTF-8 into an array.
  *
  * Half of a surrogate pair has no form in UTF-8. Here it becomes the 3 bytes that its number would have, so that the
  * reader can keep it. `String.getBytes` would write a question mark without an error.
  *
  * On Scala Native, `getBytes` also needs 8 times as long for Korean text as this loop.
  */
final private[json5s] class TextEncoder {

  private val characters = new Array[Char](TextEncoder.ChunkSize)

  /** The first character that [[encode]] did not write, and the place in the array after the last byte. */
  var nextCharacter = 0
  var nextPlace     = 0

  /** Writes the characters of `text` from [[nextCharacter]] on to `target` from [[nextPlace]] on. It stops at the end of
    * the text, or before the first character that does not fit before the place `limit`.
    *
    * It can change one byte from `limit` on, so the array must be longer.
    */
  def encode(text: String, target: Array[Byte], limit: Int): Unit = {
    val length = text.length
    var start  = nextCharacter
    var at     = nextPlace
    var isFull = false
    while (start < length && !isFull) {
      val count = Math.min(length - start, TextEncoder.ChunkSize)
      text.getChars(start, start + count, characters, 0)
      // the first half of a pair at the end of a chunk waits for the next one
      val end   =
        if (start + count < length && Character.isHighSurrogate(characters(count - 1))) count - 1 else count
      var index = 0
      while (index < end && !isFull) {
        val plain = copyWords(index, end, target, at, limit)
        index += plain
        at += plain
        // some characters one by one, because more of them often follow
        val stop  = Math.min(end, index + 8)
        while (index < stop && !isFull) {
          val c    = characters(index).toInt
          val next = if (index + 1 < end) characters(index + 1) else '\u0000'
          val size = TextEncoder.sizeOf(c.toChar, next)
          if (size > limit - at) isFull = true
          else {
            if (size == 1) target(at) = c.toByte
            else if (size == 2) Mem.setShort(target, at, (0x80c0 | c >> 6 | (c & 0x3f) << 8).toShort)
            else if (size == 3) Mem.setInt(target, at, 0x8080e0 | c >> 12 | (c >> 6 & 0x3f) << 8 | (c & 0x3f) << 16)
            else {
              val code = Character.toCodePoint(c.toChar, next)
              Mem.setInt(
                target,
                at,
                0x808080f0 | code >> 18 | (code >> 12 & 0x3f) << 8 | (code >> 6 & 0x3f) << 16 | (code & 0x3f) << 24,
              )
              index += 1
            }
            index += 1
            at += size
          }
        }
      }
      start += index
    }
    nextCharacter = start
    nextPlace = at
  }

  /** Copies groups of 8 ASCII characters, and returns their number. */
  private def copyWords(from: Int, end: Int, target: Array[Byte], at: Int, limit: Int): Int = {
    val last  = Math.min(end, from + limit - at) - 8
    var index = from
    var word  = 1L
    while (index <= last && word != 0L) {
      word = Writer.pack(characters, index)
      if (word != 0L) {
        Mem.setLong(target, at + index - from, word)
        index += 8
      }
    }
    index - from
  }

}

private[json5s] object TextEncoder {

  final private val ChunkSize = 1024

  /** The number of bytes of the character `c`. Half of a pair has 3, and `next` can be the second half. */
  private def sizeOf(c: Char, next: Char): Int =
    if (c < 0x80) 1 else if (c < 0x800) 2 else if (Character.isSurrogatePair(c, next)) 4 else 3

}
