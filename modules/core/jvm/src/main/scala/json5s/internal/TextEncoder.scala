package json5s.internal

import java.nio.{ByteBuffer, CharBuffer}
import java.nio.charset.StandardCharsets.UTF_8

/** Writes the characters of a string as UTF-8 into an array.
  *
  * Half of a surrogate pair has no form in UTF-8. Here it becomes the 3 bytes that its number would have, so that the
  * reader can keep it. `String.getBytes` would write a question mark without an error.
  *
  * The encoder of the Java library finds such a character in the same pass. It is as fast as `getBytes`, and it needs no
  * array for the result.
  */
final private[json5s] class TextEncoder {

  private val encoder    = UTF_8.newEncoder()
  private val characters = new Array[Char](TextEncoder.ChunkSize)
  private val chunk      = CharBuffer.wrap(characters)
  private var output     = ByteBuffer.wrap(new Array[Byte](0))

  /** The first character that [[encode]] did not write, and the place in the array after the last byte. */
  var nextCharacter = 0
  var nextPlace     = 0

  /** Writes the characters of `text` from [[nextCharacter]] on to `target` from [[nextPlace]] on. It stops at the end of
    * the text, or before the first character that does not fit before the place `limit`.
    */
  def encode(text: String, target: Array[Byte], limit: Int): Unit = {
    if (output.array ne target) output = ByteBuffer.wrap(target)
    val bytes  = output
    val length = text.length
    bytes.limit(limit)
    bytes.position(nextPlace)
    var start  = nextCharacter
    var isFull = false
    while (start < length && !isFull) {
      val count  = Math.min(length - start, TextEncoder.ChunkSize)
      text.getChars(start, start + count, characters, 0)
      chunk.limit(count)
      chunk.position(0)
      var isOpen = true
      while (isOpen) {
        // the first half of a pair at the end of a chunk stays there, and the next chunk starts with it
        val result = encoder.reset().encode(chunk, bytes, start + count == length)
        if (result.isMalformed && bytes.remaining >= 3) {
          val half = chunk.get()
          val _    =
            bytes.put((0xe0 | half >> 12).toByte).put((0x80 | half >> 6 & 0x3f).toByte).put((0x80 | half & 0x3f).toByte)
        } else {
          isOpen = false
          isFull = !result.isUnderflow
        }
      }
      start += chunk.position()
    }
    nextCharacter = start
    nextPlace = bytes.position()
  }

}

private[json5s] object TextEncoder {
  final private val ChunkSize = 1024
}
