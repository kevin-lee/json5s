package json5s.internal

import java.nio.charset.StandardCharsets.ISO_8859_1
import java.util.HashMap

/** Finds the number of a field from its name. A key and a name are the same only when all their characters are, so a key
  * that was made for it cannot pass as another one.
  *
  * '''Not stable.''' It is public only for generated code, as [[Reader]].
  *
  * @param names the names of the fields, without duplicates. The number of a field is its place in this array.
  */
final class Keys(names: Array[String]) {

  /** For the keys that do not come directly from the bytes of the input. */
  private val byName = {
    val map = new HashMap[String, Integer]
    names.indices.foreach { i =>
      val _ = map.put(names(i), Integer.valueOf(i))
    }
    map
  }

  /** The bytes of each name, with room for a load of 8 bytes at any of them. It is `null` for a name that is not ASCII,
    * because nobody looks for its bytes.
    */
  private val texts = names.map { name =>
    if (name.forall(_ < 0x80)) name.getBytes(ISO_8859_1) ++ new Array[Byte](8) else null
  }

  /** A hash table of the numbers. At least half of its places are free (-1). */
  private val shift = Integer.numberOfLeadingZeros(Math.max(1, names.length) * 2) + 32
  private val slots = {
    val table = Array.fill(1 << (64 - shift))(-1)
    texts.indices.foreach { i =>
      if (texts(i) != null) {
        var slot = hash(texts(i), 0, names(i).length)
        while (table(slot) >= 0) slot = (slot + 1) & (table.length - 1)
        table(slot) = i
      }
    }
    table
  }

  /** The number of the field with this name, or -1. */
  private[json5s] def find(name: String): Int = {
    val number = byName.get(name)
    if (number == null) -1 else number.intValue
  }

  /** The same for a name of ASCII characters in an array. A load of 8 bytes must be possible at each of them. */
  private[json5s] def find(bytes: Array[Byte], from: Int, until: Int): Int = {
    var slot   = hash(bytes, from, until)
    var number = slots(slot)
    while (number >= 0 && !isSame(number, bytes, from, until)) {
      slot = (slot + 1) & (slots.length - 1)
      number = slots(slot)
    }
    number
  }

  /** The length and the first and the last 8 bytes give the hash. */
  private def hash(bytes: Array[Byte], from: Int, until: Int): Int = {
    val length = until - from
    val first  = Mem.getLong(bytes, from)
    val word   =
      if (length < 8) first & Keys.lowest(length)
      else first * Keys.Multiplier ^ Mem.getLong(bytes, until - 8)
    ((word + length) * Keys.Multiplier >>> shift).toInt
  }

  private def isSame(number: Int, bytes: Array[Byte], from: Int, until: Int): Boolean = {
    val text   = texts(number)
    val length = until - from
    if (names(number).length != length) false
    else if (length < 8) ((Mem.getLong(text, 0) ^ Mem.getLong(bytes, from)) & Keys.lowest(length)) == 0L
    else {
      var i = 0
      while (i < length - 8 && Mem.getLong(text, i) == Mem.getLong(bytes, from + i)) i += 8
      // the last 8 bytes can overlap the 8 bytes before them
      i >= length - 8 && Mem.getLong(text, length - 8) == Mem.getLong(bytes, until - 8)
    }
  }

}

private[json5s] object Keys {

  /** An odd number with about as many ones as zeros: 2^64 divided by the golden ratio. */
  final private val Multiplier = 0x9e3779b97f4a7c15L

  /** Selects the lowest bytes of a word, at most 7. */
  @inline private def lowest(count: Int): Long = (1L << (count << 3)) - 1L

}
