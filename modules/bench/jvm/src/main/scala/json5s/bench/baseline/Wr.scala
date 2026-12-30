package json5s.bench.baseline

import java.nio.charset.StandardCharsets.UTF_8

/** Prototype writer. One capacity check per string covers the string and all fixed parts up to the next string. */
final class Wr {
  private var buf: Array[Byte] = new Array[Byte](4096)
  private var pos: Int         = 0

  def reset(): Unit         = pos = 0
  def result(): Array[Byte] = java.util.Arrays.copyOf(buf, pos)

  def ensure(n: Int): Unit       = if (buf.length - pos < n) grow(n)
  private def grow(n: Int): Unit = buf = java.util.Arrays.copyOf(buf, Math.max(buf.length * 2, pos + n))

  // ---- constant tokens: whole words are stored, pos moves by the real length

  def tok1(w: Long, n: Int): Unit            = { val p = pos; Mem.setLong(buf, p, w); pos = p + n }
  def tok2(w0: Long, w1: Long, n: Int): Unit = {
    val p = pos; val b = buf; Mem.setLong(b, p, w0); Mem.setLong(b, p + 8, w1); pos = p + n
  }
  def byte(c: Int): Unit                     = { val p = pos; buf(p) = c.toByte; pos = p + 1 }

  def int(v: Int): Unit         = pos = Num.writeInt(buf, pos, v)
  def long(v: Long): Unit       = pos = Num.writeLong(buf, pos, v)
  def double(v: Double): Unit   = pos = Num.writeDouble(buf, pos, v)
  def boolean(v: Boolean): Unit = {
    val p = pos
    if (v) { Mem.setInt(buf, p, 0x65757274); pos = p + 4 }
    else { Mem.setLong(buf, p, 0x65736c6166L); pos = p + 5 }
  }

  /** The text of a string without quotes. Reserves the text, `after` more bytes, and 16 bytes of slack for word stores. */
  def str(s: String, after: Int): Unit = if (Wr.Open) strOpen(s, after) else strShared(s, after)

  /** With the JVM flag: copies from the private array of the string. */
  private def strOpen(s: String, after: Int): Unit = {
    val n = s.length
    val p = pos
    if (buf.length - p < n + after + 16) grow(n + after + 16)
    val q = Wr.open(buf, p, s, n)
    if (q >= 0) pos = q else strCold(s, 0, after)
  }

  /** Public API only. Short text goes char by char. Longer text goes through getBytes, whose result is already the right UTF-8.
    * One shared copy, larger than the inline limit of HotSpot, so the generated writers stay small.
    */
  private def strShared(s: String, after: Int): Unit = {
    if (s eq null)
      Pad.never(7000L, 7001L, 7002L, 7003L, 7004L, 7005L, 7006L, 7007L, 7008L, 7009L, 7010L, 7011L, 7012L, 7013L, 7014L,
        7015L, 7016L, 7017L, 7018L, 7019L, 7020L, 7021L, 7022L, 7023L, 7024L, 7025L, 7026L, 7027L, 7028L, 7029L, 7030L,
        7031L, 7032L, 7033L, 7034L, 7035L, 7036L, 7037L, 7038L, 7039L, 7040L, 7041L, 7042L, 7043L, 7044L, 7045L, 7046L,
        7047L, 7048L, 7049L)
    if (s eq null)
      Pad.never(8000L, 8001L, 8002L, 8003L, 8004L, 8005L, 8006L, 8007L, 8008L, 8009L, 8010L, 8011L, 8012L, 8013L, 8014L,
        8015L, 8016L, 8017L, 8018L, 8019L, 8020L, 8021L, 8022L, 8023L, 8024L, 8025L, 8026L, 8027L, 8028L, 8029L, 8030L,
        8031L, 8032L, 8033L, 8034L, 8035L, 8036L, 8037L, 8038L, 8039L, 8040L, 8041L, 8042L, 8043L, 8044L, 8045L, 8046L,
        8047L, 8048L, 8049L)
    val n = s.length
    if (n < Wr.TempLimit) {
      if (buf.length - pos < n + after + 16) grow(n + after + 16)
      val b = buf
      val o = pos
      var i = 0
      while (i < n) {
        val c = s.charAt(i)
        if (c >= 0x20 && c < 0x80 && c != '"' && c != '\\') { b(o + i) = c.toByte; i += 1 }
        else { strCold(s, i, after); return }
      }
      pos = o + n
    } else {
      val t = s.getBytes(UTF_8)
      val m = t.length
      if (buf.length - pos < m + after + 16) grow(m + after + 16)
      val q = if (m == n) Wr.copyAscii(s, t, buf, pos, m) else Wr.copyUtf8(t, buf, pos, m)
      if (q >= 0) pos = q else strCold(s, 0, after)
    }
  }

  /** Escapes and non-ASCII text from char i on. */
  private def strCold(s: String, from: Int, after: Int): Unit = {
    val n = s.length
    val r = n + (n - from) * 5 + after + 16
    if (buf.length - pos < r) grow(r)
    val b = buf
    var p = pos + from
    var i = from
    while (i < n) {
      val c = s.charAt(i).toInt
      if (c < 0x80) {
        val e = Wr.escapes(c)
        if (e == 0) { b(p) = c.toByte; p += 1 }
        else if (e > 0) { b(p) = '\\'; b(p + 1) = e; p += 2 }
        else {
          b(p) = '\\'; b(p + 1) = 'u'; b(p + 2) = '0'; b(p + 3) = '0'; b(p + 4) = Wr.hex(c >> 4);
          b(p + 5) = Wr.hex(c & 15); p += 6
        }
      } else if (c < 0x800) { b(p) = (0xc0 | c >> 6).toByte; b(p + 1) = (0x80 | c & 0x3f).toByte; p += 2 }
      else if (c < 0xd800 || c > 0xdfff) {
        val d = if (i + 1 < n) s.charAt(i + 1).toInt else 0
        val x = 0x8080e0L | c >> 12 | (c >> 6 & 0x3f) << 8 | (c & 0x3f) << 16
        if (d >= 0x800 && (d < 0xd800 || d > 0xdfff)) {
          val y = 0x8080e0L | d >> 12 | (d >> 6 & 0x3f) << 8 | (d & 0x3f) << 16
          Mem.setLong(b, p, x | y << 24)
          p += 6
          i += 1
        } else { Mem.setInt(b, p, x.toInt); p += 3 }
      } else {
        i += 1
        if (c > 0xdbff || i >= n || !Character.isLowSurrogate(s.charAt(i)))
          throw new IllegalArgumentException("lone surrogate")
        val u = Character.toCodePoint(c.toChar, s.charAt(i))
        b(p) = (0xf0 | u >> 18).toByte; b(p + 1) = (0x80 | u >> 12 & 0x3f).toByte;
        b(p + 2) = (0x80 | u >> 6 & 0x3f).toByte; b(p + 3) = (0x80 | u & 0x3f).toByte
        p += 4
      }
      i += 1
    }
    pos = p
  }
}

object Wr {

  /** True when the JVM was started with --add-opens java.base/java.lang=ALL-UNNAMED. */
  final val Open: Boolean          = Mem.INTERNALS
  final val TempLimit: Int         = 12
  private val escapes: Array[Byte] = Array.tabulate(128) { c =>
    (c match {
      case '"' => '"'; case '\\' => '\\'; case 8 => 'b'; case 12 => 'f'; case 10 => 'n'; case 13 => 'r'; case 9 => 't';
      case x if x < 0x20 => 255; case _ => 0
    }).toByte
  }
  private def hex(d: Int): Byte    = "0123456789abcdef".charAt(d).toByte

  def open(b: Array[Byte], o: Int, s: String, n: Int): Int = {
    val v = Mem.value(s)
    if (v.length == n) copyWords(v, b, o, n) else -1
  }

  /** The bytes of a text of 8 or more characters, one byte per character. Stops at a quote, a backslash or a control char.
    * getBytes also writes a question mark for half of a surrogate pair, so each question mark is compared with the text.
    */
  def copyAscii(s: String, v: Array[Byte], b: Array[Byte], o: Int, n: Int): Int                 = {
    val e = n - 8
    var i = 0
    while (i < e) { if (!copy8(s, v, i, b, o)) return -1; i += 8 }
    if (copy8(s, v, e, b, o)) o + n else -1
  }
  @inline private def copy8(s: String, v: Array[Byte], i: Int, b: Array[Byte], o: Int): Boolean = {
    val w = Mem.getLong(v, i)
    Mem.setLong(b, o + i, w)
    Swar.specialAscii(w) == 0L && (Swar.zero(w ^ 0x3f3f3f3f3f3f3f3fL) == 0L || questions(s, v, i))
  }
  private def questions(s: String, v: Array[Byte], i: Int): Boolean                             = {
    var k = i
    while (k < i + 8) { if (v(k) == '?' && s.charAt(k) != '?') return false; k += 1 }
    true
  }

  /** The same for other text. It also stops at a question mark, because getBytes writes one for a half surrogate pair. */
  def copyUtf8(v: Array[Byte], b: Array[Byte], o: Int, n: Int): Int = {
    val e = n - 8
    var i = 0
    while (i < e) {
      val w = Mem.getLong(v, i); if ((Swar.specialAscii(w) | Swar.zero(w ^ 0x3f3f3f3f3f3f3f3fL)) != 0L) return -1;
      Mem.setLong(b, o + i, w); i += 8
    }
    val w = Mem.getLong(v, e)
    if ((Swar.specialAscii(w) | Swar.zero(w ^ 0x3f3f3f3f3f3f3f3fL)) != 0L) -1 else { Mem.setLong(b, o + e, w); o + n }
  }

  /** Copies and tests in one pass, 8 bytes per step. The last word overlaps. */
  private def copyWords(v: Array[Byte], b: Array[Byte], o: Int, n: Int): Int =
    if (n >= 8) {
      val e = n - 8
      var i = 0
      var m = 0L
      while (i < e) { val w = Mem.getLong(v, i); m |= Swar.special(w); Mem.setLong(b, o + i, w); i += 8 }
      val w = Mem.getLong(v, e)
      Mem.setLong(b, o + e, w)
      if ((m | Swar.special(w)) == 0L) o + n else -1
    } else {
      var i = 0
      while (i < n) {
        val c = v(i);
        if (c >= 0x20 && c != '"' && c != '\\') { b(o + i) = c; i += 1 }
        else return -1
      }
      o + n
    }

}
