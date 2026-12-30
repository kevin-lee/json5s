package json5s.bench.baseline

import java.nio.charset.StandardCharsets.{ISO_8859_1, UTF_8}

final class ParseError(val at: Int, msg: String) extends RuntimeException(msg, null, false, false)

/** Prototype reader. Fast paths accept only compact strict JSON. Everything else goes to a cold method. */
final class Rd {
  private var buf: Array[Byte] = new Array[Byte](0)
  private var pos: Int         = 0
  private var end: Int         = 0
  private var lim: Int         = 0 // the last position that allows an 8-byte load
  private var json5: Boolean   = false
  private var own: Array[Byte] = new Array[Byte](2048)
  private var base: Int        = 0

  /** True only between key8 and the test that accepts the key: the key has no quotes, and the position is 2 bytes before it. */
  private var bare: Boolean        = false
  private var scratch: Array[Byte] = new Array[Byte](256)
  private var chars: Array[Char]   = new Array[Char](256)
  private var units: Array[Byte]   = Array.emptyByteArray

  def reset(b: Array[Byte], from: Int, to: Int, dialect5: Boolean): Unit = {
    bare = false
    // a private copy with 8 spare bytes before and 32 zero bytes after the text: no word load can leave the array, and the zero byte ends every scan
    val n = to - from
    if (own.length < n + 40) own = new Array[Byte](Math.max(n + 40, own.length * 2))
    System.arraycopy(b, from, own, 8, n)
    Mem.setLong(own, n + 8, 0L); Mem.setLong(own, n + 16, 0L); Mem.setLong(own, n + 24, 0L);
    Mem.setLong(own, n + 32, 0L)
    buf = own; pos = 8; end = n + 8; lim = n + 32; base = 8 - from; json5 = dialect5
  }
  def position: Int                                                      = pos - base

  def fail(msg: String): Nothing = throw new ParseError(pos - base, msg)

  // ---- constant tokens, for example ,"name":"

  /** Token of n <= 8 bytes. */
  def tok1(w: Long, mask: Long, n: Int): Boolean = {
    val p = pos
    if (p <= lim) {
      val x = (Mem.getLong(buf, p) ^ w) & mask
      if (x == 0L) { pos = p + n; true }
      // compact text and another key: no white space can explain the difference
      else if (buf(p + 1) == '"' && (x & (mask >>> 8)) != 0L) false
      else spaced1(w, mask, n)
    } else false
  }

  /** Token of 9 to 16 bytes: the first 8 and the last 8, which overlap. */
  def tok2(w0: Long, w1: Long, n: Int): Boolean = {
    val p = pos
    val b = buf
    if (p <= lim - n + 8) {
      val x = Mem.getLong(b, p) ^ w0
      if ((x | (Mem.getLong(b, p + n - 8) ^ w1)) == 0L) { pos = p + n; true }
      else if (x != 0L && (b(p + 1) == '"' || b(p) == '}')) false
      else spaced2(w0, w1, n)
    } else false
  }

  /** A key that is not in the compact form: a line feed and spaces or one space before the key, and one space after the colon.
    * When the key itself differs, the general loop takes over at once.
    */
  private def spaced2(w0: Long, w1: Long, n: Int): Boolean = {
    val b = buf
    val p = pos
    if (p >= lim - 16) false
    else {
      val s = if (b(p) == w0.toByte) p else gap(b, p)
      if (s >= lim - 16 || b(s) != w0.toByte) false
      else {
        val q = gap(b, s + 1) - 1
        val x = if (q <= lim - 16) Mem.getLong(b, q + n - 8) ^ w1 else -1L
        if (((Mem.getLong(b, q) ^ w0) & ~0xffL) == 0L && (x & 0x00ffffffffffffffL) == 0L) {
          val v = q + n
          if (x == 0L) { pos = if ((w1 >>> 56) == ':' && b(v) == ' ') v + 1 else v; true }
          else if (b(v - 1) == ' ' && b(v) == (w1 >>> 56).toByte) { pos = v + 1; true }
          else false
        } else false
      }
    }
  }

  private def spaced1(w: Long, mask: Long, n: Int): Boolean = {
    val b = buf
    val p = pos
    if (p >= lim - 16) false
    else {
      val s = if (b(p) == w.toByte) p else gap(b, p)
      if (s >= lim - 16 || b(s) != w.toByte) false
      else {
        val q    = gap(b, s + 1) - 1
        val last = (w >>> ((n - 1) << 3)).toByte
        val x    = if (q <= lim - 16) (Mem.getLong(b, q) ^ w) & mask & ~0xffL else -1L
        val v    = q + n
        if (x == 0L) { pos = if (last == ':' && b(v) == ' ') v + 1 else v; true }
        else if ((x & (mask >>> 8)) == 0L && b(v - 1) == ' ' && b(v) == last) { pos = v + 1; true }
        else false
      }
    }
  }

  /** The gap after a separator: nothing, one space, or a line feed and spaces. */
  @inline private def gap(b: Array[Byte], p: Int): Int = {
    val c = b(p)
    if (c > ' ') p else if (c == ' ') p + 1 else indent(b, p)
  }

  /** The position after a line feed and spaces, or p when no line feed is at p. Needs p <= lim. */
  @inline private def indent(b: Array[Byte], p: Int): Int = {
    val x = Mem.getLong(b, p) ^ 0x202020202020200aL
    if (x != 0L) p + (java.lang.Long.numberOfTrailingZeros(x) >>> 3) else indentLong(b, p + 8)
  }
  private def indentLong(b: Array[Byte], p0: Int): Int    = {
    var p = p0
    while (p <= lim) {
      val x = Mem.getLong(b, p) ^ 0x2020202020202020L
      if (x != 0L) return p + (java.lang.Long.numberOfTrailingZeros(x) >>> 3)
      p += 8
    }
    p
  }

  /** Skips the usual indentation (a line feed and spaces) in words, and other JSON white space byte by byte. */
  private def blank(p0: Int): Int = {
    val b = buf
    var p = p0
    if (p <= lim) {
      var x = Mem.getLong(b, p) ^ 0x202020202020200aL
      while (x == 0L && p <= lim - 8) { p += 8; x = Mem.getLong(b, p) ^ 0x2020202020202020L }
      p += java.lang.Long.numberOfTrailingZeros(x | (1L << 63)) >>> 3
    }
    while (p < end && { val c = b(p); c == ' ' || c == '\n' || c == '\r' || c == '\t' }) p += 1
    if (p < end) p else end - 1
  }

  def close(): Boolean               = {
    val p = pos
    if (p < end && buf(p) == '}') { pos = p + 1; true }
    else closeSpaced()
  }
  private def closeSpaced(): Boolean =
    if (pos >= end) false
    else if (pos <= lim - 8 && { val q = indent(buf, pos); buf(q) == '}' && { pos = q + 1; true } }) true
    else {
      val p = blank(pos)
      if (buf(p) == '}') { pos = p + 1; true }
      else false
    }

  // ---- white space and comments

  /** Moves to the first byte of the next token and returns it, or returns -1 at the end. */
  def ws(): Int = {
    val p = pos
    if (p < end) { val c = buf(p).toInt; if (c > ' ' && c != '/') c else wsCold() }
    else -1
  }

  private def wsCold(): Int = {
    val b = buf
    var p = pos
    while (true) {
      if (p >= end) { pos = p; return -1 }
      val c = b(p).toInt
      if (c == ' ' || c == '\n' || c == '\r' || c == '\t') {
        p += 1
        // indentation: 8 spaces per step
        if (p <= lim) {
          var w = Mem.getLong(b, p) ^ 0x2020202020202020L
          while (w == 0L && p <= lim - 8) { p += 8; w = Mem.getLong(b, p) ^ 0x2020202020202020L }
          if (w != 0L) p += java.lang.Long.numberOfTrailingZeros(w) >>> 3 else p += 8
        }
      } else if (c > ' ' && c != '/') { pos = p; return c }
      else if (json5) { pos = p; if (!skipJson5Space(c)) return c; p = pos }
      else { pos = p; return c }
    }
    -1
  }

  /** JSON5 only: comments, vertical tab, form feed, and the non-ASCII white space. */
  /** The next byte that can end a line comment: a line feed, a carriage return, or 0xe2, the first byte of U+2028 and U+2029. */
  private def lineEnd(from: Int): Int = {
    val b = buf
    var q = from
    while (q <= lim) {
      val w = Mem.getLong(b, q)
      val m =
        Swar.zero(w ^ 0x0a0a0a0a0a0a0a0aL) | Swar.zero(w ^ 0x0d0d0d0d0d0d0d0dL) | Swar.zero(w ^ 0xe2e2e2e2e2e2e2e2L)
      if (m != 0L) return Math.min(q + Swar.firstLane(m), end)
      q += 8
    }
    while (q < end && b(q) != '\n' && b(q) != '\r' && b(q) != 0xe2.toByte) q += 1
    Math.min(q, end)
  }
  private def star(from: Int): Int    = {
    val b = buf
    var q = from
    while (q <= lim) {
      val m = Swar.zero(Mem.getLong(b, q) ^ 0x2a2a2a2a2a2a2a2aL)
      if (m != 0L) return q + Swar.firstLane(m)
      q += 8
    }
    while (q < end && b(q) != '*') q += 1
    q
  }

  private def skipJson5Space(c: Int): Boolean = {
    val b = buf
    val p = pos
    if (c == '/') {
      if (p + 1 >= end) fail("unexpected end")
      if (b(p + 1) == '/') {
        var q = lineEnd(p + 2)
        while (q < end && b(q) != '\n' && b(q) != '\r' && !isLsPs(q)) q = lineEnd(q + 1)
        pos = q
        true
      } else if (b(p + 1) == '*') {
        var q = star(p + 2)
        while (q + 1 < end && b(q + 1) != '/') q = star(q + 1)
        if (q + 1 >= end) fail("unterminated comment")
        pos = q + 2
        true
      } else fail("unexpected /")
    } else if (c == 0x0b || c == 0x0c) { pos = p + 1; true }
    else if (c < 0) {
      val x = b(p) & 0xff
      val y = if (p + 1 < end) b(p + 1) & 0xff else 0
      val z = if (p + 2 < end) b(p + 2) & 0xff else 0
      val n =
        if (x == 0xc2 && y == 0xa0) 2
        else if (x == 0xef && y == 0xbb && z == 0xbf) 3
        else if (x == 0xe1 && y == 0x9a && z == 0x80) 3
        else if (x == 0xe2 && y == 0x80 && (z >= 0x80 && z <= 0x8a || z == 0xa8 || z == 0xa9 || z == 0xaf)) 3
        else if (x == 0xe2 && y == 0x81 && z == 0x9f) 3
        else if (x == 0xe3 && y == 0x80 && z == 0x80) 3
        else 0
      pos = p + n
      n > 0
    } else false
  }

  private def isLsPs(q: Int): Boolean =
    buf(q) == 0xe2.toByte && q + 2 < end && buf(q + 1) == 0x80.toByte && (buf(q + 2) == 0xa8.toByte || buf(
      q + 2
    ) == 0xa9.toByte)

  def expect(c: Char): Unit = if (ws() == c) pos += 1 else fail(s"expected $c")

  def endOfInput(): Unit = if (ws() != -1) fail("trailing content")

  // ---- objects, any order: one load per key. The position stays at the byte before the opening quote.

  /** The 8 bytes that start at the byte before the opening quote of the next key. Returns 0 after the closing brace, and 0x10000 for a key that needs the general path. */
  def key8(first: Boolean): Long               = {
    val w = Mem.getLong(buf, pos)
    if ((w & 0xffffL) == (if (first) 0x227bL else 0x222cL)) w
    else if ((w & 0xffL) == 0x7dL && !first) { pos += 1; 0L }
    else key8Spaced(first)
  }
  private def key8Spaced(first: Boolean): Long = {
    val b = buf
    val s = gap(b, pos)
    val c = b(s)
    if (c == '}' && !first) { pos = s + 1; 0L }
    else {
      val q = if (c == (if (first) '{' else ',')) gap(b, s + 1) else -1
      if (q > 0 && b(q) == '"') { pos = q - 1; Mem.getLong(b, q - 1) }
      else if (q > 0 && json5 && Rd.identStart(b(q).toInt)) bareAt(q)
      else if (!nextField(first)) 0L
      else if (json5 && Rd.identStart(b(pos).toInt)) bareAt(pos)
      else { pos -= 1; 0x10000L }
    }
  }

  private def bareAt(q: Int): Long = { bare = true; pos = q - 2; Mem.getLong(buf, q - 2) }

  /** A key without quotes, with its colon: n <= 8 bytes. Leaves the position at the value or at one of several spaces before it. */
  def bare1(k: Long, mask: Long, n: Int): Boolean =
    if (bare && ((Mem.getLong(buf, pos + 2) ^ k) & mask) == 0L) {
      bare = false; val v = pos + 2 + n; pos = if (buf(v) == ' ') v + 1 else v; true
    } else false
  def bare2(k0: Long, k1: Long, n: Int): Boolean  =
    if (bare && ((Mem.getLong(buf, pos + 2) ^ k0) | (Mem.getLong(buf, pos + n - 6) ^ k1)) == 0L) {
      bare = false; val v = pos + 2 + n; pos = if (buf(v) == ' ') v + 1 else v; true
    } else false

  /** A key token of n <= 8 bytes that ends with the first byte of the value. The separator is not compared again. */
  def is1(w: Long, k: Long, mask: Long, n: Int): Boolean = {
    val x = (w ^ k) & mask
    if (x == 0L) { pos += n; true }
    else (x & (mask >>> 8)) == 0L && spaceThen((k >>> ((n - 1) << 3)).toByte, n)
  }
  def is2(w: Long, k0: Long, k1: Long, n: Int): Boolean  = {
    val x = Mem.getLong(buf, pos + n - 8) ^ k1
    val y = (w ^ k0) >>> 8
    if ((x | y) == 0L) { pos += n; true }
    else ((x << 8) | y) == 0L && spaceThen((k1 >>> 56).toByte, n)
  }
  private def spaceThen(c: Byte, n: Int): Boolean        = {
    val v = pos + n
    if (buf(v - 1) == ' ' && buf(v) == c) { pos = v + 1; true }
    else false
  }

  /** The same for tokens that end with the colon. */
  def is1v(w: Long, k: Long, mask: Long, n: Int): Boolean =
    if (((w ^ k) & mask) == 0L) { val v = pos + n; pos = if (buf(v) == ' ') v + 1 else v; true }
    else false
  def is2v(w: Long, k0: Long, k1: Long, n: Int): Boolean  =
    if (((Mem.getLong(buf, pos + n - 8) ^ k1) | ((w ^ k0) >>> 8)) == 0L) {
      val v = pos + n; pos = if (buf(v) == ' ') v + 1 else v; true
    } else false

  def skipUnknown8(t: Keys): Boolean = { pos += (if (bare) 2 else 1); bare = false; skipUnknown(t) }

  /** The index that `skipUnknown` found. */
  var found: Int = -1

  /** Skips an unknown field and returns true, or returns false and leaves the position at the value of field `found`. */
  def skipUnknown(t: Keys): Boolean = {
    val i = keyLookup(t)
    if (i < 0) { skipValue(0); true }
    else { found = i; false }
  }

  @inline final def once(seen: Int, bit: Int): Int = if ((seen & bit) != 0) fail("duplicate key") else seen | bit

  /** The general loop: the index of the next field, -1 for an unknown key, -2 at the end of the object. */
  def next(t: Keys): Int = if (nextField(false)) keyLookup(t) else -2

  // ---- objects, general path

  /** Moves to the next key. Returns false after it consumed the closing brace. */
  def nextField(first: Boolean): Boolean = {
    if (first) {
      expect('{');
      if (ws() == '}') { pos += 1; false }
      else true
    } else {
      val c = ws()
      if (c == ',') {
        pos += 1
        if (ws() == '}') {
          if (json5) { pos += 1; false }
          else fail("trailing comma")
        } else true
      } else if (c == '}') { pos += 1; false }
      else fail("expected , or }")
    }
  }

  private def keyLookup(t: Keys): Int = {
    val c = ws()
    val i =
      if (c == '"') {
        val from = pos + 1
        val to   = simpleEnd(from)
        if (to >= 0) { pos = to + 1; t.find(buf, from, to) }
        else t.index(readString())
      } else if (c == '\'' && json5) t.index(readString())
      else if (json5) {
        val from = pos
        var p    = from
        while (p < end && Rd.identPart(buf(p) & 0xff)) p += 1
        pos = p
        val g    = if (p > from && !(buf(from) >= '0' && buf(from) <= '9')) t.find(buf, from, p) else -1
        if (g < 0) { pos = from; t.index(identifier()) }
        else g
      } else fail("expected a key")
    expect(':')
    i
  }

  /** The closing quote of a key of an ASCII key without escapes and control chars, or -1. */
  private def simpleEnd(from: Int): Int = {
    val b = buf
    var p = from
    while (p <= lim) {
      val m = Swar.special(Mem.getLong(b, p))
      if (m != 0L) { p += Swar.firstLane(m); return if (b(p) == '"') p else -1 }
      p += 8
    }
    -1
  }

  /** A JSON5 key without quotes: an ECMAScript 5.1 IdentifierName, with Unicode escapes. */
  private def identifier(): String = {
    val b    = buf
    val from = pos
    var p    = from
    while (p < end && Rd.identPart(b(p) & 0xff)) p += 1
    val raw  = new String(b, from, p - from, UTF_8)
    val sb   = new java.lang.StringBuilder(raw.length)
    var i    = 0
    while (i < raw.length) {
      var c  = raw.charAt(i)
      if (c == '\\') {
        if (i + 5 >= raw.length || raw.charAt(i + 1) != 'u') fail("bad escape in a key")
        var h = 0
        var k = 2
        while (k < 6) {
          val x = raw.charAt(i + k); val d = if (x > 'f') -1 else Character.digit(x, 16);
          if (d < 0) fail("bad escape in a key"); h = h << 4 | d; k += 1
        }
        c = h.toChar
        i += 5
      }
      val ok = c == '$' || c == '_' || (if (sb.length == 0) Rd.idStart(c) else Rd.idPart(c))
      if (!ok) fail("expected a key")
      sb.append(c)
      i += 1
    }
    if (sb.length == 0) fail("expected a key")
    pos = p
    sb.toString
  }

  def nullValue(): Boolean =
    if (ws() == 'n') { literal("null"); true }
    else false

  private def literal(s: String): Unit = {
    var i = 0
    while (i < s.length) { if (pos + i >= end || buf(pos + i) != s.charAt(i)) fail(s"expected $s"); i += 1 }
    pos += s.length
  }

  // ---- arrays

  /** After `[`: true when an element follows. */
  def firstElement(): Boolean = {
    val p = pos
    if (p <= lim - 8) {
      val c = buf(p)
      if (c == '"' || c == '{') return true
      if (c == '\n') { val q = indent(buf, p); val d = buf(q); if (d == '"' || d == '{') { pos = q; return true } }
    }
    if (ws() == ']') { pos += 1; false }
    else true
  }

  def nextElement(): Boolean = {
    val p = pos
    if (p < end && buf(p) == ',') { pos = p + 1; true }
    else if (p < end && buf(p) == ']') { pos = p + 1; false }
    else nextElementCold()
  }

  private def nextElementCold(): Boolean = {
    if (pos <= lim - 8) { val q = indent(buf, pos); if (buf(q) == ']') { pos = q + 1; return false } }
    val c = ws()
    if (c == ',') { pos += 1; true }
    else if (c == ']') { pos += 1; false }
    else fail("expected , or ]")
  }

  /** JSON5: `[1, 2, ]`. Called where a value must start. */
  def trailingCommaInArray(): Boolean =
    if (ws() == ']') {
      if (json5) { pos += 1; true }
      else fail("trailing comma")
    } else false

  def openArray(): Unit = expect('[')

  /** Called after a comma in an array. In a strict JSON document the next byte is a value, so only JSON5 pays for the look-ahead. */
  def closedByTrailingComma(): Boolean = json5 && trailingCommaInArray()

  /** A string element: the quote is tested here, white space and single quotes go to the general path. */
  def element(): String = {
    val p = pos
    if (p < end && buf(p) == '"') { pos = p + 1; str() }
    else if (p <= lim - 8 && { val q = gap(buf, p); buf(q) == '"' && { pos = q + 1; true } }) str()
    else readString()
  }

  // ---- strings

  def readString(): String = {
    val c = ws()
    if (c == '"') { pos += 1; str() }
    else if (c == '\'' && json5) { pos += 1; single() }
    else fail("expected a string")
  }

  /** The same as one shared copy for tier 2, larger than the inline limit. */
  def textShared(): String = {
    if (buf eq null)
      Pad.never(4000L, 4001L, 4002L, 4003L, 4004L, 4005L, 4006L, 4007L, 4008L, 4009L, 4010L, 4011L, 4012L, 4013L, 4014L,
        4015L, 4016L, 4017L, 4018L, 4019L, 4020L, 4021L, 4022L, 4023L, 4024L, 4025L, 4026L, 4027L, 4028L, 4029L, 4030L,
        4031L, 4032L, 4033L, 4034L, 4035L, 4036L, 4037L, 4038L, 4039L, 4040L, 4041L, 4042L, 4043L, 4044L, 4045L, 4046L,
        4047L, 4048L, 4049L)
    if (buf eq null)
      Pad.never(5000L, 5001L, 5002L, 5003L, 5004L, 5005L, 5006L, 5007L, 5008L, 5009L, 5010L, 5011L, 5012L, 5013L, 5014L,
        5015L, 5016L, 5017L, 5018L, 5019L, 5020L, 5021L, 5022L, 5023L, 5024L, 5025L, 5026L, 5027L, 5028L, 5029L, 5030L,
        5031L, 5032L, 5033L, 5034L, 5035L, 5036L, 5037L, 5038L, 5039L, 5040L, 5041L, 5042L, 5043L, 5044L, 5045L, 5046L,
        5047L, 5048L, 5049L)
    val c = ws()
    if (c == '\'' && json5) { pos += 1; single() }
    else if (c == '"') { pos += 1; str() }
    else fail("expected a string")
  }

  /** The text after an opening single quote. */
  private def single(): String = {
    val b    = buf
    val from = pos
    var p    = from
    while (p <= lim) {
      val m = Swar.specialSingle(Mem.getLong(b, p))
      if (m != 0L) {
        p += Swar.firstLane(m)
        if (b(p) == '\'') { pos = p + 1; return new String(b, from, p - from, ISO_8859_1) }
        return quoted(from, '\'')
      }
      p += 8
    }
    quoted(from, '\'')
  }

  /** The text after an opening double quote. */
  def str(): String = strLoop()

  /** One shared copy of the string code for tier 2. It is larger than the inline limit of HotSpot, so it stays a real call and the loop stays small. */
  def strShared(): String = {
    if (buf eq null)
      Pad.never(3000L, 3001L, 3002L, 3003L, 3004L, 3005L, 3006L, 3007L, 3008L, 3009L, 3010L, 3011L, 3012L, 3013L, 3014L,
        3015L, 3016L, 3017L, 3018L, 3019L, 3020L, 3021L, 3022L, 3023L, 3024L, 3025L, 3026L, 3027L, 3028L, 3029L, 3030L,
        3031L, 3032L, 3033L, 3034L, 3035L, 3036L, 3037L, 3038L, 3039L, 3040L, 3041L, 3042L, 3043L, 3044L, 3045L, 3046L,
        3047L, 3048L, 3049L)
    if (buf eq null)
      Pad.never(6000L, 6001L, 6002L, 6003L, 6004L, 6005L, 6006L, 6007L, 6008L, 6009L, 6010L, 6011L, 6012L, 6013L, 6014L,
        6015L, 6016L, 6017L, 6018L, 6019L, 6020L, 6021L, 6022L, 6023L, 6024L, 6025L, 6026L, 6027L, 6028L, 6029L, 6030L,
        6031L, 6032L, 6033L, 6034L, 6035L, 6036L, 6037L, 6038L, 6039L, 6040L, 6041L, 6042L, 6043L, 6044L, 6045L, 6046L,
        6047L, 6048L, 6049L)
    val b    = buf
    val from = pos
    var p    = from
    while (p <= lim) {
      val m = Swar.special(Mem.getLong(b, p))
      if (m != 0L) {
        p += Swar.firstLane(m)
        val c = b(p)
        if (c == '"') { pos = p + 1; return new String(b, from, p - from, ISO_8859_1) }
        return if (c < 0) { if (Wr.Open) strWideOpen(from, p) else strWide(from, p) }
        else strCold(from, p)
      }
      p += 8
    }
    strCold(from, p)
  }

  private def strLoop(): String = {
    val b    = buf
    val from = pos
    var p    = from
    while (p <= lim) {
      val m = Swar.special(Mem.getLong(b, p))
      if (m != 0L) {
        p += Swar.firstLane(m)
        val c = b(p)
        if (c == '"') {
          pos = p + 1;
          return if (Wr.Open && p > from) Mem.latin1(b, from, p) else new String(b, from, p - from, ISO_8859_1)
        }
        return if (c < 0) { if (Wr.Open) strWideOpen(from, p) else strWide(from, p) }
        else strCold(from, p)
      }
      p += 8
    }
    strTail(from, p)
  }

  /** Fewer than 8 bytes are left: load the last word of the input and shift out the bytes before p. The zero fill counts as a control char. */
  private def strTail(from: Int, p0: Int): String = {
    val b = buf
    if (lim < 0 || p0 >= end) strCold(from, p0)
    else {
      val m = Swar.special(Mem.getLong(b, lim) >>> ((p0 - lim) << 3))
      val p = p0 + Swar.firstLane(m)
      if (p < end && b(p) == '"') { pos = p + 1; new String(b, from, p - from, ISO_8859_1) }
      else strCold(from, p0)
    }
  }

  /** ASCII up to `at`, then a non-ASCII byte. Goes to the general path for escapes, 4-byte characters, malformed input and the end of the buffer. */
  private def strWide(from: Int, at: Int): String     = {
    val b  = buf
    var o  = at - from
    if (chars.length < end - from) growChars(Math.min(end - from, Math.max(1024, o * 2 + 64)))
    var cs = chars
    var i  = 0
    while (i < o) { cs(i) = b(from + i).toChar; i += 1 }
    var p  = at
    while (p <= lim) {
      if (o + 8 > cs.length) { growChars(cs.length * 2); cs = chars }
      val w = Mem.getLong(b, p)
      if ((w & 0xc0c0f0c0c0f0L) == 0x8080e08080e0L) {
        val x = ((w & 0x0fL) << 12 | (w >>> 8 & 0x3fL) << 6 | w >>> 16 & 0x3fL).toInt
        val y = ((w >>> 24 & 0x0fL) << 12 | (w >>> 32 & 0x3fL) << 6 | w >>> 40 & 0x3fL).toInt
        if (x < 0x800 || (x & 0xf800) == 0xd800 || y < 0x800 || (y & 0xf800) == 0xd800) return strCold(from, p)
        cs(o) = x.toChar
        cs(o + 1) = y.toChar
        o += 2
        p += 6
      } else if ((w & 0xc0c0f0L) == 0x8080e0L) {
        val x = ((w & 0x0fL) << 12 | (w >>> 8 & 0x3fL) << 6 | w >>> 16 & 0x3fL).toInt
        if (x < 0x800 || (x & 0xf800) == 0xd800) return strCold(from, p)
        cs(o) = x.toChar
        o += 1
        p += 3
      } else {
        // an ASCII run: store 8 lanes, keep the clean ones
        val m = Swar.special(w)
        val n = if (m == 0L) 8 else Swar.firstLane(m)
        cs(o) = (w & 0xffL).toChar
        if (n > 1) {
          cs(o + 1) = (w >>> 8 & 0xffL).toChar
          if (n > 2) {
            cs(o + 2) = (w >>> 16 & 0xffL).toChar; cs(o + 3) = (w >>> 24 & 0xffL).toChar;
            cs(o + 4) = (w >>> 32 & 0xffL).toChar
            cs(o + 5) = (w >>> 40 & 0xffL).toChar; cs(o + 6) = (w >>> 48 & 0xffL).toChar;
            cs(o + 7) = (w >>> 56 & 0xffL).toChar
          }
        }
        o += n
        p += n
        if (n == 0 || (n < 8 && b(p) == '"')) {
          val c = b(p)
          if (c == '"') { pos = p + 1; return if (Wr.Open) Mem.utf16(cs, o) else new String(cs, 0, o) }
          else if ((c & 0xe0) == 0xc0 && (b(p + 1) & 0xc0) == 0x80 && (c & 0x1e) != 0) {
            cs(o) = ((c & 0x1f) << 6 | b(p + 1) & 0x3f).toChar; o += 1; p += 2
          } else return strCold(from, p)
        }
      }
    }
    strCold(from, p)
  }
  private def strWideOpen(from: Int, at: Int): String = {
    val b   = buf
    var o   = at - from
    if (units.length < 1024) units = new Array[Byte](1024)
    var us  = units // UTF-16, little-endian, the layout of a String on this machine
    var acc = 0
    var i   = 0
    if (us.length < o * 2 + 64) { us = new Array[Byte](o * 4 + 64); units = us }
    while (i < o) { Mem.setShort(us, i << 1, b(from + i).toShort); i += 1 }
    var p   = at
    while (p <= lim) {
      if (o * 2 + 16 > us.length) { us = java.util.Arrays.copyOf(us, us.length * 2); units = us }
      val w = Mem.getLong(b, p)
      if ((w & 0xc0c0f0c0c0f0L) == 0x8080e08080e0L) {
        val x = ((w & 0x0fL) << 12 | (w >>> 8 & 0x3fL) << 6 | w >>> 16 & 0x3fL).toInt
        val y = ((w >>> 24 & 0x0fL) << 12 | (w >>> 32 & 0x3fL) << 6 | w >>> 40 & 0x3fL).toInt
        if (x < 0x800 || (x & 0xf800) == 0xd800 || y < 0x800 || (y & 0xf800) == 0xd800) return strCold(from, p)
        Mem.setInt(us, o << 1, x | y << 16)
        acc |= x
        o += 2
        p += 6
      } else if ((w & 0xc0c0f0L) == 0x8080e0L) {
        val x = ((w & 0x0fL) << 12 | (w >>> 8 & 0x3fL) << 6 | w >>> 16 & 0x3fL).toInt
        if (x < 0x800 || (x & 0xf800) == 0xd800) return strCold(from, p)
        Mem.setShort(us, o << 1, x.toShort)
        acc |= x
        o += 1
        p += 3
      } else {
        // an ASCII run: store 8 lanes, keep the clean ones
        val m  = Swar.special(w)
        val n  = if (m == 0L) 8 else Swar.firstLane(m)
        // 8 bytes become 8 chars: two words, each byte in its own 16-bit lane
        val l  = w & 0xffffffffL
        val h  = w >>> 32
        val l1 = (l | l << 16) & 0x0000ffff0000ffffL
        val h1 = (h | h << 16) & 0x0000ffff0000ffffL
        Mem.setLong(us, o << 1, (l1 | l1 << 8) & 0x00ff00ff00ff00ffL)
        Mem.setLong(us, (o << 1) + 8, (h1 | h1 << 8) & 0x00ff00ff00ff00ffL)
        o += n
        p += n
        if (n == 0 || (n < 8 && b(p) == '"')) {
          val c = b(p)
          if (c == '"') {
            pos = p + 1; return if (acc >= 0x100) Mem.units(us, o << 1) else new String(b, from, p - from, UTF_8)
          } else if ((c & 0xe0) == 0xc0 && (b(p + 1) & 0xc0) == 0x80 && (c & 0x1e) != 0) {
            val x = (c & 0x1f) << 6 | b(p + 1) & 0x3f; Mem.setShort(us, o << 1, x.toShort); acc |= x; o += 1; p += 2
          } else return strCold(from, p)
        }
      }
    }
    strCold(from, p)
  }
  private def growChars(n: Int): Unit = chars = java.util.Arrays.copyOf(chars, Math.max(n, chars.length))

  private def strCold(from: Int, at: Int): String = {
    val b     = buf
    var p     = at
    var ascii = false
    // non-ASCII text without escapes: scan for the end only, then decode in one call
    while (p < end) {
      if (p <= lim) {
        val w = Mem.getLong(b, p)
        if ((w & Swar.High) != 0L) ascii = false
        val m = Swar.specialAscii(w)
        if (m == 0L) p += 8
        else {
          p += Swar.firstLane(m)
          val c = b(p)
          if (c == '"') { pos = p + 1; return finish(b, from, p, ascii) }
          else if (c == '\\') return quoted(from, '"')
          else if (json5 && c != '\n' && c != '\r') p += 1
          else { pos = p; fail("control character in a string") }
        }
      } else {
        val c = b(p)
        if (c < 0) { ascii = false; p += 1 }
        else if (c == '"') { pos = p + 1; return finish(b, from, p, ascii) }
        else if (c == '\\') return quoted(from, '"')
        else if (c >= ' ' || (json5 && c != '\n' && c != '\r')) p += 1
        else { pos = p; fail("control character in a string") }
      }
    }
    pos = p
    fail("unterminated string")
  }

  private def finish(b: Array[Byte], from: Int, to: Int, ascii: Boolean): String =
    if (ascii) new String(b, from, to - from, ISO_8859_1)
    else {
      val s = new String(b, from, to - from, UTF_8)
      // the decoder replaces malformed input with U+FFFD, so only a string that holds U+FFFD needs a check
      if (
        s.indexOf('\uFFFD') >= 0 && !java
          .util
          .Arrays
          .equals(s.getBytes(UTF_8), java.util.Arrays.copyOfRange(b, from, to))
      ) fail("malformed UTF-8")
      s
    }

  /** Text with escapes, or in single quotes: copies clean runs to the scratch buffer. */
  private def quoted(from: Int, q: Char): String = {
    val b     = buf
    var p     = from
    var o     = 0
    var run   = from
    var ascii = true
    var sur   = false
    while (true) {
      // word steps while there is nothing to do
      var go = true
      while (go && p <= lim) {
        val w = Mem.getLong(b, p)
        val x = w & 0x7f7f7f7f7f7f7f7fL
        val m = (Swar.specialAscii(w) | (~((x ^ 0x2727272727272727L) + 0x7f7f7f7f7f7f7f7fL) & ~w & Swar.High))
        if ((w & Swar.High) != 0L) ascii = false
        if (m == 0L) p += 8 else { p += Swar.firstLane(m); go = false }
      }
      if (p >= end) { pos = p; fail("unterminated string") }
      val c  = b(p)
      if (c == q) {
        o = append(o, run, p)
        pos = p + 1
        return if (sur) fromSurrogates(o) else finish(scratch, 0, o, ascii)
      } else if (c == '\\') {
        o = append(o, run, p)
        if (p + 1 >= end) fail("unterminated string")
        val e = b(p + 1)
        p += 2
        val r = e.toInt match {
          case '"' => '"'.toInt
          case '\\' => '\\'.toInt
          case '/' => '/'.toInt
          case 'b' => 8
          case 'f' => 12
          case 'n' => 10
          case 'r' => 13
          case 't' => 9
          case 'u' => p += 4; hex(p - 4, 4)
          case _ =>
            if (!json5) { pos = p - 1; fail("bad escape") }
            else
              e.toInt match {
                case '\'' => '\''.toInt
                case 'v' => 11
                case '0' => if (p < end && b(p) >= '0' && b(p) <= '9') fail("digit after \\0") else 0
                case 'x' => p += 2; hex(p - 2, 2)
                case '\n' => -1
                case '\r' => if (p < end && b(p) == '\n') p += 1; -1
                case x if x >= '1' && x <= '9' => fail("bad escape")
                case x if x < 0 =>
                  // line continuation with U+2028 or U+2029, or a non-ASCII character that stands for itself
                  p -= 1
                  if (isLsPs(p)) { p += 3; -1 }
                  else { ascii = false; -2 }
                case x => x
              }
        }
        if (r >= 0) {
          if (r < 0x80) { grow(o + 1); scratch(o) = r.toByte; o += 1 }
          else {
            ascii = false
            if (r >= 0xd800 && r < 0xe000) sur = true
            o = utf8(o, r)
          }
        }
        run = p
        if (r == -2) p += 1
      } else if (c < 0) { ascii = false; p += 1 }
      else if (c >= ' ' || (json5 && c != '\n' && c != '\r')) p += 1
      else { pos = p; fail("control character in a string") }
    }
    ""
  }

  private def grow(n: Int): Unit                      =
    if (n > scratch.length) scratch = java.util.Arrays.copyOf(scratch, Math.max(n, scratch.length * 2))
  private def append(o: Int, from: Int, to: Int): Int = {
    val n = to - from
    grow(o + n)
    System.arraycopy(buf, from, scratch, o, n)
    o + n
  }
  private def utf8(o: Int, c: Int): Int               = {
    grow(o + 3)
    if (c < 0x800) { scratch(o) = (0xc0 | c >> 6).toByte; scratch(o + 1) = (0x80 | c & 0x3f).toByte; o + 2 }
    else {
      scratch(o) = (0xe0 | c >> 12).toByte; scratch(o + 1) = (0x80 | c >> 6 & 0x3f).toByte;
      scratch(o + 2) = (0x80 | c & 0x3f).toByte; o + 3
    }
  }

  /** The scratch buffer holds 3-byte surrogates. Rebuild the chars one by one. */
  private def fromSurrogates(n: Int): String = {
    val sb = new java.lang.StringBuilder(n)
    var i  = 0
    while (i < n) {
      val c = scratch(i) & 0xff
      if (c < 0x80) { sb.append(c.toChar); i += 1 }
      else if (c < 0xe0) { sb.append(((c & 0x1f) << 6 | scratch(i + 1) & 0x3f).toChar); i += 2 }
      else if (c < 0xf0) {
        sb.append(((c & 0xf) << 12 | (scratch(i + 1) & 0x3f) << 6 | scratch(i + 2) & 0x3f).toChar); i += 3
      } else {
        sb.appendCodePoint(
          (c & 7) << 18 | (scratch(i + 1) & 0x3f) << 12 | (scratch(i + 2) & 0x3f) << 6 | scratch(i + 3) & 0x3f
        );
        i += 4
      }
    }
    sb.toString
  }
  private def hex(at: Int, n: Int): Int      = {
    if (at + n > end) fail("unterminated string")
    var r = 0
    var i = 0
    while (i < n) {
      val d = Character.digit(buf(at + i).toInt, 16); if (d < 0) { pos = at + i; fail("bad hex digit") };
      r = r << 4 | d; i += 1
    }
    r
  }

  // ---- numbers

  def int(): Int = {
    val v = long()
    if (v != v.toInt.toLong) fail("int overflow") else v.toInt
  }

  def long(): Long = {
    val b   = buf
    var p0  = pos
    if (p0 >= lim) return longCold()
    if (b(p0) == ' ') p0 += 1
    val neg = b(p0) == '-'
    val p   = if (neg) p0 + 1 else p0
    if (p > lim) return longCold()
    val x   = Mem.getLong(b, p) ^ Num.Zeros
    val m   = Num.nonDigits(x)
    if (m != 0L) {
      val k = java.lang.Long.numberOfTrailingZeros(m) & 0x38 // 8 * number of digits, 0 to 56
      val c = b(p + (k >>> 3))
      // no digits, a leading zero, or a fraction, an exponent, or a hex mark
      if (k == 0 || ((x & 0xffL) == 0L && k > 8) || Rd.numberTail(c & 0xff)) return longCold()
      pos = p + (k >>> 3)
      val v = Num.parse8(x << (64 - k))
      if (neg) -v else v
    } else longMany(p, neg, x)
  }

  private def longMany(p0: Int, neg: Boolean, x: Long): Long = {
    val b = buf
    if ((x & 0xffL) == 0L) return longCold()
    var v = Num.parse8(x)
    var p = p0 + 8
    var n = 8
    if (p <= lim) {
      val y = Mem.getLong(b, p) ^ Num.Zeros
      if (Num.nonDigits(y) == 0L) { v = v * 100000000L + Num.parse8(y); p += 8; n = 16 }
    }
    while (p < end && b(p) >= '0' && b(p) <= '9' && n < 18) { v = v * 10 + (b(p) - '0'); p += 1; n += 1 }
    if (p < end && (Rd.numberTail(b(p) & 0xff) || (b(p) >= '0' && b(p) <= '9'))) return longCold()
    pos = p
    if (neg) -v else v
  }

  /** Everything else: white space, 19 digits, the end of the buffer, and the JSON5 forms. */
  private def longCold(): Long = {
    var c   = ws()
    val b   = buf
    var neg = false
    if (c == '-' || (c == '+' && json5)) { neg = c == '-'; pos += 1; c = if (pos < end) b(pos).toInt else -1 }
    if (c == '0' && json5 && pos + 1 < end && (b(pos + 1) | 0x20) == 'x') {
      pos += 2
      val h = hexNumber()
      return if (neg) -h else h
    }
    if (c < '0' || c > '9') fail("expected a number")
    var p   = pos
    var v   = 0L // negative accumulator, so Long.MinValue fits
    val z   = c == '0'
    while (p < end && b(p) >= '0' && b(p) <= '9') {
      val d = b(p) - '0'
      if (v < -922337203685477580L || (v == -922337203685477580L && d > 8)) fail("long overflow")
      v = v * 10 - d
      p += 1
    }
    if (z && p - pos > 1) fail("leading zero")
    pos = p
    if (p < end && Rd.numberTail(b(p) & 0xff)) fail("not an integer")
    if (neg) v else if (v == Long.MinValue) fail("long overflow") else -v
  }

  private def hexNumber(): Long = {
    var p = pos
    var v = 0L
    while (p < end && Character.digit(buf(p).toInt, 16) >= 0) {
      if ((v >>> 59) != 0L) fail("hex overflow")
      v = v << 4 | Character.digit(buf(p).toInt, 16)
      p += 1
    }
    if (p == pos) fail("expected a hex digit")
    pos = p
    v
  }

  def double(): Double = {
    val b      = buf
    var p      = pos
    if (p > lim - 25) return doubleCold()
    if (b(p) == ' ') p += 1
    val neg    = b(p) == '-'
    if (neg) p += 1
    val start  = p
    var d      = 0L
    var c      = b(p) - '0'
    while (c >= 0 && c <= 9 && p - start < 19) { d = d * 10 + c; p += 1; c = b(p) - '0' }
    var digits = p - start
    if (digits == 0 || digits >= 19 || (digits > 1 && b(start) == '0')) return doubleCold()
    var e      = 0
    if (b(p) == '.') {
      p += 1
      val f = p
      var x = Mem.getLong(b, p) ^ Num.Zeros
      var m = Num.nonDigits(x)
      if (m == 0L && digits <= 10) {
        d = d * 100000000L + Num.parse8(x)
        p += 8
        digits += 8
        x = Mem.getLong(b, p) ^ Num.Zeros
        m = Num.nonDigits(x)
        if (m == 0L && digits <= 10) {
          d = d * 100000000L + Num.parse8(x)
          p += 8
          digits += 8
          x = Mem.getLong(b, p) ^ Num.Zeros
          m = Num.nonDigits(x)
        }
      }
      val k = if (m == 0L) 64 else java.lang.Long.numberOfTrailingZeros(m) & 0x38
      if (digits + (k >>> 3) > 18) return doubleCold()
      if (k > 0) {
        d = d * Num.longPow10(k >>> 3) + Num.parse8(x << (64 - k))
        p += k >>> 3
      }
      if (p == f) return doubleCold()
      e = f - p
    }
    val t      = b(p) | 0x20
    if (t == 'e' || t == 'x' || t == '.') return doubleCold()
    pos = p
    val v      = Num.toDouble(d, e)
    if (neg) -v else v
  }

  /** Exponents, many digits, the end of the buffer, white space, and the JSON5 forms. */
  private def doubleCold(): Double = {
    var c       = ws()
    val b       = buf
    val p0      = pos
    var p       = p0
    var neg     = false
    if (c == '-' || (c == '+' && json5)) { neg = c == '-'; p += 1; c = if (p < end) b(p).toInt else -1 }
    if (json5) {
      if (c == 'I') {
        pos = p; literal("Infinity"); return if (neg) Double.NegativeInfinity else Double.PositiveInfinity
      }
      if (c == 'N') { pos = p; literal("NaN"); return Double.NaN }
      if (c == '0' && p + 1 < end && (b(p + 1) | 0x20) == 'x') {
        pos = p + 2; val h = hexNumber().toDouble; return if (neg) -h else h
      }
    }
    val start   = p
    var d       = 0L
    var sig     = 0 // significant digits in d
    var e       = 0
    var dropped = false
    while (p < end && b(p) >= '0' && b(p) <= '9') {
      if (sig < 19) { d = d * 10 + (b(p) - '0'); if (d != 0L) sig += 1 }
      else { e += 1; if (b(p) != '0') dropped = true }
      p += 1
    }
    val ints    = p - start
    if (ints > 1 && b(start) == '0') { pos = start; fail("leading zero") }
    if (ints == 0 && !(json5 && p < end && b(p) == '.')) { pos = p; fail("expected a number") }
    if (p < end && b(p) == '.') {
      p += 1
      val f = p
      while (p < end && b(p) >= '0' && b(p) <= '9') {
        if (sig < 19) { d = d * 10 + (b(p) - '0'); e -= 1; if (d != 0L) sig += 1 }
        else if (b(p) != '0') dropped = true
        p += 1
      }
      if (p == f && (!json5 || ints == 0)) { pos = p; fail("expected a digit") }
    }
    if (p < end && (b(p) | 0x20) == 'e') {
      p += 1
      var en = false
      if (p < end && (b(p) == '+' || b(p) == '-')) { en = b(p) == '-'; p += 1 }
      val f  = p
      var x  = 0
      while (p < end && b(p) >= '0' && b(p) <= '9') { if (x < 100000) x = x * 10 + (b(p) - '0'); p += 1 }
      if (p == f) { pos = p; fail("expected a digit") }
      e += (if (en) -x else x)
    }
    pos = p
    val v       =
      if (!dropped) Num.toDouble(d, e)
      else {
        // more than 19 digits: exact when both neighbours round to the same double
        val lo = Num.toDouble(d, e)
        val hi = Num.toDouble(d + 1L, e)
        if (lo == hi) lo else java.lang.Double.parseDouble(new String(b, start, p - start, ISO_8859_1))
      }
    if (neg) -v else v
  }

  def boolean(): Boolean = {
    val p = pos
    if (p <= lim) {
      val w = Mem.getInt(buf, p)
      if (w == 0x65757274) { pos = p + 4; return true } // true
      if (w == 0x736c6166 && buf(p + 4) == 'e') { pos = p + 5; return false } // false
    }
    val c = ws()
    if (c == 't') { literal("true"); true }
    else if (c == 'f') { literal("false"); false }
    else fail("expected a boolean")
  }

  // ---- skipping

  def skipValue(depth: Int): Unit = {
    if (depth > 512) fail("too deep")
    ws() match {
      case '"' => pos += 1; skipString()
      case '\'' if json5 => pos += 1; val _ = quoted(pos, '\'')
      case '{' =>
        var more = nextField(true)
        while (more) {
          val c = ws()
          if (c == '"') { pos += 1; skipString() }
          else if (json5) {
            if (c == '\'') { val _ = readString() }
            else { val _ = identifier() }
          } else fail("expected a key")
          expect(':')
          skipValue(depth + 1)
          more = nextField(false)
        }
      case '[' =>
        pos += 1
        var more = firstElement()
        while (more) {
          skipValue(depth + 1); more = nextElement();
          if (more && ws() == ']') { val _ = trailingCommaInArray(); more = false }
        }
      case 't' => literal("true")
      case 'f' => literal("false")
      case 'n' => literal("null")
      case _ => val _ = doubleCold()
    }
  }

  /** Skips a string and checks it like a read: control characters, escapes, and the end. */
  private def skipString(): Unit = {
    val b = buf
    var p = pos
    while (p < end) {
      if (p <= lim) {
        val m = Swar.specialAscii(Mem.getLong(b, p))
        if (m == 0L) p += 8
        else {
          p += Swar.firstLane(m)
          if (b(p) == '"') { pos = p + 1; return }
          p = skipSpecial(p)
        }
      } else {
        val c = b(p)
        if (c == '"') { pos = p + 1; return }
        if (c == '\\' || (c >= 0 && c < ' ')) p = skipSpecial(p) else p += 1
      }
    }
    pos = p
    fail("unterminated string")
  }

  /** The position after an escape or a raw control character. */
  private def skipSpecial(p: Int): Int = {
    val b = buf
    if (b(p) != '\\') {
      if (json5 && b(p) != '\n' && b(p) != '\r') p + 1 else { pos = p; fail("control character in a string") }
    } else if (p + 1 >= end) { pos = p; fail("unterminated string") }
    else
      b(p + 1).toInt match {
        case '"' | '\\' | '/' | 'b' | 'f' | 'n' | 'r' | 't' => p + 2
        case 'u' => val _ = hex(p + 2, 4); p + 6
        case c =>
          if (!json5 || (c >= '1' && c <= '9')) { pos = p + 1; fail("bad escape") }
          else if (c == 'x') { val _ = hex(p + 2, 2); p + 4 }
          else if (c == '0' && p + 2 < end && b(p + 2) >= '0' && b(p + 2) <= '9') {
            pos = p + 1; fail("digit after \\0")
          } else p + 2
      }
  }
}

object Rd {

  // ECMAScript 5.1: letters are Lu, Ll, Lt, Lm, Lo and Nl. Later characters can also be Mn, Mc, Nd, Pc and the two joiners.
  def idStart(c: Char): Boolean     = Character.isLetter(c) || Character.getType(c) == Character.LETTER_NUMBER
  def idPart(c: Char): Boolean      = idStart(c) || (Character.getType(c) match {
    case Character.NON_SPACING_MARK | Character.COMBINING_SPACING_MARK | Character.DECIMAL_DIGIT_NUMBER |
         Character.CONNECTOR_PUNCTUATION =>
      true
    case _ => c == '\u200c' || c == '\u200d'
  })
  // bytes that make an integer something else: . e E x X and identifier starts
  private val tails: Array[Boolean] = Array.tabulate(256)(c => c == '.' || (c | 0x20) == 'e' || (c | 0x20) == 'x')
  @inline final def numberTail(c: Int): Boolean = tails(c)
  private val idents: Array[Boolean]            =
    Array.tabulate(256)(c =>
      c >= 'a' && c <= 'z' || c >= 'A' && c <= 'Z' || c >= '0' && c <= '9' || c == '$' || c == '_' || c == '\\' || c >= 0x80
    )
  @inline final def identPart(c: Int): Boolean  = idents(c)
  @inline final def identStart(c: Int): Boolean = c > '9' && idents(c) || c == '$'
}

/** Key table of one class for the general path. */
final class Keys(names: Array[String]) {
  private val n                                             = names.length
  private val bytes                                         = names.map(_.getBytes(UTF_8))
  private val bits                                          = 32 - Integer.numberOfLeadingZeros(n * 2)
  private val slots: Array[Int]                             = {
    val t = Array.fill(1 << bits)(-1)
    names.indices.foreach { i =>
      var h = hash(bytes(i), 0, bytes(i).length); while (t(h) >= 0) h = (h + 1) & (t.length - 1); t(h) = i
    }
    t
  }
  private def hash(b: Array[Byte], from: Int, to: Int): Int = {
    val len = to - from
    var w   = len.toLong
    if (len >= 8) w += Mem.getLong(b, from) * 0x9e3779b97f4a7c15L ^ Mem.getLong(b, to - 8)
    else { var i = from; while (i < to) { w = w << 8 ^ b(i); i += 1 } }
    ((w * 0x9e3779b97f4a7c15L) >>> (64 - bits)).toInt
  }

  /** The index of a key given as raw bytes, or -1. The full name is compared, so a crafted key cannot collide. */
  def find(b: Array[Byte], from: Int, to: Int): Int = {
    var h = hash(b, from, to)
    var i = slots(h)
    while (i >= 0 && !java.util.Arrays.equals(b, from, to, bytes(i), 0, bytes(i).length)) {
      h = (h + 1) & (slots.length - 1); i = slots(h)
    }
    i
  }
  private val byName                                = {
    val m = new java.util.HashMap[String, Integer]; names.indices.foreach(i => m.put(names(i), i)); m
  }
  def index(s: String): Int                         = { val i = byName.get(s); if (i == null) -1 else i.intValue }
}
