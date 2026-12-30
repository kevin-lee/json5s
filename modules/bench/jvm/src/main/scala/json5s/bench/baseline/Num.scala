package json5s.bench.baseline

import java.math.BigInteger

/** 128-bit powers of ten for p in [-343, 341]. Entry p is hi * 2^64 - lo, rounded up (R. Cox, "Floating-Point Printing and Parsing Can Be Simple And Fast", 2026). */
object Pow10 {
  final val Min = -343
  final val Max = 341

  /** hi at 2 * i, lo at 2 * i + 1, so one entry is on one cache line. */
  val table: Array[Long] = build()

  private def build(): Array[Long] = {
    val t   = new Array[Long]((Max - Min + 1) * 2)
    val two = BigInteger.valueOf(2)
    val ten = BigInteger.TEN
    val w64 = two.pow(64)
    var p   = Min
    while (p <= Max) {
      val pm =
        if (p >= 0) {
          val n  = ten.pow(p)
          val sh = 128 - n.bitLength
          if (sh >= 0) n.shiftLeft(sh)
          else {
            val qr = n.divideAndRemainder(two.pow(-sh))
            if (qr(1).signum == 0) qr(0) else qr(0).add(BigInteger.ONE)
          }
        } else {
          val d  = ten.pow(-p)
          val n  = two.pow(127 + d.bitLength)
          val qr = n.divideAndRemainder(d)
          if (qr(1).signum == 0) qr(0) else qr(0).add(BigInteger.ONE)
        }
      val qr = pm.divideAndRemainder(w64)
      val hi = if (qr(1).signum == 0) qr(0) else qr(0).add(BigInteger.ONE)
      if (hi.bitLength > 64 || pm.bitLength != 128) throw new IllegalStateException(s"entry $p")
      val lo = hi.multiply(w64).subtract(pm)
      val i  = (p - Min) * 2
      t(i) = hi.longValue
      t(i + 1) = lo.longValue
      p += 1
    }
    t
  }
}

object Num {

  /** floor(log2(10^p)) for |p| <= 350. */
  @inline final def log2Pow10(p: Int): Int = (p * 108853) >> 15

  /** floor(log10(2^e)) for |e| <= 1100. */
  @inline final def log10Pow2(e: Int): Int = (e * 78913) >> 18

  /** floor(log10(3/4 * 2^e)) for |e| <= 1100. */
  @inline final def log10ThreeQuartersPow2(e: Int): Int = (e * 631305 - 261663) >> 21

  @inline final def umulh(a: Long, b: Long): Long =
    Math.multiplyHigh(a, b) + ((a >> 63) & b) + ((b >> 63) & a)

  /** Unrounded scaling: floor(4v) with a sticky low bit, for v = x * 2^e * 10^p. The top bit of x is set. s = -(e + log2Pow10(p) + 3), 0 <= s < 64. */
  @inline final def uscale(x: Long, s: Int, hiP: Long, loP: Long): Long = {
    // both factors have the top bit set, so the unsigned high word is the signed one plus both factors
    val hi = Math.multiplyHigh(x, hiP) + x + hiP
    if ((hi & ((1L << s) - 1L)) != 0L) (hi >>> s) | 1L
    else uscaleExact(x, s, hiP, loP, hi)
  }

  private def uscaleExact(x: Long, s: Int, hiP: Long, loP: Long, hi0: Long): Long = {
    val mid  = x * hiP
    val mid2 = umulh(x, loP)
    val hi   = if (java.lang.Long.compareUnsigned(mid, mid2) < 0) hi0 - 1L else hi0
    (hi >>> s) | (if (java.lang.Long.compareUnsigned(mid - mid2, 1L) > 0) 1L else 0L)
  }

  @inline final def roundEven(u: Long): Long = (u + 1L + ((u >>> 2) & 1L)) >>> 2

  private val exactPow10: Array[Double] = Array.tabulate(23)(i => BigInteger.TEN.pow(i).doubleValue)

  /** The double nearest to d * 10^p. d is unsigned and holds at most 19 digits without loss. */
  final def toDouble(d: Long, p: Int): Double =
    if (d >= 0L && d <= 9007199254740992L && p >= -22 && p <= 22) {
      if (p < 0) d.toDouble / exactPow10(-p) else d.toDouble * exactPow10(p)
    } else toDoubleScaled(d, p)

  final def toDoubleScaled(d: Long, p: Int): Double =
    if (d == 0L || p < -342) 0.0d
    else if (p > 308) Double.PositiveInfinity
    else {
      val nlz = java.lang.Long.numberOfLeadingZeros(d)
      val lp  = log2Pow10(p)
      var e   = 53 - (64 - nlz) - lp
      if (e > 1074) e = 1074
      val s   = -(e - nlz + lp + 3)
      val i   = (p - Pow10.Min) << 1
      var u   = if (s > 63) 1L else uscale(d << nlz, s, Pow10.table(i), Pow10.table(i + 1))
      var m   = roundEven(u)
      if (m >= 0x20000000000000L) {
        u = (u >>> 1) | (u & 1L)
        m = roundEven(u)
        e -= 1
      }
      if (m < 0x10000000000000L) java.lang.Double.longBitsToDouble(m)
      else {
        val be = 1075 - e
        if (be >= 2047) Double.PositiveInfinity
        else java.lang.Double.longBitsToDouble((m & 0xfffffffffffffL) | (be.toLong << 52))
      }
    }

  // ---- digits in words

  @inline final def nonDigits(x: Long): Long = ((x + 0x7676767676767676L) | x) & Swar.High

  /** x holds 8 digit values 0-9, the most significant one in the lowest lane. */
  @inline final def parse8(x: Long): Long = {
    val a = (x * 2561L >>> 8) & 0x00ff00ff00ff00ffL
    val b = (a * 6553601L >>> 16) & 0x0000ffff0000ffffL
    b * 42949672960001L >>> 32
  }

  /** The 8 decimal digits of v < 10^8 as values 0-9, the most significant one in the lowest lane. */
  @inline final def digits8(v: Int): Long = {
    val hi = v / 10000
    val lo = v - hi * 10000
    val x  = hi.toLong | (lo.toLong << 32)
    val q  = ((x * 10486L) >>> 20) & 0x0000007f0000007fL
    val y  = q | ((x - q * 100L) << 16)
    val t  = ((y * 103L) >>> 10) & 0x000f000f000f000fL
    t | ((y - t * 10L) << 8)
  }

  final val Zeros = 0x3030303030303030L

  /** Writes v >= 0 and returns the new position. Needs 8 spare bytes after the last digit. */
  final def writePositiveInt(b: Array[Byte], p: Int, v: Int): Int =
    if (v < 100000000) {
      val d = digits8(v)
      val z = java.lang.Long.numberOfTrailingZeros(d | (1L << 56)) & 0x38
      Mem.setLong(b, p, (d | Zeros) >>> z)
      p + 8 - (z >> 3)
    } else {
      val hi = v / 100000000
      val lo = v - hi * 100000000
      val q  = writePositiveInt(b, p, hi)
      Mem.setLong(b, q, digits8(lo) | Zeros)
      q + 8
    }

  final def writeInt(b: Array[Byte], p: Int, v: Int): Int =
    if (v >= 0) writePositiveInt(b, p, v)
    else {
      b(p) = '-'
      if (v == Int.MinValue) writePositiveLong(b, p + 1, 2147483648L) else writePositiveInt(b, p + 1, -v)
    }

  final def writePositiveLong(b: Array[Byte], p: Int, v: Long): Int =
    if (v <= Int.MaxValue) writePositiveInt(b, p, v.toInt)
    else {
      val hi = v / 100000000L
      val lo = (v - hi * 100000000L).toInt
      val q  = writePositiveLong(b, p, hi)
      Mem.setLong(b, q, digits8(lo) | Zeros)
      q + 8
    }

  final def writeLong(b: Array[Byte], p: Int, v: Long): Int =
    if (v >= 0) writePositiveLong(b, p, v)
    else {
      b(p) = '-'
      if (v == Long.MinValue) {
        val q = writePositiveLong(b, p + 1, 92233720368L)
        Mem.setLong(b, q, digits8(54775808) | Zeros)
        q + 8
      } else writePositiveLong(b, p + 1, -v)
    }

  // ---- shortest double

  /** Writes a finite or non-finite double in the ECMAScript format. Needs 32 spare bytes. Non-finite values are JSON5 only. */
  final def writeDouble(b: Array[Byte], p0: Int, v: Double): Int = {
    val bits = java.lang.Double.doubleToRawLongBits(v)
    var p    = p0
    if (bits < 0) { b(p) = '-'; p += 1 }
    val be   = ((bits >>> 52) & 0x7ff).toInt
    val mb   = bits & 0xfffffffffffffL
    if (be == 0x7ff) writeNonFinite(b, if (mb != 0) p0 else p, mb != 0)
    else if ((bits << 1) == 0L) { b(p) = '0'; p + 1 }
    else {
      val iv = v.toLong
      if (iv.toDouble == v && iv >= -9007199254740992L && iv <= 9007199254740992L) writePositiveLong(b, p, Math.abs(iv))
      else {
        // at most 3 decimals: below 2^42 two neighbours are less than 0.001 apart, so r / 1000 is the only candidate
        val a = Math.abs(v)
        if (a < 4398046511104.0) {
          val r = (a * 1000.0 + 0.5).toLong
          if (r.toDouble / 1000.0 == a) return writeThousandths(b, p, r)
        }
        writeShortest(b, p, be, mb)
      }
    }
  }

  // three digits and their count without trailing zeros, for 0 to 999
  private val thousandths: Array[Int]                                = Array.tabulate(1000) { i =>
    val n = if (i % 100 == 0) 1 else if (i % 10 == 0) 2 else 3
    ('0' + i / 100) | ('0' + i / 10 % 10) << 8 | ('0' + i % 10) << 16 | n << 24
  }
  private def writeThousandths(b: Array[Byte], p: Int, r: Long): Int = {
    val ip = r / 1000L
    val t  = thousandths((r - ip * 1000L).toInt)
    val q  = writePositiveLong(b, p, ip)
    b(q) = '.'
    Mem.setInt(b, q + 1, t)
    q + 1 + (t >>> 24)
  }

  private def writeNonFinite(b: Array[Byte], p: Int, nan: Boolean): Int = {
    val s = if (nan) "NaN" else "Infinity"
    Mem.lowBytes(s, 0, s.length, b, p)
    p + s.length
  }

  private def writeShortest(b: Array[Byte], p: Int, be: Int, mb: Long): Int = {
    // value = m * 2^e with the top bit of (m << sh) set
    var m    = 0L
    var e    = 0
    if (be == 0) {
      val sh = java.lang.Long.numberOfLeadingZeros(mb) - 11
      m = mb
      e = -1074
      return shortestDigits(b, p, m << (sh + 11), e - (sh + 11), 1L << (sh + 10), 1L << (sh + 10), e, false, (m & 1L))
    } else {
      m = mb | 0x10000000000000L
      e = be - 1075
    }
    val pow2 = mb == 0L && be > 1
    shortestDigits(b, p, m << 11, e - 11, 1L << 10, if (pow2) 1L << 9 else 1L << 10, e, pow2, m & 1L)
  }

  /** x * 2^ex is the value with the top bit of x set. x + up and x - down are the ends of the rounding interval. */
  private def shortestDigits(
    b: Array[Byte],
    at: Int,
    x: Long,
    ex: Int,
    up: Long,
    down: Long,
    e: Int,
    pow2: Boolean,
    odd: Long
  ): Int = {
    val p    = -(if (pow2) log10ThreeQuartersPow2(e) else log10Pow2(e))
    val lp   = log2Pow10(p)
    val i    = (p - Pow10.Min) << 1
    val hiP  = Pow10.table(i)
    val loP  = Pow10.table(i + 1)
    // x + up can pass 2^64 only for the largest mantissa, and x - down can clear the top bit for a power of two
    val xu   = x + up
    val s    = -(ex + lp + 3)
    val umax = scaleAny(xu, ex, lp, hiP, loP)
    val umin = scaleAny(x - down, ex, lp, hiP, loP)
    val dmin = (umin + odd + 3L) >>> 2
    val dmax = (umax - odd) >>> 2
    val d10  = dmax / 10L
    if (d10 * 10L >= dmin) formatTrim(b, at, d10, 1 - p)
    else if (dmin == dmax) format(b, at, dmin, -p)
    else format(b, at, roundEven(uscale(x, s, hiP, loP)), -p)
  }

  @inline private def scaleAny(x: Long, ex: Int, lp: Int, hiP: Long, loP: Long): Long = {
    val z = java.lang.Long.numberOfLeadingZeros(x)
    uscale(x << z, -(ex - z + lp + 3), hiP, loP)
  }

  private def inverse5(n: Int): Long =
    BigInteger.valueOf(5).pow(n).modInverse(BigInteger.ONE.shiftLeft(64)).longValue
  private val Inv8                   = inverse5(8)
  private val Inv4                   = inverse5(4)
  private val Inv2                   = inverse5(2)
  private val Inv1                   = inverse5(1)
  private val Max8                   = java.lang.Long.divideUnsigned(-1L, 100000000L)
  private val Max4                   = java.lang.Long.divideUnsigned(-1L, 10000L)
  private val Max2                   = java.lang.Long.divideUnsigned(-1L, 100L)
  private val Max1                   = java.lang.Long.divideUnsigned(-1L, 10L)

  /** Removes trailing zeros: d is divisible by 10^n exactly when rotr(d * 5^-n mod 2^64, n) <= (2^64 - 1) / 10^n (Granlund and Montgomery, 1994). */
  private def formatTrim(b: Array[Byte], at: Int, d0: Long, e0: Int): Int = {
    var d = d0
    var e = e0
    var q = java.lang.Long.rotateRight(d * Inv8, 8)
    if (java.lang.Long.compareUnsigned(q, Max8) <= 0) { d = q; e += 8 }
    q = java.lang.Long.rotateRight(d * Inv4, 4)
    if (java.lang.Long.compareUnsigned(q, Max4) <= 0) { d = q; e += 4 }
    q = java.lang.Long.rotateRight(d * Inv2, 2)
    if (java.lang.Long.compareUnsigned(q, Max2) <= 0) { d = q; e += 2 }
    q = java.lang.Long.rotateRight(d * Inv1, 1)
    if (java.lang.Long.compareUnsigned(q, Max1) <= 0) { d = q; e += 1 }
    format(b, at, d, e)
  }

  @inline private def digitCount(d: Long): Int = {
    // d has 1 to 17 digits
    val a = ((64 - java.lang.Long.numberOfLeadingZeros(d)) * 1233) >> 12
    if (d >= longPow10(a)) a + 1 else a
  }

  val longPow10: Array[Long] = Array.tabulate(19)(i => BigInteger.TEN.pow(i).longValue)

  /** d * 10^e in the ECMAScript format. */
  private def format(b: Array[Byte], at: Int, d: Long, e: Int): Int = {
    val k = digitCount(d)
    val n = k + e // the point is after digit n
    if (e >= 0 && n <= 21) {
      var p = writePositiveLong(b, at, d)
      var i = e
      while (i > 0) { b(p) = '0'; p += 1; i -= 1 }
      p
    } else if (n > 0 && n <= 21) {
      // 1 to 16 fraction digits: the fraction becomes a left-aligned 16-digit number
      val f  = -e
      val pw = longPow10(f)
      val ip = d / pw
      val fr = (d - ip * pw) * longPow10(16 - f)
      val q  = writePositiveLong(b, at, ip)
      val h  = fr / 100000000L
      b(q) = '.'
      Mem.setLong(b, q + 1, digits8(h.toInt) | Zeros)
      if (f > 8) Mem.setLong(b, q + 9, digits8((fr - h * 100000000L).toInt) | Zeros)
      q + 1 + f
    } else if (n > -6 && n <= 0) {
      b(at) = '0'
      b(at + 1) = '.'
      var p = at + 2
      var i = n
      while (i < 0) { b(p) = '0'; p += 1; i += 1 }
      writePositiveLong(b, p, d)
    } else {
      var p = 0
      if (k == 1) { b(at) = ('0' + d.toInt).toByte; p = at + 1 }
      else {
        val _ = writePositiveLong(b, at + 1, d)
        b(at) = b(at + 1)
        b(at + 1) = '.'
        p = at + k + 1
      }
      b(p) = 'e'
      val x = n - 1
      if (x < 0) { b(p + 1) = '-'; writePositiveInt(b, p + 2, -x) }
      else { b(p + 1) = '+'; writePositiveInt(b, p + 2, x) }
    }
  }
}
