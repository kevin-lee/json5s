package json5s.bench.baseline

import scala.scalajs.js

final class ParseError(val at: Int, msg: String) extends RuntimeException(msg)

/** Prototype reader for JS: it works on the JS string, because the engine finds chars and cuts substrings natively. */
final class Rd {
  var s: String   = ""
  var pos: Int    = 0
  private var end = 0

  def reset(x: String): Unit          = { s = x; pos = 0; end = x.length }
  def fail(msg: String): Nothing      = throw new ParseError(pos, msg)
  @inline def adv(n: Int): Boolean    = { pos += n; true }
  @inline private def at(i: Int): Int =
    s.asInstanceOf[js.Dynamic].charCodeAt(i).asInstanceOf[Int] // NaN past the end compares false

  def close(): Boolean = if (at(pos) == '}') { pos += 1; true }
  else false

  /** The text after an opening quote. One loop finds the quote, escapes and control chars. */
  def str(): String = {
    val x    = s
    val from = pos
    var p    = from
    var c    = x.charAt(p).toInt
    while (c != '"') {
      if (c == '\\' || c < 32 || p >= end) fail("cold path")
      p += 1
      c = x.charAt(p).toInt
    }
    pos = p + 1
    x.asInstanceOf[js.Dynamic].substring(from, p).asInstanceOf[String]
  }

  /** Integers up to 2^53 as a JS number. */
  private def digits(): Double              = {
    val x = s
    var p = pos
    val f = p
    var v = 0.0
    var c = x.charAt(p) - '0'
    while (c >= 0 && c <= 9) { v = v * 10.0 + c; p += 1; c = x.charAt(p) - '0' }
    if (p == f || p - f > 15 || (p - f > 1 && x.charAt(f) == '0')) fail("cold path")
    pos = p
    v
  }
  def int(): Int                            = { val v = digits(); if (v > 2147483647.0) fail("int overflow"); v.toInt }
  def long(): Long                          = digits().toLong
  def double(): Double                      = {
    val from = pos
    val v    = digits()
    if (at(pos) == '.') {
      // up to 15 digits and a power of ten up to 10^22 are exact, so one division rounds correctly
      val x = s
      var p = pos + 1
      val f = p
      var m = v
      var c = x.charAt(p) - '0'
      while (c >= 0 && c <= 9) { m = m * 10.0 + c; p += 1; c = x.charAt(p) - '0' }
      pos = p
      if (p == f) fail("digit")
      if (p - from > 16 || (c | 0x20) == 0x35 /* e */ ) slowDouble(from) else m / Rd.pow10(p - f)
    } else if ((at(pos) | 0x20) == 'e') slowDouble(from)
    else v
  }
  private def slowDouble(from: Int): Double = {
    var p = pos
    while ({ val c = at(p); (c >= '0' && c <= '9') || (c | 0x20) == 'e' || c == '-' || c == '+' }) p += 1
    pos = p
    (+s.asInstanceOf[js.Dynamic].substring(from, p)).asInstanceOf[Double]
  }
  def boolean(): Boolean                    =
    if (at(pos) == 't' && at(pos + 1) == 'r' && at(pos + 2) == 'u' && at(pos + 3) == 'e') { pos += 4; true }
    else if (at(pos) == 'f' && at(pos + 1) == 'a' && at(pos + 2) == 'l' && at(pos + 3) == 's' && at(pos + 4) == 'e') {
      pos += 5; false
    } else fail("boolean")

  def firstElement(): Boolean = if (at(pos) == ']') { pos += 1; false }
  else true
  def nextElement(): Boolean  = {
    val c = at(pos);
    if (c == ',') { pos += 1; true }
    else if (c == ']') { pos += 1; false }
    else fail(", or ]")
  }
  def element(): String       = if (at(pos) == '"') { pos += 1; str() }
  else fail("string")
  def endOfInput(): Unit      = if (pos != end) fail("trailing content")
}
object Rd {
  val pow10: js.Array[Double] =
    js.Array(1.0, 1e1, 1e2, 1e3, 1e4, 1e5, 1e6, 1e7, 1e8, 1e9, 1e10, 1e11, 1e12, 1e13, 1e14, 1e15, 1e16)
}

/** Prototype writer for JS: plain string concatenation. */
object WrJs {
  def quote(s: String): String = {
    val n = s.length
    var i = 0
    while (i < n) {
      val c = s.charAt(i).toInt
      if (c == '"' || c == '\\' || c < 32 || (c & 0xf800) == 0xd800) return js.JSON.stringify(s)
      i += 1
    }
    "\"" + s + "\""
  }

  /** Double.toString is the engine's own shortest form on Scala.js. */
  @inline def num(d: Double): String = d.toString
}
