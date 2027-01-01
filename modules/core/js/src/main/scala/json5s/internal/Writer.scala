package json5s.internal

import scala.annotation.unused
import scala.scalajs.js

/** Writes one JSON or JSON5 text as a string of the JavaScript (JS) engine.
  *
  * It has the methods of the `Writer` for the JVM and Scala Native, and it gives the same text. That class writes bytes
  * into an array. A JS engine joins strings fast, so here each method joins one more piece. There is no array, so
  * [[reserve]] and the parameter `after` of [[writeText]] have no effect.
  *
  * '''Failures.''' A value without a text in the format throws a [[WriteFailure]], and a text that is too long does too.
  * The text is not complete then, and the writer is ready for the next [[start]].
  *
  * One writer can be used again and again.
  */
final private[json5s] class Writer {

  private var text = ""

  private var rules: Rules = Rules.json

  /** Starts a new text and forgets the old one, also after a failure. */
  def start(newRules: Rules): Unit = {
    rules = newRules
    text = ""
  }

  /** The text as UTF-8. */
  def toBytes: Array[Byte] = Utf8.encode(text)

  /** The text as a string. */
  def toText: String = text

  /** Does nothing. The writers for the other platforms need the number of bytes that follow. */
  def reserve(size: Int): Unit = ()

  @inline private def append(piece: String): Unit = {
    if (piece.length > Writer.MostCharacters - text.length) failTooLong(piece)
    text = text + piece
  }

  private def failTooLong(piece: String): Nothing =
    throw new WriteFailure(
      s"The text needs ${(text.length.toLong + piece.length).toString} characters, but at most ${Writer.MostCharacters.toString} are possible"
    )

  /** Writes a part of any length. It can have only ASCII characters, because the other platforms need that. */
  def writePart(part: String): Unit = append(part)

  def writeInt(value: Int): Unit = append(value.toString)

  def writeLong(value: Long): Unit = append(value.toString)

  /** The engine prints the format of ECMAScript. Only -0.0 differs: it is `-0` here, so that each double reads back as the
    * same double.
    *
    * In JSON, it throws a [[WriteFailure]] for `NaN` and the infinities.
    */
  def writeDouble(value: Double): Unit =
    if (value == 0.0) append(if (1.0 / value < 0.0) "-0" else "0")
    else if (value - value == 0.0 || (rules eq Rules.Json5)) append(value.toString)
    else throw new WriteFailure(s"${value.toString} is not a number of JSON")

  def writeBoolean(value: Boolean): Unit = append(if (value) "true" else "false")

  /** Writes the text of a string without its quotes.
    *
    * Half of a surrogate pair becomes an escape. In JSON5, U+2028 and U+2029 do too. It throws a [[WriteFailure]] for
    * `null`.
    */
  def writeText(value: String, @unused after: Int): Unit = {
    if (value eq null) throw new WriteFailure("null is not a string")
    if (if (value.length < Writer.LongText) Writer.hasSpecial(value) else Writer.special.test(value))
      writeSpecialText(value)
    else append(value)
  }

  /** The engine writes the escapes of JSON. It does not escape U+2028 and U+2029. */
  private def writeSpecialText(value: String): Unit = {
    val quoted =
      try js.JSON.stringify(value)
      catch {
        case _: js.JavaScriptException =>
          throw new WriteFailure(s"The text needs more than ${Writer.MostCharacters.toString} characters")
      }
    val text   = quoted.substring(1, quoted.length - 1)
    append(
      if (rules eq Rules.Json) text
      else Writer.replaceAll(Writer.replaceAll(text, "\u2028", "\\u2028"), "\u2029", "\\u2029")
    )
  }

}

private[json5s] object Writer {

  /** The length of the longest string of V8, 2^29 - 24. Other engines allow more, but then a text would fail only on some
    * of them.
    */
  final val MostCharacters = 536870888

  /** From this length on, a regular expression is faster than a loop. For 256 characters, it needs half of the time. */
  final private val LongText = 16

  /** Finds the characters of [[isSpecial]]. */
  private val special = new js.RegExp("[\"\\\\\\u0000-\\u001f\\ud800-\\udfff\\u2028\\u2029]")

  private def hasSpecial(text: String): Boolean = {
    val length = text.length
    var index  = 0
    while (index < length) {
      if (isSpecial(text.charAt(index).toInt)) return true
      index += 1
    }
    false
  }

  /** A character that can need an escape in JSON or JSON5. Half of a surrogate pair needs one, and a whole pair does not. */
  @inline private def isSpecial(c: Int): Boolean =
    if (c < 0x80) c < ' ' || c == '"' || c == '\\' else (c & 0xf800) == 0xd800 || (c | 1) == 0x2029

  private def replaceAll(text: String, character: String, escape: String): String =
    if (text.indexOf(character) < 0) text
    else text.asInstanceOf[js.Dynamic].split(character).join(escape).asInstanceOf[String]

}
