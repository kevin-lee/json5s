package json5s.conformance

import hedgehog.*

/** Text for the log of a failed test. It is only ASCII, because the reporter of sbt stops with an exception at half of a
  * surrogate pair. Then nobody sees why the test failed.
  */
object Visible {

  def text(value: String): String =
    value.flatMap(c => if (c >= ' ' && c < '\u007f') c.toString else f"\\u${c.toInt}%04x")

  def bytes(value: Array[Byte]): String =
    value.map(byte => if (byte >= 0x20 && byte < 0x7f) byte.toChar.toString else f"\\x${byte & 0xff}%02x").mkString

  /** The same as `====` for values that can hold any text. */
  def same[A](actual: A, expected: A): Result =
    if ((actual ==== expected).success) Result.success
    else
      Result
        .failure
        .log("=== Not Equal ===")
        .log(s"actual:   ${text(String.valueOf(actual))}")
        .log(s"expected: ${text(String.valueOf(expected))}")

}
