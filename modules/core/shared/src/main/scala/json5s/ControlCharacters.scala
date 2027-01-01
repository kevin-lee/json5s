package json5s

/** Error messages hold text from the document. A control character in it could start a new line in a log or change the
  * colors of a terminal.
  */
private[json5s] object ControlCharacters {

  /** `\u000a` for a line feed. U+2028 and U+2029 are line ends too. All other characters stay as they are. */
  def escape(c: Char): String =
    if (Character.isISOControl(c) || "\u2028\u2029".contains(c.toString)) "\\u%04x".format(c.toInt)
    else c.toString

  /** Escapes each control character in a text, except tabs. */
  def escapeAll(text: String): String =
    text.flatMap {
      case '\t' => "\t"
      case c => escape(c)
    }

}
