package json5s

/** Why and where the reader stopped. It is a value and not an exception.
  *
  * Only the library can construct this type or match on its fields, so a later version can add a field.
  *
  * @param message what the reader expected, for example `expected a number`. The function of an `emap` gives its own
  *   message, and it can have text from the document. Only `render` escapes the control characters in it.
  * @param path the field or the element where the reader stopped. Before a comma it is the one that just ended, and after
  *   a comma it is the next element, or the object until the next key is complete.
  * @param line the line, where the first line is 1. A line feed, a carriage return or both together end a line.
  * @param column the column, where the first column is 1. It counts characters as `String` does, so an emoji counts as 2.
  *   A malformed byte counts as 1.
  * @param position the position in the input, where the first position is 0. It counts bytes when the input is bytes, and
  *   characters as `String` does when the input is a string. For a part of an array, it is the index in the whole array.
  * @param excerpt a short piece of the document around the position
  */
final case class DecodeError private[json5s] (
  message: String,
  path: JsonPath,
  line: Int,
  column: Int,
  position: Int,
  excerpt: DecodeError.Excerpt,
) {

  override def toString: String = this.render
}
object DecodeError {

  /** A short piece of the line with the error, with at most 36 characters on each side. U+FFFD stands for a malformed
    * byte. All other characters are unchanged.
    *
    * @param before the text that ends at the error
    * @param after the text that starts at the error
    */
  final case class Excerpt(before: String, after: String)

  private[json5s] def unapply(error: DecodeError): Some[DecodeError] = Some(error)

  implicit final class DecodeErrorOps(private val error: DecodeError) extends AnyVal {

    /** Two lines for a person. `>>>` shows where the error is:
      *
      * {{{
      * expected a number at $.items[0].quantity (line 22, column 17)
      *         quantity: >>>'three',
      * }}}
      *
      * Control characters in the message and from the document are escaped, except tabs.
      */
    def render: String =
      s"${ControlCharacters.escapeAll(error.message)} at ${error.path.render} (line ${error.line.toString}, column ${error.column.toString})\n" +
        s"  ${ControlCharacters.escapeAll(error.excerpt.before)}>>>${ControlCharacters.escapeAll(error.excerpt.after)}"
  }

}
