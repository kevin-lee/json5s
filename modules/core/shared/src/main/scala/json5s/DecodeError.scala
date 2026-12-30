package json5s

/** Why and where the reader stopped. It is a value and not an exception.
  *
  * Only the library can construct this type or match on its fields, so a later version can add a field.
  *
  * @param message what the reader expected, for example `expected a number`
  * @param path the field or the element where the reader stopped
  * @param line the line, where the first line is 1
  * @param column the column in characters, where the first column is 1
  * @param position the position in the input, where the first position is 0. It counts bytes when the input is bytes, and
  *   characters when the input is a string.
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

  /** A short piece of the line with the error, unchanged.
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
      * Control characters from the document are escaped, except tabs.
      */
    def render: String =
      s"${error.message} at ${error.path.render} (line ${error.line.toString}, column ${error.column.toString})\n" +
        s"  ${visible(error.excerpt.before)}>>>${visible(error.excerpt.after)}"
  }

  private def visible(text: String): String =
    text.flatMap {
      case '\t' => "\t"
      case c => ControlCharacters.escape(c)
    }

}
