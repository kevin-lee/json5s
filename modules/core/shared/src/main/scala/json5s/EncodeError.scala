package json5s

/** Why and where the writer stopped. It is a value and not an exception.
  *
  * JSON has no text for `NaN` and infinity. In both formats, a `String` that is `null` is an error, and a text that does
  * not fit into an array or a string is one too.
  *
  * Only the library can construct this type or match on its fields, so a later version can add a field.
  *
  * @param message why the value has no text, for example `NaN is not a number of JSON`
  * @param path the field or the element that has the value
  */
final case class EncodeError private[json5s] (message: String, path: JsonPath) {

  override def toString: String = this.render
}
object EncodeError {

  private[json5s] def unapply(error: EncodeError): Some[EncodeError] = Some(error)

  implicit final class EncodeErrorOps(private val error: EncodeError) extends AnyVal {

    /** One line for a person: `NaN is not a number of JSON at $.items[1].unitPrice`. Control characters are escaped. */
    def render: String = s"${ControlCharacters.escapeAll(error.message)} at ${error.path.render}"
  }

}
