package json5s

/** The way from the start of a document to a value.
  *
  * @param steps the first step starts at the root of the document
  */
final case class JsonPath(steps: List[PathStep]) {

  override def toString: String = this.render
}
object JsonPath {

  /** The whole document. */
  val root: JsonPath = JsonPath(List.empty[PathStep])

  implicit final class JsonPathOps(private val path: JsonPath) extends AnyVal {

    /** `$.items[0].quantity`. A name that is not an identifier is in brackets: `$["unit price"]`. */
    def render: String = path.steps.map(_.render).mkString("$", "", "")
  }

}
