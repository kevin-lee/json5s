package json5s

/** One step of a [[JsonPath]]. */
sealed trait PathStep
object PathStep {

  /** A field of an object. The name is the key without quotes and escapes. */
  final case class Field(name: String) extends PathStep

  /** An element of an array. The first element has the index 0. */
  final case class Index(index: Int) extends PathStep

  def field(name: String): PathStep = Field(name)
  def index(index: Int): PathStep   = Index(index)

  implicit final class PathStepOps(private val step: PathStep) extends AnyVal {

    /** `.quantity`, `["unit price"]` or `[0]`. */
    def render: String = step match {
      case Field(name) if isIdentifier(name) => s".$name"
      case Field(name) => s"""["${escapeName(name)}"]"""
      case Index(index) => s"[${index.toString}]"
    }
  }

  /** Letters are the letters of all languages. JSON5 allows some more characters in a key without quotes, for example
    * combining marks. Such a name is in brackets, which is correct too.
    */
  private def isIdentifier(name: String): Boolean =
    name.headOption.exists(isIdentifierStart) && name.forall(c => isIdentifierStart(c) || Character.isDigit(c))

  private def isIdentifierStart(c: Char): Boolean = Character.isLetter(c) || "$_".contains(c.toString)

  private def escapeName(name: String): String =
    name.flatMap {
      case '"' => "\\\""
      case '\\' => "\\\\"
      case c => ControlCharacters.escape(c)
    }

}
