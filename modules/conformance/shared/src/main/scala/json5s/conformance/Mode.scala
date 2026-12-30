package json5s.conformance

/** The rules that a parser follows. */
sealed trait Mode
object Mode {
  case object Json extends Mode
  case object Json5 extends Mode

  def json: Mode  = Json
  def json5: Mode = Json5

  implicit final class ModeOps(private val mode: Mode) extends AnyVal {
    def render: String = mode match {
      case Json => "JSON"
      case Json5 => "JSON5"
    }
  }

}
