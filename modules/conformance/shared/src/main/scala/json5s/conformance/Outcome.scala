package json5s.conformance

/** What a parser did. */
sealed trait Outcome
object Outcome {
  case object Accepted extends Outcome
  final case class Rejected(error: String) extends Outcome

  /** The parser threw an exception. */
  final case class Crashed(error: Throwable) extends Outcome

  def accepted: Outcome                  = Accepted
  def rejected(error: String): Outcome   = Rejected(error)
  def crashed(error: Throwable): Outcome = Crashed(error)

  implicit final class OutcomeOps(private val outcome: Outcome) extends AnyVal {
    def render: String = outcome match {
      case Accepted => "accepted"
      case Rejected(error) => s"rejected: $error"
      case Crashed(error) => s"crashed: ${error.toString}"
    }
  }

}
