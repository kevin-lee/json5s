package json5s.conformance

/** What a parser must do with a case. */
sealed trait Expectation
object Expectation {
  case object Accept extends Expectation
  case object Reject extends Expectation

  /** The parser can accept or reject the case, but it must not throw an exception. */
  case object Open extends Expectation

  def accept: Expectation = Accept
  def reject: Expectation = Reject
  def open: Expectation   = Open

  implicit final class ExpectationOps(private val expectation: Expectation) extends AnyVal {
    def render: String = expectation match {
      case Accept => "accept"
      case Reject => "reject"
      case Open => "accept or reject"
    }
  }

}
