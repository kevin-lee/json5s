package json5s.conformance

/** What a parser did with one case. */
final case class CaseResult(name: String, mode: Mode, expectation: Expectation, outcome: Outcome)
object CaseResult {

  implicit final class CaseResultOps(private val result: CaseResult) extends AnyVal {

    def verdict: Verdict = (result.expectation, result.outcome) match {
      case (Expectation.Accept | Expectation.Open, Outcome.Accepted) => Verdict.pass
      case (Expectation.Reject | Expectation.Open, Outcome.Rejected(_)) => Verdict.pass
      case (Expectation.Reject, Outcome.Accepted) => Verdict.fail
      case (Expectation.Accept, Outcome.Rejected(_)) => Verdict.fail
      case (Expectation.Accept | Expectation.Reject | Expectation.Open, Outcome.Crashed(_)) => Verdict.fail
    }

    /** One line for a test report. */
    def render: String =
      s"${result.name} in ${result.mode.render}: expected ${result.expectation.render}, got ${result.outcome.render}"
  }

}
