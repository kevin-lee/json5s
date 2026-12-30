package json5s.conformance

/** Whether the outcome fits the expectation. */
sealed trait Verdict
object Verdict {
  case object Pass extends Verdict
  case object Fail extends Verdict

  def pass: Verdict = Pass
  def fail: Verdict = Fail
}
