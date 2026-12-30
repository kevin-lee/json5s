package json5s.conformance

import scala.util.control.NonFatal

/** Runs the cases of a corpus against any parser. */
object Conformance {

  /** Returns one result for each case, in the order of the cases. Each call of the parser gets a new array. */
  def run(mode: Mode, cases: List[CorpusCase])(parser: Array[Byte] => Either[String, Unit]): List[CaseResult] =
    cases.map { corpusCase =>
      CaseResult(corpusCase.name, mode, corpusCase.expectation(mode), outcome(parser, corpusCase.bytes.toArray))
    }

  def failures(results: List[CaseResult]): List[CaseResult] =
    results.filter(_.verdict match {
      case Verdict.Fail => true
      case Verdict.Pass => false
    })

  private def outcome(parser: Array[Byte] => Either[String, Unit], bytes: Array[Byte]): Outcome =
    try parser(bytes).fold(Outcome.rejected, _ => Outcome.accepted)
    catch {
      case NonFatal(error) => Outcome.crashed(error)
      // `NonFatal` does not match a `StackOverflowError`, the usual error for a document with 100,000 open arrays.
      case error: VirtualMachineError => Outcome.crashed(error)
    }

}
