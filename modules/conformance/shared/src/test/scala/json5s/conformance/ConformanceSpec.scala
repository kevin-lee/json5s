package json5s.conformance

import hedgehog.*
import hedgehog.runner.*

import java.nio.charset.StandardCharsets
import java.util.Arrays

object ConformanceSpec extends Properties {

  override def tests: List[Test] = List(
    example("run returns one result for each case, in the same order", testOneResultForEachCase),
    example("a parser that gives each expected result passes", testExpectedResults),
    example("a parser that accepts everything fails", testAcceptEverything),
    example("a parser that rejects everything fails", testRejectEverything),
    example("a parser that throws an exception fails each case, also an open one", testException),
    example("a parser that overflows the stack fails each case, also an open one", testStackOverflow),
    example("a parser that changes its input does not change the corpus", testChangedInput),
    example("the verdict of each expectation and outcome", testVerdicts),
    example("a rendered result names the case, the mode, the expectation and the outcome", testRender),
    property("a rejected case keeps the error of the parser", testErrorText),
  )

  private type Parser = Array[Byte] => Either[String, Unit]

  private val acceptAll: Parser = _ => Right(())
  private val rejectAll: Parser = _ => Left("rejected")

  private val allRuns: List[(Mode, List[CorpusCase])] = List(
    (Mode.json, Corpora.json),
    (Mode.json5, Corpora.json),
    (Mode.json, Corpora.json5),
    (Mode.json5, Corpora.json5),
  )

  private def failuresOfAllRuns(parser: Mode => Parser): List[Int] =
    allRuns.map { case (mode, cases) => Conformance.failures(Conformance.run(mode, cases)(parser(mode))).size }

  def testOneResultForEachCase: Result =
    Result.all(
      allRuns.map {
        case (mode, cases) =>
          Conformance.run(mode, cases)(acceptAll).map(result => (result.name, result.mode, result.expectation)) ====
            cases.map(corpusCase => (corpusCase.name, mode, corpusCase.expectation(mode)))
      }
    )

  /** The parser knows only the bytes. So this test also shows that no two cases contradict each other. */
  def testExpectedResults: Result = {
    def text(bytes: Array[Byte]): String = new String(bytes, StandardCharsets.ISO_8859_1)

    def rejected(mode: Mode): Set[String] =
      (Corpora.json ++ Corpora.json5)
        .filter(_.expectation(mode) match {
          case Expectation.Reject => true
          case Expectation.Accept | Expectation.Open => false
        })
        .map(corpusCase => text(corpusCase.bytes.toArray))
        .toSet

    val rejectedInJson  = rejected(Mode.json)
    val rejectedInJson5 = rejected(Mode.json5)

    failuresOfAllRuns {
      case Mode.Json => bytes => Either.cond(!rejectedInJson.contains(text(bytes)), (), "rejected")
      case Mode.Json5 => bytes => Either.cond(!rejectedInJson5.contains(text(bytes)), (), "rejected")
    } ==== List(0, 0, 0, 0)
  }

  def testAcceptEverything: Result =
    failuresOfAllRuns(_ => acceptAll) ==== List(188, 152, 89, 31)

  def testRejectEverything: Result =
    failuresOfAllRuns(_ => rejectAll) ==== List(95, 131, 25, 83)

  def testException: Result =
    failuresOfAllRuns(_ => _ => sys.error("broken parser")) ==== List(318, 318, 114, 114)

  /** `StackOverflowError` is not an `Exception`, but it is the usual result of a document with 100,000 open arrays. */
  @SuppressWarnings(Array("org.wartremover.warts.Throw"))
  def testStackOverflow: Result =
    failuresOfAllRuns(_ => _ => throw new StackOverflowError("too deep")) ==== // scalafix:ok DisableSyntax.throw
      List(318, 318, 114, 114)

  def testChangedInput: Result = {
    val before = Corpora.json5.map(_.bytes.toList)
    val _      = Conformance.run(Mode.json5, Corpora.json5) { bytes =>
      Arrays.fill(bytes, 0.toByte)
      Right(())
    }
    Corpora.json5.map(_.bytes.toList) ==== before
  }

  def testVerdicts: Result = {
    val outcomes = List(Outcome.accepted, Outcome.rejected("error"), Outcome.crashed(new RuntimeException("error")))

    def verdicts(expectation: Expectation): List[Verdict] =
      outcomes.map(outcome => CaseResult("name", Mode.json, expectation, outcome).verdict)

    Result.all(
      List(
        verdicts(Expectation.accept) ==== List(Verdict.pass, Verdict.fail, Verdict.fail),
        verdicts(Expectation.reject) ==== List(Verdict.fail, Verdict.pass, Verdict.fail),
        verdicts(Expectation.open) ==== List(Verdict.pass, Verdict.pass, Verdict.fail),
      )
    )
  }

  def testRender: Result =
    Result.all(
      List(
        CaseResult("y_null.json", Mode.json, Expectation.accept, Outcome.rejected("no value")).render ====
          "y_null.json in JSON: expected accept, got rejected: no value",
        CaseResult("n_comma.json", Mode.json5, Expectation.reject, Outcome.accepted).render ====
          "n_comma.json in JSON5: expected reject, got accepted",
        CaseResult(
          "i_big.json",
          Mode.json,
          Expectation.open,
          Outcome.crashed(new RuntimeException("broken"))
        ).render ====
          "i_big.json in JSON: expected accept or reject, got crashed: java.lang.RuntimeException: broken",
      )
    )

  def testErrorText: Property =
    for {
      error <- Gen.string(Gen.unicode, Range.linear(0, 20)).log("error")
    } yield {
      Conformance.run(Mode.json, Corpora.json5)(_ => Left(error)).map(_.outcome) ====
        List.fill(114)(Outcome.rejected(error))
    }

}
