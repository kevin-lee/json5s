package json5s.conformance

import scala.collection.immutable.ArraySeq

/** One test document.
  *
  * @param name the path of the file in its corpus
  * @param bytes the content. Some documents are not valid UTF-8.
  * @param json what a parser for strict JSON must do
  * @param json5 what a parser for JSON5 must do
  */
final case class CorpusCase(name: String, bytes: ArraySeq[Byte], json: Expectation, json5: Expectation)
object CorpusCase {

  implicit final class CorpusCaseOps(private val corpusCase: CorpusCase) extends AnyVal {
    def expectation(mode: Mode): Expectation = mode match {
      case Mode.Json => corpusCase.json
      case Mode.Json5 => corpusCase.json5
    }
  }

}
