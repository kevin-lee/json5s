package json5s.conformance

import hedgehog.*
import hedgehog.runner.*

import java.nio.charset.StandardCharsets

object CorporaSpec extends Properties {

  override def tests: List[Test] = List(
    example("the JSON corpus has 318 cases, and 283 have a fixed expectation in JSON", testJsonCorpus),
    example("the JSON corpus has 283 fixed expectations in JSON5", testJsonCorpusInJson5),
    example("the JSON5 corpus has 228 checks with a fixed expectation", testJson5Corpus),
    example("each file of the corpora is a case", testAllFilesAreCases),
    example("the bytes of the JSON corpus are unchanged", testJsonBytes),
    example("the bytes of the JSON5 corpus are unchanged", testJson5Bytes),
    example("the two large files are complete", testLargeFiles),
    example("the line ends in new-lines are unchanged", testLineEnds),
    example("25 cases of the JSON corpus are not valid UTF-8", testMalformedUtf8),
    example("strict JSON rejects the .json file that holds a comment", testCommentInJsonFile),
    example("each name in validInJson5 is a file that strict JSON rejects", testValidInJson5),
  )

  final private case class Counts(accept: Int, reject: Int, open: Int)

  private def counts(cases: List[CorpusCase], mode: Mode): Counts = {
    val expectations = cases.map(_.expectation(mode))
    Counts(
      expectations.count { case Expectation.Accept => true; case Expectation.Reject | Expectation.Open => false },
      expectations.count { case Expectation.Reject => true; case Expectation.Accept | Expectation.Open => false },
      expectations.count { case Expectation.Open => true; case Expectation.Accept | Expectation.Reject => false },
    )
  }

  private def find(cases: List[CorpusCase], name: String): List[CorpusCase] =
    cases.map(corpusCase => corpusCase.name -> corpusCase).toMap.get(name).toList

  def testJsonCorpus: Result =
    counts(Corpora.json, Mode.json) ==== Counts(accept = 95, reject = 188, open = 35)

  /** 95 valid JSON files and the 36 files that only JSON5 allows. */
  def testJsonCorpusInJson5: Result =
    counts(Corpora.json, Mode.json5) ==== Counts(accept = 131, reject = 152, open = 35)

  /** 114 cases in two modes. */
  def testJson5Corpus: Result =
    Result.all(
      List(
        counts(Corpora.json5, Mode.json) ==== Counts(accept = 25, reject = 89, open = 0),
        counts(Corpora.json5, Mode.json5) ==== Counts(accept = 83, reject = 31, open = 0),
      )
    )

  def testAllFilesAreCases: Result =
    Result.all(
      List(
        Corpora.json.map(_.name) ==== JsonCorpusFiles.files.map(_.name),
        Corpora.json5.map(_.name) ==== Json5CorpusFiles.files.map(_.name),
      )
    )

  /** A different program computed the expected size and the expected hash from the original files. */
  private def sizeAndHash(cases: List[CorpusCase]): (Int, Int) = {
    val bytes = cases.toArray.flatMap(_.bytes)
    (bytes.length, java.util.Arrays.hashCode(bytes))
  }

  def testJsonBytes: Result =
    sizeAndHash(Corpora.json) ==== ((354024, 1111702385))

  def testJson5Bytes: Result =
    sizeAndHash(Corpora.json5) ==== ((7219, -1132287100))

  def testLargeFiles: Result =
    Result.all(
      List(
        find(Corpora.json, "n_structure_100000_opening_arrays.json").map(_.bytes.length) ==== List(100000),
        find(Corpora.json, "n_structure_open_array_object.json").map(_.bytes.length) ==== List(250001),
      )
    )

  def testLineEnds: Result = {
    def lineEnds(name: String): List[List[Int]] =
      find(Corpora.json5, s"new-lines/$name").map(_.bytes.toList.map(_.toInt).filter(List(10, 13).contains))

    Result.all(
      List(
        lineEnds("comment-cr.json5").map(_.distinct) ==== List(List(13)),
        lineEnds("comment-lf.json5").map(_.distinct) ==== List(List(10)),
        lineEnds("comment-crlf.json5").map(_.grouped(2).toList.distinct) ==== List(List(List(13, 10))),
      )
    )
  }

  def testMalformedUtf8: Result =
    Corpora.json.count { corpusCase =>
      val decoded = new String(corpusCase.bytes.toArray, StandardCharsets.UTF_8)
      !java.util.Arrays.equals(decoded.getBytes(StandardCharsets.UTF_8), corpusCase.bytes.toArray)
    } ==== 25

  def testCommentInJsonFile: Result =
    find(Corpora.json5, "comments/irregular-block-comment.json").map(corpusCase =>
      (corpusCase.json, corpusCase.json5)
    ) ==== List((Expectation.reject, Expectation.accept))

  def testValidInJson5: Result = {
    val rejectedInJson = JsonCorpusFiles.files.map(_.name).filter(_.startsWith("n_")).toSet
    Result.all(
      List(
        Corpora.validInJson5.size ==== 36,
        Corpora.validInJson5.diff(rejectedInJson) ==== Set.empty[String],
      )
    )
  }

}
