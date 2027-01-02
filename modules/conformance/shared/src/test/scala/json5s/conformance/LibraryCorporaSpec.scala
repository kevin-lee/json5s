package json5s.conformance

import hedgehog.*
import hedgehog.runner.*
import json5s.*
import json5s.internal.Tree

/** Runs the library against the public corpora. */
object LibraryCorporaSpec extends Properties {

  override def tests: List[Test] = List(
    example("the 283 fixed cases of the JSON corpus pass in both modes, and no open case throws", testJsonCorpus),
    example("the 228 checks of the JSON5 corpus pass", testJson5Corpus),
    example("the default options reject only the documents with duplicate keys", testDefaultOptions),
    example("the results of the 35 open cases", testOpenCases),
    example("skipping and reading agree, except for malformed UTF-8", testSkipping),
    example("each valid JSON text gives the same value in both modes", testSameValue),
    example("all platforms give the same values and errors", testDigest),
  )

  private val modes: List[Mode] = List(Mode.json, Mode.json5)

  private val allCases: List[CorpusCase] = Corpora.json ++ Corpora.json5

  private def read(mode: Mode, options: ReadOptions, bytes: Array[Byte]): Either[DecodeError, Tree] =
    Library.decode(mode, options, bytes, Library.document(mode))

  private def failures(mode: Mode, cases: List[CorpusCase], options: ReadOptions): List[CaseResult] =
    Conformance.failures(
      Conformance.run(mode, cases)(bytes => read(mode, options, bytes).map(_ => ()).left.map(_.render))
    )

  private def testCorpus(cases: List[CorpusCase]): Result =
    Result.all(modes.map(mode => failures(mode, cases, Library.keepLast).map(_.render) ==== Nil))

  def testJsonCorpus: Result = testCorpus(Corpora.json)

  def testJson5Corpus: Result = testCorpus(Corpora.json5)

  def testDefaultOptions: Result = {
    def names(mode: Mode): List[String] = failures(mode, allCases, ReadOptions.json).map(_.name)
    val inBoth                          =
      List("y_object_duplicated_key.json", "y_object_duplicated_key_and_value.json", "objects/duplicate-keys.json")
    Result.all(
      List(
        names(Mode.json) ==== inBoth,
        names(Mode.json5) ==== ("n_object_repeated_null_null.json" :: inBoth),
      )
    )
  }

  /** The design document has a table with these results. */
  private val openResults: List[(String, Either[String, Tree])] = {
    def number(value: Double): Either[String, Tree]             = Right(Tree.Arr(List(Tree.number(value))))
    def text(value: String): Either[String, Tree]               = Right(Tree.Arr(List(Tree.Text(value))))
    val notUtf8: Either[String, Tree]                           = Left("expected valid UTF-8")
    val noValue: Either[String, Tree]                           = Left("expected a value")
    List(
      "i_number_double_huge_neg_exp.json"             -> number(0d),
      "i_number_huge_exp.json"                        -> number(Double.PositiveInfinity),
      "i_number_neg_int_huge_exp.json"                -> number(Double.NegativeInfinity),
      "i_number_pos_double_huge_exp.json"             -> number(Double.PositiveInfinity),
      "i_number_real_neg_overflow.json"               -> number(Double.NegativeInfinity),
      "i_number_real_pos_overflow.json"               -> number(Double.PositiveInfinity),
      "i_number_real_underflow.json"                  -> number(0d),
      "i_number_too_big_neg_int.json"                 -> number(-123123123123123123123123123123d),
      "i_number_too_big_pos_int.json"                 -> number(100000000000000000000d),
      "i_number_very_big_negative_int.json"           -> number(-237462374673276894279832749832423479823246327846d),
      "i_object_key_lone_2nd_surrogate.json"          -> Right(Tree.Obj(List("\udfaa" -> Tree.number(0d)))),
      "i_string_1st_surrogate_but_2nd_missing.json"   -> text("\udada"),
      "i_string_1st_valid_surrogate_2nd_invalid.json" -> text("\ud888\u1234"),
      "i_string_UTF-16LE_with_BOM.json"               -> noValue,
      "i_string_UTF-8_invalid_sequence.json"          -> notUtf8,
      "i_string_UTF8_surrogate_U+D800.json"           -> notUtf8,
      "i_string_incomplete_surrogate_and_escape_valid.json" -> text("\ud800\n"),
      "i_string_incomplete_surrogate_pair.json"             -> text("\udd1ea"),
      "i_string_incomplete_surrogates_escape_valid.json"    -> text("\ud800\ud800\n"),
      "i_string_invalid_lonely_surrogate.json"              -> text("\ud800"),
      "i_string_invalid_surrogate.json"                     -> text("\ud800abc"),
      "i_string_invalid_utf-8.json"                         -> notUtf8,
      "i_string_inverted_surrogates_U+1D11E.json"           -> text("\udd1e\ud834"),
      "i_string_iso_latin_1.json"                           -> notUtf8,
      "i_string_lone_second_surrogate.json"                 -> text("\udfaa"),
      "i_string_lone_utf8_continuation_byte.json"           -> notUtf8,
      "i_string_not_in_unicode_range.json"                  -> notUtf8,
      "i_string_overlong_sequence_2_bytes.json"             -> notUtf8,
      "i_string_overlong_sequence_6_bytes.json"             -> notUtf8,
      "i_string_overlong_sequence_6_bytes_null.json"        -> notUtf8,
      "i_string_truncated-utf-8.json"                       -> notUtf8,
      "i_string_utf16BE_no_BOM.json"                        -> noValue,
      "i_string_utf16LE_no_BOM.json"                        -> noValue,
      "i_structure_500_nested_arrays.json"                  -> Left("expected at most 128 open objects and arrays"),
      "i_structure_UTF-8_BOM_empty_object.json"             -> noValue,
    )
  }

  def testOpenCases: Result = {
    def results(mode: Mode): List[(String, Either[String, Tree])] =
      Corpora
        .json
        .filter(_.expectation(mode) match {
          case Expectation.Open => true
          case Expectation.Accept | Expectation.Reject => false
        })
        .map(corpusCase =>
          corpusCase.name -> read(mode, Library.keepLast, corpusCase.bytes.toArray).left.map(_.message)
        )
    // a byte order mark is white space in JSON5
    val byteOrderMark = "i_structure_UTF-8_BOM_empty_object.json" -> Right(Tree.Obj(Nil))
    Result.all(
      List(
        Visible.same(results(Mode.json), openResults),
        Visible.same(results(Mode.json5), openResults.dropRight(1) ++ List(byteOrderMark)),
      )
    )
  }

  /** When reading stops at malformed UTF-8, skipping can only go on. */
  def testSkipping: Result =
    Result.all(
      for {
        corpusCase <- allCases
        mode       <- modes
        bytes   = corpusCase.bytes.toArray
        result  = read(mode, Library.keepLast, bytes)
        skipped = Library.decode(mode, Library.keepLast, bytes, Library.skip)
      } yield (result match {
        case Left(error) if error.message.startsWith("expected valid UTF-8") =>
          Result.assert(skipped.fold(_.position >= error.position, _ => true))
        case Left(_) | Right(_) => Visible.same(skipped, result.map(_ => ()))
      }).log(s"${corpusCase.name} in ${mode.render}")
    )

  def testSameValue: Result = {
    val accepted = for {
      corpusCase <- allCases
      bytes = corpusCase.bytes.toArray
      value <- read(Mode.json, Library.keepLast, bytes).toOption.toList
    } yield Visible.same(read(Mode.json5, Library.keepLast, bytes), Right(value)).log(corpusCase.name)
    // 95 and 25 valid documents, and 20 open cases
    Result.all((accepted.size ==== 140) :: accepted)
  }

  def testDigest: Result = {
    val results = for {
      corpusCase <- allCases
      mode       <- modes
    } yield read(mode, Library.keepLast, corpusCase.bytes.toArray).fold(Digest.textOfError, Digest.textOfTree)
    results.foldLeft(Digest.empty)(_.add(_)) ==== Digest(3242297245315500158L)
  }

}
