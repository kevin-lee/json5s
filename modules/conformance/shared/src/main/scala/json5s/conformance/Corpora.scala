package json5s.conformance

/** The cases of the public corpora. `modules/conformance/corpora/README.md` names the sources. */
object Corpora {

  /** The first letter of a file name is the expectation in strict JSON: `y` accept, `n` reject and `i` open. */
  val json: List[CorpusCase] = JsonCorpusFiles.files.flatMap { file =>
    jsonExpectations(file.name).map {
      case (json, json5) => CorpusCase(file.name, file.bytes, json, json5)
    }
  }

  /** The extension of a file is the expectation: `.json` is valid in both modes, `.json5` only in JSON5, and `.js` and
    * `.txt` are invalid.
    */
  val json5: List[CorpusCase] = Json5CorpusFiles.files.flatMap { file =>
    json5Expectations(file.name).map {
      case (json, json5) => CorpusCase(file.name, file.bytes, json, json5)
    }
  }

  private def jsonExpectations(name: String): Option[(Expectation, Expectation)] =
    name.headOption.collect {
      // Each valid JSON document is also a valid JSON5 document.
      case 'y' => (Expectation.accept, Expectation.accept)
      case 'n' if validInJson5.contains(name) => (Expectation.reject, Expectation.accept)
      case 'n' => (Expectation.reject, Expectation.reject)
      case 'i' => (Expectation.open, Expectation.open)
    }

  private def json5Expectations(name: String): Option[(Expectation, Expectation)] =
    name.split('.').lastOption.collect {
      // This file has the extension of a valid JSON document, but it holds a block comment. Strict JSON has no comments.
      case "json" if commentInJsonFile.contains(name) => (Expectation.reject, Expectation.accept)
      case "json" => (Expectation.accept, Expectation.accept)
      case "json5" => (Expectation.reject, Expectation.accept)
      case "js" | "txt" => (Expectation.reject, Expectation.reject)
    }

  private def commentInJsonFile: Set[String] = Set("comments/irregular-block-comment.json")

  /** The files of the JSON corpus that strict JSON rejects and JSON5 accepts. The corpus says nothing about JSON5, so
    * this list comes from the JSON5 1.0.0 specification.
    */
  private[conformance] def validInJson5: Set[String] = Set(
    // Trailing comma
    "n_array_extra_comma.json",
    "n_array_number_and_comma.json",
    "n_object_trailing_comma.json",
    // Plus sign
    "n_number_+1.json",
    // Leading decimal point
    "n_number_.2e-3.json",
    "n_number_neg_real_without_int_part.json",
    "n_number_starting_with_dot.json",
    // Trailing decimal point
    "n_number_-2..json",
    "n_number_0.e1.json",
    "n_number_2.e+3.json",
    "n_number_2.e-3.json",
    "n_number_2.e3.json",
    "n_number_real_without_fractional_part.json",
    // Hexadecimal numbers
    "n_number_hex_1_digit.json",
    "n_number_hex_2_digits.json",
    // Infinity and NaN
    "n_number_-NaN.json",
    "n_number_NaN.json",
    "n_number_infinity.json",
    "n_number_minus_infinity.json",
    // Single quotes
    "n_object_single_quote.json",
    "n_string_single_quote.json",
    // Keys without quotes. The first file also has a string in single quotes.
    "n_object_key_with_single_quotes.json",
    "n_object_repeated_null_null.json",
    "n_object_unquoted_key.json",
    // Comments
    "n_object_trailing_comment.json",
    "n_object_trailing_comment_slash_open.json",
    "n_structure_object_with_comment.json",
    // More escapes: `\x00`, and a backslash before a character that has no special meaning
    "n_string_backslash_00.json",
    "n_string_escape_x.json",
    "n_string_escaped_ctrl_char_tab.json",
    "n_string_escaped_emoji.json",
    "n_string_invalid_backslash_esc.json",
    "n_string_unicode_CapitalU.json",
    // Raw control characters in a string
    "n_string_unescaped_ctrl_char.json",
    "n_string_unescaped_tab.json",
    // More white space: form feed
    "n_structure_whitespace_formfeed.json",
  )

}
