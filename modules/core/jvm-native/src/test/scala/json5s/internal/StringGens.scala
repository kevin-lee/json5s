package json5s.internal

import hedgehog.*

/** Generators for texts in quotes. Each piece has its source and its value, so a test does not need a reader to know the
  * right result.
  */
object StringGens {

  final case class Piece(source: String, value: String)

  /** A text without its quotes. */
  final case class Text(pieces: List[Piece]) {
    def source: String = pieces.map(_.source).mkString
    def value: String  = pieces.map(_.value).mkString
  }

  private def same(gen: Gen[String]): Gen[Piece] = gen.map(text => Piece(text, text))

  private def codePoint(from: Int, to: Int): Gen[String] =
    Gen.int(Range.constant(from, to)).map(c => new String(Character.toChars(c)))

  /** Without quotes and the backslash. */
  def ascii: Gen[Piece] = same(Gen.element1(' ', ('!' to '~').filterNot("\"'\\".contains(_))*).map(_.toString))

  def twoBytes: Gen[Piece] = same(codePoint(0x80, 0x7ff))

  def korean: Gen[Piece] = same(Gen.frequency1(4 -> codePoint(0xac00, 0xd7a3), 1 -> Gen.constant(" ")))

  /** All characters of three bytes, except half surrogates. */
  def threeBytes: Gen[Piece] = same(Gen.choice1(codePoint(0x800, 0xd7ff), codePoint(0xe000, 0xffff)))

  def emoji: Gen[Piece] = same(Gen.choice1(codePoint(0x1f300, 0x1f6ff), codePoint(0x10000, 0x10ffff)))

  private def hex(value: Int, digits: Int): Gen[String] = {
    val text = s"%0${digits.toString}x".format(value)
    Gen.element1(text, text.toUpperCase)
  }

  private def unicodeEscape: Gen[Piece] =
    for {
      value <- Gen.choice1(
                 Gen.int(Range.constant(0, 0xffff)),
                 Gen.int(Range.constant(0, 0x7f)),
                 Gen.int(Range.constant(0xd800, 0xdfff)),
               )
      text  <- hex(value, 4)
    } yield Piece(s"\\u$text", value.toChar.toString)

  private def shortEscape: Gen[Piece] = Gen.element1(
    Piece("\\\"", "\""),
    Piece("\\\\", "\\"),
    Piece("\\/", "/"),
    Piece("\\b", "\b"),
    Piece("\\f", "\f"),
    Piece("\\n", "\n"),
    Piece("\\r", "\r"),
    Piece("\\t", "\t"),
  )

  def escape: Gen[Piece] = Gen.choice1(shortEscape, unicodeEscape)

  /** The escapes that only JSON5 has. `\0` has a space after it, because a digit must not follow. */
  def json5Escape: Gen[Piece] = Gen.choice1(
    Gen.element1(
      Piece("\\'", "'"),
      Piece("\\v", 11.toChar.toString),
      Piece("\\0 ", s"${0.toChar.toString} "),
      Piece("\\\n", ""),
      Piece("\\\r", ""),
      Piece("\\\r\n", ""),
      Piece("\\\u2028", ""),
      Piece("\\\u2029", ""),
      Piece("\\a", "a"),
      Piece("\\ ", " "),
      Piece("\\\t", "\t"),
      Piece("\\é", "é"),
      Piece("\\한", "한"),
      Piece("\\😀", "😀"),
    ),
    for {
      value <- Gen.int(Range.constant(0, 0xff))
      text  <- hex(value, 2)
    } yield Piece(s"\\x$text", value.toChar.toString),
  )

  /** JSON5 allows all raw control characters except line ends. */
  def rawControl: Gen[Piece] =
    same(Gen.element1(0, (1 to 31).filterNot(c => c == '\n' || c == '\r')*).map(_.toChar.toString))

  def mixed: Gen[Piece] =
    Gen.frequency1(12 -> ascii, 2 -> twoBytes, 3 -> korean, 2 -> threeBytes, 2 -> emoji, 3 -> escape)

  def json5Mixed: Gen[Piece] = Gen.frequency1(6 -> mixed, 1 -> json5Escape, 1 -> rawControl)

  /** Mostly short texts, and some that need a larger buffer for the characters. */
  def text(piece: Gen[Piece]): Gen[Text] =
    Gen.frequency1(9 -> piece.list(Range.linear(0, 100)), 1 -> piece.list(Range.linear(0, 1500))).map(Text(_))

  def rules: Gen[Rules] = Gen.element1(Rules.json, Rules.json5)

}
