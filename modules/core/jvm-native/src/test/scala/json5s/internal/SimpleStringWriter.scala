package json5s.internal

/** Writes the text of a string without its quotes, one character after the other, in the simplest way. The tests compare
  * [[Writer]] with it.
  *
  * It shares no code with `Writer`, and it does not use the encoder of the Java library.
  */
object SimpleStringWriter {

  def write(text: String, rules: Rules): List[Byte] = {
    val json5 = rules match {
      case Rules.Json5 => true
      case Rules.Json => false
    }
    codePoints(text.toList)
      .flatMap {
        case '"' => ascii("\\\"")
        case '\\' => ascii("\\\\")
        case 8 => ascii("\\b")
        case 9 => ascii("\\t")
        case 10 => ascii("\\n")
        case 12 => ascii("\\f")
        case 13 => ascii("\\r")
        case c if c < 0x20 => escape(c)
        // half of a pair without the other half
        case c if c >= 0xd800 && c <= 0xdfff => escape(c)
        case c @ (0x2028 | 0x2029) if json5 => escape(c)
        case c => utf8(c)
      }
      .map(_.toByte)
  }

  /** `String.codePoints` of Scala Native 0.5.14 leaves out a half without its partner, so this does not use it. */
  private def codePoints(text: List[Char]): List[Int] =
    List.unfold(text) {
      case high :: low :: rest if high >= 0xd800 && high < 0xdc00 && low >= 0xdc00 && low < 0xe000 =>
        Some((0x10000 + (high - 0xd800) * 0x400 + (low - 0xdc00), rest))
      case c :: rest => Some((c.toInt, rest))
      case Nil => None
    }

  private def ascii(text: String): List[Int] = text.toList.map(_.toInt)

  private def escape(c: Int): List[Int] = {
    val digits = "0123456789abcdef"
    ascii("\\u") ++ List(c / 4096, c / 256 % 16, c / 16 % 16, c % 16).map(digits.charAt(_).toInt)
  }

  private def utf8(c: Int): List[Int] = {
    def next(unit: Int): Int = 0x80 + c / unit % 64
    if (c < 0x80) List(c)
    else if (c < 0x800) List(0xc0 + c / 64, next(1))
    else if (c < 0x10000) List(0xe0 + c / 4096, next(64), next(1))
    else List(0xf0 + c / 262144, next(4096), next(64), next(1))
  }

}
