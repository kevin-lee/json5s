package json5s.bench

import java.nio.charset.StandardCharsets
import java.util.Random

/** The kinds of text in the benchmark for strings. `name` is the value of the JMH parameter `kind`.
  *
  * @param meanLength
  *   the mean number of characters, where an emoji is one character. The lengths are between a half and one and a half times this number.
  */
sealed abstract class StringForm(val name: String, val meanLength: Int, quote: String) {

  protected def character(random: Random): String

  /** The strings of all documents. The seed is fixed, so that new numbers compare with the old ones. */
  final def documents: List[List[String]] = {
    val random = new Random(StringForm.Seed)
    List.fill(StringForm.DocumentCount, StringForm.StringsPerDocument) {
      List.fill(meanLength / 2 + random.nextInt(meanLength + 1))(character(random)).mkString
    }
  }

  /** The strings in quotes, one directly after the other. */
  final def bytes(strings: List[String]): Array[Byte] =
    strings
      .map(string => s"$quote${string.replace("\n", "\\n")}$quote")
      .mkString
      .getBytes(StandardCharsets.UTF_8)

}

object StringForm {

  private def letter(random: Random): String = ('a' + random.nextInt(26)).toChar.toString

  sealed abstract class Letters(name: String, meanLength: Int, quote: String)
      extends StringForm(name, meanLength, quote) {
    override protected def character(random: Random): String = letter(random)
  }

  case object Ascii8 extends Letters("ascii-8", 8, "\"")
  case object Ascii32 extends Letters("ascii-32", 32, "\"")
  case object Ascii256 extends Letters("ascii-256", 256, "\"")

  /** Only JSON5 has single quotes. */
  case object SingleQuotes32 extends Letters("single-quotes-32", 32, "'")

  /** One space after four syllables on average. */
  case object Korean32 extends StringForm("korean-32", 32, "\"") {
    override protected def character(random: Random): String =
      if (random.nextInt(5) < 1) " " else (0xac00 + random.nextInt(0xd7a4 - 0xac00)).toChar.toString
  }

  /** ASCII letters, and one emoji in 17 characters on average. */
  case object Emoji32 extends StringForm("emoji-32", 32, "\"") {
    override protected def character(random: Random): String =
      if (random.nextInt(17) < 1) new String(Character.toChars(0x1f600 + random.nextInt(64))) else letter(random)
  }

  /** ASCII letters, and one line feed in 12 characters on average. The document has it as an escape. */
  case object Escapes32 extends StringForm("escapes-32", 32, "\"") {
    override protected def character(random: Random): String =
      if (random.nextInt(12) < 1) "\n" else letter(random)
  }

  val all: List[StringForm] =
    List[StringForm](Ascii8, Ascii32, Ascii256, SingleQuotes32, Korean32, Emoji32, Escapes32)

  def fromName(name: String): Either[String, StringForm] =
    all
      .find(form => Set(name).contains(form.name))
      .toRight(s"unknown kind of string `$name`, expected one of ${all.map(_.name).mkString(", ")}")

  private val Seed: Long = 2026L

  /** Several documents, so that the processor cannot learn the lengths of the strings by heart. A power of two. */
  val DocumentCount: Int = 16

  val StringsPerDocument: Int = 256

}
