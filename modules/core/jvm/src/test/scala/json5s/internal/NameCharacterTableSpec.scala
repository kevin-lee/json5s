package json5s.internal

import hedgehog.*
import hedgehog.runner.*

import java.io.ByteArrayOutputStream
import java.util.Base64

/** Compares the table of [[NameCharacters]] with the tables of Java. */
object NameCharacterTableSpec extends Properties {

  override def tests: List[Test] = List(
    example("the table has each name character of this Java version", testOlder),
    example("Java 25 has exactly the characters of the table", testSame),
  )

  private val version: Int = Runtime.version().feature()

  private val all: List[Char] = List.range(0, 0x10000).map(_.toChar)

  /** The categories of `IdentifierName` in section 7.6 of ECMAScript 5.1. */
  private def kind(c: Char): Int =
    Character.getType(c).toByte match {
      case Character.UPPERCASE_LETTER | Character.LOWERCASE_LETTER | Character.TITLECASE_LETTER |
           Character.MODIFIER_LETTER | Character.OTHER_LETTER | Character.LETTER_NUMBER =>
        2
      case Character.NON_SPACING_MARK | Character.COMBINING_SPACING_MARK | Character.DECIMAL_DIGIT_NUMBER |
           Character.CONNECTOR_PUNCTUATION =>
        if (c == '_') 2 else 1
      case _ => if (c == '$') 2 else if (c == '\u200c' || c == '\u200d') 1 else 0
    }

  private def tableKind(c: Char): Int =
    if (NameCharacters.isStart(c)) 2 else if (NameCharacters.isPart(c)) 1 else 0

  /** The text of the table. When a later Unicode version is needed, this prints the new one. */
  private def encode(): String = {
    val bytes = new ByteArrayOutputStream
    var start = 0
    while (start < 0x10000) {
      var end = start
      while (end < 0x10000 && kind(end.toChar) == kind(start.toChar)) end += 1
      var run = (end - start) << 2 | kind(start.toChar)
      while (run >= 0x80) {
        bytes.write(run & 0x7f | 0x80)
        run >>>= 7
      }
      bytes.write(run)
      start = end
    }
    Base64.getEncoder.encodeToString(bytes.toByteArray).grouped(100).mkString("\n")
  }

  /** Each Unicode version keeps the letters of the older ones. */
  def testOlder: Result =
    if (version > 25) Result.success
    else all.filter(c => kind(c) > 0 && kind(c) != tableKind(c)).map(_.toInt) ==== Nil

  def testSame: Result =
    if (version != 25) Result.success
    else (all.filter(c => kind(c) != tableKind(c)).map(_.toInt) ==== Nil).log(encode())

}
