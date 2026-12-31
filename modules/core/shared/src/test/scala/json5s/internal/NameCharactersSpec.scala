package json5s.internal

import hedgehog.*
import hedgehog.runner.*

/** Checks the table on each platform. On the JVM, `NameCharacterTableSpec` compares it with Java. */
object NameCharactersSpec extends Properties {

  override def tests: List[Test] = List(
    example("ASCII", testAscii),
    example("characters of each kind", testExamples),
    example("the table is the same on all platforms", testAll),
  )

  private val all: List[Char] = List.range(0, 0x10000).map(_.toChar)

  def testAscii: Result = {
    val starts = ('a' to 'z') ++ ('A' to 'Z') ++ "$_"
    Result.all(
      List(
        all.take(0x80).filter(NameCharacters.isStart).toSet ==== starts.toSet,
        all.take(0x80).filter(NameCharacters.isPart).toSet ==== (starts ++ ('0' to '9')).toSet,
      )
    )
  }

  def testExamples: Result =
    Result.all(
      // Lu, Ll, Lt, Lm, Lo and Nl. Georgian and Cherokee letters are new since Unicode 8, and U+1C89 since Unicode 16.
      List('É', 'ß', 'ǅ', 'ʰ', 'ª', '한', 'Ⅳ', '\u1c90', '\uab70', '\u1c89')
        .map(c => Result.assert(NameCharacters.isStart(c) && NameCharacters.isPart(c)).log(c.toString)) ++
        // Mn, Mc, Nd, Pc and the joiners
        List('\u0301', '\u0903', '\u0660', '\u203f', '\u200c', '\u200d')
          .map(c => Result.assert(!NameCharacters.isStart(c) && NameCharacters.isPart(c)).log(c.toInt.toString)) ++
        List('€', '×', '²', '\u20dd', '\u00a0', '\u2028', '\ufeff', '\ud83d', '\ude00', '\uffff', '\u0378', '\u200b')
          .map(c => Result.assert(!NameCharacters.isStart(c) && !NameCharacters.isPart(c)).log(c.toInt.toString))
    )

  def testAll: Result = {
    val starts = all.filter(NameCharacters.isStart)
    val parts  = all.filter(NameCharacters.isPart)
    (starts.length, starts.hashCode, parts.length, parts.hashCode) ==== ((49040, -1690799368, 50747, -871236147))
  }

}
