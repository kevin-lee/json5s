package json5s.internal

import java.util.SplittableRandom

object RandomStrings {

  private type Piece = SplittableRandom => String

  private def between(from: Int, until: Int): Piece = random => random.nextInt(from, until).toChar.toString

  private val ascii: Piece         = between(0x20, 0x7f)
  private val letter: Piece        = between('a'.toInt, 'z' + 1)
  private val korean: Piece        = between(0xac00, 0xd7a4)
  private val twoBytes: Piece      = between(0x80, 0x800)
  private val threeBytes: Piece    = between(0x800, 0xd800)
  private val emoji: Piece         = random => new String(Character.toChars(random.nextInt(0x1f300, 0x1f700)))
  private val questionMark: Piece  = _ => "?"
  private val quote: Piece         = _ => "\""
  private val backslash: Piece     = _ => "\\"
  private val control: Piece       = between(0, 0x20)
  private val lineSeparator: Piece = between(0x2027, 0x202b)
  private val half: Piece          = between(0xd800, 0xe000)

  private val pieces: Vector[Piece] = Vector(
    ascii,
    letter,
    korean,
    twoBytes,
    threeBytes,
    emoji,
    questionMark,
    quote,
    backslash,
    control,
    lineSeparator,
    half,
  )

  /** Each string has mostly one kind of characters, and some of up to two other kinds. Most strings have fewer than 45
    * characters, and one of 40 has up to 1500.
    */
  def make(random: SplittableRandom, count: Int): Iterator[String] =
    Iterator.fill(count) {
      val length = random.nextInt(if (random.nextInt(40) == 0) 1500 else 45)
      val main   = pieces(random.nextInt(pieces.length))
      val others = Vector.fill(2)(pieces(random.nextInt(pieces.length)))
      val text   = new StringBuilder
      List.range(0, length).foreach { _ =>
        val piece = if (random.nextInt(8) == 0) others(random.nextInt(2)) else main
        text.append(piece(random))
      }
      text.toString
    }

}
