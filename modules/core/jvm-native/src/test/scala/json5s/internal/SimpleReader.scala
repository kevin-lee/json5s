package json5s.internal

import scala.annotation.tailrec

/** Reads a string byte by byte, in the simplest way. The tests compare [[Reader]] with it.
  *
  * It shares no code with `Reader`. It reports the first error in the order of the text.
  */
object SimpleReader {

  final case class Failure(position: Int, message: String)

  /** @param next the place after the closing quote */
  final case class Success(value: String, next: Int)

  /** Reads the string that starts at `from` and ends before `until`. */
  def read(input: Array[Byte], from: Int, until: Int, rules: Rules): Either[Failure, Success] =
    new SimpleReader(input, until, rules).start(from)

  /** The code point of one UTF-8 character and its length, or `None` when it is malformed. `at` gives the bytes of the
    * character, and `None` after the end of the input.
    */
  def character(at: Int => Option[Int]): Option[(Int, Int)] = {
    val lead                 = at(0).getOrElse(-1)
    val (length, first, min) =
      if (lead >= 0 && lead < 0x80) (1, lead, 0)
      else if (lead >= 0xc0 && lead < 0xe0) (2, lead - 0xc0, 0x80)
      else if (lead >= 0xe0 && lead < 0xf0) (3, lead - 0xe0, 0x800)
      else if (lead >= 0xf0 && lead < 0xf8) (4, lead - 0xf0, 0x10000)
      else (0, 0, 0)
    val rest                 = List.range(1, length).map(at(_).filter(byte => byte >= 0x80 && byte < 0xc0))
    val codePoint            = rest.foldLeft(first)((value, byte) => value * 64 + byte.getOrElse(0) % 64)
    val valid                = length > 0 && rest.forall(_.isDefined) && codePoint >= min && codePoint <= 0x10ffff &&
      !(codePoint >= 0xd800 && codePoint <= 0xdfff)
    if (valid) Some((codePoint, length)) else None
  }

}

final private class SimpleReader(input: Array[Byte], until: Int, rules: Rules) {
  import SimpleReader.{Failure, Success}

  private val json5 = rules match {
    case Rules.Json5 => true
    case Rules.Json => false
  }

  private def at(place: Int): Option[Int] = if (place < until) Some(input(place) & 0xff) else None

  private def is(place: Int, c: Char): Boolean = at(place).contains(c.toInt)

  def start(from: Int): Either[Failure, Success] =
    if (is(from, '"')) text(from + 1, '"', "")
    else if (json5 && is(from, '\'')) text(from + 1, '\'', "")
    else Left(Failure(from, "expected a string"))

  @tailrec
  private def text(place: Int, quote: Char, done: String): Either[Failure, Success] =
    at(place) match {
      case None => Left(Failure(place, "expected the end of the string"))
      case Some(byte) if byte == quote.toInt => Right(Success(done, place + 1))
      case Some('\\') =>
        escape(place + 1) match {
          case Left(failure) => Left(failure)
          case Right((value, next)) => text(next, quote, done + value)
        }
      case Some(byte) if byte < 0x20 && !json5 =>
        Left(Failure(place, "expected an escape in place of a control character"))
      case Some('\n' | '\r') => Left(Failure(place, "expected an escape in place of a line end"))
      case Some(_) =>
        SimpleReader.character(i => at(place + i)) match {
          case None => Left(Failure(place, "expected valid UTF-8"))
          case Some((codePoint, length)) => text(place + length, quote, done + new String(Character.toChars(codePoint)))
        }
    }

  /** The value of an escape and the place after it. `place` is the place after the backslash. */
  private def escape(place: Int): Either[Failure, (String, Int)] = {
    def one(value: String) = Right((value, place + 1))
    at(place).map(_.toChar) match {
      case None => Left(Failure(place, "expected the end of the string"))
      case Some(c @ ('"' | '\\' | '/')) => one(c.toString)
      case Some('b') => one("\b")
      case Some('f') => one("\f")
      case Some('n') => one("\n")
      case Some('r') => one("\r")
      case Some('t') => one("\t")
      case Some('u') => digits(place + 1, 4)
      case Some(_) if !json5 => Left(Failure(place, "expected a valid escape"))
      case Some('v') => one(11.toChar.toString)
      case Some('x') => digits(place + 1, 2)
      case Some('0') =>
        if (at(place + 1).exists(byte => byte >= '0' && byte <= '9'))
          Left(Failure(place + 1, "expected no digit after \\0"))
        else one(0.toChar.toString)
      case Some(c) if c >= '1' && c <= '9' => Left(Failure(place, "expected a valid escape"))
      case Some('\n') => one("")
      case Some('\r') => Right(("", if (is(place + 1, '\n')) place + 2 else place + 1))
      case Some(_) =>
        SimpleReader.character(i => at(place + i)) match {
          case None => Left(Failure(place, "expected valid UTF-8"))
          case Some((0x2028 | 0x2029, length)) => Right(("", place + length))
          case Some((codePoint, length)) => Right((new String(Character.toChars(codePoint)), place + length))
        }
    }
  }

  private def digits(place: Int, count: Int): Either[Failure, (String, Int)] = {
    val hex   = "0123456789abcdefABCDEF"
    val found = List.tabulate(count)(i => at(place + i).filter(byte => hex.contains(byte.toChar)))
    found.indexWhere(_.isEmpty) match {
      case -1 => Right((Integer.parseInt(found.flatten.map(_.toChar).mkString, 16).toChar.toString, place + count))
      case bad if place + bad >= until => Left(Failure(place + bad, "expected the end of the string"))
      case bad => Left(Failure(place + bad, "expected a hexadecimal digit"))
    }
  }

}
