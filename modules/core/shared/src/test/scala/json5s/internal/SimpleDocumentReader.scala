package json5s.internal

import json5s.internal.SimpleReader.Failure

import java.nio.charset.StandardCharsets.ISO_8859_1
import scala.annotation.tailrec

/** Reads a whole document in the simplest way. The tests compare [[Reader]] with it.
  *
  * It shares no code with `Reader`. Only the table of [[NameCharacters]] is the same, and `NameCharactersSpec` checks it.
  */
object SimpleDocumentReader {

  def read(input: Array[Byte], from: Int, until: Int, rules: Rules, limit: Int): Either[Failure, Tree] =
    new SimpleDocumentReader(input, until, rules, limit).document(from)

  val SpaceOfJson5: List[Char] =
    List(0x0b, 0x0c, 0xa0, 0xfeff, 0x1680, 0x2028, 0x2029, 0x202f, 0x205f, 0x3000).map(_.toChar) ++
      ('\u2000' to '\u200a')

}

final private class SimpleDocumentReader(input: Array[Byte], until: Int, rules: Rules, limit: Int) {
  import Tree.*

  private type Step[A] = Either[Failure, (A, Int)]

  private val json5 = rules == Rules.json5

  /** One character for each byte. */
  private val text = new String(input, 0, until, ISO_8859_1)

  private def is(place: Int, expected: String): Boolean = text.startsWith(expected, place)

  private def isOneOf(place: Int, chars: String): Boolean =
    place < until && chars.indexOf(text.charAt(place).toInt) >= 0

  /** The character at a place and its length in bytes. */
  private def characterAt(place: Int): Option[(Int, Int)] =
    SimpleReader.character(i => if (place + i < until) Some(input(place + i) & 0xff) else None)

  private def fail[A](place: Int, message: String): Either[Failure, A] = Left(Failure(place, message))

  def document(from: Int): Either[Failure, Tree] =
    for {
      start  <- space(from)
      parsed <- value(start, 0)
      (result, next) = parsed
      end <- space(next)
      _   <- if (end < until) fail(end, "expected the end of the input") else Right(())
    } yield result

  /** The place after white space and comments. */
  @tailrec
  private def space(place: Int): Either[Failure, Int] =
    if (isOneOf(place, " \t\n\r")) space(place + 1)
    else if (!json5) Right(place)
    else if (is(place, "//")) space(lineEnd(place + 2))
    else if (is(place, "/*")) {
      val end = text.indexOf("*/", place + 2)
      if (end < 0) fail(until, "expected the end of the comment") else space(end + 2)
    } else if (is(place, "/")) fail(place, "expected a comment")
    else
      characterAt(place) match {
        case Some((c, length)) if SimpleDocumentReader.SpaceOfJson5.map(_.toInt).contains(c) => space(place + length)
        case _ => Right(place)
      }

  @tailrec
  private def lineEnd(place: Int): Int =
    if (place >= until || isOneOf(place, "\n\r")) place
    else if (characterAt(place).exists { case (c, _) => c == 0x2028 || c == 0x2029 }) place
    else lineEnd(place + 1)

  private def value(place: Int, open: Int): Step[Tree] =
    if (isOneOf(place, "{[") && open >= limit)
      fail(place, s"expected at most ${limit.toString} open objects and arrays")
    else if (is(place, "{")) opened(place, '}', fields(_, open + 1, Nil))
    else if (is(place, "[")) opened(place, ']', elements(_, open + 1, Nil))
    else if (is(place, "\"") || (json5 && is(place, "'")))
      SimpleReader.read(input, place, until, rules).map(string => (Text(string.value), string.next))
    else if (is(place, "t")) word(place, "true", Bool(true))
    else if (is(place, "f")) word(place, "false", Bool(false))
    else if (is(place, "n")) word(place, "null", Null)
    else if (isOneOf(place, "-0123456789") || (json5 && isOneOf(place, "+.IN")))
      SimpleNumberReader.readDouble(input, place, until, rules).map {
        case (number, next) => (Tree.number(number), next)
      }
    else fail(place, "expected a value")

  private def word(place: Int, name: String, result: Tree): Step[Tree] = {
    val same = name.indices.takeWhile(i => is(place + i, name.substring(i, i + 1))).size
    if (same == name.length) Right((result, place + same)) else fail(place + same, s"expected $name")
  }

  private def opened(place: Int, close: Char, rest: Int => Step[Tree]): Step[Tree] =
    space(place + 1).flatMap { first =>
      if (is(first, close.toString)) Right((if (close == '}') Obj(Nil) else Arr(Nil), first + 1)) else rest(first)
    }

  /** The place of the next key or element, or `Left` with the place after the closing bracket. */
  private def separator(from: Int, close: Char, item: String): Either[Failure, Either[Int, Int]] =
    space(from).flatMap { place =>
      if (is(place, close.toString)) Right(Left(place + 1))
      else if (!is(place, ",")) fail(place, s"expected , or ${close.toString}")
      else
        space(place + 1).flatMap { next =>
          if (!is(next, close.toString)) Right(Right(next))
          else if (json5) Right(Left(next + 1))
          else fail(next, item)
        }
    }

  @tailrec
  private def elements(place: Int, open: Int, done: List[Tree]): Step[Tree] =
    (for {
      parsed <- value(place, open)
      (element, next) = parsed
      following <- separator(next, ']', "expected a value")
    } yield (element, following)) match {
      case Left(failure) => Left(failure)
      case Right((element, Left(end))) => Right((Arr((element :: done).reverse), end))
      case Right((element, Right(next))) => elements(next, open, element :: done)
    }

  @tailrec
  private def fields(place: Int, open: Int, done: List[(String, Tree)]): Step[Tree] =
    (for {
      parsedKey <- key(place)
      (name, afterKey) = parsedKey
      colon  <- space(afterKey)
      _      <- if (is(colon, ":")) Right(()) else fail(colon, "expected :")
      start  <- space(colon + 1)
      parsed <- value(start, open)
      (field, next) = parsed
      following <- separator(next, '}', "expected a key")
    } yield (name -> field, following)) match {
      case Left(failure) => Left(failure)
      case Right((field, Left(end))) => Right((Obj((field :: done).reverse), end))
      case Right((field, Right(next))) => fields(next, open, field :: done)
    }

  private def key(place: Int): Step[String] =
    if (is(place, "\"") || (json5 && is(place, "'")))
      SimpleReader.read(input, place, until, rules).map(string => (string.value, string.next))
    else if (json5) name(place, "")
    else fail(place, "expected a key")

  @tailrec
  private def name(place: Int, done: String): Step[String] =
    if (is(place, "\\")) escape(place) match {
      case Left(failure) => Left(failure)
      case Right(c) =>
        if (isNamePart(c, done)) name(place + 6, done + c.toString)
        else fail(place, "expected an escape for a character of a name")
    }
    else
      characterAt(place) match {
        case Some((c, length)) if c <= 0xffff && isNamePart(c.toChar, done) =>
          name(place + length, done + c.toChar.toString)
        case None if place < until => fail(place, "expected valid UTF-8")
        case _ => if (done.isEmpty) fail(place, "expected a key") else Right((done, place))
      }

  private def isNamePart(c: Char, before: String): Boolean =
    if (before.isEmpty) NameCharacters.isStart(c) else NameCharacters.isPart(c)

  private def escape(place: Int): Either[Failure, Char] =
    if (!is(place + 1, "u")) fail(place + 1, "expected u after \\")
    else {
      val digits = List.range(place + 2, place + 6)
      digits.find(!isOneOf(_, "0123456789abcdefABCDEF")) match {
        case Some(bad) => fail(bad, "expected a hexadecimal digit")
        case None => Right(Integer.parseInt(text.substring(place + 2, place + 6), 16).toChar)
      }
    }

}
