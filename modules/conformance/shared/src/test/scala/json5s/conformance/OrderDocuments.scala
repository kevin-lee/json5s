package json5s.conformance

import json5s.{Json, ReadOptions}
import json5s.internal.Tree
import shop.{Address, Customer, LineItem, Order}

import java.nio.charset.StandardCharsets.UTF_8
import java.util.SplittableRandom

/** Random orders and their text in several forms. The same seed gives the same documents on each platform. */
object OrderDocuments {

  /** @param mode the strictest mode that accepts the document */
  final case class Document(order: Order, mode: Mode, text: String)

  private val latin: String  = "abcdefghijklmnopqrstuvwxyz"
  private val hangul: String = "가나다라마바사아자차카타파하고노도로모보소오조초코토포호"
  private val other: String  = "\"\\/'\n\t\u0001\u2028é?😀{}[]:,"

  /** Each order has four forms: compact, indented, with the keys in reverse order, and JSON5. */
  def make(random: SplittableRandom, count: Int): Vector[Document] =
    Vector.fill(count)(order(random)).flatMap { order =>
      val compact = Json.encodeToString(order).fold(_.render, identity)
      // an order that cannot be read gives an empty document here, and the test of the forms then fails
      val tree    = Library
        .decode(Mode.json, ReadOptions.json, compact.getBytes(UTF_8), Library.document(Mode.json))
        .getOrElse(Tree.Null)
      Vector(
        Document(order, Mode.json, compact),
        Document(order, Mode.json, indented(tree, "\n")),
        Document(order, Mode.json, reversed(tree)),
        Document(order, Mode.json5, json5(tree, "\n")),
      )
    }

  private def pick(random: SplittableRandom, characters: String): String =
    characters.charAt(random.nextInt(characters.length)).toString

  /** Half of the texts are ASCII, and the other half is Korean. Some have characters that need an escape. */
  private def text(random: SplittableRandom, main: String): String =
    List
      .fill(random.nextInt(1, 25)) {
        random.nextInt(16) match {
          case 0 => " "
          case 1 => pick(random, other)
          case _ => pick(random, main)
        }
      }
      .mkString

  private def order(random: SplittableRandom): Order = {
    val main                 = if (random.nextBoolean()) latin else hangul
    def next(): String       = text(random, main)
    def word(): String       = List.fill(random.nextInt(3, 12))(pick(random, latin)).mkString
    def cents(): Double      = random.nextInt(100, 10000000) / 100.0
    def item(): LineItem     =
      LineItem(word(), next(), random.nextInt(1, 40), cents(), List.fill(random.nextInt(0, 4))(word()))
    def customer(): Customer =
      Customer(
        random.nextLong(1L << 40),
        next(),
        s"${word()}@${word()}.example",
        random.nextBoolean(),
        Address(next(), next(), random.nextInt(10000, 99999).toString, "KR"),
      )
    Order(
      random.nextLong(1L << 50),
      "PAID",
      customer(),
      List.fill(random.nextInt(1, 5))(item()),
      cents(),
      "2026-12-30T12:34:56Z",
      Option.when(random.nextBoolean())(next()),
    )
  }

  /** The text of a value that is not an object or an array. */
  private def simple(tree: Tree): String = tree match {
    case Tree.Number(bits) =>
      Json.encodeToString(java.lang.Double.longBitsToDouble(bits)).fold(_.render, identity)
    case Tree.Text(value) => quoted(value)
    case Tree.Bool(value) => value.toString
    case Tree.Null | Tree.Arr(_) | Tree.Obj(_) => "null"
  }

  private def quoted(text: String): String = Json.encodeToString(text).fold(_.render, identity)

  /** @param line a line feed and the white space of the current level */
  @SuppressWarnings(Array("org.wartremover.warts.Recursion"))
  private def indented(tree: Tree, line: String): String = {
    val inner = s"$line  "
    tree match {
      case Tree.Obj(fields) if fields.nonEmpty =>
        fields
          .map { case (key, value) => s"${quoted(key)}: ${indented(value, inner)}" }
          .mkString(s"{$inner", s",$inner", s"$line}")
      case Tree.Arr(elements) if elements.nonEmpty =>
        elements.map(indented(_, inner)).mkString(s"[$inner", s",$inner", s"$line]")
      case Tree.Obj(_) => "{}"
      case Tree.Arr(_) => "[]"
      case Tree.Number(_) | Tree.Text(_) | Tree.Bool(_) | Tree.Null => simple(tree)
    }
  }

  @SuppressWarnings(Array("org.wartremover.warts.Recursion"))
  private def reversed(tree: Tree): String = tree match {
    case Tree.Obj(fields) =>
      fields.reverse.map { case (key, value) => s"${quoted(key)}:${reversed(value)}" }.mkString("{", ",", "}")
    case Tree.Arr(elements) => elements.map(reversed).mkString("[", ",", "]")
    case Tree.Number(_) | Tree.Text(_) | Tree.Bool(_) | Tree.Null => simple(tree)
  }

  /** Comments, keys without quotes, single quotes and trailing commas. */
  @SuppressWarnings(Array("org.wartremover.warts.Recursion"))
  private def json5(tree: Tree, line: String): String = {
    val inner = s"$line  "
    tree match {
      case Tree.Obj(fields) =>
        fields
          .map { case (key, value) => s"$inner$key: ${json5(value, inner)}," }
          .mkString("{ // 주문", "", s"$line}")
      case Tree.Arr(elements) =>
        elements.map(element => s"$inner${json5(element, inner)},").mkString("[/* items */", "", s"$line]")
      case Tree.Text(value) =>
        quoted(value).drop(1).dropRight(1).replace("\\\"", "\"").replace("'", "\\'").mkString("'", "", "'")
      case Tree.Number(_) | Tree.Bool(_) | Tree.Null => simple(tree)
    }
  }

}
