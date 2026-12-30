package json5s.bench

import json5s.bench.baseline.{Data, Order}

/** The text forms of the benchmark documents. `name` is the value of the JMH parameter `kind`. */
sealed abstract class DocumentForm(val name: String)

object DocumentForm {

  case object Compact extends DocumentForm("compact")

  /** One space after each comma and colon. */
  case object Spaced extends DocumentForm("spaced")

  /** Line feeds and two spaces for each level. */
  case object Pretty extends DocumentForm("pretty")

  /** The fields of each object in the reverse order. */
  case object Reversed extends DocumentForm("reversed")

  /** The fields of each object in alphabetical order. */
  case object Sorted extends DocumentForm("sorted")

  /** Compact, with Korean text. */
  case object Korean extends DocumentForm("korean")

  /** Comments, keys without quotes, single quotes and trailing commas. */
  case object Json5 extends DocumentForm("json5")

  /** Pretty-printed, with one JSON5 feature. */
  case object Json5Comments extends DocumentForm("json5-comments")
  case object Json5BareKeys extends DocumentForm("json5-bare-keys")
  case object Json5SingleQuotes extends DocumentForm("json5-single-quotes")
  case object Json5TrailingCommas extends DocumentForm("json5-trailing-commas")

  /** The forms that a reader for strict JSON accepts. */
  val strict: List[DocumentForm] = List[DocumentForm](Compact, Spaced, Pretty, Reversed, Sorted, Korean)

  val json5Only: List[DocumentForm] =
    List[DocumentForm](Json5, Json5Comments, Json5BareKeys, Json5SingleQuotes, Json5TrailingCommas)

  val all: List[DocumentForm] = strict ++ json5Only

  def fromName(name: String): Either[String, DocumentForm] =
    all
      .find(form => Set(name).contains(form.name))
      .toRight(s"unknown document form `$name`, expected one of ${all.map(_.name).mkString(", ")}")

  /** The values of all documents. The seed is fixed, so that new numbers compare with the old ones. */
  def orders(form: DocumentForm): Array[Order] =
    form match {
      case Korean => Data.orders(DocumentCount, true)
      case Compact | Spaced | Pretty | Reversed | Sorted | Json5 | Json5Comments | Json5BareKeys | Json5SingleQuotes |
           Json5TrailingCommas =>
        Data.orders(DocumentCount, false)
    }

  /** Many documents, so that the processor cannot learn one of them by heart. A power of two. */
  val DocumentCount: Int = 512

  def text(form: DocumentForm, order: Order): Array[Byte] =
    form match {
      case Compact | Korean => Data.write(order)
      case Spaced => Data.spaced(Data.write(order))
      case Pretty => Data.pretty(Data.write(order))
      case Reversed => Data.reversed(order)
      case Sorted => Data.partly(order, "s")
      case Json5 => Data.json5(order)
      case Json5Comments => Data.json5Part(order, "c")
      case Json5BareKeys => Data.json5Part(order, "b")
      case Json5SingleQuotes => Data.json5Part(order, "q")
      case Json5TrailingCommas => Data.json5Part(order, "t")
    }

  def documents(form: DocumentForm): Array[Array[Byte]] = orders(form).map(text(form, _))

}
