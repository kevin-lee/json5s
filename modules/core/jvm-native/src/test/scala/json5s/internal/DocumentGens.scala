package json5s.internal

import hedgehog.*

import java.nio.charset.StandardCharsets.UTF_8

/** Generators for documents. Each document has its text and its value, so a test does not need a reader to know the right
  * result.
  */
object DocumentGens {

  final case class Document(text: String, tree: Tree)

  /** A key without its colon. */
  final case class Key(text: String, name: String)

  private def oneOf(first: String, rest: String*): Gen[String] = Gen.element(first, rest.toList)

  private def joined(pieces: Gen[String], most: Int): Gen[String] = pieces.list(Range.linear(0, most)).map(_.mkString)

  val space: Gen[String] =
    Gen.frequency1(
      6 -> Gen.constant(""),
      2 -> Gen.constant(" "),
      2 -> Gen.int(Range.linear(0, 40)).map(count => s"\n${" " * count}"),
      1 -> joined(oneOf(" ", "\n", "\t", "\r", "\r\n", "        "), 8),
    )

  /** The text of a comment. It has parts of the marks that end one, and characters that share bytes with U+2028. */
  private val commentText: Gen[String] =
    joined(oneOf("a", " ", "*", "/", "한", "\u2027", "\u202a", "é", "'", "\"", "]", ",", "\u0000", "comment "), 30)

  val lineComment: Gen[String] =
    for {
      text <- commentText
      end  <- oneOf("\n", "\r", "\r\n", "\u2028", "\u2029")
    } yield s"//$text$end"

  val blockComment: Gen[String] =
    for {
      text <- joined(Gen.choice1(commentText, oneOf("\n", "\u2028", "//", "***")), 4)
    } yield s"/*${text.replace("*/", "* /")}*/"

  private val json5Character: Gen[String] =
    Gen
      .int(Range.constant(0, SimpleDocumentReader.SpaceOfJson5.length - 1))
      .map(SimpleDocumentReader.SpaceOfJson5(_).toString)

  val json5Space: Gen[String] =
    Gen.frequency1(
      4 -> space,
      2 -> joined(Gen.choice1(space, lineComment, blockComment, json5Character), 5),
    )

  /** A name without quotes. */
  val name: Gen[Key] = {
    def escaped(c: Char): Gen[Key]        =
      Gen.element1(
        Key(c.toString, c.toString),
        Key("\\u%04x".format(c.toInt), c.toString),
        Key("\\u%04X".format(c.toInt), c.toString)
      )
    def characters(all: String): Gen[Key] =
      Gen.frequency1(
        8 -> Gen.int(Range.constant(0, all.length - 1)).map(i => Key(all.charAt(i).toString, all.charAt(i).toString)),
        1 -> Gen.int(Range.constant(0, all.length - 1)).flatMap(i => escaped(all.charAt(i))),
      )
    val ascii                             = "abcxyzABCXYZ$_"
    val other                             = "éßŁΩя한글日ªⅣ"
    val starts                            = Gen.frequency1(4 -> characters(ascii), 1 -> characters(other))
    val parts                             =
      Gen.frequency1(8 -> characters(ascii + "0189"), 1 -> characters(other + "\u0301\u200c\u200d\u203f\u0967"))
    for {
      first <- starts
      rest  <- parts.list(Range.linear(0, 20))
    } yield Key((first :: rest).map(_.text).mkString, (first :: rest).map(_.name).mkString)
  }

  private def quoted(rules: Rules): Gen[Key] = {
    val json = StringGens.mixed.list(Range.linear(0, 12)).map(StringGens.Text(_))
    val any  = StringGens.json5Mixed.list(Range.linear(0, 12)).map(StringGens.Text(_))
    if (rules == Rules.json) json.map(text => Key(s"\"${text.source}\"", text.value))
    else
      for {
        text  <- any
        quote <- oneOf("\"", "'")
      } yield Key(s"$quote${text.source}$quote", text.value)
  }

  def key(rules: Rules): Gen[Key] = if (rules == Rules.json) quoted(rules) else Gen.choice1(quoted(rules), name)

  private def number(rules: Rules): Gen[Document] =
    (if (rules == Rules.json) NumberGens.json else Gen.choice1(NumberGens.json, NumberGens.json5)).map { text =>
      val input = text.getBytes(UTF_8)
      val value = SimpleNumberReader.readDouble(input, 0, input.length, rules).fold(_ => Double.MinPositiveValue, _._1)
      Document(text, Tree.number(value))
    }

  private def scalar(rules: Rules): Gen[Document] =
    Gen.choice1(
      number(rules),
      quoted(rules).map(key => Document(key.text, Tree.Text(key.name))),
      Gen.element1(
        Document("true", Tree.Bool(true)),
        Document("false", Tree.Bool(false)),
        Document("null", Tree.Null),
      ),
    )

  /** A text with random white space around it. */
  private def spaced(rules: Rules, text: String): Gen[String] = {
    val around = if (rules == Rules.json) space else json5Space
    for {
      before <- around
      after  <- around
    } yield before + text + after
  }

  private def items[A](items: Gen[A], depth: Int): Gen[List[A]] = items.list(Range.linear(0, if (depth > 2) 5 else 3))

  /** Joins the items of an object or an array. JSON5 allows a comma after the last one. */
  private def container(rules: Rules, open: String, texts: List[String], close: String): Gen[String] =
    for {
      comma <- if (rules == Rules.json || texts.isEmpty) Gen.constant("")
               else spaced(rules, ",").flatMap(comma => Gen.element1("", comma))
      empty <- if (texts.isEmpty) spaced(rules, "") else Gen.constant("")
    } yield texts.mkString(open, ",", comma + empty + close)

  private def value(rules: Rules, depth: Int): Gen[Document] =
    if (depth == 0) scalar(rules)
    else Gen.frequency1(2 -> scalar(rules), 3 -> array(rules, depth), 3 -> obj(rules, depth))

  private def array(rules: Rules, depth: Int): Gen[Document] =
    for {
      elements <- items(
                    for {
                      element <- value(rules, depth - 1)
                      text    <- spaced(rules, element.text)
                    } yield Document(text, element.tree),
                    depth,
                  )
      text     <- container(rules, "[", elements.map(_.text), "]")
    } yield Document(text, Tree.Arr(elements.map(_.tree)))

  private def obj(rules: Rules, depth: Int): Gen[Document] =
    for {
      fields <- items(
                  for {
                    name  <- key(rules)
                    left  <- spaced(rules, name.text)
                    field <- value(rules, depth - 1)
                    right <- spaced(rules, field.text)
                  } yield (s"$left:$right", name.name -> field.tree),
                  depth,
                )
      text   <- container(rules, "{", fields.map(_._1), "}")
    } yield Document(text, Tree.Obj(fields.map(_._2)))

  /** A document that is valid with these rules. */
  def document(rules: Rules): Gen[Document] =
    for {
      root <- Gen.frequency1(1 -> scalar(rules), 4 -> array(rules, 4), 4 -> obj(rules, 4))
      text <- spaced(rules, root.text)
    } yield Document(text, root.tree)

  /** Bytes that are a document, except for up to 3 changes. */
  def almost(rules: Rules): Gen[Array[Byte]] = {
    val bytes = "{}[],:\"'\\/* \n\r\t0123-+.eExXuINtfn$_a\u0000".getBytes(UTF_8) ++
      Array[Byte](0x0b, -1, -128, -62, -96, -30, -88, -17, -69, -65, -19, -16, 0x7f)
    val byte  = Gen.int(Range.constant(0, bytes.length - 1)).map(bytes(_))
    val edit  = for {
      place <- Gen.int(Range.constant(0, 1000000))
      drop  <- Gen.int(Range.constant(0, 2))
      added <- byte.list(Range.linear(0, 2))
    } yield (place, drop, added)
    for {
      valid <- document(rules)
      edits <- edit.list(Range.linear(1, 3))
    } yield edits.foldLeft(valid.text.getBytes(UTF_8)) {
      case (input, (place, drop, added)) =>
        val at = place % (input.length + 1)
        input.take(at) ++ added ++ input.drop(at + drop)
    }
  }

}
