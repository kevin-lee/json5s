package json5s

import hedgehog.*
import hedgehog.runner.*

import scala.util.matching.Regex

object JsonPathSpec extends Properties {

  override def tests: List[Test] = List(
    example("the root is $", JsonPath.root.render ==== "$"),
    example("names and indexes", testNamesAndIndexes),
    example("a name that is not an identifier is in brackets", testBrackets),
    property("the text of a path gives back its steps", testRoundTrip),
    property("the text of a path has no control characters and no line ends", testOneLine),
    property("toString is the text of the path", testToString),
  )

  def testNamesAndIndexes: Result =
    JsonPath(
      List(PathStep.field("items"), PathStep.index(0), PathStep.index(12), PathStep.field("quantity"))
    ).render ==== "$.items[0][12].quantity"

  def testBrackets: Result =
    Result.all(
      List(
        "unitPrice"  -> "$.unitPrice",
        "$ref_1"     -> "$.$ref_1",
        "_id"        -> "$._id",
        "가격"         -> "$.가격",
        "unit price" -> "$[\"unit price\"]",
        "unit-price" -> "$[\"unit-price\"]",
        "a.b"        -> "$[\"a.b\"]",
        "0"          -> "$[\"0\"]",
        "1st"        -> "$[\"1st\"]",
        ""           -> "$[\"\"]",
        "a\"b\\c"    -> "$[\"a\\\"b\\\\c\"]",
        "a\nb"       -> "$[\"a\\u000ab\"]",
        "a\u2028b"   -> "$[\"a\\u2028b\"]",
      ).map { case (name, expected) => JsonPath(List(PathStep.field(name))).render ==== expected }
    )

  def testRoundTrip: Property =
    for {
      path <- Gens.jsonPath.log("path")
    } yield {
      val text = path.render
      Result.all(
        List(
          text.take(1) ==== "$",
          stepsOf(text.drop(1)) ==== path.steps,
          // The expression finds each character of the text, so nothing is left over.
          Step.replaceAllIn(text.drop(1), "") ==== "",
        )
      )
    }

  def testOneLine: Property =
    for {
      path <- Gens.jsonPath.log("path")
    } yield path.render.filter(Gens.breaksLine) ==== ""

  def testToString: Property =
    for {
      path <- Gens.jsonPath.log("path")
    } yield path.toString ==== path.render

  private val Step: Regex = """\[(\d+)\]|\["((?:[^"\\]|\\.)*)"\]|\.([^.\[]+)""".r

  private val Escape: Regex = """\\(?:u([0-9a-f]{4})|(.))""".r

  private def stepsOf(text: String): List[PathStep] =
    Step
      .findAllMatchIn(text)
      .map { found =>
        Option(found.group(1))
          .map(index => PathStep.index(index.toInt))
          .orElse(Option(found.group(2)).map(name => PathStep.field(unescape(name))))
          .getOrElse(PathStep.field(found.group(3)))
      }
      .toList

  private def unescape(name: String): String =
    Escape.replaceAllIn(
      name,
      found =>
        Regex.quoteReplacement(
          Option(found.group(1)).fold(found.group(2))(hex => Integer.parseInt(hex, 16).toChar.toString)
        ),
    )

}
