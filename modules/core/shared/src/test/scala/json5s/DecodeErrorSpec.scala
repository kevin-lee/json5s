package json5s

import hedgehog.*
import hedgehog.runner.*

object DecodeErrorSpec extends Properties {

  override def tests: List[Test] = List(
    example("a string where an int belongs", testWrongType),
    example("a missing comma", testMissingComma),
    example("a bad escape", testBadEscape),
    property("the error keeps all its values", testValues),
    property("the text has the message, the place and the piece of the document", testRender),
    property("a control character in the message or the document does not reach the text", testControlCharacters),
    example("a tab in the document stays a tab", testTab),
  )

  // The three messages of section 10.4 of the design.

  def testWrongType: Result =
    DecodeError(
      message = "expected a number",
      path = JsonPath(List(PathStep.field("items"), PathStep.index(0), PathStep.field("quantity"))),
      line = 22,
      column = 17,
      position = 512,
      excerpt = DecodeError.Excerpt("      quantity: ", "'three',"),
    ).render ====
      """expected a number at $.items[0].quantity (line 22, column 17)
        |        quantity: >>>'three',""".stripMargin

  def testMissingComma: Result =
    DecodeError(
      message = "expected , or }",
      path = JsonPath(List(PathStep.field("customer"), PathStep.field("vip"))),
      line = 10,
      column = 5,
      position = 210,
      excerpt = DecodeError.Excerpt("    ", "address: {"),
    ).render ====
      """expected , or } at $.customer.vip (line 10, column 5)
        |      >>>address: {""".stripMargin

  def testBadEscape: Result =
    DecodeError(
      message = "expected a hexadecimal digit",
      path = JsonPath(List(PathStep.field("customer"), PathStep.field("address"), PathStep.field("city"))),
      line = 12,
      column = 18,
      position = 260,
      excerpt = DecodeError.Excerpt("      city: '\\u00", "zzsrej',"),
    ).render ====
      List(
        "expected a hexadecimal digit at $.customer.address.city (line 12, column 18)",
        "        city: '\\u00>>>zzsrej',",
      ).mkString("\n")

  def testValues: Property =
    for {
      message  <- Gens.text.log("message")
      path     <- Gens.jsonPath.log("path")
      line     <- Gens.positive.log("line")
      column   <- Gens.positive.log("column")
      position <- Gens.positive.log("position")
      before   <- Gens.text.log("before")
      after    <- Gens.text.log("after")
    } yield {
      val error = DecodeError(message, path, line, column, position, DecodeError.Excerpt(before, after))
      Result.all(
        List(
          error.message ==== message,
          error.path ==== path,
          error.line ==== line,
          error.column ==== column,
          error.position ==== position,
          error.excerpt.before ==== before,
          error.excerpt.after ==== after,
          error.toString ==== error.render,
        )
      )
    }

  def testRender: Property =
    for {
      message <- Gen.string(Gen.ascii.filter(!Gens.breaksLine(_)), Range.linear(0, 40)).log("message")
      path    <- Gens.jsonPath.log("path")
      line    <- Gens.positive.log("line")
      column  <- Gens.positive.log("column")
      before  <- Gen.string(Gen.alphaNum, Range.linear(0, 24)).log("before")
      after   <- Gen.string(Gen.alphaNum, Range.linear(0, 24)).log("after")
    } yield DecodeError(message, path, line, column, 0, DecodeError.Excerpt(before, after)).render ====
      s"$message at ${path.render} (line ${line.toString}, column ${column.toString})\n  $before>>>$after"

  def testControlCharacters: Property =
    for {
      message <- Gens.text.log("message")
      before  <- Gens.text.log("before")
      after   <- Gens.text.log("after")
    } yield DecodeError(message, JsonPath.root, 1, 1, 0, DecodeError.Excerpt(before, after))
      .render
      .replace("\t", "")
      .filter(Gens.breaksLine) ==== "\n"

  def testTab: Result =
    DecodeError("bad", JsonPath.root, 1, 2, 1, DecodeError.Excerpt("\t", "\r\u001b")).render ====
      "bad at $ (line 1, column 2)\n  \t>>>\\u000d\\u001b"

}
