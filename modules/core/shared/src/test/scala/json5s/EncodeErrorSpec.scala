package json5s

import hedgehog.*
import hedgehog.runner.*

object EncodeErrorSpec extends Properties {

  override def tests: List[Test] = List(
    example("the text for a person", testRender),
    property("a control character in the message does not reach the text", testControlCharacters),
  )

  def testRender: Result = {
    val path  = JsonPath(List(PathStep.field("items"), PathStep.index(1), PathStep.field("unitPrice")))
    val error = EncodeError("NaN is not a number of JSON", path)
    Result.all(
      List(
        error.render ==== "NaN is not a number of JSON at $.items[1].unitPrice",
        error.toString ==== error.render,
      )
    )
  }

  def testControlCharacters: Property =
    for {
      message <- Gens.text.log("message")
      path    <- Gens.jsonPath.log("path")
    } yield EncodeError(message, path).render.replace("\t", "").filter(Gens.breaksLine) ==== ""

}
