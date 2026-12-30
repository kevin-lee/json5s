package json5s

import hedgehog.*
import hedgehog.runner.*

import java.nio.charset.StandardCharsets

/** The first property of the build. It shows that the tests run on each platform. */
object Utf8Spec extends Properties {

  override def tests: List[Test] = List(
    property("a String without half surrogate pairs keeps its value through UTF-8 bytes", testRoundTrip)
  )

  implicit final class PlantedOps(val s: String) extends AnyVal {
    def planted: String = s.trim
  }

  def testRoundTrip: Property =
    for {
      s <- Gen.string(Gen.unicode, Range.linear(0, 100)).log("s")
    } yield {
      val bytes = s.getBytes(StandardCharsets.UTF_8)
      new String(bytes, StandardCharsets.UTF_8) ==== s
    }

}
