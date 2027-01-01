package json5s.internal

import hedgehog.*
import hedgehog.runner.*

import java.util.{Arrays, SplittableRandom}

/** Compares many strings with [[SimpleStringWriter]]. The environment variable `JSON5S_STRINGS` is the number of random
  * strings. Each one is written with the rules of JSON and of JSON5.
  *
  * This is the full run, on the JVM, on Scala Native and on Scala.js:
  * {{{
  * JSON5S_STRINGS=1200000 sbt "coreJVM/testOnly json5s.internal.WriteManyStringsSpec"
  * JSON5S_STRINGS=1200000 sbt "coreNative/testOnly json5s.internal.WriteManyStringsSpec"
  * JSON5S_STRINGS=1200000 sbt "coreJS/testOnly json5s.internal.WriteManyStringsSpec"
  * }}}
  */
object WriteManyStringsSpec extends Properties {

  private val count: Int = TestSettings.number("JSON5S_STRINGS", 20000)

  override def tests: List[Test] = List(
    example(s"${count.toString} random strings", testRandomStrings)
  )

  private def isRight(writer: Writer, text: String, rules: Rules): Boolean = {
    writer.start(rules)
    writer.writeText(text, 0)
    Arrays.equals(writer.toBytes, SimpleStringWriter.write(text, rules).toArray)
  }

  def testRandomStrings: Result = {
    val writer = new Writer
    RandomStrings
      .make(new SplittableRandom(13L), count)
      .filterNot(text => isRight(writer, text, Rules.json) && isRight(writer, text, Rules.json5))
      .take(5)
      .map(_.map(c => f"${c.toInt}%04x").mkString(" "))
      .toList ==== Nil
  }

}
