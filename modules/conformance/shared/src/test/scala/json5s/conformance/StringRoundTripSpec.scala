package json5s.conformance

import hedgehog.*
import hedgehog.runner.*
import json5s.*
import json5s.internal.{RandomStrings, SimpleStringWriter, TestSettings}

import java.nio.charset.StandardCharsets.UTF_8
import java.util.SplittableRandom

/** Writes random strings and reads them back. The bytes must be the ones of [[SimpleStringWriter]]. The environment
  * variable `JSON5S_STRINGS` is the number of strings.
  *
  * This is the full run, on the JVM, on Scala Native and on Scala.js:
  * {{{
  * JSON5S_STRINGS=1200000 sbt "conformanceJVM/testOnly json5s.conformance.StringRoundTripSpec"
  * JSON5S_STRINGS=1200000 sbt "conformanceNative/testOnly json5s.conformance.StringRoundTripSpec"
  * JSON5S_STRINGS=1200000 sbt "conformanceJS/testOnly json5s.conformance.StringRoundTripSpec"
  * }}}
  */
object StringRoundTripSpec extends Properties {

  private val count: Int = TestSettings.number("JSON5S_STRINGS", 20000)

  override def tests: List[Test] = List(
    example(s"${count.toString} random strings", testRandomStrings)
  )

  /** The results of the run in the continuous integration and of the full run. */
  private val expectedDigests: Map[Int, Digest] = Map(
    20000   -> Digest(1764988219526188097L),
    1200000 -> Digest(-6461610921050697487L),
  )

  private def expectedBytes(mode: Mode, strings: List[String]): List[Byte] = {
    def ascii(text: String): List[Byte] = text.getBytes(UTF_8).toList
    val texts                           = strings.map(SimpleStringWriter.write(_, Library.rules(mode)))
    val joined                          = texts.reduceLeftOption((left, right) => left ++ ascii("\",\"") ++ right)
    ascii("[\"") ++ joined.toList.flatten ++ ascii("\"]")
  }

  /** Writes and reads the strings in both formats, as bytes and as a string. */
  private def check(strings: List[String]): Result = {
    def inMode(
      mode: Mode,
      bytes: Either[EncodeError, Array[Byte]],
      text: Either[EncodeError, String],
      fromText: String => Either[DecodeError, List[String]],
    ): Result = {
      val expected = expectedBytes(mode, strings)
      Result.all(
        List(
          bytes.map(_.toList) ==== Right(expected),
          text.map(_.getBytes(UTF_8).toList) ==== Right(expected),
          bytes.map(Library.decode(mode, ReadOptions.json, _, Decoder[List[String]])) ==== Right(Right(strings)),
          text.map(fromText) ==== Right(Right(strings)),
        )
      )
    }
    inMode(Mode.json, Json.encode(strings), Json.encodeToString(strings), Json.decodeString[List[String]](_))
      .and(
        inMode(Mode.json5, Json5.encode(strings), Json5.encodeToString(strings), Json5.decodeString[List[String]](_))
      )
  }

  /** Four strings in one list, as the address in the prototype. The code units are in the log, because the reporter of sbt
    * cannot write half of a surrogate pair.
    */
  def testRandomStrings: Result = {
    val (digest, failed) = RandomStrings
      .make(new SplittableRandom(13L), count)
      .grouped(4)
      .foldLeft((Digest.empty, List.empty[String])) {
        case ((digest, failed), group) =>
          val strings = group.toList
          val units   = strings.map(_.map(c => f"${c.toInt}%04x").mkString(" "))
          val newly   = if (check(strings).success) failed else units.mkString(" | ") :: failed
          (digest.add(Json5.encodeToString(strings).fold(_.render, identity)), newly)
      }
    Result.all((failed.take(3) ==== Nil) :: expectedDigests.get(count).map(digest ==== _).toList)
  }

}
