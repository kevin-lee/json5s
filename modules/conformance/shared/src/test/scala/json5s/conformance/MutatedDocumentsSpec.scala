package json5s.conformance

import hedgehog.*
import hedgehog.runner.*
import json5s.*
import json5s.internal.SimpleReader.Failure
import json5s.internal.{SimpleDocumentReader, TestSettings, Tree}
import shop.Order

import java.nio.charset.StandardCharsets.UTF_8
import java.util.SplittableRandom
import scala.util.Try

/** Changes 1 to 3 bytes in documents with orders. Each one must give a value or a `DecodeError`, and the same one as
  * [[SimpleDocumentReader]]. The environment variable `JSON5S_DOCUMENTS` is the number of documents.
  *
  * This is the full run, on the JVM, on Scala Native and on Scala.js:
  * {{{
  * JSON5S_DOCUMENTS=600000 sbt "conformanceJVM/testOnly json5s.conformance.MutatedDocumentsSpec"
  * JSON5S_DOCUMENTS=600000 sbt "conformanceNative/testOnly json5s.conformance.MutatedDocumentsSpec"
  * JSON5S_DOCUMENTS=600000 sbt "conformanceJS/testOnly json5s.conformance.MutatedDocumentsSpec"
  * }}}
  */
object MutatedDocumentsSpec extends Properties {

  private val count: Int = TestSettings.number("JSON5S_DOCUMENTS", 10000)

  override def tests: List[Test] = List(
    example("each form of an order gives the order", testForms),
    example(s"${count.toString} mutated documents", testMutated),
  )

  private val modes: List[Mode] = List(Mode.json, Mode.json5)

  private def documents: Vector[OrderDocuments.Document] = OrderDocuments.make(new SplittableRandom(18L), 50)

  private def order(mode: Mode, bytes: Array[Byte]): Either[DecodeError, Order] =
    Library.decode(mode, ReadOptions.json, bytes, Decoder[Order])

  def testForms: Result =
    Result.all(
      documents.toList.map { document =>
        val bytes      = document.text.getBytes(UTF_8)
        val strictJson = document.mode match {
          case Mode.Json => Visible.same(order(Mode.json, bytes), Right(document.order))
          case Mode.Json5 => Result.assert(order(Mode.json, bytes).isLeft)
        }
        Visible.same(order(Mode.json5, bytes), Right(document.order)).and(strictJson).log(Visible.bytes(bytes))
      }
    )

  /** Bytes that have a meaning in JSON5. With them, the reader comes further than with any bytes. */
  private val marks: Array[Byte] = "'\",:{}[]/\\*$_ \n\t0x+-.eaIN".getBytes(UTF_8)

  private def mutate(random: SplittableRandom, document: Array[Byte]): Array[Byte] = {
    val changes = List.fill(random.nextInt(1, 4)) {
      val place = random.nextInt(document.length)
      val byte  =
        if (random.nextBoolean()) marks(random.nextInt(marks.length))
        else (document(place) ^ random.nextInt(1, 256)).toByte
      place -> byte
    }
    changes.foldLeft(document) { case (bytes, (place, byte)) => bytes.updated(place, byte) }
  }

  /** What the library did with one document in one mode.
    *
    * @param check whether the values and the errors are right
    */
  final private case class Outcomes(order: Either[DecodeError, Order], tree: Either[DecodeError, Tree], check: Result)

  private def textOf(outcomes: Outcomes): String = {
    val order = outcomes.order.fold(Digest.textOfError, Json5.encodeToString(_).fold(_.render, identity))
    val tree  = outcomes.tree.fold(Digest.textOfError, Digest.textOfTree)
    s"$order $tree"
  }

  private def outcomes(mode: Mode, bytes: Array[Byte]): Outcomes = {
    val asOrder  = order(mode, bytes)
    val tree     = Library.decode(mode, ReadOptions.json, bytes, Library.everyField(mode))
    val skipped  = Library.decode(mode, ReadOptions.json, bytes, Library.skip)
    val expected = SimpleDocumentReader.read(bytes, 0, bytes.length, Library.rules(mode), 128)
    val skips    = tree match {
      case Left(error) if error.message.startsWith("expected valid UTF-8") =>
        Result.assert(skipped.fold(_.position >= error.position, _ => true))
      case Left(_) | Right(_) => Visible.same(skipped, tree.map(_ => ()))
    }
    Outcomes(
      asOrder,
      tree,
      Result.all(
        List(
          Visible.same(tree.left.map(error => Failure(error.position, error.message)), expected).log("tree"),
          skips.log("skip"),
          // only the order has rules for its fields, so it can only be stricter
          Result.assert(asOrder.isLeft || skipped.isRight).log("order"),
        )
      ),
    )
  }

  final private case class Report(accepted: Int, digest: Digest)

  /** The results of the run in the continuous integration and of the full run. */
  private val expectedReports: Map[Int, Report] = Map(
    10000  -> Report(1219, Digest(-5372030732530703065L)),
    600000 -> Report(71655, Digest(8423738453199658136L)),
  )

  def testMutated: Result = {
    val random    = new SplittableRandom(6L)
    val originals = documents.map(_.text.getBytes(UTF_8)).toArray

    val (report, failed) =
      Iterator
        .fill(count)(mutate(random, originals(random.nextInt(originals.length))))
        .foldLeft((Report(0, Digest.empty), List.empty[Result])) {
          case ((report, failed), bytes) =>
            Try(modes.map(outcomes(_, bytes))).fold(
              error =>
                (
                  report,
                  Result.failure.log(s"thrown: ${Visible.text(error.toString)}").log(Visible.bytes(bytes)) :: failed
                ),
              results => {
                val accepted = report.accepted + results.count(_.order.isRight)
                val digest   = results.foldLeft(report.digest)((digest, result) => digest.add(textOf(result)))
                // each valid JSON text has the same value in JSON5
                val same     = results match {
                  case List(Outcomes(json @ Right(_), _, _), json5) => Visible.same(json5.order, json)
                  case _ => Result.success
                }
                val check    = Result.all(same :: results.map(_.check))
                val newly    = if (check.success) failed else check.log(Visible.bytes(bytes)) :: failed
                (Report(accepted, digest), newly)
              },
            )
        }
    val samples          = failed.reverse.take(3)
    Result.all(
      (failed.size ==== 0) :: expectedReports.get(count).map(report ==== _).toList ++ samples
    )
  }

}
