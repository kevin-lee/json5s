package json5s.bench

import hedgehog.*
import hedgehog.runner.*
import json5s.bench.baseline.{ParseError, Proto}

import java.security.MessageDigest
import scala.util.Try

/** The numbers of the design compare with new numbers only when the documents stay the same. */
object DocumentFormSpec extends Properties {

  override def tests: List[Test] = List(
    example("the mean sizes of the documents", testMeanSizes),
    example("the bytes of all documents are the bytes that the design measured", testDigests),
    example("the baseline reads the same order from each form", testReadBack),
    example("strict JSON rejects the forms with JSON5 features", testStrict),
    example("each form has its own name", testNames),
    property("an unknown name is an error", testUnknownName),
  )

  /** The mean size in bytes, and the start of the SHA-256 hash of all documents. The original prototype made the hashes. */
  private val expected: List[(String, Int, String)] = List(
    ("compact", 754, "dbb0e32a8096ba40"),
    ("spaced", 824, "b851a7150da37a4b"),
    ("pretty", 1130, "61319f1c6aa8394f"),
    ("reversed", 754, "0b85a99f81d095df"),
    ("sorted", 754, "f8910f045fb2f16f"),
    ("korean", 840, "775de8388ebf29f0"),
    ("json5", 1119, "5feb793072c366bc"),
    ("json5-comments", 1183, "1bb6bbe1f091e473"),
    ("json5-bare-keys", 1059, "7a9596a404735415"),
    ("json5-single-quotes", 1130, "37064e378768517a"),
    ("json5-trailing-commas", 1137, "aaa3ccd196ef4d2d"),
  )

  def testMeanSizes: Result =
    DocumentForm.all.map(form => form.name -> meanSize(form)) ==== expected.map { case (name, size, _) => name -> size }

  private def meanSize(form: DocumentForm): Int = {
    val documents = DocumentForm.documents(form)
    documents.map(_.length).sum / documents.length
  }

  def testDigests: Result =
    DocumentForm.all.map(form => form.name -> digest(form)) ==== expected.map { case (name, _, hash) => name -> hash }

  private def digest(form: DocumentForm): String =
    MessageDigest
      .getInstance("SHA-256")
      .digest(DocumentForm.documents(form).flatMap(_ :+ '\n'.toByte))
      .take(8)
      .map(byte => f"$byte%02x")
      .mkString

  def testReadBack: Result =
    Result.all(
      for {
        form  <- DocumentForm.all
        json5 <- if (DocumentForm.strict.contains(form)) List(false, true) else List(true)
      } yield (DocumentForm.documents(form).map(Proto.read(_, json5)).toList ==== DocumentForm.orders(form).toList)
        .log(s"${form.name}, json5=${json5.toString}")
    )

  def testStrict: Result =
    Result.all(
      DocumentForm.json5Only.map { form =>
        val accepted = DocumentForm.documents(form).count { bytes =>
          Try(Proto.read(bytes, false)).fold(
            {
              case _: ParseError => false
              case error => sys.error(error.toString)
            },
            _ => true,
          )
        }
        (accepted ==== 0).log(form.name)
      }
    )

  def testNames: Result =
    DocumentForm.all.map(form => DocumentForm.fromName(form.name)) ==== DocumentForm.all.map(Right(_))

  def testUnknownName: Property =
    for {
      name <- Gen.string(Gen.alpha, Range.linear(0, 4)).log("name")
    } yield Result.assert(DocumentForm.fromName(name).isLeft)

}
