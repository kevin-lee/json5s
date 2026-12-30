package json5s.bench

import hedgehog.*
import hedgehog.runner.*
import org.openjdk.jmh.annotations.OperationsPerInvocation

import java.nio.charset.StandardCharsets
import java.util.Arrays

/** Runs the benchmark methods for strings without JMH, for each kind of text. */
object ReadStringBenchSpec extends Properties {

  override def tests: List[Test] = List(
    example("json5s reads the strings of each document", testReadAll(() => new Json5sReadStringBench)),
    example("the baseline reads the strings of each document", testReadAll(() => new BaselineReadStringBench)),
    example("the mean length of the strings", testMeanLength),
    example("JMH divides the time by the number of strings", testOperations),
    example("the documents stay the same", testHash),
    example("a document is its strings in quotes", testBytes),
    example("each form has its own name, and an unknown name is an error", testNames),
  )

  private def testReadAll(newBench: () => ReadStringBench): Result =
    Result.all(for {
      form    <- StringForm.all
      strings <- form.documents.take(2)
    } yield {
      val bench = newBench()
      bench.load(form.bytes(strings))
      (strings.map(_ => bench.readString()) ==== strings).log(form.name)
    })

  /** 4,096 lengths between a half and one and a half times the mean length. */
  def testMeanLength: Result =
    Result.all(StringForm.all.map { form =>
      val lengths = form.documents.flatten.map(string => string.codePointCount(0, string.length))
      val mean    = lengths.sum.toDouble / lengths.size
      Result.all(
        List(
          lengths.size ==== StringForm.DocumentCount * StringForm.StringsPerDocument,
          Result.assert(Math.abs(mean / form.meanLength - 1) < 0.03).log(s"${form.name}: ${mean.toString}"),
        )
      )
    })

  def testOperations: Result =
    classOf[ReadStringBench]
      .getMethods
      .toList
      .flatMap(method => Option(method.getAnnotation(classOf[OperationsPerInvocation])))
      .map(_.value) ==== List(StringForm.StringsPerDocument)

  /** New numbers compare with old numbers only when the documents are the same. */
  def testHash: Result =
    StringForm.all.map(form => (form.name, form.documents.map(form.bytes).map(Arrays.hashCode).hashCode)) ==== List(
      ("ascii-8", -561157047),
      ("ascii-32", 83863484),
      ("ascii-256", 757425935),
      ("single-quotes-32", -1555151563),
      ("korean-32", -155817664),
      ("emoji-32", 1532394382),
      ("escapes-32", 1401100439),
    )

  def testBytes: Result =
    Result.all(
      List(
        new String(StringForm.Ascii8.bytes(List("ab", "", "c")), StandardCharsets.UTF_8) ==== "\"ab\"\"\"\"c\"",
        new String(StringForm.SingleQuotes32.bytes(List("ab")), StandardCharsets.UTF_8) ==== "'ab'",
        new String(StringForm.Escapes32.bytes(List("a\nb")), StandardCharsets.UTF_8) ==== "\"a\\nb\"",
      )
    )

  def testNames: Result =
    Result.all(
      Result.assert(StringForm.fromName("x").isLeft) ::
        StringForm.all.map(form => StringForm.fromName(form.name) ==== Right(form))
    )

}
