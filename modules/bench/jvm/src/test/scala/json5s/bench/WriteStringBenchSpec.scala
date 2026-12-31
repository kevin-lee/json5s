package json5s.bench

import hedgehog.*
import hedgehog.runner.*
import org.openjdk.jmh.annotations.{OperationsPerInvocation, Param}

import java.nio.charset.StandardCharsets

/** Runs the benchmark methods for writing strings without JMH, for each kind of text. */
object WriteStringBenchSpec extends Properties {

  override def tests: List[Test] = List(
    example("json5s writes the strings of each document", testWriteAll(() => new Json5sWriteStringBench)),
    example("the baseline writes the strings of each document", testWriteAll(() => new BaselineWriteStringBench)),
    example("JMH divides the time by the number of strings", testOperations),
    example("the kinds are all kinds of strings in double quotes", testKinds),
    example("each benchmark method writes a whole document", testWrite),
  )

  private val forms: List[StringForm] = StringForm.all.filterNot(_.name.startsWith("single-quotes"))

  private def expected(strings: List[String]): String =
    strings.map(string => s"""${string.replace("\n", "\\n")}","""").mkString

  private def text(bench: WriteStringBench): String = new String(bench.result(), StandardCharsets.UTF_8)

  private def testWriteAll(newBench: () => WriteStringBench): Result =
    Result.all(for {
      form    <- forms
      strings <- form.documents.take(2)
    } yield {
      val bench = newBench()
      bench.writeDocument(strings.toArray)
      (text(bench) ==== expected(strings)).log(form.name)
    })

  def testOperations: Result =
    classOf[WriteStringBench]
      .getMethods
      .toList
      .flatMap(method => Option(method.getAnnotation(classOf[OperationsPerInvocation])))
      .map(_.value) ==== List(StringForm.StringsPerDocument)

  def testKinds: Result =
    classOf[WriteStringBench]
      .getDeclaredFields
      .toList
      .flatMap(field => Option(field.getAnnotation(classOf[Param])))
      .flatMap(_.value) ==== forms.map(_.name)

  /** The first call takes the second document. */
  def testWrite: Result = {
    val bench = new Json5sWriteStringBench
    bench.kind = StringForm.Escapes32.name
    bench.setup()
    bench.write()
    text(bench) ==== expected(StringForm.Escapes32.documents.slice(1, 2).flatten)
  }

}
