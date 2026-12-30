package json5s.bench

import hedgehog.*
import hedgehog.runner.*
import org.openjdk.jmh.annotations.OperationsPerInvocation

import java.nio.charset.StandardCharsets
import java.util.Arrays

/** Runs the benchmark methods for numbers without JMH, for each kind of number. */
object ReadNumberBenchSpec extends Properties {

  override def tests: List[Test] = List(
    example("json5s reads the integers of each document", testInts(() => new Json5sReadIntBench)),
    example("the baseline reads the integers of each document", testInts(() => new BaselineReadIntBench)),
    example("json5s reads the longs of each document", testLongs(() => new Json5sReadLongBench)),
    example("the baseline reads the longs of each document", testLongs(() => new BaselineReadLongBench)),
    example("json5s reads the doubles of each document", testDoubles(() => new Json5sReadDoubleBench)),
    example("the baseline reads the doubles of each document", testDoubles(() => new BaselineReadDoubleBench)),
    example("the number of digits of each kind", testDigits),
    example("JMH divides the time by the number of numbers", testOperations),
    example("the documents stay the same", testHash),
    example("a document is its numbers", testBytes),
    example("each form has its own name, and an unknown name is an error", testNames),
  )

  private def testAll[A](
    forms: List[NumberForm],
    load: Array[Byte] => Unit,
    read: () => A,
    parse: String => A
  ): Result =
    Result.all(for {
      form    <- forms
      numbers <- form.documents.take(2)
    } yield {
      load(form.bytes(numbers))
      (numbers.map(_ => read()) ==== numbers.map(parse)).log(form.name)
    })

  private def testInts(newBench: () => ReadIntBench): Result = {
    val bench = newBench()
    testAll(NumberForm.ints, bench.load, () => bench.readInt(), _.toInt)
  }

  private def testLongs(newBench: () => ReadLongBench): Result = {
    val bench = newBench()
    testAll(NumberForm.longs, bench.load, () => bench.readLong(), _.toLong)
  }

  private def testDoubles(newBench: () => ReadDoubleBench): Result = {
    val bench = newBench()
    testAll(NumberForm.doubles, bench.load, () => bench.readDouble(), java.lang.Double.parseDouble)
  }

  def testDigits: Result =
    Result.all(
      List[(NumberForm, String)](
        NumberForm.Digits1To2 -> "-[1-9][0-9]?",
        NumberForm.Digits1To9 -> "-[1-9][0-9]{0,8}",
        NumberForm.Digits10   -> "-[1-9][0-9]{9}",
        NumberForm.Digits19   -> "-[1-8][0-9]{18}",
        NumberForm.Price      -> "-[0-9]{1,4}\\.[0-9]{2}",
        NumberForm.Digits17   -> "-0\\.[0-9]{10,18}",
        NumberForm.Exponent   -> "-[1-9]\\.[1-9][0-9]{14}e-?[0-9]{1,2}",
      ).map {
        case (form, pattern) => (form.documents.flatten.filterNot(_.matches(pattern)) ==== Nil).log(form.name)
      }
    )

  def testOperations: Result =
    List(classOf[ReadIntBench], classOf[ReadLongBench], classOf[ReadDoubleBench])
      .flatMap(_.getMethods)
      .flatMap(method => Option(method.getAnnotation(classOf[OperationsPerInvocation])))
      .map(_.value) ==== List.fill(3)(NumberForm.NumbersPerDocument)

  /** New numbers compare with old numbers only when the documents are the same. */
  def testHash: Result =
    NumberForm.all.map(form => (form.name, form.documents.map(form.bytes).map(Arrays.hashCode).hashCode)) ==== List(
      ("digits-1-2", 651905173),
      ("digits-1-9", -1772419289),
      ("digits-10", -1440934784),
      ("digits-19", 947419663),
      ("price", 1810377699),
      ("digits-16-17", -711216173),
      ("exponent", -765203023),
    )

  def testBytes: Result =
    new String(NumberForm.Price.bytes(List("-1.25", "-3")), StandardCharsets.UTF_8) ==== "-1.25-3"

  def testNames: Result =
    Result.all(
      Result.assert(NumberForm.fromName("x").isLeft) ::
        NumberForm.all.map(form => NumberForm.fromName(form.name) ==== Right(form))
    )

}
