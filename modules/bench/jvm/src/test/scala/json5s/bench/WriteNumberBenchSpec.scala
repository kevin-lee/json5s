package json5s.bench

import hedgehog.*
import hedgehog.runner.*
import org.openjdk.jmh.annotations.{OperationsPerInvocation, Param}

/** Runs the benchmark methods for writing numbers without JMH, for each kind of number. */
object WriteNumberBenchSpec extends Properties {

  override def tests: List[Test] = List(
    example("json5s writes the integers of each document", testInts(() => new Json5sWriteIntBench)),
    example("the baseline writes the integers of each document", testInts(() => new BaselineWriteIntBench)),
    example("json5s writes the longs of each document", testLongs(() => new Json5sWriteLongBench)),
    example("the baseline writes the longs of each document", testLongs(() => new BaselineWriteLongBench)),
    example("both write the same bytes for doubles, and they read back", testDoubles),
    example("JMH divides the time by the number of numbers", testOperations),
    example("each benchmark method writes a whole document", testWrite),
  )

  private val kinds: List[(Class[?], List[String])] = List[(Class[?], List[String])](
    classOf[WriteIntBench]    -> NumberForm.ints.map(_.name),
    classOf[WriteLongBench]   -> NumberForm.longs.map(_.name),
    classOf[WriteDoubleBench] -> (NumberForm.Digits1To9 :: NumberForm.doubles).map(_.name),
  )

  private def kindsOf(benchClass: Class[?]): List[String] =
    kinds.collect { case (known, names) if known.isAssignableFrom(benchClass) => names }.flatten

  private def testIntegers(benchClass: Class[?])(write: List[String] => String): Result =
    Result.all(
      for {
        kind    <- kindsOf(benchClass)
        numbers <- WriteNumberBench.numbers(kind).take(2)
      } yield (write(numbers) ==== numbers.mkString).log(kind)
    )

  private def testInts(newBench: () => WriteIntBench): Result = {
    val bench = newBench()
    testIntegers(bench.getClass)(numbers => bench.textOf(numbers.map(_.toInt).toArray))
  }

  private def testLongs(newBench: () => WriteLongBench): Result = {
    val bench = newBench()
    testIntegers(bench.getClass)(numbers => bench.textOf(numbers.map(_.toLong).toArray))
  }

  def testDoubles: Result = {
    val library  = new Json5sWriteDoubleBench
    val baseline = new BaselineWriteDoubleBench
    Result.all(
      for {
        kind    <- kindsOf(classOf[WriteDoubleBench])
        numbers <- WriteNumberBench.numbers(kind).take(2).map(_.map(_.toDouble))
      } yield Result
        .all(
          List(
            library.textOf(numbers.toArray) ==== baseline.textOf(numbers.toArray),
            numbers.map(number => library.textOf(Array(number)).toDouble) ==== numbers,
            numbers.map(number => library.textOf(Array(number))).mkString ==== library.textOf(numbers.toArray),
          )
        )
        .log(kind)
    )
  }

  def testOperations: Result =
    kinds
      .map(_._1)
      .flatMap(_.getMethods)
      .flatMap(method => Option(method.getAnnotation(classOf[OperationsPerInvocation])))
      .map(_.value) ==== List.fill(3)(NumberForm.NumbersPerDocument)

  /** The first call takes the second document. The kinds of the annotation are the kinds that the other tests use. */
  def testWrite: Result = {
    val bench    = new Json5sWriteIntBench
    bench.kind = NumberForm.Digits1To2.name
    bench.setup()
    val expected = WriteNumberBench.numbers(bench.kind).slice(1, 2).flatten.mkString.length
    Result.all(
      (bench.write() ==== expected) ::
        kinds.map {
          case (benchClass, names) =>
            benchClass
              .getDeclaredFields
              .toList
              .flatMap(field => Option(field.getAnnotation(classOf[Param])))
              .flatMap(_.value) ==== names
        }
    )
  }

}
