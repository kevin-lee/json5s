package json5s.bench.rounds

import hedgehog.*
import hedgehog.runner.*

object SummarySpec extends Properties {

  override def tests: List[Test] = List(
    example("the best value and the median of the best values of the rounds", testSummary),
    example("a candidate without iterations has no summary", testNoIterations),
    example("the table has the workloads in order and the candidates in the given order", testTable),
    property("the median has as many values below it as above it", testMedian),
    property("the best value is the minimum of all iterations and never above the median", testBest),
  )

  private val read  = Workload("Read", "compact")
  private val write = Workload("Write", "compact")

  /** The best values of the rounds are 3, 1 and 2. The other iterations must not change the median. */
  private val measurements = List(
    Measurement(write, "b", List(7.4), 10),
    Measurement(read, "a", List(300, 900), 10),
    Measurement(read, "b", List(50, 60), 20),
    Measurement(read, "a", List(800, 100), 10),
    Measurement(read, "a", List(200, 200), 10),
  )

  def testSummary: Result =
    Summary.of(measurements) ==== List(
      Summary(write, "b", 7.4, 7.4, 10),
      Summary(read, "a", 100, 200, 10),
      Summary(read, "b", 50, 50, 20),
    )

  def testNoIterations: Result =
    Summary.of(List(Measurement(read, "a", Nil, 10))) ==== Nil

  def testTable: Result =
    Report
      .table(Summary.of(measurements), List("a", "b").map(Candidate(_, "", Nil)))
      .drop(2) ==== List(
      "| Read | compact | a | 100.0 | 200.0 | 100% | 10 |",
      "| Read | compact | b | 50.0 | 50.0 | 0% | 20 |",
      "| Write | compact | b | 7.4 | 7.4 | 0% | 10 |",
    )

  private val genTimes: Gen[List[Double]] =
    Gen.double(Range.linearFrac(1, 1000)).list(Range.linear(1, 9))

  def testMedian: Property =
    for {
      times <- genTimes.log("times")
    } yield Summary.median(times) match {
      case Some(median) => times.count(_ < median) ==== times.count(_ > median)
      case None => Result.failure.log("no median")
    }

  def testBest: Property =
    for {
      rounds <- genTimes.list(Range.linear(1, 6)).log("rounds")
    } yield Summary.of(rounds.map(Measurement(read, "a", _, 0))) match {
      case summary :: Nil =>
        Result.all(
          List(
            Result.assert(rounds.flatten.forall(_ >= summary.best)),
            Result.assert(rounds.flatten.contains(summary.best)),
            Result.assert(summary.best <= summary.median),
          )
        )
      case other => Result.failure.log(other.toString)
    }

}
