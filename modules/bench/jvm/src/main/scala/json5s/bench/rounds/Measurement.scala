package json5s.bench.rounds

/** One document form for one operation, for example `Read` and `compact`. */
final case class Workload(operation: String, kind: String)

/** What one new JVM measured for one candidate and one workload. */
final case class Measurement(workload: Workload, candidate: String, iterations: List[Double], bytes: Double)

/** `best` is the best iteration of all rounds. `median` is the median of the best iterations of the rounds. */
final case class Summary(workload: Workload, candidate: String, best: Double, median: Double, bytes: Double)

object Summary {

  /** One summary for each candidate and workload, in the order of their first measurement. */
  def of(measurements: List[Measurement]): List[Summary] =
    measurements
      .map(measurement => (measurement.workload, measurement.candidate))
      .distinct
      .flatMap {
        case (workload, candidate) =>
          val same = Set((workload, candidate))
          summary(workload, candidate, measurements.filter(m => same.contains((m.workload, m.candidate))))
      }

  private def summary(workload: Workload, candidate: String, rounds: List[Measurement]): Option[Summary] =
    for {
      best        <- rounds.flatMap(_.iterations).minOption
      roundMedian <- median(rounds.flatMap(_.iterations.minOption))
      bytes       <- median(rounds.map(_.bytes))
    } yield Summary(workload, candidate, best, roundMedian, bytes)

  def median(values: List[Double]): Option[Double] = {
    val sorted = values.sorted
    for {
      low  <- sorted.lift((sorted.size - 1) / 2)
      high <- sorted.lift(sorted.size / 2)
    } yield (low + high) / 2
  }

}
