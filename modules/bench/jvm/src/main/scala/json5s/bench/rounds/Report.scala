package json5s.bench.rounds

object Report {

  /** A Markdown table with one row for each workload and candidate. */
  def table(summaries: List[Summary], candidates: List[Candidate]): List[String] = {
    val workloads = summaries.map(_.workload).distinct.sortBy(workload => (workload.operation, workload.kind))
    val rows      = for {
      workload  <- workloads
      candidate <- candidates
      summary   <- summaries.filter(s => Set((workload, candidate.name)).contains((s.workload, s.candidate)))
    } yield row(summary)
    List(
      "| Operation | Documents | Candidate | Best ns | Median ns | Median above best | Bytes |",
      "|---|---|---|---:|---:|---:|---:|",
    ) ++ rows
  }

  private def row(summary: Summary): String =
    summary match {
      case Summary(Workload(operation, kind), candidate, best, median, bytes) =>
        val aboveBest = (median / best - 1) * 100
        f"| $operation | $kind | $candidate | $best%.1f | $median%.1f | $aboveBest%.0f%% | $bytes%.0f |"
    }

}
