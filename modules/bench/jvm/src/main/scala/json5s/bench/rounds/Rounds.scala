package json5s.bench.rounds

import org.openjdk.jmh.profile.GCProfiler
import org.openjdk.jmh.results.RunResult
import org.openjdk.jmh.runner.Runner
import org.openjdk.jmh.runner.options.{OptionsBuilder, VerboseMode}

import java.nio.file.{Files, Path}
import java.util.regex.Pattern
import scala.jdk.CollectionConverters.*

/** Measures all candidates in several rounds. Each workload of each candidate gets a new JVM in each round, because the
  * same code can run at two speeds in two JVMs.
  */
object Rounds {

  def main(args: Array[String]): Unit =
    (for {
      arguments  <- Arguments.parse(args.toList)
      local      <- localCandidates(arguments.localCandidates.map(Path.of(_)))
      candidates <- Candidate.select(Candidate.baselines ++ local, arguments.candidates)
    } yield javaHomes(arguments).foreach(measure(_, arguments.rounds, candidates)))
      .fold(exitWithError, identity)

  private def exitWithError(message: String): Unit = {
    System.err.println(message)
    sys.exit(1)
  }

  private def localCandidates(file: Option[Path]): Either[String, List[Candidate]] =
    file
      .filter(Files.exists(_))
      .fold[Either[String, List[Candidate]]](Right(Nil))(existing =>
        Candidate
          .parseAll(Files.readAllLines(existing).asScala.toList)
          .left
          .map(error => s"${existing.toString}: $error")
      )

  private def javaHomes(arguments: Arguments): List[String] =
    if (arguments.javaHomes.isEmpty) List(System.getProperty("java.home")) else arguments.javaHomes

  private def measure(javaHome: String, rounds: Int, candidates: List[Candidate]): Unit = {
    println(s"\n# $javaHome\n")
    val measurements = for {
      (order, index) <- Schedule.rounds(candidates, rounds).zipWithIndex
      candidate      <- order
      measurement    <- measureCandidate(javaHome, candidate)
    } yield {
      val times = measurement.iterations.map(time => f"$time%.1f").mkString(" ")
      println(
        s"round ${(index + 1).toString} ${candidate.name} ${measurement.workload.operation} ${measurement.workload.kind}: $times"
      )
      measurement
    }
    println()
    Report.table(Summary.of(measurements), candidates).foreach(println)
  }

  private def measureCandidate(javaHome: String, candidate: Candidate): List[Measurement] = {
    val options = new OptionsBuilder()
      .include(s"^${Pattern.quote(candidate.classPrefix)}(Read|ReadJson5|Write)Bench\\.")
      .jvm(Path.of(javaHome, "bin", "java").toString)
      .jvmArgsAppend(candidate.jvmOptions*)
      .addProfiler(classOf[GCProfiler])
      .shouldFailOnError(true)
      .verbosity(VerboseMode.SILENT)
      .build()
    new Runner(options).run().asScala.toList.map(measurement(candidate, _))
  }

  private def measurement(candidate: Candidate, result: RunResult): Measurement = {
    val operation =
      result.getParams.getBenchmark.stripPrefix(candidate.classPrefix).replaceFirst("Bench\\..*$", "")
    Measurement(
      Workload(operation, result.getParams.getParam("kind")),
      candidate.name,
      result.getAggregatedResult.getIterationResults.asScala.toList.map(_.getPrimaryResult.getScore),
      result.getSecondaryResults.asScala.get("gc.alloc.rate.norm").fold(Double.NaN)(_.getScore),
    )
  }

}
