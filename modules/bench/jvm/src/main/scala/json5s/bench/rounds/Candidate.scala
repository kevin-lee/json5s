package json5s.bench.rounds

import java.util.regex.Pattern

/** @param classPrefix
  *   the start of the full class names. `json5s.bench.Baseline` stands for `json5s.bench.BaselineReadBench`,
  *   `json5s.bench.BaselineReadStringBench` and one more class for each other name in [[Candidate.operations]]. A
  *   candidate does not need all of them.
  * @param jvmOptions
  *   more options for the JVM of this candidate
  */
final case class Candidate(name: String, classPrefix: String, jvmOptions: List[String])

object Candidate {

  /** It opens the internals of `String`. */
  private val flag: List[String] = List("--add-opens=java.base/java.lang=ALL-UNNAMED")

  /** The library, without and with the JVM flag. */
  private val library: List[Candidate] = List(
    Candidate("json5s", "json5s.bench.Json5s", Nil),
    Candidate("json5s-flag", "json5s.bench.Json5s", flag),
  )

  /** The frozen prototype, without and with the JVM flag. */
  val baselines: List[Candidate] = List(
    Candidate("baseline", "json5s.bench.Baseline", Nil),
    Candidate("baseline-flag", "json5s.bench.Baseline", flag),
  )

  /** The candidates of each run. A local file can add more. */
  val standard: List[Candidate] = library ++ baselines

  /** One candidate per line: the name, the class prefix and the JVM options, with spaces between them. */
  def parseAll(lines: List[String]): Either[String, List[Candidate]] = {
    val (errors, candidates) = lines
      .map(_.trim)
      .filterNot(line => line.isEmpty || line.startsWith("#"))
      .partitionMap(parse)
    errors.headOption.toLeft(candidates)
  }

  private def parse(line: String): Either[String, Candidate] =
    line.split("\\s+").toList match {
      case name :: classPrefix :: jvmOptions => Right(Candidate(name, classPrefix, jvmOptions))
      case _ => Left(s"expected a name and a class prefix, but found `$line`")
    }

  /** Selects candidates by name. No names select all candidates. */
  def select(candidates: List[Candidate], names: List[String]): Either[String, List[Candidate]] = {
    val known = candidates.map(_.name)
    (known.diff(known.distinct), names.diff(known)) match {
      case (twice :: _, _) => Left(s"two candidates have the name `$twice`")
      case (_, unknown :: _) => Left(s"unknown candidate `$unknown`, expected one of ${known.mkString(", ")}")
      case (Nil, Nil) =>
        Right(if (names.isEmpty) candidates else candidates.filter(candidate => names.contains(candidate.name)))
    }
  }

  /** Each operation has one benchmark class. */
  val operations: List[String] = List(
    "Read",
    "ReadByName",
    "ReadByNameJson5",
    "ReadDouble",
    "ReadInt",
    "ReadJson5",
    "ReadLong",
    "ReadString",
    "Skip",
    "SkipJson5",
    "Write",
    "WriteDouble",
    "WriteInt",
    "WriteLong",
    "WriteString",
  )

  implicit final class CandidateOps(private val candidate: Candidate) extends AnyVal {

    /** A regular expression for the full names of the benchmark methods. No names select all operations. */
    def benchmarks(names: List[String]): String = {
      val selected = if (names.isEmpty) operations else names
      s"^${Pattern.quote(candidate.classPrefix)}(${selected.mkString("|")})Bench\\."
    }
  }

}
