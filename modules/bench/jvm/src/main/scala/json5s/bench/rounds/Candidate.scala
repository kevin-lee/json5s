package json5s.bench.rounds

/** @param classPrefix
  *   the start of the full class names. `json5s.bench.Baseline` stands for `json5s.bench.BaselineReadBench`,
  *   `json5s.bench.BaselineReadJson5Bench` and `json5s.bench.BaselineWriteBench`. A candidate does not need all three.
  * @param jvmOptions
  *   more options for the JVM of this candidate
  */
final case class Candidate(name: String, classPrefix: String, jvmOptions: List[String])

object Candidate {

  /** The frozen prototype, without and with the JVM flag that opens the internals of `String`. */
  val baselines: List[Candidate] = List(
    Candidate("baseline", "json5s.bench.Baseline", Nil),
    Candidate("baseline-flag", "json5s.bench.Baseline", List("--add-opens=java.base/java.lang=ALL-UNNAMED")),
  )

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

}
