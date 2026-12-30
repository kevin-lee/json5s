import sbt.*

/** The libraries of the candidates that take part in the benchmarks on one machine only. */
object LocalCandidates {

  /** One library per line, as in sbt but without quotes, for example `org.example %% library % 1.2.3`. */
  def libraries(file: File): Seq[ModuleID] =
    if (file.exists)
      IO.readLines(file).map(_.trim).filterNot(line => line.isEmpty || line.startsWith("#")).map(library(file, _))
    else Nil

  private def library(file: File, line: String): ModuleID =
    line.split("\\s+").toList match {
      case organization :: "%%" :: name :: "%" :: version :: Nil => organization %% name % version
      case organization :: "%" :: name :: "%" :: version :: Nil => organization   % name % version
      case _ => sys.error(s"$file: expected `organization %% name % version`, but found `$line`")
    }

}
