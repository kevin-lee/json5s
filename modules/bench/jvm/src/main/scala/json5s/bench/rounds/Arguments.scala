package json5s.bench.rounds

import scala.annotation.tailrec

/** @param javaHomes
  *   the Java versions to measure. Empty means the Java version that runs the program.
  * @param candidates
  *   the names of the candidates. Empty means all candidates.
  * @param operations
  *   the operations to measure, for example `ReadString`. Empty means all operations.
  * @param localCandidates
  *   the file with more candidates. It does not have to exist.
  */
final case class Arguments(
  rounds: Int,
  javaHomes: List[String],
  candidates: List[String],
  operations: List[String],
  localCandidates: Option[String],
)

object Arguments {

  val Usage: String =
    "options: [--rounds <number>] [--java-home <folder>]... [--candidate <name>]... [--operation <name>]... [--local-candidates <file>]"

  private val initial: Arguments =
    Arguments(rounds = 5, javaHomes = Nil, candidates = Nil, operations = Nil, localCandidates = None)

  def parse(args: List[String]): Either[String, Arguments] = parseRest(args, initial)

  @tailrec
  private def parseRest(args: List[String], parsed: Arguments): Either[String, Arguments] =
    args match {
      case Nil => Right(parsed)
      case "--rounds" :: value :: rest =>
        value.toIntOption.filter(_ > 0) match {
          case Some(rounds) => parseRest(rest, parsed.copy(rounds = rounds))
          case None => Left(s"--rounds needs a number above 0, but found `$value`")
        }
      case "--java-home" :: value :: rest => parseRest(rest, parsed.copy(javaHomes = parsed.javaHomes ++ List(value)))
      case "--candidate" :: value :: rest => parseRest(rest, parsed.copy(candidates = parsed.candidates ++ List(value)))
      case "--operation" :: value :: rest =>
        if (Candidate.operations.contains(value))
          parseRest(rest, parsed.copy(operations = parsed.operations ++ List(value)))
        else Left(s"unknown operation `$value`, expected one of ${Candidate.operations.mkString(", ")}")
      case "--local-candidates" :: value :: rest => parseRest(rest, parsed.copy(localCandidates = Some(value)))
      case other :: _ => Left(s"unknown option or missing value: `$other`. $Usage")
    }

}
