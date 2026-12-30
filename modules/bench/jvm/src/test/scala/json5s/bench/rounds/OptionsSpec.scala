package json5s.bench.rounds

import hedgehog.*
import hedgehog.runner.*

object OptionsSpec extends Properties {

  override def tests: List[Test] = List(
    example("no arguments give five rounds of all candidates", testNoArguments),
    example("all arguments", testAllArguments),
    example("wrong arguments are errors", testWrongArguments),
    example("the file with the local candidates", testCandidates),
    example("a line without a class prefix is an error", testWrongCandidate),
    example("the candidates are selected by name, in the order of the list", testSelect),
    example("unknown names and names that exist twice are errors", testWrongSelect),
  )

  def testNoArguments: Result =
    Arguments.parse(Nil) ==== Right(Arguments(5, Nil, Nil, None))

  def testAllArguments: Result =
    Arguments.parse(
      List("--rounds", "2", "--java-home", "/a", "--candidate", "x", "--java-home", "/b", "--candidate", "y") ++
        List("--local-candidates", "file")
    ) ==== Right(Arguments(2, List("/a", "/b"), List("x", "y"), Some("file")))

  def testWrongArguments: Result =
    Result.all(
      List(List("--rounds", "0"), List("--rounds", "x"), List("--rounds"), List("--other", "1"), List("x"))
        .map(args => Result.assert(Arguments.parse(args).isLeft).log(args.toString))
    )

  def testCandidates: Result =
    Candidate.parseAll(List("# a comment", "", "one  a.b.One", " two a.Two -Dx=1  --add-opens=m/p=ALL ")) ====
      Right(List(Candidate("one", "a.b.One", Nil), Candidate("two", "a.Two", List("-Dx=1", "--add-opens=m/p=ALL"))))

  def testWrongCandidate: Result =
    Candidate.parseAll(List("one a.One", "two")) ==== Left("expected a name and a class prefix, but found `two`")

  private val candidates = List("a", "b", "c").map(Candidate(_, "", Nil))

  def testSelect: Result =
    Result.all(
      List(
        Candidate.select(candidates, Nil) ==== Right(candidates),
        Candidate.select(candidates, List("c", "a")).map(_.map(_.name)) ==== Right(List("a", "c")),
      )
    )

  def testWrongSelect: Result =
    Result.all(
      List(
        Candidate.select(candidates, List("a", "x")) ==== Left("unknown candidate `x`, expected one of a, b, c"),
        Candidate.select(candidates ++ candidates.take(1), Nil) ==== Left("two candidates have the name `a`"),
      )
    )

}
