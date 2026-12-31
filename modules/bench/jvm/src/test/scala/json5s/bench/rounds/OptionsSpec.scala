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
    example("json5s and the baseline take part in each run, without and with the flag", testStandard),
    example("each operation of a candidate is a benchmark class", testBenchmarks),
  )

  def testNoArguments: Result =
    Arguments.parse(Nil) ==== Right(Arguments(5, Nil, Nil, Nil, None))

  def testAllArguments: Result =
    Arguments.parse(
      List("--rounds", "2", "--java-home", "/a", "--candidate", "x", "--java-home", "/b", "--candidate", "y") ++
        List("--operation", "Read", "--operation", "ReadString", "--local-candidates", "file")
    ) ==== Right(Arguments(2, List("/a", "/b"), List("x", "y"), List("Read", "ReadString"), Some("file")))

  def testWrongArguments: Result =
    Result.all(
      List(
        List("--rounds", "0"),
        List("--rounds", "x"),
        List("--rounds"),
        List("--other", "1"),
        List("x"),
        List("--operation", "x")
      )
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

  def testStandard: Result =
    Candidate.standard.map(candidate => (candidate.name, candidate.jvmOptions)) ==== List(
      ("json5s", Nil),
      ("json5s-flag", List("--add-opens=java.base/java.lang=ALL-UNNAMED")),
      ("baseline", Nil),
      ("baseline-flag", List("--add-opens=java.base/java.lang=ALL-UNNAMED")),
    )

  def testBenchmarks: Result = {
    val candidate = Candidate("x", "a.B", Nil)
    val pattern   = candidate.benchmarks(Nil)
    val one       = candidate.benchmarks(List("Read"))
    Result.all(
      List(
        "a.BReadBench.read",
        "a.BReadByNameBench.read",
        "a.BReadByNameJson5Bench.read",
        "a.BReadDoubleBench.read",
        "a.BReadIntBench.read",
        "a.BReadJson5Bench.read",
        "a.BReadLongBench.read",
        "a.BReadStringBench.read",
        "a.BSkipBench.skip",
        "a.BSkipJson5Bench.skip",
        "a.BWriteBench.write",
        "a.BWriteDoubleBench.write",
        "a.BWriteIntBench.write",
        "a.BWriteLongBench.write",
        "a.BWriteStringBench.write",
      )
        .map(name => Result.assert(pattern.r.findFirstIn(name).isDefined).log(name)) ++
        List("a.BOtherBench.read", "aXBReadBench.read", "x.a.BReadBench.read", "a.BReadBenchmark.read")
          .map(name => (pattern.r.findFirstIn(name) ==== None).log(name)) ++
        List(
          one.r.findFirstIn("a.BReadBench.read").isDefined ==== true,
          one.r.findFirstIn("a.BWriteBench.write") ==== None
        )
    )
  }

}
