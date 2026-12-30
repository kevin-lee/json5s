package json5s.bench.rounds

import hedgehog.*
import hedgehog.runner.*

object ScheduleSpec extends Properties {

  override def tests: List[Test] = List(
    example("three candidates in four rounds", testExample),
    property("each candidate runs once in each round", testOncePerRound),
    property("in as many rounds as candidates, each candidate has each place once", testEachPlace),
  )

  def testExample: Result =
    Schedule.rounds(List("a", "b", "c"), 4) ====
      List(List("a", "b", "c"), List("b", "c", "a"), List("c", "a", "b"), List("a", "b", "c"))

  def testOncePerRound: Property =
    for {
      candidates <- Gen.int(Range.linear(0, 8)).map(List.range(0, _)).log("candidates")
      count      <- Gen.int(Range.linear(0, 20)).log("count")
    } yield Schedule.rounds(candidates, count).map(_.sorted) ==== List.fill(count)(candidates)

  def testEachPlace: Property =
    for {
      candidates <- Gen.int(Range.linear(1, 8)).map(List.range(0, _)).log("candidates")
    } yield Schedule.rounds(candidates, candidates.size).transpose.map(_.sorted) ==== candidates.map(_ => candidates)

}
