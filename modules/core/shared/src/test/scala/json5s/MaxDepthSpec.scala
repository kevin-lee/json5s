package json5s

import hedgehog.*
import hedgehog.runner.*

object MaxDepthSpec extends Properties {

  override def tests: List[Test] = List(
    property("a positive number stays as it is", testPositive),
    property("zero and negative numbers become 1", testNotPositive),
    property("fromInt accepts a positive number", testFromIntPositive),
    property("fromInt rejects zero and negative numbers", testFromIntNotPositive),
    example("the numbers around the limit", testLimit),
  )

  def testPositive: Property =
    for {
      n <- Gens.positive.log("n")
    } yield MaxDepth(n).value ==== n

  def testNotPositive: Property =
    for {
      n <- Gens.notPositive.log("n")
    } yield MaxDepth(n) ==== MaxDepth(1)

  def testFromIntPositive: Property =
    for {
      n <- Gens.positive.log("n")
    } yield MaxDepth.fromInt(n) ==== Right(MaxDepth(n))

  def testFromIntNotPositive: Property =
    for {
      n <- Gens.notPositive.log("n")
    } yield MaxDepth.fromInt(n) ==== Left(s"MaxDepth must be at least 1, but it was ${n.toString}")

  def testLimit: Result =
    Result.all(
      List(
        List(Int.MinValue, -1, 0, 1, 2, Int.MaxValue).map(MaxDepth(_).value) ==== List(1, 1, 1, 1, 2, Int.MaxValue),
        MaxDepth.fromInt(0) ==== Left("MaxDepth must be at least 1, but it was 0"),
        MaxDepth.fromInt(1).map(_.value) ==== Right(1),
      )
    )

}
