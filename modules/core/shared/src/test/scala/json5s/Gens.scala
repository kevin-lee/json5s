package json5s

import hedgehog.*

/** Generators for the public types. */
object Gens {

  def unknownFields: Gen[UnknownFields] =
    Gen.element1[UnknownFields](UnknownFields.Skip, UnknownFields.Reject)

  def duplicateKeys: Gen[DuplicateKeys] =
    Gen.element1[DuplicateKeys](DuplicateKeys.Reject, DuplicateKeys.KeepLast)

  def positive: Gen[Int] = Gen.choice1(Gen.int(Range.linear(1, 200)), Gen.int(Range.constant(1, Int.MaxValue)))

  def notPositive: Gen[Int] = Gen.choice1(Gen.int(Range.linear(0, -200)), Gen.int(Range.constant(Int.MinValue, 0)))

  def maxDepth: Gen[MaxDepth] = positive.map(MaxDepth(_))

  /** It does not use the `with` methods, because a defect in one of them could hide itself in the tests. */
  def readOptions: Gen[ReadOptions] =
    for {
      unknownFields <- unknownFields
      duplicateKeys <- duplicateKeys
      maxDepth      <- maxDepth
    } yield ReadOptions(unknownFields, duplicateKeys, maxDepth)

  /** Text with many characters that a path must escape or put in brackets. */
  def text: Gen[String] = Gen.string(
    Gen.choice1(
      Gen.alphaNum,
      Gen.element1('$', '_', '.', '[', ']', '"', '\'', '\\', ' ', '\n', '\r', '\t', '한', 'é', '\u001b', '\u2028'),
      Gen.unicode,
    ),
    Range.linear(0, 20),
  )

  def pathStep: Gen[PathStep] = Gen.choice1(
    text.map(PathStep.field),
    Gen.string(Gen.alpha, Range.linear(1, 10)).map(PathStep.field),
    Gen.choice1(Gen.constant(0), positive).map(PathStep.index),
  )

  def jsonPath: Gen[JsonPath] = pathStep.list(Range.linear(0, 10)).map(JsonPath(_))

  /** Control characters and the two line ends of Unicode. */
  def breaksLine(c: Char): Boolean = Character.isISOControl(c) || "\u2028\u2029".contains(c.toString)

}
