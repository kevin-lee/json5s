package json5s.internal

import hedgehog.*
import json5s.PathStep

/** Documents with one error. The generator knows the place, so a test does not need [[Locate]] to know the right path. */
object BrokenDocumentGens {

  /** @param before the text before the error
    * @param after the text that starts at the error
    * @param steps the path of the error
    * @param message the message of the reader
    */
  final case class Broken(before: String, after: String, steps: List[PathStep], message: String) {
    def text: String = before + after
  }

  /** An object or array that is open, with all its items before the error. */
  sealed private trait Level
  private object Level {

    /** @param before the brace, the complete fields and their commas */
    final case class InObject(before: String, key: DocumentGens.Key, colon: String) extends Level

    /** @param before the bracket, the complete elements and their commas */
    final case class InArray(before: String, index: Int) extends Level
  }
  import Level.*

  private def space(rules: Rules): Gen[String] =
    if (rules == Rules.json) DocumentGens.space else DocumentGens.json5Space

  private def field(rules: Rules): Gen[String] =
    for {
      key   <- DocumentGens.key(rules)
      left  <- DocumentGens.spaced(rules, key.text)
      value <- DocumentGens.value(rules, 1)
      right <- DocumentGens.spaced(rules, value.text)
    } yield s"$left:$right,"

  private def element(rules: Rules): Gen[String] =
    for {
      value <- DocumentGens.value(rules, 1)
      text  <- DocumentGens.spaced(rules, value.text)
    } yield s"$text,"

  private def inObject(rules: Rules): Gen[Level] =
    for {
      fields <- field(rules).list(Range.linear(0, 3))
      left   <- space(rules)
      key    <- DocumentGens.key(rules)
      colon  <- DocumentGens.spaced(rules, ":")
    } yield InObject(fields.mkString("{", "", left), key, colon)

  private def inArray(rules: Rules): Gen[Level] =
    for {
      elements <- element(rules).list(Range.linear(0, 3))
      left     <- space(rules)
    } yield InArray(elements.mkString("[", "", left), elements.length)

  private def textOf(level: Level): String = level match {
    case InObject(before, key, colon) => before + key.text + colon
    case InArray(before, _) => before
  }

  private def stepOf(level: Level): PathStep = level match {
    case InObject(_, key, _) => PathStep.field(key.name)
    case InArray(_, index) => PathStep.index(index)
  }

  /** The place where a value should start. */
  private def atValue(rules: Rules, before: String, steps: List[PathStep]): Gen[Broken] =
    for {
      value  <- DocumentGens.value(rules, 1)
      space  <- space(rules)
      text   <- StringGens.text(StringGens.mixed)
      closed <- Gen.element1("", "]", "}\n", ",\r\n1")
      broken <- Gen.element1(
                  Broken(before, s"?$closed", steps, "expected a value"),
                  Broken(before, "", steps, "expected a value"),
                  Broken(s"$before-", s"x$closed", steps, "expected a digit"),
                  Broken(s"${before}1e", s"$closed\n", steps, "expected a digit"),
                  Broken(s"${before}0", s"1$closed", steps, "expected no digit after a leading 0"),
                  Broken(s"${before}tr", s"ee$closed", steps, "expected true"),
                  Broken(s"$before\"${text.source}\\", s"1\"$closed", steps, "expected a valid escape"),
                  Broken(s"$before\"${text.source}\\u00", s"zz\"$closed", steps, "expected a hexadecimal digit"),
                  Broken(s"$before\"${text.source}", "", steps, "expected the end of the string"),
                  // a separator is missing after the value
                  Broken(
                    before + value.text + space,
                    "\"next\"",
                    steps,
                    steps.lastOption match {
                      case Some(PathStep.Field(_)) => "expected , or }"
                      case Some(PathStep.Index(_)) => "expected , or ]"
                      case None => "expected the end of the input"
                    },
                  ),
                )
    } yield broken

  /** The place of a key. `outside` is the path of the object. */
  private def atKey(before: String, outside: List[PathStep], level: InObject): Gen[Broken] = {
    val start = before + level.before
    val key   = level.key.text
    val inKey = s"$start${key.dropRight(1)}"
    Gen.element(
      Broken(start, "5: 1}", outside, "expected a key"),
      List(Broken(start + key, "= 1}", outside :+ PathStep.field(level.key.name), "expected :")) ++
        (if (key.endsWith("\"") || key.endsWith("'"))
           List(
             Broken(s"$inKey\\", s"1${key.takeRight(1)}: 1}", outside, "expected a valid escape"),
             Broken(inKey, "", outside, "expected the end of the string"),
           )
         else
           List(
             Broken(s"$start$key", "\\u0020: 1}", outside, "expected an escape for a character of a name"),
             Broken(s"$start$key\\", "x: 1}", outside, "expected u after \\"),
             Broken(s"$start$key\\u00", "g0: 1}", outside, "expected a hexadecimal digit"),
           )),
    )
  }

  def broken(rules: Rules): Gen[Broken] =
    for {
      left   <- space(rules)
      levels <- Gen.choice1(inObject(rules), inArray(rules)).list(Range.linear(0, 5))
      before = levels.map(textOf).mkString(left, "", "")
      steps  = levels.map(stepOf)
      result <- levels.lastOption match {
                  case Some(level: InObject) =>
                    Gen.choice1(
                      atValue(rules, before, steps),
                      atKey(levels.init.map(textOf).mkString(left, "", ""), steps.init, level),
                    )
                  case Some(InArray(_, _)) | None => atValue(rules, before, steps)
                }
    } yield result

}
