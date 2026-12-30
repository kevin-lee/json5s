package json5s

/** The highest number of objects and arrays that can be open at the same time. It is always at least 1.
  *
  * With `MaxDepth(1)`, the reader accepts an array of numbers and rejects an array of arrays.
  *
  * There is no upper limit. Each level needs space on the stack, so a document can overflow the stack when the number is
  * very large. On Scala Native, that can end the process.
  */
final case class MaxDepth private (value: Int)
object MaxDepth {

  /** Makes a limit from a constant, for example `MaxDepth(64)`.
    *
    * It never fails: zero and negative numbers become 1, the strictest limit. So `MaxDepth(0)` is equal to
    * `MaxDepth(1)`, and it does not mean "no limit". For a number that is not a constant, use [[fromInt]].
    */
  def apply(value: Int): MaxDepth = new MaxDepth(Math.max(1, value))

  /** Checks a number, for example from a configuration file. Zero and negative numbers give a `Left` with a message. */
  def fromInt(value: Int): Either[String, MaxDepth] =
    Either.cond(value >= 1, MaxDepth(value), s"MaxDepth must be at least 1, but it was ${value.toString}")

}
