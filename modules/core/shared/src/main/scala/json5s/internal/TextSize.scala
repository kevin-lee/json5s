package json5s.internal

/** The length of the longest text of each type. A caller reserves this space before it writes the value.
  *
  * '''Not stable.''' It is public only for generated code, as the `Writer`.
  */
object TextSize {

  /** The length of `-2147483648`. */
  final val MostIntBytes = 11

  /** The length of `-9223372036854775808`. */
  final val MostLongBytes = 20

  /** The length of `-0.0000015932934140125667`: a sign, `0.`, 5 zeros and 17 digits. */
  final val MostDoubleBytes = 25

  /** The length of `false`. */
  final val MostBooleanBytes = 5

}
