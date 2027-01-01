package json5s.internal

/** Writes one number with [[Writer]]. The other platforms also check the array here. */
object NumberText {

  def int(value: Int): Either[String, String] = write(Rules.json, TextSize.MostIntBytes, _.writeInt(value))

  def long(value: Long): Either[String, String] = write(Rules.json, TextSize.MostLongBytes, _.writeLong(value))

  def double(value: Double, rules: Rules): Either[String, String] =
    write(rules, TextSize.MostDoubleBytes, _.writeDouble(value))

  /** The text, or a message when it has more than `most` characters. */
  private def write(rules: Rules, most: Int, writeNumber: Writer => Unit): Either[String, String] = {
    val writer = new Writer
    writer.start(rules)
    writeNumber(writer)
    val text   = writer.toText
    if (text.length > most) Left(s"the text has ${text.length.toString} characters") else Right(text)
  }

}
