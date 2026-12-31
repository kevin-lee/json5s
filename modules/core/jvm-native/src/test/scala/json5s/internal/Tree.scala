package json5s.internal

/** A value of any shape, for the tests. */
sealed trait Tree
object Tree {

  /** The bits of the double, so that -0.0 differs from 0.0, and `NaN` is equal to `NaN`. */
  final case class Number(bits: Long) extends Tree
  final case class Text(value: String) extends Tree
  final case class Bool(value: Boolean) extends Tree
  case object Null extends Tree
  final case class Arr(elements: List[Tree]) extends Tree
  final case class Obj(fields: List[(String, Tree)]) extends Tree

  def number(value: Double): Tree = Number(java.lang.Double.doubleToLongBits(value))

  /** Reads the next value with the methods of [[Reader]]. */
  def read(reader: Reader, rules: Rules): Tree =
    reader.nextByte.toChar match {
      case '{' =>
        val fields  = List.newBuilder[(String, Tree)]
        var hasNext = reader.openObject()
        while (hasNext) {
          val key = reader.readKey()
          fields += key -> read(reader, rules)
          hasNext = reader.nextField()
        }
        Obj(fields.result())
      case '[' =>
        val elements = List.newBuilder[Tree]
        var hasNext  = reader.openArray()
        while (hasNext) {
          elements += read(reader, rules)
          hasNext = reader.nextElement()
        }
        Arr(elements.result())
      case '"' => Text(reader.readString())
      case '\'' if rules == Rules.json5 => Text(reader.readString())
      case 't' | 'f' => Bool(reader.readBoolean())
      case 'n' => if (reader.readNull()) Null else Text("no null")
      case c if "-0123456789".indexOf(c.toInt) >= 0 => number(reader.readDouble())
      case c if rules == Rules.json5 && "+.IN".indexOf(c.toInt) >= 0 => number(reader.readDouble())
      case _ => throw new ReadFailure(reader.position, "expected a value")
    }

}
