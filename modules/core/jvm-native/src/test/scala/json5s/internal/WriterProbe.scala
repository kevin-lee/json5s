package json5s.internal

/** A [[Writer]] whose first array ends with guard bytes, so that a test sees each store after the checked space.
  *
  * The guard bytes are inside the array, because nothing checks the bounds on Scala Native.
  *
  * @param room
  *   the number of bytes that a caller can reserve before the writer needs a new array
  */
final class WriterProbe(room: Int, rules: Rules) {

  private val Guard: Byte = 0x55.toByte
  private val last        = room + WriterBase.SpareBytes
  private val first       = Array.fill(last + 64)(Guard)

  val writer: Writer = new Writer(first, room)
  writer.start(rules)

  def hasFirstArray: Boolean = writer.array eq first

  /** The places after the checked space that a store changed. */
  def changed: List[Int] = first.indices.drop(last).filter(first(_) != Guard).map(_ - last).toList

  def bytes: List[Byte] = writer.toBytes.toList

}
