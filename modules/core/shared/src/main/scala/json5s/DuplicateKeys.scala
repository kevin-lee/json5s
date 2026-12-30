package json5s

/** What the reader does when an object has the same key more than once. */
sealed trait DuplicateKeys
object DuplicateKeys {

  /** The reader reports an error. Two parsers can read duplicate keys differently, and attackers use that. */
  case object Reject extends DuplicateKeys

  /** The reader uses the last value. */
  case object KeepLast extends DuplicateKeys

  def reject: DuplicateKeys   = Reject
  def keepLast: DuplicateKeys = KeepLast

}
