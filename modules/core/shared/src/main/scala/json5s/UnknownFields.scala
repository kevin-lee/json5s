package json5s

/** What the reader does with a field that the type does not have. */
sealed trait UnknownFields
object UnknownFields {

  /** The reader skips the field, so a service can add fields without breaking old readers. */
  case object Skip extends UnknownFields

  /** The reader reports an error. This finds misspelled names, for example in a configuration file. */
  case object Reject extends UnknownFields

  def skip: UnknownFields   = Skip
  def reject: UnknownFields = Reject

}
