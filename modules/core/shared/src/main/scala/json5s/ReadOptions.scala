package json5s

/** The options for reading a document. Start with [[ReadOptions.json]] or [[ReadOptions.json5]] and change a copy:
  *
  * {{{
  * ReadOptions.json5.withUnknownFields(UnknownFields.Reject).withMaxDepth(MaxDepth(64))
  * }}}
  *
  * The options do not choose the format. The entry point does that. Only the library can construct this type or match on
  * its fields, so a later version can add an option.
  */
final case class ReadOptions private[json5s] (
  unknownFields: UnknownFields,
  duplicateKeys: DuplicateKeys,
  maxDepth: MaxDepth,
)
object ReadOptions {

  /** The defaults for JSON: skip unknown fields, reject duplicate keys, and allow at most 128 levels. */
  val json: ReadOptions = new ReadOptions(UnknownFields.Skip, DuplicateKeys.Reject, MaxDepth(128))

  /** The defaults for JSON5. They are the same as for JSON. */
  val json5: ReadOptions = json

  private[json5s] def unapply(options: ReadOptions): Some[ReadOptions] = Some(options)

  implicit final class ReadOptionsOps(private val options: ReadOptions) extends AnyVal {

    def withUnknownFields(unknownFields: UnknownFields): ReadOptions =
      new ReadOptions(unknownFields, options.duplicateKeys, options.maxDepth)

    def withDuplicateKeys(duplicateKeys: DuplicateKeys): ReadOptions =
      new ReadOptions(options.unknownFields, duplicateKeys, options.maxDepth)

    def withMaxDepth(maxDepth: MaxDepth): ReadOptions =
      new ReadOptions(options.unknownFields, options.duplicateKeys, maxDepth)
  }

}
