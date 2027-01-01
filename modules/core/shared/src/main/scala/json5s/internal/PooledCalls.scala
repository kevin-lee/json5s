package json5s.internal

import json5s.*

/** The work of [[json5s.Json]] and [[json5s.Json5]]: take a reader or a writer from the pool, call the codec, and turn a
  * failure into a value.
  *
  * A reader goes back to its slot after a success and after a failure. Only `load` and `start` are necessary to use it
  * again. An exception of user code and a stack overflow pass through. The reader does not go back then, because its
  * state is not certain, and the next call makes a new one.
  */
final private[json5s] class PooledCalls {

  private[internal] val readers = new Pool[Reader](() => new Reader)
  private[internal] val writers = new Pool[Writer](() => new Writer)

  /** Decodes a whole array. */
  def decode[A](
    source: Array[Byte],
    rules: Rules,
    options: ReadOptions,
    decoder: Decoder[A],
  ): Either[DecodeError, A] =
    decode(source, 0, if (source eq null) 0 else source.length, rules, options, decoder)

  /** Decodes the bytes of `source` from `from` until `until`. */
  def decode[A](
    source: Array[Byte],
    from: Int,
    until: Int,
    rules: Rules,
    options: ReadOptions,
    decoder: Decoder[A],
  ): Either[DecodeError, A] =
    if (source eq null) Left(Locate.inString("", new ReadFailure(0, "expected bytes, but the input is null")))
    else if (from < 0 || from > until || until > source.length) Left(wrongRange(source, from, until))
    else {
      val slot   = readers.slot()
      val reader = readers.take(slot)
      val result =
        try {
          load(reader, source, from, until, rules, options)
          Right(read(reader, options, decoder))
        } catch { case failure: ReadFailure => Left(Locate.inBytes(source, from, until, failure)) }
      if (reader.endUse()) readers.give(slot, reader)
      result
    }

  def decode[A](text: String, rules: Rules, options: ReadOptions, decoder: Decoder[A]): Either[DecodeError, A] =
    if (text eq null) Left(Locate.inString("", new ReadFailure(0, "expected a string, but the input is null")))
    else {
      val slot   = readers.slot()
      val reader = readers.take(slot)
      val result =
        try {
          load(reader, text, rules, options)
          Right(read(reader, options, decoder))
        } catch {
          case failure: ReadFailure =>
            val position = Reader.positionInString(text, failure.position)
            Left(Locate.inString(text, new ReadFailure(position, failure.getMessage)))
        }
      if (reader.endUse()) readers.give(slot, reader)
      result
    }

  def encode[A](value: A, rules: Rules, encoder: Encoder[A]): Either[EncodeError, Array[Byte]] = {
    val slot   = writers.slot()
    val writer = writers.take(slot)
    val error  = write(writer, value, rules, encoder)
    val result = if (error eq null) Right(writer.toBytes) else Left(error)
    if (writer.endUse()) writers.give(slot, writer)
    result
  }

  def encodeToString[A](value: A, rules: Rules, encoder: Encoder[A]): Either[EncodeError, String] = {
    val slot   = writers.slot()
    val writer = writers.take(slot)
    val error  = write(writer, value, rules, encoder)
    val result = if (error eq null) Right(writer.toText) else Left(error)
    if (writer.endUse()) writers.give(slot, writer)
    result
  }

  /** `load` throws an `IllegalArgumentException` for an input that is too long. Only here it is a failure, because a codec
    * can throw the same exception.
    */
  private def load(
    reader: Reader,
    source: Array[Byte],
    from: Int,
    until: Int,
    rules: Rules,
    options: ReadOptions,
  ): Unit =
    try reader.load(source, from, until, rules, options.maxDepth)
    catch { case error: IllegalArgumentException => throw new ReadFailure(from, error.getMessage) }

  private def load(reader: Reader, text: String, rules: Rules, options: ReadOptions): Unit =
    try reader.load(text, rules, options.maxDepth)
    catch { case error: IllegalArgumentException => throw new ReadFailure(0, error.getMessage) }

  private def read[A](reader: Reader, options: ReadOptions, decoder: Decoder[A]): A = {
    reader.setFieldRules(options.unknownFields, options.duplicateKeys)
    reader.skipSpace()
    val value = decoder.read(reader)
    reader.readEnd()
    value
  }

  /** The place of the error is the end of the array that is nearest to `from`. */
  private def wrongRange(source: Array[Byte], from: Int, until: Int): DecodeError = {
    val message =
      s"expected a range inside ${source.length.toString} bytes, but it was from ${from.toString} until ${until.toString}"
    val place   = Math.max(0, Math.min(source.length, from))
    Locate.inBytes(source, place, place, new ReadFailure(place, message))
  }

  /** Writes the value, and returns the error or `null`. */
  private def write[A](writer: Writer, value: A, rules: Rules, encoder: Encoder[A]): EncodeError =
    try {
      writer.start(rules)
      encoder.write(writer, value)
      null
    } catch { case failure: WriteFailure => EncodeError(failure.getMessage, writer.path) }

}

private[json5s] object PooledCalls {

  /** All calls of a program use the same pool. */
  val shared: PooledCalls = new PooledCalls

}
