package json5s.internal

/** Stops a writer when a value has no text in the format. The entry point catches it, so user code never sees it.
  *
  * It has no stack trace, as [[ReadFailure]].
  *
  * @param message why the value has no text, for example `NaN is not a number of JSON`
  */
final private[json5s] class WriteFailure(message: String) extends RuntimeException(message, null, false, false)
