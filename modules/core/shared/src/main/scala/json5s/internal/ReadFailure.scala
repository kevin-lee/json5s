package json5s.internal

/** Stops a reader at the first error. The entry point catches it, so user code never sees it.
  *
  * It has no stack trace, because making one takes much longer than reading a small document.
  *
  * @param position the place of the error in the input of the caller
  * @param message what the reader expected, for example `expected a string`
  */
final private[json5s] class ReadFailure(val position: Int, message: String)
    extends RuntimeException(message, null, false, false)
