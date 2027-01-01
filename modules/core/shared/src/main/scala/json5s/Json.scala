package json5s

import json5s.internal.Rules

/** Reads and writes strict JSON, as in RFC 8259.
  *
  * {{{
  * val order: Either[DecodeError, Order]       = Json.decode[Order](bytes)
  * val text: Either[EncodeError, Array[Byte]] = Json.encode(order)
  * }}}
  *
  * Encoding fails for `NaN` and infinity, because JSON has no text for them.
  */
object Json extends JsonMethods(Rules.json, ReadOptions.json)
