package json5s

import json5s.internal.{PooledCalls, Rules}

/** The methods of [[Json]] and [[Json5]]. They differ only in the rules.
  *
  * No method throws an exception of its own. An exception of user code inside a codec passes through, and with a very
  * high [[MaxDepth]] a document can overflow the stack.
  */
abstract private[json5s] class JsonMethods(rules: Rules, defaults: ReadOptions) {

  /** Decodes a document from UTF-8 bytes. */
  final def decode[A](bytes: Array[Byte])(implicit decoder: Decoder[A]): Either[DecodeError, A] =
    PooledCalls.shared.decode(bytes, rules, defaults, decoder)

  /** The same as `decode` with other options. */
  final def decodeWith[A](options: ReadOptions)(bytes: Array[Byte])(
    implicit decoder: Decoder[A]
  ): Either[DecodeError, A] =
    PooledCalls.shared.decode(bytes, rules, options, decoder)

  /** Decodes a document from the bytes from the index `from` until the index `until`. A range outside the array gives a
    * `Left`.
    */
  final def decodePart[A](bytes: Array[Byte], from: Int, until: Int)(
    implicit decoder: Decoder[A]
  ): Either[DecodeError, A] =
    PooledCalls.shared.decode(bytes, from, until, rules, defaults, decoder)

  /** The same as `decodePart` with other options. */
  final def decodePartWith[A](options: ReadOptions)(bytes: Array[Byte], from: Int, until: Int)(
    implicit decoder: Decoder[A]
  ): Either[DecodeError, A] =
    PooledCalls.shared.decode(bytes, from, until, rules, options, decoder)

  /** Decodes a document from a string. Half of a surrogate pair in a text stays as it is. */
  final def decodeString[A](text: String)(implicit decoder: Decoder[A]): Either[DecodeError, A] =
    PooledCalls.shared.decode(text, rules, defaults, decoder)

  /** The same as `decodeString` with other options. */
  final def decodeStringWith[A](options: ReadOptions)(text: String)(
    implicit decoder: Decoder[A]
  ): Either[DecodeError, A] =
    PooledCalls.shared.decode(text, rules, options, decoder)

  /** Encodes a value as UTF-8 bytes. */
  final def encode[A](value: A)(implicit encoder: Encoder[A]): Either[EncodeError, Array[Byte]] =
    PooledCalls.shared.encode(value, rules, encoder)

  /** Encodes a value as a string. */
  final def encodeToString[A](value: A)(implicit encoder: Encoder[A]): Either[EncodeError, String] =
    PooledCalls.shared.encodeToString(value, rules, encoder)

}
