package json5s.conformance

import json5s.*
import json5s.internal.{Reader, Rules, Tree}

import scala.annotation.tailrec
import scala.collection.immutable.VectorMap

/** The entry points of the library, with the mode as a value. */
object Library {

  /** Four valid documents of the corpora have an object with duplicate keys. */
  val keepLast: ReadOptions = ReadOptions.json.withDuplicateKeys(DuplicateKeys.keepLast)

  def rules(mode: Mode): Rules = mode match {
    case Mode.Json => Rules.json
    case Mode.Json5 => Rules.json5
  }

  def decode[A](mode: Mode, options: ReadOptions, bytes: Array[Byte], decoder: Decoder[A]): Either[DecodeError, A] =
    mode match {
      case Mode.Json => Json.decodeWith[A](options)(bytes)(decoder)
      case Mode.Json5 => Json5.decodeWith[A](options)(bytes)(decoder)
    }

  /** Skips the whole document. */
  val skip: Decoder[Unit] = new Decoder[Unit] {
    override def read(reader: Reader): Unit = reader.skipValue()
  }

  /** Reads each key and each value, also the repeated ones, without a look at the options. */
  def everyField(mode: Mode): Decoder[Tree] = new Decoder[Tree] {
    override def read(reader: Reader): Tree = Tree.read(reader, rules(mode))
  }

  /** Reads a document of any shape and follows the option for duplicate keys, as the codec of a user does. */
  def document(mode: Mode): Decoder[Tree] = new DocumentDecoder(rules(mode))

  final private class DocumentDecoder(rules: Rules) extends Decoder[Tree] {

    override def read(reader: Reader): Tree = reader.nextByte.toChar match {
      case '{' => fields(reader, reader.openObject(), VectorMap.empty)
      case '[' => elements(reader, reader.openArray(), Nil)
      case _ => Tree.read(reader, rules)
    }

    @tailrec
    private def fields(reader: Reader, hasNext: Boolean, done: VectorMap[String, Tree]): Tree =
      if (hasNext) {
        val key   = reader.readKey()
        if (done.contains(key)) reader.repeatedField() else ()
        val value = read(reader)
        fields(reader, reader.nextField(), done.updated(key, value))
      } else Tree.Obj(done.toList)

    @tailrec
    private def elements(reader: Reader, hasNext: Boolean, done: List[Tree]): Tree =
      if (hasNext) {
        val value = read(reader)
        elements(reader, reader.nextElement(), value :: done)
      } else Tree.Arr(done.reverse)
  }

}
