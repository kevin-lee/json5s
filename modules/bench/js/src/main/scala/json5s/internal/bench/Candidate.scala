package json5s.internal.bench

import json5s.MaxDepth
import json5s.bench.baseline.{GenJs, Order, Rd}
import json5s.internal.{Reader, Rules, Writer}

import scala.scalajs.js
import scala.scalajs.js.typedarray.*

/** Something that reads and writes orders. */
abstract class Candidate(val name: String) {
  def readString(text: String): Order
  def readBytes(bytes: Array[Byte]): Order
  def writeString(order: Order): String
  def writeBytes(order: Order): Array[Byte]
}

object Candidate {

  final class Library extends Candidate("json5s") {
    private val reader = new Reader
    private val writer = new Writer
    private val limit  = MaxDepth(128)

    private def read(): Order = {
      reader.skipSpace()
      val order = OrderDecoder.readOrder(reader)
      reader.readEnd()
      order
    }

    override def readString(text: String): Order = {
      reader.load(text, Rules.json, limit)
      read()
    }

    override def readBytes(bytes: Array[Byte]): Order = {
      reader.load(bytes, 0, bytes.length, Rules.json, limit)
      read()
    }

    override def writeString(order: Order): String = {
      writer.start(Rules.json)
      OrderEncoder.writeOrder(writer, order)
      writer.toText
    }

    override def writeBytes(order: Order): Array[Byte] = {
      writer.start(Rules.json)
      OrderEncoder.writeOrder(writer, order)
      writer.toBytes
    }
  }

  /** The frozen prototype. It has no entry points for bytes, so this class uses the decoder and the encoder of the engine
    * in the same way as the library.
    */
  final class Baseline extends Candidate("baseline") {
    private val reader  = new Rd
    private val decoder =
      js.Dynamic.newInstance(js.Dynamic.global.TextDecoder)("utf-8", js.Dynamic.literal(fatal = true, ignoreBOM = true))
    private val encoder = js.Dynamic.newInstance(js.Dynamic.global.TextEncoder)()

    override def readString(text: String): Order = {
      reader.reset(text)
      val order = GenJs.readOrder(reader)
      reader.endOfInput()
      order
    }

    override def readBytes(bytes: Array[Byte]): Order =
      readString(decoder.decode(bytes.toTypedArray).asInstanceOf[String])

    override def writeString(order: Order): String = GenJs.writeOrder(order)

    override def writeBytes(order: Order): Array[Byte] = {
      val bytes = encoder.encode(writeString(order)).asInstanceOf[Uint8Array]
      new Int8Array(bytes.buffer, bytes.byteOffset, bytes.length).toArray
    }
  }

  def fromName(name: String): Candidate =
    name match {
      case "json5s" => new Library
      case "baseline" => new Baseline
      case _ => throw new IllegalArgumentException(s"unknown candidate `$name`")
    }

}
