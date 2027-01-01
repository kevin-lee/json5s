package json5s

import json5s.internal.{Reader, StandardCodecs}

import scala.annotation.implicitNotFound

/** Reads a value of the type `A`. One decoder serves JSON and JSON5, because the entry point chooses the rules.
  *
  * Most programs change an existing decoder with `map` or `emap`:
  *
  * {{{
  * val port: Decoder[Port] = Decoder[Int].emap(Port.fromInt)
  * }}}
  */
@implicitNotFound("No Decoder for ${A}. A Codec for it is also a Decoder.")
trait Decoder[A] {

  /** Reads one value. The reader is at the first byte of the value, and this method leaves it after the value.
    *
    * Generated code implements this method. The methods of [[json5s.internal.Reader]] can change in every release. They
    * stop the whole call at an error, and the entry point turns it into a [[DecodeError]]. Do not catch their exceptions.
    */
  def read(reader: Reader): A
}
object Decoder {

  /** The decoder that the compiler finds for `A`. */
  def apply[A](implicit decoder: Decoder[A]): Decoder[A] = decoder

  implicit val intDecoder: Decoder[Int]         = StandardCodecs.IntCodec
  implicit val longDecoder: Decoder[Long]       = StandardCodecs.LongCodec
  implicit val doubleDecoder: Decoder[Double]   = StandardCodecs.DoubleCodec
  implicit val booleanDecoder: Decoder[Boolean] = StandardCodecs.BooleanCodec
  implicit val stringDecoder: Decoder[String]   = StandardCodecs.StringCodec

  implicit def listDecoder[A](implicit decoder: Decoder[A]): Decoder[List[A]] = new Decoder[List[A]] {
    override def read(reader: Reader): List[A] = StandardCodecs.readList(reader, decoder)
  }

  implicit final class DecoderOps[A](private val decoder: Decoder[A]) extends AnyVal {

    /** Changes the value with a function that cannot fail. */
    def map[B](f: A => B): Decoder[B] = new Decoder[B] {
      override def read(reader: Reader): B = f(decoder.read(reader))
    }

    /** Changes the value with a function that can fail. A `Left` becomes the message of the [[DecodeError]], and its
      * place is the start of the value.
      *
      * An exception of the function passes through the entry point.
      */
    def emap[B](f: A => Either[String, B]): Decoder[B] = new Decoder[B] {
      override def read(reader: Reader): B = {
        val start = reader.nextPlace
        f(decoder.read(reader)).fold(message => reader.failAt(start, message), identity)
      }
    }
  }

}
