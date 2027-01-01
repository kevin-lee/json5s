package json5s

import json5s.internal.{Reader, StandardCodecs, Writer}

import scala.annotation.implicitNotFound

/** Reads and writes a value of the type `A`. One codec serves JSON and JSON5.
  *
  * Most programs change an existing codec with `imap` or `emap`:
  *
  * {{{
  * val email: Codec[Email] = Codec[String].emap(Email.fromString)(_.value)
  * }}}
  */
@implicitNotFound("No Codec for ${A}.")
trait Codec[A] extends Decoder[A] with Encoder[A]
object Codec {

  /** The codec that the compiler finds for `A`. */
  def apply[A](implicit codec: Codec[A]): Codec[A] = codec

  /** Joins a decoder and an encoder. */
  def from[A](decoder: Decoder[A], encoder: Encoder[A]): Codec[A] = new Codec[A] {
    override def read(reader: Reader): A               = decoder.read(reader)
    override def write(writer: Writer, value: A): Unit = encoder.write(writer, value)
  }

  implicit val intCodec: Codec[Int]         = StandardCodecs.IntCodec
  implicit val longCodec: Codec[Long]       = StandardCodecs.LongCodec
  implicit val doubleCodec: Codec[Double]   = StandardCodecs.DoubleCodec
  implicit val booleanCodec: Codec[Boolean] = StandardCodecs.BooleanCodec
  implicit val stringCodec: Codec[String]   = StandardCodecs.StringCodec

  implicit def listCodec[A](implicit codec: Codec[A]): Codec[List[A]] =
    from(Decoder.listDecoder(codec), Encoder.listEncoder(codec))

  implicit final class CodecOps[A](private val codec: Codec[A]) extends AnyVal {

    /** Changes a codec with two functions that cannot fail. */
    def imap[B](f: A => B)(g: B => A): Codec[B] =
      from(Decoder.DecoderOps(codec).map(f), Encoder.EncoderOps(codec).contramap(g))

    /** Changes a codec with a function that can fail for reading, and one that cannot fail for writing.
      *
      * A `Left` becomes the message of the [[DecodeError]], and its place is the start of the value. An exception of a
      * function passes through the entry point.
      */
    def emap[B](f: A => Either[String, B])(g: B => A): Codec[B] =
      from(Decoder.DecoderOps(codec).emap(f), Encoder.EncoderOps(codec).contramap(g))
  }

}
