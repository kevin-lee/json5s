package json5s

import json5s.internal.{StandardCodecs, Writer}

import scala.annotation.implicitNotFound

/** Writes a value of the type `A`. One encoder serves JSON and JSON5, because the entry point chooses the rules.
  *
  * Most programs change an existing encoder with `contramap`:
  *
  * {{{
  * val port: Encoder[Port] = Encoder[Int].contramap(_.value)
  * }}}
  */
@implicitNotFound("No Encoder for ${A}. A Codec for it is also an Encoder.")
trait Encoder[A] {

  /** Writes one value.
    *
    * Generated code implements this method. The methods of [[json5s.internal.Writer]] can change in every release. On the
    * JVM and Scala Native, each encoder must reserve the space for its own text first, with `writer.reserve`. On Scala
    * Native, a missing call can damage the memory of the program.
    */
  def write(writer: Writer, value: A): Unit
}
object Encoder {

  /** The encoder that the compiler finds for `A`. */
  def apply[A](implicit encoder: Encoder[A]): Encoder[A] = encoder

  implicit val intEncoder: Encoder[Int]         = StandardCodecs.IntCodec
  implicit val longEncoder: Encoder[Long]       = StandardCodecs.LongCodec
  implicit val doubleEncoder: Encoder[Double]   = StandardCodecs.DoubleCodec
  implicit val booleanEncoder: Encoder[Boolean] = StandardCodecs.BooleanCodec
  implicit val stringEncoder: Encoder[String]   = StandardCodecs.StringCodec

  implicit def listEncoder[A](implicit encoder: Encoder[A]): Encoder[List[A]] = new Encoder[List[A]] {
    override def write(writer: Writer, values: List[A]): Unit = StandardCodecs.writeList(writer, encoder, values)
  }

  implicit final class EncoderOps[A](private val encoder: Encoder[A]) extends AnyVal {

    /** Writes a `B` as the `A` that the function gives. */
    def contramap[B](f: B => A): Encoder[B] = new Encoder[B] {
      override def write(writer: Writer, value: B): Unit = encoder.write(writer, f(value))
    }
  }

}
