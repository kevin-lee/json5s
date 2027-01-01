package json5s.internal

import json5s.{Codec, Decoder, Encoder}

import scala.collection.mutable.ListBuffer

/** The codecs of the library. Each one reserves the space for its own text. */
private[json5s] object StandardCodecs {

  object IntCodec extends Codec[Int] {
    override def read(reader: Reader): Int               = reader.readInt()
    override def write(writer: Writer, value: Int): Unit = {
      writer.reserve(TextSize.MostIntBytes)
      writer.writeInt(value)
    }
  }

  object LongCodec extends Codec[Long] {
    override def read(reader: Reader): Long               = reader.readLong()
    override def write(writer: Writer, value: Long): Unit = {
      writer.reserve(TextSize.MostLongBytes)
      writer.writeLong(value)
    }
  }

  object DoubleCodec extends Codec[Double] {
    override def read(reader: Reader): Double               = reader.readDouble()
    override def write(writer: Writer, value: Double): Unit = {
      writer.reserve(TextSize.MostDoubleBytes)
      writer.writeDouble(value)
    }
  }

  object BooleanCodec extends Codec[Boolean] {
    override def read(reader: Reader): Boolean               = reader.readBoolean()
    override def write(writer: Writer, value: Boolean): Unit = {
      writer.reserve(TextSize.MostBooleanBytes)
      writer.writeBoolean(value)
    }
  }

  object StringCodec extends Codec[String] {
    override def read(reader: Reader): String               = reader.readString()
    override def write(writer: Writer, value: String): Unit = {
      writer.reserve(1)
      writer.writePart("\"")
      writer.writeText(value, 1)
      writer.writePart("\"")
    }
  }

  def readList[A](reader: Reader, decoder: Decoder[A]): List[A] = {
    var hasNext = reader.openArray()
    if (!hasNext) Nil
    else {
      val values = new ListBuffer[A]
      while (hasNext) {
        values += decoder.read(reader)
        hasNext = reader.nextElement()
      }
      values.toList
    }
  }

  def writeList[A](writer: Writer, encoder: Encoder[A], values: List[A]): Unit = {
    writer.reserve(1)
    writer.writePart("[")
    var rest = values
    while (rest.nonEmpty) {
      encoder.write(writer, rest.head)
      rest = rest.tail
      if (rest.nonEmpty) {
        writer.reserve(1)
        writer.writePart(",")
      }
    }
    writer.reserve(1)
    writer.writePart("]")
  }

}
