package shop

import json5s.Codec
import json5s.internal.{Keys, Reader, TextSize, Writer}

import scala.annotation.tailrec

// The codecs of the order documents, written by hand. They are outside the package `json5s`, as the code of a user is.

final case class Address(street: String, city: String, zip: String, country: String)
object Address {

  private val empty = Address("", "", "", "")

  implicit val addressCodec: Codec[Address] =
    new ObjectCodec[Address](List("street", "city", "zip", "country"), optional = Set.empty, empty) {

      override protected def readField(reader: Reader, number: Int, address: Address): Address = number match {
        case 0 => address.copy(street = reader.readString())
        case 1 => address.copy(city = reader.readString())
        case 2 => address.copy(zip = reader.readString())
        case _ => address.copy(country = reader.readString())
      }

      override def write(writer: Writer, address: Address): Unit = {
        text(writer, "{\"street\":", address.street)
        text(writer, ",\"city\":", address.city)
        text(writer, ",\"zip\":", address.zip)
        text(writer, ",\"country\":", address.country)
        part(writer, "}")
      }
    }

}

final case class Customer(id: Long, name: String, email: String, vip: Boolean, address: Address)
object Customer {

  private val empty = Customer(0L, "", "", vip = false, Address("", "", "", ""))

  implicit val customerCodec: Codec[Customer] =
    new ObjectCodec[Customer](List("id", "name", "email", "vip", "address"), optional = Set.empty, empty) {

      override protected def readField(reader: Reader, number: Int, customer: Customer): Customer = number match {
        case 0 => customer.copy(id = reader.readLong())
        case 1 => customer.copy(name = reader.readString())
        case 2 => customer.copy(email = reader.readString())
        case 3 => customer.copy(vip = reader.readBoolean())
        case _ => customer.copy(address = Codec[Address].read(reader))
      }

      override def write(writer: Writer, customer: Customer): Unit = {
        partAnd(writer, "{\"id\":", TextSize.MostLongBytes)
        writer.writeLong(customer.id)
        text(writer, ",\"name\":", customer.name)
        text(writer, ",\"email\":", customer.email)
        partAnd(writer, ",\"vip\":", TextSize.MostBooleanBytes)
        writer.writeBoolean(customer.vip)
        part(writer, ",\"address\":")
        Codec[Address].write(writer, customer.address)
        part(writer, "}")
      }
    }

}

final case class LineItem(sku: String, title: String, quantity: Int, unitPrice: Double, tags: List[String])
object LineItem {

  private val empty = LineItem("", "", 0, 0d, Nil)

  implicit val lineItemCodec: Codec[LineItem] =
    new ObjectCodec[LineItem](List("sku", "title", "quantity", "unitPrice", "tags"), optional = Set.empty, empty) {

      override protected def readField(reader: Reader, number: Int, item: LineItem): LineItem = number match {
        case 0 => item.copy(sku = reader.readString())
        case 1 => item.copy(title = reader.readString())
        case 2 => item.copy(quantity = reader.readInt())
        case 3 => item.copy(unitPrice = reader.readDouble())
        case _ => item.copy(tags = Codec[List[String]].read(reader))
      }

      override def write(writer: Writer, item: LineItem): Unit = {
        text(writer, "{\"sku\":", item.sku)
        text(writer, ",\"title\":", item.title)
        partAnd(writer, ",\"quantity\":", TextSize.MostIntBytes)
        writer.writeInt(item.quantity)
        partAnd(writer, ",\"unitPrice\":", TextSize.MostDoubleBytes)
        writer.writeDouble(item.unitPrice)
        part(writer, ",\"tags\":")
        Codec[List[String]].write(writer, item.tags)
        part(writer, "}")
      }
    }

}

final case class Order(
  id: Long,
  status: String,
  customer: Customer,
  items: List[LineItem],
  total: Double,
  createdAt: String,
  note: Option[String],
)
object Order {

  private val names = List("id", "status", "customer", "items", "total", "createdAt", "note")
  private val empty =
    Order(0L, "", Customer(0L, "", "", vip = false, Address("", "", "", "")), Nil, 0d, "", None)

  implicit val orderCodec: Codec[Order] =
    new ObjectCodec[Order](names, optional = Set("note"), empty) {

      override protected def readField(reader: Reader, number: Int, order: Order): Order = number match {
        case 0 => order.copy(id = reader.readLong())
        case 1 => order.copy(status = reader.readString())
        case 2 => order.copy(customer = Codec[Customer].read(reader))
        case 3 => order.copy(items = Codec[List[LineItem]].read(reader))
        case 4 => order.copy(total = reader.readDouble())
        case 5 => order.copy(createdAt = reader.readString())
        case _ => order.copy(note = if (reader.readNull()) None else Some(reader.readString()))
      }

      override def write(writer: Writer, order: Order): Unit = {
        partAnd(writer, "{\"id\":", TextSize.MostLongBytes)
        writer.writeLong(order.id)
        text(writer, ",\"status\":", order.status)
        part(writer, ",\"customer\":")
        Codec[Customer].write(writer, order.customer)
        part(writer, ",\"items\":")
        Codec[List[LineItem]].write(writer, order.items)
        partAnd(writer, ",\"total\":", TextSize.MostDoubleBytes)
        writer.writeDouble(order.total)
        text(writer, ",\"createdAt\":", order.createdAt)
        order.note.foreach(text(writer, ",\"note\":", _))
        part(writer, "}")
      }
    }

}

/** The part that the codecs of all case classes share.
  *
  * @param names the keys. The number of a field is its place in this list.
  * @param optional the fields that can be absent
  * @param empty a value to start from
  */
abstract class ObjectCodec[A](names: List[String], optional: Set[String], empty: A) extends Codec[A] {

  private val keys = new Keys(names.toArray)

  /** Reads the value of one field into a copy of `value`. */
  protected def readField(reader: Reader, number: Int, value: A): A

  final override def read(reader: Reader): A = {
    val start = reader.nextPlace
    fields(reader, start, reader.openObject(), Set.empty, empty)
  }

  @tailrec
  private def fields(reader: Reader, start: Int, hasNext: Boolean, seen: Set[Int], value: A): A =
    if (hasNext) {
      val number = reader.readKey(keys)
      if (number < 0) {
        reader.skipUnknownField()
        fields(reader, start, reader.nextField(), seen, value)
      } else {
        if (seen.contains(number)) reader.repeatedField()
        val next = readField(reader, number, value)
        fields(reader, start, reader.nextField(), seen + number, next)
      }
    } else {
      val missing = names.zipWithIndex.collect {
        case (name, number) if !seen.contains(number) && !optional.contains(name) => name
      }
      if (missing.isEmpty) value else reader.failAt(start, s"expected the fields ${missing.mkString(", ")}")
    }

  /** Writes a constant part, and reserves `after` more bytes. */
  final protected def partAnd(writer: Writer, part: String, after: Int): Unit = {
    writer.reserve(part.length + after)
    writer.writePart(part)
  }

  final protected def part(writer: Writer, text: String): Unit = partAnd(writer, text, 0)

  /** Writes a key and a string. */
  final protected def text(writer: Writer, key: String, value: String): Unit = {
    part(writer, key)
    Codec[String].write(writer, value)
  }

}
