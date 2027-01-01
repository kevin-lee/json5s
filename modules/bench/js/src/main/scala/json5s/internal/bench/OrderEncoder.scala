package json5s.internal.bench

import json5s.bench.baseline.{Address, Customer, LineItem, Order}
import json5s.internal.Writer

/** Writes an order with [[Writer]]. The end of a value and the next key are one part, as in generated code. */
object OrderEncoder {

  def writeAddress(writer: Writer, address: Address): Unit = {
    writer.writePart("{\"street\":\"")
    writer.writeText(address.street, 0)
    writer.writePart("\",\"city\":\"")
    writer.writeText(address.city, 0)
    writer.writePart("\",\"zip\":\"")
    writer.writeText(address.zip, 0)
    writer.writePart("\",\"country\":\"")
    writer.writeText(address.country, 0)
    writer.writePart("\"}")
  }

  def writeCustomer(writer: Writer, customer: Customer): Unit = {
    writer.writePart("{\"id\":")
    writer.writeLong(customer.id)
    writer.writePart(",\"name\":\"")
    writer.writeText(customer.name, 0)
    writer.writePart("\",\"email\":\"")
    writer.writeText(customer.email, 0)
    writer.writePart("\",\"vip\":")
    writer.writeBoolean(customer.vip)
    writer.writePart(",\"address\":")
    writeAddress(writer, customer.address)
    writer.writePart("}")
  }

  def writeLineItem(writer: Writer, item: LineItem): Unit = {
    writer.writePart("{\"sku\":\"")
    writer.writeText(item.sku, 0)
    writer.writePart("\",\"title\":\"")
    writer.writeText(item.title, 0)
    writer.writePart("\",\"quantity\":")
    writer.writeInt(item.quantity)
    writer.writePart(",\"unitPrice\":")
    writer.writeDouble(item.unitPrice)
    writer.writePart(",\"tags\":[")
    writeStrings(writer, item.tags)
    writer.writePart("]}")
  }

  def writeOrder(writer: Writer, order: Order): Unit = {
    writer.writePart("{\"id\":")
    writer.writeLong(order.id)
    writer.writePart(",\"status\":\"")
    writer.writeText(order.status, 0)
    writer.writePart("\",\"customer\":")
    writeCustomer(writer, order.customer)
    writer.writePart(",\"items\":[")
    writeItems(writer, order.items)
    writer.writePart("],\"total\":")
    writer.writeDouble(order.total)
    writer.writePart(",\"createdAt\":\"")
    writer.writeText(order.createdAt, 0)
    order.note match {
      case Some(note) =>
        writer.writePart("\",\"note\":\"")
        writer.writeText(note, 0)
      case None => ()
    }
    writer.writePart("\"}")
  }

  private def writeStrings(writer: Writer, strings: List[String]): Unit =
    if (strings.nonEmpty) {
      writer.writePart("\"")
      writer.writeText(strings.head, 0)
      var rest = strings.tail
      while (rest.nonEmpty) {
        writer.writePart("\",\"")
        writer.writeText(rest.head, 0)
        rest = rest.tail
      }
      writer.writePart("\"")
    }

  private def writeItems(writer: Writer, items: List[LineItem]): Unit =
    if (items.nonEmpty) {
      writeLineItem(writer, items.head)
      var rest = items.tail
      while (rest.nonEmpty) {
        writer.writePart(",")
        writeLineItem(writer, rest.head)
        rest = rest.tail
      }
    }

}
