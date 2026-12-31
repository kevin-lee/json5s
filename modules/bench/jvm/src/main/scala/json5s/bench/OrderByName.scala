package json5s.bench

import json5s.bench.baseline.{Address, Customer, LineItem, Order}

import scala.annotation.tailrec

/** The names of the fields of one class, prepared for one reader. */
final case class FieldNames[K](order: K, customer: K, address: K, item: K)
object FieldNames {

  def make[K](prepare: Array[String] => K): FieldNames[K] =
    FieldNames(
      order = prepare(Array("id", "status", "customer", "items", "total", "createdAt", "note")),
      customer = prepare(Array("id", "name", "email", "vip", "address")),
      address = prepare(Array("street", "city", "zip", "country")),
      item = prepare(Array("sku", "title", "quantity", "unitPrice", "tags")),
    )

}

/** The methods that a decoder needs when it looks up each key by its name. A reader stands at a value, and each method
  * leaves it after the value. `K` is the type of a prepared list of names.
  */
abstract class FieldReader[K] {
  def openObject(): Boolean
  def nextField(): Boolean

  /** The number of the field, or a number below 0. */
  def readKey(names: K): Int
  def openArray(): Boolean
  def nextElement(): Boolean
  def readString(): String
  def readInt(): Int
  def readLong(): Long
  def readDouble(): Double
  def readBoolean(): Boolean
  def skipValue(): Unit
}

/** Reads an order with the general methods of a reader only: it looks up each key, and it knows no order of the keys. The
  * code is the same for each candidate, so only the readers differ. It looks for no duplicate and no missing fields.
  */
final class OrderByName[K](reader: FieldReader[K], names: FieldNames[K]) {

  def readOrder(): Order =
    orderFields(reader.openObject(), Order(0L, "", NoCustomer, Nil, 0d, "", None))

  private val NoAddress  = Address("", "", "", "")
  private val NoCustomer = Customer(0L, "", "", vip = false, NoAddress)

  @tailrec
  private def orderFields(hasNext: Boolean, order: Order): Order =
    if (hasNext) {
      val next = reader.readKey(names.order) match {
        case 0 => order.copy(id = reader.readLong())
        case 1 => order.copy(status = reader.readString())
        case 2 => order.copy(customer = customerFields(reader.openObject(), NoCustomer))
        case 3 => order.copy(items = items(reader.openArray(), Nil))
        case 4 => order.copy(total = reader.readDouble())
        case 5 => order.copy(createdAt = reader.readString())
        case 6 => order.copy(note = Some(reader.readString()))
        case _ =>
          reader.skipValue()
          order
      }
      orderFields(reader.nextField(), next)
    } else order

  @tailrec
  private def customerFields(hasNext: Boolean, customer: Customer): Customer =
    if (hasNext) {
      val next = reader.readKey(names.customer) match {
        case 0 => customer.copy(id = reader.readLong())
        case 1 => customer.copy(name = reader.readString())
        case 2 => customer.copy(email = reader.readString())
        case 3 => customer.copy(vip = reader.readBoolean())
        case 4 => customer.copy(address = addressFields(reader.openObject(), NoAddress))
        case _ =>
          reader.skipValue()
          customer
      }
      customerFields(reader.nextField(), next)
    } else customer

  @tailrec
  private def addressFields(hasNext: Boolean, address: Address): Address =
    if (hasNext) {
      val next = reader.readKey(names.address) match {
        case 0 => address.copy(street = reader.readString())
        case 1 => address.copy(city = reader.readString())
        case 2 => address.copy(zip = reader.readString())
        case 3 => address.copy(country = reader.readString())
        case _ =>
          reader.skipValue()
          address
      }
      addressFields(reader.nextField(), next)
    } else address

  @tailrec
  private def itemFields(hasNext: Boolean, item: LineItem): LineItem =
    if (hasNext) {
      val next = reader.readKey(names.item) match {
        case 0 => item.copy(sku = reader.readString())
        case 1 => item.copy(title = reader.readString())
        case 2 => item.copy(quantity = reader.readInt())
        case 3 => item.copy(unitPrice = reader.readDouble())
        case 4 => item.copy(tags = strings(reader.openArray(), Nil))
        case _ =>
          reader.skipValue()
          item
      }
      itemFields(reader.nextField(), next)
    } else item

  @tailrec
  private def items(hasNext: Boolean, done: List[LineItem]): List[LineItem] =
    if (hasNext) {
      val item = itemFields(reader.openObject(), LineItem("", "", 0, 0d, Nil))
      items(reader.nextElement(), item :: done)
    } else done.reverse

  @tailrec
  private def strings(hasNext: Boolean, done: List[String]): List[String] =
    if (hasNext) {
      val text = reader.readString()
      strings(reader.nextElement(), text :: done)
    } else done.reverse

}
