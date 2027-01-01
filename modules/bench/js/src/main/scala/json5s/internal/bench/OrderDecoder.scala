package json5s.internal.bench

import json5s.bench.baseline.{Address, Customer, LineItem, Order}
import json5s.internal.{ReadFailure, Reader}

import scala.collection.mutable.ListBuffer

/** Reads compact orders with the keys in the declared order, as the prototype does. It has the shape of generated code: it
  * compares the characters of each key with the text. Only the methods of [[Reader]] read values, so they also count open
  * objects and arrays.
  */
object OrderDecoder {

  private def fail(reader: Reader, name: String): Nothing = throw new ReadFailure(reader.position, s"expected $name")

  def readAddress(reader: Reader): Address = {
    if (
      !reader.openObject() || ! {
        val text = reader.source
        val at   = reader.nextPlace
        at + 9 <= text.length && text.charAt(at) == '"' &&
        text.charAt(at + 1) == 's' &&
        text.charAt(at + 2) == 't' &&
        text.charAt(at + 3) == 'r' &&
        text.charAt(at + 4) == 'e' &&
        text.charAt(at + 5) == 'e' &&
        text.charAt(at + 6) == 't' &&
        text.charAt(at + 7) == '"' &&
        text.charAt(at + 8) == ':' &&
        reader.advance(9)
      }
    ) fail(reader, "street")
    val street  = reader.readString()
    if (
      ! {
        val text = reader.source
        val at   = reader.nextPlace
        at + 8 <= text.length && text.charAt(at) == ',' &&
        text.charAt(at + 1) == '"' &&
        text.charAt(at + 2) == 'c' &&
        text.charAt(at + 3) == 'i' &&
        text.charAt(at + 4) == 't' &&
        text.charAt(at + 5) == 'y' &&
        text.charAt(at + 6) == '"' &&
        text.charAt(at + 7) == ':' &&
        reader.advance(8)
      }
    ) fail(reader, "city")
    val city    = reader.readString()
    if (
      ! {
        val text = reader.source
        val at   = reader.nextPlace
        at + 7 <= text.length && text.charAt(at) == ',' &&
        text.charAt(at + 1) == '"' &&
        text.charAt(at + 2) == 'z' &&
        text.charAt(at + 3) == 'i' &&
        text.charAt(at + 4) == 'p' &&
        text.charAt(at + 5) == '"' &&
        text.charAt(at + 6) == ':' &&
        reader.advance(7)
      }
    ) fail(reader, "zip")
    val zip     = reader.readString()
    if (
      ! {
        val text = reader.source
        val at   = reader.nextPlace
        at + 11 <= text.length && text.charAt(at) == ',' &&
        text.charAt(at + 1) == '"' &&
        text.charAt(at + 2) == 'c' &&
        text.charAt(at + 3) == 'o' &&
        text.charAt(at + 4) == 'u' &&
        text.charAt(at + 5) == 'n' &&
        text.charAt(at + 6) == 't' &&
        text.charAt(at + 7) == 'r' &&
        text.charAt(at + 8) == 'y' &&
        text.charAt(at + 9) == '"' &&
        text.charAt(at + 10) == ':' &&
        reader.advance(11)
      }
    ) fail(reader, "country")
    val country = reader.readString()
    if (reader.nextField()) fail(reader, "the end of the object")
    Address(street, city, zip, country)
  }

  def readCustomer(reader: Reader): Customer = {
    if (
      !reader.openObject() || ! {
        val text = reader.source
        val at   = reader.nextPlace
        at + 5 <= text.length && text.charAt(at) == '"' &&
        text.charAt(at + 1) == 'i' &&
        text.charAt(at + 2) == 'd' &&
        text.charAt(at + 3) == '"' &&
        text.charAt(at + 4) == ':' &&
        reader.advance(5)
      }
    ) fail(reader, "id")
    val id      = reader.readLong()
    if (
      ! {
        val text = reader.source
        val at   = reader.nextPlace
        at + 8 <= text.length && text.charAt(at) == ',' &&
        text.charAt(at + 1) == '"' &&
        text.charAt(at + 2) == 'n' &&
        text.charAt(at + 3) == 'a' &&
        text.charAt(at + 4) == 'm' &&
        text.charAt(at + 5) == 'e' &&
        text.charAt(at + 6) == '"' &&
        text.charAt(at + 7) == ':' &&
        reader.advance(8)
      }
    ) fail(reader, "name")
    val name    = reader.readString()
    if (
      ! {
        val text = reader.source
        val at   = reader.nextPlace
        at + 9 <= text.length && text.charAt(at) == ',' &&
        text.charAt(at + 1) == '"' &&
        text.charAt(at + 2) == 'e' &&
        text.charAt(at + 3) == 'm' &&
        text.charAt(at + 4) == 'a' &&
        text.charAt(at + 5) == 'i' &&
        text.charAt(at + 6) == 'l' &&
        text.charAt(at + 7) == '"' &&
        text.charAt(at + 8) == ':' &&
        reader.advance(9)
      }
    ) fail(reader, "email")
    val email   = reader.readString()
    if (
      ! {
        val text = reader.source
        val at   = reader.nextPlace
        at + 7 <= text.length && text.charAt(at) == ',' &&
        text.charAt(at + 1) == '"' &&
        text.charAt(at + 2) == 'v' &&
        text.charAt(at + 3) == 'i' &&
        text.charAt(at + 4) == 'p' &&
        text.charAt(at + 5) == '"' &&
        text.charAt(at + 6) == ':' &&
        reader.advance(7)
      }
    ) fail(reader, "vip")
    val vip     = reader.readBoolean()
    if (
      ! {
        val text = reader.source
        val at   = reader.nextPlace
        at + 11 <= text.length && text.charAt(at) == ',' &&
        text.charAt(at + 1) == '"' &&
        text.charAt(at + 2) == 'a' &&
        text.charAt(at + 3) == 'd' &&
        text.charAt(at + 4) == 'd' &&
        text.charAt(at + 5) == 'r' &&
        text.charAt(at + 6) == 'e' &&
        text.charAt(at + 7) == 's' &&
        text.charAt(at + 8) == 's' &&
        text.charAt(at + 9) == '"' &&
        text.charAt(at + 10) == ':' &&
        reader.advance(11)
      }
    ) fail(reader, "address")
    val address = readAddress(reader)
    if (reader.nextField()) fail(reader, "the end of the object")
    Customer(id, name, email, vip, address)
  }

  def readLineItem(reader: Reader): LineItem = {
    if (
      !reader.openObject() || ! {
        val text = reader.source
        val at   = reader.nextPlace
        at + 6 <= text.length && text.charAt(at) == '"' &&
        text.charAt(at + 1) == 's' &&
        text.charAt(at + 2) == 'k' &&
        text.charAt(at + 3) == 'u' &&
        text.charAt(at + 4) == '"' &&
        text.charAt(at + 5) == ':' &&
        reader.advance(6)
      }
    ) fail(reader, "sku")
    val sku       = reader.readString()
    if (
      ! {
        val text = reader.source
        val at   = reader.nextPlace
        at + 9 <= text.length && text.charAt(at) == ',' &&
        text.charAt(at + 1) == '"' &&
        text.charAt(at + 2) == 't' &&
        text.charAt(at + 3) == 'i' &&
        text.charAt(at + 4) == 't' &&
        text.charAt(at + 5) == 'l' &&
        text.charAt(at + 6) == 'e' &&
        text.charAt(at + 7) == '"' &&
        text.charAt(at + 8) == ':' &&
        reader.advance(9)
      }
    ) fail(reader, "title")
    val title     = reader.readString()
    if (
      ! {
        val text = reader.source
        val at   = reader.nextPlace
        at + 12 <= text.length && text.charAt(at) == ',' &&
        text.charAt(at + 1) == '"' &&
        text.charAt(at + 2) == 'q' &&
        text.charAt(at + 3) == 'u' &&
        text.charAt(at + 4) == 'a' &&
        text.charAt(at + 5) == 'n' &&
        text.charAt(at + 6) == 't' &&
        text.charAt(at + 7) == 'i' &&
        text.charAt(at + 8) == 't' &&
        text.charAt(at + 9) == 'y' &&
        text.charAt(at + 10) == '"' &&
        text.charAt(at + 11) == ':' &&
        reader.advance(12)
      }
    ) fail(reader, "quantity")
    val quantity  = reader.readInt()
    if (
      ! {
        val text = reader.source
        val at   = reader.nextPlace
        at + 13 <= text.length && text.charAt(at) == ',' &&
        text.charAt(at + 1) == '"' &&
        text.charAt(at + 2) == 'u' &&
        text.charAt(at + 3) == 'n' &&
        text.charAt(at + 4) == 'i' &&
        text.charAt(at + 5) == 't' &&
        text.charAt(at + 6) == 'P' &&
        text.charAt(at + 7) == 'r' &&
        text.charAt(at + 8) == 'i' &&
        text.charAt(at + 9) == 'c' &&
        text.charAt(at + 10) == 'e' &&
        text.charAt(at + 11) == '"' &&
        text.charAt(at + 12) == ':' &&
        reader.advance(13)
      }
    ) fail(reader, "unitPrice")
    val unitPrice = reader.readDouble()
    if (
      ! {
        val text = reader.source
        val at   = reader.nextPlace
        at + 8 <= text.length && text.charAt(at) == ',' &&
        text.charAt(at + 1) == '"' &&
        text.charAt(at + 2) == 't' &&
        text.charAt(at + 3) == 'a' &&
        text.charAt(at + 4) == 'g' &&
        text.charAt(at + 5) == 's' &&
        text.charAt(at + 6) == '"' &&
        text.charAt(at + 7) == ':' &&
        reader.advance(8)
      }
    ) fail(reader, "tags")
    val tags      = readStrings(reader)
    if (reader.nextField()) fail(reader, "the end of the object")
    LineItem(sku, title, quantity, unitPrice, tags)
  }

  def readOrder(reader: Reader): Order = {
    if (
      !reader.openObject() || ! {
        val text = reader.source
        val at   = reader.nextPlace
        at + 5 <= text.length && text.charAt(at) == '"' &&
        text.charAt(at + 1) == 'i' &&
        text.charAt(at + 2) == 'd' &&
        text.charAt(at + 3) == '"' &&
        text.charAt(at + 4) == ':' &&
        reader.advance(5)
      }
    ) fail(reader, "id")
    val id        = reader.readLong()
    if (
      ! {
        val text = reader.source
        val at   = reader.nextPlace
        at + 10 <= text.length && text.charAt(at) == ',' &&
        text.charAt(at + 1) == '"' &&
        text.charAt(at + 2) == 's' &&
        text.charAt(at + 3) == 't' &&
        text.charAt(at + 4) == 'a' &&
        text.charAt(at + 5) == 't' &&
        text.charAt(at + 6) == 'u' &&
        text.charAt(at + 7) == 's' &&
        text.charAt(at + 8) == '"' &&
        text.charAt(at + 9) == ':' &&
        reader.advance(10)
      }
    ) fail(reader, "status")
    val status    = reader.readString()
    if (
      ! {
        val text = reader.source
        val at   = reader.nextPlace
        at + 12 <= text.length && text.charAt(at) == ',' &&
        text.charAt(at + 1) == '"' &&
        text.charAt(at + 2) == 'c' &&
        text.charAt(at + 3) == 'u' &&
        text.charAt(at + 4) == 's' &&
        text.charAt(at + 5) == 't' &&
        text.charAt(at + 6) == 'o' &&
        text.charAt(at + 7) == 'm' &&
        text.charAt(at + 8) == 'e' &&
        text.charAt(at + 9) == 'r' &&
        text.charAt(at + 10) == '"' &&
        text.charAt(at + 11) == ':' &&
        reader.advance(12)
      }
    ) fail(reader, "customer")
    val customer  = readCustomer(reader)
    if (
      ! {
        val text = reader.source
        val at   = reader.nextPlace
        at + 9 <= text.length && text.charAt(at) == ',' &&
        text.charAt(at + 1) == '"' &&
        text.charAt(at + 2) == 'i' &&
        text.charAt(at + 3) == 't' &&
        text.charAt(at + 4) == 'e' &&
        text.charAt(at + 5) == 'm' &&
        text.charAt(at + 6) == 's' &&
        text.charAt(at + 7) == '"' &&
        text.charAt(at + 8) == ':' &&
        reader.advance(9)
      }
    ) fail(reader, "items")
    val items     = readItems(reader)
    if (
      ! {
        val text = reader.source
        val at   = reader.nextPlace
        at + 9 <= text.length && text.charAt(at) == ',' &&
        text.charAt(at + 1) == '"' &&
        text.charAt(at + 2) == 't' &&
        text.charAt(at + 3) == 'o' &&
        text.charAt(at + 4) == 't' &&
        text.charAt(at + 5) == 'a' &&
        text.charAt(at + 6) == 'l' &&
        text.charAt(at + 7) == '"' &&
        text.charAt(at + 8) == ':' &&
        reader.advance(9)
      }
    ) fail(reader, "total")
    val total     = reader.readDouble()
    if (
      ! {
        val text = reader.source
        val at   = reader.nextPlace
        at + 13 <= text.length && text.charAt(at) == ',' &&
        text.charAt(at + 1) == '"' &&
        text.charAt(at + 2) == 'c' &&
        text.charAt(at + 3) == 'r' &&
        text.charAt(at + 4) == 'e' &&
        text.charAt(at + 5) == 'a' &&
        text.charAt(at + 6) == 't' &&
        text.charAt(at + 7) == 'e' &&
        text.charAt(at + 8) == 'd' &&
        text.charAt(at + 9) == 'A' &&
        text.charAt(at + 10) == 't' &&
        text.charAt(at + 11) == '"' &&
        text.charAt(at + 12) == ':' &&
        reader.advance(13)
      }
    ) fail(reader, "createdAt")
    val createdAt = reader.readString()
    val note      =
      if ({
        val text = reader.source
        val at   = reader.nextPlace
        at + 8 <= text.length && text.charAt(at) == ',' &&
        text.charAt(at + 1) == '"' &&
        text.charAt(at + 2) == 'n' &&
        text.charAt(at + 3) == 'o' &&
        text.charAt(at + 4) == 't' &&
        text.charAt(at + 5) == 'e' &&
        text.charAt(at + 6) == '"' &&
        text.charAt(at + 7) == ':' &&
        reader.advance(8)
      }) Some(reader.readString())
      else None
    if (reader.nextField()) fail(reader, "the end of the object")
    Order(id, status, customer, items, total, createdAt, note)
  }

  private def readStrings(reader: Reader): List[String] = {
    val strings = new ListBuffer[String]
    var hasNext = reader.openArray()
    while (hasNext) {
      strings += reader.readString()
      hasNext = reader.nextElement()
    }
    strings.toList
  }

  private def readItems(reader: Reader): List[LineItem] = {
    val items   = new ListBuffer[LineItem]
    var hasNext = reader.openArray()
    while (hasNext) {
      items += readLineItem(reader)
      hasNext = reader.nextElement()
    }
    items.toList
  }

}
