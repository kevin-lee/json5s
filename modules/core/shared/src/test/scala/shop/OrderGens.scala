package shop

import hedgehog.*

object OrderGens {

  val text: Gen[String] = Gen.string(
    Gen.frequency1(
      8 -> Gen.alphaNum,
      1 -> Gen.element1(' ', '"', '\\', '\n', '\u0001', '\u2028', 'é', '한', '글', '?', '\ud800', '\udc00'),
    ),
    Range.linear(0, 30),
  )

  private val double: Gen[Double] = Gen.double(Range.linearFrac(-1e6, 1e6))
  private val long: Gen[Long]     = Gen.long(Range.constant(Long.MinValue, Long.MaxValue))

  val address: Gen[Address] =
    for {
      street  <- text
      city    <- text
      zip     <- text
      country <- text
    } yield Address(street, city, zip, country)

  val customer: Gen[Customer] =
    for {
      id      <- long
      name    <- text
      email   <- text
      vip     <- Gen.boolean
      address <- address
    } yield Customer(id, name, email, vip, address)

  val item: Gen[LineItem] =
    for {
      sku       <- text
      title     <- text
      quantity  <- Gen.int(Range.constant(Int.MinValue, Int.MaxValue))
      unitPrice <- double
      tags      <- text.list(Range.linear(0, 3))
    } yield LineItem(sku, title, quantity, unitPrice, tags)

  val order: Gen[Order] =
    for {
      id        <- long
      status    <- text
      customer  <- customer
      items     <- item.list(Range.linear(0, 4))
      total     <- double
      createdAt <- text
      note      <- text.option
    } yield Order(id, status, customer, items, total, createdAt, note)

}
