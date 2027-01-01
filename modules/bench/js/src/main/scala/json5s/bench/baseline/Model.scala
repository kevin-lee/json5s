package json5s.bench.baseline

final case class Address(street: String, city: String, zip: String, country: String)
final case class Customer(id: Long, name: String, email: String, vip: Boolean, address: Address)
final case class LineItem(sku: String, title: String, quantity: Int, unitPrice: Double, tags: List[String])
final case class Order(
  id: Long,
  status: String,
  customer: Customer,
  items: List[LineItem],
  total: Double,
  createdAt: String,
  note: Option[String]
)
