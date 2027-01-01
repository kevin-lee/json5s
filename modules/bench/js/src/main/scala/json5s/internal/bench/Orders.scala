package json5s.internal.bench

import json5s.bench.baseline.{Address, Customer, LineItem, Order}

import java.util.Random

/** The 512 orders of `modules/bench/jvm`. That code needs the writer for the JVM, so the generator is here again.
  * `OrdersSpec` compares the hash of the documents with the one of the design.
  */
object Orders {

  private val latin  = "abcdefghijklmnopqrstuvwxyz"
  private val hangul = "가나다라마바사아자차카타파하고노도로모보소오조초코토포호구누두루무부수우주추쿠투푸후"

  def make(korean: Boolean): Array[Order] = {
    val generator = new Orders(new Random(2026L), korean)
    Array.fill(512)(generator.order())
  }

}

final private class Orders(random: Random, korean: Boolean) {
  import Orders.*

  private def int(from: Int, until: Int): Int = from + random.nextInt(until - from)

  private def word(from: Int, until: Int): String =
    Array.fill(int(from, until))(latin.charAt(random.nextInt(26))).mkString

  private def text(from: Int, until: Int): String =
    List
      .fill(int(from, until))(
        if (korean) Array.fill(int(2, 5))(hangul.charAt(random.nextInt(hangul.length))).mkString else word(2, 10)
      )
      .mkString(" ")

  private def item(): LineItem =
    LineItem(
      word(8, 13).toUpperCase,
      text(2, 7),
      int(1, 40),
      int(100, 100000) / 100.0,
      List.fill(int(0, 4))(word(3, 12)),
    )

  private def address(): Address =
    Address(
      s"${int(1, 999).toString} ${text(2, 4)}",
      text(1, 2),
      int(10000, 99999).toString,
      List("AU", "KR", "US", "DE")(random.nextInt(4)),
    )

  private def customer(): Customer =
    Customer(
      int(1, 10000000).toLong,
      text(2, 3),
      s"${word(5, 12)}@${word(5, 10)}.example",
      random.nextBoolean(),
      address(),
    )

  private def time(): String =
    f"2026-${int(1, 13)}%02d-${int(1, 29)}%02dT${int(0, 24)}%02d:${int(0, 60)}%02d:${int(0, 60)}%02dZ"

  /** The order of the random numbers is a part of the data. */
  def order(): Order = {
    val items = List.fill(int(2, 7))(item())
    Order(
      1000000000L + random.nextInt(1000000000),
      List("NEW", "PAID", "SHIPPED", "CANCELLED")(random.nextInt(4)),
      customer(),
      items,
      items.map(item => Math.round(item.unitPrice * item.quantity * 100)).sum / 100.0,
      time(),
      if (random.nextInt(3) == 0) Some(text(4, 12)) else None,
    )
  }

}
