package json5s.bench.baseline

import java.nio.charset.StandardCharsets.UTF_8

/** Deterministic documents. Many different documents, so that the branch predictor cannot learn one by heart. */
object Data {
  private val latin  = "abcdefghijklmnopqrstuvwxyz"
  private val hangul = "가나다라마바사아자차카타파하고노도로모보소오조초코토포호구누두루무부수우주추쿠투푸후"

  final class G(seed: Long, korean: Boolean) {
    private val r                    = new java.util.Random(seed)
    def int(a: Int, b: Int): Int     = a + r.nextInt(b - a)
    def word(a: Int, b: Int): String = {
      val n = int(a, b); val sb = new StringBuilder; var i = 0;
      while (i < n) { sb.append(latin.charAt(r.nextInt(26))); i += 1 }; sb.toString
    }
    def text(a: Int, b: Int): String =
      if (!korean) List.fill(int(a, b))(word(2, 10)).mkString(" ")
      else
        List.fill(int(a, b))(new String(Array.fill(int(2, 5))(hangul.charAt(r.nextInt(hangul.length))))).mkString(" ")
    def cents(): Double              = int(100, 100000) / 100.0
    def order(): Order               = {
      val items = List.fill(int(2, 7))(
        LineItem(word(8, 13).toUpperCase, text(2, 7), int(1, 40), cents(), List.fill(int(0, 4))(word(3, 12)))
      )
      Order(
        1000000000L + r.nextInt(1000000000),
        List("NEW", "PAID", "SHIPPED", "CANCELLED")(r.nextInt(4)),
        Customer(
          int(1, 10000000).toLong,
          text(2, 3),
          word(5, 12) + "@" + word(5, 10) + ".example",
          r.nextBoolean(),
          Address(
            int(1, 999).toString + " " + text(2, 4),
            text(1, 2),
            int(10000, 99999).toString,
            List("AU", "KR", "US", "DE")(r.nextInt(4))
          )
        ),
        items,
        items.map(i => Math.round(i.unitPrice * i.quantity * 100)).sum / 100.0,
        f"2026-${int(1, 13)}%02d-${int(1, 29)}%02dT${int(0, 24)}%02d:${int(0, 60)}%02d:${int(0, 60)}%02dZ",
        if (r.nextInt(3) == 0) Some(text(4, 12)) else None
      )
    }
  }

  def orders(n: Int, korean: Boolean): Array[Order] = { val g = new G(2026, korean); Array.fill(n)(g.order()) }

  def write(o: Order): Array[Byte] = { val w = new Wr; Gen.writeOrder(w, o); w.result() }

  /** Two-space indentation, one space after the colon. */
  def pretty(b: Array[Byte]): Array[Byte] = {
    val s          = new String(b, UTF_8)
    val o          = new StringBuilder
    var d          = 0
    var i          = 0
    var str        = false
    def nl(): Unit = { o.append('\n'); var k = 0; while (k < d) { o.append("  "); k += 1 } }
    while (i < s.length) {
      val c = s.charAt(i)
      if (str) {
        o.append(c);
        if (c == '\\') { i += 1; o.append(s.charAt(i)) }
        else if (c == '"') str = false
      } else
        c match {
          case '"' => str = true; o.append(c)
          case '{' | '[' =>
            if (s.charAt(i + 1) == '}' || s.charAt(i + 1) == ']') {
              val _ = o.append(c).append(s.charAt(i + 1)); i += 1
            } else { o.append(c); d += 1; nl() }
          case '}' | ']' => d -= 1; nl(); o.append(c)
          case ',' => o.append(c); nl()
          case ':' => o.append(": ")
          case _ => o.append(c)
        }
      i += 1
    }
    o.toString.getBytes(UTF_8)
  }

  /** One space after each comma and colon, on one line. Several popular printers do this by default. */
  def spaced(b: Array[Byte]): Array[Byte] = {
    val s   = new String(b, UTF_8)
    val o   = new StringBuilder
    var str = false
    var i   = 0
    while (i < s.length) {
      val c = s.charAt(i)
      o.append(c)
      if (str) {
        if (c == '\\') { i += 1; o.append(s.charAt(i)) }
        else if (c == '"') str = false
      } else if (c == '"') str = true
      else if (c == ',' || c == ':') o.append(' ')
      i += 1
    }
    o.toString.getBytes(UTF_8)
  }

  /** The members of every object in reverse order: stable, but not the declared order. */
  def reversed(o: Order): Array[Byte] = {
    def q(s: String): String    = "\"" + s + "\""
    def ad(a: Address): String  =
      s"""{"country":${q(a.country)},"zip":${q(a.zip)},"city":${q(a.city)},"street":${q(a.street)}}"""
    def cu(c: Customer): String =
      s"""{"address":${ad(c.address)},"vip":${c.vip},"email":${q(c.email)},"name":${q(c.name)},"id":${c.id}}"""
    def li(i: LineItem): String = s"""{"tags":${i.tags.map(q).mkString("[", ",", "]")},"unitPrice":${num(
        i.unitPrice
      )},"quantity":${i.quantity},"title":${q(i.title)},"sku":${q(i.sku)}}"""
    s"""{${o.note.fold("")(n => "\"note\":" + q(n) + ",")}"createdAt":${q(o.createdAt)},"total":${num(
        o.total
      )},"items":${o.items.map(li).mkString("[", ",", "]")},"customer":${cu(o.customer)},"status":${q(
        o.status
      )},"id":${o.id}}""".getBytes(UTF_8)
  }
  private def num(d: Double): String  = {
    val b = new Array[Byte](64); new String(b, 0, Num.writeDouble(b, 0, d), UTF_8)
  }

  /** Reverses the members of the named classes only: a(ddress), c(ustomer), i(tem), o(rder). */
  def partly(o: Order, which: String): Array[Byte] = {
    def q(s: String): String                             = "\"" + s + "\""
    def obj(k: Char, fs: List[(String, String)]): String =
      (if (which.indexOf('s') >= 0) fs.sortBy { case (n, _) => n }
       else if (which.indexOf(k.toInt) >= 0) fs.reverse
       else fs).map { case (n, v) => q(n) + ":" + v }.mkString("{", ",", "}")
    def ad(a: Address): String                           =
      obj('a', List("street" -> q(a.street), "city" -> q(a.city), "zip" -> q(a.zip), "country" -> q(a.country)))
    def cu(c: Customer): String                          = obj(
      'c',
      List(
        "id"      -> c.id.toString,
        "name"    -> q(c.name),
        "email"   -> q(c.email),
        "vip"     -> c.vip.toString,
        "address" -> ad(c.address)
      )
    )
    def li(i: LineItem): String                          = obj(
      'i',
      List(
        "sku"       -> q(i.sku),
        "title"     -> q(i.title),
        "quantity"  -> i.quantity.toString,
        "unitPrice" -> num(i.unitPrice),
        "tags"      -> i.tags.map(q).mkString("[", ",", "]")
      )
    )
    obj(
      'o',
      List(
        "id"        -> o.id.toString,
        "status"    -> q(o.status),
        "customer"  -> cu(o.customer),
        "items"     -> o.items.map(li).mkString("[", ",", "]"),
        "total"     -> num(o.total),
        "createdAt" -> q(o.createdAt)
      ) ++ o.note.toList.map(n => "note" -> q(n))
    ).getBytes(UTF_8)
  }

  /** Pretty-printed JSON with only some JSON5 features: b(are keys), q(uotes), t(railing commas), c(omments). */
  def json5Part(o: Order, which: String): Array[Byte] = {
    def on(c: Char)(f: String => String)(s: String): String = if (which.indexOf(c.toInt) >= 0) f(s) else s
    val s                                                   = new String(pretty(write(o)), UTF_8)
    val a = on('b')(x => "(?m)^(\\s*)\"(\\w+)\": ".r.replaceAllIn(x, m => m.group(1) + m.group(2) + ": "))(s)
    val b = on('c')(_.replaceAll("(?m)^(\\s*)(\"?)(items|customer)(\"?): ", "$1// $3 of this order\n$1$2$3$4: "))(a)
    val c = on('q')(x => "(: |^ *)\"([^\"]*)\"(,?)$".r.pattern.matcher(x).replaceAll("$0"))(b)
    val d = on('q')(
      _.split("\n", -1)
        .map(l =>
          if (l.endsWith("\",") || l.endsWith("\"")) {
            val e = l.lastIndexOf('"'); val f = l.lastIndexOf('"', e - 1);
            l.substring(0, f) + "'" + l.substring(f + 1, e) + "'" + l.substring(e + 1)
          } else l
        )
        .mkString("\n")
    )(c)
    on('t')(_.replaceAll("(?m)([^,\\[{\\s])\n(\\s*)([\\]}])", "$1,\n$2$3"))(d).getBytes(UTF_8)
  }

  /** The same data in hand-written JSON5 style: comments, bare keys, single quotes, trailing commas. */
  def json5(o: Order): Array[Byte] = {
    val s   = new String(pretty(write(o)), UTF_8)
    val key = "(?m)^(\\s*)\"(\\w+)\": ".r
    val a   = key.replaceAllIn(s, m => m.group(1) + m.group(2) + ": ")
    val b   = a.replaceAll("(?m)^(\\s*)(items|customer): ", "$1// $2 of this order\n$1$2: ")
    val c   = b.replace('"', '\'')
    c.replaceAll("(?m)([^,\\[{\\s])\n(\\s*)([\\]}])", "$1,\n$2$3").getBytes(UTF_8)
  }
}
