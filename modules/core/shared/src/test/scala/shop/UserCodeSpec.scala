package shop

import hedgehog.*
import hedgehog.runner.*
import json5s.*

/** The code of sections 10.1 and 10.2 of the design, and everything else that a user calls. It is outside the package
  * `json5s`, so it can use only the public methods.
  */
object UserCodeSpec extends Properties {

  override def tests: List[Test] = List(
    example("the entry points of the design", testEntryPoints),
    property("an order in all entry points", testRoundTrip),
    example("the text of an order", testText),
    example("options are named types", testOptions),
    example("a failed emap names the place where the value starts", testEmap),
    example("the message of a failed emap cannot start a new line in a log", testEscapedMessage),
    property("imap changes a codec", testImap),
    example("a decoder and an encoder alone", testHalves),
    example("a codec from a decoder and an encoder", testFrom),
    example("codecs of the simple types", testSimpleTypes),
    example("a codec that decodes a text inside a text", testNested),
    example("a failure inside a nested call", testNestedFailure),
  )

  final case class Email(value: String)
  object Email {
    def fromString(text: String): Either[String, Email] =
      Either.cond(text.contains("@"), Email(text), s"expected an email address, but it was $text")

    implicit val emailCodec: Codec[Email] = Codec[String].emap(Email.fromString)(email => email.value)
  }

  private val address = Address("Main Road 1", "서울", "04524", "KR")
  private val text    = """{"street":"Main Road 1","city":"서울","zip":"04524","country":"KR"}"""
  private val bytes   = text.getBytes("UTF-8")

  /** The part of an error that most tests compare. */
  private def place[A](result: Either[DecodeError, A]): Either[(String, String, Int), A] =
    result.left.map(error => (error.message, error.path.render, error.position))

  def testEntryPoints: Result = {
    val strict: Either[DecodeError, Address]      = Json.decode[Address](bytes)
    val relaxed: Either[DecodeError, Address]     = Json5.decodeString[Address](text)
    val asBytes: Either[EncodeError, Array[Byte]] = Json.encode(address)
    Result.all(
      List(
        strict ==== Right(address),
        relaxed ==== Right(address),
        asBytes.map(_.toList) ==== Right(bytes.toList),
        Json.encodeToString(address) ==== Right(text),
      )
    )
  }

  def testRoundTrip: Property =
    for {
      order  <- OrderGens.order.log("order")
      before <- Gen.string(Gen.alphaNum, Range.linear(0, 5)).log("before")
      after  <- Gen.string(Gen.alphaNum, Range.linear(0, 5)).log("after")
    } yield {
      def part(bytes: Array[Byte]): (Array[Byte], Int, Int) =
        (before.getBytes("UTF-8") ++ bytes ++ after.getBytes("UTF-8"), before.length, before.length + bytes.length)

      Result.all(
        List(
          Json.encode(order).map(Json.decode[Order](_)) ==== Right(Right(order)),
          Json.encode(order).map(Json5.decode[Order](_)) ==== Right(Right(order)),
          Json5.encode(order).map(Json5.decode[Order](_)) ==== Right(Right(order)),
          Json.encodeToString(order).map(Json.decodeString[Order](_)) ==== Right(Right(order)),
          Json5.encodeToString(order).map(Json5.decodeString[Order](_)) ==== Right(Right(order)),
          Json.encode(order).map(new String(_, "UTF-8")) ==== Json.encodeToString(order),
          Json5.encode(order).map(new String(_, "UTF-8")) ==== Json5.encodeToString(order),
          Json.encode(order).map(part).map { case (all, from, until) => Json.decodePart[Order](all, from, until) } ====
            Right(Right(order)),
          Json5.encode(order).map(part).map {
            case (all, from, until) => Json5.decodePartWith[Order](ReadOptions.json5)(all, from, until)
          } ==== Right(Right(order)),
          Json.encodeToString(order).map(Json.decodeStringWith[Order](ReadOptions.json)(_)) ==== Right(Right(order)),
        )
      )
    }

  def testText: Result = {
    val item     = LineItem("A-1", "Cup \"big\"", 2, 4.5, List("new", "blue"))
    val customer = Customer(7L, "Kim", "kim@example.com", vip = true, address)
    val order    = Order(1L, "paid", customer, List(item, item.copy(tags = Nil)), 9d, "2027-01-02", Some("fast"))
    val items    =
      """[{"sku":"A-1","title":"Cup \"big\"","quantity":2,"unitPrice":4.5,"tags":["new","blue"]},""" +
        """{"sku":"A-1","title":"Cup \"big\"","quantity":2,"unitPrice":4.5,"tags":[]}]"""
    val expected =
      s"""{"id":1,"status":"paid","customer":{"id":7,"name":"Kim","email":"kim@example.com","vip":true,"address":$text},""" +
        s""""items":$items,"total":9,"createdAt":"2027-01-02","note":"fast"}"""
    Result.all(
      List(
        Json.encodeToString(order) ==== Right(expected),
        Json5.encodeToString(order) ==== Right(expected),
        Json.encodeToString(order.copy(note = None)) ==== Right(expected.replace(",\"note\":\"fast\"", "")),
        Json.decodeString[Order](expected.replace("\"fast\"", "null")) ==== Right(order.copy(note = None)),
      )
    )
  }

  def testOptions: Result = {
    val options  = ReadOptions.json5.withUnknownFields(UnknownFields.Reject).withMaxDepth(MaxDepth(64))
    val keepLast = ReadOptions.json5.withDuplicateKeys(DuplicateKeys.KeepLast)
    val unknown  = text.replace("\"zip\"", "\"more\": {\"a\":[1]},\"zip\"")
    val repeated = text.replace("\"zip\"", "\"street\": \"Side Road\",\"zip\"")
    val nested   = """{"more":[[1]],"street":"a","city":"b","zip":"c","country":"d"}"""
    Result.all(
      List(
        Json5.decodeWith[Address](options)(bytes) ==== Right(address),
        Json.decodeString[Address](unknown) ==== Right(address),
        place(Json5.decodeStringWith[Address](options)(unknown)) ====
          Left(("expected a known field", "$.more", unknown.indexOf("{\"a\""))),
        place(Json.decodeString[Address](repeated)) ====
          Left(("expected each field only once", "$.street", repeated.indexOf("\"Side"))),
        Json5.decodeStringWith[Address](keepLast)(repeated) ==== Right(address.copy(street = "Side Road")),
        // the options of one call do not change the next one
        Json5.decodeString[Address](repeated).isLeft ==== true,
        Json5.decodeString[Address](unknown) ==== Right(address),
        place(Json.decodeStringWith[Address](ReadOptions.json.withMaxDepth(MaxDepth(2)))(nested)) ====
          Left(("expected at most 2 open objects and arrays", "$.more[0]", 9)),
        Json.decodeStringWith[Address](ReadOptions.json.withMaxDepth(MaxDepth(3)))(nested) ====
          Right(Address("a", "b", "c", "d")),
        place(Json.decodeString[Customer]("""{"id":1,"vip":true,"address":{"zip":"1","street":"a"}}""")) ====
          Left(("expected the fields city, country", "$.address", 29)),
      )
    )
  }

  def testEmap: Result =
    Result.all(
      List(
        Json.decodeString[Email]("\"a@b\"") ==== Right(Email("a@b")),
        Json.encodeToString(Email("a@b")) ==== Right("\"a@b\""),
        place(Json.decodeString[List[Email]]("""["a@b", "한글", "c@d"]""")) ====
          Left(("expected an email address, but it was 한글", "$[1]", 8)),
        place(Json.decode[List[Email]]("""["한@b", "bad"]""".getBytes("UTF-8"))) ====
          Left(("expected an email address, but it was bad", "$[1]", 10)),
        Json.decodeString[Email](" 'a'").left.map(_.message) ==== Left("expected a string"),
        Json5.decodeString[Email](" 'a'").left.map(_.render) ====
          Left("expected an email address, but it was a at $ (line 1, column 2)\n   >>>'a'"),
      )
    )

  def testEscapedMessage: Result =
    Json
      .decodeString[Email]("\"a\\nb\\u001b\"")
      .left
      .map(error => (error.message, error.render.linesIterator.size)) ====
      Left(("expected an email address, but it was a\nb\u001b", 2))

  def testImap: Property =
    for {
      number <- Gen.int(Range.constant(Int.MinValue, Int.MaxValue)).log("number")
    } yield {
      val codec = Codec[Int].imap(_.toLong + 1L)(long => (long - 1L).toInt)
      Result.all(
        List(
          Json.encodeToString(number.toLong + 1L)(codec) ==== Right(number.toString),
          Json.decodeString(number.toString)(codec) ==== Right(number.toLong + 1L),
        )
      )
    }

  def testHalves: Result = {
    val length: Decoder[Int]     = Decoder[String].map(_.length)
    val positive: Decoder[Int]   = Decoder[Int].emap(n => Either.cond(n > 0, n, "expected a positive number"))
    val shout: Encoder[String]   = Encoder[String].contramap(_ + "!")
    val numbers: Decoder[String] = Decoder[List[Int]].map(_.sum.toString)
    Result.all(
      List(
        Json.decodeString("\"abc\"")(length) ==== Right(3),
        Json.decodeString("5")(positive) ==== Right(5),
        place(Json.decodeString(" -5")(positive)) ==== Left(("expected a positive number", "$", 1)),
        Json.encodeToString("a")(shout) ==== Right("\"a!\""),
        Json.decodeString("[1,2]")(numbers) ==== Right("3"),
        Json.decodeString("[\"ab\"]")(Decoder.listDecoder(length)) ==== Right(List(2)),
        Json.encodeToString(List("a"))(Encoder.listEncoder(shout)) ==== Right("[\"a!\"]"),
      )
    )
  }

  def testFrom: Result = {
    val codec: Codec[Int] = Codec.from(Decoder[String].map(_.length), Encoder[String].contramap(n => "x" * n))
    Result.all(
      List(Json.decodeString("\"abc\"")(codec) ==== Right(3), Json.encodeToString(2)(codec) ==== Right("\"xx\""))
    )
  }

  def testSimpleTypes: Result =
    Result.all(
      List(
        Json.decodeString[Int]("-2147483648") ==== Right(Int.MinValue),
        Json.encodeToString(Int.MinValue) ==== Right("-2147483648"),
        Json.decodeString[Long]("-9223372036854775808") ==== Right(Long.MinValue),
        Json.encodeToString(Long.MinValue) ==== Right("-9223372036854775808"),
        Json.decodeString[Double]("-1.7976931348623157E308") ==== Right(Double.MinValue),
        Json.encodeToString(List(0.1, 5d)) ==== Right("[0.1,5]"),
        Json.decodeString[List[Boolean]]("[true, false]") ==== Right(List(true, false)),
        Json.encodeToString(List(List(true), Nil, List(false))) ==== Right("[[true],[],[false]]"),
        Json.decodeString[String]("\"\"") ==== Right(""),
        Json.encodeToString("") ==== Right("\"\""),
        Json.decodeString[List[Int]]("[]") ==== Right(Nil),
        place(Json.decodeString[List[Int]]("[1,]")) ==== Left(("expected a value", "$[1]", 3)),
        Json5.decodeString[List[Int]]("[1,]") ==== Right(List(1)),
        place(Json.decodeString[Int]("1 2")) ==== Left(("expected the end of the input", "$", 2)),
        place(Json.decodeString[Int]("")) ==== Left(("expected a number", "$", 0)),
      )
    )

  /** The nested call uses another reader and another writer, because the slot is empty during the outer call. */
  private val nested: Codec[Address] =
    Codec[String].emap(text => Json.decodeString[Address](text).left.map(_.render))(address =>
      Json.encodeToString(address).fold(_.render, identity)
    )

  def testNested: Result = {
    val codec = Codec.listCodec(nested)
    val value = List(address, address.copy(city = "부산"), address)
    Json.encode(value)(codec).map(Json.decode(_)(codec)) ==== Right(Right(value))
  }

  def testNestedFailure: Result = {
    val codec = Codec.listCodec(nested)
    place(Json.decodeString("""["{}", "x"]""")(codec)) ====
      Left(("expected the fields street, city, zip, country at $ (line 1, column 1)\n  >>>{}", "$[0]", 1))
  }

}
