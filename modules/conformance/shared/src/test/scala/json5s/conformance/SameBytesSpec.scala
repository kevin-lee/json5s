package json5s.conformance

import hedgehog.*
import hedgehog.runner.*
import json5s.*
import shop.{Address, Customer, LineItem, Order}

import java.nio.charset.StandardCharsets.UTF_8

/** One list of values has one expected text. Each platform must write exactly these bytes. */
object SameBytesSpec extends Properties {

  override def tests: List[Test] = List(
    example("whole numbers", testWholeNumbers),
    example("doubles", testDoubles),
    example("numbers that only JSON5 has", testNotFinite),
    example("true and false", testBooleans),
    example("strings", testStrings),
    example("an order", testOrder),
  )

  private def writes[A](value: A, json: String, json5: String)(implicit codec: Codec[A]): Result =
    Result.all(
      List(
        Json.encode(value).map(_.toList) ==== Right(json.getBytes(UTF_8).toList),
        Json.encodeToString(value) ==== Right(json),
        Json5.encode(value).map(_.toList) ==== Right(json5.getBytes(UTF_8).toList),
        Json5.encodeToString(value) ==== Right(json5),
      )
    )

  private def writesSame[A](value: A, text: String)(implicit codec: Codec[A]): Result = writes(value, text, text)

  def testWholeNumbers: Result =
    Result.all(
      List(
        writesSame(
          List(0, 7, -7, 10, 99, 100, 12345678, 123456789, Int.MaxValue, Int.MinValue),
          "[0,7,-7,10,99,100,12345678,123456789,2147483647,-2147483648]",
        ),
        writesSame(
          List(0L, -1L, 4294967296L, 9007199254740993L, 1000000000000000000L, Long.MaxValue, Long.MinValue),
          "[0,-1,4294967296,9007199254740993,1000000000000000000,9223372036854775807,-9223372036854775808]",
        ),
      )
    )

  def testDoubles: Result =
    writesSame(
      List(
        0d,
        -0d,
        1d,
        36970d,
        0.1d,
        -2.5d,
        19.99d,
        0.1d + 0.2d,
        1d / 3d,
        123456789012345680000d,
        1e21d,
        1.5e300d,
        0.000001d,
        0.0000001d,
        9007199254740993d,
        2e-323d,
        Double.MinPositiveValue,
        2.2250738585072014e-308d,
        Double.MaxValue,
      ),
      "[0,-0,1,36970,0.1,-2.5,19.99,0.30000000000000004,0.3333333333333333,123456789012345680000,1e+21,1.5e+300," +
        "0.000001,1e-7,9007199254740992,2e-323,5e-324,2.2250738585072014e-308,1.7976931348623157e+308]",
    )

  def testNotFinite: Result = {
    val values = List(Double.NaN, Double.PositiveInfinity, Double.NegativeInfinity)
    Result.all(
      List(
        Json.encode(values).left.map(_.render).map(_.toList) ==== Left("NaN is not a number of JSON at $[0]"),
        Json5.encode(values).map(_.toList) ==== Right("[NaN,Infinity,-Infinity]".getBytes(UTF_8).toList),
        Json5.encodeToString(values) ==== Right("[NaN,Infinity,-Infinity]"),
      )
    )
  }

  def testBooleans: Result = writesSame(List(true, false), "[true,false]")

  def testStrings: Result = {
    val values                           = List(
      "",
      "plain text",
      "\"quotes\" and 'single' \\ / \u007f",
      "\b\t\n\f\r\u0000\u001f",
      "é 한글 € 😀",
      "\ud800",
      "a\udc00b",
      "\udc00\ud800",
      "\u2027\u2028\u2029\u202a",
      "?" * 40 + "한" * 10 + "\n",
    )
    def text(separators: String): String =
      List(
        "",
        "plain text",
        "\\\"quotes\\\" and 'single' \\\\ / \u007f",
        "\\b\\t\\n\\f\\r\\u0000\\u001f",
        "é 한글 € 😀",
        "\\ud800",
        "a\\udc00b",
        "\\udc00\\ud800",
        s"\u2027$separators\u202a",
        "?" * 40 + "한" * 10 + "\\n",
      ).mkString("[\"", "\",\"", "\"]")
    writes(values, json = text("\u2028\u2029"), json5 = text("\\u2028\\u2029"))
  }

  def testOrder: Result = {
    val order = Order(
      1234567890123L,
      "PAID",
      Customer(42L, "김 \"K\"", "k@shop.example", vip = true, Address("1 Main St", "서울", "04524", "KR")),
      List(LineItem("A-1", "Teapot", 2, 19.99d, List("red", "새것")), LineItem("B", "", 1, 3d, Nil)),
      42.98d,
      "2026-12-30T12:34:56Z",
      Some("line\nend"),
    )
    writesSame(
      order,
      """{"id":1234567890123,"status":"PAID","customer":{"id":42,"name":"김 \"K\"","email":"k@shop.example",""" +
        """"vip":true,"address":{"street":"1 Main St","city":"서울","zip":"04524","country":"KR"}},"items":[""" +
        """{"sku":"A-1","title":"Teapot","quantity":2,"unitPrice":19.99,"tags":["red","새것"]},""" +
        """{"sku":"B","title":"","quantity":1,"unitPrice":3,"tags":[]}],"total":42.98,""" +
        """"createdAt":"2026-12-30T12:34:56Z","note":"line\nend"}""",
    )
  }

}
