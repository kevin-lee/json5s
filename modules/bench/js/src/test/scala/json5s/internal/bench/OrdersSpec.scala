package json5s.internal.bench

import hedgehog.*
import hedgehog.runner.*
import json5s.bench.baseline.Order

import java.nio.charset.StandardCharsets.UTF_8
import scala.scalajs.js
import scala.scalajs.js.typedarray.*

/** The benchmark for Node.js measures what it says: the documents are the ones of the design, and both candidates give the
  * same results.
  */
object OrdersSpec extends Properties {

  override def tests: List[Test] = List(
    example("the bytes of all documents are the bytes that the design measured", testDigests),
    example("both candidates write the same text and the same bytes", testWrite),
    example("both candidates read the orders back", testRead),
    example("each operation runs", testOperations),
  )

  private val documents: List[(String, Array[Order], String)] = List(
    // the hashes of `DocumentFormSpec`
    ("ascii", Orders.make(korean = false), "dbb0e32a8096ba40"),
    ("korean", Orders.make(korean = true), "775de8388ebf29f0"),
  )

  private def candidates: List[Candidate] = List("json5s", "baseline").map(Candidate.fromName)

  /** A line feed follows each document, as in `DocumentFormSpec`. */
  private def digest(all: Array[Array[Byte]]): String = {
    val hash = js.Dynamic.global.process.getBuiltinModule("node:crypto").createHash("sha256")
    all.foreach(bytes => hash.update((bytes :+ '\n'.toByte).toTypedArray))
    hash.digest("hex").asInstanceOf[String].take(16)
  }

  def testDigests: Result =
    Result.all(
      for {
        candidate                <- candidates
        (name, orders, expected) <- documents
      } yield (digest(orders.map(candidate.writeBytes)) ==== expected).log(s"$name ${candidate.name}")
    )

  def testWrite: Result =
    Result.all(
      for {
        candidate      <- candidates
        (_, orders, _) <- documents
      } yield Result.assert(
        orders.forall(order => candidate.writeString(order) == new String(candidate.writeBytes(order), UTF_8))
      )
    )

  def testRead: Result =
    Result.all(
      for {
        candidate      <- candidates
        (_, orders, _) <- documents
        texts = orders.map(candidate.writeString)
      } yield Result.all(
        List(
          texts.map(candidate.readString).toList ==== orders.toList,
          texts.map(text => candidate.readBytes(text.getBytes(UTF_8))).toList ==== orders.toList,
        )
      )
    )

  def testOperations: Result = {
    val orders = Orders.make(korean = false).take(2)
    for {
      candidate <- candidates
      name      <- List("ReadString", "ReadBytes", "WriteString", "WriteStringAndUseIt", "WriteBytes")
    } OrderBenchJs.operation(name, candidate, orders)()
    Result.success
  }

}
