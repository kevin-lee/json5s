package json5s.internal.bench

import json5s.bench.baseline.Order

import java.nio.charset.StandardCharsets.UTF_8
import scala.annotation.unused
import scala.scalajs.js

/** Measures one operation of one candidate, and prints the time for one order. `modules/bench/run-js.sh` starts a new
  * Node.js for each measurement, so that the code of one candidate does not change the speed of the other.
  *
  * The arguments are the operation, the candidate and the documents (`ascii` or `korean`).
  */
object OrderBenchJs {

  private val Rounds = 120

  /** The shortest time of a round in milliseconds. */
  private val RoundTime = 10.0

  /** The engine must not leave out a result, so each one counts here. */
  private var sink = 0

  private def now(): Double = js.Dynamic.global.performance.now().asInstanceOf[Double]

  /** The time of `repeats` calls in milliseconds. */
  private def time(run: () => Unit, repeats: Int): Double = {
    val start = now()
    var i     = 0
    while (i < repeats) {
      run()
      i += 1
    }
    now() - start
  }

  /** The best and the median time of one call in nanoseconds. */
  private def measure(run: () => Unit): (Double, Double) = {
    var repeats = 1
    while (time(run, repeats) < RoundTime) repeats *= 2
    val times   = Array.fill(Rounds)(time(run, repeats) * 1e6 / repeats).sorted
    (times(0), times(Rounds / 2))
  }

  /** One pass over all orders. */
  private def pass[A](inputs: Array[A], use: A => Int): () => Unit = () => {
    var i = 0
    while (i < inputs.length) {
      sink += use(inputs(i))
      i += 1
    }
  }

  private def size(order: Order): Int = if (order eq null) 0 else 1

  def operation(name: String, candidate: Candidate, orders: Array[Order]): () => Unit = {
    def bytes = orders.map(candidate.writeBytes)
    name match {
      case "ReadString" =>
        // a string from the decoder is one piece, as the text of a file or of a response
        pass(bytes.map(new String(_, UTF_8)).map(flat), (text: String) => size(candidate.readString(text)))
      case "ReadBytes" => pass(bytes, (input: Array[Byte]) => size(candidate.readBytes(input)))
      case "WriteString" => pass(orders, (order: Order) => candidate.writeString(order).length)
      // the engine joins the pieces only when a program uses the characters
      case "WriteStringAndUseIt" =>
        pass(
          orders,
          (order: Order) => {
            val text = candidate.writeString(order)
            text.charAt(text.length - 1).toInt
          },
        )
      case "WriteBytes" => pass(orders, (order: Order) => candidate.writeBytes(order).length)
      case _ => throw new IllegalArgumentException(s"unknown operation `$name`")
    }
  }

  private def flat(text: String): String = js.JSON.parse(js.JSON.stringify(text)).asInstanceOf[String]

  def main(@unused args: Array[String]): Unit = {
    // Scala.js passes no arguments. The first two are Node.js and this program.
    val arguments = js.Dynamic.global.process.argv.asInstanceOf[js.Array[String]].toList.drop(2)
    arguments match {
      case name :: candidate :: documents :: Nil =>
        val orders         = Orders.make(documents == "korean")
        val (best, median) = measure(operation(name, Candidate.fromName(candidate), orders))
        if (sink == 0) throw new IllegalStateException("no results")
        println(f"$name $documents $candidate ${best / orders.length}%.1f ${median / orders.length}%.1f")
      case _ => throw new IllegalArgumentException("expected an operation, a candidate, and ascii or korean")
    }
  }

}
