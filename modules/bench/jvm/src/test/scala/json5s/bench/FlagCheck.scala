package json5s.bench

import json5s.bench.baseline.{Mem, Proto}

/** `BaselineBenchSpec` runs this program in a JVM with the flag. */
object FlagCheck {

  val Success: String = "all documents are the same"

  def main(args: Array[String]): Unit = {
    val wrong = DocumentForm.all.filterNot { form =>
      val orders = DocumentForm.orders(form).toList
      Set(orders).contains(orders.map(order => Proto.read(DocumentForm.text(form, order), true)))
    }
    println(if (Mem.INTERNALS && wrong.isEmpty) Success else s"open=${Mem.INTERNALS.toString}, wrong=${wrong.toString}")
  }

}
