package json5s.bench

import json5s.MaxDepth
import json5s.bench.baseline.Rd
import json5s.internal.{Reader, Rules}
import org.openjdk.jmh.annotations.*
import org.openjdk.jmh.infra.Blackhole

import scala.annotation.tailrec

/** Reads strings that follow each other without anything between them. The result is the time for one string. It includes
  * a small part of the time that `load` needs for the whole document.
  *
  * `single-quotes-32` needs the rules of JSON5, so `load` always uses them.
  */
@SuppressWarnings(Array("org.wartremover.warts.Var"))
abstract class ReadStringBench extends OrderBench {

  @Param(Array("ascii-8", "ascii-32", "ascii-256", "single-quotes-32", "korean-32", "emoji-32", "escapes-32"))
  var kind: String = "" // scalafix:ok DisableSyntax.var

  private var documents: Array[Array[Byte]] = Array.empty // scalafix:ok DisableSyntax.var

  def load(document: Array[Byte]): Unit

  /** Reads the string at the current place, with its quotes. */
  def readString(): String

  @Setup
  def setup(): Unit = {
    val form = StringForm.fromName(kind).fold(sys.error, identity)
    documents = form.documents.map(form.bytes).toArray
  }

  @Benchmark
  @OperationsPerInvocation(256) // `StringForm.StringsPerDocument`. An annotation needs a constant.
  def read(blackhole: Blackhole): Unit = {
    load(documents(nextIndex() & (StringForm.DocumentCount - 1)))
    readAll(blackhole, StringForm.StringsPerDocument)
  }

  @tailrec
  private def readAll(blackhole: Blackhole, count: Int): Unit =
    if (count > 0) {
      blackhole.consume(readString())
      readAll(blackhole, count - 1)
    } else ()

}

class Json5sReadStringBench extends ReadStringBench {

  private val reader = new Reader

  override def load(document: Array[Byte]): Unit = reader.load(document, 0, document.length, Rules.json5, MaxDepth(128))

  override def readString(): String = reader.readString()

}

/** The frozen prototype. Its `readString` also skips white space, so this class compares a double quote directly, as the
  * generated code of the prototype does.
  */
class BaselineReadStringBench extends ReadStringBench {

  private val reader = new Rd

  override def load(document: Array[Byte]): Unit = reader.reset(document, 0, document.length, true)

  override def readString(): String = if (reader.tok1('"'.toLong, 0xffL, 1)) reader.str() else reader.readString()

}
