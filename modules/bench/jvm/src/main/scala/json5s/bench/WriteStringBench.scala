package json5s.bench

import json5s.bench.baseline.Wr
import json5s.internal.{Rules, Writer}
import org.openjdk.jmh.annotations.*

import scala.annotation.tailrec

/** Writes strings with the constant part `","` after each one. The result is the time for one string.
  *
  * Each candidate checks the space once for each string and writes the same bytes. The strings are the ones of
  * [[ReadStringBench]], without `single-quotes-32`, because a writer has only double quotes.
  */
@SuppressWarnings(Array("org.wartremover.warts.Var"))
abstract class WriteStringBench extends OrderBench {

  @Param(Array("ascii-8", "ascii-32", "ascii-256", "korean-32", "emoji-32", "escapes-32"))
  var kind: String = "" // scalafix:ok DisableSyntax.var

  private var documents: Array[Array[String]] = Array.empty // scalafix:ok DisableSyntax.var

  /** Forgets the old text. */
  def start(): Unit

  /** Writes the text without its quotes, and then `","`. */
  def writeString(text: String): Unit

  /** A copy of the text. */
  def result(): Array[Byte]

  @Setup
  def setup(): Unit = documents = StringForm.fromName(kind).fold(sys.error, identity).documents.map(_.toArray).toArray

  /** The bytes stay in the buffer of the writer, so the JIT compiler cannot remove the work. */
  @Benchmark
  @OperationsPerInvocation(256) // `StringForm.StringsPerDocument`. An annotation needs a constant.
  def write(): Unit = writeDocument(documents(nextIndex() & (StringForm.DocumentCount - 1)))

  final def writeDocument(strings: Array[String]): Unit = {
    start()
    writeAll(strings, 0)
  }

  @tailrec
  private def writeAll(strings: Array[String], index: Int): Unit =
    if (index < strings.length) {
      writeString(strings(index))
      writeAll(strings, index + 1)
    } else ()

}

object WriteStringBench {

  /** `","` as a word. */
  val Separator: Long = 0x222c22L

  val SeparatorLength: Int = 3

}

class Json5sWriteStringBench extends WriteStringBench {

  private val writer = new Writer

  override def start(): Unit = writer.start(Rules.Json)

  override def writeString(text: String): Unit = {
    writer.writeText(text, WriteStringBench.SeparatorLength)
    writer.writePart(WriteStringBench.Separator, WriteStringBench.SeparatorLength)
  }

  override def result(): Array[Byte] = writer.toBytes

}

class BaselineWriteStringBench extends WriteStringBench {

  private val writer = new Wr

  override def start(): Unit = writer.reset()

  override def writeString(text: String): Unit = {
    writer.str(text, WriteStringBench.SeparatorLength)
    writer.tok1(WriteStringBench.Separator, WriteStringBench.SeparatorLength)
  }

  override def result(): Array[Byte] = writer.result()

}
