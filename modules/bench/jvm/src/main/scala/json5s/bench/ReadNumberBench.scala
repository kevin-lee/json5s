package json5s.bench

import json5s.MaxDepth
import json5s.bench.baseline.Rd
import json5s.internal.{Reader, Rules}
import org.openjdk.jmh.annotations.*
import org.openjdk.jmh.infra.Blackhole

import scala.annotation.tailrec

/** Reads numbers that follow each other without anything between them. The result is the time for one number. It includes
  * a small part of the time that `load` needs for the whole document.
  *
  * Each type of number has its own classes, so that a benchmark does not have to find the type for each number.
  */
@SuppressWarnings(Array("org.wartremover.warts.Var"))
abstract class ReadNumberBench extends OrderBench {

  private var documents: Array[Array[Byte]] = Array.empty // scalafix:ok DisableSyntax.var

  def kind: String

  def load(document: Array[Byte]): Unit

  @Setup
  def setup(): Unit = {
    val form = NumberForm.fromName(kind).fold(sys.error, identity)
    documents = form.documents.map(form.bytes).toArray
  }

  final protected def loadNext(): Unit = load(documents(nextIndex() & (NumberForm.DocumentCount - 1)))

}

@SuppressWarnings(Array("org.wartremover.warts.Var"))
abstract class ReadIntBench extends ReadNumberBench {

  @Param(Array("digits-1-2", "digits-1-9"))
  var kind: String = "" // scalafix:ok DisableSyntax.var

  def readInt(): Int

  @Benchmark
  @OperationsPerInvocation(256) // `NumberForm.NumbersPerDocument`. An annotation needs a constant.
  def read(blackhole: Blackhole): Unit = {
    loadNext()
    readAll(blackhole, NumberForm.NumbersPerDocument)
  }

  @tailrec
  private def readAll(blackhole: Blackhole, count: Int): Unit =
    if (count > 0) {
      blackhole.consume(readInt())
      readAll(blackhole, count - 1)
    } else ()

}

@SuppressWarnings(Array("org.wartremover.warts.Var"))
abstract class ReadLongBench extends ReadNumberBench {

  @Param(Array("digits-1-2", "digits-1-9", "digits-10", "digits-19"))
  var kind: String = "" // scalafix:ok DisableSyntax.var

  def readLong(): Long

  @Benchmark
  @OperationsPerInvocation(256)
  def read(blackhole: Blackhole): Unit = {
    loadNext()
    readAll(blackhole, NumberForm.NumbersPerDocument)
  }

  @tailrec
  private def readAll(blackhole: Blackhole, count: Int): Unit =
    if (count > 0) {
      blackhole.consume(readLong())
      readAll(blackhole, count - 1)
    } else ()

}

@SuppressWarnings(Array("org.wartremover.warts.Var"))
abstract class ReadDoubleBench extends ReadNumberBench {

  @Param(Array("price", "digits-16-17", "exponent"))
  var kind: String = "" // scalafix:ok DisableSyntax.var

  def readDouble(): Double

  @Benchmark
  @OperationsPerInvocation(256)
  def read(blackhole: Blackhole): Unit = {
    loadNext()
    readAll(blackhole, NumberForm.NumbersPerDocument)
  }

  @tailrec
  private def readAll(blackhole: Blackhole, count: Int): Unit =
    if (count > 0) {
      blackhole.consume(readDouble())
      readAll(blackhole, count - 1)
    } else ()

}

class Json5sReadIntBench extends ReadIntBench {
  private val reader                             = new Reader
  override def load(document: Array[Byte]): Unit = reader.load(document, 0, document.length, Rules.json, MaxDepth(128))
  override def readInt(): Int                    = reader.readInt()
}

class Json5sReadLongBench extends ReadLongBench {
  private val reader                             = new Reader
  override def load(document: Array[Byte]): Unit = reader.load(document, 0, document.length, Rules.json, MaxDepth(128))
  override def readLong(): Long                  = reader.readLong()
}

class Json5sReadDoubleBench extends ReadDoubleBench {
  private val reader                             = new Reader
  override def load(document: Array[Byte]): Unit = reader.load(document, 0, document.length, Rules.json, MaxDepth(128))
  override def readDouble(): Double              = reader.readDouble()
}

/** The frozen prototype. Its methods also test for one space before the number, and the generated code of the prototype
  * calls them in the same way.
  */
class BaselineReadIntBench extends ReadIntBench {
  private val reader                             = new Rd
  override def load(document: Array[Byte]): Unit = reader.reset(document, 0, document.length, false)
  override def readInt(): Int                    = reader.int()
}

class BaselineReadLongBench extends ReadLongBench {
  private val reader                             = new Rd
  override def load(document: Array[Byte]): Unit = reader.reset(document, 0, document.length, false)
  override def readLong(): Long                  = reader.long()
}

class BaselineReadDoubleBench extends ReadDoubleBench {
  private val reader                             = new Rd
  override def load(document: Array[Byte]): Unit = reader.reset(document, 0, document.length, false)
  override def readDouble(): Double              = reader.double()
}
