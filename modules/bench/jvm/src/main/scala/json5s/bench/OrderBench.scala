package json5s.bench

import json5s.bench.baseline.Order
import org.openjdk.jmh.annotations.*

import java.util.concurrent.TimeUnit

/** The settings of all benchmarks. New numbers compare with the old ones only when these settings stay the same.
  *
  * JMH needs fields that it can set, so the benchmark classes use `var`.
  */
@State(Scope.Thread)
@BenchmarkMode(Array(Mode.AverageTime))
@OutputTimeUnit(TimeUnit.NANOSECONDS)
@Fork(value = 1, jvmArgs = Array("-Xms2g", "-Xmx2g", "-Xmn1600m", "-XX:+UseSerialGC"))
@Warmup(iterations = 5, time = 300, timeUnit = TimeUnit.MILLISECONDS)
@Measurement(iterations = 4, time = 250, timeUnit = TimeUnit.MILLISECONDS)
@SuppressWarnings(Array("org.wartremover.warts.Var"))
abstract class OrderBench {

  private var index: Int = 0 // scalafix:ok DisableSyntax.var

  /** The documents take turns. */
  final protected def nextIndex(): Int = {
    index = (index + 1) & (DocumentForm.DocumentCount - 1)
    index
  }

  final protected def form(kind: String): DocumentForm =
    DocumentForm.fromName(kind).fold(sys.error, identity)

}

/** Reads strict JSON. A candidate extends this class and implements `readOrder`. */
@SuppressWarnings(Array("org.wartremover.warts.Var"))
abstract class OrderReadBench extends OrderBench {

  @Param(Array("compact", "spaced", "pretty", "reversed", "korean"))
  var kind: String = "" // scalafix:ok DisableSyntax.var

  private var documents: Array[Array[Byte]] = Array.empty // scalafix:ok DisableSyntax.var

  protected def readOrder(bytes: Array[Byte]): Order

  @Setup
  def setup(): Unit = documents = DocumentForm.documents(form(kind))

  @Benchmark
  def read(): Order = readOrder(documents(nextIndex()))

}

/** Reads with the rules of JSON5. A candidate extends this class and implements `readOrder`. */
@SuppressWarnings(Array("org.wartremover.warts.Var"))
abstract class OrderReadJson5Bench extends OrderBench {

  @Param(Array("json5"))
  var kind: String = "" // scalafix:ok DisableSyntax.var

  private var documents: Array[Array[Byte]] = Array.empty // scalafix:ok DisableSyntax.var

  protected def readOrder(bytes: Array[Byte]): Order

  @Setup
  def setup(): Unit = documents = DocumentForm.documents(form(kind))

  @Benchmark
  def read(): Order = readOrder(documents(nextIndex()))

}

/** Writes compact JSON. A candidate extends this class and implements `writeOrder`. */
@SuppressWarnings(Array("org.wartremover.warts.Var"))
abstract class OrderWriteBench extends OrderBench {

  @Param(Array("compact", "korean"))
  var kind: String = "" // scalafix:ok DisableSyntax.var

  private var orders: Array[Order] = Array.empty // scalafix:ok DisableSyntax.var

  protected def writeOrder(order: Order): Array[Byte]

  @Setup
  def setup(): Unit = orders = DocumentForm.orders(form(kind))

  @Benchmark
  def write(): Array[Byte] = writeOrder(orders(nextIndex()))

}
