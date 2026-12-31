package json5s.bench

import json5s.bench.baseline.Num
import json5s.internal.{NumberWriter, Rules}
import org.openjdk.jmh.annotations.*

import java.nio.charset.StandardCharsets
import scala.annotation.tailrec

/** Writes numbers one directly after the other into one array. The result is the time for one number.
  *
  * The array is large enough for all numbers, so no candidate checks its size. All numbers are finite, and all candidates
  * write the same bytes. Each type of number has its own classes, as in [[ReadNumberBench]].
  */
abstract class WriteNumberBench extends OrderBench {

  protected val bytes: Array[Byte] = new Array[Byte](WriteNumberBench.ArraySize)

  final protected def nextDocument(): Int = nextIndex() & (NumberForm.DocumentCount - 1)

  final protected def text(until: Int): String = new String(bytes, 0, until, StandardCharsets.US_ASCII)

}

object WriteNumberBench {

  /** The longest number has 25 bytes, and each candidate needs at most 32 bytes after the start of a number. */
  val ArraySize: Int = NumberForm.NumbersPerDocument * 25 + 32

  def numbers(kind: String): List[List[String]] = NumberForm.fromName(kind).fold(sys.error, _.documents)

}

@SuppressWarnings(Array("org.wartremover.warts.Var"))
abstract class WriteIntBench extends WriteNumberBench {

  @Param(Array("digits-1-2", "digits-1-9"))
  var kind: String = "" // scalafix:ok DisableSyntax.var

  private var numbers: Array[Array[Int]] = Array.empty // scalafix:ok DisableSyntax.var

  /** Writes the number at the place `at`, and returns the place after it. */
  def writeInt(bytes: Array[Byte], at: Int, value: Int): Int

  @Setup
  def setup(): Unit = numbers = WriteNumberBench.numbers(kind).map(_.map(_.toInt).toArray).toArray

  /** The place after the last number, so that no part of the work is unused. */
  @Benchmark
  @OperationsPerInvocation(256) // `NumberForm.NumbersPerDocument`. An annotation needs a constant.
  def write(): Int = writeAll(numbers(nextDocument()), 0, 0)

  final def textOf(values: Array[Int]): String = text(writeAll(values, 0, 0))

  @tailrec
  private def writeAll(values: Array[Int], index: Int, at: Int): Int =
    if (index < values.length) writeAll(values, index + 1, writeInt(bytes, at, values(index)))
    else at

}

@SuppressWarnings(Array("org.wartremover.warts.Var"))
abstract class WriteLongBench extends WriteNumberBench {

  @Param(Array("digits-1-2", "digits-1-9", "digits-10", "digits-19"))
  var kind: String = "" // scalafix:ok DisableSyntax.var

  private var numbers: Array[Array[Long]] = Array.empty // scalafix:ok DisableSyntax.var

  /** Writes the number at the place `at`, and returns the place after it. */
  def writeLong(bytes: Array[Byte], at: Int, value: Long): Int

  @Setup
  def setup(): Unit = numbers = WriteNumberBench.numbers(kind).map(_.map(_.toLong).toArray).toArray

  /** The place after the last number, so that no part of the work is unused. */
  @Benchmark
  @OperationsPerInvocation(256) // `NumberForm.NumbersPerDocument`. An annotation needs a constant.
  def write(): Int = writeAll(numbers(nextDocument()), 0, 0)

  final def textOf(values: Array[Long]): String = text(writeAll(values, 0, 0))

  @tailrec
  private def writeAll(values: Array[Long], index: Int, at: Int): Int =
    if (index < values.length) writeAll(values, index + 1, writeLong(bytes, at, values(index)))
    else at

}

/** `digits-1-9` has whole doubles. */
@SuppressWarnings(Array("org.wartremover.warts.Var"))
abstract class WriteDoubleBench extends WriteNumberBench {

  @Param(Array("digits-1-9", "price", "digits-16-17", "exponent"))
  var kind: String = "" // scalafix:ok DisableSyntax.var

  private var numbers: Array[Array[Double]] = Array.empty // scalafix:ok DisableSyntax.var

  /** Writes the number at the place `at`, and returns the place after it. */
  def writeDouble(bytes: Array[Byte], at: Int, value: Double): Int

  @Setup
  def setup(): Unit = numbers = WriteNumberBench.numbers(kind).map(_.map(_.toDouble).toArray).toArray

  /** The place after the last number, so that no part of the work is unused. */
  @Benchmark
  @OperationsPerInvocation(256) // `NumberForm.NumbersPerDocument`. An annotation needs a constant.
  def write(): Int = writeAll(numbers(nextDocument()), 0, 0)

  final def textOf(values: Array[Double]): String = text(writeAll(values, 0, 0))

  @tailrec
  private def writeAll(values: Array[Double], index: Int, at: Int): Int =
    if (index < values.length) writeAll(values, index + 1, writeDouble(bytes, at, values(index)))
    else at

}

class Json5sWriteIntBench extends WriteIntBench {
  override def writeInt(bytes: Array[Byte], at: Int, value: Int): Int = NumberWriter.writeInt(bytes, at, value)
}

class Json5sWriteLongBench extends WriteLongBench {
  override def writeLong(bytes: Array[Byte], at: Int, value: Long): Int = NumberWriter.writeLong(bytes, at, value)
}

class Json5sWriteDoubleBench extends WriteDoubleBench {
  override def writeDouble(bytes: Array[Byte], at: Int, value: Double): Int =
    NumberWriter.writeDouble(bytes, at, value, Rules.Json)
}

class BaselineWriteIntBench extends WriteIntBench {
  override def writeInt(bytes: Array[Byte], at: Int, value: Int): Int = Num.writeInt(bytes, at, value)
}

class BaselineWriteLongBench extends WriteLongBench {
  override def writeLong(bytes: Array[Byte], at: Int, value: Long): Int = Num.writeLong(bytes, at, value)
}

class BaselineWriteDoubleBench extends WriteDoubleBench {
  override def writeDouble(bytes: Array[Byte], at: Int, value: Double): Int = Num.writeDouble(bytes, at, value)
}
