package json5s.bench.baseline

import java.util.concurrent.atomic.AtomicReferenceArray

/** Fixed number of slots. A caller takes the state out of its slot, so a nested call or a second thread finds an empty slot and makes a new state. */
final class Pool[A >: Null <: AnyRef](make: () => A) {
  final private val Stride = 32 // 128-byte cache lines with 4-byte references
  private val n            = Integer.highestOneBit(Math.max(1, Runtime.getRuntime.availableProcessors) * 2 - 1) * 2
  private val slots        = new AtomicReferenceArray[A]((n + 1) * Stride)

  @SuppressWarnings(Array("deprecation"))
  def slot(): Int              = ((Thread.currentThread.getId.toInt & (n - 1)) + 1) * Stride
  def take(i: Int): A          = { val a = slots.getAndSet(i, null); if (a eq null) make() else a }
  def give(i: Int, a: A): Unit = slots.lazySet(i, a)
}

/** The entry points of the prototype. */
object Proto {
  private val readers = new Pool[Rd](() => new Rd)
  private val writers = new Pool[Wr](() => new Wr)

  def read(b: Array[Byte], json5: Boolean): Order = {
    val i = readers.slot()
    val r = readers.take(i)
    r.reset(b, 0, b.length, json5)
    val o = Gen.readOrder(r)
    r.endOfInput()
    r.reset(Proto.empty, 0, 0, false)
    readers.give(i, r)
    o
  }
  def write(o: Order): Array[Byte]                = {
    val i = writers.slot()
    val w = writers.take(i)
    w.reset()
    Gen.writeOrder(w, o)
    val b = w.result()
    writers.give(i, w)
    b
  }
  private val empty                               = new Array[Byte](0)
}
