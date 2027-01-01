package json5s.internal

import java.util.concurrent.atomic.AtomicReferenceArray

/** Objects that calls use again and again, in a small array of slots.
  *
  * A call takes the object out of the slot of its thread and puts it back at the end. A nested call, or another thread
  * with the same slot, finds the slot empty and makes a new object. So no two calls have the same object, and the memory
  * does not grow with the number of threads. A virtual thread can move to another processor during a call, because the
  * call keeps the number of its slot.
  */
final private[json5s] class Pool[A <: AnyRef](make: () => A) {

  private val count = Pool.slotsFor(Runtime.getRuntime.availableProcessors)
  private val slots = new AtomicReferenceArray[AnyRef]((count + 1) * Pool.Stride)

  /** The slot of the current thread. */
  def slot(): Int = ((Thread.currentThread.getId.toInt & (count - 1)) + 1) * Pool.Stride

  /** Takes the object out of a slot, or makes a new one when the slot is empty. */
  def take(slot: Int): A = {
    val value = slots.getAndSet(slot, null)
    if (value eq null) make() else value.asInstanceOf[A]
  }

  /** Puts an object into a slot. It replaces the object of another call that ended before. */
  def give(slot: Int, value: A): Unit = slots.lazySet(slot, value)

}

private[json5s] object Pool {

  /** No object with a larger buffer goes back to its slot, so that one large document does not use memory forever. The
    * next call makes a new object. Large documents then need up to 3% more time to read, and 5 to 18% more to write.
    */
  final val LargestBuffer = 64 * 1024

  /** The distance between two slots. Each slot then has its own cache line, also when a reference needs only 4 bytes. */
  final private val Stride = 32

  /** A power of two, and at least two slots for each processor. */
  def slotsFor(processors: Int): Int = Integer.highestOneBit(processors * 2 - 1) * 2

}
