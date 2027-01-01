package json5s.internal

import scala.annotation.unused

/** One object that calls use again and again. JavaScript has one thread, so one slot is enough.
  *
  * A call takes the object out of the slot and puts it back at the end. A nested call finds the slot empty and makes a new
  * object. The `Pool` for the JVM and Scala Native has the same methods.
  */
final private[json5s] class Pool[A <: AnyRef](make: () => A) {

  private var value: AnyRef = null

  def slot(): Int = 0

  def take(@unused slot: Int): A = {
    val taken = value
    value = null
    if (taken eq null) make() else taken.asInstanceOf[A]
  }

  def give(@unused slot: Int, newValue: A): Unit = value = newValue

}
