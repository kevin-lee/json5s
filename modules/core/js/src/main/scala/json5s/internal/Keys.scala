package json5s.internal

import scala.scalajs.js

/** Finds the number of a field from its name. A key and a name are the same only when all their characters are.
  *
  * '''Not stable.''' It is public only for generated code, as [[Reader]].
  *
  * @param names the names of the fields, without duplicates. The number of a field is its place in this array.
  */
final class Keys(names: Array[String]) {

  /** The map of the engine, which does not mix up a name with a property such as `__proto__`. */
  private val numbers = {
    val map = new js.Map[String, Int]
    names.indices.foreach(i => map.update(names(i), i))
    map
  }

  /** The number of the field with this name, or -1. */
  private[json5s] def find(name: String): Int = {
    // without an `Option` for each key
    val number = numbers.asInstanceOf[js.Dynamic].get(name)
    if (js.isUndefined(number)) -1 else number.asInstanceOf[Int]
  }

}
