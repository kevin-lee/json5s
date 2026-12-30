package json5s.internal

import scala.scalanative.annotation.alwaysinline
import scala.scalanative.libc.string.memcpy
import scala.scalanative.runtime.ByteArray
import scala.scalanative.unsafe.*
import scala.scalanative.unsigned.*

/** Loads and stores 2, 4 or 8 bytes at any place of a byte array, in little-endian order.
  *
  * The JVM has a Java class with the same name and the same methods. Here, nothing checks the bounds of the array, so a
  * caller must make sure that all bytes are inside the array.
  *
  * Each method copies the bytes to or from a local variable with `memcpy`. LLVM turns a copy of a fixed size into one
  * load or one store. Two other ways do not work:
  *   - A cast of the pointer to `Ptr[Long]` is not defined behavior, because LLVM may assume an aligned address.
  *   - Eight loads of single bytes stay eight loads when the program uses threads. Scala Native makes them atomic then,
  *     and LLVM does not merge atomic loads.
  *
  * `memcpy` uses the byte order of the machine, so this code is right only on little-endian machines.
  */
private[json5s] object Mem {

  @alwaysinline private def at(bytes: Array[Byte], index: Int): Ptr[Byte] =
    bytes.asInstanceOf[ByteArray].atUnsafe(index)

  @alwaysinline def getLong(bytes: Array[Byte], index: Int): Long = {
    val word = stackalloc[Long]()
    val _    = memcpy(word, at(bytes, index), 8.toCSize)
    !word
  }

  @alwaysinline def getInt(bytes: Array[Byte], index: Int): Int = {
    val word = stackalloc[Int]()
    val _    = memcpy(word, at(bytes, index), 4.toCSize)
    !word
  }

  @alwaysinline def setLong(bytes: Array[Byte], index: Int, value: Long): Unit = {
    val word = stackalloc[Long]()
    !word = value
    val _    = memcpy(at(bytes, index), word, 8.toCSize)
  }

  @alwaysinline def setInt(bytes: Array[Byte], index: Int, value: Int): Unit = {
    val word = stackalloc[Int]()
    !word = value
    val _    = memcpy(at(bytes, index), word, 4.toCSize)
  }

  @alwaysinline def setShort(bytes: Array[Byte], index: Int, value: Short): Unit = {
    val word = stackalloc[Short]()
    !word = value
    val _    = memcpy(at(bytes, index), word, 2.toCSize)
  }

}
