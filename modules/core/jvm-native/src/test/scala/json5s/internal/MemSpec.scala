package json5s.internal

import hedgehog.*
import hedgehog.runner.*

object MemSpec extends Properties {

  override def tests: List[Test] = List(
    property("getLong joins 8 bytes", testGet(8, (bytes, i) => Mem.getLong(bytes, i))),
    property("getInt joins 4 bytes", testGet(4, (bytes, i) => Mem.getInt(bytes, i).toLong)),
    property("setLong stores 8 bytes and no other", testSet(8, (bytes, i, v) => Mem.setLong(bytes, i, v))),
    property("setInt stores 4 bytes and no other", testSet(4, (bytes, i, v) => Mem.setInt(bytes, i, v.toInt))),
    property("setShort stores 2 bytes and no other", testSet(2, (bytes, i, v) => Mem.setShort(bytes, i, v.toShort))),
    example("the first byte is the lowest one", testLittleEndian),
  )

  /** Room for 8 bytes at each of the offsets 0 to 7, and one more byte to see a store that is too long. */
  private def genBytes: Gen[List[Byte]] = WordGens.anyByte.list(Range.singleton(16))

  private val offsets = List.range(0, 8)

  /** `Int` results are sign-extended here, so the expected value is too. */
  private def signExtended(word: Long, size: Int): Long = {
    val unused = 64 - size * 8
    word << unused >> unused
  }

  def testGet(size: Int, get: (Array[Byte], Int) => Long): Property =
    for {
      bytes <- genBytes.log("bytes")
    } yield {
      val array = bytes.toArray
      offsets.map(get(array, _)) ====
        offsets.map(i => signExtended(WordGens.join(bytes.slice(i, i + size)), size))
    }

  def testSet(size: Int, set: (Array[Byte], Int, Long) => Unit): Property =
    for {
      bytes <- genBytes.log("bytes")
      value <- Gen.long(Range.constant(Long.MinValue, Long.MaxValue)).log("value")
    } yield Result.all(
      offsets.map { i =>
        val array = bytes.toArray
        set(array, i, value)
        array.toList ==== bytes.patch(i, WordGens.split(value, size), size)
      }
    )

  def testLittleEndian: Result = {
    val array = Array[Byte](1, 2, 3, 4, 5, 6, 7, 8)
    Result.all(
      List(
        Mem.getLong(array, 0) ==== 0x0807060504030201L,
        Mem.getInt(array, 0) ==== 0x04030201,
      )
    )
  }

}
