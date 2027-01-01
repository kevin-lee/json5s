package json5s.internal

import hedgehog.*
import hedgehog.runner.*
import json5s.{Decoder, Encoder, MaxDepth, ReadOptions}

/** A reader or a writer with a large buffer does not go back to its slot. */
object KeptBuffersSpec extends Properties {

  override def tests: List[Test] = List(
    example("readers", testReaders),
    example("a reader with many characters that are not in a large input", testCharacters),
    example("a reader for deeply nested documents", testNesting),
    example("writers", testWriters),
    example("the number of slots", testSlots),
  )

  private def isKept(size: Int): Boolean = size <= 32 * 1024

  private val sizes = List(20, 32 * 1024, 70 * 1024, 1024 * 1024)

  def testReaders: Result =
    Result.all(
      for {
        size      <- sizes
        character <- List("a", "é", "한")
        isString  <- List(true, false)
      } yield {
        val calls  = new PooledCalls
        val reader = PoolProbe.readerOf(calls)
        val count  = size / character.getBytes("UTF-8").length
        val text   = s"\"${character * count}\""
        val bytes  = text.getBytes("UTF-8")
        val result =
          if (isString) calls.decode(text, Rules.json, ReadOptions.json, Decoder[String])
          else calls.decode(bytes, 0, bytes.length, Rules.json, ReadOptions.json, Decoder[String])
        Result
          .all(
            List(
              result.map(_.length) ==== Right(count),
              (PoolProbe.readerOf(calls) eq reader) ==== isKept(size),
            )
          )
          .log(s"$size $character $isString")
      }
    )

  /** The input needs less than 64 KB, and its characters need more. */
  def testCharacters: Result = {
    val calls  = new PooledCalls
    val reader = PoolProbe.readerOf(calls)
    val text   = "a" * 40000 + "é"
    val bytes  = s"\"$text\"".getBytes("UTF-8")
    val result = calls.decode(bytes, 0, bytes.length, Rules.json, ReadOptions.json, Decoder[String])
    Result.all(List(result ==== Right(text), (PoolProbe.readerOf(calls) eq reader) ==== false))
  }

  /** Skipping keeps one bit for each level. */
  def testNesting: Result = {
    val calls   = new PooledCalls
    val reader  = PoolProbe.readerOf(calls)
    val skip    = new Decoder[Int] {
      override def read(reader: Reader): Int = {
        reader.skipValue()
        1
      }
    }
    val options = ReadOptions.json.withMaxDepth(MaxDepth(Int.MaxValue))
    val small   = calls.decode("[" * 10000 + "]" * 10000, Rules.json, options, skip)
    val isBack  = PoolProbe.readerOf(calls) eq reader
    val large   = calls.decode("[" * 1000000 + "]" * 1000000, Rules.json, options, skip)
    Result.all(
      List(
        small ==== Right(1),
        isBack ==== true,
        large ==== Right(1),
        (PoolProbe.readerOf(calls) eq reader) ==== false,
      )
    )
  }

  def testWriters: Result =
    Result.all(
      sizes.map { size =>
        val calls  = new PooledCalls
        val writer = PoolProbe.writerOf(calls)
        val result = calls.encode("a" * size, Rules.json, Encoder[String])
        Result
          .all(
            List(result.map(_.length) ==== Right(size + 2), (PoolProbe.writerOf(calls) eq writer) ==== isKept(size))
          )
          .log(size.toString)
      }
    )

  /** A power of two, and at least two for each processor. */
  def testSlots: Result =
    List(1, 2, 3, 4, 6, 7, 8, 18, 64, 100).map(Pool.slotsFor) ==== List(2, 4, 8, 8, 16, 16, 16, 64, 128, 256)

}
