package json5s.internal

import hedgehog.*
import hedgehog.runner.*
import json5s.*

/** A reader and a writer that wait in the pool keep no text. */
object KeptTextSpec extends Properties {

  override def tests: List[Test] = List(
    example("a reader after a success and a failure", testReader),
    example("a reader for deeply nested documents", testNesting),
    example("a writer after a success and a failure", testWriter),
  )

  def testReader: Result = {
    val calls  = new PooledCalls
    val reader = PoolProbe.readerOf(calls)
    Result.all(
      List("[1]", "[x]").flatMap { text =>
        val result = calls.decode(text, Rules.json, ReadOptions.json, Codec[List[Int]])
        List(
          result.isRight ==== (text == "[1]"),
          PoolProbe.readerOf(calls).source ==== "",
          Result.assert(PoolProbe.readerOf(calls) eq reader),
        )
      }
    )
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
    val result  = calls.decode("[".repeat(1000000) + "]".repeat(1000000), Rules.json, options, skip)
    Result.all(List(result ==== Right(1), (PoolProbe.readerOf(calls) eq reader) ==== false))
  }

  def testWriter: Result = {
    val calls        = new PooledCalls
    val writer       = PoolProbe.writerOf(calls)
    val text: String = null
    Result.all(
      List("a", text).flatMap { value =>
        val result = calls.encode(value, Rules.json, Encoder[String])
        List(
          result.isRight ==== (value == "a"),
          PoolProbe.writerOf(calls).toText ==== "",
          Result.assert(PoolProbe.writerOf(calls) eq writer),
        )
      }
    )
  }

}
