package json5s.internal

import hedgehog.*
import hedgehog.runner.*
import json5s.*

import java.util.concurrent.{ConcurrentLinkedQueue, CountDownLatch}

/** Virtual threads, and a stack that is too small. */
object JvmThreadsSpec extends Properties {

  override def tests: List[Test] = List(
    example("virtual threads that move during a call", testVirtualThreads),
    example("a stack overflow passes through, and the next call works", testStackOverflow),
  )

  /** Java 17 has no virtual threads, so this looks for the method at run time. */
  private val startVirtualThread: Option[Runnable => Unit] =
    classOf[Thread]
      .getMethods
      .find(_.getName == "startVirtualThread")
      .map(method => (task: Runnable) => { val _ = method.invoke(null, task) })

  def testVirtualThreads: Result =
    startVirtualThread match {
      case None =>
        // no later version than 20, where they were a preview
        Result.assert(Runtime.version.feature < 21)
      case Some(start) =>
        // the thread leaves its carrier in the middle of each call
        val pause = Codec[String].imap { text =>
          Thread.sleep(1)
          text
        } { text =>
          Thread.sleep(1)
          text
        }
        val codec = Codec.listCodec(pause)
        val count = 2000
        val wrong = new ConcurrentLinkedQueue[String]
        val latch = new CountDownLatch(count)
        List.range(0, count).foreach { number =>
          start { () =>
            try {
              val value = List(number.toString, "한" * (number % 50))
              if (Json.encode(value)(codec).map(Json.decode(_)(codec)) != Right(Right(value))) {
                val _ = wrong.add(number.toString)
              }
            } catch { case error: Throwable => val _ = wrong.add(error.toString) }
            finally latch.countDown()
          }
        }
        latch.await()
        wrong.size ==== 0
    }

  def testStackOverflow: Result = {
    lazy val deep: Decoder[Int] = new Decoder[Int] {
      override def read(reader: Reader): Int =
        if (reader.openArray()) {
          val depth = deep.read(reader) + 1
          val _     = reader.nextElement()
          depth
        } else 1
    }
    val options                 = ReadOptions.json.withMaxDepth(MaxDepth(Int.MaxValue))
    val calls                   = new PooledCalls
    val large                   = "[" * 5000000
    val thrown                  =
      try calls.decode(large, Rules.json, options, deep).toString
      catch { case _: StackOverflowError => "overflow" }
    Result.all(List(thrown ==== "overflow", calls.decode("[[[]]]", Rules.json, options, deep) ==== Right(3)))
  }

}
