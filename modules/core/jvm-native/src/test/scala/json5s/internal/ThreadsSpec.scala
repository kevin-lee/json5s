package json5s.internal

import hedgehog.*
import hedgehog.runner.*
import json5s.*

import java.util.concurrent.atomic.{AtomicBoolean, AtomicReference}

/** Many threads use the same pool. Scala Native links this spec with threads. */
object ThreadsSpec extends Properties {

  override def tests: List[Test] = List(
    example("64 threads decode and encode at the same time", testThreads),
    example("another thread changes the array during a failure", testChangedArray),
  )

  /** Each thread has its own value, so a mix-up gives a wrong result. */
  private def check(thread: Int, rounds: Int): Option[String] = {
    val value  = List(s"thread $thread", "한글 " * thread, "a" * (thread * 20))
    val nested = Codec.listCodec(Codec[String].emap { text =>
      Json.decodeString[List[String]](text).map(_.mkString("|")).left.map(_.message)
    }(text => Json.encodeToString(text.split('|').toList).fold(_.message, identity)))
    (1 to rounds).collectFirst {
      case round if Json.encode(value).map(Json.decode[List[String]](_)) != Right(Right(value)) =>
        s"$thread $round bytes"
      case round if Json5.encodeToString(value).map(Json5.decodeString[List[String]](_)) != Right(Right(value)) =>
        s"$thread $round string"
      case round if Json.encode(value)(nested).map(Json.decode(_)(nested)) != Right(Right(value)) =>
        s"$thread $round nested"
      case round
           if Json.decodeString[List[String]](s"[\"$thread\" x").left.map(_.position) !=
             Left(thread.toString.length + 4) =>
        s"$thread $round failure"
    }
  }

  def testThreads: Result = {
    val wrong   = new AtomicReference[List[String]](Nil)
    val threads = List.range(1, 65).map { number =>
      new Thread(() => {
        val result =
          try check(number, TestSettings.number("JSON5S_THREAD_ROUNDS", 100))
          catch { case error: Throwable => Some(error.toString) }
        result.foreach(text => wrong.updateAndGet(text :: _))
      })
    }
    threads.foreach(_.start())
    threads.foreach(_.join())
    wrong.get ==== Nil
  }

  /** The line has 121 characters in one text and 43 in the other, so two passes over it can differ. */
  def testChangedArray: Result = {
    val ascii  = ("\"" + "a" * 119).getBytes("UTF-8")
    val korean = ("\"" + "한" * 39 + "aa").getBytes("UTF-8")
    val input  = ascii.clone()
    val isOn   = new AtomicBoolean(true)
    val other  = new Thread(() =>
      while (isOn.get) {
        System.arraycopy(korean, 0, input, 0, input.length)
        System.arraycopy(ascii, 0, input, 0, input.length)
      }
    )
    other.start()
    val end    = System.nanoTime() + 300000000L
    var thrown = List.empty[String]
    while (thrown.isEmpty && System.nanoTime() < end)
      try { val _ = Locate.inBytes(input, 0, input.length, new ReadFailure(119, "expected")) }
      catch { case error: Throwable => thrown = List(error.toString) }
    isOn.set(false)
    other.join()
    thrown ==== Nil
  }

}
