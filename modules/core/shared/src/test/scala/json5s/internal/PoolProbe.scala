package json5s.internal

/** Looks into the slots of the thread that runs the test. */
object PoolProbe {

  /** The reader that the next call uses. */
  def readerOf(calls: PooledCalls): Reader = next(calls.readers)

  /** The writer that the next call uses. */
  def writerOf(calls: PooledCalls): Writer = next(calls.writers)

  private def next[A <: AnyRef](pool: Pool[A]): A = {
    val slot  = pool.slot()
    val value = pool.take(slot)
    pool.give(slot, value)
    value
  }

}
