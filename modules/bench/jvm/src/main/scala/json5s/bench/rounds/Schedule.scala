package json5s.bench.rounds

object Schedule {

  /** The order of the candidates in each round. Each round starts with the next candidate, so that no candidate always
    * runs first on a cool processor or last on a hot one.
    */
  def rounds[A](candidates: List[A], count: Int): List[List[A]] =
    List.tabulate(count) { round =>
      val (before, after) = candidates.splitAt(if (candidates.isEmpty) 0 else round % candidates.size)
      after ++ before
    }

}
