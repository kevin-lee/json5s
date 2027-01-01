package json5s.internal

object TestSettings {

  /** The number in an environment variable, or `default`. */
  def number(name: String, default: Int): Int = sys.env.get(name).flatMap(_.toIntOption).getOrElse(default)

}
