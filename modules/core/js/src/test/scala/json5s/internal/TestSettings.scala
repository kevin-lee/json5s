package json5s.internal

import scala.scalajs.js

object TestSettings {

  /** The number in an environment variable, or `default`. `sys.env` is empty on Scala.js, so this asks Node.js. */
  def number(name: String, default: Int): Int =
    js.Dynamic
      .global
      .process
      .env
      .selectDynamic(name)
      .asInstanceOf[js.UndefOr[String]]
      .toOption
      .flatMap(_.toIntOption)
      .getOrElse(default)

}
