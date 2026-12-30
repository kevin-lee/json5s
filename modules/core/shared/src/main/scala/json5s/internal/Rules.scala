package json5s.internal

/** The rules that a reader applies. One reader serves both formats, and the entry point chooses the rules. */
sealed private[json5s] trait Rules
private[json5s] object Rules {

  /** Strict JSON, as in RFC 8259. */
  case object Json extends Rules

  /** JSON5 1.0.0. */
  case object Json5 extends Rules

  def json: Rules  = Json
  def json5: Rules = Json5

}
