package json5s.conformance

import json5s.DecodeError
import json5s.internal.Tree

/** One number for many results. Each platform must get the same number, so a fixed one in a test compares them.
  *
  * The text of a result must not use `toString` of a `Double` or of `Unit`, because Scala.js writes them differently.
  */
final case class Digest(value: Long)
object Digest {

  val empty: Digest = Digest(0L)

  /** Everything that a user can see of an error. */
  def textOfError(error: DecodeError): String = s"${error.position.toString} ${error.render}"

  /** A [[Tree]] holds the bits of a double, so its text is the same everywhere. */
  def textOfTree(tree: Tree): String = String.valueOf(tree)

  implicit final class DigestOps(private val digest: Digest) extends AnyVal {

    /** `String.hashCode` has the same definition on all platforms. */
    def add(text: String): Digest = Digest(digest.value * 1000003L + text.hashCode.toLong)
  }

}
