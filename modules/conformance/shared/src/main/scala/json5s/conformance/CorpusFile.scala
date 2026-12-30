package json5s.conformance

import java.util.Base64
import scala.collection.immutable.ArraySeq

/** One file of a corpus, as the source generator writes it.
  *
  * @param base64 the content in parts, because the size of a string constant has a limit
  */
final private[conformance] case class CorpusFile(name: String, base64: List[String])
private[conformance] object CorpusFile {

  implicit final class CorpusFileOps(private val file: CorpusFile) extends AnyVal {
    def bytes: ArraySeq[Byte] =
      ArraySeq.unsafeWrapArray(file.base64.toArray.flatMap(part => Base64.getDecoder.decode(part)))
  }

}
