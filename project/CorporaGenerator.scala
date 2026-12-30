import sbt.*

import java.nio.charset.StandardCharsets
import java.util.Base64

/** Turns the test corpora into Scala values, because Scala.js tests have no simple file access. */
object CorporaGenerator {

  private val CaseExtensions = Set("json", "json5", "js", "txt")

  /** 45,000 bytes are 60,000 characters in Base64. A string constant in a class file has at most 65,535 bytes. */
  private val BytesPerString = 45000

  def generate(corpora: File, outputFolder: File): Seq[File] =
    List(
      "JsonCorpusFiles"  -> corpora / "json" / "test_parsing",
      "Json5CorpusFiles" -> corpora / "json5",
    ).map {
      case (objectName, folder) =>
        val output = outputFolder / "json5s" / "conformance" / s"$objectName.scala"
        writeIfChanged(output, source(objectName, caseFiles(folder)))
        output
    }

  /** The name is the path below the folder, with `/` on each operating system. The order is the same everywhere. */
  private def caseFiles(folder: File): Seq[(String, File)] =
    (folder ** "*")
      .get
      .filter(file => file.isFile && CaseExtensions.contains(file.ext))
      .flatMap(file => IO.relativize(folder, file).map(_.replace('\\', '/') -> file))
      .sortBy { case (name, _) => name }

  private def source(objectName: String, files: Seq[(String, File)]): String =
    s"""package json5s.conformance
       |
       |private[conformance] object $objectName {
       |  val files: List[CorpusFile] = List(
       |${files.map { case (name, file) => s"    ${corpusFile(name, IO.readBytes(file))}," }.mkString("\n")}
       |  )
       |}
       |""".stripMargin

  private def corpusFile(name: String, bytes: Array[Byte]): String = {
    val strings = bytes.grouped(BytesPerString).map(part => s""""${Base64.getEncoder.encodeToString(part)}"""")
    s"""CorpusFile("$name", List(${strings.mkString(", ")}))"""
  }

  private def writeIfChanged(output: File, content: String): Unit =
    if (output.exists && IO.read(output, StandardCharsets.UTF_8) == content) ()
    else IO.write(output, content, StandardCharsets.UTF_8)

}
