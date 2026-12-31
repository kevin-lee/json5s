package json5s.internal

import hedgehog.*
import hedgehog.runner.*

import java.io.{PrintWriter, StringWriter}
import java.nio.file.Path
import java.util.spi.ToolProvider

/** HotSpot does not inline a hot method with more than 325 bytecodes. It compiles the two ways of
  * `Writer.writeText` alone then, so the encoders that call them stay small. Smaller code made whole documents slower.
  */
object WriterSizeSpec extends Properties {

  override def tests: List[Test] = List(
    example("the way without the flag is larger than the inline limit of HotSpot", testSize("writeClosedText")),
    example("the way with the flag is larger than the inline limit of HotSpot", testSize("writeOpenText")),
  )

  private val InlineLimit  = 325
  private val CompileLimit = 8000

  def testSize(name: String): Result = {
    val sizes = methodSizes(name)
    Result.all(
      List(
        sizes.length ==== 1,
        Result.assert(sizes.forall(size => size > InlineLimit && size <= CompileLimit)).log(sizes.toString),
      )
    )
  }

  /** The place of the last bytecode of each method with this name, as `javap` prints it. It is the size without the last
    * instruction.
    */
  private def methodSizes(name: String): List[Int] = {
    val place = "^ *(\\d+): .*".r
    javap(classOf[Writer])
      .split("\n\n")
      .toList
      .filter(_.linesIterator.exists(line => line.contains(s" $name(") && line.endsWith(";") && !line.contains("//")))
      .map(_.linesIterator.collect { case place(number) => number.toInt }.foldLeft(0)((a, b) => Math.max(a, b)))
  }

  private def javap(writer: Class[?]): String = {
    val out     = new StringWriter
    val folder  = Path.of(writer.getProtectionDomain.getCodeSource.getLocation.toURI).toString
    val printer = new PrintWriter(out)
    ToolProvider
      .findFirst("javap")
      .ifPresent { tool =>
        val _ = tool.run(printer, printer, "-c", "-p", "-cp", folder, writer.getName)
      }
    printer.flush()
    out.toString
  }

}
