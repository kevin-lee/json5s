package json5s.internal

import hedgehog.*
import hedgehog.core.{OK, PropertyConfig, Seed}
import hedgehog.runner.*

import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.Path

/** Runs the string tests in new JVMs, because only the options of the JVM open the array of `String`.
  *
  * Each JVM prints if the array is open, so a wrong flag cannot make these tests pass on the normal way. The output is
  * complete, so a warning of the JVM is a failure.
  */
object OpenStringSpec extends Properties {

  private val Flag       = "--add-opens=java.base/java.lang=ALL-UNNAMED"
  private val NotCompact = "-XX:-CompactStrings"

  /** The generators of long lists need a deep stack, and the default on Linux, 1 MB, is not always enough. */
  private val LargeStack = "-Xss16m"

  override def tests: List[Test] = List(
    example("without the flag, the array is closed", testRun(closed, isOpen = false)),
    example("with the flag, the array is open, and all string tests pass", testRun(open, isOpen = true)),
    example(
      "without compact strings, the flag has no effect, and all string tests pass",
      testRun(notCompact, isOpen = false)
    ),
  )

  // the JVMs run at the same time
  private lazy val open: Process       = start(List(Flag), Nil)
  private lazy val notCompact: Process = start(List(Flag, NotCompact), Nil)
  private lazy val closed: Process     = {
    val _ = (open, notCompact)
    start(Nil, List(OpenStringRun.OnlyWrite))
  }

  private def start(options: List[String], arguments: List[String]): Process = {
    val command = List(Path.of(System.getProperty("java.home"), "bin", "java").toString, LargeStack) ++ options ++
      List("-cp", System.getProperty("java.class.path"), "json5s.internal.OpenStringRun") ++ arguments
    val builder = new ProcessBuilder(command*).redirectErrorStream(true)
    // the JVM prints a line when this variable is set
    val _       = builder.environment().remove("JAVA_TOOL_OPTIONS")
    builder.start()
  }

  private def testRun(process: => Process, isOpen: Boolean): Result = {
    val output = new String(process.getInputStream.readAllBytes(), UTF_8)
    Result.all(
      List(
        output.linesIterator.toList ==== List(s"open: ${isOpen.toString}", OpenStringRun.Success),
        process.waitFor() ==== 0,
      )
    )
  }

}

/** The program of the new JVMs. */
object OpenStringRun {

  val OnlyWrite: String = "only-write"

  val Success: String = "no failure"

  private val specs: List[Properties] = List(StringBytesSpec, WriteStringSpec, WriteManyStringsSpec, ReadStringSpec)

  def main(args: Array[String]): Unit = {
    println(s"open: ${StringBytes.IS_OPEN.toString}")
    val failures = if (args.contains(OnlyWrite)) write() else specs.flatMap(run)
    println(if (failures.isEmpty) Success else failures.mkString("\n"))
  }

  /** The class of the writer loads, and nothing prints a warning. */
  private def write(): List[String] = {
    val writer = new Writer
    writer.start(Rules.json)
    writer.writeText("a text of more than 12 characters", 0)
    val text   = new String(writer.toBytes, UTF_8)
    if (text == "a text of more than 12 characters") Nil else List(text)
  }

  private def run(spec: Properties): List[String] = {
    val seed = SeedSource.fromEnvOrTime()
    spec.tests.flatMap { test =>
      val report = Property.check(test.withConfig(PropertyConfig.default), test.result, Seed.fromLong(seed.seed))
      report.status match {
        case OK => Nil
        case _ =>
          List(seed.renderLog, Test.renderReport(spec.getClass.getName, test, report, ansiCodesSupported = false))
      }
    }
  }

}
