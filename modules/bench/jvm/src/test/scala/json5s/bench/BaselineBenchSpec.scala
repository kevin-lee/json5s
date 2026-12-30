package json5s.bench

import hedgehog.*
import hedgehog.runner.*
import json5s.bench.baseline.{Mem, Order, Proto}
import json5s.bench.rounds.Candidate

import java.nio.charset.StandardCharsets
import java.nio.file.Path

/** Runs the benchmark methods without JMH, for each document. */
object BaselineBenchSpec extends Properties {

  override def tests: List[Test] = List(
    example("the read benchmark reads each document in turn", testRead),
    example("the JSON5 read benchmark reads each document in turn", testReadJson5),
    example("the write benchmark writes each order in turn", testWrite),
    example("without the JVM flag, the baseline uses only public methods", testNoFlag),
    example("with the JVM flag, the baseline reads and writes the same documents", testFlag),
  )

  /** The first document is the second one of the array. */
  private def inTurn(orders: Array[Order]): List[Order] = (orders.drop(1) ++ orders.take(1)).toList

  def testRead: Result =
    Result.all(DocumentForm.strict.map { form =>
      val bench = new BaselineReadBench
      bench.kind = form.name
      bench.setup()
      List.fill(DocumentForm.DocumentCount)(bench.read()) ==== inTurn(DocumentForm.orders(form))
    })

  def testReadJson5: Result =
    Result.all(DocumentForm.all.map { form =>
      val bench = new BaselineReadJson5Bench
      bench.kind = form.name
      bench.setup()
      List.fill(DocumentForm.DocumentCount)(bench.read()) ==== inTurn(DocumentForm.orders(form))
    })

  def testWrite: Result =
    Result.all(List[DocumentForm](DocumentForm.Compact, DocumentForm.Korean).map { form =>
      val bench = new BaselineWriteBench
      bench.kind = form.name
      bench.setup()
      List.fill(DocumentForm.DocumentCount)(Proto.read(bench.write(), false)) ==== inTurn(DocumentForm.orders(form))
    })

  def testNoFlag: Result = Mem.INTERNALS ==== false

  /** The flag changes the code that runs, and only a new JVM can have it. */
  def testFlag: Result = {
    val command = List(Path.of(System.getProperty("java.home"), "bin", "java").toString) ++
      Candidate.baselines.flatMap(_.jvmOptions) ++
      List("-cp", System.getProperty("java.class.path"), "json5s.bench.FlagCheck")
    val process = new ProcessBuilder(command*).redirectErrorStream(true).start()
    val output  = new String(process.getInputStream.readAllBytes(), StandardCharsets.UTF_8)
    (process.waitFor() ==== 0).and(Result.assert(output.contains(FlagCheck.Success)).log(output))
  }

}
