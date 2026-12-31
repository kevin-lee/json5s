package json5s.bench

import hedgehog.*
import hedgehog.runner.*
import json5s.bench.baseline.Order

/** Runs the benchmark methods for skipping and for [[OrderByName]] without JMH, for each form of the documents. */
object StructureBenchSpec extends Properties {

  private val strict: List[DocumentForm] = DocumentForm.strict

  override def tests: List[Test] = List(
    example("json5s skips each document", testSkip(strict, (new Json5sSkipBench).skipOrder)),
    example("json5s skips each JSON5 document", testSkip(DocumentForm.all, (new Json5sSkipJson5Bench).skipOrder)),
    example("the baseline skips each document", testSkip(strict, (new BaselineSkipBench).skipOrder)),
    example(
      "the baseline skips each JSON5 document",
      testSkip(DocumentForm.all, (new BaselineSkipJson5Bench).skipOrder)
    ),
    example("json5s reads each document by name", testRead(strict, (new Json5sReadByNameBench).readOrder)),
    example(
      "json5s reads each JSON5 document by name",
      testRead(DocumentForm.all, (new Json5sReadByNameJson5Bench).readOrder)
    ),
    example("the baseline reads each document by name", testRead(strict, (new BaselineReadByNameBench).readOrder)),
    example(
      "the baseline reads each JSON5 document by name",
      testRead(DocumentForm.all, (new BaselineReadByNameJson5Bench).readOrder),
    ),
  )

  private def testSkip(forms: List[DocumentForm], skip: Array[Byte] => Int): Result =
    Result.all(forms.map { form =>
      val documents = DocumentForm.documents(form).toList
      (documents.map(skip) ==== documents.map(_.length)).log(form.name)
    })

  private def testRead(forms: List[DocumentForm], read: Array[Byte] => Order): Result =
    Result.all(forms.map { form =>
      (DocumentForm.documents(form).toList.map(read) ==== DocumentForm.orders(form).toList).log(form.name)
    })

}
