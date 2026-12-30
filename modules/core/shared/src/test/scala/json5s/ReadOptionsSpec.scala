package json5s

import hedgehog.*
import hedgehog.runner.*

object ReadOptionsSpec extends Properties {

  override def tests: List[Test] = List(
    example("the defaults for JSON", testDefaults(ReadOptions.json)),
    example("the defaults for JSON5", testDefaults(ReadOptions.json5)),
    example("the constructor methods return their case", testConstructorMethods),
    property("withUnknownFields changes only unknownFields", testUnknownFields),
    property("withDuplicateKeys changes only duplicateKeys", testDuplicateKeys),
    property("withMaxDepth changes only maxDepth", testMaxDepth),
  )

  def testDefaults(options: ReadOptions): Result =
    fields(options) ==== ((UnknownFields.Skip, DuplicateKeys.Reject, 128))

  def testConstructorMethods: Result =
    Result.all(
      List(
        UnknownFields.skip ==== UnknownFields.Skip,
        UnknownFields.reject ==== UnknownFields.Reject,
        DuplicateKeys.reject ==== DuplicateKeys.Reject,
        DuplicateKeys.keepLast ==== DuplicateKeys.KeepLast,
      )
    )

  def testUnknownFields: Property =
    for {
      options       <- Gens.readOptions.log("options")
      unknownFields <- Gens.unknownFields.log("unknownFields")
    } yield fields(options.withUnknownFields(unknownFields)) ====
      ((unknownFields, options.duplicateKeys, options.maxDepth.value))

  def testDuplicateKeys: Property =
    for {
      options       <- Gens.readOptions.log("options")
      duplicateKeys <- Gens.duplicateKeys.log("duplicateKeys")
    } yield fields(options.withDuplicateKeys(duplicateKeys)) ====
      ((options.unknownFields, duplicateKeys, options.maxDepth.value))

  def testMaxDepth: Property =
    for {
      options  <- Gens.readOptions.log("options")
      maxDepth <- Gens.maxDepth.log("maxDepth")
    } yield fields(options.withMaxDepth(maxDepth)) ====
      ((options.unknownFields, options.duplicateKeys, maxDepth.value))

  private def fields(options: ReadOptions): (UnknownFields, DuplicateKeys, Int) =
    (options.unknownFields, options.duplicateKeys, options.maxDepth.value)

}
