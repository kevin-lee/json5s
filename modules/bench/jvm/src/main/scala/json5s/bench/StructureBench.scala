package json5s.bench

import json5s.MaxDepth
import json5s.bench.baseline.{Order, Rd}
import json5s.internal.{Reader, Rules}
import org.openjdk.jmh.annotations.*

/** Skips a whole order as one value. The result is the position after the document. */
@SuppressWarnings(Array("org.wartremover.warts.Var"))
abstract class OrderSkipBench extends OrderBench {

  @Param(Array("compact", "spaced", "pretty", "korean"))
  var kind: String = "" // scalafix:ok DisableSyntax.var

  private var documents: Array[Array[Byte]] = Array.empty // scalafix:ok DisableSyntax.var

  /** Skips the white space around the value too, and checks that nothing follows it. */
  def skipOrder(bytes: Array[Byte]): Int

  @Setup
  def setup(): Unit = documents = DocumentForm.documents(form(kind))

  @Benchmark
  def skip(): Int = skipOrder(documents(nextIndex()))

}

/** The same with the rules of JSON5. The first two forms are JSON, so they show what the rules of JSON5 cost. */
@SuppressWarnings(Array("org.wartremover.warts.Var"))
abstract class OrderSkipJson5Bench extends OrderBench {

  @Param(Array("compact", "pretty", "json5", "json5-comments"))
  var kind: String = "" // scalafix:ok DisableSyntax.var

  private var documents: Array[Array[Byte]] = Array.empty // scalafix:ok DisableSyntax.var

  def skipOrder(bytes: Array[Byte]): Int

  @Setup
  def setup(): Unit = documents = DocumentForm.documents(form(kind))

  @Benchmark
  def skip(): Int = skipOrder(documents(nextIndex()))

}

/** Reads an order with [[OrderByName]]. */
@SuppressWarnings(Array("org.wartremover.warts.Var"))
abstract class OrderReadByNameBench extends OrderBench {

  @Param(Array("compact", "spaced", "pretty", "korean"))
  var kind: String = "" // scalafix:ok DisableSyntax.var

  private var documents: Array[Array[Byte]] = Array.empty // scalafix:ok DisableSyntax.var

  def readOrder(bytes: Array[Byte]): Order

  @Setup
  def setup(): Unit = documents = DocumentForm.documents(form(kind))

  @Benchmark
  def read(): Order = readOrder(documents(nextIndex()))

}

@SuppressWarnings(Array("org.wartremover.warts.Var"))
abstract class OrderReadByNameJson5Bench extends OrderBench {

  @Param(Array("compact", "pretty", "json5", "json5-comments"))
  var kind: String = "" // scalafix:ok DisableSyntax.var

  private var documents: Array[Array[Byte]] = Array.empty // scalafix:ok DisableSyntax.var

  def readOrder(bytes: Array[Byte]): Order

  @Setup
  def setup(): Unit = documents = DocumentForm.documents(form(kind))

  @Benchmark
  def read(): Order = readOrder(documents(nextIndex()))

}

/** The library. */
final class Json5sStructure(rules: Rules) {
  import json5s.internal.Keys

  private val reader = new Reader

  private val fields = new FieldReader[Keys] {
    override def openObject(): Boolean     = reader.openObject()
    override def nextField(): Boolean      = reader.nextField()
    override def readKey(names: Keys): Int = reader.readKey(names)
    override def openArray(): Boolean      = reader.openArray()
    override def nextElement(): Boolean    = reader.nextElement()
    override def readString(): String      = reader.readString()
    override def readInt(): Int            = reader.readInt()
    override def readLong(): Long          = reader.readLong()
    override def readDouble(): Double      = reader.readDouble()
    override def readBoolean(): Boolean    = reader.readBoolean()
    override def skipValue(): Unit         = reader.skipValue()
  }

  private val orders = new OrderByName(fields, FieldNames.make(new Keys(_)))

  private def load(bytes: Array[Byte]): Unit = {
    reader.load(bytes, 0, bytes.length, rules, MaxDepth(128))
    reader.skipSpace()
  }

  def skip(bytes: Array[Byte]): Int = {
    load(bytes)
    reader.skipValue()
    reader.readEnd()
    reader.position
  }

  def read(bytes: Array[Byte]): Order = {
    load(bytes)
    val order = orders.readOrder()
    reader.readEnd()
    order
  }
}

/** The frozen prototype. It counts open objects and arrays only in skipped values, and there it checks no UTF-8 too. It
  * reads the value of each skipped number.
  */
final class BaselineStructure(json5: Boolean) {
  import json5s.bench.baseline.Keys

  private val reader = new Rd

  private val fields = new FieldReader[Keys] {
    override def openObject(): Boolean     = reader.nextField(true)
    override def nextField(): Boolean      = reader.nextField(false)
    // the lookup of the prototype skips the value of an unknown field at once, and no order has one
    override def readKey(names: Keys): Int = if (reader.skipUnknown(names)) -1 else reader.found
    override def openArray(): Boolean      = {
      reader.openArray()
      reader.firstElement()
    }
    override def nextElement(): Boolean    = reader.nextElement() && !reader.closedByTrailingComma()
    override def readString(): String      = reader.readString()
    override def readInt(): Int            = reader.int()
    override def readLong(): Long          = reader.long()
    override def readDouble(): Double      = reader.double()
    override def readBoolean(): Boolean    = reader.boolean()
    override def skipValue(): Unit         = ()
  }

  private val orders = new OrderByName(fields, FieldNames.make(new Keys(_)))

  def skip(bytes: Array[Byte]): Int = {
    reader.reset(bytes, 0, bytes.length, json5)
    reader.skipValue(0)
    reader.endOfInput()
    reader.position
  }

  def read(bytes: Array[Byte]): Order = {
    reader.reset(bytes, 0, bytes.length, json5)
    val order = orders.readOrder()
    reader.endOfInput()
    order
  }
}

class Json5sSkipBench extends OrderSkipBench {
  private val structure                           = new Json5sStructure(Rules.json)
  override def skipOrder(bytes: Array[Byte]): Int = structure.skip(bytes)
}

class Json5sSkipJson5Bench extends OrderSkipJson5Bench {
  private val structure                           = new Json5sStructure(Rules.json5)
  override def skipOrder(bytes: Array[Byte]): Int = structure.skip(bytes)
}

class Json5sReadByNameBench extends OrderReadByNameBench {
  private val structure                             = new Json5sStructure(Rules.json)
  override def readOrder(bytes: Array[Byte]): Order = structure.read(bytes)
}

class Json5sReadByNameJson5Bench extends OrderReadByNameJson5Bench {
  private val structure                             = new Json5sStructure(Rules.json5)
  override def readOrder(bytes: Array[Byte]): Order = structure.read(bytes)
}

class BaselineSkipBench extends OrderSkipBench {
  private val structure                           = new BaselineStructure(false)
  override def skipOrder(bytes: Array[Byte]): Int = structure.skip(bytes)
}

class BaselineSkipJson5Bench extends OrderSkipJson5Bench {
  private val structure                           = new BaselineStructure(true)
  override def skipOrder(bytes: Array[Byte]): Int = structure.skip(bytes)
}

class BaselineReadByNameBench extends OrderReadByNameBench {
  private val structure                             = new BaselineStructure(false)
  override def readOrder(bytes: Array[Byte]): Order = structure.read(bytes)
}

class BaselineReadByNameJson5Bench extends OrderReadByNameJson5Bench {
  private val structure                             = new BaselineStructure(true)
  override def readOrder(bytes: Array[Byte]): Order = structure.read(bytes)
}
