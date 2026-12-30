package json5s.bench

import json5s.bench.baseline.{Order, Proto}

/** The frozen prototype. */
class BaselineReadBench extends OrderReadBench {
  override protected def readOrder(bytes: Array[Byte]): Order = Proto.read(bytes, false)
}

class BaselineReadJson5Bench extends OrderReadJson5Bench {
  override protected def readOrder(bytes: Array[Byte]): Order = Proto.read(bytes, true)
}

class BaselineWriteBench extends OrderWriteBench {
  override protected def writeOrder(order: Order): Array[Byte] = Proto.write(order)
}
