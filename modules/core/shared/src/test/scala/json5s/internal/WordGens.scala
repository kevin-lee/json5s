package json5s.internal

import hedgehog.*

/** Generators for bytes and words, and the simple loops that the tests compare with. */
object WordGens {

  def anyByte: Gen[Byte] = Gen.byte(Range.constant(Byte.MinValue, Byte.MaxValue))

  private def ascii: Gen[Byte] = Gen.byte(Range.constant(0x20.toByte, 0x7f.toByte))

  /** The bytes that the word tests look for, and their neighbours. */
  private def edge: Gen[Byte] =
    Gen
      .element1(0x00, 0x01, 0x1f, 0x20, 0x21, 0x22, 0x23, 0x26, 0x27, 0x28, 0x5b, 0x5c, 0x5d, 0x7f, 0x80, 0x81, 0xff)
      .map(_.toByte)

  private def mostlyAsciiByte: Gen[Byte] = Gen.frequency1(8 -> ascii, 1 -> edge, 1 -> anyByte)

  def eightBytes: Gen[List[Byte]] =
    Gen.choice1(anyByte, mostlyAsciiByte, edge).list(Range.singleton(8))

  /** Random bytes. */
  def randomWord: Gen[List[Byte]] = anyByte.list(Range.singleton(8))

  /** Mostly ASCII, with some bytes that the tests look for. */
  def asciiWord: Gen[List[Byte]] = mostlyAsciiByte.list(Range.singleton(8))

  /** Little-endian: the first byte is the lowest one. */
  def join(bytes: List[Byte]): Long = bytes.foldRight(0L)((byte, word) => (word << 8) | (byte & 0xffL))

  /** The lowest `count` bytes of a word, the lowest one first. */
  def split(word: Long, count: Int): List[Byte] = List.tabulate(count)(i => (word >>> (i * 8)).toByte)

}
