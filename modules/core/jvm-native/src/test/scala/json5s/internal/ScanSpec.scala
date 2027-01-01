package json5s.internal

import hedgehog.*
import hedgehog.runner.*

/** The places where the scans of [[Reader]] and [[WhiteSpace]] stop. */
object ScanSpec extends Properties {

  override def tests: List[Test] = List(
    example("strings: the scans stop at the first special byte, at every place", testStrings),
    example("skipped strings: the scans stop at the first special byte, at every place", testSkippedStrings),
    example("white space: the scans stop at the first special byte, at every place", testWhiteSpace),
  )

  /** A scan that stops too early does not change a string, but it makes the reader slow. So this test needs the place. */
  def testStrings: Result =
    Result.all(
      for {
        from    <- List.range(0, 9)
        length  <- List.range(0, 101)
        special <- List[Byte]('"', '\'', '\\', '\n', 0x80.toByte)
      } yield {
        val start  = InputBuffer.Start + from
        val buffer = new InputBuffer
        val text   = Array.fill[Byte](from + length)('a') ++ Array[Byte](special, 'b', '"', '\'')
        buffer.load(text, 0, text.length)
        val end    = start + length
        Result.all(
          List(
            Reader.endOfPlainDoubleQuotes(buffer.bytes, start) ==== (if (special == '\''.toByte) end + 2 else end),
            Reader.endOfPlainSingleQuotes(buffer.bytes, start) ==== (if (special == '"'.toByte) end + 3 else end),
          )
        )
      }
    )

  /** A scan that stops too early does not change the result, but it makes the reader slow. So this test needs the place. */
  def testSkippedStrings: Result =
    Result.all(
      for {
        from    <- List.range(0, 9)
        length  <- List.range(0, 71)
        special <- List('"', '\'', '\\', '\n').map(_.toInt)
        others  <- List(List('a'.toInt, 0x80), List('a'.toInt, 0xff))
      } yield {
        val before = Array.fill[Byte](from)('"') ++ Array.tabulate(length)(i => others(i % 2).toByte)
        val input  = before ++ Array.fill[Byte](40)(special.toByte)
        def end(scan: (Array[Byte], Int) => Int, stops: Boolean) =
          if (stops) (scan(input, from) ==== from + length).log(s"$from $length $special") else Result.success
        end(Reader.endOfDoubleQuotes, special != '\'').and(end(Reader.endOfSingleQuotes, special != '"'))
      }
    )

  /** A scan that stops too early can give the right result, only slower. So this test needs the place. */
  def testWhiteSpace: Result =
    Result.all(
      for {
        from   <- List.range(0, 9)
        length <- List.range(0, 41)
        before = Array.fill[Byte](from)('*') ++ Array.fill[Byte](length)(' ')
      } yield Result.all(
        List(
          WhiteSpace.endOfJson(before ++ Array.fill[Byte](40)('a'), from) ==== from + length,
          WhiteSpace.endOfLinePart(before ++ Array.fill[Byte](40)('\n'), from) ==== from + length,
          WhiteSpace.nextStar(before ++ Array.fill[Byte](40)('*'), from) ==== from + length,
        )
      )
    )

}
