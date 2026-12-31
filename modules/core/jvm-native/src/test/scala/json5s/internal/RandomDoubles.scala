package json5s.internal

import java.util.SplittableRandom

object RandomDoubles {

  /** Different kinds take turns: any bits, between 0 and 1, up to 3 decimals, whole numbers, very small numbers, and
    * numbers with a small exponent. Some of them are `NaN` or infinite.
    */
  def make(source: SplittableRandom, count: Int): Iterator[Double] =
    Iterator.tabulate(count) { index =>
      index % 6 match {
        case 0 => java.lang.Double.longBitsToDouble(source.nextLong())
        case 1 => source.nextDouble()
        case 2 => source.nextLong(1L << (1 + source.nextInt(53))) / 1000.0
        case 3 => (source.nextLong() >> source.nextInt(64)).toDouble
        case 4 => java.lang.Double.longBitsToDouble(source.nextLong() >>> (12 + source.nextInt(50)))
        case _ => source.nextLong(1L << 53) * Math.scalb(1.0, source.nextInt(120) - 85)
      }
    }

}
