package json5s

import hedgehog.*
import hedgehog.runner.*

import java.io.InputStream
import scala.util.Using

/** Users need only Java 17, also when a later version compiles the project. */
object JavaVersionSpec extends Properties {

  override def tests: List[Test] = List(
    example("the Scala compiler writes class files for Java 17", testClassFile("JavaVersionSpec.class")),
    example("the Java compiler writes class files for Java 17", testClassFile("JavaCompiled.class")),
  )

  private val Java17 = 61

  def testClassFile(name: String): Result =
    majorVersion(name) ==== Some(Java17)

  /** Bytes 6 and 7 of a class file hold its major version. */
  private def majorVersion(name: String): Option[Int] =
    Option(getClass.getResourceAsStream(name))
      .flatMap(in => Using(in)(readMajorVersion).toOption)

  private def readMajorVersion(in: InputStream): Int =
    in.readNBytes(8).drop(6).foldLeft(0)((acc, byte) => (acc << 8) | (byte & 0xff))

}
