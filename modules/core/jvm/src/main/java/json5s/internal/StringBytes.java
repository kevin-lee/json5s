package json5s.internal;

import java.lang.invoke.MethodHandle;
import java.lang.invoke.MethodHandles;

/**
 * Gives the private byte array of a {@code String}, when the user has opened it with {@code --add-opens
 * java.base/java.lang=ALL-UNNAMED}. When json5s is a named module, the flag must have the name of that module.
 *
 * <p>This is a Java file for two reasons. HotSpot is fast only when the method handle is a constant, and a {@code static
 * final} field is one. Scala 2.13 also does not give a call of {@code invokeExact} the exact types.
 *
 * <p>Not part of the public API. It can change in every release.
 */
public final class StringBytes {

  /** It is {@code null} when nothing can use the array. */
  private static final MethodHandle VALUE = findValue();

  /** Tells if {@link #of} works. When it is false, only public methods can read a string. */
  public static final boolean IS_OPEN = VALUE != null;

  private StringBytes() {}

  /**
   * The array of the string itself, not a copy. A caller must never change it and never keep it.
   *
   * <p>When the array has as many bytes as the string has characters, each byte is a character up to U+00FF. Otherwise,
   * at least one character is above U+00FF.
   */
  public static byte[] of(String text) {
    try {
      return (byte[]) VALUE.invokeExact(text);
    } catch (Throwable failure) {
      throw new IllegalStateException(failure);
    }
  }

  private static MethodHandle findValue() {
    // without this question, a closed package costs an exception with a stack trace
    if (!String.class.getModule().isOpen("java.lang", StringBytes.class.getModule())) return null;
    try {
      MethodHandle value =
          MethodHandles.privateLookupIn(String.class, MethodHandles.lookup())
              .findGetter(String.class, "value", byte[].class);
      return isCompact(value) ? value : null;
    } catch (Throwable failure) {
      // a JVM with another kind of String
      return null;
    }
  }

  /** With {@code -XX:-CompactStrings}, each character has two bytes, and the public methods are the better way. */
  private static boolean isCompact(MethodHandle value) throws Throwable {
    byte[] bytes = (byte[]) value.invokeExact("ab");
    return bytes.length == 2 && bytes[0] == 'a' && bytes[1] == 'b';
  }
}
