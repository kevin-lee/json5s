package json5s.internal;

import java.lang.invoke.MethodHandles;
import java.lang.invoke.VarHandle;
import java.nio.ByteOrder;

/**
 * Loads and stores 2, 4 or 8 bytes at any place of a byte array, in little-endian order.
 *
 * <p>This is a Java file, because Scala 2.13 compiles a call of a {@code VarHandle} to a form that boxes the value.
 * Scala Native has an object with the same name and the same methods. There, nothing checks the bounds of the array, so
 * a caller must make sure that all bytes are inside the array.
 *
 * <p>Not part of the public API. It can change in every release.
 */
public final class Mem {

  private static final VarHandle LONG =
      MethodHandles.byteArrayViewVarHandle(long[].class, ByteOrder.LITTLE_ENDIAN);
  private static final VarHandle INT =
      MethodHandles.byteArrayViewVarHandle(int[].class, ByteOrder.LITTLE_ENDIAN);
  private static final VarHandle SHORT =
      MethodHandles.byteArrayViewVarHandle(short[].class, ByteOrder.LITTLE_ENDIAN);

  private Mem() {}

  public static long getLong(byte[] bytes, int index) {
    return (long) LONG.get(bytes, index);
  }

  public static int getInt(byte[] bytes, int index) {
    return (int) INT.get(bytes, index);
  }

  public static void setLong(byte[] bytes, int index, long value) {
    LONG.set(bytes, index, value);
  }

  public static void setInt(byte[] bytes, int index, int value) {
    INT.set(bytes, index, value);
  }

  public static void setShort(byte[] bytes, int index, short value) {
    SHORT.set(bytes, index, value);
  }
}
