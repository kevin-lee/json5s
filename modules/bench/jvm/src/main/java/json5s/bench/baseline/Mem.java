package json5s.bench.baseline;

import java.lang.invoke.MethodHandle;
import java.lang.invoke.MethodHandles;
import java.lang.invoke.VarHandle;
import java.nio.ByteOrder;

/** Unaligned little-endian access to a byte array. Public JDK API only. */
public final class Mem {
  private static final VarHandle LONG = MethodHandles.byteArrayViewVarHandle(long[].class, ByteOrder.LITTLE_ENDIAN);
  private static final VarHandle INT = MethodHandles.byteArrayViewVarHandle(int[].class, ByteOrder.LITTLE_ENDIAN);
  private static final VarHandle SHORT = MethodHandles.byteArrayViewVarHandle(short[].class, ByteOrder.LITTLE_ENDIAN);

  private Mem() {}

  public static long getLong(byte[] b, int i) { return (long) LONG.get(b, i); }
  public static int getInt(byte[] b, int i) { return (int) INT.get(b, i); }
  public static void setLong(byte[] b, int i, long v) { LONG.set(b, i, v); }
  public static void setInt(byte[] b, int i, int v) { INT.set(b, i, v); }
  public static void setShort(byte[] b, int i, short v) { SHORT.set(b, i, v); }

  /** The deprecated bulk copy of the low byte of every char. */
  @SuppressWarnings("deprecation")
  public static void lowBytes(String s, int from, int to, byte[] dst, int at) { s.getBytes(from, to, dst, at); }

  // ---- The opt-in fast path. Needs --add-opens java.base/java.lang=ALL-UNNAMED.
  private static final MethodHandle VALUE;
  public static final boolean INTERNALS;

  static {
    MethodHandle v = null;
    boolean ok = false;
    try {
      MethodHandles.Lookup l = MethodHandles.privateLookupIn(String.class, MethodHandles.lookup());
      v = l.findGetter(String.class, "value", byte[].class);
      ok = true;
    } catch (Throwable t) {
      // closed: stay on the public API
    }
    VALUE = v;
    INTERNALS = ok;
  }

  public static byte[] value(String s) {
    try { return (byte[]) VALUE.invokeExact(s); } catch (Throwable t) { throw new IllegalStateException(t); }
  }

  private static final MethodHandle NEW;
  private static final VarHandle CHAR = MethodHandles.byteArrayViewVarHandle(char[].class, ByteOrder.nativeOrder());

  static {
    MethodHandle n = null;
    try {
      n = MethodHandles.privateLookupIn(String.class, MethodHandles.lookup())
          .findConstructor(String.class, java.lang.invoke.MethodType.methodType(void.class, byte[].class, byte.class));
    } catch (Throwable t) {
      // closed: stay on the public API
    }
    NEW = n;
  }

  /** A String from UTF-16 chars without the attempt to make it compact. At least one char must be above 0xff. */
  public static String utf16(char[] cs, int n) {
    int acc = 0;
    byte[] v = new byte[n << 1];
    for (int i = 0; i < n; i++) { char c = cs[i]; acc |= c; CHAR.set(v, i << 1, c); }
    if (acc < 0x100) return new String(cs, 0, n);
    try { return (String) NEW.invokeExact(v, (byte) 1); } catch (Throwable t) { throw new IllegalStateException(t); }
  }

  /** A String from UTF-16 code units in native order. At least one of them must be above 0xff. */
  public static String units(byte[] u, int n) {
    byte[] v = java.util.Arrays.copyOf(u, n);
    try { return (String) NEW.invokeExact(v, (byte) 1); } catch (Throwable t) { throw new IllegalStateException(t); }
  }

  /** A String from ASCII bytes: one copy, no call of the big public constructor. */
  public static String latin1(byte[] b, int from, int to) {
    byte[] v = java.util.Arrays.copyOfRange(b, from, to);
    try { return (String) NEW.invokeExact(v, (byte) 0); } catch (Throwable t) { throw new IllegalStateException(t); }
  }
}
