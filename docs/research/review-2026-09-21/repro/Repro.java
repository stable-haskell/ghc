// SPDX-License-Identifier: Apache-2.0
import ghcjvm.rts.*;
import java.lang.foreign.*;
import java.lang.invoke.*;
import java.nio.*;
import java.util.concurrent.*;

public class Repro {
  public static void main(String[] a) throws Exception {
    // 1. StableName table keyed by .equals, not identity
    StableTable t = new StableTable();
    Integer i1 = new Integer(1000), i2 = new Integer(1000);
    System.out.println("R1 distinct objects? " + (i1 != i2) + " equal? " + i1.equals(i2));
    StableTable.StableName n1 = t.mkName(i1), n2 = t.mkName(i2);
    System.out.println("R1 mkName(i1)==mkName(i2) ? " + (n1 == n2) + "  ids " + n1.id + "/" + n2.id
        + "  n1.equals(n2)=" + n1.equals(n2) + "  referent-identity=" + (n1.referent == i2));
    String s1 = new String("ab"), s2 = new String("ab");
    System.out.println("R1b String collapse: " + (t.mkName(s1) == t.mkName(s2)));

    // 2. migrateFromPin mutates a FROZEN byte array
    ByteArray b = new ByteArray(8);
    b.writeInt8(0, (byte) 0x11);
    ByteBuffer pinned = b.pin();
    ByteArray frozen = b.freeze();
    System.out.println("R2 frozen reads " + frozen.readInt8(0) + " frozen? " + frozen.isFrozen());
    pinned.put(0, (byte) 0x77);
    try { frozen.writeInt8(0, (byte) 0x99); System.out.println("R2 write on frozen SUCCEEDED"); }
    catch (IllegalStateException e) { System.out.println("R2 direct write on frozen rejected: " + e.getMessage()); }
    frozen.migrateFromPin();
    System.out.println("R2 after frozen.migrateFromPin(): frozen.readInt8(0)=" + frozen.readInt8(0)
        + "  original b.readInt8(0)=" + b.readInt8(0) + "  (was 0x11=17)");

    // 2b. pin() does not alias: host writes invisible to the pinned view
    ByteArray c = new ByteArray(8);
    ByteBuffer v = c.pin();
    c.writeInt8(0, (byte) 0x42);
    System.out.println("R2b host wrote 0x42; pinned view sees " + v.get(0) + " (expect 66 if aliased)");
    // 2c. pin() twice silently orphans the first view
    ByteBuffer v2 = c.pin();
    System.out.println("R2c second pin returns a different buffer: " + (v != v2));

    // 3. Arena.ofConfined cross-thread
    NativeSegment seg = new NativeSegment(16);
    seg.setByte(0, (byte) 5);
    ExecutorService ex = Executors.newSingleThreadExecutor();
    System.out.println("R3 " + ex.submit(() -> {
      try { return "other-thread read ok: " + seg.getByte(0); }
      catch (Throwable e) { return "other-thread THREW " + e.getClass().getName(); }
    }).get());
    System.out.println("R3b close from other thread: " + ex.submit(() -> {
      try { seg.close(); return "closed ok"; }
      catch (Throwable e) { return "THREW " + e.getClass().getName(); }
    }).get());
    ex.shutdown();

    // 4. byteArrayViewVarHandle misalignment (what a real impl must handle)
    VarHandle vh = MethodHandles.byteArrayViewVarHandle(long[].class, ByteOrder.LITTLE_ENDIAN);
    byte[] raw = new byte[32];
    try { vh.get(raw, 1); System.out.println("R4 misaligned plain get ok"); }
    catch (Throwable e) { System.out.println("R4 misaligned plain get: " + e.getClass().getName()); }
    try { vh.getVolatile(raw, 1); System.out.println("R4 misaligned VOLATILE get ok"); }
    catch (Throwable e) { System.out.println("R4 misaligned volatile get THREW " + e.getClass().getName() + ": " + e.getMessage()); }
    try { vh.compareAndSet(raw, 1, 0L, 1L); System.out.println("R4 misaligned CAS ok"); }
    catch (Throwable e) { System.out.println("R4 misaligned CAS THREW " + e.getClass().getName()); }

    // 5. bounds() int overflow
    ByteArray d = new ByteArray(16);
    try { d.readInt32(Integer.MAX_VALUE - 1, ByteOrder.LITTLE_ENDIAN); System.out.println("R5 no throw"); }
    catch (Throwable e) { System.out.println("R5 index MAX-1: " + e.getClass().getName() + " " + e.getMessage()); }

    // 6. default ByteBuffer order vs GHC native order
    System.out.println("R6 ByteBuffer.wrap default order = " + ByteBuffer.wrap(new byte[8]).order()
        + " ; host native = " + ByteOrder.nativeOrder());

    // 7. frozen array: original can still be written through (unsafeFreeze aliasing) and shrink
    ByteArray e2 = new ByteArray(8);
    ByteArray fz = e2.freeze();
    e2.writeInt8(0, (byte) 0x5A);
    System.out.println("R7 frozen view observes later write: " + fz.readInt8(0));
    e2.shrink(2);
    System.out.println("R7b frozen length " + fz.length() + " after original shrink to " + e2.length());

    // 8. HsArray.freeze shares payload; shrink after freeze
    HsArray h = new HsArray(4);
    h.write(0, "v");
    HsArray hf = h.freeze();
    h.write(0, "mutated-after-freeze");
    System.out.println("R8 frozen HsArray reads " + hf.read(0));

    // 9. StablePtr double free
    StableTable.StablePtr sp = t.mkPtr(new Object());
    t.free(sp.id);
    try { t.free(sp.id); System.out.println("R9 double free ok"); }
    catch (IllegalStateException x) { System.out.println("R9 double free throws " + x.getMessage()); }
    System.out.println("R9b sp.referent still strongly held by the handle: " + (sp.referent != null));
  }
}
