// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.foreign.MemorySegment;
import java.lang.reflect.Field;
import java.nio.ByteBuffer;
import java.nio.ByteOrder;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.List;
import java.util.concurrent.atomic.AtomicInteger;
import java.util.concurrent.atomic.AtomicReference;

/** Goal 0011 corpus: arrays, byte arrays, atomics, addresses, stable handles. */
public final class MemCheck {
  private MemCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();
  private static int passed;
  private static final int MINIMUM = 100;
  private static final int SEED = 0x00110011;

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (ok) {
      passed++;
    } else {
      FAILURES.add(name);
    }
  }

  public static void main(String[] args) {
    mutVars();
    arrays();
    byteArrays();
    endianBounds();
    r11ShrinkPin();
    r8Edges();
    charWidthBa1();
    elemOverflowBa8();
    atomics();
    nativeSeg();
    profiles();
    addrUnsigned();
    addrEdges();
    eqAddr();
    nullAddrLiteral();
    wideCharOffAddr();
    readWord8OffAddr();
    writeWord8OffAddr();
    mm6CrossThread();
    stables();
    touchKeepAlive();
    if (!FAILURES.isEmpty()) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
    if (passed < MINIMUM) {
      System.out.println("failed: only " + passed + " cases");
      System.exit(1);
    }
    System.out.println("mem-cases " + passed);
  }

  /**
   * BA-1 reviewer reproducers (W1.13-b64eae73): Char# / Word8ArrayAsChar#
   * accessors are 1 byte in GHC, not Word32/4. WideChar stays 4 bytes.
   */
  private static void charWidthBa1() {
    // P1: writeChar(1, 'A') must touch only byte 1.
    ByteArray p1 = ByteArrayOps.newByteArray(8);
    ByteArrayOps.writeChar(p1, 1, 'A');
    byte[] p1bytes = p1.payload();
    boolean p1ok =
        p1bytes[0] == 0
            && p1bytes[1] == (byte) 'A'
            && p1bytes[2] == 0
            && p1bytes[3] == 0
            && p1bytes[4] == 0
            && p1bytes[5] == 0
            && p1bytes[6] == 0
            && p1bytes[7] == 0;
    check(
        "ba1-P1-writeChar-1byte",
        p1ok,
        String.format(
            "%d %d %d %d %d %d %d %d",
            p1bytes[0] & 0xff,
            p1bytes[1] & 0xff,
            p1bytes[2] & 0xff,
            p1bytes[3] & 0xff,
            p1bytes[4] & 0xff,
            p1bytes[5] & 0xff,
            p1bytes[6] & 0xff,
            p1bytes[7] & 0xff));

    // P1b/P1c: adjacent Latin-1 bytes must not coalesce into a 4-byte Char read.
    ByteArray p1b = ByteArrayOps.newByteArray(8);
    ByteArrayOps.writeWord8(p1b, 0, 'A');
    ByteArrayOps.writeWord8(p1b, 1, 'B');
    long idx = ByteArrayOps.indexChar(p1b, 0);
    long as = ByteArrayOps.asChar(p1b, 0);
    check("ba1-P1b-indexChar", idx == 'A', "got " + idx);
    check("ba1-P1c-asChar", as == 'A', "got " + as);

    // P1d: a 1-byte array must accept writeChar(0, …); 4-byte width throws.
    ByteArray p1d = ByteArrayOps.newByteArray(1);
    boolean threw = false;
    try {
      ByteArrayOps.writeChar(p1d, 0, 'A');
    } catch (IndexOutOfBoundsException e) {
      threw = true;
    }
    check(
        "ba1-P1d-writeChar-fits-1",
        !threw && (p1d.payload()[0] == (byte) 'A'),
        threw ? "threw" : ("byte=" + (p1d.payload()[0] & 0xff)));

    // WideChar remains the 4-byte path (control).
    ByteArray wc = ByteArrayOps.newByteArray(8);
    ByteArrayOps.writeWideChar(wc, 0, 0x1F600L);
    check(
        "ba1-WideChar-4byte-control",
        ByteArrayOps.indexWideChar(wc, 0) == 0x1F600L
            && (wc.payload()[0] & 0xff) == 0x00
            && (wc.payload()[1] & 0xff) == 0xf6
            && (wc.payload()[2] & 0xff) == 0x01
            && (wc.payload()[3] & 0xff) == 0x00,
        "got " + ByteArrayOps.indexWideChar(wc, 0));
  }

  /** BA-8: index×width must refuse overflow loudly (no silent wrap). */
  private static void elemOverflowBa8() {
    ByteArray b = ByteArrayOps.newByteArray(16);
    ByteArrayOps.writeWord32(b, 1, 0xdeadbeefL);
    boolean threw = false;
    String detail = "ok";
    try {
      long v = ByteArrayOps.indexWord32(b, (1L << 62) + 1L);
      detail = "silent=" + Long.toHexString(v);
    } catch (ArithmeticException | IndexOutOfBoundsException e) {
      threw = true;
      detail = e.getClass().getSimpleName();
    }
    check("ba8-P5-indexWord32-overflow", threw, detail);
  }

  private static void mutVars() {
    for (int i = 0; i < 20; i++) {
      MutVar m = new MutVar(i);
      check("mut-read " + i, Integer.valueOf(i).equals(m.read()), "");
      m.write(i + 1);
      check("mut-write " + i, Integer.valueOf(i + 1).equals(m.read()), "");
      check("mut-cas " + i, m.cas(i + 1, i + 2) && Integer.valueOf(i + 2).equals(m.read()), "");
    }
  }

  private static void arrays() {
    for (int i = 0; i < 15; i++) {
      HsArray a = new HsArray(8);
      a.write(0, "x" + i);
      int javaLen = a.capacity();
      a.shrink(4);
      check("arr-shrink-logical " + i, a.length() == 4 && a.capacity() == javaLen, "");
      // freezeCopy: independent storage; mutate original must not affect copy.
      HsArray copied = a.freezeCopy();
      a.write(0, "mutated" + i);
      check("arr-freezeCopy-isol " + i,
          copied.isFrozen()
              && "x".concat(Integer.toString(i)).equals(copied.read(0))
              && ("mutated" + i).equals(a.read(0)),
          "");
    }
    // MM-8: unsafeFreeze aliases this; write/shrink through mutable name succeed.
    HsArray m = HsArray.newFilled(4, "init");
    check("arr-newFilled-init", "init".equals(m.read(0)) && "init".equals(m.read(3)), "");
    HsArray frozen = m.unsafeFreeze();
    check("arr-unsafeFreeze-id", frozen == m && m.isFrozen(), "");
    m.write(1, "post");
    check("arr-unsafeFreeze-write", "post".equals(frozen.read(1)), "");
    m.shrink(2);
    check("arr-unsafeFreeze-shrink", frozen.length() == 2 && m.length() == 2, "");
    HsArray thawed = m.unsafeThaw();
    check("arr-unsafeThaw-id", thawed == m && !m.isFrozen(), "");
    // Distinct indices must not collapse to slot 0.
    HsArray idx = HsArray.newFilled(3, Integer.valueOf(0));
    idx.write(1, Integer.valueOf(11));
    idx.write(2, Integer.valueOf(22));
    check("arr-index-distinct",
        Integer.valueOf(0).equals(idx.read(0))
            && Integer.valueOf(11).equals(idx.read(1))
            && Integer.valueOf(22).equals(idx.read(2)),
        "");
    // freezeSlice copies; later write on source not visible on freeze.
    HsArray src = HsArray.newFilled(3, Integer.valueOf(0));
    src.write(0, Integer.valueOf(1));
    HsArray slice = src.freezeSlice(0, 3);
    src.write(0, Integer.valueOf(9));
    check("arr-freezeSlice-isol",
        slice.isFrozen()
            && Integer.valueOf(1).equals(slice.read(0))
            && Integer.valueOf(9).equals(src.read(0)),
        "");
    // AS-4: freeze/clone at non-zero offset + partial length.
    HsArray wide = ints(7, 1, 8, 9);
    HsArray partFreeze = wide.freezeSlice(1, 2);
    wide.write(1, Integer.valueOf(99));
    check("arr-freezeSlice-offset",
        partFreeze.length() == 2
            && Integer.valueOf(1).equals(partFreeze.read(0))
            && Integer.valueOf(8).equals(partFreeze.read(1))
            && Integer.valueOf(99).equals(wide.read(1)),
        Arrays.toString(snapshot(partFreeze)));
    HsArray partClone = ints(10, 20, 30, 40).cloneSlice(1, 2);
    check("arr-cloneSlice-offset",
        partClone.length() == 2
            && Integer.valueOf(20).equals(partClone.read(0))
            && Integer.valueOf(30).equals(partClone.read(1)),
        Arrays.toString(snapshot(partClone)));
    // copyTo overlap both directions (memmove): [0,1,2,3,4]
    HsArray fwd = ints(0, 1, 2, 3, 4);
    fwd.copyTo(fwd, 0, 1, 4);
    check("arr-copyTo-overlap-fwd", Arrays.equals(snapshot(fwd), new int[] {0, 0, 1, 2, 3}),
        Arrays.toString(snapshot(fwd)));
    HsArray bwd = ints(0, 1, 2, 3, 4);
    bwd.copyTo(bwd, 1, 0, 4);
    check("arr-copyTo-overlap-bwd", Arrays.equals(snapshot(bwd), new int[] {1, 2, 3, 4, 4}),
        Arrays.toString(snapshot(bwd)));
    // cloneSlice independence
    HsArray base = ints(10, 20, 30);
    HsArray cl = base.cloneSlice(0, 3);
    base.write(0, Integer.valueOf(99));
    check("arr-clone-isol",
        Integer.valueOf(10).equals(cl.read(0)) && Integer.valueOf(99).equals(base.read(0)),
        "");
    // casArray# identity: equal payloads, distinct boxes → CAS must fail.
    // Avoid Integer cache (−128..127): valueOf(1) would yield the same box.
    Integer boxA = Integer.valueOf(200);
    Integer boxB = Integer.valueOf(200);
    check("arr-cas-distinct-boxes", boxA != boxB && boxA.equals(boxB), "");
    HsArray cell = HsArray.newFilled(1, boxA);
    Object prev = cell.compareAndExchange(0, boxB, Integer.valueOf(9));
    check("arr-cas-identity-fail",
        prev == boxA && Integer.valueOf(200).equals(cell.read(0)),
        String.valueOf(cell.read(0)));
    Object prevOk = cell.compareAndExchange(0, boxA, Integer.valueOf(9));
    check("arr-cas-identity-ok",
        prevOk == boxA && Integer.valueOf(9).equals(cell.read(0)),
        String.valueOf(cell.read(0)));
  }

  private static HsArray ints(int... xs) {
    HsArray a = new HsArray(xs.length);
    for (int i = 0; i < xs.length; i++) {
      a.write(i, Integer.valueOf(xs[i]));
    }
    return a;
  }

  private static int[] snapshot(HsArray a) {
    int[] out = new int[a.length()];
    for (int i = 0; i < out.length; i++) {
      out[i] = (Integer) a.read(i);
    }
    return out;
  }

  private static void byteArrays() {
    for (int i = 0; i < 10; i++) {
      ByteArray b = new ByteArray(16);
      b.writeInt8(0, (byte) (i + 1));
      int cap = b.capacity();
      b.shrink(8);
      check("ba-shrink " + i, b.length() == 8 && b.capacity() == cap, "");
      ByteArray f = b.freeze();
      boolean threw = false;
      try {
        f.writeInt8(0, (byte) 9);
      } catch (IllegalStateException e) {
        threw = true;
      }
      check("ba-freeze " + i, threw && f.readInt8(0) == (byte) (i + 1), "");
    }
  }

  private static void endianBounds() {
    ByteArray b = new ByteArray(16);
    b.writeInt32(0, 0x01020304, ByteOrder.BIG_ENDIAN);
    check("be-i32", b.readInt32(0, ByteOrder.BIG_ENDIAN) == 0x01020304, "");
    check("be-i32-bytes", b.payload()[0] == 0x01, "" + b.payload()[0]);
    b.writeInt32(4, 0x01020304); // native LE (MM-7)
    check("le-i32", b.readInt32(4) == 0x01020304, "");
    check("le-i32-bytes", b.payload()[4] == 0x04, "" + b.payload()[4]);
    b.writeInt64(0, 0x0102030405060708L, ByteOrder.BIG_ENDIAN);
    check("be-i64", b.readInt64(0, ByteOrder.BIG_ENDIAN) == 0x0102030405060708L, "");
    boolean threw = false;
    try {
      b.readInt32(14, ByteOrder.BIG_ENDIAN);
    } catch (IndexOutOfBoundsException e) {
      threw = true;
    }
    check("bounds-i32", threw, "");
    // MM-8: freeze aliases logical length
    ByteArray m = new ByteArray(8);
    m.writeInt8(0, (byte) 7);
    ByteArray fr = m.freeze();
    m.shrink(2);
    check("freeze-shrink-alias", fr.length() == 2 && fr.readInt8(0) == 7, "");
    boolean pinThrew = false;
    try {
      fr.unpin();
    } catch (IllegalStateException e) {
      pinThrew = true;
    }
    check("frozen-unpin-refuse", pinThrew, "");
  }

  /**
   * R-11: shrink refuse-grow + null/zero dropped tail; native pin + R/W route
   * (MM-5); freeze shared length/pin (MM-8/13); migrateFromPin frozen guard
   * (MM-4); bounds overflow (MM-12). TA-1/TA-2 pin order + frozen-alias.
   */
  private static void r11ShrinkPin() {
    // HsArray: refuse shrink above logical; null dropped tail (reflect payload).
    HsArray a = HsArray.newFilled(8, "live");
    a.write(5, "tail");
    a.shrink(4);
    check("r11-arr-shrink-len", a.length() == 4, "" + a.length());
    check("r11-arr-tail-nulled", a.capacity() == 8 && hsArrayPayload(a)[5] == null, "");
    boolean arrGrow = false;
    try {
      a.shrink(6);
    } catch (IndexOutOfBoundsException e) {
      arrGrow = true;
    }
    check("r11-arr-shrink-refuse-grow", arrGrow && a.length() == 4, "");

    // ByteArray: refuse grow; zero dropped tail.
    ByteArray b = new ByteArray(8);
    for (int i = 0; i < 8; i++) {
      b.writeInt8(i, (byte) (i + 1));
    }
    b.shrink(4);
    check("r11-ba-shrink-len", b.length() == 4, "" + b.length());
    check("r11-ba-tail-zeroed", b.payload()[5] == 0 && b.payload()[7] == 0, "");
    boolean baGrow = false;
    try {
      b.shrink(6);
    } catch (IndexOutOfBoundsException e) {
      baGrow = true;
    }
    check("r11-ba-shrink-refuse-grow", baGrow && b.length() == 4, "");

    // MM-5: native pin; Haskell R/W route to pinned view; migrate copies back.
    ByteArray c = new ByteArray(4);
    c.writeInt8(0, (byte) 0x11);
    ByteBuffer v1 = c.pin();
    check(
        "r11-ba-pin-native",
        v1.isDirect() && MemorySegment.ofBuffer(v1).isNative(),
        "direct=" + v1.isDirect());
    c.writeInt8(0, (byte) 0x42);
    check("r11-ba-pin-alias", v1.get(0) == (byte) 0x42, "view=" + v1.get(0));
    ByteBuffer v2 = c.pin();
    check(
        "r11-ba-pin-twice-same",
        v1.isDirect()
            && v2.isDirect()
            && v1.order() == ByteArray.NATIVE_ORDER
            && v2.order() == ByteArray.NATIVE_ORDER,
        "o1=" + v1.order() + " o2=" + v2.order());
    v2.put(0, (byte) 0x99);
    check("r11-ba-pin-twice-alias", v1.get(0) == (byte) 0x99, "v1=" + v1.get(0));
    c.migrateFromPin();
    check("r11-ba-migrate-copyback", c.readInt8(0) == (byte) 0x99, "" + c.readInt8(0));

    // TB-2: writes while pinned survive unpin (copy-back before drop view).
    ByteArray pinWrite = new ByteArray(8);
    pinWrite.writeInt32(0, 0x01020304);
    ByteBuffer pw = pinWrite.pin();
    pw.putInt(4, 0x0a0b0c0d);
    pinWrite.writeInt8(2, (byte) 0x55);
    pinWrite.unpin();
    check(
        "r11-unpin-keeps-writes",
        pinWrite.readInt8(2) == (byte) 0x55 && pinWrite.readInt32(4) == 0x0a0b0c0d,
        "b2=" + pinWrite.readInt8(2) + " i4=" + pinWrite.readInt32(4));
    // (+) pin → migrate → unpin → read still sees migrated bytes.
    ByteArray pinMig = new ByteArray(4);
    pinMig.pin();
    pinMig.writeInt8(0, (byte) 0x7e);
    pinMig.migrateFromPin();
    pinMig.unpin();
    check("r11-migrate-then-unpin", pinMig.readInt8(0) == (byte) 0x7e, "" + pinMig.readInt8(0));

    // TB-3: shrink → pin → in-place grow must enlarge native view.
    ByteArray sg = new ByteArray(8);
    for (int i = 0; i < 8; i++) {
      sg.writeInt8(i, (byte) (i + 1));
    }
    sg.shrink(4);
    sg.pin();
    ByteArray sg2 = sg.resize(8);
    check("r11-shrink-pin-grow-same", sg2 == sg, "");
    boolean growWriteOk = true;
    try {
      sg.writeInt8(6, (byte) 0x66);
    } catch (IndexOutOfBoundsException | IllegalArgumentException ex) {
      growWriteOk = false;
    }
    check("r11-shrink-pin-grow-write", growWriteOk && sg.readInt8(6) == (byte) 0x66, "");
    boolean growPinOk = true;
    try {
      ByteBuffer gpv = sg.pin();
      growPinOk = gpv.limit() == 8 && gpv.capacity() >= 8;
    } catch (IllegalArgumentException ex) {
      growPinOk = false;
    }
    check("r11-shrink-pin-grow-repin", growPinOk, "");
    // (+) pin → resize shrink → resize grow within native capacity.
    ByteArray within = new ByteArray(8);
    within.pin();
    within.resize(4);
    within.resize(6);
    boolean withinOk = true;
    try {
      within.writeInt8(5, (byte) 0x5a);
    } catch (RuntimeException ex) {
      withinOk = false;
    }
    check("r11-pin-resize-within-cap", withinOk && within.readInt8(5) == (byte) 0x5a, "");

    // TA-1: second pin view is NATIVE_ORDER; multi-byte agrees with writeInt32.
    ByteArray orderBa = new ByteArray(8);
    orderBa.writeInt32(0, 0x01020304);
    ByteBuffer o1 = orderBa.pin();
    ByteBuffer o2 = orderBa.pin();
    check(
        "r11-ba-pin-order-native",
        o1.order() == ByteArray.NATIVE_ORDER
            && o2.order() == ByteArray.NATIVE_ORDER
            && o1.getInt(0) == 0x01020304
            && o2.getInt(0) == 0x01020304
            && orderBa.readInt32(0) == 0x01020304,
        "o1=" + o1.getInt(0) + " o2=" + o2.getInt(0));

    // TA-2: pin on frozen unpinned alias must not mutate shared pin state.
    ByteArray h = new ByteArray(4);
    h.writeInt8(0, (byte) 3);
    ByteArray hf = h.freeze();
    check("r11-frozen-unpinned", !hf.isPinned() && !h.isPinned(), "");
    ByteBuffer hv = hf.pin();
    check(
        "r11-frozen-pin-ephemeral-native",
        hv.isDirect() && MemorySegment.ofBuffer(hv).isNative() && hv.get(0) == (byte) 3,
        "");
    check("r11-frozen-pin-no-shared-mutate", !hf.isPinned() && !h.isPinned(), "");

    // MM-4: migrateFromPin on frozen refuses; payload unchanged.
    ByteArray d = new ByteArray(4);
    d.writeInt8(0, (byte) 17);
    d.pin();
    ByteArray df = d.freeze();
    boolean migFrozen = false;
    try {
      df.migrateFromPin();
    } catch (IllegalStateException e) {
      migFrozen = true;
    }
    check("r11-frozen-migrate-refuse", migFrozen && df.readInt8(0) == 17, "");

    // MM-13: unpin on mutable clears shared pin; frozen sees unpinned.
    ByteArray e = new ByteArray(4);
    e.pin();
    ByteArray ef = e.freeze();
    check("r11-freeze-shares-pin", ef.isPinned() && e.isPinned(), "");
    e.unpin();
    check("r11-unpin-shared", !e.isPinned() && !ef.isPinned(), "");

    // MM-12: i > logical - width overflows safely via RTS message.
    ByteArray f = new ByteArray(8);
    boolean oob = false;
    String msg = "";
    try {
      f.readInt32(Integer.MAX_VALUE - 1);
    } catch (IndexOutOfBoundsException ex) {
      oob = true;
      msg = String.valueOf(ex.getMessage());
    }
    check("r11-bounds-overflow", oob && msg.contains("of 8"), msg);
    boolean lastOk = true;
    try {
      f.readInt32(4);
    } catch (IndexOutOfBoundsException ex) {
      lastOk = false;
    }
    check("r11-bounds-last-valid", lastOk, "");
  }

  /**
   * R-8 edge outcomes cited by {@code primops/target_defined.json} R8-01..R8-03.
   * R8-04 OOM is recorded {@code "tested": false} (no harness case).
   * R8-05 sized quot/rem div0 is exercised by {@code CompilerAbiCheck.sizedQuotRemDiv0}.
   */
  private static void r8Edges() {
    // R8-01: out-of-int size → ArithmeticException (ByteArrayOps / toIntExact).
    boolean outInt = false;
    try {
      ByteArrayOps.newByteArray(1L << 33);
    } catch (ArithmeticException ex) {
      outInt = true;
    }
    check("r8-01-ba-ops-out-of-int", outInt, "");

    // R8-02: out-of-bounds index → IndexOutOfBoundsException.
    boolean oobIdx = false;
    try {
      HsArray.newFilled(2, "x").read(5);
    } catch (IndexOutOfBoundsException ex) {
      oobIdx = true;
    }
    check("r8-02-arr-oob-index", oobIdx, "");
    boolean oobBa = false;
    try {
      new ByteArray(4).readInt8(7);
    } catch (IndexOutOfBoundsException ex) {
      oobBa = true;
    }
    check("r8-02-ba-oob-index", oobBa, "");

    // R8-03: negative size — family difference recorded:
    // HsArray/newArray# → IllegalArgumentException; ByteArrayOps → IOBE.
    boolean negArr = false;
    String negArrCls = "";
    try {
      HsArray.newFilled(-1, "x");
    } catch (IllegalArgumentException ex) {
      negArr = true;
      negArrCls = ex.getClass().getSimpleName();
    }
    check("r8-03-arr-neg-size-iae", negArr && "IllegalArgumentException".equals(negArrCls), negArrCls);
    boolean negBa = false;
    String negBaCls = "";
    try {
      ByteArrayOps.newByteArray(-1L);
    } catch (IndexOutOfBoundsException ex) {
      negBa = true;
      negBaCls = ex.getClass().getSimpleName();
    }
    check("r8-03-ba-neg-size-iobe", negBa && "IndexOutOfBoundsException".equals(negBaCls), negBaCls);

    // R8-04: OOM / allocation failure — not tested; JSON row keeps "tested": false.
    // R8-05: sized quot/rem div0 — CompilerAbiCheck.sizedQuotRemDiv0 (emit+run).
  }

  /** Test-only: read HsArray payload via reflection (no production rawSlot seam). */
  private static Object[] hsArrayPayload(HsArray a) {
    try {
      Field f = HsArray.class.getDeclaredField("payload");
      f.setAccessible(true);
      return (Object[]) f.get(a);
    } catch (ReflectiveOperationException e) {
      throw new RuntimeException(e);
    }
  }

  private static void atomics() {
    for (int i = 0; i < 15; i++) {
      MutVar m = new MutVar(0);
      boolean ok = true;
      for (int t = 0; t < 50; t++) {
        Object cur = m.read();
        ok &= m.cas(cur, (Integer) cur + 1);
      }
      check("atomic-cas-loop " + i, ok && Integer.valueOf(50).equals(m.read()), "" + m.read());
    }
  }

  private static void nativeSeg() {
    for (int i = 0; i < 8; i++) {
      try (NativeSegment seg = new NativeSegment(32)) {
        seg.setByte(0, (byte) (40 + i));
        check("seg-rw " + i, seg.getByte(0) == (byte) (40 + i), "");
        Addr a = seg.addr(0);
        check("seg-addr " + i, a.profile() == Addr.Profile.NATIVE && a.asNativeOffset() == 0, "");
      }
    }
    NativeSegment seg = new NativeSegment(8);
    seg.close();
    boolean threw = false;
    try {
      seg.getByte(0);
    } catch (IllegalStateException e) {
      threw = true;
    }
    check("seg-uaf", threw, "");
  }

  private static void profiles() {
    Addr p = Addr.pure(SEED);
    check("pure-token", p.asPureToken() == SEED, "");
    boolean threw = false;
    try {
      p.asNativeOffset();
    } catch (IllegalStateException e) {
      threw = e.getMessage() != null && e.getMessage().startsWith("REFUSED:");
    }
    check("pure-reject-native", threw, "");
    try (NativeSegment seg = new NativeSegment(4)) {
      Addr n = seg.addr(2);
      boolean bad = false;
      try {
        n.asPureToken();
      } catch (IllegalStateException e) {
        bad = e.getMessage() != null && e.getMessage().startsWith("REFUSED:");
      }
      check("native-reject-pure", bad, "");
      Addr n2 = n.plus(1);
      check("native-plus", n2.asNativeOffset() == 3, "");
      check("native-minus", n2.minus(n) == 1, "");
      check("native-eq", n.plus(1).eq(n2), "");
      check("native-lt", n.lt(n2), "");
      n.writeInt8Off(0, (byte) 0x5a);
      check("native-rw-off", n.readInt8Off(0) == (byte) 0x5a, "");
      // HELLO-NULLADDR-M2 (operator ruling, no ADR): addresses from
      // different backings are unequal — cross-profile eq answers false
      // in both orders instead of refusing.
      check("cross-profile-eq-false", !n.eq(p), "");
      check("cross-profile-eq-false-rev", !p.eq(n), "");
    }
    Addr a = Addr.nullAddr().plus(8);
    Addr b = Addr.nullAddr().plus(8);
    check("pure-plus-eq", a.eq(b) && a.minus(Addr.nullAddr()) == 8, "");
    check("pure-rem", a.rem(5) == 3, "");
    boolean fromInt = false;
    try {
      Addr.fromInt(1);
    } catch (IllegalStateException e) {
      fromInt = e.getMessage() != null && e.getMessage().contains("int2Addr#");
    }
    check("int2Addr-refused", fromInt, "");
    boolean toInt = false;
    try {
      a.toInt();
    } catch (IllegalStateException e) {
      toInt = e.getMessage() != null && e.getMessage().contains("addr2Int#");
    }
    check("addr2Int-refused", toInt, "");
  }

  /** AD-1: unsigned gt/lt/rem probes (Q1–Q4); AD-2: native rem uses absolute address. */
  private static void addrUnsigned() {
    Addr z = Addr.nullAddr();
    Addr neg1 = z.plus(-1L);
    Addr neg8 = z.plus(-8L);
    // Q1: gtAddr#(null-1, null) → unsigned true (signed false)
    check("unsigned-gt-neg1-null", neg1.gt(z), "gt=" + neg1.gt(z));
    // Q2: ltAddr#(null-1, null) → unsigned false (signed true)
    check("unsigned-lt-neg1-null", !neg1.lt(z), "lt=" + neg1.lt(z));
    // Q3: remAddr#(null-8, 5) → 3 (signed -3)
    check("unsigned-rem-neg8-5", neg8.rem(5) == 3L, "rem=" + neg8.rem(5));
    // Q4: remAddr#(null+7, -2) → 7 (unsigned urem)
    check("unsigned-rem-7-neg2", z.plus(7L).rem(-2L) == 7L, "rem=" + z.plus(7L).rem(-2L));
    check("unsigned-le-ge", neg1.ge(z) && !neg1.le(z), "");

    try (NativeSegment seg = new NativeSegment(64)) {
      Addr a = seg.addr(0);
      long absRem = Long.remainderUnsigned(seg.baseAddress(), 4096L);
      long got = a.rem(4096L);
      // AD-2: remAddr# must use absolute address (alignPtr / mod 4096).
      check("native-rem-4096-abs", got == absRem, "got=" + got + " abs=" + absRem);
      // Offset-only rem of 0 is always 0; when base is not page-aligned that is wrong.
      if (absRem != 0L) {
        check("native-rem-4096-vs-offset0", got != 0L, "got=" + got + " would-be-offset-rem=0");
      } else {
        check("native-rem-4096-page-aligned", got == 0L, "");
      }
    }
  }

  /**
   * AD-3: eq across segments → false (GHC); minus against a foreign backing
   * stays REFUSED (target-defined, tested). HELLO-NULLADDR-M2: {@code eqAddr#}
   * against a foreign backing answers false in both orders (operator ruling:
   * different backings are unequal, null equals only null).
   */
  private static void addrEdges() {
    try (NativeSegment s1 = new NativeSegment(16);
        NativeSegment s2 = new NativeSegment(16)) {
      Addr a = s1.addr(0);
      Addr b = s2.addr(0);
      check("eq-cross-segment-false", !a.eq(b), "");
      boolean minusCross = false;
      try {
        a.minus(b);
      } catch (IllegalStateException e) {
        minusCross = e.getMessage() != null && e.getMessage().startsWith("REFUSED:");
      }
      check("minus-cross-segment-refused", minusCross, "");
      boolean gtCross = false;
      try {
        a.gt(b);
      } catch (IllegalStateException e) {
        gtCross = e.getMessage() != null && e.getMessage().startsWith("REFUSED:");
      }
      check("gt-cross-segment-refused", gtCross, "");

      Addr n = Addr.nullAddr();
      check("eq-native-nullAddr-false", !a.eq(n), "");
      check("eq-native-nullAddr-false-rev", !n.eq(a), "");
      boolean minusNull = false;
      try {
        a.minus(n);
      } catch (IllegalStateException e) {
        minusNull =
            e.getMessage() != null && e.getMessage().startsWith("REFUSED:");
      }
      check("minus-native-nullAddr-refused", minusNull, "");
    }
  }

  /**
   * HELLO-EQADDR-RECUT: {@code eqAddr#} value semantics over all profiles.
   * Pure tokens compare by value (nullAddr# is pure 0); native compares
   * absolute machine words (same segment, equal offsets true, adjacent
   * offsets false, distinct segments false); static compares owner
   * identity plus token (distinct objects with identical bytes are
   * distinct, which the EqAddrExec distinct-bytes arm relies on);
   * cross-profile pairs compare false in both orders (G1: NULLADDR-M2);
   * null arguments refuse closed. EQ-3 adds the
   * native-vs-pure refusal (the path that matters for EQ-2) and the
   * distinct-segments native case, and renames the null-argument case.
   */
  private static void eqAddr() {
    Addr nil = Addr.nullAddr();
    check("eqaddr-null-null-true", nil.eq(Addr.nullAddr()), "");
    check("eqaddr-null-pure8-false", !nil.eq(nil.plus(8)), "");
    check("eqaddr-pure-neg1-false", !nil.plus(-1L).eq(nil), "");
    check("eqaddr-pure-self-true", nil.plus(8).eq(Addr.nullAddr().plus(8)), "");
    try (NativeSegment seg = new NativeSegment(16)) {
      Addr a = seg.addr(4);
      check("eqaddr-native-same-true", a.eq(seg.addr(4)), "");
      check("eqaddr-native-adjacent-false", !a.eq(seg.addr(5)), "");
      check("eqaddr-native-plus0-true", a.eq(a.plus(0)), "");
      check("eqaddr-native-plus1-false", !a.eq(a.plus(1)), "");
      check("eqaddr-native-pure-false", !a.eq(nil.plus(8)), "");
      check("eqaddr-pure-native-false", !nil.plus(8).eq(a), "");
      try (NativeSegment other = new NativeSegment(16)) {
        check("eqaddr-native-distinct-segments-false", !a.eq(other.addr(4)), "");
      }
      Addr s = Addr.staticBytes(new byte[] {'a', 'b'});
      check("eqaddr-static-native-false", !s.eq(a), "");
      check("eqaddr-native-static-false", !a.eq(s), "");
    }
    Addr s1 = Addr.staticBytes(new byte[] {'a', 'b'});
    check("eqaddr-static-self-true", s1.eq(s1), "");
    check("eqaddr-static-plus0-true", s1.eq(s1.plus(0)), "");
    check("eqaddr-static-plus1-false", !s1.eq(s1.plus(1)), "");
    Addr s2 = Addr.staticBytes(new byte[] {'a', 'b'});
    check("eqaddr-static-distinct-bytes-false", !s1.eq(s2), "");
    check("eqaddr-static-pure-false", !s1.eq(nil), "");
    check("eqaddr-pure-static-false", !nil.eq(s1), "");
    boolean nullArg = false;
    try {
      s1.eq(null);
    } catch (IllegalStateException e) {
      nullArg = e.getMessage() != null && e.getMessage().contains("null Addr");
    }
    check("eqaddr-null-argument-refused", nullArg, "");
  }

  /**
   * HELLO-NULLADDR: the {@code nullAddr#} runtime contract — PURE profile,
   * zero token, self-equal, and never STATIC (a STATIC empty address would
   * write through FdWrite where the null address must refuse).
   */
  private static void nullAddrLiteral() {
    Addr z = Addr.nullAddr();
    check("nulladdr-pure-zero", z.profile() == Addr.Profile.PURE && z.asPureToken() == 0L, "");
    check("nulladdr-self-eq", z.eq(Addr.nullAddr()), "");
    check("nulladdr-not-static", z.profile() != Addr.Profile.STATIC, "");
    // HELLO-NULLADDR-M2: the census `"lit"# == nullPtr` shape answers 0
    // (false) like native, in both orders; null equals only null.
    Addr lit = Addr.staticBytes(new byte[] {'l', 'i', 't'});
    check("nulladdr-eq-static-null-false", !lit.eq(z), "");
    check("nulladdr-eq-null-static-false", !z.eq(lit), "");
    check("nulladdr-eq-null-pure8-false", !z.eq(z.plus(8)), "");
    check("nulladdr-eq-pure8-null-false", !z.plus(8).eq(z), "");
  }

  /**
   * HELLO-WIDECHAR: native {@code readWideCharOffAddr#} value semantics.
   * Element scaling (index*4), LE order, and zero-extension mirror the
   * WideCharOffAddrRead/Unaligned native twins exactly; overflow and
   * out-of-span reads fault closed; pure/static/closed stay refused.
   */
  private static void wideCharOffAddr() {
    try (NativeSegment seg = new NativeSegment(16)) {
      for (int i = 0; i < 16; i++) {
        seg.setByte(i, (byte) i);
      }
      Addr base = seg.addr(0);
      check("widechar-scale-0", base.readWideCharOff(0) == 50462976L, "");
      check("widechar-scale-1", base.readWideCharOff(1) == 117835012L, "");
      check("widechar-scale-2", base.readWideCharOff(2) == 185207048L, "");
      check("widechar-scale-3", base.readWideCharOff(3) == 252579084L, "");
      Addr plus1 = seg.addr(1);
      check("widechar-unaligned-0", plus1.readWideCharOff(0) == 67305985L, "");
      check("widechar-unaligned-1", plus1.readWideCharOff(1) == 134678021L, "");
      check("widechar-unaligned-2", seg.addr(2).readWideCharOff(0) == 84148994L, "");
      check("widechar-offset-base", seg.addr(12).readWideCharOff(0) == 252579084L, "");
      boolean pastEnd = false;
      try {
        base.readWideCharOff(4);
      } catch (IndexOutOfBoundsException e) {
        pastEnd = true;
      }
      check("widechar-oob-past-end", pastEnd, "");
      boolean negative = false;
      try {
        base.readWideCharOff(-1);
      } catch (IndexOutOfBoundsException e) {
        negative = true;
      }
      check("widechar-oob-negative", negative, "");
      boolean indexOverflow = false;
      try {
        base.readWideCharOff(Long.MAX_VALUE);
      } catch (IndexOutOfBoundsException e) {
        indexOverflow = true;
      }
      check("widechar-index-overflow", indexOverflow, "");
      Addr huge = Addr.nativeAddr(seg, Long.MAX_VALUE);
      boolean baseOverflow = false;
      try {
        huge.readWideCharOff(1);
      } catch (IndexOutOfBoundsException e) {
        baseOverflow = true;
      }
      check("widechar-base-overflow", baseOverflow, "");
    }
    try (NativeSegment seg = new NativeSegment(8)) {
      byte[] sign = {(byte) 0xFF, (byte) 0xFF, 0x00, (byte) 0x80, 0x41, 0x42, 0x43, 0x44};
      for (int i = 0; i < 8; i++) {
        seg.setByte(i, sign[i]);
      }
      Addr base = seg.addr(0);
      check("widechar-zero-extend-0", base.readWideCharOff(0) == 2147549183L, "");
      check("widechar-zero-extend-1", base.readWideCharOff(1) == 1145258561L, "");
    }
    boolean pureRefused = false;
    try {
      Addr.pure(0).readWideCharOff(0);
    } catch (IllegalStateException e) {
      pureRefused = e.getMessage() != null && e.getMessage().startsWith("REFUSED:");
    }
    check("widechar-pure-refused", pureRefused, "");
    boolean staticRefused = false;
    try {
      Addr.staticBytes(new byte[] {'a', 'b', 'c', 'd'}).readWideCharOff(0);
    } catch (IllegalStateException e) {
      staticRefused = e.getMessage() != null && e.getMessage().startsWith("REFUSED:");
    }
    check("widechar-static-refused", staticRefused, "");
    NativeSegment closed = new NativeSegment(8);
    Addr doomed = closed.addr(0);
    closed.close();
    boolean closedRefused = false;
    try {
      doomed.readWideCharOff(0);
    } catch (IllegalStateException e) {
      closedRefused = e.getMessage() != null && e.getMessage().startsWith("REFUSED:");
    }
    check("widechar-closed-refused", closedRefused, "");
  }

  /**
   * PRIMOP-FAM-READWORD8: native 1-byte OffAddr read value semantics via
   * the shared {@code Addr.readInt8Off} path (Word8 width is 1, so the
   * element index is the byte offset, no scaling). Index/offset identity,
   * base+offset composition, and the signed-byte read mirror the
   * Word8OffAddrRead/Offset native twins; out-of-span reads fault closed;
   * pure/static/closed stay refused. Zero-extension to the word lane is
   * emitter-owned ({@code iand}/{@code i2l} in {@code ReadWord8Family})
   * and pinned by the readword8 emit-run test, not here: at this level
   * 0xFF reads back as the signed byte -1.
   */
  private static void readWord8OffAddr() {
    try (NativeSegment seg = new NativeSegment(16)) {
      for (int i = 0; i < 16; i++) {
        seg.setByte(i, (byte) i);
      }
      Addr base = seg.addr(0);
      check("readword8-idx-0", base.readInt8Off(0) == (byte) 0, "");
      check("readword8-idx-1", base.readInt8Off(1) == (byte) 1, "");
      check("readword8-idx-2", base.readInt8Off(2) == (byte) 2, "");
      check("readword8-idx-15", base.readInt8Off(15) == (byte) 15, "");
      Addr plus1 = seg.addr(1);
      check("readword8-base1-idx0", plus1.readInt8Off(0) == (byte) 1, "");
      check("readword8-base1-idx1", plus1.readInt8Off(1) == (byte) 2, "");
      check("readword8-offset-base", seg.addr(12).readInt8Off(0) == (byte) 12, "");
      boolean pastEnd = false;
      try {
        base.readInt8Off(16);
      } catch (IndexOutOfBoundsException e) {
        pastEnd = true;
      }
      check("readword8-oob-past-end", pastEnd, "");
      boolean negative = false;
      try {
        base.readInt8Off(-1);
      } catch (IndexOutOfBoundsException e) {
        negative = true;
      }
      check("readword8-oob-negative", negative, "");
    }
    try (NativeSegment seg = new NativeSegment(8)) {
      byte[] sign = {(byte) 0xFF, (byte) 0x80, 0x00, 0x7F, 0x41, 0x42, 0x43, 0x44};
      for (int i = 0; i < 8; i++) {
        seg.setByte(i, sign[i]);
      }
      Addr base = seg.addr(0);
      check("readword8-signed-ff", base.readInt8Off(0) == (byte) 0xFF, "");
      check("readword8-signed-80", base.readInt8Off(1) == (byte) 0x80, "");
      check("readword8-signed-00", base.readInt8Off(2) == (byte) 0x00, "");
      check("readword8-signed-7f", base.readInt8Off(3) == (byte) 0x7F, "");
    }
    boolean pureRefused = false;
    try {
      Addr.pure(0).readInt8Off(0);
    } catch (IllegalStateException e) {
      pureRefused = e.getMessage() != null && e.getMessage().startsWith("REFUSED:");
    }
    check("readword8-pure-refused", pureRefused, "");
    Addr staticBase = Addr.staticBytes(new byte[] {'a', (byte) 0x80, 0x00, 'd'});
    check("readword8-static-served-00", staticBase.readInt8Off(0) == (byte) 'a', "");
    check("readword8-static-served-80", staticBase.readInt8Off(1) == (byte) 0x80, "");
    check("readword8-static-served-nul", staticBase.readInt8Off(2) == (byte) 0x00, "");
    check("readword8-static-served-03", staticBase.readInt8Off(3) == (byte) 'd', "");
    check("readword8-static-nul-at-len", staticBase.readInt8Off(4) == (byte) 0x00, "");
    boolean staticPastTerminator = false;
    try {
      staticBase.readInt8Off(5);
    } catch (IndexOutOfBoundsException e) {
      staticPastTerminator = true;
    }
    check("readword8-static-oob-past-terminator", staticPastTerminator, "");
    boolean staticNegative = false;
    try {
      staticBase.readInt8Off(-1);
    } catch (IndexOutOfBoundsException e) {
      staticNegative = true;
    }
    check("readword8-static-oob-negative", staticNegative, "");
    boolean staticOverflow = false;
    try {
      staticBase.readInt8Off(Long.MAX_VALUE);
    } catch (IndexOutOfBoundsException e) {
      staticOverflow = true;
    }
    check("readword8-static-oob-overflow", staticOverflow, "");
    NativeSegment closed = new NativeSegment(8);
    Addr doomed = closed.addr(0);
    closed.close();
    boolean closedRefused = false;
    try {
      doomed.readInt8Off(0);
    } catch (IllegalStateException e) {
      closedRefused = e.getMessage() != null && e.getMessage().startsWith("REFUSED:");
    }
    check("readword8-closed-refused", closedRefused, "");
  }

  /**
   * WRITEWORD8: native {@code writeWord8OffAddr#} value semantics via the
   * shared {@code Addr.writeInt8Off} store (GHC lowers both primops to the
   * same 8-bit write). Byte offset (no element scaling), single-byte width
   * (neighbours untouched), and low-8-bit stores mirror the
   * WriteWord8OffAddrWrite native twin exactly; out-of-span writes fault
   * closed; pure/static/closed stay refused. The word-lane truncation
   * ({@code l2i+i2b}) lives in the emitter and is pinned by the s2b
   * class-bytes golden; here the low-8 call-boundary equivalence is pinned
   * at the store.
   */
  private static void writeWord8OffAddr() {
    try (NativeSegment seg = new NativeSegment(16)) {
      for (int i = 0; i < 16; i++) {
        seg.setByte(i, (byte) 0);
      }
      Addr base = seg.addr(0);
      base.writeInt8Off(0, (byte) 0x41);
      base.writeInt8Off(1, (byte) 0xFF);
      base.writeInt8Off(2, (byte) 0x00);
      base.writeInt8Off(3, (byte) 0x80);
      check("writeword8-offset-0", base.readInt8Off(0) == (byte) 0x41, "");
      check("writeword8-offset-1", (base.readInt8Off(1) & 0xFF) == 0xFF, "");
      check("writeword8-offset-2", base.readInt8Off(2) == (byte) 0x00, "");
      check("writeword8-offset-3", (base.readInt8Off(3) & 0xFF) == 0x80, "");
      check("writeword8-neighbour-4", base.readInt8Off(4) == (byte) 0x00, "");
      Addr plus8 = seg.addr(8);
      plus8.writeInt8Off(0, (byte) 0x42);
      check("writeword8-offset-base", base.readInt8Off(8) == (byte) 0x42, "");
      check("writeword8-neighbour-7", base.readInt8Off(7) == (byte) 0x00, "");
      check("writeword8-neighbour-9", base.readInt8Off(9) == (byte) 0x00, "");
      // Low-8 call-boundary equivalence: the emitter's l2i+i2b hands the
      // low 8 bits to this store; a wide value lands truncated.
      base.writeInt8Off(5, (byte) 0x1AB);
      check("writeword8-truncate-low8", (base.readInt8Off(5) & 0xFF) == 0xAB, "");
      boolean pastEnd = false;
      try {
        base.writeInt8Off(16, (byte) 0x41);
      } catch (IndexOutOfBoundsException e) {
        pastEnd = true;
      }
      check("writeword8-oob-past-end", pastEnd, "");
      boolean negative = false;
      try {
        base.writeInt8Off(-1, (byte) 0x41);
      } catch (IndexOutOfBoundsException e) {
        negative = true;
      }
      check("writeword8-oob-negative", negative, "");
    }
    boolean pureRefused = false;
    try {
      Addr.pure(0).writeInt8Off(0, (byte) 0x41);
    } catch (IllegalStateException e) {
      pureRefused = e.getMessage() != null && e.getMessage().startsWith("REFUSED:");
    }
    check("writeword8-pure-refused", pureRefused, "");
    boolean staticRefused = false;
    try {
      Addr.staticBytes(new byte[] {'a', 'b', 'c', 'd'}).writeInt8Off(0, (byte) 0x41);
    } catch (IllegalStateException e) {
      staticRefused = e.getMessage() != null && e.getMessage().startsWith("REFUSED:");
    }
    check("writeword8-static-refused", staticRefused, "");
    NativeSegment closed = new NativeSegment(8);
    Addr doomed = closed.addr(0);
    closed.close();
    boolean closedRefused = false;
    try {
      doomed.writeInt8Off(0, (byte) 0x41);
    } catch (IllegalStateException e) {
      closedRefused = e.getMessage() != null && e.getMessage().startsWith("REFUSED:");
    }
    check("writeword8-closed-refused", closedRefused, "");
  }

  /** AD-5 / MM-6: shared arena usable and closable from another thread. */
  private static void mm6CrossThread() {
    try (NativeSegment seg = new NativeSegment(8)) {
      seg.setByte(0, (byte) 7);
      AtomicReference<Throwable> err = new AtomicReference<>();
      AtomicInteger val = new AtomicInteger(-1);
      Thread t =
          new Thread(
              () -> {
                try {
                  val.set(seg.getByte(0) & 0xff);
                  seg.setByte(1, (byte) 9);
                } catch (Throwable e) {
                  err.set(e);
                }
              },
              "mm6-cross-read");
      t.start();
      try {
        t.join(5_000L);
      } catch (InterruptedException e) {
        Thread.currentThread().interrupt();
        check("mm6-cross-thread-read", false, "interrupted");
        return;
      }
      check(
          "mm6-cross-thread-read",
          err.get() == null && val.get() == 7 && seg.getByte(1) == (byte) 9,
          String.valueOf(err.get()));
    }

    NativeSegment seg = new NativeSegment(8);
    AtomicReference<Throwable> closeErr = new AtomicReference<>();
    Thread closer =
        new Thread(
            () -> {
              try {
                seg.close();
              } catch (Throwable e) {
                closeErr.set(e);
              }
            },
            "mm6-cross-close");
    closer.start();
    try {
      closer.join(5_000L);
    } catch (InterruptedException e) {
      Thread.currentThread().interrupt();
      check("mm6-cross-thread-close", false, "interrupted");
      return;
    }
    check("mm6-cross-thread-close", closeErr.get() == null && seg.isClosed(), String.valueOf(closeErr.get()));
    boolean uaf = false;
    try {
      seg.getByte(0);
    } catch (IllegalStateException e) {
      uaf = true;
    }
    check("mm6-cross-thread-close-uaf", uaf, "");
  }

  private static void stables() {
    StableTable t = new StableTable();
    Object o = new Object();
    StableTable.StablePtr sp = t.mkPtr(o);
    check("sptr-deref", t.deRef(sp.id) == o, "");
    t.free(sp.id);
    boolean stale = false;
    try {
      t.deRef(sp.id);
    } catch (IllegalStateException e) {
      stale = true;
    }
    check("sptr-stale", stale, "");
    StableTable.StableName a = t.mkName(o);
    StableTable.StableName b = t.mkName(o);
    StableTable.StableName c = t.mkName(new Object());
    check("sname-same", a.equals(b) && a == b, "");
    check("sname-diff", !a.equals(c), "");
    // MM-3: equal payloads, distinct identities must not share a StableName.
    Integer i1 = Integer.valueOf(1000);
    Integer i2 = Integer.valueOf(1000);
    check("sname-eq-payload-diff-id", i1.equals(i2) && !t.mkName(i1).equals(t.mkName(i2)), "");
    for (int i = 0; i < 10; i++) {
      Object x = new Object();
      check("sname-loop " + i, t.mkName(x).equals(t.mkName(x)), "");
    }
    // IND chase (native removeIndirections, rts/StableName.c): naming a
    // published thunk resolves to its value; naming before evaluation and
    // after evaluation give different stable names (documented GHC property).
    Object val = new Object();
    Thunk uth = new Thunk(Info.thunk(new DummyCode(), 0, "sname-ind"));
    StableTable.StableName pre = t.mkName(uth);
    uth.publish(val);
    StableTable.StableName post = t.mkName(uth);
    StableTable.StableName direct = t.mkName(val);
    check("sname-ind-chase", post == direct, "");
    check("sname-ind-preeval-differs", !pre.equals(post), "");
    // BLACKHOLE names the thunk itself (target-defined; native names the
    // blackhole queue word).
    Thunk bh = new Thunk(Info.thunk(new DummyCode(), 0, "sname-bh"));
    check("sname-bh-claim", bh.tryClaimForTest(), "");
    StableTable.StableName bhName = t.mkName(bh);
    check("sname-bh-names-thunk", bhName == t.mkName(bh), "");
    // toInt: same entry maps to the same int; distinct live entries map to
    // distinct ints; a non-StableName argument is refused loudly.
    check("sname-toint-same",
        StableTable.stableNameToInt(post) == StableTable.stableNameToInt(direct), "");
    check("sname-toint-diff",
        StableTable.stableNameToInt(pre) != StableTable.stableNameToInt(post), "");
    boolean refused = false;
    try {
      StableTable.stableNameToInt(new Object());
    } catch (IllegalStateException e) {
      refused = e.getMessage() != null && e.getMessage().contains("REFUSED: stableNameToInt#");
    }
    check("sname-toint-refused", refused, "");
    // RUNTIME serves generated code: idempotent on the shared table.
    Object r1 = StableTable.makeStableName(val);
    check("sname-runtime",
        r1 instanceof StableTable.StableName && r1 == StableTable.makeStableName(val), "");
  }

  /** Never-run Code for sname test thunks (Info requires a Code). */
  private static final class DummyCode extends Code {
    @Override
    public int run(int label, Fiber f) {
      throw new UnsupportedOperationException("sname test code never runs");
    }

    @Override
    public Info info(int label) {
      throw new UnsupportedOperationException("sname test code never runs");
    }
  }

  /**
   * PRIMOP-FAM-TOUCH: the {@code touch#} callee-side contract. The emitter
   * ({@code TouchFamily}) lowers to a keep-alive call edge on the pure,
   * side-effect-free {@code Thunk.isLinkHolder} predicate (the reference is
   * strongly reachable in the callee parameter at that program point, in
   * order; the boolean is discarded). These pins cover only what the
   * emitter assumes of the callee: the predicate never throws and never
   * runs user code, on a null edge or on any carrier shape the
   * rep-polymorphic reference lane can pass. Everything else moved to the
   * behavioural keep-alive test
   * ({@code tests/primops/test_touch_keepalive.py}), which asserts the
   * emitted {@code aload/invokestatic/pop} sequence point at -O0/-O1 and
   * kills the {@code touch-noop-keepalive} mutant: retired
   * {@code touch-edge-linkage} (exact target now asserted in emitted code;
   * resolution proven by the exec test), {@code touch-edge-keeps-alive} /
   * {@code -pressure} (vacuous: collected before the edge and rooted the
   * object via the witness read, passing with or without the edge), and
   * the {@code touch-edge-*-identity} carrier pins (value preservation
   * through the real call shape proven end to end by the exec test and
   * the TouchBarrier/TouchChain twins).
   */
  private static void touchKeepAlive() {
    // A null edge answers false without throwing (the emitter never checks).
    boolean nullOk = false;
    try {
      nullOk = !Thunk.isLinkHolder(null);
    } catch (RuntimeException e) {
      nullOk = false;
    }
    check("touch-edge-null-false", nullOk, "");
    // Every carrier shape the compiler passes on the reference lane: pure
    // and never a holder.
    Object box = Integer.valueOf(1000);
    Object text = "touch";
    Object vec = new Object[4];
    Object blob = new byte[8];
    boolean carriers = !Thunk.isLinkHolder(box) && !Thunk.isLinkHolder(text)
        && !Thunk.isLinkHolder(vec) && !Thunk.isLinkHolder(blob);
    check("touch-edge-carriers-pure", carriers, "");
  }
}
