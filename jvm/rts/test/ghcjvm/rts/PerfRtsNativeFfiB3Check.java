// SPDX-License-Identifier: Apache-2.0
// Goal-0005-Category: none
package ghcjvm.rts;

import java.lang.classfile.ClassFile;
import java.lang.classfile.ClassModel;
import java.lang.classfile.CodeElement;
import java.lang.classfile.CodeModel;
import java.lang.classfile.Instruction;
import java.lang.classfile.MethodModel;
import java.lang.classfile.Opcode;
import java.net.URL;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.Set;

/**
 * P0 {@code perf-parity-100pct} B3 triad check: JVM RTS native
 * memory/pointer/CAS fast-path inline-budget optimization.
 *
 * <p>B3 reshapes only the owned surface ({@code MallocOps} native-memory
 * entries, {@code MemMoveOps}, {@code NarrowAddrCasOps},
 * {@code NarrowByteArrayCasOps}, {@code NativePointerStoreOps},
 * {@code NativeSegment}, {@code OffAddrPointerOps}): cold
 * refusal/diagnostic string concatenations move out of the hot entries
 * into small cold {@code cold*} builders, the {@code write} target
 * resolution splits into {@code resolveTarget} plus the {@code
 * publishLocked} tail, the duplicated small-mem NATIVE arm folds into
 * {@code smallNativeSpan}, and the {@code memcmpCrossSpace} dual 5-way
 * carrier switch splits into {@code memcmpSide} / {@code
 * memcmpNativeSide} / {@code memcmpStaticSide} plus the {@code memcmpCore}
 * loop over the short-lived {@code MemcmpSide} carriers. The profile
 * projection in the typed-store entry hoists to one read per {@code Addr}.
 * Every bound/alignment check keeps its exact order, class, and
 * byte-identical message; VarHandle/JMM ordering, FFM span semantics,
 * and the hermetic {@code allowUserFfi} discipline are intact.
 *
 * <ul>
 *   <li>regression: the real-{@code .class} C2 budget oracle (every
 *   method in the owned classes is {@code <= 325} bytes of bytecode,
 *   except the pre-existing downcall-plan giants inside {@code MallocOps}
 *   which pin only the B3-touched entries; every hot entry carries zero
 *   {@code invokedynamic} string concats);</li>
 *   <li>positive (+): malloc/free roundtrips, memmove copies, narrow
 *   Addr/ByteArray CAS witness rows, typed pointer-store roundtrips,
 *   aligned offaddr delegation, cross-space memcmp order rows, and
 *   segment fill rows;</li>
 *   <li>negative (-): negative/closed/overrun/misaligned/wrong-profile/
 *   unregistered inputs refuse fail-closed with the exact pre-B3 refusal
 *   classes and messages.</li>
 * </ul>
 *
 * <p>General-purpose: synthetic segments, arrays, and carriers only, no
 * workload identity. The probe pins {@code allowUserFfi=false} around its
 * strict legs (saved/restored), so the strict verdicts are identical in
 * every ambient mode.
 *
 * <p>Run (all modes):
 * {@code java -Xmx384m -Xverify:all --enable-native-access=ALL-UNNAMED -cp
 * <rts>:<rts-test> ghcjvm.rts.PerfRtsNativeFfiB3Check}, plus the
 * {@code -Xint}, compact-headers, and
 * {@code -Dghcjvm.allowUserFfi=true} variants. Exit nonzero on failure.
 */
public final class PerfRtsNativeFfiB3Check {
  private PerfRtsNativeFfiB3Check() {}

  private static final List<String> FAILURES = new ArrayList<>();
  private static int passed = 0;

  private static void check(String name, boolean ok, String detail) {
    if (ok) {
      passed++;
      System.out.println("ok b3-" + name);
    } else {
      FAILURES.add(name);
      System.out.println("FAIL b3-" + name + ": " + detail);
    }
  }

  private static void check(String name, boolean ok) {
    check(name, ok, "");
  }

  private static void refuses(String name, Class<? extends Throwable> type, Runnable action) {
    try {
      action.run();
    } catch (Throwable failure) {
      check(name, type.isInstance(failure), "threw " + failure);
      return;
    }
    check(name, false, "admitted");
  }

  private static void refusesMsg(
      String name, Class<? extends Throwable> type, String cause, Runnable action) {
    try {
      action.run();
    } catch (Throwable failure) {
      check(name, type.isInstance(failure)
          && failure.getMessage() != null && failure.getMessage().contains(cause),
          "threw " + failure);
      return;
    }
    check(name, false, "admitted");
  }

  // --- Regression: real-.class C2 budget oracle. ---

  /**
   * Hot entries: every method on the JIT-observed synchronous fast path
   * must carry zero {@code invokedynamic} string concats (all rendering
   * lives in the cold builders and the unaligned arm). Link-time and
   * record-generated methods are not hot entries; they still satisfy the
   * size bound.
   */
  private static final Set<String> HOT_ENTRIES = Set.of(
      "MallocOps#malloc", "MallocOps#free",
      "MallocOps#smallReadSpan", "MallocOps#smallWriteSpan",
      "MallocOps#smallNativeSpan", "MallocOps#memcmpCrossSpace",
      "MallocOps#memcmpSide", "MallocOps#memcmpNativeSide",
      "MallocOps#memcmpStaticSide", "MallocOps#memcmpCore",
      "MallocOps#smallMemcmp", "MallocOps#smallFence",
      "MallocOps#mxByte", "MallocOps#mxWord",
      "MallocOps$SmallSpan#get", "MallocOps$SmallSpan#set",
      "MallocOps$SmallSpan#getWord", "MallocOps$SmallSpan#setWord",
      "MallocOps$SmallSpan#bulkView",
      "MemMoveOps#move",
      "NarrowAddrCasOps#casWord8", "NarrowAddrCasOps#casWord16",
      "NarrowAddrCasOps#casWord32", "NarrowAddrCasOps#casWord64",
      "NarrowAddrCasOps#checkedNarrow", "NarrowAddrCasOps#checkedLane",
      "NarrowByteArrayCasOps#casInt8", "NarrowByteArrayCasOps#casInt16",
      "NarrowByteArrayCasOps#checkSize", "NarrowByteArrayCasOps#elem",
      "NativePointerStoreOps#write", "NativePointerStoreOps#writeAddrOff",
      "NativePointerStoreOps#writeAddrOffAt",
      "NativePointerStoreOps#resolveTarget",
      "NativePointerStoreOps#publishLocked",
      "NativeSegment#paddedBytes", "NativeSegment#fill",
      "NativeSegment#close", "NativeSegment#claimCloseForLibcFree",
      "NativeSegment#requireOpen",
      "NativeSegment#getByte", "NativeSegment#setByte",
      "NativeSegment#getInt", "NativeSegment#setInt",
      "NativeSegment#getLong", "NativeSegment#setLong",
      "NativeSegment#addr", "NativeSegment#byteSize",
      "NativeSegment#isClosed", "NativeSegment#segment",
      "NativeSegment#baseAddress", "NativeSegment#segmentOpen",
      "OffAddrPointerOps#readAddrOffAt",
      "OffAddrPointerOps#writeAddrOff",
      "OffAddrPointerOps#writeAddrOffAt");

  /**
   * Owned classes under the blanket {@code <= 325} B size bound.
   * {@code MallocOps} itself is excluded from the blanket: its
   * downcall-plan giants (link/probe/execute paths) are another slice's
   * surface, so it pins only the B3-touched entries below. {@code
   * MallocOps$CriticalHeapLink}, {@code MallocOps$CriticalHeapBufferSpec},
   * {@code MallocOps$DowncallPlan} (downcall-plan link machinery) and
   * {@code NativeSegment$PointerCellTable} (persistent F-A2 radix, owned
   * by the table slice) are excluded for the same reason; the typed-store
   * and memcmp paths that call into them are pinned behaviorally.
   */
  private static final List<String> OWNED_CLASSES = List.of(
      "MallocOps$SmallSpan", "MallocOps$MemcmpSide",
      "MemMoveOps", "NarrowAddrCasOps", "NarrowByteArrayCasOps",
      "NativePointerStoreOps", "NativePointerStoreOps$TargetStore",
      "NativeSegment", "NativeSegment$PointerCell",
      "NativeSegment$StablePtrCell", "NativeSegment$StablePtrCellTable",
      "OffAddrPointerOps");

  /** B3-touched {@code MallocOps} entries pinned under the same bound. */
  private static final Set<String> MALLOPS_SIZE_PINS = Set.of(
      "MallocOps#malloc", "MallocOps#free",
      "MallocOps#smallReadSpan", "MallocOps#smallWriteSpan",
      "MallocOps#smallNativeSpan", "MallocOps#memcmpCrossSpace",
      "MallocOps#memcmpSide", "MallocOps#memcmpNativeSide",
      "MallocOps#memcmpStaticSide", "MallocOps#memcmpCore",
      "MallocOps#smallMemcmp");

  /** Record-generated carriers whose synthesized bodies stay tiny. */
  private static final Set<String> RECORD_CLASSES = Set.of(
      "NativeSegment$PointerCell", "NativeSegment$StablePtrCell",
      "NativeSegment$StablePtrCellTable");

  private static Path classFile(String simple) throws Exception {
    URL base = PerfRtsNativeFfiB3Check.class.getResource("MallocOps.class");
    if (base == null || !"file".equals(base.getProtocol())) {
      throw new AssertionError("cannot locate real .class files (need file: cp, got " + base + ")");
    }
    Path dir = Path.of(base.toURI()).getParent();
    return dir.resolve(simple + ".class");
  }

  private static void sizeOracle() throws Exception {
    Map<String, List<String>> over = new HashMap<>();
    Map<String, List<String>> hotIndy = new HashMap<>();
    for (String simple : OWNED_CLASSES) {
      checkClass(simple, true, over, hotIndy);
    }
    checkClass("MallocOps", false, over, hotIndy);
    check("budget-no-over-325B", over.isEmpty(), over.toString());
    check("budget-hot-zero-indy", hotIndy.isEmpty(), hotIndy.toString());
  }

  private static void checkClass(
      String simple, boolean blanket, Map<String, List<String>> over,
      Map<String, List<String>> hotIndy) throws Exception {
    ClassModel cm = ClassFile.of().parse(classFile(simple));
    String owner = simple;
    for (MethodModel mm : cm.methods()) {
      String name = mm.methodName().stringValue();
      if (name.equals("<clinit>")) {
        continue;
      }
      if (RECORD_CLASSES.contains(simple)
          && (name.equals("toString") || name.equals("hashCode") || name.equals("equals"))) {
        continue;
      }
      final int[] size = {0};
      final int[] indy = {0};
      mm.code().ifPresent((CodeModel code) -> {
        for (CodeElement e : code.elementList()) {
          if (e instanceof Instruction ic) {
            size[0] += ic.sizeInBytes();
            if (ic.opcode() == Opcode.INVOKEDYNAMIC) {
              indy[0]++;
            }
          }
        }
      });
      if (mm.code().isEmpty()) {
        continue;
      }
      String key = owner + "#" + name;
      boolean sizeBound = blanket || MALLOPS_SIZE_PINS.contains(key);
      if (sizeBound && size[0] > 325) {
        over.computeIfAbsent(owner, k -> new ArrayList<>()).add(key + "=" + size[0]);
      }
      if (HOT_ENTRIES.contains(key) && indy[0] != 0) {
        hotIndy.computeIfAbsent(owner, k -> new ArrayList<>()).add(key + " indy=" + indy[0]);
      }
    }
  }

  // --- Shared fixtures. ---

  private static NativeSegment segment(long bytes) {
    return new NativeSegment(bytes);
  }

  private static Addr nativeAt(NativeSegment seg, long off) {
    return Addr.nativeAddr(seg, off);
  }

  private static Addr staticOf(byte... payload) {
    return Addr.staticBytes(payload);
  }

  // --- Positive (+): malloc/free rows. ---

  private static void mallocRows() {
    Addr a = MallocOps.malloc(16);
    check("malloc-roundtrip", a.profile() == Addr.Profile.NATIVE
        && ((NativeSegment) a.owner).byteSize() == 16L);
    MallocOps.free(a);
    check("malloc-double-free",
        ((NativeSegment) a.owner).isClosed());
    MallocOps.free(a);
    check("malloc-double-free-idempotent",
        ((NativeSegment) a.owner).isClosed());
    MallocOps.free(null);
    MallocOps.free(Addr.pure(0L));
    check("malloc-null-free-silent", true);
    Addr z = MallocOps.malloc(0);
    check("malloc-zero", ((NativeSegment) z.owner).byteSize() == 0L);
    MallocOps.free(z);
    check("malloc-zero-free", ((NativeSegment) z.owner).isClosed());
  }

  // --- Positive (+): memmove rows. ---

  private static void memmoveRows() {
    NativeSegment src = segment(16);
    NativeSegment dst = segment(16);
    for (long i = 0; i < 16; i++) {
      src.setByte(i, (byte) (i + 1));
    }
    dst.fill(0, 16, (byte) 0x7F);
    Addr d = nativeAt(dst, 0);
    Addr back = MemMoveOps.move(d, nativeAt(src, 0), 8);
    boolean copied = back == d;
    for (long i = 0; i < 8; i++) {
      copied = copied && dst.getByte(i) == (byte) (i + 1);
    }
    for (long i = 8; i < 16; i++) {
      copied = copied && dst.getByte(i) == (byte) 0x7F;
    }
    check("memmove-copy", copied);
  }

  // --- Positive (+): narrow Addr CAS rows. ---

  private static void narrowAddrRows() {
    NativeSegment s8 = segment(16);
    check("cas8-hit", NarrowAddrCasOps.casWord8(nativeAt(s8, 0), 0, 0xAB) == 0L
        && s8.getByte(0) == (byte) 0xAB);
    check("cas8-mismatch", NarrowAddrCasOps.casWord8(nativeAt(s8, 0), 0, 0xFF) == 0xABL
        && s8.getByte(0) == (byte) 0xAB);
    NativeSegment s16 = segment(16);
    check("cas16-hit", NarrowAddrCasOps.casWord16(nativeAt(s16, 0), 0, 0x1234) == 0L
        && s16.getShort(0) == (short) 0x1234);
    check("cas16-mismatch",
        NarrowAddrCasOps.casWord16(nativeAt(s16, 0), 0, 9) == 0x1234L
            && s16.getShort(0) == (short) 0x1234);
    NativeSegment s32 = segment(16);
    s32.setInt(0, 10);
    check("cas32-hit", NarrowAddrCasOps.casWord32(nativeAt(s32, 0), 10, 20) == 10L
        && s32.getInt(0) == 20);
    NativeSegment s64 = segment(16);
    s64.setLong(0, 100L);
    check("cas64-hit", NarrowAddrCasOps.casWord64(nativeAt(s64, 0), 100, 200) == 100L
        && s64.getLong(0) == 200L);
  }

  // --- Positive (+): narrow ByteArray CAS rows. ---

  private static void narrowByteArrayRows() {
    ByteArray a = new ByteArray(8);
    check("bacas8-hit", NarrowByteArrayCasOps.casInt8(a, 0, 0, 5) == 0L
        && a.readInt8(0) == 5);
    check("bacas8-mismatch",
        NarrowByteArrayCasOps.casInt8(a, 0, 0, 9) == 5L && a.readInt8(0) == 5);
    check("bacas16-hit", NarrowByteArrayCasOps.casInt16(a, 1, 0, 0x1234) == 0L
        && a.readInt16(2) == (short) 0x1234);
    check("bacas16-mismatch",
        NarrowByteArrayCasOps.casInt16(a, 1, 0, 9) == 0x1234L
            && a.readInt16(2) == (short) 0x1234);
  }

  // --- Positive (+): typed pointer-store roundtrips. ---

  private static void pointerStoreRows() {
    NativeSegment src = segment(16);
    NativeSegment target = segment(16);
    src.setLongOpen(0, 0L);
    check("offaddr-zero",
        OffAddrPointerOps.readAddrOffAt(nativeAt(src, 0), 0) == Addr.nullAddr());
    OffAddrPointerOps.writeAddrOffAt(nativeAt(src, 0), 0, nativeAt(target, 0));
    Addr got = OffAddrPointerOps.readAddrOffAt(nativeAt(src, 0), 0);
    check("ptrstore-roundtrip", got.owner == target && got.token == 0L);
    OffAddrPointerOps.writeAddrOff(nativeAt(src, 0), 1, nativeAt(target, 8));
    Addr gotElem = OffAddrPointerOps.readAddrOffAt(nativeAt(src, 0), 8);
    check("ptrstore-elem", gotElem.owner == target && gotElem.token == 8L);
    NativeSegment aligned = segment(16);
    aligned.setLongOpen(0, 0L);
    check("offaddr-aligned",
        OffAddrPointerOps.readAddrOffAt(nativeAt(aligned, 0), 0) == Addr.nullAddr()
            && OffAddrPointerOps.readAddrOffAt(nativeAt(aligned, 0), 8)
                == Addr.nullAddr());
  }

  // --- Positive (+): cross-space memcmp rows. ---

  private static NativeSegment filled(long... bytes) {
    NativeSegment seg = segment(16);
    for (int i = 0; i < bytes.length; i++) {
      seg.setByte(i, (byte) bytes[i]);
    }
    return seg;
  }

  private static void memcmpRows() {
    NativeSegment a = filled(1, 2, 3, 4, 5, 6, 7, 8);
    NativeSegment b = filled(1, 2, 3, 4, 5, 6, 7, 8);
    check("memcmp-eq",
        MallocOps.memcmpCrossSpace(nativeAt(a, 0), nativeAt(b, 0), 8) == 0L);
    b.setByte(0, (byte) 2);
    check("memcmp-order",
        MallocOps.memcmpCrossSpace(nativeAt(a, 0), nativeAt(b, 0), 8) < 0L
            && MallocOps.memcmpCrossSpace(nativeAt(b, 0), nativeAt(a, 0), 8) > 0L);
    check("memcmp-static",
        MallocOps.memcmpCrossSpace(staticOf((byte) 1, (byte) 2, (byte) 3),
                staticOf((byte) 1, (byte) 2, (byte) 3), 3) == 0L
            && MallocOps.memcmpCrossSpace(staticOf((byte) 1, (byte) 2, (byte) 3),
                staticOf((byte) 1, (byte) 2, (byte) 4), 3) < 0L);
    ByteArray x = new ByteArray(8);
    ByteArray y = new ByteArray(8);
    x.writeInt64(0, 0x0102030405060708L);
    y.writeInt64(0, 0x0102030405060708L);
    check("memcmp-bytearray", MallocOps.memcmpCrossSpace(x, y, 8) == 0L);
    NativeSegment n3 = filled(1, 2, 3);
    check("memcmp-mixed",
        MallocOps.memcmpCrossSpace(nativeAt(n3, 0),
                staticOf((byte) 1, (byte) 2, (byte) 3), 3) == 0L);
    NativeSegment nul = filled(1, 2, 0);
    check("memcmp-nul",
        MallocOps.memcmpCrossSpace(nativeAt(nul, 0),
                staticOf((byte) 1, (byte) 2), 3) == 0L);
    check("memcmp-zero-n", MallocOps.memcmpCrossSpace(null, null, 0) == 0L);
  }

  // --- Positive (+): segment fill rows. ---

  private static void segmentRows() {
    NativeSegment seg = segment(16);
    seg.fill(0, 4, (byte) 7);
    check("seg-fill", seg.getByte(2) == 7 && seg.getByte(5) == 0);
  }

  // --- Negative (-): malloc/memmove refusals. ---

  private static void mallocNegativeRows() {
    refusesMsg("neg-malloc-negative", IllegalStateException.class, "negative size",
        () -> MallocOps.malloc(-1));
    refusesMsg("neg-free-nonnative", IllegalStateException.class, "non-native Addr",
        () -> MallocOps.free(Addr.pure(5L)));
    refusesMsg("neg-memmove-huge", IndexOutOfBoundsException.class, "snapshot limit",
        () -> MemMoveOps.move(null, null, 0xFFFFFFFFL));
  }

  // --- Negative (-): narrow CAS refusals. ---

  private static void narrowAddrNegativeRows() {
    NativeSegment seg = segment(16);
    refusesMsg("neg-cas8-null", IllegalStateException.class, "null Addr",
        () -> NarrowAddrCasOps.casWord8(null, 0, 1));
    refusesMsg("neg-cas8-pure", IllegalStateException.class, "NATIVE Addr",
        () -> NarrowAddrCasOps.casWord8(Addr.pure(0L), 0, 1));
    refusesMsg("neg-cas8-span", IndexOutOfBoundsException.class, "lane out of span",
        () -> NarrowAddrCasOps.casWord8(nativeAt(seg, 1000), 0, 1));
    refusesMsg("neg-cas16-unaligned", IndexOutOfBoundsException.class, "2-byte aligned",
        () -> NarrowAddrCasOps.casWord16(nativeAt(seg, 1), 0, 1));
    NativeSegment closed = segment(16);
    Addr closedAddr = nativeAt(closed, 0);
    closed.close();
    refusesMsg("neg-cas8-closed", IllegalStateException.class, "use-after-close",
        () -> NarrowAddrCasOps.casWord8(closedAddr, 0, 1));
    ByteArray a = new ByteArray(8);
    refusesMsg("neg-bacas8-nonarray", IllegalArgumentException.class, "not a ByteArray",
        () -> NarrowByteArrayCasOps.casInt8(new Object(), 0, 0, 1));
    refusesMsg("neg-bacas8-negindex", IndexOutOfBoundsException.class, "size ",
        () -> NarrowByteArrayCasOps.casInt8(a, -1, 0, 1));
    refusesMsg("neg-bacas8-overflow", IndexOutOfBoundsException.class,
        "index*width overflow",
        () -> NarrowByteArrayCasOps.casInt16(a, Long.MAX_VALUE, 0, 1));
    refusesMsg("neg-bacas16-negindex", IndexOutOfBoundsException.class, "size ",
        () -> NarrowByteArrayCasOps.casInt16(a, -1, 0, 1));
    ByteArray frozen = new ByteArray(8).freeze();
    refuses("neg-bacas8-frozen", IllegalStateException.class,
        () -> NarrowByteArrayCasOps.casInt8(frozen, 0, 0, 1));
  }

  // --- Negative (-): pointer-store and offaddr refusals. ---

  private static void pointerStoreNegativeRows() {
    NativeSegment seg = segment(16);
    Addr base = nativeAt(seg, 0);
    refusesMsg("neg-ptrstore-nullbase", IllegalStateException.class,
        "with null base Addr",
        () -> OffAddrPointerOps.writeAddrOffAt(null, 0, Addr.pure(0L)));
    refusesMsg("neg-ptrstore-nullvalue", IllegalStateException.class,
        "with null value Addr",
        () -> OffAddrPointerOps.writeAddrOffAt(base, 0, null));
    refusesMsg("neg-ptrstore-staticvalue", IllegalStateException.class,
        "with a STATIC target Addr",
        () -> OffAddrPointerOps.writeAddrOffAt(base, 0, staticOf((byte) 1)));
    refusesMsg("neg-ptrstore-managed", IllegalStateException.class,
        "with a MANAGED target Addr",
        () -> OffAddrPointerOps.writeAddrOffAt(
            base, 0, Addr.managedAddr(new Object())));
    refusesMsg("neg-ptrstore-overrun", IndexOutOfBoundsException.class,
        "destination cell out of span",
        () -> OffAddrPointerOps.writeAddrOffAt(base, 1000, Addr.pure(1L)));
    refusesMsg("neg-ptrstore-index-overflow", IndexOutOfBoundsException.class,
        "index*width overflow",
        () -> OffAddrPointerOps.writeAddrOff(base, Long.MAX_VALUE, Addr.pure(1L)));
    refusesMsg("neg-offaddr-unaligned", IllegalStateException.class,
        "unaligned byte offset",
        () -> OffAddrPointerOps.readAddrOffAt(base, 1));
  }

  // --- Negative (-): memcmp and segment refusals. ---

  private static void memcmpNegativeRows() {
    NativeSegment good = segment(16);
    NativeSegment shut = segment(16);
    Addr shutAddr = nativeAt(shut, 0);
    shut.close();
    refusesMsg("neg-memcmp-negative", IllegalStateException.class, "negative length",
        () -> MallocOps.memcmpCrossSpace(nativeAt(good, 0), nativeAt(good, 0), -1));
    refusesMsg("neg-memcmp-null", IndexOutOfBoundsException.class, "over NULL",
        () -> MallocOps.memcmpCrossSpace(null, nativeAt(good, 0), 1));
    refusesMsg("neg-memcmp-closed", IllegalStateException.class, "closed segment",
        () -> MallocOps.memcmpCrossSpace(shutAddr, nativeAt(good, 0), 1));
    refusesMsg("neg-memcmp-overrun", IndexOutOfBoundsException.class, "memcmp range [",
        () -> MallocOps.memcmpCrossSpace(nativeAt(good, 0), nativeAt(good, 0), 17));
    refusesMsg("neg-memcmp-raw", IllegalStateException.class, "raw absolute address",
        () -> MallocOps.memcmpCrossSpace(Addr.pure(5L), nativeAt(good, 0), 1));
    refusesMsg("neg-memcmp-managed", IllegalStateException.class, "MANAGED Addr",
        () -> MallocOps.memcmpCrossSpace(
            Addr.managedAddr(new Object()), nativeAt(good, 0), 1));
    refusesMsg("neg-memcmp-carrier", IllegalStateException.class,
        "unsupported carrier",
        () -> MallocOps.memcmpCrossSpace(new Object(), nativeAt(good, 0), 1));
    ByteArray small = new ByteArray(4);
    ByteArray big = new ByteArray(8);
    refusesMsg("neg-memcmp-bytearray-overrun", IndexOutOfBoundsException.class,
        "over ByteArray span",
        () -> MallocOps.memcmpCrossSpace(small, big, 5));
  }

  private static void segmentNegativeRows() {
    NativeSegment seg = segment(16);
    refusesMsg("neg-seg-fill-overrun", IndexOutOfBoundsException.class, "fill ",
        () -> seg.fill(1000, 8, (byte) 1));
    NativeSegment shut = segment(16);
    shut.close();
    refusesMsg("neg-seg-use-after-close", IllegalStateException.class,
        "use-after-close", () -> shut.getByte(0));
    refusesMsg("neg-seg-negative-bytes", IllegalArgumentException.class,
        "native segment bytes ", () -> segment(-1));
  }

  private static void run() throws Exception {
    sizeOracle();
    String saved = System.getProperty("ghcjvm.allowUserFfi");
    System.setProperty("ghcjvm.allowUserFfi", "false");
    try {
      mallocRows();
      memmoveRows();
      narrowAddrRows();
      narrowByteArrayRows();
      pointerStoreRows();
      memcmpRows();
      segmentRows();
      mallocNegativeRows();
      narrowAddrNegativeRows();
      pointerStoreNegativeRows();
      memcmpNegativeRows();
      segmentNegativeRows();
    } finally {
      if (saved == null) {
        System.clearProperty("ghcjvm.allowUserFfi");
      } else {
        System.setProperty("ghcjvm.allowUserFfi", saved);
      }
    }
    System.out.println("b3-nativeffi checks done passed=" + passed);
    if (!FAILURES.isEmpty()) {
      System.out.println("FAILURES: " + FAILURES);
      System.exit(1);
    }
  }

  public static void main(String[] args) throws Exception {
    run();
  }
}
