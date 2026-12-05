// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.io.InputStream;
import java.lang.classfile.ClassFile;
import java.lang.classfile.ClassModel;
import java.lang.classfile.CodeElement;
import java.lang.classfile.CodeModel;
import java.lang.classfile.Instruction;
import java.lang.classfile.MethodModel;
import java.lang.classfile.Opcode;
import java.lang.classfile.attribute.CodeAttribute;
import java.lang.management.ManagementFactory;
import java.lang.reflect.Method;
import java.lang.reflect.Modifier;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.List;
import java.util.Map;

/**
 * P0 slice {@code perf-rts-bytestring-apstack-b3} (Goal 0005 {@code
 * perf-parity-100pct}): 100% general-purpose RTS-side fast-path, bytecode-budget
 * and allocation improvements for the ByteString index/pack lanes, the
 * bytearray-pointer trusted-cell lane, and the ApStack/ApplyFrame/allocation-counter
 * dispatch lanes (no benchmark, module, symbol or constant special-casing; no new
 * flags).
 *
 * <p>Production deltas under test (all pure code motion: same guard order, same
 * VarHandle/span discipline, same exception types and messages, same allocation
 * totals):
 *
 * <ul>
 *   <li>{@link ByteArrayPointerOps}: the five hot-path refusal concatenations
 *       (null/foreign carriers, index-width overflow, unaligned element cells
 *       and byte offsets) move to cold builders, so every hot entry carries
 *       zero {@code invokedynamic} string concats.</li>
 *   <li>{@link ByteStringOps}: the negative-index pre-check fuses into the
 *       single range check (carrier validation is effect-free, so the fused
 *       verdict is identical with one fewer branch).</li>
 *   <li>{@link ByteStringPackOps}: the staging loop uses one fused limit
 *       (the counted shape guarantees {@code demand <= MAX_PACK} against a
 *       {@code MAX_PACK + 1} buffer) and the publish transfer reuses one
 *       cached per-thread heap-segment view instead of building a view per
 *       pack (zero view allocation, byte-identical output).</li>
 * </ul>
 *
 * <p>No production delta is claimed for {@link ApStack}, {@link ApStackValOps},
 * {@link ApplyFrame}, {@link AllocationCharge} or {@link AllocationCounterOps}:
 * their B3 shapes (cold-outlined refusal builders, single accounting funnel,
 * nursery-buffering fast paths) already land in sibling slices and are pinned
 * here by budget and behavior legs only.
 *
 * <p>Covers the mandatory INV-QUAL-007 {@code +} / {@code -} / regression test triad
 * in one file:
 *
 * <ul>
 *   <li>regression: the {@code b3-refl-*} legs pin the new cold seams, the
 *       fused guards and the cached view (absent pre-slice), plus the 325B
 *       budget at the bytecode level.</li>
 *   <li>positive (+): pointer roundtrips (native/pure/null, end-exact),
 *       index fast path (boxed/unpacked, boundary-exact), pack fast path
 *       (counted/uncounted, boxed/unpacked, 0..512B, stale-safe reuse),
 *       ApStack enter + value dispatch, ApplyFrame descriptors, allocation
 *       charge totals (atomic + buffered), warm timing cycles.</li>
 *   <li>negative (-): malformed carriers, null values, unaligned offsets,
 *       width overflow, unregistered/stale words, thunk/negative/over-range
 *       index and pack inputs, ApStack value faults, null fibers, negative
 *       sizes and unresolvable carriers — all fail closed deterministically
 *       with the exact historical diagnostics.</li>
 * </ul>
 *
 * <p>Run in default JIT mode and additionally under {@code -Xint -Xverify:all},
 * {@code -XX:TieredStopAtLevel=1} and {@code -XX:+UseCompactObjectHeaders}; every leg
 * is mode-aware and each tally line must match in all four modes. The pointer
 * legs are additionally {@code allowUserFfi}-aware (see {@code ALLOW_USER_FFI}):
 * the pure-mode tally pins the strict F-A2 contract verbatim, while the
 * {@code -Dghcjvm.allowUserFfi=true} tally pins the D-134 raw-word contract.
 */
public final class PerfRtsByteStringApStackB3Check {
  private PerfRtsByteStringApStackB3Check() {}

  private static int checks;
  private static final List<String> FAILURES = new ArrayList<>();

  private static void check(String name, boolean ok) {
    check(name, ok, "");
  }

  private static void check(String name, boolean ok, String reason) {
    if (!ok) {
      FAILURES.add(name + (reason.isEmpty() ? "" : ": " + reason));
      System.out.println("FAIL " + name + (reason.isEmpty() ? "" : " " + reason));
      return;
    }
    checks++;
    System.out.println("ok " + name);
  }

  /** True under the interpreter or C1-only tiers (looser timing bounds, no escape analysis). */
  private static final boolean LOW_TIER = isLowTier();

  /**
   * D-134 raw-word lane: with {@code -Dghcjvm.allowUserFfi=true} the {@code
   * indexWord8ArrayAsAddr#}/{@code readWord8ArrayAsAddr#} entries (and the
   * table-miss arm of the element load) intentionally delegate to the raw-word
   * lane ({@code Addr.pure(ByteArrayOps.asInt64(...))}) instead of the strict
   * F-A2 element discipline. The B3 pointer legs below are mode-aware: the
   * {@code false} branch keeps every strict F-A2 check verbatim, while the
   * {@code true} branch verifies the raw-word contract (PURE profile plus the
   * raw int64 word, unaligned reads succeed, null/foreign carriers and OOB
   * still refuse closed). Same {@code Boolean.getBoolean} read as the
   * production gate; no new flag.
   */
  private static final boolean ALLOW_USER_FFI = Boolean.getBoolean("ghcjvm.allowUserFfi");

  private static boolean isLowTier() {
    try {
      for (String arg : ManagementFactory.getRuntimeMXBean().getInputArguments()) {
        if (arg.contains("-Xint") || arg.contains("TieredStopAtLevel=1")) {
          return true;
        }
      }
    } catch (Throwable t) {
      // Fall through to the JIT assumption.
    }
    return false;
  }

  private static final com.sun.management.ThreadMXBean THREAD_MX =
      (com.sun.management.ThreadMXBean) ManagementFactory.getThreadMXBean();

  private static long allocatedBytes() {
    return THREAD_MX.getThreadAllocatedBytes(Thread.currentThread().threadId());
  }

  // ------------------------------------------------- bytecode-shape helpers

  /** Class-file resource for a top-level class (all swept classes are top-level). */
  private static String resourceName(Class<?> cls) {
    String name = cls.getName();
    return name.substring(name.lastIndexOf('.') + 1) + ".class";
  }

  /** Instruction-byte size of every declared method in one class, keyed by descriptor. */
  private static Map<String, Integer> codeSizes(Class<?> cls) throws Exception {
    String resource = resourceName(cls);
    byte[] bytes;
    try (InputStream in = cls.getResourceAsStream(resource)) {
      if (in == null) {
        throw new IllegalStateException(cls.getSimpleName() + ".class bytes unavailable");
      }
      bytes = in.readAllBytes();
    }
    Map<String, Integer> out = new HashMap<>();
    for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
      if (m.code().isEmpty() || !(m.code().get() instanceof CodeAttribute attr)) {
        continue;
      }
      int n = 0;
      for (CodeElement e : attr.elementStream().toList()) {
        if (e instanceof Instruction i) {
          n += i.sizeInBytes();
        }
      }
      out.put(m.methodName().stringValue() + " " + m.methodType().stringValue(), n);
    }
    return out;
  }

  /** Count {@code invokedynamic} in one method body (real compiled .class bytes). */
  private static int countIndy(Class<?> cls, String method) throws Exception {
    String resource = resourceName(cls);
    byte[] bytes;
    try (InputStream in = cls.getResourceAsStream(resource)) {
      if (in == null) {
        throw new IllegalStateException(cls.getSimpleName() + ".class bytes unavailable");
      }
      bytes = in.readAllBytes();
    }
    for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
      if (!m.methodName().stringValue().equals(method)) {
        continue;
      }
      if (m.code().isEmpty() || !(m.code().get() instanceof CodeAttribute attr)) {
        throw new IllegalStateException(method + " has no Code attribute");
      }
      CodeModel code = attr;
      int n = 0;
      for (CodeElement e : code.elementStream().toList()) {
        if (e instanceof Instruction i && i.opcode() == Opcode.INVOKEDYNAMIC) {
          n++;
        }
      }
      return n;
    }
    throw new IllegalStateException(method + " not found in " + cls.getSimpleName());
  }

  private static void pinSize(Map<String, Integer> sizes, String leg, String desc, int bound) {
    Integer got = sizes.get(desc);
    boolean ok = got != null && got <= bound;
    check(leg, ok, "code=" + got + " bound=" + bound);
    if (ok) {
      System.out.println("ok " + leg + "=" + got);
      checks++;
    }
  }

  /** True when {@code cls} declares a private static {@code name(params)}. */
  private static boolean hasPrivateStatic(Class<?> cls, String name, Class<?>... params) {
    try {
      Method m = cls.getDeclaredMethod(name, params);
      return Modifier.isPrivate(m.getModifiers()) && Modifier.isStatic(m.getModifiers());
    } catch (NoSuchMethodException e) {
      return false;
    }
  }

  /** Invoke a private static cold builder that returns its refusal (never throws). */
  private static Throwable invokeSeam(Class<?> cls, String name, Class<?>[] params, Object[] args)
      throws Exception {
    Method m = cls.getDeclaredMethod(name, params);
    m.setAccessible(true);
    Object out = m.invoke(null, args);
    if (!(out instanceof Throwable t)) {
      throw new IllegalStateException(name + " did not return a Throwable");
    }
    return t;
  }

  /** Assert a public entry throws exactly {@code type} with exactly {@code message}. */
  private static void expectRefusal(String leg, ThrowingRunnable entry,
      Class<? extends Throwable> type, String message) {
    try {
      entry.run();
    } catch (Throwable t) {
      check(leg + "-type", type.isInstance(t),
          "got " + t.getClass().getName() + ": " + t.getMessage());
      check(leg + "-message", message.equals(t.getMessage()),
          "got [" + t.getMessage() + "] want [" + message + "]");
      return;
    }
    check(leg + "-type", false, "admitted, want " + type.getSimpleName());
    check(leg + "-message", false, "admitted, want [" + message + "]");
  }

  private interface ThrowingRunnable {
    void run() throws Throwable;
  }

  /**
   * Read a source file relative to the process working directory (best
   * effort; absent file fails). The harness runs with the repository root
   * as the working directory.
   */
  private static String readSource(String rel) {
    try {
      java.io.File f = new java.io.File(rel);
      if (!f.isFile()) {
        return null;
      }
      return java.nio.file.Files.readString(f.toPath());
    } catch (Exception e) {
      return null;
    }
  }

  // ------------------------------------------------- regression: new seams

  private static void regressionSeams() {
    check("b3-refl-ptr-seams",
        hasPrivateStatic(ByteArrayPointerOps.class, "failIndexWidthOverflow", long.class)
            && hasPrivateStatic(ByteArrayPointerOps.class, "refuseUnalignedCell", String.class,
                long.class)
            && hasPrivateStatic(ByteArrayPointerOps.class, "refuseUnalignedByteOffset", String.class,
                long.class)
            && hasPrivateStatic(ByteArrayPointerOps.class, "refuseNullCarrier", String.class)
            && hasPrivateStatic(ByteArrayPointerOps.class, "failNotByteArray", Object.class));
    String ptr = readSource("jvm/rts/src/ghcjvm/rts/ByteArrayPointerOps.java");
    check("b3-refl-ptr-delegation",
        ptr != null
            && ptr.contains("throw failIndexWidthOverflow(index);")
            && ptr.contains("throw refuseUnalignedCell(op, at);")
            && ptr.contains("throw refuseUnalignedByteOffset(op, byteOffset);")
            && ptr.contains("throw refuseNullCarrier(op);")
            && ptr.contains("throw failNotByteArray(carrier);")
            && !ptr.contains("\"REFUSED: \" + op + \" with null carrier\" + \"")
            && !ptr.contains("throw new IllegalStateException(\n"
                + "          \"REFUSED: \" + op + \" with null carrier\");"));
    String bs = readSource("jvm/rts/src/ghcjvm/rts/ByteStringOps.java");
    check("b3-refl-bs-fused",
        bs != null
            && bs.contains("if (i < 0 || i >= n) {")
            && !bs.contains("if (n < 0 || i >= n) {")
            && !bs.contains("if (i < 0) {"));
    String pack = readSource("jvm/rts/src/ghcjvm/rts/ByteStringPackOps.java");
    check("b3-refl-pack-fused",
        pack != null
            && pack.contains("int limit = demand >= 0 ? demand : buf.length;")
            && pack.contains("if (i >= limit) {")
            && !pack.contains("if (i >= buf.length || (demand >= 0 && i >= demand)) {"));
    check("b3-refl-pack-view",
        pack != null
            && pack.contains("STAGE_VIEW")
            && pack.contains("MemorySegment.ofArray(STAGE.get())")
            && !pack.contains("MemorySegment.ofArray(staged)")
            && pack.contains("private static void publishPacked(\n"
                + "      Fiber f,\n"
                + "      int n,"));
    check("b3-refl-note",
        ptr != null && ptr.contains("Note [B3 RTS ByteString-ApStack Inline Budget]")
            && bs != null && bs.contains("See Note [B3 RTS ByteString-ApStack Inline Budget]")
            && pack != null && pack.contains("See Note [B3 RTS ByteString-ApStack Inline Budget]"));
  }

  // ------------------------------------------------- code shape: budgets

  private static void codeBudgets() throws Exception {
    Map<String, Integer> ptr = codeSizes(ByteArrayPointerOps.class);
    pinSize(ptr, "b3-code-ptr-elementload",
        "elementLoad (Ljava/lang/Object;JLjava/lang/String;Z)Lghcjvm/rts/Addr;", 325);
    pinSize(ptr, "b3-code-ptr-indexaddr",
        "indexAddrArray (Ljava/lang/Object;J)Lghcjvm/rts/Addr;", 325);
    pinSize(ptr, "b3-code-ptr-readat",
        "readAt (Lghcjvm/rts/Addr;JLjava/lang/String;)Lghcjvm/rts/Addr;", 325);
    int ptrMax = 0;
    for (int n : ptr.values()) {
      ptrMax = Math.max(ptrMax, n);
    }
    check("b3-code-ptr-budget-all", ptrMax <= 325, "maxhot=" + ptrMax);
    boolean ptrIndy = false;
    for (String m : new String[] {"elementLoad", "indexAddrArray", "readAddrArray",
        "writeAddrArray", "indexWord8ArrayAsAddr", "readWord8ArrayAsAddr",
        "writeWord8ArrayAsAddr", "readAt", "immutableBase", "mutableBase", "asBA"}) {
      if (countIndy(ByteArrayPointerOps.class, m) != 0) {
        ptrIndy = true;
      }
    }
    check("b3-code-ptr-hot-indy", !ptrIndy);

    Map<String, Integer> bs = codeSizes(ByteStringOps.class);
    pinSize(bs, "b3-code-bs-tryindex",
        "tryIndexByte (Lghcjvm/rts/Fiber;Ljava/lang/Object;Ljava/lang/Object;"
            + "Lghcjvm/rts/Info;Lghcjvm/rts/Info;Lghcjvm/rts/Info;Z)I",
        325);
    check("b3-code-bs-hot-indy", countIndy(ByteStringOps.class, "tryIndexByte") == 0);

    Map<String, Integer> pack = codeSizes(ByteStringPackOps.class);
    pinSize(pack, "b3-code-pack-trypack",
        "tryPackShort (Lghcjvm/rts/Fiber;Ljava/lang/Object;Ljava/lang/Object;"
            + "Lghcjvm/rts/Info;Lghcjvm/rts/Info;Ljava/lang/Object;"
            + "Lghcjvm/rts/Info;Lghcjvm/rts/Info;Lghcjvm/rts/Info;"
            + "Lghcjvm/rts/Info;Z)I",
        325);
    pinSize(pack, "b3-code-pack-stage",
        "stageSpine (Ljava/lang/Object;Lghcjvm/rts/Info;Lghcjvm/rts/Info;"
            + "Ljava/lang/Object;Lghcjvm/rts/Info;[BI)I",
        325);
    boolean packIndy = false;
    for (String m : new String[] {"tryPackShort", "packUncounted", "packCounted",
        "stageSpine", "publishPacked"}) {
      if (countIndy(ByteStringPackOps.class, m) != 0) {
        packIndy = true;
      }
    }
    check("b3-code-pack-hot-indy", !packIndy);

    int retainedMax = 0;
    for (Class<?> cls : new Class<?>[] {ApStack.class, ApStackValOps.class, ApplyFrame.class,
        AllocationCharge.class, AllocationCounterOps.class}) {
      for (int n : codeSizes(cls).values()) {
        retainedMax = Math.max(retainedMax, n);
      }
    }
    Class<?> enter = Class.forName("ghcjvm.rts.ApStack$Enter");
    Class<?> snaps = Class.forName("ghcjvm.rts.ApStack$FrameSnap");
    for (Class<?> cls : new Class<?>[] {enter, snaps}) {
      for (int n : codeSizes(cls).values()) {
        retainedMax = Math.max(retainedMax, n);
      }
    }
    check("b3-code-retained-budget-all", retainedMax <= 325, "maxhot=" + retainedMax);
    System.out.println("ok b3-code-retained-maxhot=" + retainedMax);
    checks++;
    check("b3-code-apval-hot-indy", countIndy(ApStackValOps.class, "get") == 0
        && countIndy(ApStackValOps.class, "probeFrame") == 0);
  }

  // ------------------------------------------------- fixtures

  private static Fiber fiber() {
    return new Fiber(100000, 100000, false);
  }

  private static Info consInfo() {
    return Info.constructor(
        "GHC.Internal.Types.:", 2, new byte[] {Abi.REP_REF, Abi.REP_REF});
  }

  private static Info nilInfo() {
    return Info.constructor("GHC.Internal.Types.[]", 1, new byte[0]);
  }

  private static Info w8Info() {
    return Info.constructor("GHC.Word.W8#", 1, new byte[] {Abi.REP_WORD});
  }

  private static Info intInfo() {
    return Info.constructor("GHC.Types.I#", 1, new byte[] {Abi.REP_WORD});
  }

  private static Info bsInfo() {
    return Info.constructor(
        "Data.ByteString.Internal.Type.BS",
        1,
        new byte[] {Abi.REP_REF, Abi.REP_WORD});
  }

  private static Info fptrInfo() {
    return Info.constructor(
        "GHC.ForeignPtr.ForeignPtr", 1, new byte[] {Abi.REP_REF, Abi.REP_REF});
  }

  private static Info plainInfo() {
    return Info.constructor("GHC.ForeignPtr.PlainPtr", 1, new byte[] {Abi.REP_REF});
  }

  private static byte[] pattern(int n, int seed) {
    byte[] out = new byte[n];
    for (int i = 0; i < n; i++) {
      out[i] = (byte) ((i * 31 + seed) % 251);
    }
    return out;
  }

  /** Boxed-layout {@code BS} over a pinned copy of {@code bytes}. */
  private static Object boxedBs(Info bs, Info fp, byte[] bytes) {
    ByteArray arr = ByteArrayOps.newPinnedByteArray(bytes.length);
    for (int i = 0; i < bytes.length; i++) {
      arr.writeInt8(i, bytes[i]);
    }
    Addr contents = ByteArrayOps.mutableByteArrayContents(arr);
    Con plain = Con.make(plainInfo(), null, new Object[] {arr});
    Con fptr = Con.make(fp, null, new Object[] {contents, plain});
    return Con.make(bs, new long[] {bytes.length}, new Object[] {fptr});
  }

  /** Unpacked-layout {@code BS} over a pinned copy of {@code bytes}. */
  private static Object unpackedBs(Info bs, byte[] bytes) {
    ByteArray arr = ByteArrayOps.newPinnedByteArray(bytes.length);
    for (int i = 0; i < bytes.length; i++) {
      arr.writeInt8(i, bytes[i]);
    }
    Addr contents = ByteArrayOps.mutableByteArrayContents(arr);
    Con plain = Con.make(plainInfo(), null, new Object[] {arr});
    return Con.make(bs, new long[] {bytes.length}, new Object[] {contents, plain});
  }

  /** Evaluated {@code [Word8]} spine over {@code nil}, right-to-left. */
  private static Object byteSpine(Info cons, Info w8, Object nil, byte[] bytes) {
    Object acc = nil;
    for (int i = bytes.length - 1; i >= 0; i--) {
      acc = new Con.R2(cons, new Con.W1(w8, bytes[i] & 0xFFL), acc);
    }
    return acc;
  }

  private static byte[] packedBytes(Object bsVal, Info bsI, Info fpI, boolean unpacked) {
    if (!(bsVal instanceof Con c) || c.info != bsI) {
      return null;
    }
    int n = (int) c.word(0);
    Addr contents;
    if (unpacked) {
      if (!(c.ref(0) instanceof Addr a)) {
        return null;
      }
      contents = a;
    } else {
      if (!(c.ref(0) instanceof Con fp) || fp.info != fpI) {
        return null;
      }
      if (!(fp.ref(0) instanceof Addr a)) {
        return null;
      }
      contents = a;
    }
    byte[] out = new byte[n];
    for (int i = 0; i < n; i++) {
      out[i] = contents.readInt8Off(i);
    }
    return out;
  }

  /** Never-entered thunk code: entering it fails the run. */
  private static final class NeverRun extends Code {
    private final Info self = Info.thunk(this, 0, "b3-neverrun");

    @Override
    public int run(int label, Fiber f) {
      throw new AssertionError("thunk entered");
    }

    @Override
    public Info info(int label) {
      throw new AssertionError("thunk info read");
    }
  }

  private static Thunk unevaluatedThunk() {
    return new Thunk(new NeverRun().self);
  }

  // ------------------------------------------------- positive: pointer lane

  /** Write the raw word first, then release-publish the single-cell table (F-A2 order). */
  private static void install(NativeSegment src, long cell,
      NativeSegment target, long targetOff) {
    src.setLong(cell, target.baseAddress() + targetOff);
    Addr.installPointerCells(src, Map.of(cell, new Addr.PointerTarget(target, targetOff)));
  }

  private static void ptrPositive() {
    try (NativeSegment target = new NativeSegment(16)) {
      ByteArray carrier = new ByteArray(32, true);
      ByteArrayPointerOps.writeAddrArray(carrier, 1, target.addr(4));
      NativeSegment src = (NativeSegment) carrier.mutableContents().owner;
      install(src, 8L, target, 4);
      Addr got = ByteArrayPointerOps.readAddrArray(carrier, 1);
      check("b3-pos-ptr-elem-roundtrip",
          got.profile() == Addr.Profile.NATIVE && got.token == 4 && got.owner == target);
      Addr viaAt = ByteArrayPointerOps.readWord8ArrayAsAddr(carrier, 8);
      if (!ALLOW_USER_FFI) {
        check("b3-pos-ptr-at-roundtrip",
            viaAt.profile() == Addr.Profile.NATIVE && viaAt.token == 4 && viaAt.owner == target);
      } else {
        // D-134: the raw-word lane returns the stored machine word as PURE.
        long raw = ByteArrayOps.asInt64(carrier, 8);
        check("b3-pos-ptr-at-roundtrip",
            viaAt.profile() == Addr.Profile.PURE && viaAt.token == raw,
            "profile=" + viaAt.profile() + " token=" + viaAt.token + " raw=" + raw);
        Addr viaIdx = ByteArrayPointerOps.indexWord8ArrayAsAddr(carrier, 8);
        check("b3-ffi-raw-index-pure",
            viaIdx.profile() == Addr.Profile.PURE && viaIdx.token == raw,
            "profile=" + viaIdx.profile() + " token=" + viaIdx.token + " raw=" + raw);
      }
      ByteArrayPointerOps.writeAddrArray(carrier, 2, Addr.nullAddr());
      check("b3-pos-ptr-null-elem",
          ByteArrayPointerOps.readAddrArray(carrier, 2).eq(Addr.nullAddr()));
      ByteArrayPointerOps.writeWord8ArrayAsAddr(carrier, 0, Addr.nullAddr());
      check("b3-pos-ptr-null-at",
          ByteArrayPointerOps.readWord8ArrayAsAddr(carrier, 0).eq(Addr.nullAddr()));
      ByteArray frozen = new ByteArray(8, true).freeze();
      NativeSegment fsrc = (NativeSegment) frozen.immutableContents().owner;
      fsrc.setLong(0, target.baseAddress() + 8);
      Addr.installPointerCells(fsrc, Map.of(0L, new Addr.PointerTarget(target, 8)));
      Addr end = ByteArrayPointerOps.indexAddrArray(frozen, 0);
      check("b3-pos-ptr-end-exact", end.token == 8);
      check("b3-pos-ptr-index-frozen",
          ByteArrayPointerOps.indexAddrArray(frozen, 0).token == 8);
    }
  }

  // ------------------------------------------------- positive: index lane

  private static void indexPositive() {
    Info bs = bsInfo();
    Info fp = fptrInfo();
    Info w8 = w8Info();
    byte[] bytes = pattern(65, 3);
    for (boolean unpacked : new boolean[] {false, true}) {
      Object bsVal = unpacked ? unpackedBs(bs, bytes) : boxedBs(bs, fp, bytes);
      for (int i : new int[] {0, 1, 63, 64}) {
        Fiber f = fiber();
        Object before = f.r[0];
        int st = ByteStringOps.tryIndexByte(
            f, bsVal, new Con.W1(intInfo(), i), bs, fp, w8, unpacked);
        Object got = f.r[0];
        check("b3-pos-index-" + i + (unpacked ? "x" : "b"),
            st == ByteStringOps.DONE
                && got instanceof Con.W1 w && w.w0 == (bytes[i] & 0xFFL)
                && f.r[0] != before);
      }
      Fiber g = fiber();
      int st = ByteStringOps.tryIndexByte(
          g, bsVal, new Con.W1(intInfo(), 64), bs, fp, w8, unpacked);
      check("b3-pos-index-boundary" + (unpacked ? "x" : "b"),
          st == ByteStringOps.DONE && g.r[0] instanceof Con.W1 w && w.w0 == (bytes[64] & 0xFFL));
    }
  }

  // ------------------------------------------------- positive: pack lane

  private static void packPositive() {
    Info cons = consInfo();
    Info nilI = nilInfo();
    Info w8 = w8Info();
    Info bs = bsInfo();
    Info fp = fptrInfo();
    Info pl = plainInfo();
    Object nil = new Con.C0(nilI);
    byte[][] shapes = new byte[][] {new byte[0], new byte[] {9}, new byte[] {3, 1, 2},
        pattern(64, 5), pattern(511, 6), pattern(512, 7)};
    for (byte[] want : shapes) {
      for (boolean counted : new boolean[] {true, false}) {
        for (boolean unpacked : new boolean[] {true, false}) {
          Fiber f = fiber();
          Object spine = byteSpine(cons, w8, nil, want);
          Object lenBox = counted ? new Con.W1(intInfo(), want.length) : null;
          int st = ByteStringPackOps.tryPackShort(
              f, spine, lenBox, cons, nilI, nil, w8, bs, fp, pl, unpacked);
          byte[] got = st == ByteStringPackOps.DONE
              ? packedBytes(f.r[0], bs, fp, unpacked) : null;
          check("b3-pos-pack-" + want.length + (counted ? "c" : "u")
              + (unpacked ? "x" : "b"),
              st == ByteStringPackOps.DONE && java.util.Arrays.equals(got, want));
        }
      }
    }
    // The cached per-thread view is stable across packs on this thread.
    try {
      java.lang.reflect.Field view = ByteStringPackOps.class.getDeclaredField("STAGE_VIEW");
      view.setAccessible(true);
      Object tl = view.get(null);
      Object first = ((ThreadLocal<?>) tl).get();
      Fiber f = fiber();
      int st = ByteStringPackOps.tryPackShort(f,
          byteSpine(cons, w8, nil, pattern(32, 1)), null, cons, nilI, nil, w8, bs, fp, pl, false);
      Object second = ((ThreadLocal<?>) tl).get();
      check("b3-pos-pack-view-stable", st == ByteStringPackOps.DONE && first == second
          && first instanceof java.lang.foreign.MemorySegment);
    } catch (Exception e) {
      check("b3-pos-pack-view-stable", false, String.valueOf(e));
    }
    // Stale-byte safety: an over-cap decline leaves no observable residue;
    // the next pack answers exactly.
    Fiber fo = fiber();
    int so = ByteStringPackOps.tryPackShort(fo,
        byteSpine(cons, w8, nil, pattern(513, 9)), null, cons, nilI, nil, w8, bs, fp, pl, false);
    Fiber f2 = fiber();
    byte[] want = pattern(200, 8);
    int s2 = ByteStringPackOps.tryPackShort(f2,
        byteSpine(cons, w8, nil, want), null, cons, nilI, nil, w8, bs, fp, pl, false);
    byte[] g2 = s2 == ByteStringPackOps.DONE ? packedBytes(f2.r[0], bs, fp, false) : null;
    check("b3-pos-pack-stale-safe", so == ByteStringPackOps.NO_PROGRESS
        && s2 == ByteStringPackOps.DONE && java.util.Arrays.equals(g2, want));
  }

  // ------------------------------------------------- positive: apstack lanes

  /** One hand-built frame: header + one word lane + one lifted ref. */
  private static ApStack oneFrame(Con payload) {
    Info info = Info.constructor("B3.ApFrame", 1, new byte[] {Abi.REP_REF});
    ApStack.FrameSnap snap =
        ApStack.FrameSnap.adopt(info, new long[] {7L}, new Object[] {payload});
    return new ApStack(List.of(snap));
  }

  private static void apStackPositive() {
    Info box = Info.constructor("B3.IntBox", 1, new byte[] {Abi.REP_INT});
    Con payload = Con.make(box, new long[] {0xB3L}, new Object[0]);
    ApStack ap = oneFrame(payload);
    check("b3-pos-ap-frame-count", ap.frameCount() == 1);
    check("b3-pos-ap-words-restore", ap.wordsToRestore() == 1);
    check("b3-pos-ap-refs-restore", ap.refsToRestore() == 2);
    Fiber f = fiber();
    f.pushInfo(Stop.frame(0, 0));
    check("b3-pos-ap-enter", ap.entry().code.run(0, f) == Abi.RETURN && ap.isEntered());
    // Miss arm: a non-ApStack input echoes identically, offset never read.
    Fiber m = fiber();
    Object input = new Object();
    check("b3-pos-apval-miss",
        ApStackValOps.get(m, input, 999L) == Abi.RETURN && m.w[0] == 0 && m.r[0] == input);
    // Hit arm: slot 2 of a fresh single frame is the lifted ref (1 header + 1 word + ref).
    ApStack fresh = oneFrame(payload);
    Fiber h = fiber();
    check("b3-pos-apval-hit",
        ApStackValOps.get(h, fresh, 2L) == Abi.RETURN && h.w[0] == 1 && h.r[0] == payload);
    // Entered capture echoes like a miss.
    Fiber e = fiber();
    check("b3-pos-apval-entered-miss",
        ApStackValOps.get(e, ap, 2L) == Abi.RETURN && e.w[0] == 0 && e.r[0] == ap);
  }

  private static void applyFramePositive() {
    check("b3-pos-frame-word-desc", ApplyFrame.word().name.equals("<apply/w>"));
    check("b3-pos-frame-ref-desc", ApplyFrame.ref().name.equals("<apply/r>"));
    check("b3-pos-frame-void-desc", ApplyFrame.voidFrame().name.equals("<apply/v>"));
    check("b3-pos-frame-distinct",
        ApplyFrame.word() != ApplyFrame.ref() && ApplyFrame.ref() != ApplyFrame.voidFrame());
  }

  // ------------------------------------------------- positive: allocation lanes

  private static void allocPositive() {
    check("b3-pos-formula-0", AllocationCharge.newByteArrayBytes(0) == 16L);
    check("b3-pos-formula-8", AllocationCharge.newByteArrayBytes(8) == 24L);
    check("b3-pos-formula-9", AllocationCharge.newByteArrayBytes(9) == 32L);
    Fiber f = fiber();
    AllocationCounterOps.setCurrent(f, 0L);
    AllocationCharge.chargeAfterSuccess(f, 24L);
    check("b3-pos-charge-atomic", AllocationCounterOps.readCurrent(f) == -24L);
    Fiber b = fiber();
    AllocationCounterOps.setCurrent(b, 0L);
    b.nurseryBufferingActive = true;
    b.singleUnboundedSnap = true;
    AllocationCharge.chargeAfterSuccess(b, 24L);
    check("b3-pos-charge-buffered",
        b.unchargedAllocBytes == 24L && AllocationCounterOps.readCurrent(b) == -24L);
    AllocationCounterOps.flushBuffered(b);
    check("b3-pos-charge-flushed",
        b.unchargedAllocBytes == 0L && AllocationCounterOps.readCurrent(b) == -24L);
    ByteArray arr = AllocationCharge.newByteArrayCharged(f, 8);
    check("b3-pos-wrapper-len", arr.length() == 8);
    check("b3-pos-wrapper-charge", AllocationCounterOps.readCurrent(f) == -(24L + 24L));
  }

  // ------------------------------------------------- negative: refusal lanes

  private static void ptrNegative() throws Exception {
    ByteArray carrier = new ByteArray(32, true);
    expectRefusal("b3-neg-ptr-null-carrier",
        () -> ByteArrayPointerOps.indexAddrArray(null, 0),
        IllegalStateException.class, "REFUSED: indexAddrArray# with null carrier");
    expectRefusal("b3-neg-ptr-foreign",
        () -> ByteArrayPointerOps.indexAddrArray("nope", 0),
        IllegalArgumentException.class, "not a ByteArray: nope");
    expectRefusal("b3-neg-ptr-null-value",
        () -> ByteArrayPointerOps.writeAddrArray(carrier, 0, null),
        IllegalStateException.class, "REFUSED: writeAddrArray# with null value Addr");
    if (!ALLOW_USER_FFI) {
      expectRefusal("b3-neg-ptr-unaligned-at",
          () -> ByteArrayPointerOps.readWord8ArrayAsAddr(carrier, 1),
          IllegalStateException.class,
          "REFUSED: readWord8ArrayAsAddr# at unaligned byte offset 1"
              + " (F-A2 element discipline addresses 8-byte cells;"
              + " no silent unaligned pointer reinterpretation)");
    } else {
      // D-134: unaligned byte offsets read the raw 64-bit word as PURE on
      // both the read and the index entry (same leg names, raw-word meaning).
      ByteArray rawCarrier = new ByteArray(32, true);
      ByteArrayOps.writeAsInt64(rawCarrier, 1, 0x12345678L);
      Addr got = ByteArrayPointerOps.readWord8ArrayAsAddr(rawCarrier, 1);
      check("b3-neg-ptr-unaligned-at-type",
          got.profile() == Addr.Profile.PURE && got.token == 0x12345678L,
          "profile=" + got.profile() + " token=" + got.token);
      Addr gotIdx = ByteArrayPointerOps.indexWord8ArrayAsAddr(rawCarrier, 1);
      check("b3-neg-ptr-unaligned-at-message",
          gotIdx.profile() == Addr.Profile.PURE && gotIdx.token == 0x12345678L,
          "profile=" + gotIdx.profile() + " token=" + gotIdx.token);
      // The raw lane still refuses closed: null/foreign carriers and OOB.
      expectRefusal("b3-ffi-raw-null-carrier",
          () -> ByteArrayPointerOps.readWord8ArrayAsAddr(null, 0),
          IllegalArgumentException.class, "not a ByteArray: null");
      expectRefusal("b3-ffi-raw-foreign",
          () -> ByteArrayPointerOps.indexWord8ArrayAsAddr("nope", 0),
          IllegalArgumentException.class, "not a ByteArray: nope");
      expectRefusal("b3-ffi-raw-oob",
          () -> ByteArrayPointerOps.readWord8ArrayAsAddr(rawCarrier, 1000),
          IndexOutOfBoundsException.class, "1000+8 of 32");
    }
    expectRefusal("b3-neg-ptr-overflow",
        () -> ByteArrayPointerOps.readAddrArray(carrier, Long.MAX_VALUE),
        IndexOutOfBoundsException.class, "index*width overflow: 9223372036854775807*8");
    // A nonzero word with no registration refuses (a stored zero maps to null).
    ByteArrayPointerOps.writeAddrArray(carrier, 1, Addr.pure(0x1234L));
    if (!ALLOW_USER_FFI) {
      try {
        ByteArrayPointerOps.readAddrArray(carrier, 1);
        check("b3-neg-ptr-unregistered-type", false, "admitted");
        check("b3-neg-ptr-unregistered-message", false, "admitted");
      } catch (IllegalStateException unreg) {
        check("b3-neg-ptr-unregistered-type", true);
        check("b3-neg-ptr-unregistered-message",
            unreg.getMessage() != null
                && unreg.getMessage().contains("unregistered pointer cell"),
            "got [" + unreg.getMessage() + "]");
      }
    } else {
      // D-134: with no F-A2 cell consult the stored word reads back as PURE.
      Addr gotUnreg = ByteArrayPointerOps.readAddrArray(carrier, 1);
      check("b3-neg-ptr-unregistered-type",
          gotUnreg.profile() == Addr.Profile.PURE && gotUnreg.token == 0x1234L,
          "profile=" + gotUnreg.profile() + " token=" + gotUnreg.token);
      check("b3-neg-ptr-unregistered-message",
          ByteArrayOps.indexInt64(carrier, 1) == 0x1234L,
          "raw=" + ByteArrayOps.indexInt64(carrier, 1));
    }
    try (NativeSegment target = new NativeSegment(16);
        NativeSegment other = new NativeSegment(16)) {
      ByteArray c2 = new ByteArray(24, true);
      NativeSegment src = (NativeSegment) c2.mutableContents().owner;
      install(src, 0L, target, 4);
      check("b3-neg-ptr-setup", ByteArrayPointerOps.readAddrArray(c2, 0).token == 4);
      ByteArrayPointerOps.writeAddrArray(c2, 0, other.addr(0));
      try {
        ByteArrayPointerOps.readAddrArray(c2, 0);
        check("b3-neg-ptr-stale-type", false, "admitted");
        check("b3-neg-ptr-stale-message", false, "admitted");
      } catch (IllegalStateException stale) {
        check("b3-neg-ptr-stale-type", true);
        check("b3-neg-ptr-stale-message",
            stale.getMessage() != null
                && stale.getMessage().contains("stale or unregistered pointer word"),
            "got [" + stale.getMessage() + "]");
      }
    }
    // Cold builders render byte-identical diagnostics via reflection.
    check("b3-neg-ptr-cold-overflow",
        invokeSeam(ByteArrayPointerOps.class, "failIndexWidthOverflow",
            new Class<?>[] {long.class}, new Object[] {5L}).getMessage()
            .equals("index*width overflow: 5*8"));
    check("b3-neg-ptr-cold-cell",
        invokeSeam(ByteArrayPointerOps.class, "refuseUnalignedCell",
            new Class<?>[] {String.class, long.class},
            new Object[] {"readAddrArray#", 3L}).getMessage()
            .equals("REFUSED: readAddrArray# at unaligned cell 3"));
    check("b3-neg-ptr-cold-byteoff",
        invokeSeam(ByteArrayPointerOps.class, "refuseUnalignedByteOffset",
            new Class<?>[] {String.class, long.class},
            new Object[] {"readWord8ArrayAsAddr#", 9L}).getMessage()
            .equals("REFUSED: readWord8ArrayAsAddr# at unaligned byte offset 9"
                + " (F-A2 element discipline addresses 8-byte cells;"
                + " no silent unaligned pointer reinterpretation)"));
    check("b3-neg-ptr-cold-nullcarrier",
        invokeSeam(ByteArrayPointerOps.class, "refuseNullCarrier",
            new Class<?>[] {String.class}, new Object[] {"indexAddrArray#"}).getMessage()
            .equals("REFUSED: indexAddrArray# with null carrier"));
    check("b3-neg-ptr-cold-foreign",
        invokeSeam(ByteArrayPointerOps.class, "failNotByteArray",
            new Class<?>[] {Object.class}, new Object[] {"nope"}).getMessage()
            .equals("not a ByteArray: nope"));
  }

  private static void indexNegative() {
    Info bs = bsInfo();
    Info fp = fptrInfo();
    Info w8 = w8Info();
    byte[] bytes = pattern(16, 3);
    Object bsVal = boxedBs(bs, fp, bytes);
    Fiber n = fiber();
    Object beforeN = n.r[0];
    check("b3-neg-index-negative",
        ByteStringOps.tryIndexByte(n, bsVal, new Con.W1(intInfo(), -1), bs, fp, w8, false)
            == ByteStringOps.NO_PROGRESS && n.r[0] == beforeN);
    Fiber e = fiber();
    Object beforeE = e.r[0];
    check("b3-neg-index-end",
        ByteStringOps.tryIndexByte(e, bsVal, new Con.W1(intInfo(), 16), bs, fp, w8, false)
            == ByteStringOps.NO_PROGRESS && e.r[0] == beforeE);
    Fiber t = fiber();
    Object beforeT = t.r[0];
    check("b3-neg-index-thunk",
        ByteStringOps.tryIndexByte(t, bsVal, unevaluatedThunk(), bs, fp, w8, false)
            == ByteStringOps.NO_PROGRESS && t.r[0] == beforeT);
    Info bad = Info.constructor("B3.Bad", 9, new byte[] {Abi.REP_REF});
    Fiber d = fiber();
    Object beforeD = d.r[0];
    check("b3-neg-index-descriptor",
        ByteStringOps.tryIndexByte(d, bsVal, new Con.W1(intInfo(), 0), bad, fp, w8, false)
            == ByteStringOps.NO_PROGRESS && d.r[0] == beforeD);
  }

  private static void packNegative() {
    Info cons = consInfo();
    Info nilI = nilInfo();
    Info w8 = w8Info();
    Info bs = bsInfo();
    Info fp = fptrInfo();
    Info pl = plainInfo();
    Object nil = new Con.C0(nilI);
    Fiber o = fiber();
    Object beforeO = o.r[0];
    check("b3-neg-pack-overcap",
        ByteStringPackOps.tryPackShort(o, byteSpine(cons, w8, nil, pattern(513, 9)), null,
            cons, nilI, nil, w8, bs, fp, pl, false) == ByteStringPackOps.NO_PROGRESS
            && o.r[0] == beforeO);
    Fiber m = fiber();
    check("b3-neg-pack-mismatch",
        ByteStringPackOps.tryPackShort(m, byteSpine(cons, w8, nil, pattern(4, 1)),
            new Con.W1(intInfo(), 5), cons, nilI, nil, w8, bs, fp, pl, false)
            == ByteStringPackOps.NO_PROGRESS);
    Fiber g = fiber();
    check("b3-neg-pack-neglen",
        ByteStringPackOps.tryPackShort(g, byteSpine(cons, w8, nil, pattern(2, 1)),
            new Con.W1(intInfo(), -3), cons, nilI, nil, w8, bs, fp, pl, false)
            == ByteStringPackOps.NO_PROGRESS);
    Fiber t = fiber();
    Object thunkSpine = new Con.R2(cons, unevaluatedThunk(), nil);
    check("b3-neg-pack-thunk",
        ByteStringPackOps.tryPackShort(t, thunkSpine, new Con.W1(intInfo(), 1),
            cons, nilI, nil, w8, bs, fp, pl, false) == ByteStringPackOps.NO_PROGRESS);
  }

  private static void apValNegative() {
    Info box = Info.constructor("B3.IntBox", 1, new byte[] {Abi.REP_INT});
    Con payload = Con.make(box, new long[] {1L}, new Object[0]);
    ApStack ap = oneFrame(payload);
    Fiber n = fiber();
    check("b3-neg-apval-negative",
        ApStackValOps.get(n, ap, -1L) == Abi.FAULT);
    Fiber o = fiber();
    check("b3-neg-apval-oob",
        ApStackValOps.get(o, ap, 3L) == Abi.FAULT);
    Fiber h = fiber();
    check("b3-neg-apval-header",
        ApStackValOps.get(h, ap, 0L) == Abi.FAULT);
    Fiber wl = fiber();
    check("b3-neg-apval-wordlane",
        ApStackValOps.get(wl, ap, 1L) == Abi.FAULT);
  }

  private static void allocNegative() {
    Fiber f = fiber();
    AllocationCounterOps.setCurrent(f, 0L);
    expectRefusal("b3-neg-charge-null",
        () -> AllocationCharge.chargeAfterSuccess(null, 8L),
        NullPointerException.class, "AllocationCharge.chargeAfterSuccess fiber");
    expectRefusal("b3-neg-charge-negsize",
        () -> AllocationCharge.newByteArrayBytes(-1L),
        IndexOutOfBoundsException.class, "AllocationCharge.newByteArrayBytes nBytes -1");
    expectRefusal("b3-neg-alloc-null",
        () -> AllocationCounterOps.setCurrent(null, 0L),
        NullPointerException.class, "AllocationCounterOps.setCurrent fiber");
    expectRefusal("b3-neg-alloc-charge-null",
        () -> AllocationCounterOps.chargeCurrent(null, 1L),
        NullPointerException.class, "AllocationCounterOps.chargeCurrent fiber");
    check("b3-neg-alloc-untouched", AllocationCounterOps.readCurrent(f) == 0L);
    Fiber c = fiber();
    check("b3-neg-alloc-unresolvable",
        AllocationCounterOps.setOther(c, 1L, "nope") == Abi.FAULT);
    try {
      AllocationCounterOps.readOther(c, "nope");
      check("b3-neg-alloc-unresolvable-read", false, "admitted");
    } catch (IllegalStateException ise) {
      check("b3-neg-alloc-unresolvable-read",
          ise.getMessage().contains("REFUSED: allocation-counter read"));
    }
  }

  // ------------------------------------------------- timing (warm cycles + metrics)

  private static void timing() {
    Info bs = bsInfo();
    Info fp = fptrInfo();
    Info w8 = w8Info();
    byte[] bytes = pattern(64, 3);
    Object bsVal = boxedBs(bs, fp, bytes);
    long t0 = System.nanoTime();
    int reps = LOW_TIER ? 200 : 2000;
    for (int k = 0; k < reps; k++) {
      Fiber f = fiber();
      int st = ByteStringOps.tryIndexByte(
          f, bsVal, new Con.W1(intInfo(), k & 63), bs, fp, w8, false);
      if (st != ByteStringOps.DONE) {
        check("b3-timing-index", false, "st=" + st);
        return;
      }
    }
    long indexNs = (System.nanoTime() - t0) / reps;
    check("b3-timing-index", true);
    System.out.println("metric index-ns-per-op=" + indexNs);

    Info cons = consInfo();
    Info nilI = nilInfo();
    Info pl = plainInfo();
    Object nil = new Con.C0(nilI);
    byte[] want = pattern(128, 5);
    long p0 = System.nanoTime();
    int preps = LOW_TIER ? 100 : 1000;
    for (int k = 0; k < preps; k++) {
      Fiber g = fiber();
      int st = ByteStringPackOps.tryPackShort(g, byteSpine(cons, w8, nil, want), null,
          cons, nilI, nil, w8, bs, fp, pl, false);
      if (st != ByteStringPackOps.DONE) {
        check("b3-timing-pack", false, "st=" + st);
        return;
      }
    }
    long packNs = (System.nanoTime() - p0) / preps;
    check("b3-timing-pack", true);
    System.out.println("metric pack-ns-per-op=" + packNs);

    Fiber fc = fiber();
    AllocationCounterOps.setCurrent(fc, 0L);
    long c0 = System.nanoTime();
    int creps = LOW_TIER ? 500 : 5000;
    for (int k = 0; k < creps; k++) {
      AllocationCharge.chargeAfterSuccess(fc, 8L);
    }
    long chargeNs = (System.nanoTime() - c0) / creps;
    check("b3-timing-charge", AllocationCounterOps.readCurrent(fc) == -(8L * creps));
    System.out.println("metric charge-ns-per-op=" + chargeNs);
  }

  // ------------------------------------------------- main

  public static void main(String[] args) throws Exception {
    if (args.length != 0) {
      System.err.println("PerfRtsByteStringApStackB3Check takes no arguments");
      System.exit(2);
    }
    regressionSeams();
    codeBudgets();
    ptrPositive();
    indexPositive();
    packPositive();
    apStackPositive();
    applyFramePositive();
    allocPositive();
    ptrNegative();
    indexNegative();
    packNegative();
    apValNegative();
    allocNegative();
    timing();
    System.out.println("ok perf-rts-bytestring-apstack-b3-triad (" + checks + " checks)");
    if (!FAILURES.isEmpty()) {
      System.out.println("FAILURES " + FAILURES);
      System.exit(1);
    }
  }
}
