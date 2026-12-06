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
import java.lang.foreign.ValueLayout;
import java.net.URL;
import java.nio.ByteOrder;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.Set;

/**
 * P0 {@code perf-parity-100pct} B3 triad check, remainder lane
 * ({@code perf/rts-ffi-addr-rem-b3}): JVM RTS HeapAddr/Narrow-CAS/OffAddr-
 * Pointer/StablePtr/Strerror/Overflow/Unpack/Weak/Leaf-verifier inline-budget
 * optimization.
 *
 * <p>Production deltas in this slice (owned surface only; every refusal
 * class, message, VarHandle/JMM ordering, and INV-STACK-001..005 intact):
 *
 * <ul>
 *   <li>{@link StaticCLeafVerifier#isVerifiedErrnoFreeLeaf}: the cache-key
 *   string rendering moves to the cold {@code leafKey} builder (mirrors
 *   {@code UnsafeFfiFastPath#leafKey}), so the hot entry carries zero
 *   {@code invokedynamic} string concats.</li>
 *   <li>{@link OffAddrPointerOps#readAddrOffAt}: the aligned element index
 *   uses {@code byteOffset >> 3} instead of {@code byteOffset / 8}. The
 *   guard above proves the offset is an exact multiple of 8, so the shift
 *   is exactly the division for every long (negatives included), without
 *   paying a long-divide on the hot element path.</li>
 *   <li>Everything else in the owned remainder ({@link HeapAddrOps}, {@link
 *   NarrowAddrCasOps}, {@link SubwordAddrCasOps}, {@link StablePtrOps},
 *   {@link StrerrorOps}, {@link HeapOverflowReportOps}, {@link
 *   UnpackClosureOps}, {@link WeakResume}, {@link WeakSnapshotTaker}, {@link
 *   ForeignPtrOps} top-level entries) already meets the budget and is
 *   pinned unchanged by the oracle and the legs below.</li>
 * </ul>
 *
 * <ul>
 *   <li>regression: the real-{@code .class} C2 budget oracle (every method
 *   in the owned classes is {@code <= 325} bytes of bytecode except the
 *   four documented cold link-time scanner/parser methods of {@link
 *   StaticCLeafVerifier}, which run once per downcall link and never on a
 *   JIT-observed fast path; every hot entry carries zero {@code
 *   invokedynamic} string concats);</li>
 *   <li>positive (+): heap-identity wrap/unwrap roundtrips, narrow and
 *   subword CAS witness/truncation rows, aligned offaddr element rows,
 *   stable-pointer identity rows, real-libc strerror rows, overflow
 *   report-byte rows, one full unpack roundtrip, weak resume/snapshot
 *   rows, and leaf-verifier determinism rows;</li>
 *   <li>negative (-): null/wrong-profile/displaced/out-of-span/closed/
 *   lifted/unregistered/missing-handle inputs refuse fail-closed with the
 *   exact pre-B3 refusal classes and messages.</li>
 * </ul>
 *
 * <p>General-purpose: synthetic segments, arrays, and descriptors only, no
 * workload identity. Harness protocol: {@code ok rem3-<name>} per leg;
 * any failure prints {@code FAIL rem3-<name>} and exits nonzero.
 *
 * <p>Run (all modes):
 * {@code java -Xmx384m -Xverify:all --enable-native-access=ALL-UNNAMED -cp
 * <rts>:<rts-test> ghcjvm.rts.PerfRtsFfiAddrRemB3Check}, plus the
 * {@code -Xint}, {@code TieredStopAtLevel=1}, compact-headers, and
 * {@code -Dghcjvm.allowUserFfi=true} (alone and with {@code -Xint})
 * variants. Exit nonzero on failure.
 */
public final class PerfRtsFfiAddrRemB3Check {
  private PerfRtsFfiAddrRemB3Check() {}

  private static final List<String> FAILURES = new ArrayList<>();
  private static int passed = 0;

  private static void check(String name, boolean ok, String detail) {
    if (ok) {
      passed++;
      System.out.println("ok rem3-" + name);
    } else {
      FAILURES.add(name);
      System.out.println("FAIL rem3-" + name + ": " + detail);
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
   * must carry zero {@code invokedynamic} (no string rendering, no lambda
   * metafactory on the hot body; all diagnostics live in the cold
   * builders). Link-time, allocation-time, and background-thread methods
   * ({@code StrerrorOps} lane/worker/request plumbing, {@code
   * UnpackClosureOps} cold builders, verifier scanners) are not hot
   * entries; they still satisfy the size bound except the four documented
   * cold link-time scanner/parser methods.
   */
  private static final Set<String> HOT_ENTRIES = Set.of(
      "HeapAddrOps#fromValue", "HeapAddrOps#toValue",
      "HeapAddrOps#anyToAddr", "HeapAddrOps#addrToAny",
      "NarrowAddrCasOps#casWord8", "NarrowAddrCasOps#casWord16",
      "NarrowAddrCasOps#casWord32", "NarrowAddrCasOps#casWord64",
      "NarrowAddrCasOps#checkedNarrow", "NarrowAddrCasOps#checkedLane",
      "OffAddrPointerOps#readAddrOffAt",
      "OffAddrPointerOps#writeAddrOff", "OffAddrPointerOps#writeAddrOffAt",
      "SubwordAddrCasOps#casWord8", "SubwordAddrCasOps#casWord16",
      "StablePtrOps#make", "StablePtrOps#deRef", "StablePtrOps#equal",
      "StablePtrOps#free", "StablePtrOps#requireCarrier",
      "StrerrorOps#strerror", "StrerrorOps#applyShim",
      "HeapOverflowReportOps#reportBytes", "HeapOverflowReportOps#reportOverflow",
      "UnpackClosureOps#unpack",
      "WeakResume#run", "WeakResume#createFrame", "WeakResume#attachFrame",
      "WeakSnapshotTaker#take",
      "StaticCLeafVerifier#isVerifiedErrnoFreeLeaf",
      "StaticCLeafVerifier#isVerifiedErrnoFreeLeafImage",
      "ForeignPtrOps#addConcFinalizer", "ForeignPtrOps#sharedEnv");

  /**
   * Cold link-time scanner/parser methods: they run once per C-leaf
   * downcall link (never on a JIT-observed fast path), so the 325 B
   * inline budget does not apply. Their verdicts are pinned by the
   * functional legs below, which must stay exact.
   */
  private static final Set<String> COLD_SIZE_EXEMPT = Set.of(
      "StaticCLeafVerifier#verifyMachO", "StaticCLeafVerifier#verifyElf",
      "StaticCLeafVerifier#scanArm64", "StaticCLeafVerifier#scanX86");

  private static final List<String> OWNED_CLASSES = List.of(
      "ForeignPtrOps", "ForeignPtrOps$DrainCode", "ForeignPtrOps$DrainEnv",
      "ForeignPtrOps$EnvCache", "ForeignPtrOps$SeqCode",
      "HeapAddrOps", "HeapOverflowReportOps",
      "NarrowAddrCasOps", "OffAddrPointerOps",
      "StaticCLeafVerifier",
      "SubwordAddrCasOps", "StablePtrOps",
      "StrerrorOps", "StrerrorOps$StrerrorLane", "StrerrorOps$StrerrorTask",
      "StrerrorOps$Waiter",
      "UnpackClosureOps", "WeakResume", "WeakSnapshotTaker");

  private static Path classFile(String simple) throws Exception {
    URL base = PerfRtsFfiAddrRemB3Check.class.getResource("Addr.class");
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
      ClassModel cm = ClassFile.of().parse(classFile(simple));
      String owner = simple;
      for (MethodModel mm : cm.methods()) {
        String name = mm.methodName().stringValue();
        if (name.equals("<clinit>") || name.equals("<init>")) {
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
        if (size[0] > 325 && !COLD_SIZE_EXEMPT.contains(key)) {
          over.computeIfAbsent(owner, k -> new ArrayList<>()).add(key + "=" + size[0]);
        }
        if (HOT_ENTRIES.contains(key) && indy[0] != 0) {
          hotIndy.computeIfAbsent(owner, k -> new ArrayList<>()).add(key + " indy=" + indy[0]);
        }
      }
    }
    check("budget-no-over-325B", over.isEmpty(), over.toString());
    check("budget-hot-zero-indy", hotIndy.isEmpty(), hotIndy.toString());
  }

  // --- Shared fixtures. ---

  private static final Scheduler SCHED = new Scheduler(1);

  /** A scheduler-rooted fiber (the only kind heap/status entries accept). */
  private static Fiber root() {
    return SCHED.newRoot(0, 1000, 64, false, DUMMY, false);
  }

  /** A standalone fiber with full register banks for status-entry legs. */
  private static Fiber fiber() {
    return new Fiber(1000, 1000, false);
  }

  /** Never-entered code for synthetic descriptors. */
  private static final class DummyCode extends Code {
    @Override
    public int run(int label, Fiber f) {
      return f.fault("rem3 dummy entered");
    }

    @Override
    public Info info(int label) {
      return DUMMY;
    }
  }

  private static final DummyCode DUMMY_CODE = new DummyCode();
  private static final Info DUMMY =
      Info.blockWithFormal(DUMMY_CODE, 0, Abi.FUNCTION, "rem3-dummy", 0, 0, 0, 0, 0);

  private static Info info(String name) {
    return Info.blockWithFormal(DUMMY_CODE, 0, Abi.FUNCTION, name, 0, 0, 0, 0, 0);
  }

  /** A function descriptor with formal arity 1 (a real function value). */
  private static Info funInfo(String name) {
    return Info.blockWithFormal(DUMMY_CODE, 0, Abi.FUNCTION, name, 0, 1, 1, 0, 1);
  }

  // --- Positive (+): HeapAddr identity rows. ---

  private static void heapAddrRows() {
    Object payload = new Object();
    Addr managed = HeapAddrOps.fromValue(new Con.R1(info("rem3-con"), payload));
    check("heap-managed-profile", managed.profile() == Addr.Profile.MANAGED);
    Object back = HeapAddrOps.toValue(managed);
    check("heap-identity-roundtrip", back instanceof Con c && "rem3-con".equals(c.info.name));
    // Functions/PAPs and thunks are opaque identity too, never entered.
    Addr papAddr = HeapAddrOps.fromValue(Pap.ofFunction(funInfo("rem3-fun")));
    check("heap-pap-identity", HeapAddrOps.toValue(papAddr) instanceof Pap);
    // Status entries publish through the fiber registers.
    Fiber f = fiber();
    check("heap-any-status", HeapAddrOps.anyToAddr(f, new Con.R1(info("rem3-c2"), payload))
        == Abi.RETURN && f.r[0] instanceof Addr);
    Addr wrapped = (Addr) f.r[0];
    Fiber g = fiber();
    check("heap-unwrap-status",
        HeapAddrOps.addrToAny(g, wrapped) == Abi.RETURN && g.r[0] instanceof Con);
  }

  // --- Positive (+): narrow/subword CAS rows. ---

  private static void narrowCasRows() {
    try (NativeSegment seg = new NativeSegment(16)) {
      var mem = seg.segment();
      mem.set(ValueLayout.JAVA_INT.withOrder(ByteOrder.nativeOrder()), 0, 0x11223344);
      Addr addr = seg.addr(0);
      long witness = NarrowAddrCasOps.casWord32(addr, 0x11223344L, 0xAABBCCDDL);
      check("cas32-win-witness", witness == 0x11223344L);
      check("cas32-win-store", Integer.toUnsignedLong(
          mem.get(ValueLayout.JAVA_INT.withOrder(ByteOrder.nativeOrder()), 0)) == 0xAABBCCDDL);
      long loss = NarrowAddrCasOps.casWord32(addr, 1L, 2L);
      check("cas32-loss-witness", loss == 0xAABBCCDDL);
      // 64-bit lane delegates to the frozen word lane.
      mem.set(ValueLayout.JAVA_LONG, 8, 0x0102030405060708L);
      Addr addr64 = seg.addr(8);
      check("cas64-win", NarrowAddrCasOps.casWord64(addr64,
          0x0102030405060708L, 0x0807060504030201L) == 0x0102030405060708L);
      // 8-bit lane truncates inputs and zero-extends the witness.
      mem.set(ValueLayout.JAVA_BYTE, 0, (byte) 0x7F);
      long w8 = NarrowAddrCasOps.casWord8(addr, 0x1FF7FL, 0x1FF01L);
      check("cas8-truncate-witness", w8 == 0x7FL);
      check("cas8-truncate-store",
          NarrowAddrCasOps.casWord8(addr, 0x01L, 0x00L) == 0x01L);
      // 16-bit lane: even token required.
      mem.set(ValueLayout.JAVA_SHORT.withOrder(ByteOrder.nativeOrder()), 2, (short) 0x1234);
      Addr addr16 = seg.addr(2);
      check("cas16-win", NarrowAddrCasOps.casWord16(addr16, 0x1234L, 0x5678L) == 0x1234L);
      // Subword entry points delegate to the single gated narrow path.
      mem.set(ValueLayout.JAVA_BYTE, 4, (byte) 0x41);
      Addr addrS8 = seg.addr(4);
      check("subword8-delegates",
          SubwordAddrCasOps.casWord8(addrS8, 0x41L, 0x42L) == 0x41L
              && SubwordAddrCasOps.casWord8(addrS8, 0x42L, 0x00L) == 0x42L);
      mem.set(ValueLayout.JAVA_SHORT.withOrder(ByteOrder.nativeOrder()), 6, (short) 0x1111);
      Addr addrS16 = seg.addr(6);
      check("subword16-delegates",
          SubwordAddrCasOps.casWord16(addrS16, 0x1111L, 0x2222L) == 0x1111L);
    }
  }

  // --- Positive (+): offaddr element rows. ---

  private static void offAddrRows() {
    try (NativeSegment seg = new NativeSegment(32)) {
      Addr base = seg.addr(0);
      // Zero word decodes to the null singleton after the span checks.
      seg.segment().set(ValueLayout.JAVA_LONG, 0, 0L);
      check("off-zero-rule", OffAddrPointerOps.readAddrOffAt(base, 0) == Addr.nullAddr());
      // Typed element store of a NATIVE target publishes the F-A2 cell, so
      // the aligned element load resolves it (exercises the shifted index).
      try (NativeSegment target = new NativeSegment(16)) {
        Addr tv = target.addr(0);
        OffAddrPointerOps.writeAddrOff(base, 1, tv);
        check("off-write-raw-bits",
            seg.segment().get(ValueLayout.JAVA_LONG, 8) == target.baseAddress());
        Addr got = OffAddrPointerOps.readAddrOffAt(base, 8);
        check("off-write-roundtrip", got.owner == target && got.token == 0L);
        // A PURE zero store clears the overlapping ownership: raw zero plus
        // the zero-rule null on the next load.
        OffAddrPointerOps.writeAddrOffAt(base, 8, Addr.pure(0L));
        check("off-pure-clears-bits",
            seg.segment().get(ValueLayout.JAVA_LONG, 8) == 0L);
        check("off-pure-clears-load",
            OffAddrPointerOps.readAddrOffAt(base, 8) == Addr.nullAddr());
      }
    }
  }

  // --- Positive (+): stable-pointer identity rows. ---

  private static void stablePtrRows() {
    Object payload = new Object();
    Object left = StablePtrOps.make(payload);
    Object right = StablePtrOps.make(payload);
    check("stable-distinct", StablePtrOps.equal(left, right) == 0L);
    check("stable-self", StablePtrOps.equal(left, left) == 1L);
    check("stable-deref", StablePtrOps.deRef(left) == payload);
    check("stable-require-carrier", StablePtrOps.requireCarrier(left) != null);
    StablePtrOps.free(left);
    refuses("stable-double-free", IllegalStateException.class, () -> StablePtrOps.free(left));
    StablePtrOps.free(right);
  }

  // --- Positive (+): real-libc strerror rows. ---

  private static String readCStr(java.lang.foreign.MemorySegment slice, long buflen) {
    StringBuilder sb = new StringBuilder();
    for (long i = 0; i < buflen; i++) {
      byte b = slice.get(ValueLayout.JAVA_BYTE, i);
      if (b == 0) {
        break;
      }
      sb.append((char) (b & 0xFF));
    }
    return sb.toString();
  }

  private static void strerrorRows() {
    try (NativeSegment seg = new NativeSegment(512)) {
      Addr buf = seg.addr(0);
      int rc = StrerrorOps.strerror(2, buf, 512);
      check("strerror-enoent-rc", rc == 0);
      String msg = readCStr(seg.segment().asSlice(0, 512), 512);
      check("strerror-enoent-nul-term", !msg.isEmpty() && msg.length() < 512);
      check("strerror-enoent-text", msg.contains("No such file"));
      check("strerror-bound-libc", StrerrorOps.boundLibrary() != null
          && !StrerrorOps.boundLibrary().isEmpty());
    }
    // ERANGE shim rule: the tiny span gets the exact three-dot ellipsis.
    try (NativeSegment tiny = new NativeSegment(8)) {
      Addr buf = tiny.addr(0);
      int rc = StrerrorOps.strerror(2, buf, 8);
      var slice = tiny.segment();
      check("strerror-erange-rc", rc == 0);
      check("strerror-erange-dots",
          slice.get(ValueLayout.JAVA_BYTE, 4) == (byte) '.'
              && slice.get(ValueLayout.JAVA_BYTE, 5) == (byte) '.'
              && slice.get(ValueLayout.JAVA_BYTE, 6) == (byte) '.'
              && slice.get(ValueLayout.JAVA_BYTE, 7) == (byte) 0);
    }
  }

  // --- Positive (+): heap-overflow report-byte rows. ---

  private static void overflowRows() {
    byte[] bare = HeapOverflowReportOps.reportBytes(null);
    check("overflow-bare-body", new String(bare, java.nio.charset.StandardCharsets.US_ASCII)
        .equals("Out of memory\n\n"));
    byte[] empty = HeapOverflowReportOps.reportBytes("");
    check("overflow-empty-body", java.util.Arrays.equals(empty, bare));
    byte[] named = HeapOverflowReportOps.reportBytes("rem3prog");
    check("overflow-prefix", new String(named, java.nio.charset.StandardCharsets.US_ASCII)
        .equals("rem3prog: Out of memory\n\n"));
    check("overflow-fresh", HeapOverflowReportOps.reportBytes(null)
        != HeapOverflowReportOps.reportBytes(null));
  }

  // --- Positive (+): one full unpack roundtrip. ---

  private static Info manifestInfo(String name, int tag) {
    return Info.constructor(name, tag,
        new byte[] {Abi.REP_INT, Abi.REP_WORD, Abi.REP_DOUBLE},
        new String[] {"int", "word", "double"});
  }

  private static void linkExact(Info info) {
    int ptrs = 0;
    int fields = info.fieldCount();
    for (int i = 0; i < fields; i++) {
      if (info.fieldIsClosure(i)) {
        ptrs++;
      }
    }
    int payloadWords = HeapClosureOps.constructorSizeWords(info) - HeapClosureOps.HEADER_WORDS;
    int nonptrWords = payloadWords - ptrs;
    int[] offsets = HeapClosureOps.fieldOffsets(info);
    int nativeType = Info.constrNativeType(ptrs, nonptrWords);
    int zeroTag = info.tag - 1;
    StackDecodeItbl.ImagePair image;
    try {
      image = StackDecodeItbl.imageForConstructor(info, ptrs, nonptrWords, zeroTag, nativeType);
    } catch (StackClone.CloneFailedException e) {
      throw new AssertionError("rem3 heap image refused: " + e.getMessage());
    }
    info.attachHeapInfo(new Info.HeapInfo(
        image.structAddr, image.keyAddr, nativeType, zeroTag, ptrs, nonptrWords, offsets));
  }

  private static void unpackRows() {
    Info info = manifestInfo("REM3.P", 1);
    linkExact(info);
    Fiber f = fiber();
    int status = UnpackClosureOps.unpack(
        f, new Con.W3(info, 0x0102030405060708L, 0x1112131415161718L, 0x2122232425262728L));
    check("unpack-status", status == Abi.RETURN);
    check("unpack-struct", f.r[0] instanceof Addr);
    check("unpack-bytes", f.r[1] instanceof ByteArray);
    check("unpack-array", f.r[2] instanceof HsArray);
    check("unpack-canonical-key", UnpackClosureOps.canonicalKey(info) != null);
  }

  // --- Positive (+): ForeignPtr decline pins (unchanged behavior). ---

  private static void foreignPtrRows() {
    Info fp = info("rem3-fp");
    Info plain = info("rem3-plain");
    Info malloc = info("rem3-malloc");
    Info hask = info("rem3-hask");
    Info noFin = info("rem3-nofin");
    Info cFin = info("rem3-cfin");
    Info cons = info("rem3-cons");
    Object fin = new Object();
    Object nil = new Object();
    Object unit = new Object();
    Object noFinStatic = new Object();
    check("fptr-fallback-const", ForeignPtrOps.FALLBACK == -1);
    check("fptr-decline-null-fiber",
        ForeignPtrOps.addConcFinalizer(
                null, new Object(), fin, fp, plain, malloc, hask, noFin, cFin, cons,
                nil, unit, noFinStatic)
            == ForeignPtrOps.FALLBACK);
    check("fptr-decline-garbage-contents",
        ForeignPtrOps.addConcFinalizer(
                root(), new Object(), fin, fp, plain, malloc, hask, noFin, cFin, cons,
                nil, unit, noFinStatic)
            == ForeignPtrOps.FALLBACK);
    check("fptr-decline-unrelated-con",
        ForeignPtrOps.addConcFinalizer(
                root(), new Con.R1(info("rem3-other"), new Object()), fin, fp, plain,
                malloc, hask, noFin, cFin, cons, nil, unit, noFinStatic)
            == ForeignPtrOps.FALLBACK);
  }

  // --- Positive (+): weak resume/snapshot rows. ---

  private static void weakRows() {
    check("weak-frames-distinct", WeakResume.createFrame() != WeakResume.attachFrame());
    check("weak-create-shape", WeakResume.createFrame().code != null
        && WeakResume.CREATE.refArgs == 1 && WeakResume.CREATE.wordArgs == 0);
    check("weak-attach-shape", WeakResume.ATTACH.wordArgs == 1 && WeakResume.ATTACH.refArgs == 0);
    Fiber f = fiber();
    int createStatus = WeakResume.createFrame().code.run(0, f);
    check("weak-create-resume", createStatus == Abi.RETURN);
    int attachStatus = WeakResume.attachFrame().code.run(1, f);
    check("weak-attach-resume", attachStatus == Abi.RETURN);
    try {
      WeakSnapshotTaker.take(SCHED);
      check("weak-snapshot-no-program", false, "admitted without a program");
    } catch (RootSnapshot.SnapshotFailedException expected) {
      check("weak-snapshot-no-program", expected.getMessage() != null
          && expected.getMessage().contains("no program attached"), "" + expected.getMessage());
    }
    try {
      WeakSnapshotTaker.take(null);
      check("weak-snapshot-null-scheduler", false, "admitted null scheduler");
    } catch (IllegalArgumentException expected) {
      check("weak-snapshot-null-scheduler", true);
    } catch (RootSnapshot.SnapshotFailedException unexpected) {
      check("weak-snapshot-null-scheduler", false, "wrong exception: " + unexpected);
    }
  }

  // --- Positive (+): leaf-verifier determinism rows. ---

  private static void leafRows() {
    byte[] zeros = new byte[128];
    check("leaf-short-image", !StaticCLeafVerifier.isVerifiedErrnoFreeLeafImage(new byte[16], "f"));
    check("leaf-zeros-image", !StaticCLeafVerifier.isVerifiedErrnoFreeLeafImage(zeros, "f"));
    check("leaf-errno-name", !StaticCLeafVerifier.isVerifiedErrnoFreeLeafImage(zeros, "__errno_location"));
    check("leaf-null-image", !StaticCLeafVerifier.isVerifiedErrnoFreeLeafImage(null, "f"));
    check("leaf-null-symbol", !StaticCLeafVerifier.isVerifiedErrnoFreeLeafImage(zeros, null));
    check("leaf-null-path", !StaticCLeafVerifier.isVerifiedErrnoFreeLeaf(null, "f"));
    check("leaf-missing-file", !StaticCLeafVerifier.isVerifiedErrnoFreeLeaf(
        Path.of("/nonexistent-rem3-leaf-verify/lib.so"), "f"));
    // Cache determinism: the same missing file verdict repeats identically.
    check("leaf-deterministic", !StaticCLeafVerifier.isVerifiedErrnoFreeLeaf(
        Path.of("/nonexistent-rem3-leaf-verify/lib.so"), "f"));
  }

  // --- Negative (-): refusal rows with exact classes and messages. ---

  private static void negativeRows() {
    refusesMsg("neg-heap-from-null", IllegalStateException.class, "REFUSED",
        () -> HeapAddrOps.fromValue(null));
    refusesMsg("neg-heap-from-pure", IllegalStateException.class, "REFUSED",
        () -> HeapAddrOps.fromValue(Addr.pure(1L)));
    refusesMsg("neg-heap-to-null", IllegalStateException.class, "REFUSED",
        () -> HeapAddrOps.toValue(null));
    try (NativeSegment seg = new NativeSegment(16)) {
      Addr nativeAddr = seg.addr(0);
      refusesMsg("neg-heap-to-native", IllegalStateException.class, "MANAGED",
          () -> HeapAddrOps.toValue(nativeAddr));
      Object payload = new Object();
      Addr displaced = HeapAddrOps.fromValue(new Con.R1(info("rem3-disp"), payload)).plus(1L);
      refusesMsg("neg-heap-to-displaced", IllegalStateException.class, "zero-offset",
          () -> HeapAddrOps.toValue(displaced));
      check("neg-heap-status-non-addr",
          HeapAddrOps.addrToAny(fiber(), new Object()) == Abi.FAULT);
    }
    Fiber g = fiber();
    check("neg-heap-fault-needle",
        HeapAddrOps.addrToAny(g, new Object()) == Abi.FAULT
            && g.faultMessage() != null && g.faultMessage().contains("REFUSED"));
    try (NativeSegment seg = new NativeSegment(16)) {
      Addr addr = seg.addr(0);
      refusesMsg("neg-cas32-static", IllegalStateException.class, "NATIVE",
          () -> NarrowAddrCasOps.casWord32(Addr.staticBytes(new byte[]{1}), 0L, 1L));
      refuses("neg-cas32-null", IllegalStateException.class,
          () -> NarrowAddrCasOps.casWord32(null, 0L, 1L));
      refuses("neg-cas8-span", IndexOutOfBoundsException.class,
          () -> NarrowAddrCasOps.casWord8(seg.addr(16), 0L, 1L));
      refusesMsg("neg-cas16-align", IndexOutOfBoundsException.class, "2-byte aligned",
          () -> NarrowAddrCasOps.casWord16(seg.addr(1), 0L, 1L));
      refuses("neg-subword8-null", IllegalStateException.class,
          () -> SubwordAddrCasOps.casWord8(null, 0L, 1L));
      refusesMsg("neg-off-null-base", IllegalStateException.class, "null Addr",
          () -> OffAddrPointerOps.readAddrOffAt(null, 0));
      refusesMsg("neg-off-null-write", IllegalStateException.class, "null base",
          () -> OffAddrPointerOps.writeAddrOff(null, 0, addr));
      refusesMsg("neg-off-unaligned", IllegalStateException.class, "no silent unaligned",
          () -> OffAddrPointerOps.readAddrOffAt(addr, 1));
      refusesMsg("neg-off-managed-target", IllegalStateException.class, "MANAGED",
          () -> OffAddrPointerOps.writeAddrOff(addr, 0,
              HeapAddrOps.fromValue(new Con.R1(info("rem3-mt"), new Object()))));
    }
    refusesMsg("neg-stable-make-null", IllegalStateException.class, "REFUSED",
        () -> StablePtrOps.make(null));
    refusesMsg("neg-stable-deref-foreign", IllegalStateException.class, "REFUSED",
        () -> StablePtrOps.deRef(new Object()));
    refusesMsg("neg-stable-free-foreign", IllegalStateException.class, "REFUSED",
        () -> StablePtrOps.free(new Object()));
    refusesMsg("neg-stable-equal-foreign", IllegalStateException.class, "REFUSED",
        () -> StablePtrOps.equal(new Object(), new Object()));
    try (NativeSegment seg = new NativeSegment(32)) {
      Addr buf = seg.addr(0);
      refusesMsg("neg-strerror-null", IllegalStateException.class, "REFUSED",
          () -> StrerrorOps.strerror(2, null, 512));
      refusesMsg("neg-strerror-short", IllegalStateException.class, "span",
          () -> StrerrorOps.strerror(2, buf, 3));
      refusesMsg("neg-strerror-static", IllegalStateException.class, "NATIVE",
          () -> StrerrorOps.strerror(2, Addr.staticBytes(new byte[]{1}), 8));
    }
    Fiber h = fiber();
    check("neg-unpack-garbage",
        UnpackClosureOps.unpack(h, new Object()) == Abi.FAULT
            && h.faultMessage() != null && h.faultMessage().contains("non-constructor"));
    Fiber p = fiber();
    check("neg-unpack-pap",
        UnpackClosureOps.unpack(p, Pap.ofFunction(funInfo("rem3-pap"))) == Abi.FAULT
            && p.faultMessage() != null && p.faultMessage().contains("PAP"));
  }

  // --- Runner. ---

  /**
   * Pin {@code allowUserFfi=false} around the strict legs (saved/restored)
   * so the unaligned-refusal and stable-carrier verdicts are identical in
   * every ambient mode.
   */
  public static void run() throws Exception {
    String saved = System.getProperty("ghcjvm.allowUserFfi");
    System.setProperty("ghcjvm.allowUserFfi", "false");
    try {
      sizeOracle();
      heapAddrRows();
      narrowCasRows();
      offAddrRows();
      stablePtrRows();
      strerrorRows();
      overflowRows();
      unpackRows();
      foreignPtrRows();
      weakRows();
      leafRows();
      negativeRows();
    } finally {
      if (saved == null) {
        System.clearProperty("ghcjvm.allowUserFfi");
      } else {
        System.setProperty("ghcjvm.allowUserFfi", saved);
      }
    }
  }

  public static void main(String[] args) throws Exception {
    run();
    if (FAILURES.isEmpty()) {
      System.out.println("rem3-ffiaddr-rem checks " + passed + " passed");
    } else {
      System.out.println("rem3-ffiaddr-rem FAILURES: " + FAILURES);
      System.exit(1);
    }
  }
}
