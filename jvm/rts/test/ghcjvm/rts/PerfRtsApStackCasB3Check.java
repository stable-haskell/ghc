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
import java.lang.management.ManagementFactory;
import java.net.URL;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicInteger;
import java.util.concurrent.atomic.AtomicReference;

/**
 * P0 {@code perf-parity-100pct} B3 triad check: RTS ApStack, HeapAddr, and
 * narrow/subword CAS inline-budget optimization.
 *
 * <p>B3 reshapes only the owned surface ({@code ApStackValOps},
 * {@code NarrowAddrCasOps}, {@code AtomicNandOps}, {@code HeapAddrOps},
 * {@code NarrowByteArrayCasOps}; {@code ApStack}, {@code SubwordAddrCasOps},
 * and {@code AtomicStorage} are unchanged apart from no-op documentation):
 * cold refusal/fault string concatenations move out of the hot entries into
 * small cold builders, the eager frame/offset rendering leaves the
 * {@code get} walk, and the per-call narrow-lane carrier record is replaced
 * by allocation-free re-derivation from the final token. Memory ordering
 * (INV-RTS-004: volatile cover reads, full-barrier cover CAX, storage-gate
 * serialization), every bounds/alignment/mutability/lifetime check, every
 * refusal message, and INV-STACK-001..005 are byte-for-byte intact.
 *
 * <ul>
 *   <li>regression: the real-{@code .class} C2 budget oracle (every method
 *   in the owned classes is {@code <= 325} bytes of bytecode and every hot
 *   entry carries zero {@code invokedynamic} string concats), the narrow
 *   8-bit contended conservation round, the enter-twice fault, and the
 *   mismatch/single-shot witness laws;</li>
 *   <li>positive (+): ApStack fast-apply restore + entered observation,
 *   {@code getApStackVal#} echo/hit arms, HeapAddr identity round-trips,
 *   narrow 8/16/32/64-bit and subword CAS truth (truncation, zero-extension,
 *   neighbor preservation), NAND truth, and zero-allocation hot paths;</li>
 *   <li>negative (-): null/frozen/read-only/unaligned/out-of-bounds/closed/
 *   wrong-profile inputs refuse fail-closed with the exact pre-B3 refusal
 *   classes and messages.</li>
 * </ul>
 *
 * <p>General-purpose and mode-agnostic: synthetic closures, cells, and values
 * only, no workload identity, no system properties read (zero flag-sprawl
 * surface). Harness protocol: {@code ok b3-<name>} per leg; any failure
 * prints {@code FAIL b3-<name>} and exits nonzero.
 *
 * <p>Run (all modes):
 * {@code java -Xmx384m -Xverify:all --enable-native-access=ALL-UNNAMED -cp
 * <rts>:<rts-test> ghcjvm.rts.PerfRtsApStackCasB3Check}, plus the
 * {@code -Xint}, {@code TieredStopLevel=1}, and compact-headers variants.
 */
public final class PerfRtsApStackCasB3Check {
  private PerfRtsApStackCasB3Check() {}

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

  // --- Regression: real-.class C2 budget oracle. ---

  /**
   * Hot entries: every method on the JIT-observed fast path must carry zero
   * {@code invokedynamic} string concatenations (all rendering lives in the
   * cold builders below). Any other method may hold at most the single
   * concatenation of its own cold rendering.
   */
  private static final Set<String> HOT_ENTRIES = Set.of(
      "ApStack#isEntered", "ApStack#frameCount", "ApStack#frames",
      "ApStack#wordsToRestore", "ApStack#refsToRestore",
      "ApStack$Enter#run", "ApStack$Enter#installResume",
      "ApStack$FrameSnap#adopt",
      "ApStackValOps#get", "ApStackValOps#probeFrame", "ApStackValOps#unliftedKind",
      "AtomicNandOps#addr", "AtomicNandOps#array", "AtomicNandOps#refuseIfReadOnly",
      "HeapAddrOps#fromValue", "HeapAddrOps#toValue", "HeapAddrOps#anyToAddr",
      "HeapAddrOps#addrToAny", "HeapAddrOps#describe",
      "NarrowAddrCasOps#casWord8", "NarrowAddrCasOps#casWord16",
      "NarrowAddrCasOps#casWord32", "NarrowAddrCasOps#casWord64",
      "NarrowAddrCasOps#lane8", "NarrowAddrCasOps#lane16", "NarrowAddrCasOps#coverOf",
      "NarrowAddrCasOps#checkedNarrow", "NarrowAddrCasOps#checkedLane",
      "NarrowByteArrayCasOps#casInt8", "NarrowByteArrayCasOps#casInt16",
      "NarrowByteArrayCasOps#asBA",
      "SubwordAddrCasOps#casWord8", "SubwordAddrCasOps#casWord16",
      "AtomicStorage#envelope", "AtomicStorage#gate");

  private static final List<String> OWNED_CLASSES = List.of(
      "ApStack", "ApStack$Enter", "ApStack$FrameSnap",
      "ApStackValOps", "AtomicNandOps", "HeapAddrOps",
      "NarrowAddrCasOps", "NarrowByteArrayCasOps", "SubwordAddrCasOps",
      "AtomicStorage");

  private static Path classFile(String simple) throws Exception {
    URL base = PerfRtsApStackCasB3Check.class.getResource("ApStack.class");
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
        if (name.equals("<clinit>")) {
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
        if (size[0] > 325) {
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

  private static Fiber fiber() {
    return new Fiber(Abi.DEFAULT_FUEL, 64, false);
  }

  private static final class Nop extends Code {
    final Info self = Info.block(this, 0, Abi.RETURN_POINT, "<b3-nop>", 0, 0, 0, 0);

    @Override
    public int run(int label, Fiber f) {
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  private static Con intBox(long value) {
    Info info = Info.constructor("B3.IntBox", 1, new byte[] {Abi.REP_INT});
    return Con.make(info, new long[] {value}, new Object[0]);
  }

  /** One hand-built frame: header + one word lane + one lifted ref. */
  private static ApStack oneFrame(Con payload) {
    Info info = new Nop().self;
    ApStack.FrameSnap snap =
        ApStack.FrameSnap.adopt(info, new long[] {7L}, new Object[] {payload});
    return new ApStack(List.of(snap));
  }

  // --- Positive (+): ApStack fast-apply + val lookup. ---

  private static void apStackApply() {
    Con payload = intBox(0xB3);
    ApStack ap = oneFrame(payload);
    check("ap-frame-count", ap.frameCount() == 1, "count=" + ap.frameCount());
    check("ap-words-restore", ap.wordsToRestore() == 1, "words=" + ap.wordsToRestore());
    check("ap-refs-restore", ap.refsToRestore() == 2, "refs=" + ap.refsToRestore());
    check("ap-not-entered", !ap.isEntered(), "pre-entry seam");
    Fiber f = fiber();
    f.pushInfo(Stop.frame(0, 0));
    check("ap-enter-runs", ap.entry().code.run(0, f) == Abi.RETURN, "restore");
    check("ap-entered-seam", ap.isEntered(), "post-entry seam");
    check("ap-enter-twice-faults", ap.entry().code.run(0, fiber()) == Abi.FAULT,
        "second entry must fault");
  }

  private static void valEchoAndHit() {
    Con payload = intBox(0xB3);
    ApStack ap = oneFrame(payload);
    // Miss arm: a non-ApStack input echoes identically, offset never read.
    for (long offset : new long[] {0, 1, -1, Long.MAX_VALUE}) {
      Fiber f = fiber();
      Object marker = new Object();
      f.w[0] = 0x1111L;
      f.r[0] = marker;
      int st = ApStackValOps.get(f, payload, offset);
      check("val-echo-status@" + offset, st == Abi.RETURN, "st=" + st);
      check("val-echo-flag@" + offset, f.w[0] == 0, "w0=" + f.w[0]);
      check("val-echo-identical@" + offset, f.r[0] == payload, "echo drift");
    }
    // Hit arm: the single lifted ref reads back identically.
    {
      Fiber f = fiber();
      int st = ApStackValOps.get(f, ap, 2);
      check("val-hit-status", st == Abi.RETURN, "st=" + st);
      check("val-hit-flag", f.w[0] == 1, "w0=" + f.w[0]);
      check("val-hit-identical", f.r[0] == payload, "hit drift");
    }
    // Entered capture echoes like a miss, offset never read.
    {
      Fiber f = fiber();
      f.pushInfo(Stop.frame(0, 0));
      ap.entry().code.run(0, f);
      Fiber g = fiber();
      int st = ApStackValOps.get(g, ap, 2);
      check("val-entered-echo", st == Abi.RETURN && g.w[0] == 0 && g.r[0] == ap,
          "st=" + st + " w0=" + g.w[0]);
    }
    // Empty capture: zero extent, every slot faults.
    {
      ApStack empty = new ApStack(List.of());
      Fiber f = fiber();
      int st = ApStackValOps.get(f, empty, 0);
      check("val-empty-oob", st == Abi.FAULT
          && f.faultMessage() != null && f.faultMessage().contains("out of bounds"),
          "msg=" + f.faultMessage());
    }
  }

  // --- Positive (+): HeapAddr identity round-trip. ---

  private static void heapAddrRoundTrip() {
    Con payload = intBox(9);
    Addr addr = HeapAddrOps.fromValue(payload);
    check("heap-profile", addr.profile() == Addr.Profile.MANAGED, "" + addr.profile());
    check("heap-token-zero", addr.token == 0L, "token=" + addr.token);
    try {
      check("heap-to-value-identical", HeapAddrOps.toValue(addr) == payload, "drift");
    } catch (IllegalStateException refused) {
      check("heap-to-value-identical", false, "refused: " + refused.getMessage());
    }
    Fiber f = fiber();
    check("heap-any-status", HeapAddrOps.anyToAddr(f, payload) == Abi.RETURN, "st");
    Object wrapped = f.r[0];
    Fiber g = fiber();
    check("heap-any-value", wrapped instanceof Addr, "not an Addr");
    check("heap-addr-status", HeapAddrOps.addrToAny(g, wrapped) == Abi.RETURN, "st");
    check("heap-addr-identical", g.r[0] == payload, "drift");
  }

  // --- Positive (+): narrow/subword CAS truth. ---

  private static void narrowTruth() {
    try (NativeSegment segment = new NativeSegment(16)) {
      var memory = segment.segment();
      memory.set(ValueLayout.JAVA_INT.withOrder(java.nio.ByteOrder.nativeOrder()), 0, 0xAABBCCDD);
      memory.set(ValueLayout.JAVA_LONG, 8, 0x1122334455667788L);
      Addr a0 = segment.addr(0);
      // 8-bit: win stores the lane, neighbors preserved, witness zero-extends.
      long w = NarrowAddrCasOps.casWord8(a0, 0xDD, 0x11);
      check("narrow8-win-witness", w == 0xDDL, "w=" + Long.toHexString(w));
      int cover = memory.get(
          ValueLayout.JAVA_INT.withOrder(java.nio.ByteOrder.nativeOrder()), 0);
      check("narrow8-win-store", cover == 0xAABBCC11, "cover=" + Integer.toHexString(cover));
      // 8-bit loss: live witness, no store.
      long lost = NarrowAddrCasOps.casWord8(a0, 0xDD, 0x22);
      check("narrow8-loss-witness", lost == 0x11L, "w=" + Long.toHexString(lost));
      check("narrow8-loss-no-store",
          memory.get(ValueLayout.JAVA_INT.withOrder(java.nio.ByteOrder.nativeOrder()), 0)
              == 0xAABBCC11,
          "drift");
      // 8-bit truncation: low 8 bits only.
      long trunc = NarrowAddrCasOps.casWord8(a0, 0x1_11L, 0x2_22L);
      check("narrow8-trunc-win", trunc == 0x11L, "w=" + Long.toHexString(trunc));
      check("narrow8-trunc-store",
          memory.get(ValueLayout.JAVA_INT.withOrder(java.nio.ByteOrder.nativeOrder()), 0)
              == 0xAABBCC22,
          "drift");
      // 16-bit over the same cover: low-16 lane read, zero-extended witness.
      Addr a2 = segment.addr(2);
      long w16 = NarrowAddrCasOps.casWord16(a2, 0xAABBL, 0x4455L);
      check("narrow16-win-witness", w16 == 0xAABBL, "w=" + Long.toHexString(w16));
      check("narrow16-win-store",
          memory.get(ValueLayout.JAVA_INT.withOrder(java.nio.ByteOrder.nativeOrder()), 0)
              == 0x4455CC22,
          "drift");
      // 32-bit + 64-bit lanes keep single-CX semantics and adjacency.
      Addr word = segment.addr(8);
      check("narrow32-win",
          NarrowAddrCasOps.casWord32(word, 0x55667788L, 0x99AABBCCL) == 0x55667788L,
          "witness");
      check("narrow64-win",
          NarrowAddrCasOps.casWord64(segment.addr(8), 0x1122334499AABBCCL, 1L)
              == 0x1122334499AABBCCL,
          "witness");
      check("narrow64-store",
          memory.get(ValueLayout.JAVA_LONG, 8) == 1L, "drift");
    }
  }

  private static void subwordParity() {
    try (NativeSegment a = new NativeSegment(8);
        NativeSegment b = new NativeSegment(8)) {
      a.segment().set(
          ValueLayout.JAVA_INT.withOrder(java.nio.ByteOrder.nativeOrder()), 0, 0x01020304);
      b.segment().set(
          ValueLayout.JAVA_INT.withOrder(java.nio.ByteOrder.nativeOrder()), 0, 0x01020304);
      long wa = SubwordAddrCasOps.casWord8(a.addr(0), 0x04, 0xFF);
      long wb = NarrowAddrCasOps.casWord8(b.addr(0), 0x04, 0xFF);
      check("subword8-parity-witness", wa == wb && wa == 0x04L, "a=" + wa + " b=" + wb);
      check("subword8-parity-store",
          a.segment().get(ValueLayout.JAVA_INT.withOrder(java.nio.ByteOrder.nativeOrder()), 0)
              == b.segment()
                  .get(ValueLayout.JAVA_INT.withOrder(java.nio.ByteOrder.nativeOrder()), 0),
          "store drift");
      long xa = SubwordAddrCasOps.casWord16(a.addr(2), 0x0102L, 0xBE0L ^ 0xEF0L);
      long xb = NarrowAddrCasOps.casWord16(b.addr(2), 0x0102L, 0xBE0L ^ 0xEF0L);
      check("subword16-parity", xa == xb, "a=" + xa + " b=" + xb);
    }
  }

  private static void nandTruth() {
    try (NativeSegment segment = new NativeSegment(16)) {
      Addr addr = segment.addr(0);
      segment.segment().set(ValueLayout.JAVA_LONG, 0, 0b1100L);
      segment.segment().set(ValueLayout.JAVA_LONG, 8, 0x8877665544332211L);
      long witness = AtomicNandOps.addr(addr, 0b1010L, 0b1100L);
      check("nand-truth-witness", witness == 0b1100L, "w=" + witness);
      check("nand-truth-store", segment.segment().get(ValueLayout.JAVA_LONG, 0)
          == ~(0b1100L & 0b1010L), "drift");
      check("nand-adjacent-untouched",
          segment.segment().get(ValueLayout.JAVA_LONG, 8) == 0x8877665544332211L, "lane drift");
      // Single-shot loss: live witness, nothing stored.
      long live = 0x123456789ABCDEF0L;
      segment.segment().set(ValueLayout.JAVA_LONG, 0, live);
      long first = AtomicNandOps.addr(addr, 0x0F0F0F0F0F0F0F0FL, 0L);
      check("nand-loss-witness", first == live, "w=" + Long.toHexString(first));
      check("nand-loss-no-store", segment.segment().get(ValueLayout.JAVA_LONG, 0) == live,
          "drift");
    }
    ByteArray heap = ByteArrayOps.newByteArray(32);
    ByteArrayOps.atomicWriteWord(heap, 1, 0b1100L);
    long witness = AtomicNandOps.array(heap, 1, 0b1010L, 0b1100L);
    check("nand-array-witness", witness == 0b1100L, "w=" + witness);
    check("nand-array-store",
        ByteArrayOps.atomicReadWord(heap, 1) == ~(0b1100L & 0b1010L), "drift");
  }

  private static void byteArrayNarrowTruth() {
    for (String rep : new String[] {"heap", "pinned"}) {
      boolean pinned = rep.equals("pinned");
      ByteArray a = pinned ? ByteArrayOps.newPinnedByteArray(8) : ByteArrayOps.newByteArray(8);
      // int8 truth + truncation + sign-extended witness + neighbor preservation.
      long w = NarrowByteArrayCasOps.casInt8(a, 0, 0L, 0x1FFL);
      check(rep + "-int8-win", w == 0L, "w=" + w);
      check(rep + "-int8-trunc-store", (a.readInt8(0) & 0xFF) == 0xFF, "lane");
      long w2 = NarrowByteArrayCasOps.casInt8(a, 0, (byte) 0xFF, 1L);
      check(rep + "-int8-sign-witness", w2 == (byte) 0xFF, "w=" + w2);
      // int16 truth over 16-bit units; byte 0 currently holds 0x01 from the
      // sign leg above, which the neighbor cover must preserve bit-for-bit.
      long x = NarrowByteArrayCasOps.casInt16(a, 1, 0L, 0x1234L);
      check(rep + "-int16-win", x == 0L, "x=" + x);
      check(rep + "-int16-lane0-kept", (a.readInt8(0) & 0xFF) == 0x01, "neighbor drift");
      long loss = NarrowByteArrayCasOps.casInt8(a, 0, 0L, 9L);
      check(rep + "-int8-loss", loss == 0x01L, "w=" + loss);
    }
  }

  // --- Regression: contended narrow conservation. ---

  private static boolean stopWorkers(Thread first, Thread second, CountDownLatch start)
      throws InterruptedException {
    start.countDown();
    first.interrupt();
    second.interrupt();
    first.join(1_000);
    second.join(1_000);
    return !first.isAlive() && !second.isAlive();
  }

  private static void narrowContention() throws InterruptedException {
    final int perThread = 200;
    try (NativeSegment segment = new NativeSegment(8)) {
      Addr addr = segment.addr(0);
      CountDownLatch ready = new CountDownLatch(2);
      CountDownLatch start = new CountDownLatch(1);
      AtomicInteger successes = new AtomicInteger();
      AtomicReference<Throwable> failure = new AtomicReference<>();
      Runnable worker = () -> {
        ready.countDown();
        try {
          if (!start.await(2, TimeUnit.SECONDS)) {
            throw new AssertionError("contention start timed out");
          }
          int completed = 0;
          int attempts = 0;
          int expected = 0;
          while (completed < perThread && attempts < 100_000) {
            if (Thread.currentThread().isInterrupted()) {
              throw new InterruptedException("narrow worker interrupted");
            }
            attempts++;
            long witness = NarrowAddrCasOps.casWord8(addr, expected, (expected + 1) & 0xFF);
            if ((int) witness == expected) {
              completed++;
              successes.incrementAndGet();
              expected = (expected + 1) & 0xFF;
            } else {
              expected = (int) witness & 0xFF;
            }
          }
          if (completed != perThread) {
            throw new AssertionError("bounded attempts exhausted at " + completed);
          }
        } catch (Throwable thrown) {
          failure.compareAndSet(null, thrown);
        }
      };
      Thread first = new Thread(worker, "b3-narrow-1");
      Thread second = new Thread(worker, "b3-narrow-2");
      first.setDaemon(true);
      second.setDaemon(true);
      first.start();
      second.start();
      try {
        if (!ready.await(2, TimeUnit.SECONDS)) {
          stopWorkers(first, second, start);
          throw new AssertionError("workers did not become ready");
        }
        start.countDown();
        first.join(5_000);
        second.join(5_000);
        if (first.isAlive() || second.isAlive()) {
          stopWorkers(first, second, start);
          throw new AssertionError("workers exceeded bounded join");
        }
      } catch (InterruptedException interrupted) {
        stopWorkers(first, second, start);
        Thread.currentThread().interrupt();
        throw interrupted;
      }
      if (failure.get() != null) {
        throw new AssertionError("narrow worker failed", failure.get());
      }
      check("narrow-contention-successes", successes.get() == perThread * 2,
          "successes=" + successes.get());
      int lane = segment.segment().get(
              ValueLayout.JAVA_INT.withOrder(java.nio.ByteOrder.nativeOrder()), 0)
          & 0xFF;
      check("narrow-contention-final", lane == ((perThread * 2) & 0xFF),
          "lane=" + lane);
    }
  }

  // --- Positive (+): zero-allocation hot paths. ---

  private static final com.sun.management.ThreadMXBean ALLOC_MX =
      (com.sun.management.ThreadMXBean) ManagementFactory.getThreadMXBean();

  private static long allocatedBytes() {
    return ALLOC_MX.getThreadAllocatedBytes(Thread.currentThread().threadId());
  }

  /**
   * True under {@code -Xint}: the interpreter allocates (no inlining,
   * temporary boxes), so the zero-allocation legs are skipped there and
   * pinned by the default-mode run instead. Reads only the standard
   * {@code java.vm.info} property (zero flag-sprawl surface).
   */
  private static boolean interpretedMode() {
    return System.getProperty("java.vm.info", "").contains("interpreted");
  }

  private static void skip(String name, String detail) {
    System.out.println("skip b3-" + name + ": " + detail);
  }

  private static void zeroAllocVal() {
    if (interpretedMode()) {
      skip("zero-alloc-val", "interpreter allocates; pinned by default mode");
      return;
    }
    Con payload = intBox(1);
    ApStack ap = oneFrame(payload);
    Fiber f = fiber();
    Fiber g = fiber();
    for (int k = 0; k < 100_000; k++) {
      ApStackValOps.get(f, payload, 3);
      ApStackValOps.get(g, ap, 2);
    }
    // Two consecutive measured windows; only the second is asserted.
    // Tiered-JIT one-time settle artifacts are N-independent (tens of bytes
    // at most once) and land in the first window at the latest, while a
    // genuine per-call leak scales with N and fails both windows loudly.
    long firstDelta = 0;
    for (int w = 0; w < 2; w++) {
      long before = allocatedBytes();
      for (int k = 0; k < 200_000; k++) {
        ApStackValOps.get(f, payload, 3);
        ApStackValOps.get(g, ap, 2);
      }
      long delta = allocatedBytes() - before;
      if (w == 0) {
        firstDelta = delta;
      } else {
        check("zero-alloc-val", delta == 0,
            "delta=" + delta + " first=" + firstDelta);
      }
    }
  }

  private static void zeroAllocNarrow() {
    if (interpretedMode()) {
      skip("zero-alloc-narrow", "interpreter allocates; pinned by default mode");
      return;
    }
    try (NativeSegment segment = new NativeSegment(8)) {
      Addr a0 = segment.addr(0);
      for (int k = 0; k < 100_000; k++) {
        NarrowAddrCasOps.casWord8(a0, 0L, 1L);
        NarrowAddrCasOps.casWord8(a0, 1L, 0L);
        NarrowAddrCasOps.casWord16(a0, 0L, 1L);
        NarrowAddrCasOps.casWord16(a0, 1L, 0L);
        NarrowAddrCasOps.casWord32(a0, 0L, 1L);
      }
      // Two consecutive measured windows; only the second is asserted
      // (settle rationale as in zeroAllocVal).
      long firstDelta = 0;
      for (int w = 0; w < 2; w++) {
        long before = allocatedBytes();
        for (int k = 0; k < 200_000; k++) {
          NarrowAddrCasOps.casWord8(a0, 0L, 1L);
          NarrowAddrCasOps.casWord8(a0, 1L, 0L);
          NarrowAddrCasOps.casWord16(a0, 0L, 1L);
          NarrowAddrCasOps.casWord16(a0, 1L, 0L);
          NarrowAddrCasOps.casWord32(a0, 0L, 1L);
        }
        long delta = allocatedBytes() - before;
        if (w == 0) {
          firstDelta = delta;
        } else {
          check("zero-alloc-narrow", delta == 0,
              "delta=" + delta + " first=" + firstDelta);
        }
      }
    }
  }

  // --- Negative (-): fail-closed refusals. ---

  private static void negativeVal() {
    try {
      ApStackValOps.get(fiber(), null, 0);
      check("neg-val-null-closure", false, "admitted");
    } catch (NullPointerException expected) {
      check("neg-val-null-closure",
          expected.getMessage() != null && expected.getMessage().contains("getApStackVal#"),
          "" + expected.getMessage());
    }
    try {
      ApStackValOps.get(null, intBox(1), 0);
      check("neg-val-null-fiber", false, "admitted");
    } catch (NullPointerException expected) {
      check("neg-val-null-fiber",
          expected.getMessage() != null && expected.getMessage().contains("getApStackVal#"),
          "" + expected.getMessage());
    }
    ApStack ap = oneFrame(intBox(2));
    Fiber f = fiber();
    check("neg-val-negative",
        ApStackValOps.get(f, ap, -1) == Abi.FAULT
            && f.faultMessage().contains("getApStackVal#")
            && f.faultMessage().contains("negative"),
        "" + f.faultMessage());
    Fiber g = fiber();
    check("neg-val-header",
        ApStackValOps.get(g, ap, 0) == Abi.FAULT && g.faultMessage().contains("header slot"),
        "" + g.faultMessage());
    Fiber h = fiber();
    check("neg-val-word",
        ApStackValOps.get(h, ap, 1) == Abi.FAULT && h.faultMessage().contains("word-lane slot"),
        "" + h.faultMessage());
    Fiber o = fiber();
    check("neg-val-oob",
        ApStackValOps.get(o, ap, 3) == Abi.FAULT && o.faultMessage().contains("out of bounds"),
        "" + o.faultMessage());
  }

  private static void negativeNarrow() {
    refuses("neg-narrow-null8", IllegalStateException.class,
        () -> NarrowAddrCasOps.casWord8(null, 0, 1));
    refuses("neg-narrow-pure8", IllegalStateException.class,
        () -> NarrowAddrCasOps.casWord8(Addr.pure(0), 0, 1));
    refuses("neg-narrow-static8", IllegalStateException.class,
        () -> NarrowAddrCasOps.casWord8(Addr.staticBytes(new byte[8]), 0, 1));
    refuses("neg-narrow-null32", IllegalStateException.class,
        () -> NarrowAddrCasOps.casWord32(null, 0, 1));
    try (NativeSegment segment = new NativeSegment(8)) {
      refuses("neg-narrow-oob8", IndexOutOfBoundsException.class,
          () -> NarrowAddrCasOps.casWord8(segment.addr(8), 0, 1));
      refuses("neg-narrow-negative8", IndexOutOfBoundsException.class,
          () -> NarrowAddrCasOps.casWord8(segment.addr(-1), 0, 1));
      refuses("neg-narrow-unaligned16", IndexOutOfBoundsException.class,
          () -> NarrowAddrCasOps.casWord16(segment.addr(1), 0, 1));
      refuses("neg-narrow-oob32", IndexOutOfBoundsException.class,
          () -> NarrowAddrCasOps.casWord32(segment.addr(5), 0, 1));
      refuses("neg-narrow-unaligned32", IndexOutOfBoundsException.class,
          () -> NarrowAddrCasOps.casWord32(segment.addr(2), 0, 1));
    }
    NativeSegment closed = new NativeSegment(8);
    Addr stale = closed.addr(0);
    closed.close();
    refuses("neg-narrow-closed8", IllegalStateException.class,
        () -> NarrowAddrCasOps.casWord8(stale, 0, 1));
    NativeSegment readOnly =
        NativeSegment.readOnlyCString(new byte[] {1, 2, 3, 4, 5, 6, 7, 8});
    refuses("neg-narrow-readonly8", IllegalStateException.class,
        () -> NarrowAddrCasOps.casWord8(readOnly.addr(0), 0, 1));
    refuses("neg-nand-readonly", IllegalStateException.class,
        () -> AtomicNandOps.addr(readOnly.addr(0), 1L, 0L));
    // Frozen arrays refuse; null/wrong-type carriers refuse; OOB refuses.
    ByteArray frozen = ByteArrayOps.freeze(ByteArrayOps.newByteArray(16));
    refuses("neg-narrow-frozen8", IllegalStateException.class,
        () -> NarrowByteArrayCasOps.casInt8(frozen, 0, 0, 1));
    refuses("neg-narrow-frozen16", IllegalStateException.class,
        () -> NarrowByteArrayCasOps.casInt16(frozen, 0, 0, 1));
    refuses("neg-narrow-null-ba", IllegalArgumentException.class,
        () -> NarrowByteArrayCasOps.casInt8(null, 0, 0, 1));
    refuses("neg-narrow-wrongtype-ba", IllegalArgumentException.class,
        () -> NarrowByteArrayCasOps.casInt8("x", 0, 0, 1));
    ByteArray heap = ByteArrayOps.newByteArray(8);
    refuses("neg-narrow-oob-ba8", IndexOutOfBoundsException.class,
        () -> NarrowByteArrayCasOps.casInt8(heap, 8, 0, 1));
    refuses("neg-narrow-oob-ba16", IndexOutOfBoundsException.class,
        () -> NarrowByteArrayCasOps.casInt16(heap, 4, 0, 1));
    refuses("neg-nand-frozen", IllegalStateException.class,
        () -> AtomicNandOps.array(frozen, 0, 1L, 0L));
  }

  private static void negativeHeap() {
    refuses("neg-heap-from-null", IllegalStateException.class,
        () -> HeapAddrOps.fromValue(null));
    refuses("neg-heap-from-pure", IllegalStateException.class,
        () -> HeapAddrOps.fromValue(Addr.pure(0)));
    refuses("neg-heap-from-numeric", IllegalStateException.class,
        () -> HeapAddrOps.fromValue("not-a-closure"));
    refuses("neg-heap-to-null", IllegalStateException.class,
        () -> HeapAddrOps.toValue(null));
    refuses("neg-heap-to-pure", IllegalStateException.class,
        () -> HeapAddrOps.toValue(Addr.pure(0)));
    Fiber f = fiber();
    check("neg-heap-any-fault",
        HeapAddrOps.anyToAddr(f, "x") == Abi.FAULT && f.faultMessage().contains("anyToAddr#"),
        "" + f.faultMessage());
    Fiber g = fiber();
    check("neg-heap-addr-carrier-fault",
        HeapAddrOps.addrToAny(g, "x") == Abi.FAULT && g.faultMessage().contains("addrToAny#"),
        "" + g.faultMessage());
    try {
      HeapAddrOps.anyToAddr(null, intBox(1));
      check("neg-heap-null-fiber-any", false, "admitted");
    } catch (NullPointerException expected) {
      check("neg-heap-null-fiber-any", true);
    }
    try {
      HeapAddrOps.addrToAny(null, Addr.pure(0));
      check("neg-heap-null-fiber-addr", false, "admitted");
    } catch (NullPointerException expected) {
      check("neg-heap-null-fiber-addr", true);
    }
  }

  public static void main(String[] args) throws Exception {
    // Prime the per-thread allocation counter once so first-use service init
    // never lands inside a measured zero-alloc window below.
    allocatedBytes();
    sizeOracle();
    apStackApply();
    valEchoAndHit();
    heapAddrRoundTrip();
    narrowTruth();
    subwordParity();
    nandTruth();
    byteArrayNarrowTruth();
    narrowContention();
    zeroAllocVal();
    zeroAllocNarrow();
    negativeVal();
    negativeNarrow();
    negativeHeap();
    if (!FAILURES.isEmpty()) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
    System.out.println("b3-apstack-cas checks " + passed);
  }
}
