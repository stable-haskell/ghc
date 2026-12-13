// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.rts.Abi;
import ghcjvm.rts.Con;
import ghcjvm.rts.Info;
import ghcjvm.rts.RtsSwitchPoints;
import java.lang.reflect.AccessFlag;
import java.lang.classfile.ClassFile;
import java.lang.classfile.ClassModel;
import java.lang.classfile.CodeElement;
import java.lang.classfile.Instruction;
import java.lang.classfile.Label;
import java.lang.classfile.MethodModel;
import java.lang.classfile.instruction.BranchInstruction;
import java.lang.reflect.Modifier;
import java.util.ArrayList;
import java.util.IdentityHashMap;
import java.util.List;
import java.util.Map;

/**
 * Wave 16-6 check (TODO line 58, C2 escape-analysis restoration): {@code
 * Con.boxInt}/{@code boxChar} keep their {@code INTLIKE}/{@code CHARLIKE}
 * zero-allocation sharing with the 384/256-entry lazy fill loops outlined
 * into cold {@code initIntCacheSlow}/{@code initCharCacheSlow} helpers and
 * concrete {@code Con.W1} siblings ({@code boxIntW1}/{@code boxCharW1}) for
 * generated code, while dynamic {@code I#}/{@code C#} payloads compile to a
 * direct {@code new Con.W1(info, w0)} that HotSpot C2 fully scalar-replaces.
 *
 * <p>What is proven here, and how:
 *
 * <ul>
 *   <li>Bytecode shape (Class-File API over {@code Con.class}): {@code
 *   boxInt}/{@code boxChar} contain no backward branch (the fill loop is
 *   gone from the hot seam), while {@code initIntCacheSlow}/{@code
 *   initCharCacheSlow} exist as {@code private static} helpers returning
 *   {@code Con$W1[]} and each contains the loop's backward branch.</li>
 *   <li>Cache semantics: in-range literals share one box across {@code
 *   boxInt}/{@code boxIntW1} (and {@code boxChar}/{@code boxCharW1}),
 *   carry the right payload and descriptor, stay zero-allocation in a
 *   tight loop, and out-of-range payloads (plus null/non-like
 *   descriptors) allocate fresh carriers every call.</li>
 *   <li>Scalar replacement: a tight loop over {@code new Con.W1(info, i)}
 *   (exactly the bytecode Codegen now emits for dynamic {@code I#})
 *   allocates near-zero bytes per iteration once C2 warms up
 *   (ThreadMXBean thread-allocated bytes, minimum over measured rounds,
 *   far below the 24+ bytes one retained box costs).</li>
 *   <li>CHA isolation: every {@code Con} shape stays {@code sealed} with
 *   exactly one permitted subclass (its {@code CompactOwned} carrier),
 *   every {@code CompactOwned} carrier is {@code final} under a
 *   package-private top class, and {@code SP_NO_COMPACT_REGIONS} still
 *   holds in a standard run (no compact operation executed), so CHA sees
 *   only the normal {@code Con} classes.</li>
 * </ul>
 */
public final class Wave16ConBoxEscapeCheck {
  private Wave16ConBoxEscapeCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();

  /** Callable from a harness; returns failure count. */
  public static int run() {
    FAILURES.clear();
    outlinedSeam();
    cacheSharing();
    scalarReplacement();
    chaIsolation();
    return FAILURES.size();
  }

  public static void main(String[] args) throws Exception {
    int n = run();
    System.out.println("wave16-conbox-cases " + n);
    if (n != 0) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
  }

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (!ok) {
      FAILURES.add(name);
    }
  }

  /** Canonical boxed-Int descriptor (W12-0 identity). */
  private static final Info INT_INFO = Info.constructor(
      "GHC.Internal.Types.I#", 1, new byte[] {Abi.REP_WORD}, new String[] {"word"});
  /** Canonical boxed-Char descriptor (W12-0 identity). */
  private static final Info CHAR_INFO = Info.constructor(
      "GHC.Internal.Types.C#", 1, new byte[] {Abi.REP_WORD}, new String[] {"word"});
  /** Neutral one-word descriptor (never INTLIKE/CHARLIKE). */
  private static final Info WORD_INFO =
      Info.constructor("Escape.Word", 1, new byte[] {Abi.REP_WORD}, new String[] {"word"});

  // ------------------------------------------------------- bytecode outline

  private static byte[] conBytes() throws Exception {
    try (var in = Wave16ConBoxEscapeCheck.class.getResourceAsStream("/ghcjvm/rts/Con.class")) {
      if (in == null) {
        throw new IllegalStateException("ghcjvm/rts/Con.class not on classpath");
      }
      return in.readAllBytes();
    }
  }

  private static MethodModel findMethod(ClassModel cm, String name) {
    for (MethodModel mm : cm.methods()) {
      if (mm.methodName().stringValue().equals(name)) {
        return mm;
      }
    }
    return null;
  }

  /**
   * True when the method body contains a branch to an earlier bytecode
   * offset (the loop back-edge). Offsets accumulate {@link
   * Instruction#sizeInBytes} over the element list; labels occupy zero
   * bytes.
   */
  private static boolean hasBackwardBranch(MethodModel mm) {
    var code = mm.code();
    if (code.isEmpty()) {
      return false;
    }
    List<CodeElement> els = new ArrayList<>(code.get().elementList());
    Map<CodeElement, Integer> off = new IdentityHashMap<>();
    Map<Label, Integer> labelOff = new IdentityHashMap<>();
    int pos = 0;
    for (CodeElement el : els) {
      off.put(el, pos);
      if (el instanceof Label l) {
        labelOff.put(l, pos);
      } else if (el instanceof Instruction i) {
        pos += i.sizeInBytes();
      }
    }
    for (CodeElement el : els) {
      if (el instanceof BranchInstruction b) {
        Integer target = labelOff.get(b.target());
        if (target != null && target <= off.get(el)) {
          return true;
        }
      }
    }
    return false;
  }

  private static void outlinedSeam() {
    try {
      ClassModel cm = ClassFile.of().parse(conBytes());
      MethodModel boxInt = findMethod(cm, "boxInt");
      MethodModel boxChar = findMethod(cm, "boxChar");
      MethodModel boxIntW1 = findMethod(cm, "boxIntW1");
      MethodModel boxCharW1 = findMethod(cm, "boxCharW1");
      MethodModel initInt = findMethod(cm, "initIntCacheSlow");
      MethodModel initChar = findMethod(cm, "initCharCacheSlow");
      check("conbox-seam-present",
          boxInt != null && boxChar != null && boxIntW1 != null && boxCharW1 != null
              && initInt != null && initChar != null,
          "missing seam method");
      if (boxInt == null || boxChar == null || boxIntW1 == null || boxCharW1 == null
          || initInt == null || initChar == null) {
        return;
      }
      check("conbox-hot-noloop-int", !hasBackwardBranch(boxInt), "boxInt still loops");
      check("conbox-hot-noloop-char", !hasBackwardBranch(boxChar), "boxChar still loops");
      check("conbox-hot-noloop-intw1", !hasBackwardBranch(boxIntW1), "boxIntW1 loops");
      check("conbox-hot-noloop-charw1", !hasBackwardBranch(boxCharW1), "boxCharW1 loops");
      check("conbox-slow-int",
          initInt.flags().has(AccessFlag.PRIVATE) && initInt.flags().has(AccessFlag.STATIC)
              && hasBackwardBranch(initInt),
          "initIntCacheSlow not a cold loop helper");
      check("conbox-slow-char",
          initChar.flags().has(AccessFlag.PRIVATE) && initChar.flags().has(AccessFlag.STATIC)
              && hasBackwardBranch(initChar),
          "initCharCacheSlow not a cold loop helper");
    } catch (Throwable t) {
      check("conbox-seam-shape", false, String.valueOf(t));
    }
  }

  // ------------------------------------------------------- cache semantics

  private static com.sun.management.ThreadMXBean allocationBean() {
    return ConBoxAllocationBean.HOLDER;
  }

  /** Lazily initialized and cached: resolving the MXBean allocates. */
  private static final class ConBoxAllocationBean {
    static final com.sun.management.ThreadMXBean HOLDER =
        java.lang.management.ManagementFactory.getPlatformMXBean(
            com.sun.management.ThreadMXBean.class);
  }

  private static void cacheSharing() {
    try {
      if (!allocationBean().isThreadAllocatedMemorySupported()) {
        check("conbox-alloc-supported", false, "thread allocated memory unsupported");
        return;
      }
      // In-range identity, shared across the abstract and concrete seams.
      check("conbox-int-identity",
          Con.boxInt(INT_INFO, 5L) == Con.boxInt(INT_INFO, 5L), "no sharing");
      check("conbox-intw1-identity",
          Con.boxIntW1(INT_INFO, 5L) == Con.boxIntW1(INT_INFO, 5L), "no sharing");
      check("conbox-int-cross",
          Con.boxInt(INT_INFO, 5L) == Con.boxIntW1(INT_INFO, 5L), "seams diverge");
      check("conbox-int-type",
          Con.boxInt(INT_INFO, 5L) instanceof Con.W1
              && ((Con.W1) Con.boxInt(INT_INFO, -5L)).w0 == -5L,
          "payload drift");
      check("conbox-int-info", Con.boxIntW1(INT_INFO, 5L).info == INT_INFO, "info drift");
      check("conbox-int-lo", Con.boxIntW1(INT_INFO, -128L) == Con.boxInt(INT_INFO, -128L),
          "lo edge");
      check("conbox-int-hi", Con.boxIntW1(INT_INFO, 255L) == Con.boxInt(INT_INFO, 255L),
          "hi edge");
      check("conbox-char-identity",
          Con.boxChar(CHAR_INFO, 65L) == Con.boxChar(CHAR_INFO, 65L), "no sharing");
      check("conbox-charw1-cross",
          Con.boxChar(CHAR_INFO, 65L) == Con.boxCharW1(CHAR_INFO, 65L), "seams diverge");
      check("conbox-char-lo", Con.boxCharW1(CHAR_INFO, 0L) == Con.boxChar(CHAR_INFO, 0L),
          "lo edge");
      check("conbox-char-hi", Con.boxCharW1(CHAR_INFO, 255L) == Con.boxChar(CHAR_INFO, 255L),
          "hi edge");
      // Out of range (and off-seam descriptors) allocate fresh carriers.
      check("conbox-int-above",
          Con.boxInt(INT_INFO, 256L) != Con.boxInt(INT_INFO, 256L)
              && Con.boxIntW1(INT_INFO, 256L) != Con.boxIntW1(INT_INFO, 256L),
          "above shared?!");
      check("conbox-int-below",
          Con.boxInt(INT_INFO, -129L) != Con.boxInt(INT_INFO, -129L), "below shared?!");
      check("conbox-char-above",
          Con.boxChar(CHAR_INFO, 256L) != Con.boxChar(CHAR_INFO, 256L), "above shared?!");
      check("conbox-char-neg",
          Con.boxChar(CHAR_INFO, -1L) != Con.boxChar(CHAR_INFO, -1L), "negative shared?!");
      check("conbox-neutral-fresh",
          Con.boxInt(WORD_INFO, 7L) != Con.boxInt(WORD_INFO, 7L)
              && Con.boxInt(WORD_INFO, 7L) instanceof Con.W1,
          "neutral aliased?!");
      Con nullBox = Con.boxInt(null, 9L);
      check("conbox-null-fresh",
          nullBox instanceof Con.W1 w && w.w0 == 9L && w.info == null, "null mishandled");
      // Zero allocation on in-range hits through either seam.
      for (long v = -128; v <= 255; v++) {
        Con.boxInt(INT_INFO, v);
        Con.boxIntW1(INT_INFO, v);
      }
      for (long c = 0; c <= 255; c++) {
        Con.boxChar(CHAR_INFO, c);
        Con.boxCharW1(CHAR_INFO, c);
      }
      int n = 200_000;
      // Warm rounds: drive every seam hot so first-hot-use profiling
      // (MethodData) and JIT settling land here, not in the measured leg
      // (Wave12 settleLoop discipline).
      for (int round = 0; round < 3; round++) {
        long warm = 0;
        for (int i = 0; i < n; i++) {
          warm += ((Con.W1) Con.boxInt(INT_INFO, (long) (i & 0xFF))).w0;
          warm += Con.boxIntW1(INT_INFO, (long) (i % 384) - 128L).w0;
          warm += ((Con.W1) Con.boxChar(CHAR_INFO, (long) (i & 0xFF))).w0;
          warm += Con.boxCharW1(CHAR_INFO, (long) (i & 0xFF)).w0;
        }
        if (warm == 0x12345678L) {
          System.out.println("unreachable");
        }
      }
      // Sacrificial read: the first thread-allocated-bytes query settles
      // per-thread accounting structures; only the second read baselines.
      allocationBean().getCurrentThreadAllocatedBytes();
      long before = allocationBean().getCurrentThreadAllocatedBytes();
      long sum = 0;
      for (int i = 0; i < n; i++) {
        sum += ((Con.W1) Con.boxInt(INT_INFO, (long) (i & 0xFF))).w0;
        sum += Con.boxIntW1(INT_INFO, (long) (i % 384) - 128L).w0;
        sum += ((Con.W1) Con.boxChar(CHAR_INFO, (long) (i & 0xFF))).w0;
        sum += Con.boxCharW1(CHAR_INFO, (long) (i & 0xFF)).w0;
      }
      long delta = allocationBean().getCurrentThreadAllocatedBytes() - before;
      check("conbox-cached-zero-alloc", delta == 0L, "delta=" + delta + " sum=" + sum);
    } catch (Throwable t) {
      check("conbox-cache-shape", false, String.valueOf(t));
    }
  }

  // ------------------------------------------------- scalar replacement

  /**
   * Exactly the allocation Codegen now emits for a dynamic {@code I#}:
   * an un-aliased {@code new Con.W1(info, w0)} whose only use is the
   * payload read. C2 scalar-replaces the box once warmed up.
   */
  private static long consumeFreshW1(Info info, int n) {
    long sum = 0;
    for (int i = 0; i < n; i++) {
      sum += new Con.W1(info, (long) i).w0;
    }
    return sum;
  }

  private static void scalarReplacement() {
    try {
      com.sun.management.ThreadMXBean bean = allocationBean();
      if (!bean.isThreadAllocatedMemorySupported()) {
        check("conbox-ea-alloc-supported", false, "thread allocated memory unsupported");
        return;
      }
      Info info = Info.constructor(
          "GHC.Internal.Types.I#", 1, new byte[] {Abi.REP_WORD}, new String[] {"word"});
      // Warmup: drive C2 compilation (and escape analysis) of the loop.
      long expect = 0;
      int warmN = 20_000;
      for (int r = 0; r < 200; r++) {
        expect = consumeFreshW1(info, warmN);
      }
      long want = (long) warmN * (warmN - 1L) / 2L;
      check("conbox-ea-exact", expect == want, "expect=" + expect + " want=" + want);
      // Measure the minimum over several rounds: JIT state only improves,
      // so the minimum filters warmup and sampling noise.
      int n = 1_000_000;
      long minDelta = Long.MAX_VALUE;
      long got = 0;
      for (int r = 0; r < 5; r++) {
        long before = bean.getCurrentThreadAllocatedBytes();
        got = consumeFreshW1(info, n);
        long delta = bean.getCurrentThreadAllocatedBytes() - before;
        if (delta < minDelta) {
          minDelta = delta;
        }
      }
      long wantN = (long) n * (n - 1L) / 2L;
      check("conbox-ea-exact-measured", got == wantN, "got=" + got + " want=" + wantN);
      // One retained 24-byte box per iteration would cost n * 24 bytes;
      // allow up to 8 bytes/iter of residual noise (scalar replacement
      // lands at ~0).
      double perIter = (double) minDelta / (double) n;
      check("conbox-ea-near-zero", minDelta <= 8L * n,
          "minDelta=" + minDelta + " perIter=" + perIter);
    } catch (Throwable t) {
      check("conbox-ea-shape", false, String.valueOf(t));
    }
  }

  // ------------------------------------------------------- CHA isolation

  private static void chaIsolation() {
    try {
      // W25 adds the wide-flat W3R1/R5..R8 carriers (each sealed with
      // exactly one CompactOwned mirror, like every older flat shape).
      String[] shapes = {"C0", "W1", "W2", "R1", "R2", "W1R1", "R3", "R4", "W1R2", "W2R1", "W2R2",
          "W2R3", "W3R1", "R5", "R6", "R7", "R8", "ConN"};
      for (String shape : shapes) {
        Class<?> cls = Class.forName("ghcjvm.rts.Con$" + shape);
        boolean sealed = cls.isSealed();
        Class<?>[] permitted = cls.getPermittedSubclasses();
        boolean singleCarrier = sealed && permitted != null && permitted.length == 1
            && permitted[0].getName().equals("ghcjvm.rts.CompactOwned$" + shape);
        check("conbox-sealed-" + shape, singleCarrier,
            "sealed=" + sealed + " permitted=" + java.util.Arrays.toString(permitted));
      }
      Class<?> owned = Class.forName("ghcjvm.rts.CompactOwned");
      check("conbox-owned-package-private",
          !Modifier.isPublic(owned.getModifiers()) && Modifier.isFinal(owned.getModifiers()),
          Modifier.toString(owned.getModifiers()));
      boolean allFinal = true;
      for (Class<?> nested : owned.getDeclaredClasses()) {
        if (!Modifier.isFinal(nested.getModifiers())) {
          allFinal = false;
        }
      }
      check("conbox-owned-final", allFinal && owned.getDeclaredClasses().length == shapes.length,
          "count=" + owned.getDeclaredClasses().length);
      // No compact operation ran in this standard check: CHA keeps seeing
      // only the normal Con classes.
      check("conbox-sp-no-compact", RtsSwitchPoints.isNoCompactRegions(), "compact ran?!");
    } catch (Throwable t) {
      check("conbox-cha-shape", false, String.valueOf(t));
    }
  }
}
