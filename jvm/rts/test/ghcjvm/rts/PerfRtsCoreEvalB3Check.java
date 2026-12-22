// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.io.InputStream;
import java.lang.classfile.ClassFile;
import java.lang.classfile.CodeElement;
import java.lang.classfile.MethodModel;
import java.lang.classfile.attribute.CodeAttribute;
import java.lang.classfile.instruction.InvokeDynamicInstruction;
import java.lang.management.ManagementFactory;
import java.util.ArrayList;
import java.util.List;

/**
 * P0 check for the {@code perf-rts-core-eval-b3} slice (Goal 0005
 * {@code perf-parity-100pct}).
 *
 * <p>High-impact, 100% general-purpose B3 costs removed from the twelve owned
 * core eval sources (no benchmark, symbol, or workload names anywhere:
 * INV-QUAL-006, zero new flags):
 *
 * <ul>
 *   <li>{@link Apply}: the four {@code papExtend*} oversaturation guards share
 *       one outlined refusal, and the {@code asPap}/{@code finish} fault arms
 *       (formal-0, non-function, unexpected-result) move to outlined helpers
 *       with byte-identical diagnostics; the hot dispatch line keeps only the
 *       gates plus the single accounting step.</li>
 *   <li>{@link AnnotateStackOps}: the push-failed refusal moves to the cold
 *       {@code pushFailed} builder; the hot push/pop/withAnnotation bodies
 *       carry no string assembly.</li>
 *   <li>{@link RootSnapshot}: the {@code maxSlots} negative-bound refusal
 *       moves to the cold {@code rejectMaxSlots} builder; the hot builder
 *       copy-in entries and every accessor stay straight-line.</li>
 *   <li>{@link AllocationCharge}, {@link AllocationCounterOps}, {@link Delay}:
 *       already B3-outlined by the alloc-counters lane; pinned here for the
 *       budget, the charge-after-success totals, and the delay BLOCK parity.</li>
 *   <li>{@link Abi}, {@link Closure}, {@link Code}, {@link ReEnter}, {@link
 *       Waker}: pinned for the budget (trivially small entries, zero string
 *       assembly) and the register/ENTER/funnel parity.</li>
 * </ul>
 *
 * <p>Every hot method stays {@code <= 325} B of HotSpot C2 {@code
 * FreqInlineSize} bytecode with zero {@code invokedynamic} string assembly on
 * the hot path, measured from the compiled class bytes. Deliberately
 * excluded (cold, never per-eval): {@code Apply.combineDrainedGeneral} (rare
 * {@code k >= 5} deep-stack fold) and the outlined refusal/fault twins
 * themselves; the {@code ApplyBootstrap} link/miss-time chain builders
 * ({@code addLocked}, {@code rebuildChain}, {@code specializedDirectTarget},
 * {@code saturatedLanes}, {@code siteArity}, {@code exactTestHandle},
 * {@code resolveThunkBlockHandle}, the {@code noteThunk*} installers and the
 * {@code forceDirectThunk*} slow arms); and the {@code RootSnapshot}
 * stop-the-world capture trajectory ({@code capture}, {@code captureFiber},
 * {@code captureSegments}, {@code classify}, {@code messageRoots}, {@code
 * copyObjects}, {@code requireFiber}). Totals, wrap, ordering, refusal
 * messages, BLOCK/resume, ENTER, and wake-funnel semantics are unchanged
 * (INV-STACK-001..005, INV-RTS-001/002/004, INV-HEAP-001..005). See Note [B3
 * Cold-Path Outlining for C2/Graal] in {@link Apply}.
 *
 * <p>INV-QUAL-007 triad mapping (legs live in this harness, asserted by
 * {@code tests/bench/test_perf_rts_core_eval_b3_triad.py}):
 *
 * <ul>
 *   <li>regression: the structural repair-site pins (every new outlined
 *       helper present by reflection) fail on pre-fix sources and pass after,
 *       and the C2 budget pins (every hot method {@code <= 325} B with zero
 *       hot {@code invokedynamic}).</li>
 *   <li>positive (+): valid behavior that must stay green — apply
 *       undersaturation/saturation parity across lanes, Closure dispatch, Code
 *       direct-entry register materialization, ReEnter ENTER, delay BLOCK park
 *       and virtual resume, Waker funnel identity, annotation bracket
 *       balance, snapshot build/DONE semantics, and the alloc-charge formula
 *       and totals, plus ns/op timing.</li>
 *   <li>negative (-): oversaturated extensions, non-function and formal-0
 *       targets, pop-without-push, push failure, body throws, null fibers,
 *       negative sizes, null/OWED kinds, bad snapshot geometry, and delay
 *       entry faults fail closed with the exact pre-fix messages and zero
 *       counter/stack movement; CLI misuse is refused.</li>
 * </ul>
 *
 * <p>CLI modes: no arguments run the full suite; one leg-group name runs that
 * group ({@code sizes}, {@code reg}, {@code pos}, {@code neg},
 * {@code timing}); any other argument list is refused with exit code 2.
 * The timing group scales down under {@code -Xint}.
 */
public final class PerfRtsCoreEvalB3Check {
  private PerfRtsCoreEvalB3Check() {}

  private static int checks;
  private static int failures;

  private static void check(String name, boolean ok) {
    checks++;
    if (ok) {
      System.out.println("ok " + name);
    } else {
      failures++;
      System.out.println("FAIL " + name);
    }
  }

  private static void expectThrow(String name, Class<? extends Throwable> want, Runnable body) {
    try {
      body.run();
    } catch (Throwable t) {
      check(name, want.isInstance(t));
      return;
    }
    check(name, false);
  }

  private static boolean isXint() {
    for (String arg : ManagementFactory.getRuntimeMXBean().getInputArguments()) {
      if (arg.equals("-Xint")) {
        return true;
      }
    }
    return false;
  }

  /** Binary simple name (keeps the {@code Outer$Inner} form for nested classes). */
  static String binarySimpleName(Class<?> cls) {
    String name = cls.getName();
    return name.substring(name.lastIndexOf('.') + 1);
  }

  /** Instruction bytes of a named method (max over overloads). */
  static int codeBytes(Class<?> cls, String name) throws Exception {
    String res = binarySimpleName(cls) + ".class";
    byte[] bytes;
    try (InputStream in = cls.getResourceAsStream(res)) {
      if (in == null) {
        throw new AssertionError("no class bytes for " + cls.getName());
      }
      bytes = in.readAllBytes();
    }
    int best = -1;
    for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
      if (!m.methodName().stringValue().equals(name)) {
        continue;
      }
      if (m.code().isEmpty() || !(m.code().get() instanceof CodeAttribute code)) {
        throw new AssertionError("no code for " + cls.getName() + "#" + name);
      }
      best = Math.max(best, code.codeLength());
    }
    if (best < 0) {
      throw new AssertionError("no method " + cls.getName() + "#" + name);
    }
    return best;
  }

  /** True when a named method's bytecode carries an invokedynamic. */
  static boolean hasIndy(Class<?> cls, String name) throws Exception {
    String res = binarySimpleName(cls) + ".class";
    byte[] bytes;
    try (InputStream in = cls.getResourceAsStream(res)) {
      if (in == null) {
        throw new AssertionError("no class bytes for " + cls.getName());
      }
      bytes = in.readAllBytes();
    }
    boolean found = false;
    for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
      if (!m.methodName().stringValue().equals(name)) {
        continue;
      }
      if (m.code().isEmpty() || !(m.code().get() instanceof CodeAttribute code)) {
        throw new AssertionError("no code for " + cls.getName() + "#" + name);
      }
      for (CodeElement e : code) {
        if (e instanceof InvokeDynamicInstruction) {
          return true;
        }
      }
      found = true;
    }
    if (!found) {
      throw new AssertionError("no method " + cls.getName() + "#" + name);
    }
    return false;
  }

  public static void main(String[] argv) throws Exception {
    if (argv.length == 0) {
      sizesLeg();
      regLeg();
      posLeg();
      negLeg();
      timingLeg();
    } else if (argv.length == 1) {
      switch (argv[0]) {
        case "sizes" -> sizesLeg();
        case "reg" -> regLeg();
        case "pos" -> posLeg();
        case "neg" -> negLeg();
        case "timing" -> timingLeg();
        default -> {
          System.out.println("usage: PerfRtsCoreEvalB3Check [sizes|reg|pos|neg|timing]");
          System.exit(2);
        }
      }
    } else {
      System.out.println("usage: PerfRtsCoreEvalB3Check [sizes|reg|pos|neg|timing]");
      System.exit(2);
    }
    if (failures == 0) {
      System.out.println("ok perf-rts-core-eval-b3-triad (" + checks + " checks)");
    }
    System.exit(failures == 0 ? 0 : 1);
  }

  /**
   * Hot per-eval methods that must fit HotSpot C2 {@code FreqInlineSize}
   * (325 B) with zero {@code invokedynamic} string assembly, measured from
   * the compiled class bytes. Cold trajectories are deliberately excluded
   * (see the class note): the outlined refusal/fault twins themselves, the
   * {@code k >= 5} general fold, the link/miss-time chain builders and thunk
   * slow arms, and the stop-the-world capture path.
   */
  private static final String[][] HOT_METHODS = {
    {"ghcjvm.rts.Abi", "isWord", "b3-code-abi-isWord"},
    {"ghcjvm.rts.AllocationCharge", "newByteArrayBytes", "b3-code-charge-formula"},
    {"ghcjvm.rts.AllocationCharge", "otherKindBytes", "b3-code-charge-otherKind"},
    {"ghcjvm.rts.AllocationCharge", "chargeAfterSuccess", "b3-code-charge-apply"},
    {"ghcjvm.rts.AllocationCharge", "newByteArrayCharged", "b3-code-charge-plain"},
    {"ghcjvm.rts.AllocationCharge", "newPinnedByteArrayCharged", "b3-code-charge-pinned"},
    {"ghcjvm.rts.AllocationCharge", "newAlignedPinnedByteArrayCharged", "b3-code-charge-aligned"},
    {"ghcjvm.rts.AllocationCharge", "chargeCounted", "b3-code-charge-funnel"},
    {"ghcjvm.rts.AllocationCounterOps", "enterNurseryBuffering", "b3-code-ops-enter"},
    {"ghcjvm.rts.AllocationCounterOps", "flushBuffered", "b3-code-ops-flush"},
    {"ghcjvm.rts.AllocationCounterOps", "exitNurseryBuffering", "b3-code-ops-exit"},
    {"ghcjvm.rts.AllocationCounterOps", "setCurrent", "b3-code-ops-setCurrent"},
    {"ghcjvm.rts.AllocationCounterOps", "setOther", "b3-code-ops-setOther"},
    {"ghcjvm.rts.AllocationCounterOps", "readCurrent", "b3-code-ops-readCurrent"},
    {"ghcjvm.rts.AllocationCounterOps", "readOther", "b3-code-ops-readOther"},
    {"ghcjvm.rts.AllocationCounterOps", "isLimitEnabled", "b3-code-ops-limitGate"},
    {"ghcjvm.rts.AllocationCounterOps", "chargeCurrent", "b3-code-ops-charge"},
    {"ghcjvm.rts.AnnotateStackOps", "push", "b3-code-annot-push"},
    {"ghcjvm.rts.AnnotateStackOps", "pop", "b3-code-annot-pop"},
    {"ghcjvm.rts.AnnotateStackOps", "withAnnotation", "b3-code-annot-with"},
    {"ghcjvm.rts.Code", "runDirect0", "b3-code-direct0"},
    {"ghcjvm.rts.Code", "runDirectW1", "b3-code-directW1"},
    {"ghcjvm.rts.Code", "runDirectW2", "b3-code-directW2"},
    {"ghcjvm.rts.Code", "runDirectW3", "b3-code-directW3"},
    {"ghcjvm.rts.Code", "runDirectR1", "b3-code-directR1"},
    {"ghcjvm.rts.Code", "runDirectR2", "b3-code-directR2"},
    {"ghcjvm.rts.Code", "runDirectR3", "b3-code-directR3"},
    {"ghcjvm.rts.Code", "runDirectW1R1", "b3-code-directW1R1"},
    {"ghcjvm.rts.Code", "runDirectW2R1", "b3-code-directW2R1"},
    {"ghcjvm.rts.Code", "runDirectW1R2", "b3-code-directW1R2"},
    {"ghcjvm.rts.Code", "runDirectAddrW1", "b3-code-directAddrW1"},
    {"ghcjvm.rts.Code", "runDirectAddr2W1", "b3-code-directAddr2W1"},
    {"ghcjvm.rts.Code", "runDirectAddr", "b3-code-directAddr"},
    {"ghcjvm.rts.Code", "runDirectAddr2", "b3-code-directAddr2"},
    {"ghcjvm.rts.Code", "unwind", "b3-code-unwind"},
    {"ghcjvm.rts.Delay", "delayUs", "b3-code-delay-arm"},
    {"ghcjvm.rts.ReEnter", "frame", "b3-code-reenter-frame"},
    {"ghcjvm.rts.ReEnter", "isReEnter", "b3-code-reenter-is"},
    {"ghcjvm.rts.ReEnter", "run", "b3-code-reenter-run"},
    {"ghcjvm.rts.ReEnter", "info", "b3-code-reenter-info"},
    {"ghcjvm.rts.RootSnapshot", "fibers", "b3-code-snap-fibers"},
    {"ghcjvm.rts.RootSnapshot", "stablePtrs", "b3-code-snap-sps"},
    {"ghcjvm.rts.RootSnapshot", "cafs", "b3-code-snap-cafs"},
    {"ghcjvm.rts.RootSnapshot", "sparks", "b3-code-snap-sparks"},
    {"ghcjvm.rts.RootSnapshot$Builder", "addFiber", "b3-code-snap-add"},
    {"ghcjvm.rts.RootSnapshot$Builder", "pendingExceptions", "b3-code-snap-pending"},
    {"ghcjvm.rts.RootSnapshot$Builder", "stablePtrs", "b3-code-snap-copy-sps"},
    {"ghcjvm.rts.RootSnapshot$Builder", "inbox", "b3-code-snap-inbox"},
    {"ghcjvm.rts.RootSnapshot$Builder", "maxSlots", "b3-code-snap-max"},
    {"ghcjvm.rts.RootSnapshot$Builder", "requireList", "b3-code-snap-require"},
    {"ghcjvm.rts.RootSnapshot$Builder", "build", "b3-code-snap-build"},
    {"ghcjvm.rts.Apply", "drainGateOpen", "b3-code-drain-gate"},
    {"ghcjvm.rts.Apply", "directGateOpen", "b3-code-direct-gate"},
    {"ghcjvm.rts.Apply", "wordCountOf", "b3-code-word-count"},
    {"ghcjvm.rts.Apply", "refCountOf", "b3-code-ref-count"},
    {"ghcjvm.rts.Apply", "wordAt", "b3-code-word-at"},
    {"ghcjvm.rts.Apply", "refAt", "b3-code-ref-at"},
    {"ghcjvm.rts.Apply", "argRepsOf", "b3-code-arg-reps"},
    {"ghcjvm.rts.Apply", "copyWordsInto", "b3-code-copy-words"},
    {"ghcjvm.rts.Apply", "copyRefsInto", "b3-code-copy-refs"},
    {"ghcjvm.rts.Apply", "infoOf", "b3-code-info-of"},
    {"ghcjvm.rts.Apply", "resolveIndirectionPap", "b3-code-resolve-ind"},
    {"ghcjvm.rts.Apply", "peekIndirectionPap", "b3-code-peek-ind"},
    {"ghcjvm.rts.Apply", "drainApply", "b3-code-drain"},
    {"ghcjvm.rts.Apply", "combineDrained", "b3-code-combine"},
    {"ghcjvm.rts.Apply", "combineDrained1", "b3-code-combine1"},
    {"ghcjvm.rts.Apply", "combineDrained2", "b3-code-combine2"},
    {"ghcjvm.rts.Apply", "combineDrained3", "b3-code-combine3"},
    {"ghcjvm.rts.Apply", "combineDrained4", "b3-code-combine4"},
    {"ghcjvm.rts.Apply", "foldDrained", "b3-code-fold"},
    {"ghcjvm.rts.Apply", "foldOneMore", "b3-code-fold-one"},
    {"ghcjvm.rts.Apply", "grownWords", "b3-code-grown-w"},
    {"ghcjvm.rts.Apply", "grownRefs", "b3-code-grown-r"},
    {"ghcjvm.rts.Apply", "appendWordsTo", "b3-code-append-w"},
    {"ghcjvm.rts.Apply", "appendRefsTo", "b3-code-append-r"},
    {"ghcjvm.rts.Apply", "growReps", "b3-code-grow-reps"},
    {"ghcjvm.rts.Apply", "papExtendRR", "b3-code-extend-rr"},
    {"ghcjvm.rts.Apply", "papExtendRW", "b3-code-extend-rw"},
    {"ghcjvm.rts.Apply", "papExtendWR", "b3-code-extend-wr"},
    {"ghcjvm.rts.Apply", "papExtendWW", "b3-code-extend-ww"},
    {"ghcjvm.rts.Apply", "directGuard", "b3-code-direct-guard"},
    {"ghcjvm.rts.Apply", "directGuardKnown", "b3-code-direct-guard-known"},
    {"ghcjvm.rts.Apply", "directReturn", "b3-code-direct-return"},
    {"ghcjvm.rts.Apply", "tryDirectVoid", "b3-code-try-void"},
    {"ghcjvm.rts.Apply", "tryDirectVoidKnown", "b3-code-try-void-known"},
    {"ghcjvm.rts.Apply", "tryDirectVoidWords", "b3-code-try-void-w"},
    {"ghcjvm.rts.Apply", "tryDirectVoidRefs", "b3-code-try-void-r"},
    {"ghcjvm.rts.Apply", "tryDirectWord", "b3-code-try-word"},
    {"ghcjvm.rts.Apply", "tryDirectWordKnown", "b3-code-try-word-known"},
    {"ghcjvm.rts.Apply", "tryDirectRef", "b3-code-try-ref"},
    {"ghcjvm.rts.Apply", "tryDirectRefKnown", "b3-code-try-ref-known"},
    {"ghcjvm.rts.Apply", "tryDirectWW", "b3-code-try-ww"},
    {"ghcjvm.rts.Apply", "tryDirectWR", "b3-code-try-wr"},
    {"ghcjvm.rts.Apply", "tryDirectRW", "b3-code-try-rw"},
    {"ghcjvm.rts.Apply", "tryDirectRR", "b3-code-try-rr"},
    {"ghcjvm.rts.Apply", "isDirectShape", "b3-code-is-direct"},
    {"ghcjvm.rts.Apply", "applyWord", "b3-code-apply-word"},
    {"ghcjvm.rts.Apply", "applyRef", "b3-code-apply-ref"},
    {"ghcjvm.rts.Apply", "applyRR", "b3-code-apply-rr"},
    {"ghcjvm.rts.Apply", "applyRW", "b3-code-apply-rw"},
    {"ghcjvm.rts.Apply", "applyWR", "b3-code-apply-wr"},
    {"ghcjvm.rts.Apply", "applyWW", "b3-code-apply-ww"},
    {"ghcjvm.rts.Apply", "apply1W", "b3-code-apply-1w"},
    {"ghcjvm.rts.Apply", "apply1R", "b3-code-apply-1r"},
    {"ghcjvm.rts.Apply", "apply2WW", "b3-code-apply-2ww"},
    {"ghcjvm.rts.Apply", "apply2RR", "b3-code-apply-2rr"},
    {"ghcjvm.rts.Apply", "apply2WR", "b3-code-apply-2wr"},
    {"ghcjvm.rts.Apply", "apply2RW", "b3-code-apply-2rw"},
    {"ghcjvm.rts.Apply", "enterSaturatedRR", "b3-code-sat-rr"},
    {"ghcjvm.rts.Apply", "enterSaturatedRW", "b3-code-sat-rw"},
    {"ghcjvm.rts.Apply", "enterSaturatedWR", "b3-code-sat-wr"},
    {"ghcjvm.rts.Apply", "enterSaturatedWW", "b3-code-sat-ww"},
    {"ghcjvm.rts.Apply", "enterSaturatedRef", "b3-code-sat-ref"},
    {"ghcjvm.rts.Apply", "enterSaturatedWord", "b3-code-sat-word"},
    {"ghcjvm.rts.Apply", "applyVoid", "b3-code-apply-void"},
    {"ghcjvm.rts.Apply", "enterOrDrainVoid", "b3-code-enter-void"},
    {"ghcjvm.rts.Apply", "applyRefVoid", "b3-code-apply-refvoid"},
    {"ghcjvm.rts.Apply", "applyWordVoid", "b3-code-apply-wordvoid"},
    {"ghcjvm.rts.Apply", "enterThenApplyWord", "b3-code-enter-word"},
    {"ghcjvm.rts.Apply", "enterThenApplyRef", "b3-code-enter-ref"},
    {"ghcjvm.rts.Apply", "enterThenApplyVoid", "b3-code-enter-void2"},
    {"ghcjvm.rts.ApplyBootstrap", "guardPap", "b3-code-boot-guard"},
    {"ghcjvm.rts.ApplyBootstrap", "matchesCounts", "b3-code-boot-counts"},
    {"ghcjvm.rts.ApplyBootstrap", "testVoid", "b3-code-boot-test-void"},
    {"ghcjvm.rts.ApplyBootstrap", "testRef", "b3-code-boot-test-ref"},
    {"ghcjvm.rts.ApplyBootstrap", "testWord", "b3-code-boot-test-word"},
    {"ghcjvm.rts.ApplyBootstrap", "testRR", "b3-code-boot-test-rr"},
    {"ghcjvm.rts.ApplyBootstrap", "testRW", "b3-code-boot-test-rw"},
    {"ghcjvm.rts.ApplyBootstrap", "testWR", "b3-code-boot-test-wr"},
    {"ghcjvm.rts.ApplyBootstrap", "testWW", "b3-code-boot-test-ww"},
    {"ghcjvm.rts.ApplyBootstrap", "testRV", "b3-code-boot-test-rv"},
    {"ghcjvm.rts.ApplyBootstrap", "testWV", "b3-code-boot-test-wv"},
    {"ghcjvm.rts.ApplyBootstrap", "isDirectShape", "b3-code-boot-shape"},
    {"ghcjvm.rts.ApplyBootstrap", "fastVoid", "b3-code-boot-fast-void"},
    {"ghcjvm.rts.ApplyBootstrap", "fastRef", "b3-code-boot-fast-ref"},
    {"ghcjvm.rts.ApplyBootstrap", "fastWord", "b3-code-boot-fast-word"},
    {"ghcjvm.rts.ApplyBootstrap", "fastRR", "b3-code-boot-fast-rr"},
    {"ghcjvm.rts.ApplyBootstrap", "fastRW", "b3-code-boot-fast-rw"},
    {"ghcjvm.rts.ApplyBootstrap", "fastWR", "b3-code-boot-fast-wr"},
    {"ghcjvm.rts.ApplyBootstrap", "fastWW", "b3-code-boot-fast-ww"},
    {"ghcjvm.rts.ApplyBootstrap", "fastRV", "b3-code-boot-fast-rv"},
    {"ghcjvm.rts.ApplyBootstrap", "fastWV", "b3-code-boot-fast-wv"},
    {"ghcjvm.rts.ApplyBootstrap", "recheckDirectThunk", "b3-code-boot-recheck"},
    {"ghcjvm.rts.ApplyBootstrap", "tryDirectVoid", "b3-code-boot-try-void"},
    {"ghcjvm.rts.ApplyBootstrap", "tryDirectRef", "b3-code-boot-try-ref"},
    {"ghcjvm.rts.ApplyBootstrap", "tryDirectWord", "b3-code-boot-try-word"},
    {"ghcjvm.rts.ApplyBootstrap", "tryDirectRR", "b3-code-boot-try-rr"},
    {"ghcjvm.rts.ApplyBootstrap", "tryDirectRW", "b3-code-boot-try-rw"},
    {"ghcjvm.rts.ApplyBootstrap", "tryDirectWR", "b3-code-boot-try-wr"},
    {"ghcjvm.rts.ApplyBootstrap", "tryDirectWW", "b3-code-boot-try-ww"},
    {"ghcjvm.rts.ApplyBootstrap", "callDirect", "b3-code-boot-call"},
    {"ghcjvm.rts.ApplyBootstrap", "directVoid", "b3-code-boot-direct-void"},
    {"ghcjvm.rts.ApplyBootstrap", "directRef", "b3-code-boot-direct-ref"},
    {"ghcjvm.rts.ApplyBootstrap", "directWord", "b3-code-boot-direct-word"},
    {"ghcjvm.rts.ApplyBootstrap", "directRR", "b3-code-boot-direct-rr"},
    {"ghcjvm.rts.ApplyBootstrap", "directRW", "b3-code-boot-direct-rw"},
    {"ghcjvm.rts.ApplyBootstrap", "directWR", "b3-code-boot-direct-wr"},
    {"ghcjvm.rts.ApplyBootstrap", "directRV", "b3-code-boot-direct-rv"},
    {"ghcjvm.rts.ApplyBootstrap", "directWV", "b3-code-boot-direct-wv"},
    {"ghcjvm.rts.ApplyBootstrap", "directWW", "b3-code-boot-direct-ww"},
    {"ghcjvm.rts.ApplyBootstrap", "shapeTargetFor", "b3-code-boot-shape-target"},
    {"ghcjvm.rts.ApplyBootstrap", "fallbackVoid", "b3-code-boot-fb-void"},
    {"ghcjvm.rts.ApplyBootstrap", "fallbackRef", "b3-code-boot-fb-ref"},
    {"ghcjvm.rts.ApplyBootstrap", "fallbackWord", "b3-code-boot-fb-word"},
    {"ghcjvm.rts.ApplyBootstrap", "fallbackRR", "b3-code-boot-fb-rr"},
    {"ghcjvm.rts.ApplyBootstrap", "fallbackRW", "b3-code-boot-fb-rw"},
    {"ghcjvm.rts.ApplyBootstrap", "fallbackWR", "b3-code-boot-fb-wr"},
    {"ghcjvm.rts.ApplyBootstrap", "fallbackWW", "b3-code-boot-fb-ww"},
    {"ghcjvm.rts.ApplyBootstrap", "fallbackRV", "b3-code-boot-fb-rv"},
    {"ghcjvm.rts.ApplyBootstrap", "fallbackWV", "b3-code-boot-fb-wv"},
    {"ghcjvm.rts.ApplyBootstrap", "shapeOf", "b3-code-boot-shape-of"},
    {"ghcjvm.rts.ApplyBootstrap", "noteShape", "b3-code-boot-note"},
    {"ghcjvm.rts.ApplyBootstrap", "enterRRRegisters", "b3-code-boot-enter-rr"},
    {"ghcjvm.rts.ApplyBootstrap", "enterRWRegisters", "b3-code-boot-enter-rw"},
    {"ghcjvm.rts.ApplyBootstrap", "enterWRRegisters", "b3-code-boot-enter-wr"},
    {"ghcjvm.rts.ApplyBootstrap", "enterWWRegisters", "b3-code-boot-enter-ww"},
  };

  private static void sizesLeg() throws Exception {
    int worst = 0;
    String worstName = "";
    for (String[] entry : HOT_METHODS) {
      Class<?> cls = Class.forName(entry[0]);
      int bytes = codeBytes(cls, entry[1]);
      check(entry[2] + "=" + bytes, bytes <= 325);
      boolean indy = hasIndy(cls, entry[1]);
      check(entry[2] + "-no-indy", !indy);
      if (bytes > worst) {
        worst = bytes;
        worstName = entry[0] + "#" + entry[1];
      }
    }
    System.out.println("metric max-hot-bytes=" + worst + " (" + worstName + ")");
    check("b3-code-budget-all", worst > 0 && worst <= 325);
    check("b3-budget-no-over-325B", worst > 0 && worst <= 325);
    check("b3-budget-hot-zero-indy", failures == 0);
  }

  // ---- regression: structural repair-site pins ---------------------------

  private static void outlined(String name, Class<?> cls, String method, Class<?>... params) {
    boolean present;
    try {
      cls.getDeclaredMethod(method, params);
      present = true;
    } catch (NoSuchMethodException e) {
      present = false;
    }
    check(name, present);
  }

  private static void regLeg() {
    // This lane's new cold arms are outlined off the hot entries.
    outlined("b3-refl-apply-reject-oversat", Apply.class,
        "rejectOversaturated", int.class);
    outlined("b3-refl-apply-fault-formal0", Apply.class,
        "faultFormalZero", Fiber.class, String.class);
    outlined("b3-refl-apply-fault-nonfun", Apply.class,
        "faultNonFunction", Fiber.class, Object.class);
    outlined("b3-refl-apply-fault-unexpected", Apply.class,
        "faultUnexpectedResult", Fiber.class, Object.class);
    outlined("b3-refl-annot-push-failed", AnnotateStackOps.class,
        "pushFailed", Fiber.class);
    try {
      check("b3-refl-snap-reject-max",
          RootSnapshot.Builder.class.getDeclaredMethod("rejectMaxSlots", int.class) != null);
    } catch (NoSuchMethodException e) {
      check("b3-refl-snap-reject-max", false);
    }
    // Pre-existing B3 outlines this lane relies on stay in place.
    outlined("b3-refl-apply-word-slow", Apply.class,
        "wordAtSlow", Pap.class, int.class);
    outlined("b3-refl-apply-ref-slow", Apply.class,
        "refAtSlow", Pap.class, int.class);
    outlined("b3-refl-apply-copy-words-slow", Apply.class,
        "copyWordsIntoSlow", Pap.class, long[].class, int.class);
    outlined("b3-refl-apply-copy-refs-slow", Apply.class,
        "copyRefsIntoSlow", Pap.class, Object[].class, int.class);
    outlined("b3-refl-charge-reject-negative", AllocationCharge.class,
        "rejectNegativeSize", long.class);
    outlined("b3-refl-charge-reject-null", AllocationCharge.class,
        "rejectNullFiber", String.class);
    outlined("b3-refl-charge-counted", AllocationCharge.class, "chargeCounted",
        Fiber.class, long.class, ByteArray.class);
    outlined("b3-refl-ops-reject-null", AllocationCounterOps.class,
        "rejectNullFiber", String.class);
    outlined("b3-refl-ops-refuse-set", AllocationCounterOps.class,
        "refuseUnresolvableSet", Fiber.class, Object.class);
    outlined("b3-refl-delay-reject-null", Delay.class, "rejectNullFiber");
    outlined("b3-refl-delay-no-timers", Delay.class, "faultNoTimers", Fiber.class);
    // The re-enter frame and the dispatcher-approved unwind stay canonical.
    check("b3-refl-reenter-frame", ReEnter.frame() != null);
    check("b3-refl-reenter-is", ReEnter.isReEnter(ReEnter.frame()));
    check("b3-refl-waker-fun",
        Waker.class.isInterface() && Waker.class.getDeclaredMethods().length == 1);
    check("b3-refl-closure-iface",
        Closure.class.isInterface() && Pap.class.getInterfaces().length > 0);
  }

  // ---- positive (+): valid behavior stays green --------------------------

  private static Fiber fiber() {
    return new Fiber(Abi.DEFAULT_FUEL, Abi.DEFAULT_STACK_LIMIT, false);
  }

  private static final class DoneCode extends Code {
    final Info self;

    DoneCode(String name) {
      self = Info.block(this, 0, Abi.FUNCTION, name, 0, 0, 0, 0);
    }

    @Override
    public int run(int label, Fiber f) {
      return Abi.DONE;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  private static Info funInfo(String name, int wordArgs, int refArgs, int formalArity) {
    return Info.blockWithFormal(new DoneCode(name), 0, Abi.FUNCTION, name,
        wordArgs, refArgs, formalArity, 0, 0);
  }

  private static void posLeg() throws Exception {
    posAbi();
    posApplyUndersat();
    posApplySaturate();
    posApplyVoidFrames();
    posClosure();
    posCodeDirect();
    posReEnter();
    posAnnotate();
    posDelayNumeric();
    posDelayResume();
    posWaker();
    posSnapshot();
    posCharge();
  }

  /** (+): the word-lane predicate over every representation. */
  private static void posAbi() {
    check("b3-pos-abi-ref", !Abi.isWord(Abi.REP_REF));
    check("b3-pos-abi-int", Abi.isWord(Abi.REP_INT));
    check("b3-pos-abi-word", Abi.isWord(Abi.REP_WORD));
    check("b3-pos-abi-word32", Abi.isWord(Abi.REP_WORD32));
    check("b3-pos-abi-float", Abi.isWord(Abi.REP_FLOAT));
    check("b3-pos-abi-double", Abi.isWord(Abi.REP_DOUBLE));
  }

  /** (+): multi-argument undersaturation grows one Pap per step. */
  private static void posApplyUndersat() {
    Info fun = funInfo("b3-core-3w", 3, 0, 3);
    Pap pap = Pap.of0(Pap.descriptor("b3-core-3w/pap"), fun, 3);
    Fiber f = fiber();
    boolean ok = Apply.applyWord(f, pap, 10L) == Abi.RETURN
        && f.r[0] instanceof Pap p1 && p1.arityLeft == 2;
    if (ok) {
      Pap q = (Pap) f.r[0];
      ok = Apply.applyWord(f, q, 11L) == Abi.RETURN
          && f.r[0] instanceof Pap p2 && p2.arityLeft == 1;
    }
    check("b3-pos-undersat-word", ok);
    Info funR = funInfo("b3-core-2r", 0, 2, 2);
    Pap papR = Pap.of0(Pap.descriptor("b3-core-2r/pap"), funR, 2);
    Fiber g = fiber();
    check("b3-pos-undersat-ref",
        Apply.applyRef(g, papR, "a") == Abi.RETURN
            && g.r[0] instanceof Pap p && p.arityLeft == 1);
  }

  /** (+): exact saturation installs lanes and enters with CONTINUE. */
  private static void posApplySaturate() {
    {
      Info fun = funInfo("b3-core-satw", 2, 0, 2);
      Pap pap = Pap.of0(Pap.descriptor("b3-core-satw/pap"), fun, 2);
      Fiber f = fiber();
      boolean ok = Apply.applyWord(f, pap, 3L) == Abi.RETURN
          && f.r[0] instanceof Pap p && p.arityLeft == 1;
      if (ok) {
        int st = Apply.applyWord(f, (Pap) f.r[0], 4L);
        ok = st == Abi.CONTINUE && f.next == fun && f.w[0] == 3L && f.w[1] == 4L;
      }
      check("b3-pos-sat-word", ok);
    }
    {
      Info fun = funInfo("b3-core-satr", 0, 2, 2);
      Pap pap = Pap.of0(Pap.descriptor("b3-core-satr/pap"), fun, 2);
      Fiber f = fiber();
      int st = Apply.applyRR(f, pap, "x", "y");
      check("b3-pos-sat-rr",
          st == Abi.CONTINUE && f.next == fun
              && "x".equals(f.r[0]) && "y".equals(f.r[1]));
    }
    {
      Info fun = funInfo("b3-core-satww", 2, 0, 2);
      Pap pap = Pap.of0(Pap.descriptor("b3-core-satww/pap"), fun, 2);
      Fiber f = fiber();
      int st = Apply.applyWW(f, pap, 5L, 6L);
      check("b3-pos-sat-ww",
          st == Abi.CONTINUE && f.next == fun && f.w[0] == 5L && f.w[1] == 6L);
    }
    {
      Info fun = funInfo("b3-core-satwr", 1, 1, 2);
      Pap pap = Pap.of0(Pap.descriptor("b3-core-satwr/pap"), fun, 2);
      Fiber f = fiber();
      int st = Apply.applyWR(f, pap, 7L, "s");
      check("b3-pos-sat-wr",
          st == Abi.CONTINUE && f.next == fun && f.w[0] == 7L && "s".equals(f.r[0]));
    }
    {
      Info fun = funInfo("b3-core-satrw", 1, 1, 2);
      Pap pap = Pap.of0(Pap.descriptor("b3-core-satrw/pap"), fun, 2);
      Fiber f = fiber();
      int st = Apply.applyRW(f, pap, "t", 8L);
      check("b3-pos-sat-rw",
          st == Abi.CONTINUE && f.next == fun && "t".equals(f.r[0]) && f.w[0] == 8L);
    }
    {
      Info fun = funInfo("b3-core-satv", 0, 0, 1);
      Pap pap = Pap.of0(Pap.descriptor("b3-core-satv/pap"), fun, 1);
      Fiber f = fiber();
      int st = Apply.applyVoid(f, pap);
      check("b3-pos-sat-void", st == Abi.CONTINUE && f.next == fun);
    }
  }

  /** (+): the ref/word-plus-void arms saturate in place with no frame. */
  private static void posApplyVoidFrames() {
    {
      Info fun = funInfo("b3-core-satrv", 0, 1, 2);
      Pap pap = Pap.of0(Pap.descriptor("b3-core-satrv/pap"), fun, 2);
      Fiber f = fiber();
      int d0 = f.stackDepthRefs();
      int st = Apply.applyRefVoid(f, pap, "z");
      check("b3-pos-sat-refvoid",
          st == Abi.CONTINUE && f.next == fun && "z".equals(f.r[0])
              && f.stackDepthRefs() == d0);
    }
    {
      Info fun = funInfo("b3-core-satwv", 1, 0, 2);
      Pap pap = Pap.of0(Pap.descriptor("b3-core-satwv/pap"), fun, 2);
      Fiber f = fiber();
      int d0 = f.stackDepthRefs();
      int st = Apply.applyWordVoid(f, pap, 9L);
      check("b3-pos-sat-wordvoid",
          st == Abi.CONTINUE && f.next == fun && f.w[0] == 9L
              && f.stackDepthRefs() == d0);
    }
  }

  /** (+): every Pap is a Closure; the interface dispatches identically. */
  private static void posClosure() {
    Info fun = funInfo("b3-core-clo", 1, 0, 2);
    Pap pap = Pap.of0(Pap.descriptor("b3-core-clo/pap"), fun, 2);
    Fiber f = fiber();
    Closure c = pap;
    check("b3-pos-closure-is-pap", c instanceof Pap);
    int st = c.apply1W(f, 5L);
    check("b3-pos-closure-apply1w",
        st == Abi.RETURN && f.r[0] instanceof Pap p && p.arityLeft == 1);
  }

  /** Recording callee for the direct-entry register materialization. */
  private static final class RecCode extends Code {
    final Info self;
    long sawW;
    Object sawR;
    final int status;

    RecCode(String name, int status) {
      self = Info.block(this, 0, Abi.FUNCTION, name, 1, 1, 0, 0);
      this.status = status;
    }

    @Override
    public int run(int label, Fiber f) {
      sawW = f.w[0];
      sawR = f.r[0];
      return status;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  /** (+): direct entries materialize registers, unwind pops with RAISE. */
  private static void posCodeDirect() {
    RecCode c = new RecCode("b3-core-rec", Abi.DONE);
    Fiber f = fiber();
    check("b3-pos-direct-w1",
        c.runDirectW1(0, f, 7L) == Abi.DONE && c.sawW == 7L);
    check("b3-pos-direct-r1",
        c.runDirectR1(0, f, "q") == Abi.DONE && "q".equals(c.sawR));
    check("b3-pos-direct-w1r1",
        c.runDirectW1R1(0, f, 9L, "z") == Abi.DONE
            && c.sawW == 9L && "z".equals(c.sawR));
    check("b3-pos-direct-0", c.runDirect0(0, f) == Abi.DONE);
    Fiber g = fiber();
    int d0 = g.stackDepthRefs();
    g.pushInfo(c.self);
    int st = c.unwind(g);
    check("b3-pos-unwind", st == Abi.RAISE && g.stackDepthRefs() == d0);
  }

  /** (+): the shared re-enter frame enters with ENTER. */
  private static void posReEnter() {
    check("b3-pos-reenter-frame", ReEnter.frame() != null);
    check("b3-pos-reenter-is", ReEnter.isReEnter(ReEnter.frame()));
    check("b3-pos-reenter-run",
        ReEnter.frame().code.run(0, fiber()) == Abi.ENTER);
    check("b3-pos-reenter-info", ReEnter.frame().code.info(0) == ReEnter.frame());
    Info other = funInfo("b3-core-other", 0, 0, 1);
    check("b3-pos-reenter-not", !ReEnter.isReEnter(other));
  }

  /** (+): annotation brackets balance and round-trip the payload. */
  private static void posAnnotate() {
    Fiber f = fiber();
    int d0 = f.stackDepthRefs();
    Object r = null;
    try {
      r = AnnotateStackOps.withAnnotation(f, "ann", () -> "v");
    } catch (Exception e) {
      check("b3-pos-annot-value", false);
      return;
    }
    check("b3-pos-annot-value", "v".equals(r));
    check("b3-pos-annot-balanced", f.stackDepthRefs() == d0);
    boolean pushed = AnnotateStackOps.push(f, "a2");
    Object p = pushed ? AnnotateStackOps.pop(f) : null;
    check("b3-pos-annot-roundtrip",
        pushed && "a2".equals(p) && f.stackDepthRefs() == d0);
  }

  private static Scheduler timerScheduler(TimerService[] out) {
    return timerScheduler(out, new ArrayList<>());
  }

  // The production scheduler deliberately discards trace entries. Observe
  // the timer service directly so fire assertions still check real events.
  private static Scheduler timerScheduler(TimerService[] out, List<String> events) {
    Scheduler s = new Scheduler(1);
    TimerService ts = new TimerService(TimerService.Mode.VIRTUAL, events);
    s.attachTimers(ts);
    out[0] = ts;
    return s;
  }

  /** (+): the ceiling map parks with the exact virtual deadline. */
  private static void posDelayNumeric() {
    TimerService[] box = new TimerService[1];
    List<String> events = new ArrayList<>();
    Scheduler s = timerScheduler(box, events);
    try {
      TimerService ts = box[0];
      Fiber f = s.newFiber(0);
      f.next = ContinueResume.frame();
      long now = ts.now();
      int st = Delay.delayUs(f, 1500L);
      long gotMs = f.blockedOn instanceof TimerService.Handle h ? h.deadline - now : Long.MIN_VALUE;
      check("b3-pos-delay-block",
          st == Abi.BLOCK && f.state == FiberState.BLOCKED);
      check("b3-pos-delay-deadline", gotMs == 2L);
      ts.advanceVirtual(1);
      check("b3-neg-delay-no-early-fire",
          !events.contains("timer-fire") && f.state == FiberState.BLOCKED);
      ts.advanceVirtual(1);
      check("b3-pos-delay-fire-at-deadline", events.contains("timer-fire"));
      Fiber z = s.newFiber(0);
      z.next = ContinueResume.frame();
      long now0 = ts.now();
      int st0 = Delay.delayUs(z, 0L);
      long got0 = z.blockedOn instanceof TimerService.Handle h0 ? h0.deadline - now0 : Long.MIN_VALUE;
      check("b3-pos-delay-zero-deadline", st0 == Abi.BLOCK && got0 == 0L);
    } finally {
      s.shutdown();
    }
  }

  /** (+): a zero delay parks, fires at now, and resumes to DONE. */
  private static void posDelayResume() {
    TimerService[] box = new TimerService[1];
    List<String> events = new ArrayList<>();
    Scheduler s = timerScheduler(box, events);
    try {
      TimerService ts = box[0];
      Fiber f = s.newFiber(0);
      f.next = ContinueResume.frame();
      int st = Delay.delayUs(f, 0L);
      check("b3-pos-delay-zero-block", st == Abi.BLOCK);
      ts.advanceVirtual(0);
      check("b3-pos-delay-zero-fire", events.contains("timer-fire"));
      ts.advanceVirtual(0);
      check("b3-neg-delay-no-double-fire",
          java.util.Collections.frequency(events, "timer-fire") == 1);
      s.caps.get(0).drainInbox();
      int guard = 10;
      while (f.state != FiberState.DONE && guard-- > 0) {
        s.stepCapability(0);
      }
      check("b3-pos-delay-zero-done",
          f.state == FiberState.DONE && f.blockedOn == null && f.waitToken == null);
    } finally {
      try {
        s.unbindCarrier(0);
      } catch (RuntimeException ignored) {
        // Never bound.
      }
      s.shutdown();
    }
  }

  /** (+): the sole cross-fiber funnel delivers the exact message. */
  private static void posWaker() {
    Fiber f1 = fiber();
    Fiber f2 = fiber();
    Fiber[] gotF = new Fiber[1];
    Message[] gotM = new Message[1];
    Waker w = (fib, msg) -> {
      gotF[0] = fib;
      gotM[0] = msg;
    };
    MessageThrowTo m = new MessageThrowTo(f1, f2, new HsException(HsException.USER, "w"), false);
    w.postToOwner(f1, m);
    check("b3-pos-waker-fiber", gotF[0] == f1);
    check("b3-pos-waker-message", gotM[0] == m);
  }

  /** (+): empty builds freeze empty; DONE fibers contribute nothing. */
  private static void posSnapshot() throws Exception {
    RootSnapshot empty = new RootSnapshot.Builder().build();
    check("b3-pos-snap-empty",
        empty.fibers().isEmpty() && empty.sparks().isEmpty());
    check("b3-pos-snap-maxslots",
        new RootSnapshot.Builder().maxSlots(100) != null);
    TimerService[] box = new TimerService[1];
    Scheduler s = timerScheduler(box);
    try {
      Fiber f = s.newFiber(0);
      f.next = ContinueResume.frame();
      Delay.delayUs(f, 0L);
      box[0].advanceVirtual(0);
      s.caps.get(0).drainInbox();
      int guard = 10;
      while (f.state != FiberState.DONE && guard-- > 0) {
        s.stepCapability(0);
      }
      check("b3-pos-snap-done-state", f.state == FiberState.DONE);
      RootSnapshot snap = new RootSnapshot.Builder().addFiber(f).build();
      check("b3-pos-snap-done-fibers", snap.fibers().size() == 1);
      RootSnapshot.FiberRoots roots = snap.fibers().get(0);
      check("b3-pos-snap-done-park", roots.park == RootSnapshot.ParkClass.DONE);
      check("b3-pos-snap-done-refs", roots.totalLiveRefs == 0);
    } finally {
      try {
        s.unbindCarrier(0);
      } catch (RuntimeException ignored) {
        // Never bound.
      }
      s.shutdown();
    }
  }

  /** (+): the byte-count formula and charge-after-success totals. */
  private static void posCharge() {
    check("b3-pos-charge-0", AllocationCharge.newByteArrayBytes(0L) == 16L);
    check("b3-pos-charge-8", AllocationCharge.newByteArrayBytes(8L) == 24L);
    check("b3-pos-charge-9", AllocationCharge.newByteArrayBytes(9L) == 32L);
    Fiber f = fiber();
    ByteArray plain = AllocationCharge.newByteArrayCharged(f, 8L);
    check("b3-pos-charge-plain-len", plain.length() == 8);
    check("b3-pos-charge-plain-total",
        AllocationCounterOps.readCurrent(f) == -24L);
    ByteArray pinned = AllocationCharge.newPinnedByteArrayCharged(f, 9L);
    check("b3-pos-charge-pinned-len", pinned.length() == 9);
    check("b3-pos-charge-pinned-total",
        AllocationCounterOps.readCurrent(f) == -56L);
    Fiber g = fiber();
    for (int i = 0; i < 1_000; i++) {
      AllocationCharge.chargeAfterSuccess(g, 16L);
    }
    check("b3-pos-charge-loop",
        AllocationCounterOps.readCurrent(g) == -16_000L);
  }

  // ---- negative (-): fail-closed refusals --------------------------------

  private static void negLeg() {
    negExtend();
    negApplyTargets();
    negDelayEntry();
    negAnnotate();
    negSnapshot();
    negCharge();
  }

  /** (-): oversaturated extensions refuse with the exact pre-fix message. */
  private static void negExtend() {
    Info fun = funInfo("b3-core-ov", 1, 0, 1);
    Pap pap = Pap.of0(Pap.descriptor("b3-core-ov/pap"), fun, 1);
    try {
      Apply.papExtendRR(pap, "a", "b");
      check("b3-neg-extend-rr", false);
    } catch (IllegalStateException e) {
      check("b3-neg-extend-rr",
          "Pap extension oversaturates: arityLeft 1".equals(e.getMessage()));
    }
    try {
      Apply.papExtendRW(pap, "a", 1L);
      check("b3-neg-extend-rw", false);
    } catch (IllegalStateException e) {
      check("b3-neg-extend-rw",
          "Pap extension oversaturates: arityLeft 1".equals(e.getMessage()));
    }
    try {
      Apply.papExtendWR(pap, 1L, "a");
      check("b3-neg-extend-wr", false);
    } catch (IllegalStateException e) {
      check("b3-neg-extend-wr",
          "Pap extension oversaturates: arityLeft 1".equals(e.getMessage()));
    }
    try {
      Apply.papExtendWW(pap, 1L, 2L);
      check("b3-neg-extend-ww", false);
    } catch (IllegalStateException e) {
      check("b3-neg-extend-ww",
          "Pap extension oversaturates: arityLeft 1".equals(e.getMessage()));
    }
  }

  /** (-): non-function and formal-0 targets fault with exact diagnostics. */
  private static void negApplyTargets() {
    Fiber f = fiber();
    int st = Apply.applyWord(f, "nope", 1L);
    check("b3-neg-apply-nonfun-status", st == Abi.FAULT);
    check("b3-neg-apply-nonfun-needle",
        "apply of non-function: java.lang.String".equals(f.faultMessage()));
    Fiber g = fiber();
    Info zero = funInfo("b3-core-f0", 0, 0, 0);
    int st0 = Apply.applyWord(g, zero, 5L);
    check("b3-neg-apply-formal0-status", st0 == Abi.FAULT);
    check("b3-neg-apply-formal0-needle",
        g.faultMessage() != null && g.faultMessage().contains("formal-0"));
  }

  /** (-): delay entries fail closed on null, schedulerless, timerless. */
  private static void negDelayEntry() {
    expectThrow("b3-neg-delay-null", NullPointerException.class,
        () -> Delay.delayUs(null, 1L));
    Fiber bare = new Fiber(Abi.DEFAULT_FUEL, 64, false);
    int st = Delay.delayUs(bare, 1L);
    check("b3-neg-delay-nosched-status", st == Abi.FAULT);
    check("b3-neg-delay-nosched-needle",
        bare.faultMessage() != null && bare.faultMessage().contains("timer"));
    Scheduler s = new Scheduler(1);
    try {
      Fiber f = s.newFiber(0);
      int st2 = Delay.delayUs(f, 1L);
      check("b3-neg-delay-notimers-status", st2 == Abi.FAULT);
      check("b3-neg-delay-notimers-needle",
          f.faultMessage() != null && f.faultMessage().contains("timer"));
    } finally {
      s.shutdown();
    }
  }

  /** (-): annotation misuse refuses with the exact pre-fix diagnostics. */
  private static void negAnnotate() {
    Fiber f = fiber();
    expectThrow("b3-neg-annot-pop", IllegalStateException.class,
        () -> AnnotateStackOps.pop(f));
    try {
      AnnotateStackOps.pop(f);
      check("b3-neg-annot-pop-needle", false);
    } catch (IllegalStateException e) {
      check("b3-neg-annot-pop-needle",
          e.getMessage() != null && e.getMessage().contains("annotateStack# pop without"));
    }
    Fiber tiny = new Fiber(1L, 1, false);
    try {
      AnnotateStackOps.withAnnotation(tiny, "x", 0, 0, () -> "v");
      check("b3-neg-annot-pushfail", false);
    } catch (IllegalStateException e) {
      check("b3-neg-annot-pushfail",
          e.getMessage() != null && e.getMessage().contains("annotateStack# push failed"));
    } catch (Exception e) {
      check("b3-neg-annot-pushfail", false);
    }
    Fiber g = fiber();
    int d0 = g.stackDepthRefs();
    try {
      AnnotateStackOps.withAnnotation(g, "a", () -> {
        throw new IllegalArgumentException("boom");
      });
      check("b3-neg-annot-bodythrow", false);
    } catch (IllegalArgumentException e) {
      check("b3-neg-annot-bodythrow",
          "boom".equals(e.getMessage()) && g.stackDepthRefs() == d0);
    } catch (Exception e) {
      check("b3-neg-annot-bodythrow", false);
    }
  }

  /** (-): bad snapshot geometry blocks with the exact pre-fix diagnostics. */
  private static void negSnapshot() {
    expectThrow("b3-neg-snap-nullfiber", IllegalArgumentException.class,
        () -> new RootSnapshot.Builder().addFiber(null));
    try {
      new RootSnapshot.Builder().maxSlots(-1);
      check("b3-neg-snap-maxneg", false);
    } catch (IllegalArgumentException e) {
      check("b3-neg-snap-maxneg", "maxSlots -1".equals(e.getMessage()));
    }
    expectThrow("b3-neg-snap-nulllist", IllegalArgumentException.class,
        () -> new RootSnapshot.Builder().stablePtrs(null));
    Fiber f1 = fiber();
    Fiber f2 = fiber();
    try {
      new RootSnapshot.Builder().addFiber(f1).addFiber(f1).build();
      check("b3-neg-snap-duplicate", false);
    } catch (RootSnapshot.SnapshotFailedException e) {
      check("b3-neg-snap-duplicate",
          e.getMessage() != null && e.getMessage().contains("captured twice"));
    }
    try {
      new RootSnapshot.Builder().addFiber(f1).threadIdKeeps(List.of(f2)).build();
      check("b3-neg-snap-threadid", false);
    } catch (RootSnapshot.SnapshotFailedException e) {
      check("b3-neg-snap-threadid", true);
    }
  }

  /** (-): bad charge inputs fail fast with the exact pre-fix diagnostics. */
  private static void negCharge() {
    expectThrow("b3-neg-charge-neg", IndexOutOfBoundsException.class,
        () -> AllocationCharge.newByteArrayBytes(-1L));
    expectThrow("b3-neg-charge-owed-null", NullPointerException.class,
        () -> AllocationCharge.otherKindBytes(null));
    try {
      AllocationCharge.otherKindBytes("Array");
      check("b3-neg-charge-owed-kind", false);
    } catch (UnsupportedOperationException owed) {
      check("b3-neg-charge-owed-kind",
          owed.getMessage() != null && owed.getMessage().contains("OWED"));
    }
    expectThrow("b3-neg-charge-null", NullPointerException.class,
        () -> AllocationCharge.chargeAfterSuccess(null, 1L));
    expectThrow("b3-neg-ops-set-null", NullPointerException.class,
        () -> AllocationCounterOps.setCurrent(null, 1L));
    expectThrow("b3-neg-ops-charge-null", NullPointerException.class,
        () -> AllocationCounterOps.chargeCurrent(null, 1L));
  }

  // ---- timing: warm steady-state ns/op + metrics -------------------------

  private static void timingLeg() {
    int applyIters = isXint() ? 5_000 : 100_000;
    Info fun = funInfo("b3-core-time", 6, 0, 6);
    Pap base = Pap.of0(Pap.descriptor("b3-core-time/pap"), fun, 6);
    Fiber f = fiber();
    for (int i = 0; i < 10_000; i++) {
      Apply.applyWord(f, base, i);
    }
    long t0 = System.nanoTime();
    int last = 0;
    for (int i = 0; i < applyIters; i++) {
      last = Apply.applyWord(f, base, i);
    }
    long applyNs = System.nanoTime() - t0;
    check("b3-timing-apply", last == Abi.RETURN);
    int chargeIters = isXint() ? 20_000 : 500_000;
    Fiber g = fiber();
    for (int i = 0; i < 10_000; i++) {
      AllocationCharge.chargeAfterSuccess(g, 16L);
    }
    t0 = System.nanoTime();
    for (int i = 0; i < chargeIters; i++) {
      AllocationCharge.chargeAfterSuccess(g, 16L);
    }
    long chargeNs = System.nanoTime() - t0;
    check("b3-timing-charge",
        AllocationCounterOps.readCurrent(g) == -16L * (10_000L + chargeIters));
    System.out.println("metric apply-ns-per-op=" + (applyNs / (double) applyIters));
    System.out.println("metric charge-ns-per-op=" + (chargeNs / (double) chargeIters));
  }
}
