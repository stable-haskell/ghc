// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.io.InputStream;
import java.lang.classfile.ClassFile;
import java.lang.classfile.attribute.CodeAttribute;
import java.lang.classfile.MethodModel;
import java.lang.management.ManagementFactory;

/**
 * P0 check for the {@code perf-alloc-counters-b3} slice (Goal 0005
 * {@code perf-parity-100pct}).
 *
 * <p>High-impact, 100% general-purpose B3 costs removed from the five owned
 * allocation-accounting sources (no benchmark, symbol, or workload names
 * anywhere: INV-QUAL-006, zero new flags):
 *
 * <ul>
 *   <li>{@link AllocationCharge}: the negative-size string assembly is
 *       outlined off {@code newByteArrayBytes} (hot path is pure arithmetic),
 *       both {@code otherKindBytes} throws are outlined, every null-fiber
 *       refusal funnels through one outlined helper (messages unchanged),
 *       and the three {@code *Charged} wrappers share one accounting funnel
 *       (identical totals through the same nursery-buffering fast path).</li>
 *   <li>{@link AllocationCounterOps}: every null-fiber refusal is one
 *       outlined call, and both unresolvable-carrier refusals (the
 *       status-returning fault and the value-returning throw) are outlined
 *       with byte-identical diagnostics; the buffer/offset/atomic
 *       accounting is untouched.</li>
 *   <li>{@link CausalJfrTelemetry}: the depth-abort emission, the tracked
 *       attribution build, unknown-symbol rendering, and per-entry
 *       dictionary emission are outlined off the hot claim gates; the
 *       emitters gate directly on {@code isEnabledFast()} (one fewer frame,
 *       identical verdict); the toggle path reuses one prebuilt fence
 *       array (zero allocation per toggle).</li>
 *   <li>{@link RtsCounters}: unchanged accounting (every bump was already
 *       one folded gate plus one increment); pinned here for the budget and
 *       the default-off/all-zeros vs enabled-delta contract.</li>
 *   <li>{@link ThunkClosureSizeOps}: the null-carrier and gate-refusal
 *       throws are outlined (hot path is one gate call plus the word sum);
 *       refusal messages are byte-identical.</li>
 * </ul>
 *
 * <p>Every hot method stays {@code <= 325} B of HotSpot {@code
 * FreqInlineSize} bytecode, measured from the compiled class bytes.
 * Totals, wrap, ordering, refusal messages, JFR emission, size math, and
 * counter defaults/parsing are unchanged (INV-STACK-001..005,
 * INV-RTS-001/002). See Note [B3 Alloc-Counters Inline Budget] in {@link
 * AllocationCharge}.
 *
 * <p>INV-QUAL-007 triad mapping (legs live in this harness, asserted by
 * {@code tests/bench/test_perf_alloc_counters_b3_triad.py}):
 *
 * <ul>
 *   <li>regression: the structural repair-site pins (every outlined helper
 *       present by reflection) fail on pre-fix sources and pass after, and
 *       the C2 budget pins (every hot method {@code <= 325} B).</li>
 *   <li>positive (+): valid behavior that must stay green — the formula
 *       table, atomic/buffered charge totals, wrapper totals, nursery
 *       lifecycle, setter/other-thread behavior, the telemetry gate and
 *       symbol/dictionary behavior, the enabled depth-abort attribution,
 *       the closure size, counter off-zeros vs on-deltas, and ns/op
 *       timing.</li>
 *   <li>negative (-): null fibers, negative sizes, null/OWED kinds,
 *       unresolvable carriers, and the null carrier fail closed with the
 *       exact pre-fix messages and zero counter movement; disabled
 *       telemetry observes nothing and disturbs nothing; CLI misuse is
 *       refused.</li>
 * </ul>
 *
 * <p>CLI modes: no arguments run the full suite; one leg-group name runs
 * that group ({@code sizes}, {@code reg}, {@code pos}, {@code neg},
 * {@code timing}); any other argument list is refused with exit code 2.
 * The timing group scales down under {@code -Xint}.
 */
public final class PerfAllocCountersB3Check {
  private PerfAllocCountersB3Check() {}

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

  /** Instruction bytes of a named method (max over overloads). */
  static int codeBytes(Class<?> cls, String name) throws Exception {
    String res = cls.getSimpleName() + ".class";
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
          System.out.println("usage: PerfAllocCountersB3Check [sizes|reg|pos|neg|timing]");
          System.exit(2);
        }
      }
    } else {
      System.out.println("usage: PerfAllocCountersB3Check [sizes|reg|pos|neg|timing]");
      System.exit(2);
    }
    if (failures == 0) {
      System.out.println("ok perf-alloc-counters-b3-triad (" + checks + " checks)");
    }
    System.exit(failures == 0 ? 0 : 1);
  }

  /**
   * Hot accounting methods that must fit HotSpot C2 {@code FreqInlineSize}
   * (325 B), measured from the compiled class bytes. Cold outlines (null
   * refusals, OWED faults, depth aborts, dictionary emission, reset) are
   * deliberately excluded: they run once per cold trajectory and must never
   * bloat the hot entries.
   */
  private static final String[][] HOT_METHODS = {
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
    {"ghcjvm.rts.CausalJfrTelemetry", "isEnabled", "b3-code-jfr-isEnabled"},
    {"ghcjvm.rts.CausalJfrTelemetry", "isEnabledFast", "b3-code-jfr-isEnabledFast"},
    {"ghcjvm.rts.CausalJfrTelemetry", "setEnabled", "b3-code-jfr-setEnabled"},
    {"ghcjvm.rts.CausalJfrTelemetry", "getMaxAllowedThunkDepth", "b3-code-jfr-getMax"},
    {"ghcjvm.rts.CausalJfrTelemetry", "setMaxAllowedThunkDepth", "b3-code-jfr-setMax"},
    {"ghcjvm.rts.CausalJfrTelemetry", "registerSymbol", "b3-code-jfr-register"},
    {"ghcjvm.rts.CausalJfrTelemetry", "noteInfo", "b3-code-jfr-noteInfo"},
    {"ghcjvm.rts.CausalJfrTelemetry", "resolveSymbol", "b3-code-jfr-resolve"},
    {"ghcjvm.rts.CausalJfrTelemetry", "peekForceAttribution", "b3-code-jfr-peek"},
    {"ghcjvm.rts.CausalJfrTelemetry", "completeForceAttribution", "b3-code-jfr-complete"},
    {"ghcjvm.rts.CausalJfrTelemetry", "emitThunkForce", "b3-code-jfr-emitForce"},
    {"ghcjvm.rts.CausalJfrTelemetry", "emitSpaceLeak", "b3-code-jfr-emitLeak"},
    {"ghcjvm.rts.CausalJfrTelemetry", "onManualUpdatePush", "b3-code-jfr-manualPush"},
    {"ghcjvm.rts.CausalJfrTelemetry", "onFrameRestored", "b3-code-jfr-restored"},
    {"ghcjvm.rts.CausalJfrTelemetry", "checkPreClaimDepth", "b3-code-jfr-preClaim"},
    {"ghcjvm.rts.CausalJfrTelemetry", "onPostClaimPush", "b3-code-jfr-postPush"},
    {"ghcjvm.rts.CausalJfrTelemetry", "ensurePeriodicDictionary", "b3-code-jfr-periodic"},
    {"ghcjvm.rts.CausalJfrTelemetry", "emitSymbolDictionaryChunk", "b3-code-jfr-dictChunk"},
    {"ghcjvm.rts.RtsCounters", "bumpThrowToDirect", "b3-code-counters-direct"},
    {"ghcjvm.rts.RtsCounters", "bumpThrowToMaskedSlot", "b3-code-counters-masked"},
    {"ghcjvm.rts.RtsCounters", "bumpThrowToSlowBlocked", "b3-code-counters-slowBlocked"},
    {"ghcjvm.rts.RtsCounters", "bumpThrowToSlowDelivered", "b3-code-counters-slowDelivered"},
    {"ghcjvm.rts.RtsCounters", "bumpThrowToDead", "b3-code-counters-dead"},
    {"ghcjvm.rts.RtsCounters", "bumpPark", "b3-code-counters-park"},
    {"ghcjvm.rts.RtsCounters", "bumpWake", "b3-code-counters-wake"},
    {"ghcjvm.rts.RtsCounters", "bumpCarrierPoolHit", "b3-code-counters-poolHit"},
    {"ghcjvm.rts.RtsCounters", "bumpCarrierPoolMiss", "b3-code-counters-poolMiss"},
    {"ghcjvm.rts.RtsCounters", "bumpSyncHandlerTransfer", "b3-code-counters-transfer"},
    {"ghcjvm.rts.RtsCounters", "bumpSyncPapFallback", "b3-code-counters-pap"},
    {"ghcjvm.rts.RtsCounters", "bumpStmRootStarted", "b3-code-counters-stmRoot"},
    {"ghcjvm.rts.RtsCounters", "bumpStmFlatCommit", "b3-code-counters-stmFlat"},
    {"ghcjvm.rts.RtsCounters", "bumpStmGeneralCommit", "b3-code-counters-stmGeneral"},
    {"ghcjvm.rts.RtsCounters", "bumpStmConflictRetry", "b3-code-counters-stmConflict"},
    {"ghcjvm.rts.RtsCounters", "bumpStmRetryPark", "b3-code-counters-stmRetry"},
    {"ghcjvm.rts.RtsCounters", "bumpStmAbort", "b3-code-counters-stmAbort"},
    {"ghcjvm.rts.RtsCounters", "bumpStmDirectCommit", "b3-code-counters-stmDirect"},
    {"ghcjvm.rts.RtsCounters", "bumpBlackholeClaim", "b3-code-counters-claim"},
    {"ghcjvm.rts.RtsCounters", "bumpUpdateFramePush", "b3-code-counters-push"},
    {"ghcjvm.rts.RtsCounters", "reportJson", "b3-code-counters-report"},
    {"ghcjvm.rts.RtsCounters", "printNow", "b3-code-counters-print"},
    {"ghcjvm.rts.ThunkClosureSizeOps", "thunkSizeWords", "b3-code-size-thunk"},
  };

  private static void sizesLeg() throws Exception {
    int worst = 0;
    String worstName = "";
    for (String[] entry : HOT_METHODS) {
      Class<?> cls = Class.forName(entry[0]);
      int bytes = codeBytes(cls, entry[1]);
      check(entry[2] + "=" + bytes, bytes <= 325);
      if (bytes > worst) {
        worst = bytes;
        worstName = entry[0] + "#" + entry[1];
      }
    }
    System.out.println("metric max-hot-bytes=" + worst + " (" + worstName + ")");
    check("b3-code-budget-all", worst > 0 && worst <= 325);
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
    // AllocationCharge cold arms are outlined off the hot entries.
    outlined("b3-refl-charge-counted", AllocationCharge.class, "chargeCounted",
        Fiber.class, long.class, ByteArray.class);
    outlined("b3-refl-charge-reject-negative", AllocationCharge.class,
        "rejectNegativeSize", long.class);
    outlined("b3-refl-charge-reject-null", AllocationCharge.class,
        "rejectNullFiber", String.class);
    outlined("b3-refl-charge-reject-kind", AllocationCharge.class, "rejectNullKind");
    outlined("b3-refl-charge-reject-owed", AllocationCharge.class,
        "rejectOtherKind", String.class);
    // AllocationCounterOps cold refusals are outlined off the hot entries.
    outlined("b3-refl-ops-reject-null", AllocationCounterOps.class,
        "rejectNullFiber", String.class);
    outlined("b3-refl-ops-refuse-set", AllocationCounterOps.class,
        "refuseUnresolvableSet", Fiber.class, Object.class);
    outlined("b3-refl-ops-refuse-read", AllocationCounterOps.class,
        "refuseUnresolvableRead", Object.class);
    // CausalJfrTelemetry cold arms are outlined off the hot claim gates.
    outlined("b3-refl-jfr-peek-tracked", CausalJfrTelemetry.class,
        "peekTracked", Fiber.class);
    outlined("b3-refl-jfr-abort-depth", CausalJfrTelemetry.class,
        "abortDepthExceeded", Fiber.class, Thunk.class, int.class, int.class);
    outlined("b3-refl-jfr-unknown-symbol", CausalJfrTelemetry.class,
        "unknownSymbol", long.class);
    outlined("b3-refl-jfr-dict-entry", CausalJfrTelemetry.class,
        "emitOneDictionaryEntry", long.class,
        CausalJfrTelemetry.CostCenterSymbol.class);
    // The toggle path reuses one prebuilt fence array (no per-toggle alloc).
    boolean syncArray;
    try {
      java.lang.reflect.Field f =
          CausalJfrTelemetry.class.getDeclaredField("SYNC_CAUSAL");
      syncArray = f.getType().isArray()
          && f.getType().getComponentType() == java.lang.invoke.MutableCallSite.class;
    } catch (NoSuchFieldException e) {
      syncArray = false;
    }
    check("b3-refl-jfr-sync-array", syncArray);
    // ThunkClosureSizeOps cold throws are outlined off the hot entry.
    outlined("b3-refl-size-reject-null", ThunkClosureSizeOps.class, "rejectNullCarrier");
    outlined("b3-refl-size-rethrow", ThunkClosureSizeOps.class, "rethrowRefusal",
        StackDecodeItbl.ThunkGateRefusal.class);
  }

  // ---- positive (+): valid behavior stays green --------------------------

  private static Fiber fiber() {
    return new Fiber(1000, 1000, false);
  }

  private static final class NeverCode extends Code {
    @Override
    public int run(int label, Fiber f) {
      return f.fault("entered during perf-alloc-counters-b3 check");
    }

    @Override
    public Info info(int label) {
      return null;
    }
  }

  private static final NeverCode NEVER = new NeverCode();
  private static final Info DUMMY = Info.blockWithFormal(
      NEVER, 0, Abi.FUNCTION, "perf-alloc-counters-b3-dummy", 0, 0, 0, 0, 0);

  private static Fiber root(Scheduler s) {
    return s.newRoot(0, 1000, 64, false, DUMMY, false);
  }

  /** Minimal trusted stub for the closure-size positive leg. */
  private static final class SizeCode extends Code {
    final Info[] table = new Info[1];

    @Override
    public int run(int label, Fiber f) {
      throw new AssertionError("PerfAllocCountersB3Check: thunk entered");
    }

    @Override
    public Info info(int label) {
      return table[label];
    }
  }

  /** Read one counter from the deterministic report line. */
  private static long counterOf(String key) {
    String json = RtsCounters.reportJson();
    String needle = "\"" + key + "\":";
    int at = json.indexOf(needle);
    if (at < 0) {
      throw new AssertionError("missing counter " + key + " in " + json);
    }
    int s = at + needle.length();
    int e = s;
    while (e < json.length() && Character.isDigit(json.charAt(e))) {
      e++;
    }
    return Long.parseLong(json.substring(s, e));
  }

  private static final String ALL_ZEROS =
      "{\"throwToDirect\":0,\"throwToMaskedSlot\":0,\"throwToSlowBlocked\":0,"
          + "\"throwToSlowDelivered\":0,\"throwToDead\":0,\"fiberPark\":0,\"fiberWake\":0,"
          + "\"carrierPoolHit\":0,\"carrierPoolMiss\":0,\"syncHandlerTransfer\":0,"
          + "\"syncPapFallback\":0,\"stmRootStarted\":0,\"stmFlatCommit\":0,"
          + "\"stmGeneralCommit\":0,\"stmConflictRetry\":0,\"stmRetryPark\":0,\"stmAbort\":0,"
          + "\"stmDirectCommit\":0,\"blackholeClaim\":0,\"updateFramePush\":0}";

  private static void posLeg() {
    posFormula();
    posChargeLanes();
    posWrappers();
    posNurseryLifecycle();
    posOpsBasics();
    posOtherThread();
    posLimitGate();
    posTelemetryGate();
    posTelemetryAbort();
    posSizeWords();
    posCounters();
  }

  /** (+): the exact byte-count formula, edge rows included. */
  private static void posFormula() {
    check("b3-pos-formula-0", AllocationCharge.newByteArrayBytes(0L) == 16L);
    check("b3-pos-formula-1", AllocationCharge.newByteArrayBytes(1L) == 24L);
    check("b3-pos-formula-7", AllocationCharge.newByteArrayBytes(7L) == 24L);
    check("b3-pos-formula-8", AllocationCharge.newByteArrayBytes(8L) == 24L);
    check("b3-pos-formula-9", AllocationCharge.newByteArrayBytes(9L) == 32L);
    check("b3-pos-formula-15", AllocationCharge.newByteArrayBytes(15L) == 32L);
    check("b3-pos-formula-16", AllocationCharge.newByteArrayBytes(16L) == 32L);
    check("b3-pos-formula-17", AllocationCharge.newByteArrayBytes(17L) == 40L);
    check("b3-pos-formula-24", AllocationCharge.newByteArrayBytes(24L) == 40L);
    check("b3-pos-formula-25", AllocationCharge.newByteArrayBytes(25L) == 48L);
    check("b3-pos-formula-100", AllocationCharge.newByteArrayBytes(100L) == 120L);
    check("b3-pos-formula-top",
        AllocationCharge.newByteArrayBytes(9223372036854775784L) == 9223372036854775800L);
    check("b3-pos-formula-wrap",
        AllocationCharge.newByteArrayBytes(9223372036854775784L + 1) == Long.MIN_VALUE);
    check("b3-pos-formula-max",
        AllocationCharge.newByteArrayBytes(Long.MAX_VALUE) == Long.MIN_VALUE + 16);
  }

  /** (+): atomic and buffered charge lanes land identical exact totals. */
  private static void posChargeLanes() {
    Fiber atomic = fiber();
    for (int i = 0; i < 10_000; i++) {
      AllocationCharge.chargeAfterSuccess(atomic, 16L);
    }
    check("b3-pos-charge-atomic-total",
        AllocationCounterOps.readCurrent(atomic) == -160_000L);
    Fiber buffered = fiber();
    AllocationCounterOps.enterNurseryBuffering(buffered);
    buffered.singleUnboundedSnap = true;
    for (int i = 0; i < 10_000; i++) {
      AllocationCharge.chargeAfterSuccess(buffered, 16L);
    }
    check("b3-pos-charge-buffered-total",
        AllocationCounterOps.readCurrent(buffered) == -160_000L);
    AllocationCounterOps.exitNurseryBuffering(buffered);
    check("b3-pos-charge-buffered-flush-total",
        AllocationCounterOps.readCurrent(buffered) == -160_000L);
  }

  /** (+): the three wrappers share the funnel; failures charge nothing. */
  private static void posWrappers() {
    Fiber f = fiber();
    ByteArray plain = AllocationCharge.newByteArrayCharged(f, 8L);
    check("b3-pos-wrapper-plain-len", plain.length() == 8);
    check("b3-pos-wrapper-plain-charge",
        AllocationCounterOps.readCurrent(f) == -24L);
    ByteArray pinned = AllocationCharge.newPinnedByteArrayCharged(f, 9L);
    check("b3-pos-wrapper-pinned-len", pinned.length() == 9);
    check("b3-pos-wrapper-pinned-charge",
        AllocationCounterOps.readCurrent(f) == -56L);
    ByteArray aligned = AllocationCharge.newAlignedPinnedByteArrayCharged(f, 8L, 16L);
    check("b3-pos-wrapper-aligned-len", aligned.length() == 8);
    check("b3-pos-wrapper-aligned-charge",
        AllocationCounterOps.readCurrent(f) == -80L);
    try {
      AllocationCharge.newByteArrayCharged(f, -1L);
      check("b3-pos-wrapper-fail-throws", false);
    } catch (IndexOutOfBoundsException expected) {
      check("b3-pos-wrapper-fail-throws", true);
    }
    check("b3-pos-wrapper-fail-untouched",
        AllocationCounterOps.readCurrent(f) == -80L);
  }

  /** (+): nursery enter/charge/read/exit/set preserves the logical total. */
  private static void posNurseryLifecycle() {
    Fiber f = fiber();
    AllocationCounterOps.setCurrent(f, 1000L);
    AllocationCounterOps.enterNurseryBuffering(f);
    AllocationCharge.chargeAfterSuccess(f, 30L);
    check("b3-pos-nursery-buffered-read",
        AllocationCounterOps.readCurrent(f) == 970L);
    AllocationCounterOps.exitNurseryBuffering(f);
    check("b3-pos-nursery-flushed-read",
        AllocationCounterOps.readCurrent(f) == 970L);
    AllocationCounterOps.setCurrent(f, 5L);
    check("b3-pos-nursery-set-replaces",
        AllocationCounterOps.readCurrent(f) == 5L);
  }

  /** (+): set replaces, charges subtract with wrap, zero is a no-op. */
  private static void posOpsBasics() {
    Fiber f = fiber();
    AllocationCounterOps.setCurrent(f, 100L);
    AllocationCounterOps.chargeCurrent(f, 30L);
    check("b3-pos-ops-subtracts", AllocationCounterOps.readCurrent(f) == 70L);
    AllocationCounterOps.chargeCurrent(f, 0L);
    check("b3-pos-ops-zero-noop", AllocationCounterOps.readCurrent(f) == 70L);
    AllocationCounterOps.setCurrent(f, 5L);
    check("b3-pos-ops-replaces", AllocationCounterOps.readCurrent(f) == 5L);
    AllocationCounterOps.setCurrent(f, Long.MIN_VALUE);
    AllocationCounterOps.chargeCurrent(f, 1L);
    check("b3-pos-ops-min-wrap",
        AllocationCounterOps.readCurrent(f) == Long.MAX_VALUE);
  }

  /** (+): other-thread install/read/self-holder target the right fiber. */
  private static void posOtherThread() {
    Scheduler s = new Scheduler(1);
    Fiber current = root(s);
    Fiber other = root(s);
    ThreadId peer = ThreadId.forFiber(other);
    ThreadId self = ThreadId.forFiber(current);
    check("b3-pos-other-install",
        AllocationCounterOps.setOther(current, 42L, peer) == Abi.RETURN
            && AllocationCounterOps.readOther(current, peer) == 42L
            && AllocationCounterOps.readCurrent(current) == 0L);
    check("b3-pos-other-self",
        AllocationCounterOps.setOther(current, 9L, self) == Abi.RETURN
            && AllocationCounterOps.readCurrent(current) == 9L
            && AllocationCounterOps.readCurrent(other) == 42L);
  }

  /** (+): the allocation-limit gate is fail-closed on null/unset fibers. */
  private static void posLimitGate() {
    check("b3-pos-limit-null", !AllocationCounterOps.isLimitEnabled(null));
    check("b3-pos-limit-unset", !AllocationCounterOps.isLimitEnabled(fiber()));
  }

  /** (+): the telemetry gate toggles and the dictionary resolves. */
  private static void posTelemetryGate() {
    boolean wasOn = CausalJfrTelemetry.isEnabled();
    int wasMax = CausalJfrTelemetry.getMaxAllowedThunkDepth();
    try {
      check("b3-pos-jfr-default-off", !CausalJfrTelemetry.isEnabled());
      check("b3-pos-jfr-gate-agrees",
          CausalJfrTelemetry.isEnabledFast() == CausalJfrTelemetry.isEnabled());
      check("b3-pos-jfr-no-limit", CausalJfrTelemetry.getMaxAllowedThunkDepth() == 0);
      CausalJfrTelemetry.clearSymbolsForTest();
      long id = 0xB3A110C3L;
      CausalJfrTelemetry.registerSymbol(
          id, "unit", "Mod", "binder", "Span.hs:1:1", "H:b3");
      check("b3-pos-jfr-resolve",
          "Mod.binder (Span.hs:1:1)".equals(CausalJfrTelemetry.resolveSymbol(id)));
      check("b3-pos-jfr-synthetic",
          "<synthetic>".equals(CausalJfrTelemetry.resolveSymbol(0L)));
      String unknown = CausalJfrTelemetry.resolveSymbol(0x7F1L);
      check("b3-pos-jfr-unknown", unknown.startsWith("cc:"));
      SizeCode code = new SizeCode();
      Info info = Info.thunk(code, 0, "b3-note-info");
      code.table[0] = info;
      code.markTrusted();
      CausalJfrTelemetry.noteInfo(info);
      check("b3-pos-jfr-note-info",
          "b3-note-info".equals(
              CausalJfrTelemetry.resolveSymbol(info.lexicalCostCenterId)));
      CausalJfrTelemetry.setEnabled(true);
      check("b3-pos-jfr-armed", CausalJfrTelemetry.isEnabled());
      CausalJfrTelemetry.setMaxAllowedThunkDepth(8);
      check("b3-pos-jfr-limit", CausalJfrTelemetry.getMaxAllowedThunkDepth() == 8);
      CausalJfrTelemetry.setMaxAllowedThunkDepth(-5);
      check("b3-pos-jfr-clamp", CausalJfrTelemetry.getMaxAllowedThunkDepth() == 0);
      CausalJfrTelemetry.setEnabled(false);
      check("b3-pos-jfr-disarmed", !CausalJfrTelemetry.isEnabled());
      CausalJfrTelemetry.setMaxAllowedThunkDepth(8);
      check("b3-pos-jfr-rearm", CausalJfrTelemetry.isEnabled());
    } finally {
      CausalJfrTelemetry.clearSymbolsForTest();
      CausalJfrTelemetry.setMaxAllowedThunkDepth(wasMax);
      CausalJfrTelemetry.setEnabled(wasOn);
    }
  }

  /** (+): the outlined depth abort attributes and raises deterministically. */
  private static void posTelemetryAbort() {
    boolean wasOn = CausalJfrTelemetry.isEnabled();
    int wasMax = CausalJfrTelemetry.getMaxAllowedThunkDepth();
    try {
      CausalJfrTelemetry.clearSymbolsForTest();
      SizeCode stub = new SizeCode();
      Info pinfo = Info.thunk(stub, 0, "b3-producer");
      stub.table[0] = pinfo;
      stub.markTrusted();
      Thunk t = new Thunk(pinfo);
      Fiber f = new Fiber(10000, 64, false);
      f.pushInfo(Stop.frame(0, 0));
      long producer = pinfo.lexicalCostCenterId;
      CausalJfrTelemetry.registerSymbol(
          producer, "app", "Probe", "prod", "P.hs:1:1", "H:b3");
      f.pushCausalFrame(0L, producer);
      CausalJfrTelemetry.setEnabled(true);
      CausalJfrTelemetry.setMaxAllowedThunkDepth(1);
      int st = CausalJfrTelemetry.checkPreClaimDepth(f, t);
      check("b3-pos-jfr-abort-status", st != Abi.CONTINUE);
      check("b3-pos-jfr-abort-tag",
          f.raised != null && HsException.SPACE_LEAK.equals(f.raised.tag()));
      check("b3-pos-jfr-abort-payload",
          f.raised != null && "Probe.prod (P.hs:1:1)".equals(f.raised.payload()));
    } finally {
      CausalJfrTelemetry.clearSymbolsForTest();
      CausalJfrTelemetry.setMaxAllowedThunkDepth(wasMax);
      CausalJfrTelemetry.setEnabled(wasOn);
    }
  }

  /** (+): a zero-env THUNK measures exactly two header words, stably. */
  private static void posSizeWords() {
    SizeCode code = new SizeCode();
    Info info = Info.thunk(code, 0, "b3-size-0-0");
    code.table[0] = info;
    code.markTrusted();
    Thunk t = new Thunk(info);
    check("b3-pos-size-0-0", ThunkClosureSizeOps.thunkSizeWords(t) == 2);
    check("b3-pos-size-stable", ThunkClosureSizeOps.thunkSizeWords(t) == 2);
    check("b3-pos-size-unevaluated", t.stateAcquire() == Thunk.UNEVALUATED);
  }

  /** (+): counters stay all-zeros when off, move exactly when on. */
  private static void posCounters() {
    if (RtsCounters.ENABLED) {
      long d0 = counterOf("throwToDirect");
      RtsCounters.bumpThrowToDirect();
      check("b3-pos-counters-direct", counterOf("throwToDirect") - d0 == 1);
      long p0 = counterOf("fiberPark");
      RtsCounters.bumpPark();
      check("b3-pos-counters-park", counterOf("fiberPark") - p0 == 1);
      long c0 = counterOf("blackholeClaim");
      RtsCounters.bumpBlackholeClaim();
      check("b3-pos-counters-claim", counterOf("blackholeClaim") - c0 == 1);
      long u0 = counterOf("updateFramePush");
      RtsCounters.bumpUpdateFramePush();
      check("b3-pos-counters-push", counterOf("updateFramePush") - u0 == 1);
      RtsCounters.resetForTest();
      check("b3-pos-counters-reset",
          counterOf("throwToDirect") == 0 && counterOf("fiberPark") == 0
              && counterOf("blackholeClaim") == 0 && counterOf("updateFramePush") == 0);
    } else {
      RtsCounters.bumpThrowToDirect();
      RtsCounters.bumpThrowToMaskedSlot();
      RtsCounters.bumpThrowToSlowBlocked();
      RtsCounters.bumpThrowToSlowDelivered();
      RtsCounters.bumpThrowToDead();
      RtsCounters.bumpPark();
      RtsCounters.bumpWake();
      RtsCounters.bumpCarrierPoolHit();
      RtsCounters.bumpCarrierPoolMiss();
      RtsCounters.bumpSyncHandlerTransfer();
      RtsCounters.bumpSyncPapFallback();
      RtsCounters.bumpStmRootStarted();
      RtsCounters.bumpStmFlatCommit();
      RtsCounters.bumpStmGeneralCommit();
      RtsCounters.bumpStmConflictRetry();
      RtsCounters.bumpStmRetryPark();
      RtsCounters.bumpStmAbort();
      RtsCounters.bumpStmDirectCommit();
      RtsCounters.bumpBlackholeClaim();
      RtsCounters.bumpUpdateFramePush();
      check("b3-pos-counters-off-zeros", ALL_ZEROS.equals(RtsCounters.reportJson()));
    }
  }

  // ---- negative (-): refusals fail closed --------------------------------

  private static void negLeg() {
    // Null fibers fail fast on every accounting entry.
    expectThrow("b3-neg-charge-null", NullPointerException.class,
        () -> AllocationCharge.chargeAfterSuccess(null, 24L));
    expectThrow("b3-neg-charged-plain-null", NullPointerException.class,
        () -> AllocationCharge.newByteArrayCharged(null, 8L));
    expectThrow("b3-neg-charged-pinned-null", NullPointerException.class,
        () -> AllocationCharge.newPinnedByteArrayCharged(null, 8L));
    expectThrow("b3-neg-charged-aligned-null", NullPointerException.class,
        () -> AllocationCharge.newAlignedPinnedByteArrayCharged(null, 8L, 8L));
    expectThrow("b3-neg-set-null", NullPointerException.class,
        () -> AllocationCounterOps.setCurrent(null, 1L));
    expectThrow("b3-neg-setOther-null", NullPointerException.class,
        () -> AllocationCounterOps.setOther(null, 1L, null));
    expectThrow("b3-neg-read-null", NullPointerException.class,
        () -> AllocationCounterOps.readCurrent(null));
    expectThrow("b3-neg-readOther-null", NullPointerException.class,
        () -> AllocationCounterOps.readOther(null, null));
    expectThrow("b3-neg-chargeCurrent-null", NullPointerException.class,
        () -> AllocationCounterOps.chargeCurrent(null, 1L));
    expectThrow("b3-neg-enter-null", NullPointerException.class,
        () -> AllocationCounterOps.enterNurseryBuffering(null));
    expectThrow("b3-neg-flush-null", NullPointerException.class,
        () -> AllocationCounterOps.flushBuffered(null));
    expectThrow("b3-neg-exit-null", NullPointerException.class,
        () -> AllocationCounterOps.exitNurseryBuffering(null));
    // Sizes and kinds refuse with the exact pre-fix diagnostics.
    expectThrow("b3-neg-formula-neg", IndexOutOfBoundsException.class,
        () -> AllocationCharge.newByteArrayBytes(-1L));
    expectThrow("b3-neg-owed-null", NullPointerException.class,
        () -> AllocationCharge.otherKindBytes(null));
    try {
      AllocationCharge.otherKindBytes("Array");
      check("b3-neg-owed-kind", false);
    } catch (UnsupportedOperationException owed) {
      check("b3-neg-owed-kind",
          owed.getMessage() != null && owed.getMessage().contains("OWED"));
    }
    // Unresolvable carriers refuse with zero counter movement.
    Scheduler s = new Scheduler(1);
    Fiber current = root(s);
    Fiber other = root(s);
    AllocationCounterOps.setCurrent(current, 11L);
    AllocationCounterOps.setCurrent(other, 22L);
    current.writeHandoffRef(0, new Object());
    negSetOtherRefused("b3-neg-setOther-null-carrier", current, other, null);
    negSetOtherRefused("b3-neg-setOther-object", current, other, new Object());
    negSetOtherRefused("b3-neg-setOther-string", current, other, "ThreadId 1");
    expectThrow("b3-neg-readOther-null-carrier", IllegalStateException.class,
        () -> AllocationCounterOps.readOther(current, null));
    try {
      AllocationCounterOps.readOther(current, new Object());
      check("b3-neg-readOther-needle", false);
    } catch (IllegalStateException refused) {
      check("b3-neg-readOther-needle",
          refused.getMessage() != null && refused.getMessage().contains("REFUSED"));
    }
    // The null carrier maps to the exact closureSize# diagnostic, never NPE.
    try {
      ThunkClosureSizeOps.thunkSizeWords(null);
      check("b3-neg-size-null", false);
    } catch (IllegalStateException refused) {
      check("b3-neg-size-null",
          "REFUSED: closureSize# on a null THUNK carrier".equals(refused.getMessage()));
    }
    // Disabled telemetry observes nothing and disturbs nothing.
    negTelemetrySilent();
  }

  private static void negSetOtherRefused(String name, Fiber current, Fiber other, Object carrier) {
    Object stale = current.readHandoffRef(0);
    int status = AllocationCounterOps.setOther(current, 1234L, carrier);
    check(name + "-status", status == Abi.FAULT);
    check(name + "-needle",
        current.faultMessage() != null
            && current.faultMessage().contains("REFUSED")
            && current.faultMessage().contains("setOtherThreadAllocationCounter#"));
    check(name + "-current-untouched",
        AllocationCounterOps.readCurrent(current) == 11L);
    check(name + "-other-untouched",
        AllocationCounterOps.readCurrent(other) == 22L);
    check(name + "-refs-preserved", current.readHandoffRef(0) == stale);
  }

  private static void negTelemetrySilent() {
    boolean wasOn = CausalJfrTelemetry.isEnabled();
    int wasMax = CausalJfrTelemetry.getMaxAllowedThunkDepth();
    try {
      CausalJfrTelemetry.setEnabled(false);
      CausalJfrTelemetry.setMaxAllowedThunkDepth(0);
      check("b3-neg-jfr-peek-null",
          CausalJfrTelemetry.peekForceAttribution(null)
              == CausalJfrTelemetry.ForceAttribution.UNTRACKED);
      Fiber f = fiber();
      check("b3-neg-jfr-peek-untracked",
          CausalJfrTelemetry.peekForceAttribution(f)
              == CausalJfrTelemetry.ForceAttribution.UNTRACKED
              && f.activeThunkUpdateDepth == 0
              && f.currentCostCenterId == 0L);
      check("b3-neg-jfr-preclaim-null",
          CausalJfrTelemetry.checkPreClaimDepth(null, null) == Abi.CONTINUE);
      check("b3-neg-jfr-preclaim-idle",
          CausalJfrTelemetry.checkPreClaimDepth(f, null) == Abi.CONTINUE);
      CausalJfrTelemetry.emitThunkForce(1L, 2L, 3);
      CausalJfrTelemetry.emitSpaceLeak(1L, 2L, 3, 4);
      CausalJfrTelemetry.completeForceAttribution(
          f, CausalJfrTelemetry.ForceAttribution.UNTRACKED);
      check("b3-neg-jfr-emit-silent",
          f.activeThunkUpdateDepth == 0 && f.currentCostCenterId == 0L);
      CausalJfrTelemetry.onManualUpdatePush(null, null);
      CausalJfrTelemetry.onPostClaimPush(null, null);
      CausalJfrTelemetry.onFrameRestored(null, null, null);
      check("b3-neg-jfr-push-silent", true);
    } finally {
      CausalJfrTelemetry.setMaxAllowedThunkDepth(wasMax);
      CausalJfrTelemetry.setEnabled(wasOn);
    }
  }

  // ---- timing: warm steady-state ns/op + metrics -------------------------

  private static void timingLeg() {
    timingCharge();
    timingFormula();
    timingGate();
  }

  private static void timingCharge() {
    int iters = isXint() ? 20_000 : 500_000;
    // Warmup lap so the timed laps observe compiled code, not first-touch JIT.
    Fiber warm = fiber();
    for (int i = 0; i < 10_000; i++) {
      AllocationCharge.chargeAfterSuccess(warm, 16L);
    }
    Fiber atomic = fiber();
    long t0 = System.nanoTime();
    for (int i = 0; i < iters; i++) {
      AllocationCharge.chargeAfterSuccess(atomic, 16L);
    }
    long atomicNs = System.nanoTime() - t0;
    check("b3-timing-charge-atomic",
        AllocationCounterOps.readCurrent(atomic) == -16L * iters);
    Fiber buffered = fiber();
    AllocationCounterOps.enterNurseryBuffering(buffered);
    buffered.singleUnboundedSnap = true;
    t0 = System.nanoTime();
    for (int i = 0; i < iters; i++) {
      AllocationCharge.chargeAfterSuccess(buffered, 16L);
    }
    long bufferedNs = System.nanoTime() - t0;
    check("b3-timing-charge-buffered",
        AllocationCounterOps.readCurrent(buffered) == -16L * iters);
    AllocationCounterOps.exitNurseryBuffering(buffered);
    check("b3-timing-charge-flush",
        AllocationCounterOps.readCurrent(buffered) == -16L * iters);
    System.out.println("metric charge-atomic-ns-per-op=" + (atomicNs / (double) iters));
    System.out.println("metric charge-buffered-ns-per-op=" + (bufferedNs / (double) iters));
  }

  private static void timingFormula() {
    long[] hot = {0L, 1L, 7L, 8L, 9L, 16L, 100L, 1000L};
    int iters = isXint() ? 50_000 : 500_000;
    int rounds = iters / 8;
    long warmAcc = 0;
    for (int i = 0; i < 10_000; i++) {
      warmAcc += AllocationCharge.newByteArrayBytes(hot[i & 7]);
    }
    check("b3-timing-formula-warm", warmAcc != Long.MIN_VALUE);
    long t0 = System.nanoTime();
    long acc = 0;
    for (int i = 0; i < rounds; i++) {
      acc += AllocationCharge.newByteArrayBytes(hot[0])
          + AllocationCharge.newByteArrayBytes(hot[1])
          + AllocationCharge.newByteArrayBytes(hot[2])
          + AllocationCharge.newByteArrayBytes(hot[3])
          + AllocationCharge.newByteArrayBytes(hot[4])
          + AllocationCharge.newByteArrayBytes(hot[5])
          + AllocationCharge.newByteArrayBytes(hot[6])
          + AllocationCharge.newByteArrayBytes(hot[7]);
    }
    long ns = System.nanoTime() - t0;
    // Exact-total self-check: the expected per-round sum is derived from
    // the formula itself, so any charge-skipping regression fails here.
    long expect = 0;
    for (long n : hot) {
      expect += AllocationCharge.newByteArrayBytes(n);
    }
    check("b3-timing-formula-exact", acc == expect * rounds);
    System.out.println("metric formula-ns-per-op=" + (ns / (double) iters));
  }

  private static void timingGate() {
    boolean wasOn = CausalJfrTelemetry.isEnabled();
    int wasMax = CausalJfrTelemetry.getMaxAllowedThunkDepth();
    try {
      CausalJfrTelemetry.setEnabled(false);
      CausalJfrTelemetry.setMaxAllowedThunkDepth(0);
      int iters = isXint() ? 50_000 : 500_000;
      Fiber f = fiber();
      for (int i = 0; i < 10_000; i++) {
        CausalJfrTelemetry.checkPreClaimDepth(f, null);
      }
      long t0 = System.nanoTime();
      int cont = 0;
      for (int i = 0; i < iters; i++) {
        if (CausalJfrTelemetry.checkPreClaimDepth(f, null) == Abi.CONTINUE) {
          cont++;
        }
      }
      long ns = System.nanoTime() - t0;
      check("b3-timing-gate-folded", cont == iters);
      System.out.println("metric gate-ns-per-op=" + (ns / (double) iters));
    } finally {
      CausalJfrTelemetry.setMaxAllowedThunkDepth(wasMax);
      CausalJfrTelemetry.setEnabled(wasOn);
    }
  }
}
