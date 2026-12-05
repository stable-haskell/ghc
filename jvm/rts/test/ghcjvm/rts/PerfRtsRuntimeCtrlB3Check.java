// SPDX-License-Identifier: Apache-2.0
// Goal-0005-Category: none
package ghcjvm.rts;

import java.io.InputStream;
import java.lang.classfile.ClassFile;
import java.lang.classfile.ClassModel;
import java.lang.classfile.CodeElement;
import java.lang.classfile.Instruction;
import java.lang.classfile.MethodModel;
import java.lang.classfile.Opcode;
import java.lang.classfile.attribute.CodeAttribute;
import java.lang.management.ManagementFactory;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.List;
import java.util.Map;

/**
 * P0 slice {@code perf-rts-runtime-ctrl-b3} (Goal 0005 {@code perf-parity-100pct}):
 * 100% general-purpose RTS control/telemetry fast-path, bytecode-budget and
 * zero-allocation improvements (no benchmark, module, symbol or constant
 * special-casing; no new flags).
 *
 * <p>Production deltas under test (owned {@code jvm/rts/src/ghcjvm/rts/}
 * surface only):
 *
 * <ul>
 *   <li>{@link RaiseResume#run}: the unarmed-resume fault moves to the cold
 *       {@code failUnarmed} helper with a byte-identical diagnostic.</li>
 *   <li>{@link RealFastOps}: the {@code %} leg peeks the denominator sign
 *       once ({@code peekDenominatorSign} with the {@code DECLINE} sentinel)
 *       before paying for the {@code integerAbs} leg, so an unevaluated or
 *       misshapen denominator declines without entering it (the peek forces
 *       nothing, so the pinned forcing order is unchanged); the {@code +}
 *       leg shares one {@code allEvaluated} evaluated-shape probe instead of
 *       four inline unwraps.</li>
 *   <li>{@link ProfReportEmitter}: the four attribution entries share one
 *       {@code liveCellFor} / one {@code pathCellFor} cell lookup instead of
 *       four inline get-plus-cap-plus-create sequences (identical
 *       fail-closed budget discipline), so the hot entries carry zero
 *       {@code invokedynamic}.</li>
 *   <li>{@link RtsCounters#reportJson}: one pre-sized {@code StringBuilder}
 *       instead of a 20-link concat chain (declaration order and spelling
 *       unchanged; cold print/shutdown/test path only).</li>
 *   <li>{@link RtsSwitchPoints#isSingleCarrierFast}: one folded
 *       {@code SP_SINGLE_CAPABILITY && SP_NO_PIN_OR_SHRINK} invoker instead
 *       of two separate {@code invokeExact} sites (identical verdict by
 *       {@code &&} associativity).</li>
 *   <li>{@link OwnerActivity}: the four registration tails share
 *       {@code registerLocked} overloads and the foreign-owner plus
 *       abort-diagnostic renders move to cold helpers with byte-identical
 *       text.</li>
 *   <li>{@link ProgramArgv#requireOutCell}: the six refusal renders move to
 *       cold helpers with byte-identical diagnostics, so the hot fill path
 *       carries no string materialization.</li>
 * </ul>
 *
 * <p>Covers the mandatory INV-QUAL-007 {@code +} / {@code -} / regression
 * test triad in one file:
 *
 * <ul>
 *   <li>regression: the new outlined entries are pinned present (absent
 *       pre-fix, so those legs fail first and pass after), every hot entry
 *       fits the 325B C2 {@code FreqInlineSize} budget, allocation-free
 *       paths carry zero inline {@code NEW}, and the hot entries carry
 *       zero {@code invokedynamic};</li>
 *   <li>positive (+): armed raise/resume dispatch, exact Ratio reduce /
 *       {@code %} / {@code +} pairs, profiling attribution and live
 *       {@code .prof} rendering, argv capture/fill, switch-point guard
 *       fusion, classfile parse plus HotSpot verification of every touched
 *       class, and warm timing;</li>
 *   <li>negative (-): unarmed resume, thunk/zero denominators, disabled
 *       profiling, argv and option refusals fail closed with the exact
 *       pre-fix classes and messages.</li>
 * </ul>
 *
 * <p>Run in default mode and additionally under {@code -Xint},
 * {@code -XX:TieredStopAtLevel=1} and
 * {@code -XX:+UseCompactObjectHeaders}, always with {@code -Xverify:all}.
 * Bytecode budgets are tier-independent (measured from the class bytes);
 * only the wall-clock bound is mode-aware via a generous ceiling.
 */
public final class PerfRtsRuntimeCtrlB3Check {
  private PerfRtsRuntimeCtrlB3Check() {}

  private static final List<String> FAILURES = new ArrayList<>();

  private static int checks;

  private static void check(String name, boolean ok, String detail) {
    if (!ok) {
      FAILURES.add(name);
      System.out.println("FAIL " + name + (detail.isEmpty() ? "" : ": " + detail));
    } else {
      System.out.println("ok " + name + (detail.isEmpty() ? "" : " " + detail));
    }
    checks++;
  }

  private static void check(String name, boolean ok) {
    check(name, ok, "");
  }

  /** Boolean leg: the reason prints only on failure, keeping success lines clean. */
  private static void checkQuiet(String name, boolean ok, String reason) {
    check(name, ok, ok ? "" : reason);
  }

  /** True under the interpreter or C1-only tiers (no escape analysis). */
  private static final boolean LOW_TIER = isLowTier();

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

  public static int run() {
    FAILURES.clear();
    checks = 0;
    try {
      regressionEntriesPresent();
    } catch (Throwable t) {
      check("b3-refl-ran", false, t.toString());
    }
    try {
      regressionBudgets();
    } catch (Throwable t) {
      check("b3-code-ran", false, t.toString());
    }
    try {
      dispatchLegs();
    } catch (Throwable t) {
      check("b3-pos-dispatch-ran", false, t.toString());
    }
    try {
      counterProfileLegs();
    } catch (Throwable t) {
      check("b3-pos-countprof-ran", false, t.toString());
    }
    try {
      verifyLegs();
    } catch (Throwable t) {
      check("b3-pos-verify-ran", false, t.toString());
    }
    try {
      timingLegs();
    } catch (Throwable t) {
      check("b3-pos-timing-ran", false, t.toString());
    }
    try {
      negativeLegs();
    } catch (Throwable t) {
      check("b3-neg-ran", false, t.toString());
    }
    int n = FAILURES.size();
    if (n == 0) {
      System.out.println("ok perf-runtimectrl-b3-triad (" + checks + " checks)");
    }
    return n;
  }

  public static void main(String[] args) {
    int n = run();
    if (n != 0) {
      System.exit(1);
    }
  }

  // ------------------------------------------------------------ scaffolding

  private static final Info INFO_IS =
      Info.constructor("IS", 1, new byte[] {Abi.REP_INT});
  private static final Info INFO_IP =
      Info.constructor("IP", 2, new byte[] {Abi.REP_REF});
  private static final Info INFO_IN =
      Info.constructor("IN", 3, new byte[] {Abi.REP_REF});

  private static Fiber fiber() {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1 << 16, true);
    f.pushInfo(Stop.frame(0, 1));
    return f;
  }

  private static Object boxIS(Fiber f, long v) {
    return BigNatOps.boxIS(f, v, INFO_IS);
  }

  private static long smallValue(Object o) {
    if (o instanceof Con.W1 w) {
      return w.w0;
    }
    throw new AssertionError("not a small int: " + o);
  }

  // ------------------------------------------------- bytecode-shape helpers

  /** Instruction-byte size of every declared method in one class. */
  private static Map<String, List<Integer>> codeSizes(Class<?> cls) throws Exception {
    String resource = cls.getSimpleName() + ".class";
    try (InputStream in = cls.getResourceAsStream(resource)) {
      if (in == null) {
        throw new IllegalStateException(cls.getSimpleName() + ".class bytes unavailable");
      }
      byte[] bytes = in.readAllBytes();
      ClassModel model = ClassFile.of().parse(bytes);
      Map<String, List<Integer>> out = new HashMap<>();
      for (MethodModel m : model.methods()) {
        int n = 0;
        boolean hasCode = false;
        if (!m.code().isEmpty()) {
          hasCode = true;
          var code = m.code().get();
          if (code instanceof CodeAttribute attr) {
            for (CodeElement e : attr.elementList()) {
              if (e instanceof Instruction i) {
                n += i.sizeInBytes();
              }
            }
          }
        }
        if (hasCode) {
          out.computeIfAbsent(m.methodName().stringValue(), k -> new ArrayList<>()).add(n);
        }
      }
      return out;
    }
  }

  /** Total opcode count across every overload of one method name. */
  private static int countOp(Class<?> cls, String method, Opcode op) throws Exception {
    String resource = cls.getSimpleName() + ".class";
    try (InputStream in = cls.getResourceAsStream(resource)) {
      if (in == null) {
        throw new IllegalStateException(cls.getSimpleName() + ".class bytes unavailable");
      }
      byte[] bytes = in.readAllBytes();
      int total = 0;
      boolean found = false;
      for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
        if (!m.methodName().stringValue().equals(method) || m.code().isEmpty()) {
          continue;
        }
        found = true;
        var code = m.code().get();
        if (code instanceof CodeAttribute attr) {
          for (CodeElement e : attr.elementList()) {
            if (e instanceof Instruction i && i.opcode() == op) {
              total++;
            }
          }
        }
      }
      if (!found) {
        throw new IllegalStateException(method + " not found in " + cls.getSimpleName());
      }
      return total;
    }
  }

  private static int methodSize(Class<?> cls, String method) throws Exception {
    List<Integer> sizes = codeSizes(cls).get(method);
    if (sizes == null || sizes.isEmpty()) {
      throw new IllegalStateException(method + " has no Code attribute in " + cls.getSimpleName());
    }
    int max = 0;
    for (int n : sizes) {
      max = Math.max(max, n);
    }
    return max;
  }

  private static void budget(String leg, Class<?> cls, String method) throws Exception {
    int n = methodSize(cls, method);
    checkQuiet(leg, n >= 0 && n <= 325,
        cls.getSimpleName() + "." + method + " is " + n + "B > 325B");
    System.out.println("ok " + leg + "-size " + cls.getSimpleName() + "." + method + "=" + n + "B");
    checks++;
  }

  private static void expectHelperAny(String leg, Class<?> cls, String name) {
    boolean found = false;
    for (var m : cls.getDeclaredMethods()) {
      if (m.getName().equals(name)) {
        found = true;
        break;
      }
    }
    checkQuiet(leg, found, "missing cold fault arm " + cls.getSimpleName() + "." + name);
  }

  // ------------------------------------------------- regression: entries

  private static void regressionEntriesPresent() throws Exception {
    expectHelperAny("b3-refl-resume-failunarmed", RaiseResume.class, "failUnarmed");
    expectHelperAny("b3-refl-realfast-peek", RealFastOps.class, "peekDenominatorSign");
    expectHelperAny("b3-refl-realfast-alleval", RealFastOps.class, "allEvaluated");
    boolean declineFound = false;
    try {
      var field = RealFastOps.class.getDeclaredField("DECLINE");
      declineFound = field.getType() == int.class;
    } catch (NoSuchFieldException e) {
      declineFound = false;
    }
    checkQuiet("b3-refl-realfast-decline", declineFound, "DECLINE sentinel missing");
    expectHelperAny("b3-refl-prof-livecell", ProfReportEmitter.class, "liveCellFor");
    expectHelperAny("b3-refl-prof-pathcell", ProfReportEmitter.class, "pathCellFor");
    expectHelperAny("b3-refl-argv-failnotaddr", ProgramArgv.class, "failNotAddr");
    expectHelperAny("b3-refl-argv-failnotnative", ProgramArgv.class, "failNotNative");
    expectHelperAny("b3-refl-argv-failclosedowner", ProgramArgv.class, "failClosedOwner");
    expectHelperAny("b3-refl-argv-failoutofspan", ProgramArgv.class, "failOutOfSpan");
    expectHelperAny("b3-refl-argv-failreadonly", ProgramArgv.class, "failReadOnly");
    expectHelperAny("b3-refl-argv-refuselifted", ProgramArgv.class, "refuseLifted");
    expectHelperAny("b3-refl-owner-register", OwnerActivity.class, "registerLocked");
    expectHelperAny("b3-refl-owner-foreign", OwnerActivity.class, "failForeignOwner");
    expectHelperAny("b3-refl-owner-trace", OwnerActivity.class, "traceAbortFailure");
  }

  // ------------------------------------------------- regression: budgets

  private static void regressionBudgets() throws Exception {
    budget("b3-code-raiseops", RaiseOps.class, "raise");
    budget("b3-code-resume-run", RaiseResume.class, "run");
    int resumeNews = countOp(RaiseResume.class, "run", Opcode.NEW);
    checkQuiet("b3-code-resume-run-nonew", resumeNews == 0,
        "RaiseResume.run still constructs " + resumeNews + " objects inline");
    budget("b3-code-reenter-run", ReEnter.class, "run");
    int reenterNews = countOp(ReEnter.class, "run", Opcode.NEW);
    checkQuiet("b3-code-reenter-run-nonew", reenterNews == 0,
        "ReEnter.run still constructs " + reenterNews + " objects inline");
    budget("b3-code-reduce", RealFastOps.class, "reducePairToScratch");
    budget("b3-code-percent", RealFastOps.class, "percentPairToScratch");
    budget("b3-code-plus", RealFastOps.class, "plusPairToScratch");
    budget("b3-code-peek", RealFastOps.class, "peekDenominatorSign");
    budget("b3-code-alleval", RealFastOps.class, "allEvaluated");
    budget("b3-code-noteentry", ProfReportEmitter.class, "noteEntry");
    budget("b3-code-notealloc", ProfReportEmitter.class, "noteAlloc");
    budget("b3-code-notepathentry", ProfReportEmitter.class, "notePathEntry");
    budget("b3-code-notepathalloc", ProfReportEmitter.class, "notePathAlloc");
    budget("b3-code-livecell", ProfReportEmitter.class, "liveCellFor");
    budget("b3-code-pathcell", ProfReportEmitter.class, "pathCellFor");
    int entryIndy = countOp(ProfReportEmitter.class, "noteEntry", Opcode.INVOKEDYNAMIC);
    int allocIndy = countOp(ProfReportEmitter.class, "noteAlloc", Opcode.INVOKEDYNAMIC);
    int pathEntryIndy =
        countOp(ProfReportEmitter.class, "notePathEntry", Opcode.INVOKEDYNAMIC);
    int pathAllocIndy =
        countOp(ProfReportEmitter.class, "notePathAlloc", Opcode.INVOKEDYNAMIC);
    checkQuiet("b3-code-note-noindy",
        entryIndy == 0 && allocIndy == 0 && pathEntryIndy == 0 && pathAllocIndy == 0,
        "attribution entries still concatenate: entry=" + entryIndy + " alloc=" + allocIndy
            + " pathEntry=" + pathEntryIndy + " pathAlloc=" + pathAllocIndy);
    budget("b3-code-reportjson", RtsCounters.class, "reportJson");
    int reportNews = countOp(RtsCounters.class, "reportJson", Opcode.NEW);
    checkQuiet("b3-code-reportjson-onebuilder", reportNews == 1,
        "reportJson constructs " + reportNews + " objects inline (want the 1 StringBuilder)");
    int reportIndy = countOp(RtsCounters.class, "reportJson", Opcode.INVOKEDYNAMIC);
    checkQuiet("b3-code-reportjson-noindy", reportIndy == 0,
        "reportJson still concatenates inline: indy=" + reportIndy);
    budget("b3-code-bump", RtsCounters.class, "bumpThrowToDirect");
    budget("b3-code-fillargv", ProgramArgv.class, "fillArgv");
    budget("b3-code-requirecell", ProgramArgv.class, "requireOutCell");
    int fillIndy = countOp(ProgramArgv.class, "fillArgv", Opcode.INVOKEDYNAMIC);
    int cellIndy = countOp(ProgramArgv.class, "requireOutCell", Opcode.INVOKEDYNAMIC);
    checkQuiet("b3-code-argv-noindy", fillIndy == 0 && cellIndy == 0,
        "argv fill path still concatenates: fill=" + fillIndy + " cell=" + cellIndy);
    budget("b3-code-begin", OwnerActivity.class, "begin");
    budget("b3-code-close", OwnerActivity.class, "close");
    int beginIndy = countOp(OwnerActivity.class, "begin", Opcode.INVOKEDYNAMIC);
    int closeIndy = countOp(OwnerActivity.class, "close", Opcode.INVOKEDYNAMIC);
    checkQuiet("b3-code-owner-noindy", beginIndy == 0 && closeIndy == 0,
        "owner activity still concatenates: begin=" + beginIndy + " close=" + closeIndy);
    budget("b3-code-carrierfast", RtsSwitchPoints.class, "isSingleCarrierFast");
    budget("b3-code-singlecap", RtsSwitchPoints.class, "isSingleCapability");
    budget("b3-code-fusedgate", RtsSwitchPoints.class, "fastSingleCapNoPinOrShrink");
    budget("b3-code-profileframe-push", ProfileFrame.class, "push");
    budget("b3-code-profileframe-run", ProfileFrame.class, "run");
    int frameRunNews = countOp(ProfileFrame.class, "run", Opcode.NEW);
    checkQuiet("b3-code-profileframe-run-nonew", frameRunNews == 0,
        "ProfileFrame.run still constructs " + frameRunNews + " objects inline");
    budget("b3-code-stackoverflow", RtsExceptions.class, "stackOverflow");
  }

  // ------------------------------------------------- positive: dispatch

  private static void dispatchLegs() throws Exception {
    // Armed raise dispatch: RaiseOps arms the fiber, RaiseResume unwinds.
    Fiber f = fiber();
    Object payload = new Object();
    int status = RaiseOps.raise(f, payload);
    checkQuiet("b3-pos-raise-armed", status == Abi.RAISE,
        "RaiseOps.raise returned " + status);
    boolean armed = f.raised instanceof HsException
        && f.raised.payload() == payload;
    checkQuiet("b3-pos-raise-payload", armed, "raised carrier missing payload");
    int resume = RaiseResume.frame().code.run(0, f);
    checkQuiet("b3-pos-resume-raise", resume == Abi.RAISE, "resume returned " + resume);
    // Re-enter frame: ENTER with the shared frame identity.
    Fiber g = fiber();
    int enter = ReEnter.frame().code.run(0, g);
    checkQuiet("b3-pos-reenter", enter == Abi.ENTER, "re-enter returned " + enter);
    checkQuiet("b3-pos-frame-identity",
        ReEnter.isReEnter(ReEnter.frame()) && RaiseResume.isRaiseResume(RaiseResume.frame())
            && !ReEnter.isReEnter(RaiseResume.frame())
            && !RaiseResume.isRaiseResume(ReEnter.frame()),
        "shared resume-frame identity drift");
    // PROFILE frame: push succeeds, run pops the label and returns.
    Fiber h = fiber();
    boolean pushed = ProfileFrame.push(h, "b3-label");
    int ret = ProfileFrame.frame().code.run(0, h);
    checkQuiet("b3-pos-profile-frame", pushed && ret == Abi.RETURN,
        "pushed=" + pushed + " run=" + ret);
    // Exact Ratio reduce: gcd(6,4)=2 -> (3,2).
    Fiber r = fiber();
    boolean reduced =
        RealFastOps.reducePairToScratch(r, boxIS(r, 6L), boxIS(r, 4L), INFO_IS, INFO_IP, INFO_IN);
    checkQuiet("b3-pos-reduce",
        reduced && smallValue(r.r[0]) == 3L && smallValue(r.r[1]) == 2L,
        "reduce(6,4) declined or misanswered");
    // Exact Ratio %: 6 % 4 = reduce(6*sign(4), |4|) = (3,2).
    Fiber p = fiber();
    boolean percent =
        RealFastOps.percentPairToScratch(p, boxIS(p, 6L), boxIS(p, 4L), INFO_IS, INFO_IP, INFO_IN);
    checkQuiet("b3-pos-percent",
        percent && smallValue(p.r[0]) == 3L && smallValue(p.r[1]) == 2L,
        "percent(6,4) declined or misanswered");
    // Exact Ratio +: 1/2 + 1/3 = 5/6.
    Fiber q = fiber();
    boolean plus = RealFastOps.plusPairToScratch(q, boxIS(q, 1L), boxIS(q, 2L),
        boxIS(q, 1L), boxIS(q, 3L), INFO_IS, INFO_IP, INFO_IN);
    checkQuiet("b3-pos-plus",
        plus && smallValue(q.r[0]) == 5L && smallValue(q.r[1]) == 6L,
        "plus(1/2,1/3) declined or misanswered");
    // Placeholder singletons stay shared and distinct.
    checkQuiet("b3-pos-exc-singleton",
        RtsExceptions.stackOverflow() == RtsExceptions.stackOverflow()
            && RtsExceptions.stackOverflow() != RtsExceptions.blockedIndefinitelyOnSTM(),
        "placeholder identity drift");
    checkQuiet("b3-pos-lock", RtsLock.LOCK != null, "RtsLock missing");
    // Switch-point guards: pristine in this fresh JVM, fused carrier gate
    // tracks registration exactly.
    boolean pristine = RtsSwitchPoints.isSingleCapability()
        && RtsSwitchPoints.isNoPinOrShrink()
        && RtsSwitchPoints.isNoCompactRegions()
        && RtsSwitchPoints.isNoPrompts()
        && RtsSwitchPoints.isNoAsyncThrow()
        && RtsSwitchPoints.isSingleFiberUnbounded();
    checkQuiet("b3-pos-guards-pristine", pristine, "speculation already falsified");
    Thread self = Thread.currentThread();
    RtsSwitchPoints.registerSingleCarrier(self);
    boolean fused = RtsSwitchPoints.isSingleCarrierFast()
        && RtsSwitchPoints.isSingleCarrierCapability();
    RtsSwitchPoints.clearSingleCarrier(self);
    boolean cleared = !RtsSwitchPoints.isSingleCarrierFast();
    checkQuiet("b3-pos-carrier-fused", fused && cleared,
        "fused=" + fused + " cleared=" + cleared);
  }

  // ------------------------------------------------- positive: counters + profiling

  private static void counterProfileLegs() throws Exception {
    // Disabled counters: every bump is a silent no-op, report stays zeros.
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
    String zeros = "{\"throwToDirect\":0,\"throwToMaskedSlot\":0,"
        + "\"throwToSlowBlocked\":0,\"throwToSlowDelivered\":0,\"throwToDead\":0,"
        + "\"fiberPark\":0,\"fiberWake\":0,\"carrierPoolHit\":0,\"carrierPoolMiss\":0,"
        + "\"syncHandlerTransfer\":0,\"syncPapFallback\":0,\"stmRootStarted\":0,"
        + "\"stmFlatCommit\":0,\"stmGeneralCommit\":0,\"stmConflictRetry\":0,"
        + "\"stmRetryPark\":0,\"stmAbort\":0,\"stmDirectCommit\":0,"
        + "\"blackholeClaim\":0,\"updateFramePush\":0}";
    checkQuiet("b3-pos-counters-zero", zeros.equals(RtsCounters.reportJson()),
        RtsCounters.reportJson());
    // Live attribution under the armed profiling gate.
    RtsSwitchPoints.setProfilingEnabled(true);
    try {
      CostCentreStack.CostCentre cc = CostCentreStack.CostCentre.intern("B3M", "b3cc");
      ProfReportEmitter.noteEntry(cc, 8L);
      ProfReportEmitter.noteAlloc(cc, 4L);
      boolean flat = false;
      for (ProfReportEmitter.ProfSample s : ProfReportEmitter.snapshotSamples()) {
        if (s.module().equals("B3M") && s.centre().equals("b3cc")) {
          flat = s.ticks() == 1L && s.entries() == 1L && s.allocBytes() == 12L;
        }
      }
      checkQuiet("b3-pos-prof-flat", flat, "flat counters misattributed");
      CostCentreStack ccs = CostCentreStack.EMPTY.push(cc);
      ProfReportEmitter.notePathEntry(ccs, 8L);
      ProfReportEmitter.notePathAlloc(ccs, 4L);
      boolean path = false;
      for (ProfReportEmitter.PathSample s : ProfReportEmitter.snapshotPaths()) {
        if (s.path().equals("B3M.b3cc")) {
          path = s.depth() == 1 && s.ticks() == 1L && s.entries() == 1L
              && s.allocBytes() == 12L;
        }
      }
      checkQuiet("b3-pos-prof-path", path, "path counters misattributed");
      ProfReportEmitter.RtsProfOptions opts =
          ProfReportEmitter.parseRtsArgs(java.util.List.of("-p", "-xc"));
      checkQuiet("b3-pos-parse", opts.prof() && opts.xc(),
          "parseRtsArgs(-p,-xc) declined");
      Path dir = Files.createTempDirectory("b3-prof");
      Path out = dir.resolve("live.prof");
      boolean wrote = ProfReportEmitter.writeLiveProfReport(out, "b3prog");
      boolean liveOk = wrote && Files.size(out) > 0;
      checkQuiet("b3-pos-prof-report", liveOk,
          "wrote=" + wrote + " out=" + out);
      boolean sameTwice = ProfReportEmitter.writeLiveProfReport(out, "b3prog")
          && Files.size(out) > 0;
      checkQuiet("b3-pos-prof-report-stable", sameTwice, "second render failed");
    } finally {
      RtsSwitchPoints.resetForTests();
    }
    // Argv capture/fill on the hot NULL-cell lane.
    ProgramArgv holder = ProgramArgv.capture("b3prog", java.util.List.of("a", "bb"));
    checkQuiet("b3-pos-argv-arity", holder.argc() == 3, "argc=" + holder.argc());
    Fiber f = fiber();
    f.r[0] = new Object();
    int st = ProgramArgv.fillArgv(f, null, null, holder);
    checkQuiet("b3-pos-argv-fill", st == Abi.RETURN && f.r[0] == null,
        "status=" + st + " stale=" + (f.r[0] != null));
    holder.close();
    holder.close();
    check("b3-pos-argv-close-idempotent", true);
  }

  // ------------------------------------------------- positive: verification

  private static final String[] VERIFY_CLASSES = {"OwnerActivity", "OwnershipResiduals",
      "ProfReportEmitter", "ProfileFrame", "ProgramArgv", "RaiseOps", "RaiseResume",
      "ReEnter", "RealFastOps", "ResumePoint", "RtsCounters", "RtsExceptions",
      "RtsLock", "RtsSwitchPoints"};

  private static void verifyLegs() throws Exception {
    for (String simple : VERIFY_CLASSES) {
      String resource = simple + ".class";
      Class<?> anchor = Class.forName("ghcjvm.rts." + simple);
      byte[] bytes;
      try (InputStream in = anchor.getResourceAsStream(resource)) {
        if (in == null) {
          check("b3-pos-verify-" + simple, false, "class bytes unavailable");
          continue;
        }
        bytes = in.readAllBytes();
      }
      ClassModel model;
      try {
        model = ClassFile.of().parse(bytes);
      } catch (IllegalArgumentException e) {
        check("b3-pos-verify-" + simple, false, "does not parse: " + e.getMessage());
        continue;
      }
      List<VerifyError> errors = ClassFile.of().verify(model);
      checkQuiet("b3-pos-verify-" + simple, errors.isEmpty(),
          errors.isEmpty() ? "" : errors.get(0).getMessage());
    }
  }

  // ------------------------------------------------- positive: timing

  private static void timingLegs() throws Exception {
    Fiber f = fiber();
    int reps = LOW_TIER ? 2000 : 20000;
    long start = System.nanoTime();
    for (int i = 0; i < reps; i++) {
      if (ReEnter.frame().code.run(0, f) != Abi.ENTER) {
        throw new AssertionError("warm re-enter drift");
      }
      if (RtsSwitchPoints.isSingleCarrierFast()) {
        throw new AssertionError("warm carrier drift");
      }
      // Profiling is OFF here (reset above): one volatile gate read, no map.
      ProfReportEmitter.noteEntry(null, 0L);
    }
    long elapsedMs = (System.nanoTime() - start) / 1_000_000L;
    long ceiling = LOW_TIER ? 120_000L : 60_000L;
    checkQuiet("b3-pos-timing", elapsedMs <= ceiling,
        reps + " warm control probes took " + elapsedMs + "ms (ceiling " + ceiling + "ms)");
    System.out.println(
        "ok b3-pos-timing-ms reps=" + reps + " ms=" + elapsedMs + " lowTier=" + LOW_TIER);
    checks++;
  }

  // ------------------------------------------------- negative: refusals

  private static void negativeLegs() throws Exception {
    // Unarmed raise-resume faults with the byte-identical diagnostic.
    Fiber f = fiber();
    int st = RaiseResume.frame().code.run(0, f);
    checkQuiet("b3-neg-raise-unarmed",
        st == Abi.FAULT && "raise-resume without an armed raise".equals(f.faultMessage()),
        "status=" + st + " msg=" + f.faultMessage());
    // Thunk/zero denominators decline (never raise, never diverge).
    Fiber p = fiber();
    boolean thunkDecline = !RealFastOps.percentPairToScratch(p, boxIS(p, 6L),
        new Object(), INFO_IS, INFO_IP, INFO_IN);
    checkQuiet("b3-neg-percent-thunk", thunkDecline, "thunk denominator accepted");
    Fiber r = fiber();
    boolean zeroDecline = !RealFastOps.reducePairToScratch(r, boxIS(r, 6L),
        boxIS(r, 0L), INFO_IS, INFO_IP, INFO_IN);
    checkQuiet("b3-neg-reduce-zero", zeroDecline, "zero denominator accepted");
    Fiber q = fiber();
    boolean plusDecline = !RealFastOps.plusPairToScratch(q, boxIS(q, 1L), boxIS(q, 2L),
        new Object(), boxIS(q, 3L), INFO_IS, INFO_IP, INFO_IN);
    checkQuiet("b3-neg-plus-thunk", plusDecline, "thunk addend accepted");
    // Disabled profiling records nothing and refuses loudly on bad input.
    CostCentreStack.CostCentre cc = CostCentreStack.CostCentre.intern("B3M", "b3neg");
    ProfReportEmitter.noteEntry(cc, 8L);
    boolean silent = ProfReportEmitter.snapshotSamples().stream()
        .noneMatch(s -> s.module().equals("B3M") && s.centre().equals("b3neg"));
    checkQuiet("b3-neg-prof-disabled", silent, "disabled gate recorded");
    String nullArgs = null;
    try {
      ProfReportEmitter.parseRtsArgs(null);
      nullArgs = "accepted";
    } catch (IllegalArgumentException e) {
      nullArgs = e.getMessage();
    }
    checkQuiet("b3-neg-args-null", "profiling args must not be null".equals(nullArgs), nullArgs);
    String unknown = null;
    try {
      ProfReportEmitter.parseRtsArgs(java.util.List.of("-px"));
      unknown = "accepted";
    } catch (IllegalArgumentException e) {
      unknown = e.getMessage();
    }
    checkQuiet("b3-neg-args-unknown", "unknown profiling option: -px".equals(unknown), unknown);
    String emptyProg = null;
    try {
      ProfReportEmitter.profOutputPath("");
      emptyProg = "accepted";
    } catch (IllegalArgumentException e) {
      emptyProg = e.getMessage();
    }
    checkQuiet("b3-neg-args-emptyprog",
        "prof report needs a program name".equals(emptyProg), emptyProg);
    Fiber x = fiber();
    boolean emptyXc = ProfReportEmitter.xcTrace(x, null).isEmpty();
    checkQuiet("b3-neg-xc-off", emptyXc, "xc rendered while disabled");
    boolean unwritten = !ProfReportEmitter.writeLiveProfReport(
        Path.of("b3-must-not-exist.prof"), "b3prog");
    checkQuiet("b3-neg-report-disabled", unwritten, "report wrote while disabled");
    checkQuiet("b3-neg-counters-disabled", !RtsCounters.ENABLED, "counters armed");
    // Argv refusals fail closed with byte-identical diagnostics.
    String nullArgv0 = null;
    try {
      ProgramArgv.capture(null, java.util.List.of());
      nullArgv0 = "accepted";
    } catch (IllegalStateException e) {
      nullArgv0 = e.getMessage();
    }
    checkQuiet("b3-neg-argv-null0",
        "REFUSED: ProgramArgv.capture with null argv0".equals(nullArgv0), nullArgv0);
    String nulArg = null;
    try {
      ProgramArgv.capture("b3prog", java.util.List.of("a\0b"));
      nulArg = "accepted";
    } catch (IllegalStateException e) {
      nulArg = e.getMessage();
    }
    checkQuiet("b3-neg-argv-nul", nulArg != null && nulArg.contains("embedded NUL"),
        String.valueOf(nulArg));
    String nullElem = null;
    try {
      ProgramArgv.capture("b3prog", java.util.Arrays.asList("a", null));
      nullElem = "accepted";
    } catch (IllegalStateException e) {
      nullElem = e.getMessage();
    }
    checkQuiet("b3-neg-argv-nullelem",
        nullElem != null && nullElem.contains("null program arg at index 2"),
        String.valueOf(nullElem));
    String nullFiber = null;
    try {
      ProgramArgv.fillArgv(null, null, null, null);
      nullFiber = "accepted";
    } catch (IllegalStateException e) {
      nullFiber = e.getMessage();
    }
    checkQuiet("b3-neg-argv-nullfiber",
        "REFUSED: getProgArgv with null fiber".equals(nullFiber), nullFiber);
    ProgramArgv holder = ProgramArgv.capture("b3prog", java.util.List.of());
    Fiber g = fiber();
    int badCell = ProgramArgv.fillArgv(g, "not-an-addr", null, holder);
    checkQuiet("b3-neg-argv-badcell",
        badCell == Abi.FAULT
            && ("REFUSED: getProgArgv argc cell is a java.lang.String"
                + " (a NATIVE Addr, null, or nullAddr# is required)").equals(g.faultMessage()),
        "status=" + badCell + " msg=" + g.faultMessage());
    holder.close();
    String usedClosed = null;
    try {
      holder.argc();
      usedClosed = "accepted";
    } catch (IllegalStateException e) {
      usedClosed = e.getMessage();
    }
    checkQuiet("b3-neg-argv-closed",
        "REFUSED: ProgramArgv.argc on a closed holder".equals(usedClosed), usedClosed);
    Fiber h2 = fiber();
    int closedFill = ProgramArgv.fillArgv(h2, null, null, holder);
    checkQuiet("b3-neg-argv-closedfill",
        closedFill == Abi.FAULT
            && "REFUSED: getProgArgv on a closed ProgramArgv holder".equals(h2.faultMessage()),
        "status=" + closedFill + " msg=" + h2.faultMessage());
    Fiber h3 = fiber();
    int nullHolder = ProgramArgv.fillArgv(h3, null, null, null);
    checkQuiet("b3-neg-argv-nullholder",
        nullHolder == Abi.FAULT
            && "REFUSED: getProgArgv with null ProgramArgv holder".equals(h3.faultMessage()),
        "status=" + nullHolder + " msg=" + h3.faultMessage());
  }
}
