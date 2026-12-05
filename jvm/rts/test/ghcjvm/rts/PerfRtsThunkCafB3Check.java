// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import com.sun.management.ThreadMXBean;
import java.io.InputStream;
import java.lang.classfile.ClassFile;
import java.lang.classfile.MethodModel;
import java.lang.classfile.attribute.CodeAttribute;
import java.lang.invoke.MethodHandles;
import java.lang.reflect.InvocationTargetException;
import java.lang.reflect.Method;
import java.util.ArrayList;
import java.util.List;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.TimeUnit;

/**
 * P0 check for the {@code perf-rts-thunk-caf-b3} slice (Goal 0005
 * {@code perf-parity-100pct}).
 *
 * <p>High-impact, 100% general-purpose B3 costs removed from the nine
 * owned thunk/CAF sources (no benchmark, symbol, or workload names
 * anywhere: INV-QUAL-006, zero new flags):
 *
 * <ul>
 *   <li>{@link Thunk}: the forty missing-lane {@code
 *       IndexOutOfBoundsException} assemblies are outlined off the lane
 *       accessors into {@code noWordField}/{@code noRefField} (hot path
 *       is bounds check plus lane read), and the three one-off cold
 *       diagnostics (box-kind mismatch, scalar-force status, negative
 *       selector index) are outlined off the constructor/force paths;
 *       messages are byte-identical.</li>
 *   <li>{@link ThunkPapLayout}: the twelve refusal assemblies are
 *       outlined into cold builders (hot facts keep only comparisons
 *       and branches); every verdict and message is byte-identical.</li>
 *   <li>{@link CafRegistry}: the link-commit conflict diagnostic is
 *       outlined, and the rollback list is allocated lazily on the
 *       first staged insert, so a conflict-free commit allocates no
 *       rollback list.</li>
 *   <li>{@link CafBootstrap}: the demand-hook checked-exception wrap is
 *       outlined off the miss path; hook passthrough (runtime/error)
 *       and miss verdicts are unchanged.</li>
 *   <li>{@link ThunkRevertJournal}: an empty {@code SingleEntry} cell
 *       checkpoints nothing (the live-gated counts prove emptiness
 *       without touching the lanes: no fresh lane arrays, no clones);
 *       a nonzero lane count takes the exact old snapshot path.</li>
 *   <li>{@link ThunkUpdate}, {@link ThunkClosureSizeOps}, {@link
 *       ThunkForceEvent}, {@link CafEntryOps}: already B3-clean;
 *       pinned here for the budget and the behavior contract.</li>
 * </ul>
 *
 * <p>Every hot method stays {@code <= 325} B of HotSpot C2 {@code
 * FreqInlineSize} bytecode, measured from the compiled class bytes.
 * The single-word claim-publish-revert discipline, {@code VarHandle}
 * acquire/release pairing (INV-RTS-004), CAF RTS ownership with no
 * {@code <clinit>} state (INV-RTS-003), and black-hole update/wakeup
 * semantics are untouched. See Note [B3 Thunk CAF Cold-Format
 * Outlining] in {@link Thunk}.
 *
 * <p>INV-QUAL-007 triad mapping (legs live in this harness, asserted by
 * {@code tests/bench/test_perf_rts_thunk_caf_b3_triad.py}):
 *
 * <ul>
 *   <li>regression: the structural repair-site pins (every outlined
 *       helper present by reflection) fail on pre-fix sources and pass
 *       after, the source-shape legs pin the moved arms, and the C2
 *       budget pins (every hot method {@code <= 325} B).</li>
 *   <li>positive (+): single-capability claim/publish/re-enter value
 *       conservation, revert-to-unevaluated, selector peeks, the
 *       layout-fact tables, the journal snapshot/restore paths, the
 *       CAF stage/commit/seal paths, and ns/op timing.</li>
 *   <li>negative (-): lane, layout, link-conflict, demand-wrap, miss,
 *       selector, box-kind, force-status, size, and stage-misuse
 *       refusals fail closed with the exact pre-fix messages and move
 *       no counters.</li>
 * </ul>
 *
 * <p>CLI modes: no arguments run the full suite; one leg-group name runs
 * that group ({@code sizes}, {@code reg}, {@code pos}, {@code neg},
 * {@code timing}); any other argument list is refused with exit code 2.
 */
public final class PerfRtsThunkCafB3Check {
  private PerfRtsThunkCafB3Check() {}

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

  private static void expectThrow(String name, Class<? extends Throwable> want,
      String wantMessage, Runnable body) {
    try {
      body.run();
    } catch (Throwable t) {
      check(name, want.isInstance(t)
          && (wantMessage == null || wantMessage.equals(t.getMessage())));
      return;
    }
    check(name, false);
  }

  private static String invokeHelper(String name, Class<?> cls, String method,
      Class<?>[] params, Object[] args) {
    try {
      Method m = cls.getDeclaredMethod(method, params);
      m.setAccessible(true);
      Object result;
      try {
        result = m.invoke(null, args);
      } catch (InvocationTargetException e) {
        result = e.getCause();
      }
      if (result instanceof Throwable t) {
        check(name, true);
        return t.getMessage();
      }
      check(name, false);
      return null;
    } catch (ReflectiveOperationException e) {
      check(name, false);
      return null;
    }
  }

  private static final ThreadMXBean MX =
      (ThreadMXBean) java.lang.management.ManagementFactory.getThreadMXBean();

  /** Instruction bytes of a named method (max over overloads). */
  static int codeBytes(Class<?> cls, String name) throws Exception {
    String res = cls.getName().replace('.', '/') + ".class";
    byte[] bytes;
    try (InputStream in = cls.getClassLoader().getResourceAsStream(res)) {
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
          System.out.println("usage: PerfRtsThunkCafB3Check [sizes|reg|pos|neg|timing]");
          System.exit(2);
        }
      }
    } else {
      System.out.println("usage: PerfRtsThunkCafB3Check [sizes|reg|pos|neg|timing]");
      System.exit(2);
    }
    if (failures == 0) {
      System.out.println("ok perf-rts-thunk-caf-b3-cases (" + checks + " checks)");
    }
    System.exit(failures == 0 ? 0 : 1);
  }

  /**
   * Hot thunk/CAF methods that must fit HotSpot C2 {@code FreqInlineSize}
   * (325 B), measured from the compiled class bytes. Cold arms (the
   * {@code *Slow}/{@code *BodySlow} suspension/apply paths, the debug
   * journal revert walk, static initializers, test seams) are
   * deliberately excluded: they run once per cold trajectory and must
   * never bloat the hot entries. Nested lane accessors (the outlined
   * throw sites) are pinned separately below.
   */
  private static final String[][] HOT_METHODS = {
    {"ghcjvm.rts.Thunk", "enter", "b3-code-thunk-enter"},
    {"ghcjvm.rts.Thunk", "claimUnevaluated", "b3-code-thunk-claim"},
    {"ghcjvm.rts.Thunk", "tryClaimUnevaluated", "b3-code-thunk-tryClaim"},
    {"ghcjvm.rts.Thunk", "publish", "b3-code-thunk-publish"},
    {"ghcjvm.rts.Thunk", "publishGeneral", "b3-code-thunk-publishGeneral"},
    {"ghcjvm.rts.Thunk", "slowPublish", "b3-code-thunk-slowPublish"},
    {"ghcjvm.rts.Thunk", "revertBlackhole", "b3-code-thunk-revert"},
    {"ghcjvm.rts.Thunk", "payloadIfIndirect", "b3-code-thunk-peek"},
    {"ghcjvm.rts.Thunk", "unwrapWhnfOrNull", "b3-code-thunk-whnf"},
    {"ghcjvm.rts.Thunk", "payload", "b3-code-thunk-payload"},
    {"ghcjvm.rts.Thunk", "stateAcquire", "b3-code-thunk-state"},
    {"ghcjvm.rts.Thunk", "enterIndirectee", "b3-code-thunk-indirectee"},
    {"ghcjvm.rts.Thunk", "forceDirect", "b3-code-thunk-forceDirect"},
    {"ghcjvm.rts.Thunk", "forceForApplyDirect", "b3-code-thunk-forceApply"},
    {"ghcjvm.rts.Thunk", "dispatchShape", "b3-code-thunk-dispatch"},
    {"ghcjvm.rts.Thunk", "canonicalEnv", "b3-code-thunk-canonical"},
    {"ghcjvm.rts.Thunk", "of", "b3-code-thunk-of"},
    {"ghcjvm.rts.Thunk", "cafThunk", "b3-code-thunk-cafThunk"},
    {"ghcjvm.rts.Thunk", "selectorPeek", "b3-code-thunk-selectorPeek"},
    {"ghcjvm.rts.Thunk", "selectorPeekSingle", "b3-code-thunk-selectorPeek1"},
    {"ghcjvm.rts.Thunk", "beginEvaluation", "b3-code-thunk-beginEval"},
    {"ghcjvm.rts.Thunk", "blackholeOwnerAcquire", "b3-code-thunk-owner"},
    {"ghcjvm.rts.Thunk", "publishRaise", "b3-code-thunk-publishRaise"},
    {"ghcjvm.rts.Thunk", "slotAcquire", "b3-code-thunk-slot"},
    {"ghcjvm.rts.Thunk", "refCount", "b3-code-thunk-refCount"},
    {"ghcjvm.rts.Thunk", "wordCount", "b3-code-thunk-wordCount"},
    {"ghcjvm.rts.Thunk", "refAt", "b3-code-thunk-refAt"},
    {"ghcjvm.rts.Thunk", "wordAt", "b3-code-thunk-wordAt"},
    {"ghcjvm.rts.ThunkUpdate", "run", "b3-code-update-run"},
    {"ghcjvm.rts.ThunkUpdate", "unwind", "b3-code-update-unwind"},
    {"ghcjvm.rts.ThunkClosureSizeOps", "thunkSizeWords", "b3-code-size-thunk"},
    {"ghcjvm.rts.ThunkPapLayout", "isGuestPointer", "b3-code-layout-guest"},
    {"ghcjvm.rts.ThunkPapLayout", "ptrCount", "b3-code-layout-ptrCount"},
    {"ghcjvm.rts.ThunkPapLayout", "nonptrCount", "b3-code-layout-nonptr"},
    {"ghcjvm.rts.ThunkPapLayout", "widthGateSatisfied", "b3-code-layout-width"},
    {"ghcjvm.rts.ThunkPapLayout", "thunkNativeType", "b3-code-layout-thunkType"},
    {"ghcjvm.rts.ThunkPapLayout", "papNativeType", "b3-code-layout-papType"},
    {"ghcjvm.rts.ThunkPapLayout", "nativeTypeFor", "b3-code-layout-nativeType"},
    {"ghcjvm.rts.ThunkPapLayout", "offsetsFor", "b3-code-layout-offsets"},
    {"ghcjvm.rts.ThunkPapLayout", "fieldOffsets", "b3-code-layout-fieldOffsets"},
    {"ghcjvm.rts.ThunkPapLayout", "constrTag", "b3-code-layout-constrTag"},
    {"ghcjvm.rts.ThunkPapLayout", "imageTagSlot", "b3-code-layout-tagSlot"},
    {"ghcjvm.rts.ThunkPapLayout", "headerWords", "b3-code-layout-headerWords"},
    {"ghcjvm.rts.ThunkPapLayout", "dataSizeBytes", "b3-code-layout-dataSize"},
    {"ghcjvm.rts.ThunkPapLayout", "numericBase", "b3-code-layout-numericBase"},
    {"ghcjvm.rts.ThunkRevertJournal", "checkpoint", "b3-code-journal-checkpoint"},
    {"ghcjvm.rts.ThunkRevertJournal", "revertTo", "b3-code-journal-revertTo"},
    {"ghcjvm.rts.ThunkRevertJournal", "revertAll", "b3-code-journal-revertAll"},
    {"ghcjvm.rts.ThunkRevertJournal", "clear", "b3-code-journal-clear"},
    {"ghcjvm.rts.ThunkRevertJournal", "size", "b3-code-journal-size"},
    {"ghcjvm.rts.ThunkRevertJournal", "sequence", "b3-code-journal-sequence"},
    {"ghcjvm.rts.CafBootstrap", "bootstrap", "b3-code-caf-bootstrap"},
    {"ghcjvm.rts.CafBootstrap", "slowGetKeyed", "b3-code-caf-slowKeyed"},
    {"ghcjvm.rts.CafBootstrap", "runDemandHook", "b3-code-caf-demand"},
    {"ghcjvm.rts.CafBootstrap", "flushPendingSeals", "b3-code-caf-flush"},
    {"ghcjvm.rts.CafBootstrap", "resetAll", "b3-code-caf-reset"},
    {"ghcjvm.rts.CafEntryOps", "entry", "b3-code-entry"},
    {"ghcjvm.rts.CafEntryOps", "guardedApply", "b3-code-guardedApply"},
    {"ghcjvm.rts.CafRegistry", "get", "b3-code-reg-get"},
    {"ghcjvm.rts.CafRegistry", "putIfAbsent", "b3-code-reg-put"},
    {"ghcjvm.rts.CafRegistry", "lookup", "b3-code-reg-lookup"},
    {"ghcjvm.rts.CafRegistry", "register", "b3-code-reg-register"},
    {"ghcjvm.rts.CafRegistry", "commitLinkStage", "b3-code-reg-commit"},
    {"ghcjvm.rts.CafRegistry", "abortLinkStage", "b3-code-reg-abort"},
    {"ghcjvm.rts.CafRegistry", "beginLinkStage", "b3-code-reg-begin"},
  };

  /** Nested lane accessors carrying the outlined throw sites. */
  private static final String[][] NESTED_BUDGET = {
    {"ghcjvm.rts.Thunk$Env", "wordAt"},
    {"ghcjvm.rts.Thunk$Env", "refAt"},
    {"ghcjvm.rts.Thunk$EnvW2", "wordAt"},
    {"ghcjvm.rts.Thunk$EnvR3", "refAt"},
    {"ghcjvm.rts.Thunk$EnvW1R2", "wordAt"},
    {"ghcjvm.rts.Thunk$EnvW1R2", "refAt"},
    {"ghcjvm.rts.Thunk$EnvW2R1", "wordAt"},
    {"ghcjvm.rts.Thunk$EnvW2R1", "refAt"},
    {"ghcjvm.rts.Thunk$EnvW2R2", "wordAt"},
    {"ghcjvm.rts.Thunk$EnvW2R2", "refAt"},
    {"ghcjvm.rts.Thunk$R1", "refAt"},
    {"ghcjvm.rts.Thunk$R2", "refAt"},
    {"ghcjvm.rts.Thunk$W1", "wordAt"},
    {"ghcjvm.rts.Thunk$W1R1", "wordAt"},
    {"ghcjvm.rts.Thunk$W1R1", "refAt"},
    {"ghcjvm.rts.Thunk$Selector", "<init>"},
    {"ghcjvm.rts.Thunk$Selector", "enter"},
    {"ghcjvm.rts.Thunk$ThunkW1", "checkedBoxInfo"},
    {"ghcjvm.rts.Thunk$PrimResult", "forceLong"},
    {"ghcjvm.rts.ThunkRevertJournal$Entry", "<init>"},
    {"ghcjvm.rts.CafBootstrap$CafSite", "<init>"},
    {"ghcjvm.rts.CafEntryOps$Entry", "run"},
    {"ghcjvm.rts.CafEntryOps$Guard", "run"},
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
    for (String[] entry : NESTED_BUDGET) {
      Class<?> cls = Class.forName(entry[0]);
      int bytes = codeBytes(cls, entry[1]);
      check("b3-code-nested-" + cls.getSimpleName() + "-"
          + entry[1].replace("<", "").replace(">", "") + "=" + bytes,
          bytes <= 325);
      if (bytes > worst) {
        worst = bytes;
        worstName = entry[0] + "#" + entry[1];
      }
    }
    System.out.println("metric max-hot-bytes=" + worst + " (" + worstName + ")");
    check("b3-code-budget-all", worst > 0 && worst <= 325);
  }

  // ---- regression: structural repair-site pins ---------------------------

  private static void outlined(String name, String cls, String method, Class<?>... params) {
    boolean present;
    try {
      Class<?> c = Class.forName(cls);
      c.getDeclaredMethod(method, params);
      present = true;
    } catch (ClassNotFoundException | NoSuchMethodException e) {
      present = false;
    }
    check(name, present);
  }

  private static void regLeg() {
    // Thunk lane accessors route through the two cold builders.
    outlined("b3-refl-thunk-noWord", "ghcjvm.rts.Thunk", "noWordField", int.class);
    outlined("b3-refl-thunk-noRef", "ghcjvm.rts.Thunk", "noRefField", int.class);
    // The three one-off cold diagnostics are outlined off their entries.
    outlined("b3-refl-thunk-boxKind", "ghcjvm.rts.Thunk$ThunkW1", "boxKindMismatch",
        int.class);
    outlined("b3-refl-thunk-forceIncomplete", "ghcjvm.rts.Thunk$PrimResult",
        "forceLongIncomplete", int.class);
    outlined("b3-refl-thunk-negField", "ghcjvm.rts.Thunk$Selector", "negativeFieldIndex",
        int.class);
    // Every ThunkPapLayout refusal assembly is outlined off its hot fact.
    outlined("b3-refl-layout-negWords", "ghcjvm.rts.ThunkPapLayout", "negativeWordsLen",
        int.class);
    outlined("b3-refl-layout-negCount", "ghcjvm.rts.ThunkPapLayout", "negativeWordCount",
        int.class);
    outlined("b3-refl-layout-negThunk", "ghcjvm.rts.ThunkPapLayout", "negativeThunkShape",
        int.class, int.class);
    outlined("b3-refl-layout-negPap", "ghcjvm.rts.ThunkPapLayout", "negativePapShape",
        int.class, int.class);
    outlined("b3-refl-layout-noLayout", "ghcjvm.rts.ThunkPapLayout", "noCarrierLayout",
        int.class);
    outlined("b3-refl-layout-negOffsets", "ghcjvm.rts.ThunkPapLayout",
        "negativeOffsetShape", int.class, int.class);
    outlined("b3-refl-layout-overflow", "ghcjvm.rts.ThunkPapLayout", "fieldCountOverflow",
        int.class, int.class);
    outlined("b3-refl-layout-exceeds", "ghcjvm.rts.ThunkPapLayout", "fieldCountExceeds",
        int.class, int.class);
    outlined("b3-refl-layout-negData", "ghcjvm.rts.ThunkPapLayout", "negativeDataShape",
        int.class, int.class);
    outlined("b3-refl-layout-dataExceeds", "ghcjvm.rts.ThunkPapLayout",
        "dataImageExceeds", int.class, int.class);
    outlined("b3-refl-layout-negPtrs", "ghcjvm.rts.ThunkPapLayout", "negativePtrs",
        int.class);
    outlined("b3-refl-layout-baseExceeds", "ghcjvm.rts.ThunkPapLayout",
        "numericBaseExceeds", int.class);
    // CAF cold arms are outlined off the commit/miss paths.
    outlined("b3-refl-reg-conflict", "ghcjvm.rts.CafRegistry", "linkConflict",
        String.class);
    outlined("b3-refl-caf-demandWrap", "ghcjvm.rts.CafBootstrap", "refuseDemandHook",
        Exception.class);
  }

  // ---- positive (+): valid behavior stays green --------------------------

  private static final class DummyCode extends Code {
    @Override
    public int run(int label, Fiber f) {
      return f.fault("entered during perf-rts-thunk-caf-b3 check");
    }

    @Override
    public Info info(int label) {
      return THUNK_INFO;
    }
  }

  private static final DummyCode DUMMY = new DummyCode();
  private static final Info THUNK_INFO = Info.thunk(DUMMY, 0, "b3-thunk-caf");
  private static final Info CON_INFO =
      Info.constructor("B3Con", 1, new byte[] {Abi.REP_WORD});
  private static final Info CON_R_INFO =
      Info.constructor("B3ConR", 2, new byte[] {Abi.REP_REF});

  private static Fiber bareFiber() {
    return new Fiber(Abi.DEFAULT_FUEL, 1 << 16, false);
  }

  private static void posLeg() throws Exception {
    posLifecycle();
    posLanes();
    posSelectors();
    posLayoutFacts();
    posJournal();
    posCafStages();
    posCafSeal();
    posSizeNull();
  }

  /** (+): claim/publish/re-enter value conservation on one capability. */
  private static void posLifecycle() {
    RtsSwitchPoints.resetForTests();
    try {
      Fiber f = bareFiber();
      Con.W1 payload = new Con.W1(CON_INFO, 7L);
      Thunk t = new Thunk(THUNK_INFO);
      check("b3-pos-fresh-unevaluated", t.stateAcquire() == Thunk.UNEVALUATED);
      check("b3-pos-fresh-peek-null", t.payloadIfIndirect() == null);
      check("b3-pos-claim", t.tryClaimUnevaluated(f));
      check("b3-pos-claimed-blackhole", t.stateAcquire() == Thunk.BLACKHOLE);
      t.publish(payload);
      check("b3-pos-published-indirection", t.stateAcquire() == Thunk.INDIRECTION);
      check("b3-pos-published-peek", t.payloadIfIndirect() == payload);
      f.r[0] = t;
      int st = t.enter(f);
      check("b3-pos-enter-returns", st == Abi.RETURN && f.r[0] == payload);
      f.r[0] = t;
      int st2 = t.enter(f);
      check("b3-pos-reenter-shares", st2 == Abi.RETURN && f.r[0] == payload);
      // Revert-then-reclaim: owner death returns the cell to UNEVALUATED.
      Thunk u = new Thunk(THUNK_INFO);
      check("b3-pos-reclaim-claim", u.tryClaimUnevaluated(f));
      u.revertBlackhole();
      check("b3-pos-reverted-unevaluated", u.stateAcquire() == Thunk.UNEVALUATED);
      check("b3-pos-reverted-peek-null", u.payloadIfIndirect() == null);
    } finally {
      RtsSwitchPoints.resetForTests();
    }
  }

  /** (+): factory shapes carry their lanes; OOB reads refuse (see neg). */
  private static void posLanes() {
    Thunk w1 = Thunk.ofWord1(THUNK_INFO, 11L);
    check("b3-pos-w1-count", w1.wordCount() == 1 && w1.refCount() == 0);
    check("b3-pos-w1-read", w1.wordAt(0) == 11L);
    Thunk r1 = Thunk.ofRef1(THUNK_INFO, "r");
    check("b3-pos-r1-count", r1.wordCount() == 0 && r1.refCount() == 1);
    check("b3-pos-r1-read", "r".equals(r1.refAt(0)));
    Thunk n = Thunk.of(THUNK_INFO, new long[] {1L, 2L}, new Object[] {"a"});
    check("b3-pos-n-count", n.wordCount() == 2 && n.refCount() == 1);
    check("b3-pos-n-read", n.wordAt(1) == 2L && "a".equals(n.refAt(0)));
    Thunk zero = Thunk.of0(THUNK_INFO);
    check("b3-pos-zero-count", zero.wordCount() == 0 && zero.refCount() == 0);
  }

  /** (+): stingy selector peeks project settled fields without forcing. */
  private static void posSelectors() {
    Con.R1 con = new Con.R1(CON_R_INFO, "field");
    check("b3-pos-peek-single",
        "field".equals(Thunk.selectorPeekSingle(THUNK_INFO, con, 0)));
    check("b3-pos-peek-multi",
        "field".equals(Thunk.selectorPeek(con, 0, CON_R_INFO)));
    check("b3-pos-peek-miss-info",
        Thunk.selectorPeek(con, 0, CON_INFO) == null);
    check("b3-pos-peek-miss-lane",
        Thunk.selectorPeek(con, 3, CON_R_INFO) == null);
  }

  /** (+): pure carrier facts over classified counts. */
  private static void posLayoutFacts() {
    check("b3-pos-layout-guest-con", ThunkPapLayout.isGuestPointer(
        new Con.W1(CON_INFO, 1L)));
    check("b3-pos-layout-guest-thunk", ThunkPapLayout.isGuestPointer(
        new Thunk(THUNK_INFO)));
    check("b3-pos-layout-not-guest", !ThunkPapLayout.isGuestPointer("str")
        && !ThunkPapLayout.isGuestPointer(null)
        && !ThunkPapLayout.isGuestPointer(7L));
    check("b3-pos-layout-ptrs",
        ThunkPapLayout.ptrCount(new Object[] {new Con.W1(CON_INFO, 1L), "s"}) == 1);
    check("b3-pos-layout-nonptr", ThunkPapLayout.nonptrCount(3) == 3);
    check("b3-pos-layout-width",
        ThunkPapLayout.widthGateSatisfied(0, false)
            && ThunkPapLayout.widthGateSatisfied(2, true)
            && !ThunkPapLayout.widthGateSatisfied(2, false));
    check("b3-pos-layout-tags",
        ThunkPapLayout.thunkNativeType(0, 0) == ThunkPapLayout.TAG_THUNK
            && ThunkPapLayout.thunkNativeType(1, 0) == ThunkPapLayout.TAG_THUNK_1_0
            && ThunkPapLayout.thunkNativeType(0, 1) == ThunkPapLayout.TAG_THUNK_0_1
            && ThunkPapLayout.thunkNativeType(2, 0) == ThunkPapLayout.TAG_THUNK_2_0
            && ThunkPapLayout.thunkNativeType(1, 1) == ThunkPapLayout.TAG_THUNK_1_1
            && ThunkPapLayout.thunkNativeType(0, 2) == ThunkPapLayout.TAG_THUNK_0_2
            && ThunkPapLayout.papNativeType() == ThunkPapLayout.TAG_PAP);
    check("b3-pos-layout-nativeFor",
        ThunkPapLayout.nativeTypeFor(Abi.THUNK, 1, 0) == ThunkPapLayout.TAG_THUNK_1_0
            && ThunkPapLayout.nativeTypeFor(Abi.PAP, 9, 9) == ThunkPapLayout.TAG_PAP);
    int[] offs = ThunkPapLayout.offsetsFor(2, 1);
    check("b3-pos-layout-offsets",
        offs.length == 3 && offs[0] == 0 && offs[1] == 8 && offs[2] == 16);
    check("b3-pos-layout-fieldOffsets",
        ThunkPapLayout.fieldOffsets(Abi.THUNK, 1, 1).length == 2);
    check("b3-pos-layout-tags2",
        ThunkPapLayout.constrTag(Abi.THUNK) == ThunkPapLayout.NON_CONSTRUCTOR_TAG
            && ThunkPapLayout.imageTagSlot(Abi.PAP) == ThunkPapLayout.IMAGE_TAG_SLOT
            && ThunkPapLayout.headerWords(Abi.CONSTRUCTOR) == 1
            && ThunkPapLayout.headerWords(Abi.THUNK) == 2);
    check("b3-pos-layout-data",
        ThunkPapLayout.dataSizeBytes(2, 1) == 8 * (2 + 2 + 1)
            && ThunkPapLayout.numericBase(2) == 16 + 8 * 2);
  }

  /** (+): the journal snapshots live envs and skips empty ones. */
  private static void posJournal() {
    Fiber f = bareFiber();
    // Empty SingleEntry checkpoints nothing (the B3 trim): no lane
    // arrays, no clones, already settled on revert.
    ThunkRevertJournal j = new ThunkRevertJournal();
    Thunk empty = Thunk.singleEntryOf0(THUNK_INFO);
    long seq = j.sequence();
    j.checkpoint(empty);
    check("b3-pos-journal-empty-seq", j.sequence() == seq + 1 && j.size() == 1);
    ThunkRevertJournal.RevertOutcome o = j.revertTo(seq);
    check("b3-pos-journal-empty-settled",
        o.alreadySettled == 1 && o.reverted == 0 && o.irreversibleFences == 0);
    // Live SingleEntry: snapshot owns copies, enter clears, revert restores.
    ThunkRevertJournal j2 = new ThunkRevertJournal();
    Thunk live = Thunk.singleEntryOfRef2(THUNK_INFO, "s0", "s1");
    long seq2 = j2.sequence();
    j2.checkpoint(live);
    check("b3-pos-journal-live-seq", j2.size() == 1);
    check("b3-pos-journal-live-enter", live.enter(f) == Abi.CONTINUE);
    check("b3-pos-journal-live-cleared", live.refCount() == 0);
    ThunkRevertJournal.RevertOutcome o2 = j2.revertTo(seq2);
    check("b3-pos-journal-live-restored",
        o2.reverted == 1 && live.refCount() == 2
            && "s0".equals(live.refAt(0)) && "s1".equals(live.refAt(1)));
    // Plain claim reverts to UNEVALUATED; a publish fences instead.
    ThunkRevertJournal j3 = new ThunkRevertJournal();
    RtsSwitchPoints.resetForTests();
    try {
      Thunk t = new Thunk(THUNK_INFO);
      long s3 = j3.sequence();
      j3.checkpoint(t);
      check("b3-pos-journal-claim", t.tryClaimUnevaluated(f));
      ThunkRevertJournal.RevertOutcome o3 = j3.revertTo(s3);
      check("b3-pos-journal-reverted",
          o3.reverted == 1 && t.stateAcquire() == Thunk.UNEVALUATED);
      Thunk p = new Thunk(THUNK_INFO);
      long s4 = j3.sequence();
      j3.checkpoint(p);
      p.publish(new Con.W1(CON_INFO, 3L));
      ThunkRevertJournal.RevertOutcome o4 = j3.revertTo(s4);
      check("b3-pos-journal-fence",
          o4.irreversibleFences == 1 && o4.reverted == 0);
      j3.checkpoint(new Thunk(THUNK_INFO));
      ThunkRevertJournal.RevertOutcome all = j3.revertAll();
      check("b3-pos-journal-revertAll",
          all.alreadySettled == 1 && all.reverted == 0
              && j3.size() == 0 && j3.sequence() == 0);
      j3.clear();
      check("b3-pos-journal-clear", j3.size() == 0 && j3.sequence() == 0);
    } finally {
      RtsSwitchPoints.resetForTests();
    }
  }

  /** (+): link-stage staging, commit, and abort on the process registry. */
  private static void posCafStages() {
    String key = "b3.test.Stages.sym" + System.nanoTime();
    Thunk cell = new Thunk(THUNK_INFO);
    CafRegistry.resetForTests();
    try {
      check("b3-pos-reg-miss-null", CafRegistry.lookup(key) == null);
      CafRegistry.beginLinkStage();
      try {
        Object staged = CafRegistry.register(key, cell);
        check("b3-pos-reg-staged", staged == cell);
        check("b3-pos-reg-staged-visible", CafRegistry.lookup(key) == cell);
        CafRegistry.commitLinkStage();
      } finally {
        CafRegistry.abortLinkStageIfActive();
      }
      check("b3-pos-reg-committed", CafRegistry.lookup(key) == cell);
      check("b3-pos-reg-stage-drained", CafRegistry.stageCountForTest() == 0);
      // Abort discards without publishing.
      String key2 = "b3.test.Stages.sym2." + System.nanoTime();
      Thunk cell2 = new Thunk(THUNK_INFO);
      CafRegistry.beginLinkStage();
      CafRegistry.register(key2, cell2);
      CafRegistry.abortLinkStage();
      check("b3-pos-reg-aborted",
          CafRegistry.lookup(key2) == null
              && CafRegistry.stageCountForTest() == 0);
    } finally {
      CafRegistry.resetForTests();
    }
  }

  /** (+): the keyed CAF seal path seals once on WHNF and stays a cell before. */
  private static void posCafSeal() throws Exception {
    String module = "b3.test.Seal.Mod";
    Thunk cell = new Thunk(THUNK_INFO);
    CafRegistry.resetForTests();
    CafBootstrap.resetForTest();
    try {
      String symbol = "sym" + System.nanoTime();
      String fullKey = module + "." + symbol;
      CafRegistry.register(fullKey, cell);
      java.lang.invoke.CallSite site = CafBootstrap.bootstrap(
          MethodHandles.lookup(), "b3caf", CafBootstrap.CALLSITE_TYPE,
          "b3unit", module, symbol);
      CafBootstrap.CafSite cafSite = (CafBootstrap.CafSite) site;
      Object before = CafBootstrap.slowGetKeyed(cafSite, fullKey);
      check("b3-pos-caf-cell-while-lazy", before == cell);
      check("b3-pos-caf-unsealed", !CafBootstrap.isSealedForTest(site));
      Con.W1 value = new Con.W1(CON_INFO, 9L);
      cell.publish(value);
      Object after = CafBootstrap.slowGetKeyed(cafSite, fullKey);
      check("b3-pos-caf-seals-whnf", after == value);
      check("b3-pos-caf-sealed", CafBootstrap.isSealedForTest(site));
      check("b3-pos-caf-seal-count", CafBootstrap.sealCountForTest() >= 1);
      CafBootstrap.resetAll();
      check("b3-pos-caf-unsealed-after-reset", !CafBootstrap.isSealedForTest(site));
    } finally {
      CafBootstrap.resetForTest();
      CafRegistry.resetForTests();
    }
  }

  /** (+): the null-carrier size gate refuses with its exact diagnostic. */
  private static void posSizeNull() {
    expectThrow("b3-pos-size-null-refuses", IllegalStateException.class,
        "REFUSED: closureSize# on a null THUNK carrier",
        () -> ThunkClosureSizeOps.thunkSizeWords(null));
  }

  // ---- negative (-): fail-closed with identical diagnostics --------------

  private static void negLeg() throws Exception {
    negLanes();
    negLayout();
    negCafRefusals();
    negThunkRefusals();
    negStageMisuse();
  }

  /** (-): missing lanes refuse with the exact pre-fix messages. */
  private static void negLanes() {
    Thunk w1 = Thunk.ofWord1(THUNK_INFO, 1L);
    final Thunk w1c = w1;
    expectThrow("b3-neg-w1-word-oob", IndexOutOfBoundsException.class,
        "thunk carries no word field 1", () -> w1c.wordAt(1));
    expectThrow("b3-neg-w1-ref-oob", IndexOutOfBoundsException.class,
        "thunk carries no reference field 0", () -> w1c.refAt(0));
    Thunk r2 = Thunk.ofRef2(THUNK_INFO, "a", "b");
    final Thunk r2c = r2;
    expectThrow("b3-neg-r2-word-oob", IndexOutOfBoundsException.class,
        "thunk carries no word field 0", () -> r2c.wordAt(0));
    expectThrow("b3-neg-r2-ref-oob", IndexOutOfBoundsException.class,
        "thunk carries no reference field 2", () -> r2c.refAt(2));
    Thunk n = Thunk.of(THUNK_INFO, new long[] {1L}, new Object[] {"a", "b"});
    final Thunk nc = n;
    expectThrow("b3-neg-n-word-oob", IndexOutOfBoundsException.class,
        "thunk carries no word field 5", () -> nc.wordAt(5));
    expectThrow("b3-neg-n-ref-oob", IndexOutOfBoundsException.class,
        "thunk carries no reference field 5", () -> nc.refAt(5));
    Thunk se = Thunk.singleEntryOfRef2(THUNK_INFO, "a", "b");
    final Thunk sec = se;
    expectThrow("b3-neg-se-word-oob", IndexOutOfBoundsException.class,
        "thunk carries no word field 0", () -> sec.wordAt(0));
    // Outlined helpers carry the identical messages (reflection pin).
    String wmsg = invokeHelper("b3-neg-helper-word", Thunk.class, "noWordField",
        new Class<?>[] {int.class}, new Object[] {3});
    check("b3-neg-helper-word-msg", "thunk carries no word field 3".equals(wmsg));
    String rmsg = invokeHelper("b3-neg-helper-ref", Thunk.class, "noRefField",
        new Class<?>[] {int.class}, new Object[] {4});
    check("b3-neg-helper-ref-msg", "thunk carries no reference field 4".equals(rmsg));
  }

  /** (-): carrier facts refuse before allocating, messages unchanged. */
  private static void negLayout() {
    expectThrow("b3-neg-layout-negWords", IllegalArgumentException.class,
        "ThunkPapLayout: negative wordsLen -1", () -> ThunkPapLayout.nonptrCount(-1));
    expectThrow("b3-neg-layout-negWidth", IllegalArgumentException.class,
        "ThunkPapLayout: negative wordCount -1",
        () -> ThunkPapLayout.widthGateSatisfied(-1, true));
    expectThrow("b3-neg-layout-negThunkShape", IllegalArgumentException.class,
        "ThunkPapLayout: negative THUNK shape -1p/0n",
        () -> ThunkPapLayout.thunkNativeType(-1, 0));
    expectThrow("b3-neg-layout-negPapShape", IllegalArgumentException.class,
        "ThunkPapLayout: negative PAP shape -1p/0n",
        () -> ThunkPapLayout.nativeTypeFor(Abi.PAP, -1, 0));
    expectThrow("b3-neg-layout-noLayout", IllegalArgumentException.class,
        "ThunkPapLayout: no carrier layout for kind " + Abi.FUNCTION,
        () -> ThunkPapLayout.nativeTypeFor(Abi.FUNCTION, 0, 0));
    expectThrow("b3-neg-layout-fieldKind", IllegalArgumentException.class,
        "ThunkPapLayout: no carrier layout for kind " + Abi.FUNCTION,
        () -> ThunkPapLayout.fieldOffsets(Abi.FUNCTION, 0, 0));
    expectThrow("b3-neg-layout-papUnpack", IllegalArgumentException.class,
        "ThunkPapLayout: PAP has no unpack layout (fun is a descriptor, not a closure)",
        () -> ThunkPapLayout.fieldOffsets(Abi.PAP, 1, 1));
    expectThrow("b3-neg-layout-constrTag", IllegalArgumentException.class,
        "ThunkPapLayout: no carrier layout for kind " + Abi.CONSTRUCTOR,
        () -> ThunkPapLayout.constrTag(Abi.CONSTRUCTOR));
    expectThrow("b3-neg-layout-negOffsets", IllegalArgumentException.class,
        "ThunkPapLayout: negative offset shape -1p/0n",
        () -> ThunkPapLayout.offsetsFor(-1, 0));
    expectThrow("b3-neg-layout-overflow", IllegalArgumentException.class,
        "ThunkPapLayout: field count overflows: 2147483647p/1n",
        () -> ThunkPapLayout.offsetsFor(Integer.MAX_VALUE, 1));
    expectThrow("b3-neg-layout-exceeds", IllegalArgumentException.class,
        "ThunkPapLayout: field count exceeds addressable offsets for 268435456p/0n",
        () -> ThunkPapLayout.offsetsFor(268435456, 0));
    expectThrow("b3-neg-layout-negData", IllegalArgumentException.class,
        "ThunkPapLayout: negative data shape -1p/0n",
        () -> ThunkPapLayout.dataSizeBytes(-1, 0));
    expectThrow("b3-neg-layout-dataExceeds", IllegalArgumentException.class,
        "ThunkPapLayout: data image exceeds addressable bytes for 268435455p/0n",
        () -> ThunkPapLayout.dataSizeBytes(268435455, 0));
    expectThrow("b3-neg-layout-negPtrs", IllegalArgumentException.class,
        "ThunkPapLayout: negative ptrs -1", () -> ThunkPapLayout.numericBase(-1));
    expectThrow("b3-neg-layout-baseExceeds", IllegalArgumentException.class,
        "ThunkPapLayout: numeric base exceeds addressable bytes for 268435455 ptrs",
        () -> ThunkPapLayout.numericBase(268435455));
    expectThrow("b3-neg-layout-headerPap", IllegalArgumentException.class,
        "ThunkPapLayout: PAP has no data-image header (unpack refused)",
        () -> ThunkPapLayout.headerWords(Abi.PAP));
  }

  /** (-): CAF miss, conflict, and hook-wrap diagnostics are unchanged. */
  private static void negCafRefusals() throws Exception {
    CafRegistry.resetForTests();
    CafBootstrap.resetForTest();
    try {
      // Missing cells refuse with the exact pre-fix diagnostic.
      String fullKey = "b3.test.Missing.Mod.sym" + System.nanoTime();
      String[] parts = fullKey.split("\\.", 3);
      java.lang.invoke.CallSite site = CafBootstrap.bootstrap(
          MethodHandles.lookup(), "b3caf", CafBootstrap.CALLSITE_TYPE,
          "b3unit", parts[0] + "." + parts[1], parts[2]);
      CafBootstrap.CafSite cafSite = (CafBootstrap.CafSite) site;
      final CafBootstrap.CafSite cs = cafSite;
      final String fk = parts[0] + "." + parts[1] + "." + parts[2];
      expectThrow("b3-neg-caf-missing", IllegalStateException.class,
          "CafBootstrap: no CAF cell for " + fk,
          () -> CafBootstrap.slowGetKeyed(cs, fk));
      // A racing commit refuses with the exact conflict diagnostic and
      // leaves the resident in place with no leaked stage.
      String ckey = "b3.test.Conflict.k" + System.nanoTime();
      Thunk staged = new Thunk(THUNK_INFO);
      Thunk resident = new Thunk(THUNK_INFO);
      CountDownLatch stagedLatch = new CountDownLatch(1);
      CountDownLatch publishLatch = new CountDownLatch(1);
      List<Throwable> errors = new ArrayList<>();
      Thread stager = new Thread(() -> {
        try {
          CafRegistry.beginLinkStage();
          CafRegistry.register(ckey, staged);
          stagedLatch.countDown();
          if (!publishLatch.await(30, TimeUnit.SECONDS)) {
            errors.add(new AssertionError("publish latch timed out"));
            return;
          }
          try {
            CafRegistry.commitLinkStage();
            errors.add(new AssertionError("conflict commit must throw"));
          } catch (IllegalStateException conflict) {
            if (!("CAF link commit conflicts on " + ckey)
                .equals(conflict.getMessage())) {
              errors.add(new AssertionError(
                  "conflict message changed: " + conflict.getMessage()));
            }
          } finally {
            CafRegistry.abortLinkStageIfActive();
          }
        } catch (Throwable t) {
          errors.add(t);
        }
      });
      stager.start();
      if (!stagedLatch.await(30, TimeUnit.SECONDS)) {
        throw new AssertionError("stage latch timed out");
      }
      CafRegistry.register(ckey, resident);
      publishLatch.countDown();
      stager.join(60000);
      check("b3-neg-caf-conflict-thread-done", !stager.isAlive());
      check("b3-neg-caf-conflict-clean", errors.isEmpty());
      check("b3-neg-caf-conflict-resident", CafRegistry.lookup(ckey) == resident);
      check("b3-neg-caf-conflict-stage-drained",
          CafRegistry.stageCountForTest() == 0);
      // The checked-exception wrap carries the exact REFUSED diagnostic.
      String wrap = invokeHelper("b3-neg-caf-wrap", CafBootstrap.class,
          "refuseDemandHook", new Class<?>[] {Exception.class},
          new Object[] {new Exception("hook-boom")});
      check("b3-neg-caf-wrap-msg", "REFUSED: hook-boom".equals(wrap));
      // A throwing runtime hook still propagates unwrapped (fail-closed).
      CafBootstrap.setDemandMaterializer(m -> {
        throw new IllegalStateException("hook-runtime");
      });
      try {
        expectThrow("b3-neg-caf-hook-runtime", IllegalStateException.class,
            "hook-runtime",
            () -> CafBootstrap.slowGetKeyed(cs,
                "b3.test.MissingOther.sym" + System.nanoTime()));
      } finally {
        CafBootstrap.clearDemandMaterializer();
      }
      // Bootstrap descriptor and null guards refuse loudly.
      expectThrow("b3-neg-caf-bad-type", BootstrapMethodError.class,
          null,
          () -> CafBootstrap.bootstrap(MethodHandles.lookup(), "b3caf",
              java.lang.invoke.MethodType.methodType(void.class),
              "u", "m", "s"));
      expectThrow("b3-neg-caf-null", BootstrapMethodError.class,
          null,
          () -> CafBootstrap.bootstrap(MethodHandles.lookup(), "b3caf",
              CafBootstrap.CALLSITE_TYPE, null, "m", "s"));
    } finally {
      CafBootstrap.clearDemandMaterializer();
      CafBootstrap.resetForTest();
      CafRegistry.resetForTests();
    }
  }

  /** (-): thunk-level constructor and status faults keep their messages. */
  private static void negThunkRefusals() throws Exception {
    Con.W1 box = new Con.W1(CON_INFO, 5L);
    // A null box Info refuses with the null diagnostic.
    try {
      new Thunk.ThunkW1(THUNK_INFO, null);
      check("b3-neg-thunkw1-null-box", false);
    } catch (IllegalArgumentException e) {
      check("b3-neg-thunkw1-null-box",
          "ThunkW1 requires a box Info".equals(e.getMessage()));
    }
    // A non-constructor box Info refuses with the kind diagnostic.
    final Info thunkInfo = THUNK_INFO;
    expectThrow("b3-neg-thunkw1-kind", IllegalArgumentException.class,
        "ThunkW1 box Info must be a constructor, got kind " + Abi.THUNK,
        () -> new Thunk.ThunkW1(thunkInfo, new long[0], new Object[0], thunkInfo));
    check("b3-neg-thunkw1-box-ok",
        new Thunk.ThunkW1(THUNK_INFO, box.info) != null);
    // A negative selector index refuses with the index diagnostic.
    final Con.W1 target = box;
    expectThrow("b3-neg-selector-negative", IllegalArgumentException.class,
        "selector field index is negative: -1",
        () -> new Thunk.Selector(THUNK_INFO, target, -1));
    expectThrow("b3-neg-selector-null", NullPointerException.class,
        "selector target is null",
        () -> new Thunk.Selector(THUNK_INFO, null, 0));
    // The incomplete-force status fault names the dispatcher status.
    String fmsg = invokeHelper("b3-neg-force-status", Thunk.PrimResult.class,
        "forceLongIncomplete", new Class<?>[] {int.class}, new Object[] {7});
    check("b3-neg-force-status-msg",
        "PrimResult.forceLong requires dispatcher completion, status=7".equals(fmsg));
  }

  /** (-): link-stage and registry misuse refuse without publishing. */
  private static void negStageMisuse() {
    CafRegistry.resetForTests();
    try {
      final String k = "b3.test.Misuse.k" + System.nanoTime();
      final Thunk c = new Thunk(THUNK_INFO);
      CafRegistry.beginLinkStage();
      try {
        expectThrow("b3-neg-stage-nested", IllegalStateException.class,
            "CAF link stage already active on this thread",
            CafRegistry::beginLinkStage);
      } finally {
        CafRegistry.abortLinkStage();
      }
      expectThrow("b3-neg-stage-noCommit", IllegalStateException.class,
          "no CAF link stage active on this thread", CafRegistry::commitLinkStage);
      expectThrow("b3-neg-stage-noAbort", IllegalStateException.class,
          "no CAF link stage active on this thread", CafRegistry::abortLinkStage);
      // Null keys refuse like the write path (never a host NPE leak).
      expectThrow("b3-neg-reg-null-get", IllegalArgumentException.class,
          "CAF key", () -> CafRegistry.lookup(null));
      expectThrow("b3-neg-reg-null-put", IllegalArgumentException.class,
          "CAF key and cell", () -> CafRegistry.RUNTIME.putIfAbsent(k, null));
      expectThrow("b3-neg-reg-null-cell", NullPointerException.class,
          "caf", () -> CafRegistry.register(k, null));
      check("b3-neg-stage-clean", CafRegistry.stageCountForTest() == 0);
      check("b3-neg-stage-unused", c.stateAcquire() == Thunk.UNEVALUATED);
    } finally {
      CafRegistry.resetForTests();
    }
  }

  // ---- timing: steady claim/publish/enter and peek rings -----------------

  private static void timingLeg() {
    RtsSwitchPoints.resetForTests();
    try {
      Con.W1 shared = new Con.W1(CON_INFO, 3L);
      Fiber f = bareFiber();
      int warm = 20000;
      int rounds = 200000;
      for (int i = 0; i < warm; i++) {
        Thunk t = new Thunk(THUNK_INFO);
        t.tryClaimUnevaluated(f);
        t.publish(shared);
        f.r[0] = t;
        t.enter(f);
      }
      long tid = Thread.currentThread().threadId();
      long a0 = MX.getThreadAllocatedBytes(tid);
      long t0 = System.nanoTime();
      Object sink = null;
      for (int i = 0; i < rounds; i++) {
        Thunk t = new Thunk(THUNK_INFO);
        t.tryClaimUnevaluated(f);
        t.publish(shared);
        f.r[0] = t;
        t.enter(f);
        sink = f.r[0];
      }
      long dt = System.nanoTime() - t0;
      long a1 = MX.getThreadAllocatedBytes(tid);
      if (sink == null) {
        System.out.println("b3-sink-null");
      }
      double wall = dt / (double) rounds;
      double alloc = (a1 - a0) / (double) rounds;
      System.out.println("b3-steady-wall-claim-publish-enter " + wall + " ns/op");
      System.out.println("b3-steady-alloc-claim-publish-enter " + alloc + " B/op");
      check("b3-steady-alloc-bounded", alloc > 0.0 && alloc < 96.0);
      // The flat lane-accessor ring allocates nothing per hit and
      // keeps the outlined accessors hot for the inlining proof.
      Thunk laneR = Thunk.ofRef1(THUNK_INFO, "lane");
      Thunk laneW = Thunk.ofWord1(THUNK_INFO, 5L);
      Object racc = null;
      long wacc = 0;
      for (int i = 0; i < warm; i++) {
        racc = laneR.refAt(0);
        wacc += laneW.wordAt(0);
      }
      long l0 = MX.getThreadAllocatedBytes(tid);
      int laneHits = 200000;
      for (int i = 0; i < laneHits; i++) {
        racc = laneR.refAt(0);
        wacc += laneW.wordAt(0);
      }
      long l1 = MX.getThreadAllocatedBytes(tid);
      if (racc == null || wacc == 0) {
        System.out.println("b3-lane-null");
      }
      double perLane = (l1 - l0) / (double) laneHits;
      System.out.println("b3-ring-alloc-lane " + perLane + " B/hit");
      check("b3-ring-alloc-lane-zero", perLane <= 1.0);
      // The indirection peek ring allocates nothing per hit.
      Thunk settled = new Thunk(THUNK_INFO);
      settled.publish(shared);
      for (int i = 0; i < warm; i++) {
        if (settled.payloadIfIndirect() == null) {
          System.out.println("b3-peek-null");
        }
      }
      long p0 = MX.getThreadAllocatedBytes(tid);
      int hits = 200000;
      for (int i = 0; i < hits; i++) {
        if (settled.payloadIfIndirect() == null) {
          System.out.println("b3-peek-null");
        }
      }
      long p1 = MX.getThreadAllocatedBytes(tid);
      double perHit = (p1 - p0) / (double) hits;
      System.out.println("b3-ring-alloc-peek " + perHit + " B/hit");
      check("b3-ring-alloc-zero", perHit <= 1.0);
      // An empty journal checkpoint costs one Entry only (the B3 trim).
      ThunkRevertJournal j = new ThunkRevertJournal();
      Thunk empty = Thunk.singleEntryOf0(THUNK_INFO);
      for (int i = 0; i < 20000; i++) {
        j.checkpoint(empty);
      }
      j.clear();
      long c0 = MX.getThreadAllocatedBytes(tid);
      int cn = 5000;
      for (int i = 0; i < cn; i++) {
        j.checkpoint(empty);
      }
      long c1 = MX.getThreadAllocatedBytes(tid);
      double perCheckpoint = (c1 - c0) / (double) cn;
      System.out.println("b3-journal-alloc-empty-checkpoint " + perCheckpoint + " B/op");
      check("b3-journal-alloc-trimmed", perCheckpoint > 0.0 && perCheckpoint <= 64.0);
    } finally {
      RtsSwitchPoints.resetForTests();
    }
  }
}
