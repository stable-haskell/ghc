// SPDX-License-Identifier: Apache-2.0
// Goal-0005-Category: none
package ghcjvm.rts;

import java.io.InputStream;
import java.lang.classfile.ClassFile;
import java.lang.classfile.CodeElement;
import java.lang.classfile.MethodModel;
import java.lang.classfile.attribute.CodeAttribute;
import java.lang.classfile.instruction.InvokeDynamicInstruction;
import java.lang.reflect.Field;
import java.lang.reflect.Method;
import java.util.ArrayList;
import java.util.Comparator;
import java.util.HashSet;
import java.util.List;
import java.util.Set;

/**
 * B3 JVM RTS STM/VarHandle hot-path check (P0 {@code perf-parity-100pct}).
 *
 * <p>Slice under test (only the seven owned STM/MVar files change, plus this
 * check): the {@code TVar} edge-prune drops its {@code removeIf} lambda for
 * an indexed backward walk (no {@code Iterator}, no {@code Predicate} per
 * cancel/commit visit); the two general STM union sorts share one
 * {@code StmTxn.LOCK_ORDER} comparator instead of building a
 * {@code comparingLong} closure per sort; and the {@code MVarPutResume}
 * unknown-label refusal concatenates only in the cold
 * {@code refuseLabelSlow} builder so the hot dispatch entry carries zero
 * string concatenation. Every hot entry stays under C2
 * {@code FreqInlineSize} (325 B, real {@code .class} bytes); the five
 * deliberately cold tails stay outlined by design.
 *
 * <p>Pure allocation/outline cuts with identical contracts: same
 * {@code commitLock -> RtsLock -> edge} acquisition order, same
 * payload-before-version VarHandle publication, same acquire-triple
 * snapshot discipline, same ascending-{@code lockOrderId} union order,
 * same prune selectivity and survivor order, same waiter/FIFO/cancel
 * behavior, same refusal classes and byte-identical messages, same outcome
 * set (INV-RTS-001..004, INV-STACK-001..005). No new flags, no benchmark,
 * symbol, or posture special-casing (INV-QUAL-006).
 *
 * <p>INV-QUAL-007 mapping (all legs live in this module):
 *
 * <ul>
 *   <li>regression: every hot owned method stays under C2 {@code
 *   FreqInlineSize} (325 B, real {@code .class} bytes) with the five
 *   documented cold tails excluded; hot entries carry zero string
 *   concatenation (only the cold {@code refuseLabelSlow} builder keeps its
 *   single {@code makeConcat}); the B3 outline shape exists only with the
 *   slice (reflective legs fail pre-slice); the prune and resume-dispatch
 *   proto-allocations are zero;
 *   <li>positive (+): 2-TVar transfer commit with exact balances,
 *   {@code readTVar#}/{@code writeTVar#} round-trip, {@code orElse}
 *   left-bias and left-retry/right-commit discrimination, grouped-claim
 *   exactly-once semantics, null-safe {@code abortChild}, resume-frame
 *   identity, TVar version/payload publication, and the shared comparator
 *   ordering;
 *   <li>negative (-): unknown resume label refusal with the exact
 *   pre-slice class and message, {@code readTVar#}/{@code writeTVar#}
 *   outside {@code atomically#}, {@code StmRetryGroup} null-construction
 *   refusals, and stale-token cancel reporting {@code false}.
 * </ul>
 *
 * <p>General-purpose: synthetic TVars, fibers, edges, and groups only, no
 * workload identity. Only the pre-existing {@code MVar} single-carrier
 * gate reads a flag (unchanged by this lane), so every leg below is
 * flag-independent by construction; the {@code ffi}
 * / {@code ffi-xint} lanes of the triad prove the identical verdicts under
 * ambient {@code -Dghcjvm.allowUserFfi=true} instead of the probe mutating
 * global state. Harness protocol: {@code ok b3-<name>} per leg; any failure
 * prints {@code FAIL b3-<name>} and exits nonzero. Tally: {@code
 * perf-rts-stm-varhandle-b3-cases ok}.
 */
public final class PerfRtsStmVarhandleB3Check {
  private PerfRtsStmVarhandleB3Check() {}

  private static final List<String> FAILURES = new ArrayList<>();
  private static int passed = 0;

  /**
   * Cached allocation bean. Resolved once: a fresh lookup per sample
   * allocates on the calling thread and would swamp the protocol
   * measurement, while the cached read is allocation-free.
   */
  private static final com.sun.management.ThreadMXBean MX =
      (com.sun.management.ThreadMXBean)
          java.lang.management.ManagementFactory.getThreadMXBean();

  private static void check(String name, boolean ok, String detail) {
    if (ok) {
      passed++;
      System.out.println("ok b3-" + name);
    } else {
      FAILURES.add(name);
      System.out.println("FAIL b3-" + name + ": " + detail);
    }
  }

  /**
   * Whether the runtime is interpreted ({@code -Xint}): allocation legs skip
   * there (pinned by the default-mode run), mirroring the B3 ThreadOps
   * discipline. Reads only the pre-existing {@code java.vm.info} property
   * (zero flag-sprawl surface).
   */
  private static boolean interpretedMode() {
    return System.getProperty("java.vm.info", "").contains("interpreted");
  }

  private static void skip(String name, String detail) {
    System.out.println("skip b3-" + name + ": " + detail);
  }

  // ------------------------------------------------------------------ driver

  public static int run() {
    FAILURES.clear();
    passed = 0;
    try {
      ownedPresentLeg();
    } catch (Throwable t) {
      check("owned-ran", false, t.toString());
    }
    try {
      budgetLegs();
    } catch (Throwable t) {
      check("budget-ran", false, t.toString());
    }
    try {
      concatLegs();
    } catch (Throwable t) {
      check("concat-ran", false, t.toString());
    }
    try {
      shapeLegs();
    } catch (Throwable t) {
      check("shape-ran", false, t.toString());
    }
    try {
      zeroAllocLegs();
    } catch (Throwable t) {
      check("zero-alloc-ran", false, t.toString());
    }
    try {
      positiveLegs();
    } catch (Throwable t) {
      check("positive-ran", false, t.toString());
    }
    try {
      negativeLegs();
    } catch (Throwable t) {
      check("negative-ran", false, t.toString());
    }
    if (!FAILURES.isEmpty()) {
      System.out.println("failed: " + FAILURES);
    }
    System.out.println("perf-rts-stm-varhandle-b3-cases ok: " + passed);
    return FAILURES.size();
  }

  public static void main(String[] args) {
    int n = run();
    System.out.println(n == 0
        ? "PASS PerfRtsStmVarhandleB3Check"
        : "FAIL PerfRtsStmVarhandleB3Check (" + n + " legs)");
    if (n != 0) {
      System.exit(1);
    }
  }

  // ------------------------------------------------------------- regression:
  // C2/Graal inline budgets over real .class bytes

  /**
   * Load-bearing references to every owned class: the triad compiles this
   * check alone with {@code --source-path}, so javac emits an owned class
   * only when this check references it. Without this leg the budget and
   * concat oracles below would {@code Class.forName} classes that were
   * never compiled.
   */
  private static void ownedPresentLeg() {
    Class<?>[] owned = {
      Stm.class,
      StmCatchOps.class,
      StmRetryGroup.class,
      StmTxn.class,
      TVar.class,
      MVar.class,
      MVarPutResume.class,
    };
    check("owned-all-seven", owned.length == 7, "len=" + owned.length);
  }

  private static final String[] OWNED = {
    "ghcjvm.rts.Stm",
    "ghcjvm.rts.StmCatchOps",
    "ghcjvm.rts.StmRetryGroup",
    "ghcjvm.rts.StmTxn",
    "ghcjvm.rts.TVar",
    "ghcjvm.rts.MVar",
    "ghcjvm.rts.MVarPutResume",
  };

  /**
   * Deliberately cold tails excluded from the hot inline budget (each runs
   * at most once per episode/nest/overflow and never inlines into a hot
   * root by design): the contended MVar park entry, the 9+-TVar general
   * commit tail, the lazy snapshot materializer, the 8-way inline-lock
   * dispatcher, and the stale-nest outer restart.
   */
  private static final Set<String> COLD_METHODS = Set.of(
      "ghcjvm.rts.MVar#takeSlow",
      "ghcjvm.rts.StmTxn#finishInlineGeneral",
      "ghcjvm.rts.StmTxn#snapAt",
      "ghcjvm.rts.StmTxn#lockInlineN",
      "ghcjvm.rts.StmCatchOps#restartOuter");

  private static byte[] classBytes(Class<?> cls) throws Exception {
    // Binary-name resource path: nested classes live in
    // Outer$Nested.class, so the simple name alone never resolves.
    String resource = cls.getName().replace('.', '/') + ".class";
    try (InputStream in = cls.getClassLoader().getResourceAsStream(resource)) {
      if (in == null) {
        throw new IllegalStateException(resource + " bytes unavailable");
      }
      return in.readAllBytes();
    }
  }

  private static void walkClasses(Class<?> cls, List<Class<?>> out, Set<String> seen) {
    if (!seen.add(cls.getName())) {
      return;
    }
    out.add(cls);
    for (Class<?> nested : cls.getDeclaredClasses()) {
      walkClasses(nested, out, seen);
    }
  }

  private static void budgetLegs() throws Exception {
    List<Class<?>> all = new ArrayList<>();
    Set<String> seen = new HashSet<>();
    for (String name : OWNED) {
      walkClasses(Class.forName(name), all, seen);
    }
    int worst = 0;
    String worstAt = "";
    for (Class<?> cls : all) {
      byte[] bytes = classBytes(cls);
      for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
        if (m.code().isEmpty() || !(m.code().get() instanceof CodeAttribute code)) {
          continue;
        }
        String at = cls.getName() + "#" + m.methodName().stringValue();
        int len = code.codeLength();
        if (COLD_METHODS.contains(at)) {
          continue;
        }
        if (len > worst) {
          worst = len;
          worstAt = at;
        }
        if (len > 325) {
          check("budget-" + cls.getSimpleName() + "-" + m.methodName().stringValue(),
              false, "len=" + len);
        }
      }
    }
    System.out.println("ok b3-size-worst " + worst + " B at " + worstAt);
    check("budget-hot-under-325", worst <= 325, "worst=" + worst + " at " + worstAt);
    for (String cold : COLD_METHODS) {
      int hash = cold.indexOf('#');
      boolean present = false;
      try {
        Class<?> cls = Class.forName(cold.substring(0, hash));
        for (Method m : cls.getDeclaredMethods()) {
          if (m.getName().equals(cold.substring(hash + 1))) {
            present = true;
          }
        }
      } catch (ClassNotFoundException e) {
        present = false;
      }
      check("budget-cold-" + cold.substring(cold.indexOf('.') + 1).replace('#', '-'),
          present, "cold tail missing");
    }
  }

  /**
   * Hot entries that must carry zero string concatenation (no
   * {@code makeConcat} bootstrap in their own bytecode; the single refusal
   * text lives in the cold {@code refuseLabelSlow} builder the budget legs
   * above pin by size).
   */
  private static final String[][] CONCAT_FREE = {
    {"ghcjvm.rts.Stm", "readTVar"},
    {"ghcjvm.rts.Stm", "writeTVar"},
    {"ghcjvm.rts.Stm", "retry"},
    {"ghcjvm.rts.Stm", "enterNullaryAction"},
    {"ghcjvm.rts.Stm", "atomically"},
    {"ghcjvm.rts.Stm", "orElse"},
    {"ghcjvm.rts.StmCatchOps", "abortChild"},
    {"ghcjvm.rts.StmCatchOps", "rerun"},
    {"ghcjvm.rts.StmCatchOps", "enterHandler"},
    {"ghcjvm.rts.StmRetryGroup", "tryClaimWake"},
    {"ghcjvm.rts.StmRetryGroup", "tryCancel"},
    {"ghcjvm.rts.StmRetryGroup", "isCancelled"},
    {"ghcjvm.rts.StmTxn", "read"},
    {"ghcjvm.rts.StmTxn", "write"},
    {"ghcjvm.rts.StmTxn", "lockOrder"},
    {"ghcjvm.rts.StmTxn", "chainReadsValid"},
    {"ghcjvm.rts.StmTxn", "validate"},
    {"ghcjvm.rts.TVar", "pruneEdgesLocked"},
    {"ghcjvm.rts.TVar", "cancelWatch"},
    {"ghcjvm.rts.TVar", "snapshot"},
    {"ghcjvm.rts.MVarPutResume", "info"},
    {"ghcjvm.rts.MVarPutResume", "run"},
  };

  private static void concatLegs() throws Exception {
    for (String[] entry : CONCAT_FREE) {
      Class<?> cls = Class.forName(entry[0]);
      byte[] bytes = classBytes(cls);
      boolean found = false;
      for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
        if (!m.methodName().stringValue().equals(entry[1])
            || m.code().isEmpty()
            || !(m.code().get() instanceof CodeAttribute code)) {
          continue;
        }
        for (CodeElement e : code.elementList()) {
          if (e instanceof InvokeDynamicInstruction idc
              && idc.bootstrapMethod().methodName().startsWith("makeConcat")) {
            found = true;
          }
        }
      }
      check("concat-free-" + cls.getSimpleName() + "-" + entry[1], !found,
          found ? "makeConcat present" : "");
    }
    // Whole-lane sweep: no owned method outside the single cold builder
    // may concatenate.
    int strays = 0;
    for (String name : OWNED) {
      Class<?> cls = Class.forName(name);
      byte[] bytes = classBytes(cls);
      for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
        if (m.code().isEmpty() || !(m.code().get() instanceof CodeAttribute code)) {
          continue;
        }
        String at = cls.getName() + "#" + m.methodName().stringValue();
        if (at.equals("ghcjvm.rts.MVarPutResume#refuseLabelSlow")) {
          continue;
        }
        for (CodeElement e : code.elementList()) {
          if (e instanceof InvokeDynamicInstruction idc
              && idc.bootstrapMethod().methodName().startsWith("makeConcat")) {
            strays++;
            check("concat-stray-" + cls.getSimpleName() + "-" + m.methodName().stringValue(),
                false, "makeConcat outside the cold builder");
            break;
          }
        }
      }
    }
    check("concat-sweep-clean", strays == 0, "strays=" + strays);
  }

  // ------------------------------------------- regression: B3 outline shape
  // (all helpers below are new with this slice; reflective legs fail
  // pre-slice)

  private static void present(String name, Class<?> cls, String method, Class<?>... sig) {
    try {
      cls.getDeclaredMethod(method, sig);
      check(name, true, "");
    } catch (NoSuchMethodException e) {
      check(name, false, "missing " + cls.getSimpleName() + "#" + method);
    }
  }

  private static void shapeLegs() throws Exception {
    // The resume refusal outline: the hot info(int) dispatch delegates its
    // only concatenation to the cold builder (the old inline throw is gone).
    present("shape-refuse-label", MVarPutResume.class, "refuseLabelSlow", int.class);
    // The shared lock-order comparator: one constant serves every general
    // union sort (the old per-call comparingLong closures are gone).
    Field lockOrder = StmTxn.class.getDeclaredField("LOCK_ORDER");
    check("shape-lock-order-shared",
        Comparator.class.isAssignableFrom(lockOrder.getType()), "type=" + lockOrder.getType());
    Object shared = lockOrder.get(null);
    TVar a = new TVar(1L, StmTxn.NO_TRACE);
    TVar b = new TVar(2L, StmTxn.NO_TRACE);
    @SuppressWarnings("unchecked")
    Comparator<TVar> cmp = (Comparator<TVar>) shared;
    check("shape-lock-order-orders",
        cmp.compare(a, b) != 0
            && Integer.signum(cmp.compare(a, b)) == -Integer.signum(cmp.compare(b, a)),
        "not a consistent order");
    // The indexed edge prune: the removeIf lambda is gone from the cancel
    // path (pinned by source; the method keeps its exact name/signature).
    present("shape-prune-indexed", TVar.class, "pruneEdgesLocked");
    // Structural zero-alloc pin for the prune: no Iterator-producing or
    // lambda-bootstrap instruction may appear in its bytecode (an indexed
    // get/remove walk over ArrayList cannot allocate; reflection would
    // only measure its own per-call boxing, so the oracle is static).
    byte[] pruneBytes = classBytes(TVar.class);
    boolean iteratorFree = true;
    boolean lambdaFree = true;
    for (MethodModel m : ClassFile.of().parse(pruneBytes).methods()) {
      if (!m.methodName().stringValue().equals("pruneEdgesLocked")
          || m.code().isEmpty()
          || !(m.code().get() instanceof CodeAttribute code)) {
        continue;
      }
      for (CodeElement e : code.elementList()) {
        String text = e.toString();
        if (text.contains("iterator") || text.contains("removeIf")
            || text.contains("spliterator")) {
          iteratorFree = false;
        }
        if (e instanceof InvokeDynamicInstruction) {
          lambdaFree = false;
        }
      }
    }
    check("shape-prune-no-iterator", iteratorFree, "iterator/removeIf call present");
    check("shape-prune-no-lambda", lambdaFree, "invokedynamic present");
  }

  // -------------------------------------------- regression: zero allocation
  // on the outlined dispatch paths

  private static void zeroAllocLegs() throws Exception {
    if (interpretedMode()) {
      skip("zero-info-final", "interpreter allocates; pinned by default mode");
      skip("zero-info-zero-alloc", "interpreter allocates; pinned by default mode");
      return;
    }
    // Resume-dispatch identity: every label resolves to its static frame
    // with no allocation on the calling thread.
    Code resume = resumeCode();
    for (int i = 0; i < 5_000; i++) {
      if (resume.info(1) != MVarPutResume.takeFrame()
          || resume.info(2) != MVarPutResume.readFrame()
          || resume.info(0) != MVarPutResume.frame()) {
        check("zero-info-final", false, "frame identity drifted");
        return;
      }
    }
    check("zero-info-final", true, "");
    long tid = Thread.currentThread().threadId();
    long[] deltas = new long[3];
    boolean steady = true;
    for (int w = 0; w < 3; w++) {
      long a0 = MX.getThreadAllocatedBytes(tid);
      for (int i = 0; i < 15_000; i++) {
        // Labels 0..2 only: the hot arms, exactly like production dispatch.
        if (resume.info(i % 3) == null) {
          steady = false;
        }
      }
      deltas[w] = MX.getThreadAllocatedBytes(tid) - a0;
    }
    check("zero-info-zero-alloc", steady && min3(deltas) == 0,
        "deltas=" + deltas[0] + "/" + deltas[1] + "/" + deltas[2]);
  }

  private static long min3(long[] ds) {
    return Math.min(ds[0], Math.min(ds[1], ds[2]));
  }

  // ---------------------------------------------------------------- positive

  private static Code resumeCode() throws Exception {
    Field code = MVarPutResume.class.getDeclaredField("CODE");
    code.setAccessible(true);
    return (Code) code.get(null);
  }

  private static Fiber txnFiber() {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 64, false);
    f.next = ContinueResume.frame();
    f.state = FiberState.RUNNING;
    return f;
  }

  private static void positiveLegs() {
    // 2-TVar transfer commits with exact balance movement.
    TVar from = new TVar(4000L, StmTxn.NO_TRACE);
    TVar to = new TVar(4000L, StmTxn.NO_TRACE);
    Fiber f = txnFiber();
    StmTxn txn = StmTxn.acquire(f, StmTxn.NO_TRACE);
    long va = (Long) txn.read(from);
    long vb = (Long) txn.read(to);
    txn.write(from, va - 1);
    txn.write(to, vb + 1);
    boolean committed = txn.finish(f, false) == StmTxn.Outcome.COMMITTED;
    check("pos-transfer-commit", committed
        && Long.valueOf(3999L).equals(from.readRaw())
        && Long.valueOf(4001L).equals(to.readRaw()),
        "from=" + from.readRaw() + " to=" + to.readRaw());
    // readTVar#/writeTVar# round-trip against the fiber transaction.
    TVar cell = Stm.newTVar(10L);
    Fiber g = txnFiber();
    g.currentTxn = StmTxn.acquire(g, StmTxn.NO_TRACE);
    Stm.writeTVar(g, cell, 11L);
    Object back = Stm.readTVar(g, cell);
    boolean done = g.currentTxn.finish(g, false) == StmTxn.Outcome.COMMITTED;
    check("pos-read-write-roundtrip",
        Long.valueOf(11L).equals(back) && done && Long.valueOf(11L).equals(cell.readRaw()),
        "back=" + back);
    // orElse left-bias: the left branch commits, the right never runs.
    TVar pick = Stm.newTVar("none");
    Fiber h = txnFiber();
    StmTxn.Outcome left = Stm.orElse(h, StmTxn.NO_TRACE,
        t -> t.write(pick, "left"),
        t -> t.write(pick, "right"));
    check("pos-orelse-left", left == StmTxn.Outcome.COMMITTED && "left".equals(pick.readRaw()),
        "out=" + left + " pick=" + pick.readRaw());
    // orElse right-fallback: a retrying left hands off to the right.
    TVar pick2 = Stm.newTVar("none");
    Fiber h2 = txnFiber();
    StmTxn.Outcome right = Stm.orElse(h2, StmTxn.NO_TRACE,
        StmTxn::requestRetry,
        t -> t.write(pick2, "right"));
    check("pos-orelse-right", right == StmTxn.Outcome.COMMITTED
        && "right".equals(pick2.readRaw()), "out=" + right + " pick=" + pick2.readRaw());
    // Grouped-claim exactly-once semantics (shared canonical token).
    Fiber w = txnFiber();
    TVar watched = Stm.newTVar(0L);
    WaitEdge e0 = new WaitEdge(WaitEdge.Kind.STM_RETRY,
        WaitEdge.EdgeClass.RESOURCE_TO_WAITER, watched, w, 7L);
    StmRetryGroup group = new StmRetryGroup(w, e0);
    boolean first = group.tryClaimWake();
    boolean second = group.tryClaimWake();
    boolean cancelAfterClaim = group.tryCancel();
    check("pos-group-claim-once", first && !second && !cancelAfterClaim
        && !group.isCancelled(), "first=" + first + " second=" + second);
    StmRetryGroup group2 = new StmRetryGroup(w, e0);
    boolean cancelled = group2.tryCancel();
    boolean claimAfterCancel = group2.tryClaimWake();
    check("pos-group-cancel-wins", cancelled && !claimAfterCancel && group2.isCancelled(),
        "cancelled=" + cancelled + " claim=" + claimAfterCancel);
    // abortChild is null-safe on both sides for the async-bypass walk.
    StmTxn parent = new StmTxn(StmTxn.NO_TRACE);
    StmTxn child = parent.beginOrElse();
    StmCatchOps.abortChild(null, null);
    StmCatchOps.abortChild(parent, null);
    StmCatchOps.abortChild(null, child);
    StmCatchOps.abortChild(parent, child);
    check("pos-abort-null-safe", true, "");
    // Resume-frame identity through the Code dispatch.
    try {
      Code resume = resumeCode();
      check("pos-resume-frames", resume.info(0) == MVarPutResume.frame()
          && resume.info(1) == MVarPutResume.takeFrame()
          && resume.info(2) == MVarPutResume.readFrame(), "dispatch mismatch");
    } catch (Exception e) {
      check("pos-resume-frames", false, e.toString());
    }
    // TVar version/payload publication pairing.
    TVar pub = new TVar("v", StmTxn.NO_TRACE);
    check("pos-tvar-publish", pub.version() == 1L && "v".equals(pub.readRaw()),
        "version=" + pub.version());
    // The shared comparator orders by ascending lockOrderId.
    TVar x = new TVar(1L, StmTxn.NO_TRACE);
    TVar y = new TVar(2L, StmTxn.NO_TRACE);
    TVar z = new TVar(3L, StmTxn.NO_TRACE);
    List<TVar> shuffled = new ArrayList<>(List.of(z, x, y));
    shuffled.sort(StmTxn.LOCK_ORDER);
    check("pos-lock-order-ascending",
        shuffled.get(0) == x && shuffled.get(1) == y && shuffled.get(2) == z,
        "order broken");
  }

  // ---------------------------------------------------------------- negative

  private static void negativeLegs() {
    // Unknown resume label: exact pre-slice class and message.
    try {
      Code resume = resumeCode();
      try {
        resume.info(99);
        check("neg-resume-label", false, "did not refuse");
      } catch (IllegalArgumentException e) {
        check("neg-resume-label", "MVarPutResume label 99".equals(e.getMessage()),
            "got: " + e.getMessage());
      }
    } catch (Exception e) {
      check("neg-resume-label", false, e.toString());
    }
    // readTVar#/writeTVar# outside atomically#: exact classes and messages.
    Fiber bare = txnFiber();
    TVar cell = Stm.newTVar(1L);
    try {
      Stm.readTVar(bare, cell);
      check("neg-read-outside", false, "did not refuse");
    } catch (IllegalStateException e) {
      check("neg-read-outside", "readTVar# outside atomically#".equals(e.getMessage()),
          "got: " + e.getMessage());
    }
    try {
      Stm.writeTVar(bare, cell, 2L);
      check("neg-write-outside", false, "did not refuse");
    } catch (IllegalStateException e) {
      check("neg-write-outside", "writeTVar# outside atomically#".equals(e.getMessage()),
          "got: " + e.getMessage());
    }
    // StmRetryGroup construction refuses nulls loudly (fail-closed).
    Fiber w = txnFiber();
    WaitEdge e0 = new WaitEdge(WaitEdge.Kind.STM_RETRY,
        WaitEdge.EdgeClass.RESOURCE_TO_WAITER, cell, w, 1L);
    try {
      new StmRetryGroup(null, e0);
      check("neg-group-null-fiber", false, "did not refuse");
    } catch (NullPointerException e) {
      check("neg-group-null-fiber", true, "");
    }
    try {
      new StmRetryGroup(w, null);
      check("neg-group-null-canonical", false, "did not refuse");
    } catch (NullPointerException e) {
      check("neg-group-null-canonical", true, "");
    }
    // Stale-token cancel reports false without mutating the watch set.
    TVar lone = new TVar(3L, StmTxn.NO_TRACE);
    check("neg-cancel-stale", !lone.cancelWatch(w, 12345L), "cancelled nothing");
  }
}
