// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.io.ByteArrayOutputStream;
import java.io.InputStream;
import java.lang.invoke.MethodHandles;
import java.lang.reflect.Constructor;
import java.lang.reflect.Method;
import java.nio.charset.StandardCharsets;
import java.util.ArrayList;
import java.util.Collections;
import java.util.List;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.atomic.AtomicBoolean;
import java.util.concurrent.atomic.AtomicReference;

/**
 * Perf B3 CAF bootstrap + thread fork/kill/raise check (Goal 0005,
 * P0 {@code perf-parity-100pct}, INV-QUAL-007 {@code +}/{@code -}/regression
 * triad for the Wave 35B kill-seam cold outlining).
 *
 * <p>Defect: {@link KillThreadOps#killThread} — the hottest entry in the
 * fork/kill/raise seam, on every {@code throwTo} round — carried 453B of
 * {@code Code} (over the 325B C2 {@code FreqInlineSize} budget) because all
 * eight loud refusal builders (four with string concatenation), the
 * holder/canonical/unknown resolution (with its exception table), and the
 * whole cross-scheduler park gate lived inline in the hot body. The repair
 * (lane files only) outlines the cold refusals, the canonical-target
 * resolution, and the cross-scheduler park into out-of-line helpers behind
 * {@code Note [Kill Cold Refusal and Cross-Scheduler Outlining]}; the hot
 * body keeps only the null guards, the scheduler-identity split, the
 * fiber-private USER-wrapper reuse, and the two same-scheduler
 * acknowledgement maps, with byte-identical exception types, messages,
 * check order, and {@code throwTo} semantics.
 *
 * <p>Steady state is unchanged: CAF sealing still runs through the keyed
 * slow path with the fused single-acquire peek, fork still spawns owned
 * children, raise still reuses the fiber-private USER wrapper, and
 * raise-resume still returns {@link Abi#RAISE} only with an armed raise.
 * The claim/black-hole/update machine, masking/interruptibility,
 * owner-death revert and retry, async delivery, {@code VarHandle}/JMM
 * ordering, and {@code INV-RTS-001..004} are untouched
 * (INV-RTS-002, INV-RTS-003, INV-STACK-001..005; INV-QUAL-006: no benchmark,
 * symbol, or posture special-casing anywhere; lane {@code perf-caf-fork-b3}).
 *
 * <p>Layout follows the INV-QUAL-007 triad:
 *
 * <ul>
 *   <li>regression ({@code reg.*}): failing-first pins. They fail against
 *       the pre-change classes (built from {@code HEAD} production sources)
 *       and pass after: the cold helpers exist with exact signatures, the
 *       hot {@code killThread} {@code Code} length is {@code <= 325}B, and
 *       the hot body carries zero {@code invokedynamic} (no string
 *       concatenation on the hot path). Behaviour legs use only stable APIs
 *       plus reflection so the same check compiles against both eras.
 *   <li>positives ({@code pos.*}): valid boundary inputs across the repaired
 *       paths — CAF evaluate-once/reset/re-seal, raise-never-seals, fork and
 *       forkOn spawn, self-kill raise, dead-target no-op, cross-fiber
 *       park/dead-ack wake, interruptible-park sync delivery, USER carrier
 *       identity and wrapper reuse, raise-resume armed transition — green
 *       before and after.
 *   <li>negatives ({@code neg.*}): null/non-holder/unknown/non-canonical/
 *       scheduler-unknown/cross-scheduler/continuation refusal legs with
 *       byte-identical messages, fork/entry/guard/raise-resume/missing-cell
 *       refusals — green before and after, failing closed.
 *   <li>JMM ({@code jmm.*}): single published value under seal races,
 *       reset visibility, seal visibility after the batched fence.
 * </ul>
 *
 * <p>Run: {@code java -cp <rts>:<rts-test> ghcjvm.rts.PerfCafForkB3Check}
 * (plus {@code -Xverify:all} by default and {@code -Xint} in the triad).
 * Exits nonzero on any failure. Static size/concat gates over all seven
 * lane classes live in
 * {@code tests/bench/test_perf_caf_fork_b3_triad.py}, which also runs this
 * check pre/post plus the CAF/fork/kill/raise neighbours.
 */
public final class PerfCafForkB3Check {
  private PerfCafForkB3Check() {}

  private static final List<String> FAILURES = new ArrayList<>();
  private static int passed;

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " + name : "FAIL " + name + (detail == null ? "" : ": " + detail)));
    if (ok) {
      passed++;
    } else {
      FAILURES.add(name);
    }
  }

  /** Hot {@code killThread} budget: the C2 {@code FreqInlineSize} line. */
  static final int HOT_BUDGET = 325;

  // ------------------------------------------------------------ scaffolding

  /** A THUNK body returning a fixed value (never runs unless forced). */
  private static final class ValBody extends Code {
    private final Info self;
    private final Object value;

    ValBody(String name, Object value) {
      this.value = value;
      this.self = Info.thunk(this, 0, name);
    }

    @Override
    public int run(int label, Fiber f) {
      f.r[0] = value;
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  /** Sender continuation: a {@link Abi#RETURN_POINT} resume frame. */
  private static Info contInfo(AtomicBoolean ran) {
    Code c =
        new Code() {
          @Override
          public int run(int label, Fiber f) {
            ran.set(true);
            return Abi.DONE;
          }

          @Override
          public Info info(int label) {
            return Info.block(this, 0, Abi.RETURN_POINT, "b3-cont", 0, 0, 0, 0);
          }
        };
    return Info.block(c, 0, Abi.RETURN_POINT, "b3-cont", 0, 0, 0, 0);
  }

  private static Info doneInfo() {
    return Info.block(new Done(), 0, Abi.FUNCTION, "b3-done", 0, 0, 0, 0);
  }

  private static final class Done extends Code {
    @Override
    public int run(int label, Fiber f) {
      return Abi.DONE;
    }

    @Override
    public Info info(int label) {
      return Info.block(this, 0, Abi.FUNCTION, "b3-done", 0, 0, 0, 0);
    }
  }

  /** MVar-take park body with the resume frame installed (caller sets f.next). */
  private static Code mvarTakeBody(MVar m) {
    return new Code() {
      @Override
      public int run(int label, Fiber f) {
        f.next = ContinueResume.frame();
        return m.take(f);
      }

      @Override
      public Info info(int label) {
        return Info.block(this, 0, Abi.FUNCTION, "b3-park", 0, 0, 0, 0);
      }
    };
  }

  private static void clearRunq(Scheduler s) {
    synchronized (RtsLock.LOCK) {
      for (Capability c : s.caps) {
        c.runq.clear();
      }
    }
  }

  private static void addRunq(Scheduler s, Fiber f) {
    synchronized (RtsLock.LOCK) {
      s.caps.get(f.capId).runq.remove(f);
      s.caps.get(f.capId).runq.addLast(f);
      f.runQueueCap = f.capId;
    }
  }

  private static void steps(Scheduler s, int cap, int n) {
    for (int i = 0; i < n; i++) {
      s.stepCapability(cap);
    }
  }

  private static Con con(long payload) {
    Info ci = Info.constructor("I#", 1, new byte[] {Abi.REP_INT});
    return Con.make(ci, new long[] {payload}, new Object[0]);
  }

  private static Object bootstrapSite(String unit, String module, String symbol) {
    return CafBootstrap.bootstrap(
        MethodHandles.lookup(), "caf", CafBootstrap.CALLSITE_TYPE, unit, module, symbol);
  }

  /** Reflective handle to a B3 cold helper (absent pre-change). */
  private static Method coldHelper(String name, Class<?>... params) throws NoSuchMethodException {
    Method m = KillThreadOps.class.getDeclaredMethod(name, params);
    m.setAccessible(true);
    return m;
  }

  /** Raw class bytes for static-shape pins. */
  private static byte[] classBytes(Class<?> clazz, String simpleResource) throws Exception {
    String name = simpleResource == null ? clazz.getSimpleName() + ".class" : simpleResource;
    try (InputStream in = clazz.getResourceAsStream(name)) {
      if (in == null) {
        throw new IllegalStateException("no class resource: " + name);
      }
      ByteArrayOutputStream out = new ByteArrayOutputStream();
      byte[] buf = new byte[8192];
      int n;
      while ((n = in.read(buf)) >= 0) {
        out.write(buf, 0, n);
      }
      return out.toByteArray();
    }
  }

  /** Minimal classfile parser: {@code Code} code_length of one named method. */
  private static int codeLength(byte[] d, String wantName) {
    int pos = 8;
    int n = u2(d, pos);
    pos += 2;
    String[] cp = new String[n];
    int i = 1;
    while (i < n) {
      int tag = d[pos++] & 0xFF;
      switch (tag) {
        case 1 -> {
          int ln = u2(d, pos);
          pos += 2;
          cp[i] = new String(d, pos, ln, StandardCharsets.UTF_8);
          pos += ln;
        }
        case 7, 8, 16, 19, 20 -> pos += 2;
        case 15 -> pos += 3;
        case 9, 10, 11, 12, 17, 18 -> pos += 4;
        case 3, 4 -> pos += 4;
        case 5, 6 -> {
          pos += 8;
          i++;
        }
        default -> throw new IllegalStateException("bad CP tag " + tag);
      }
      i++;
    }
    pos += 6;
    int ni = u2(d, pos);
    pos += 2 + 2 * ni;
    int nf = u2(d, pos);
    pos += 2;
    for (int f = 0; f < nf; f++) {
      pos += 6;
      int na = u2(d, pos);
      pos += 2;
      for (int a = 0; a < na; a++) {
        int al = u4(d, pos + 2);
        pos += 6 + al;
      }
    }
    int nm = u2(d, pos);
    pos += 2;
    for (int m = 0; m < nm; m++) {
      String name = cp[u2(d, pos + 2)];
      pos += 6;
      int na = u2(d, pos);
      pos += 2;
      for (int a = 0; a < na; a++) {
        String an = cp[u2(d, pos)];
        int al = u4(d, pos + 2);
        if (an.equals("Code") && name.equals(wantName)) {
          return u4(d, pos + 6 + 4);
        }
        pos += 6 + al;
      }
    }
    throw new IllegalStateException("no method " + wantName);
  }

  private static int u2(byte[] d, int pos) {
    return ((d[pos] & 0xFF) << 8) | (d[pos + 1] & 0xFF);
  }

  private static int u4(byte[] d, int pos) {
    return ((d[pos] & 0xFF) << 24)
        | ((d[pos + 1] & 0xFF) << 16)
        | ((d[pos + 2] & 0xFF) << 8)
        | (d[pos + 3] & 0xFF);
  }

  /**
   * Whether one method's {@code Code} carries an {@code invokedynamic}
   * (string concatenation or lambda linkage). Fixed-length walk with
   * explicit {@code tableswitch}/{@code lookupswitch}/{@code wide} shapes.
   */
  private static boolean methodHasInvokeDynamic(byte[] d, String wantName) {
    int pos = 8;
    int n = u2(d, pos);
    pos += 2;
    String[] cp = new String[n];
    int i = 1;
    while (i < n) {
      int tag = d[pos++] & 0xFF;
      switch (tag) {
        case 1 -> {
          int ln = u2(d, pos);
          pos += 2;
          cp[i] = new String(d, pos, ln, StandardCharsets.UTF_8);
          pos += ln;
        }
        case 7, 8, 16, 19, 20 -> pos += 2;
        case 15 -> pos += 3;
        case 9, 10, 11, 12, 17, 18 -> pos += 4;
        case 3, 4 -> pos += 4;
        case 5, 6 -> {
          pos += 8;
          i++;
        }
        default -> throw new IllegalStateException("bad CP tag " + tag);
      }
      i++;
    }
    pos += 6;
    int ni = u2(d, pos);
    pos += 2 + 2 * ni;
    int nf = u2(d, pos);
    pos += 2;
    for (int f = 0; f < nf; f++) {
      pos += 6;
      int na = u2(d, pos);
      pos += 2;
      for (int a = 0; a < na; a++) {
        int al = u4(d, pos + 2);
        pos += 6 + al;
      }
    }
    int nm = u2(d, pos);
    pos += 2;
    for (int m = 0; m < nm; m++) {
      String name = cp[u2(d, pos + 2)];
      pos += 6;
      int na = u2(d, pos);
      pos += 2;
      for (int a = 0; a < na; a++) {
        String an = cp[u2(d, pos)];
        int al = u4(d, pos + 2);
        if (an.equals("Code") && name.equals(wantName)) {
          int codeOff = pos + 6 + 8;
          int codeLen = u4(d, pos + 6 + 4);
          return scanHasInvokeDynamic(d, codeOff, codeLen);
        }
        pos += 6 + al;
      }
    }
    throw new IllegalStateException("no method " + wantName);
  }

  /** Opcode-length walk of one {@code Code} body, true on {@code 0xBA}. */
  private static boolean scanHasInvokeDynamic(byte[] d, int off, int len) {
    int end = off + len;
    int p = off;
    while (p < end) {
      int op = d[p] & 0xFF;
      if (op == 0xBA) {
        return true;
      }
      p += opcodeLength(d, p, op);
    }
    return false;
  }

  /** Length of the instruction at {@code p} (JVMS §6 opcode shapes). */
  private static int opcodeLength(byte[] d, int p, int op) {
    return switch (op) {
      // Single-byte instructions: constants, xloads, xstores, xastore
      // 0x4F..0x56, stack, arithmetic, conversions, compares, returns,
      // getstatic, arraylength, athrow, monitor shapes, breakpoint.
      case 0x00, 0x01, 0x02, 0x03, 0x04, 0x05, 0x06, 0x07, 0x08, 0x09, 0x0A, 0x0B, 0x0C,
          0x0D, 0x0E, 0x0F, 0x1A, 0x1B, 0x1C, 0x1D, 0x1E, 0x1F, 0x20, 0x21, 0x22, 0x23,
          0x24, 0x25, 0x26, 0x27, 0x28, 0x29, 0x2A, 0x2B, 0x2C, 0x2D, 0x2E, 0x2F, 0x30,
          0x31, 0x32, 0x33, 0x34, 0x35, 0x3B, 0x3C, 0x3D,
          0x3E, 0x3F, 0x40, 0x41, 0x42, 0x43, 0x44, 0x45, 0x46, 0x47, 0x48, 0x49, 0x4A,
          0x4B, 0x4C, 0x4D, 0x4E, 0x4F, 0x50, 0x51, 0x52, 0x53, 0x54, 0x55, 0x56, 0x57,
          0x58, 0x59, 0x5A, 0x5B, 0x5C, 0x5D, 0x5E, 0x5F, 0x60, 0x61, 0x62, 0x63, 0x64,
          0x65, 0x66, 0x67, 0x68, 0x69, 0x6A, 0x6B, 0x6C, 0x6D, 0x6E, 0x6F, 0x70, 0x71,
          0x72, 0x73, 0x74, 0x75, 0x76, 0x77, 0x78, 0x79, 0x7A, 0x7B, 0x7C, 0x7D, 0x7E,
          0x7F, 0x80, 0x81, 0x82, 0x83, 0x85, 0x86, 0x87, 0x88, 0x89, 0x8A, 0x8B, 0x8C,
          0x8D, 0x8E, 0x8F, 0x90, 0x91, 0x92, 0x93, 0x94, 0x95, 0x96, 0x97, 0x98, 0xAC,
          0xAD, 0xAE, 0xAF, 0xB0, 0xB1, 0xB2, 0xBE, 0xBF, 0xC2, 0xC3, 0xCA ->
        1;
      // One operand byte: bipush, ldc, xload/xstore/ret slots, newarray.
      case 0x10, 0x12, 0x15, 0x16, 0x17, 0x18, 0x19, 0x36, 0x37, 0x38, 0x39, 0x3A, 0xA9,
          0xBC ->
        2;
      // Two operand bytes: sipush, ldc_w, iinc, if_* branches, goto/jsr,
      // field/method/class shapes, ifnull/ifnonnull, new, anewarray.
      case 0x11, 0x13, 0x14, 0x84, 0x99, 0x9A, 0x9B, 0x9C, 0x9D, 0x9E, 0x9F, 0xA0, 0xA1,
          0xA2, 0xA3, 0xA4, 0xA5, 0xA6, 0xA7, 0xA8, 0xB3, 0xB4, 0xB5, 0xB6, 0xB7, 0xB8,
          0xBB, 0xBD, 0xC0, 0xC1, 0xC6, 0xC7 ->
        3;
      // Interface/dynamic invocation plus wide branches: four operand bytes.
      case 0xB9, 0xBA, 0xC8, 0xC9 -> 5;
      // multianewarray: indexbyte1, indexbyte2, dimensions.
      case 0xC5 -> 4;
      case 0xC4 -> {
        int wide = d[p + 1] & 0xFF;
        yield wide == 0x84 ? 6 : 4;
      }
      case 0xAA -> {
        int pad = (4 - ((p + 1) & 3)) & 3;
        int q = p + 1 + pad;
        int low = u4(d, q + 4);
        int high = u4(d, q + 8);
        yield (q - p) + 12 + 4 * (high - low + 1);
      }
      case 0xAB -> {
        int pad = (4 - ((p + 1) & 3)) & 3;
        int q = p + 1 + pad;
        int npairs = u4(d, q + 4);
        yield (q - p) + 8 + 8 * npairs;
      }
      default -> throw new IllegalStateException("bad opcode " + op);
    };
  }

  private static Object invokeTarget(java.lang.invoke.CallSite site) {
    try {
      return site.getTarget().invoke();
    } catch (Throwable t) {
      throw new IllegalStateException(t);
    }
  }

  private static void isolate() {
    CafRegistry.resetForTests();
    CafBootstrap.resetForTest();
    CafBootstrap.clearDemandMaterializer();
  }

  private static Scheduler boundScheduler(int caps) {
    Scheduler s = new Scheduler(caps);
    s.bindCarrier(0);
    return s;
  }

  // ------------------------------------------------------------------ main

  public static void main(String[] args) throws Exception {
    regressionColdOutlined();
    regressionHotCompact();
    regressionHotZeroInvokeDynamic();
    posCafEvaluateOnce();
    posCafResetReseal();
    posCafRaiseNeverSeals();
    posCafFlushBatched();
    posForkSpawn();
    posForkOnCpu();
    posKillSelfRaise();
    posKillDeadNoop();
    posKillCrossBlockDeadAck();
    posKillInterruptibleSync();
    posRaiseUserCarrier();
    posRaiseResumeArmed();
    negKillNulls();
    negKillNonHolder();
    negKillUnknownThread();
    negKillNonCanonical();
    negKillSchedulerUnknown();
    negKillCrossScheduler();
    negKillMissingContinuation();
    negForkEntryGuard();
    negRaiseResumeUnarmed();
    negCafMissingCell();
    jmmSealPublishedOnce();
    jmmResetVisibility();
    jmmFlushSealVisible();
    if (!FAILURES.isEmpty()) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
    System.out.println("perf-caf-fork-b3-cases " + passed);
  }

  // -------------------------------------------------------------- regression

  /** The B3 cold helpers exist with exact signatures (absent pre-change). */
  private static void regressionColdOutlined() {
    boolean ok = true;
    StringBuilder detail = new StringBuilder();
    Object[][] want = {
      {"canonicalTarget", new Class<?>[] {Object.class}},
      {
        "killCrossScheduler",
        new Class<?>[] {Fiber.class, Scheduler.class, Fiber.class, Object.class}
      },
      {"refuseNull", new Class<?>[] {String.class}},
      {"refuseArg", new Class<?>[] {String.class}},
      {"refuseNotHolder", new Class<?>[] {Object.class}},
      {"refuseUnknown", new Class<?>[] {RuntimeException.class}},
      {"refuseState", new Class<?>[] {String.class}},
      {"refuseBadSelfAck", new Class<?>[] {String.class}},
      {"refuseBadAck", new Class<?>[] {String.class}},
    };
    for (Object[] w : want) {
      String name = (String) w[0];
      try {
        coldHelper(name, (Class<?>[]) w[1]);
      } catch (NoSuchMethodException expected) {
        ok = false;
        if (detail.length() > 0) {
          detail.append(' ');
        }
        detail.append("missing-").append(name);
      }
    }
    check("reg.kill-cold-outlined", ok, detail.length() == 0 ? null : detail.toString());
  }

  /** The hot {@code killThread} body fits the C2 inline budget. */
  private static void regressionHotCompact() throws Exception {
    byte[] bytes = classBytes(KillThreadOps.class, null);
    int len = codeLength(bytes, "killThread");
    check("reg.kill-hot-compact", len <= HOT_BUDGET, "killThread Code is " + len + "B");
  }

  /** The hot {@code killThread} body carries no invokedynamic (no concat). */
  private static void regressionHotZeroInvokeDynamic() throws Exception {
    byte[] bytes = classBytes(KillThreadOps.class, null);
    boolean hasIndy = methodHasInvokeDynamic(bytes, "killThread");
    check("reg.kill-hot-zero-indy", !hasIndy, "hot killThread links invokedynamic");
  }

  // -------------------------------------------------------------- positives

  /** CAF evaluate-once: miss returns the cell, post-publish seals to the value. */
  private static void posCafEvaluateOnce() throws Exception {
    isolate();
    boolean ok = true;
    String detail = null;
    Con cv = con(11);
    Thunk cell = new Thunk(new ValBody("b3-once-body", cv).self);
    CafRegistry.register("B3Once.caf", cell);
    Object siteObj = bootstrapSite("b3u", "B3Once", "caf");
    java.lang.invoke.CallSite site = (java.lang.invoke.CallSite) siteObj;
    Object miss = CafBootstrap.slowGetKeyed((CafBootstrap.CafSite) siteObj, "B3Once.caf");
    ok = miss == cell && !CafBootstrap.isSealedForTest(site);
    cell.publish(cv);
    Object sealed = CafBootstrap.slowGetKeyed((CafBootstrap.CafSite) siteObj, "B3Once.caf");
    ok = ok && sealed == cv && CafBootstrap.isSealedForTest(site);
    Object seen = invokeTarget(site);
    for (int i = 0; i < 2000 && ok; i++) {
      if (invokeTarget(site) != seen) {
        ok = false;
        detail = "sealed target not stable";
      }
    }
    ok = ok && seen == cv;
    check("pos.caf-evaluate-once", ok, detail);
    isolate();
  }

  /** CAF reset returns the site to slow; the next miss re-seals the value. */
  private static void posCafResetReseal() throws Exception {
    isolate();
    Con cv = con(12);
    Thunk cell = new Thunk(new ValBody("b3-reset-body", cv).self);
    CafRegistry.register("B3Reset.caf", cell);
    Object siteObj = bootstrapSite("b3u", "B3Reset", "caf");
    java.lang.invoke.CallSite site = (java.lang.invoke.CallSite) siteObj;
    cell.publish(cv);
    Object first = CafBootstrap.slowGetKeyed((CafBootstrap.CafSite) siteObj, "B3Reset.caf");
    boolean ok = first == cv && CafBootstrap.isSealedForTest(site);
    CafBootstrap.resetAll();
    ok = ok && !CafBootstrap.isSealedForTest(site);
    Object again = CafBootstrap.slowGetKeyed((CafBootstrap.CafSite) siteObj, "B3Reset.caf");
    ok = ok && again == cv && CafBootstrap.isSealedForTest(site);
    check("pos.caf-reset-reseal", ok, "reset/re-seal diverged");
    isolate();
  }

  /** A raise closure cell never seals; every miss returns the cell itself. */
  private static void posCafRaiseNeverSeals() throws Exception {
    isolate();
    Thunk raise = new Thunk(new ValBody("b3-raisens-body", con(13)).self);
    raise.publishRaise(new HsException(HsException.USER, "b3-boom"));
    CafRegistry.register("B3Raise.caf", raise);
    Object siteObj = bootstrapSite("b3u", "B3Raise", "caf");
    java.lang.invoke.CallSite site = (java.lang.invoke.CallSite) siteObj;
    Object got = CafBootstrap.slowGetKeyed((CafBootstrap.CafSite) siteObj, "B3Raise.caf");
    boolean ok = got == raise && !CafBootstrap.isSealedForTest(site);
    check("pos.caf-raise-never-seals", ok, "raise cell sealed");
    isolate();
  }

  /** Batched seal flush fences every queued seal exactly once. */
  private static void posCafFlushBatched() throws Exception {
    isolate();
    Con cv = con(14);
    Thunk cell = new Thunk(new ValBody("b3-flush-body", cv).self);
    CafRegistry.register("B3Flush.caf", cell);
    Object siteObj = bootstrapSite("b3u", "B3Flush", "caf");
    cell.publish(cv);
    CafBootstrap.slowGetKeyed((CafBootstrap.CafSite) siteObj, "B3Flush.caf");
    boolean ok = CafBootstrap.pendingSealCountForTest() >= 1;
    int fenced = CafBootstrap.flushPendingSeals();
    ok = ok && fenced >= 1 && CafBootstrap.pendingSealCountForTest() == 0;
    ok = ok && invokeTarget((java.lang.invoke.CallSite) siteObj) == cv;
    check("pos.caf-flush-batched", ok, "flush did not drain the seal queue");
    isolate();
  }

  /** Fork spawns an owned child distinct from its parent. */
  private static void posForkSpawn() {
    Scheduler s = boundScheduler(1);
    try {
      Fiber parent = s.newFiber(0);
      clearRunq(s);
      Object action = new Object();
      ThreadId tid = ForkOps.fork(parent, action);
      boolean ok = tid != null && tid.fiber != null && tid.fiber != parent;
      ok = ok && tid.fiber.scheduler == s && tid.fiber.state == FiberState.RUNNING;
      check("pos.fork-spawn", ok, "child not owned/running");
    } finally {
      s.unbindCarrier(0);
    }
  }

  /** forkOn wraps the unsigned CPU residue onto a valid capability. */
  private static void posForkOnCpu() {
    Scheduler s = boundScheduler(1);
    try {
      Fiber parent = s.newFiber(0);
      clearRunq(s);
      ThreadId on = ForkOps.forkOn(parent, -1L, new Object());
      boolean ok = on != null && on.fiber.capId >= 0 && on.fiber.capId < s.caps.size();
      check("pos.fork-on-cpu", ok, "bad cap");
    } finally {
      s.unbindCarrier(0);
    }
  }

  /** Self-kill arms the USER raise at once; no continuation needed. */
  private static void posKillSelfRaise() {
    Scheduler s = boundScheduler(1);
    try {
      Fiber f = s.newFiber(0);
      clearRunq(s);
      Object payload = "b3-self";
      int st = KillThreadOps.killThread(f, ThreadId.forFiber(f), payload);
      boolean ok = st == Abi.RAISE;
      ok = ok && f.deliveringAsync && f.raised != null && f.raised.payload() == payload;
      ok = ok && HsException.USER.equals(f.raised.tag());
      check("pos.kill-self-raise", ok, "st=" + st + " raised=" + f.raised);
    } finally {
      s.unbindCarrier(0);
    }
  }

  /** Pinned THROWTO_SUCCESS: DONE and faulted targets are immediate no-ops. */
  private static void posKillDeadNoop() {
    Scheduler s = boundScheduler(1);
    try {
      Fiber t = s.newFiber(0);
      Fiber snd = s.newFiber(0);
      clearRunq(s);
      AtomicBoolean contRan = new AtomicBoolean();
      snd.next = contInfo(contRan);
      ThreadId tid = ThreadId.forFiber(t);
      t.state = FiberState.DONE;
      int st = KillThreadOps.killThread(snd, tid, "b3-dead");
      boolean ok = st == Abi.CONTINUE;
      ok = ok && snd.state != FiberState.BLOCKED && snd.blockedOn == null;
      Fiber f2 = s.newFiber(0);
      clearRunq(s);
      ThreadId tid2 = ThreadId.forFiber(f2);
      f2.fault("b3-faulted");
      int st2 = KillThreadOps.killThread(snd, tid2, "b3-dead");
      ok = ok && st2 == Abi.CONTINUE && snd.blockedOn == null;
      Fiber self = s.newFiber(0);
      clearRunq(s);
      self.state = FiberState.DONE;
      int st3 = KillThreadOps.killThread(self, ThreadId.forFiber(self), "b3-dead");
      ok = ok && st3 == Abi.CONTINUE;
      check("pos.kill-dead-noop", ok, "dead target was not a no-op");
    } finally {
      s.unbindCarrier(0);
    }
  }

  /** Cross-fiber kill parks (BLOCK), then a dead ack wakes the sender. */
  private static void posKillCrossBlockDeadAck() {
    Scheduler s = boundScheduler(1);
    try {
      Fiber t = s.newFiber(0);
      Fiber snd = s.newFiber(0);
      clearRunq(s);
      t.mask = Abi.MASKED_UNINTERRUPTIBLE;
      t.next = doneInfo();
      AtomicBoolean contRan = new AtomicBoolean();
      snd.next = contInfo(contRan);
      s.unbindCarrier(0);
      int st = KillThreadOps.killThread(snd, ThreadId.forFiber(t), "b3-race");
      boolean ok = st == Abi.BLOCK;
      ok = ok && snd.state == FiberState.BLOCKED && snd.blockedOn instanceof ThrowToBlocker;
      t.state = FiberState.DONE;
      s.ackThrowers(t, "dead");
      s.bindCarrier(0);
      s.caps.get(0).drainInbox();
      ok = ok && snd.blockedOn == null;
      steps(s, 0, 5);
      ok = ok && contRan.get();
      check("pos.kill-cross-block-dead-ack", ok, "parked sender never woke");
    } finally {
      try {
        s.unbindCarrier(0);
      } catch (RuntimeException ignored) {
        // Already unbound on an early failure path.
      }
    }
  }

  /** Interruptible-park kill delivers synchronously (sender never parks). */
  private static void posKillInterruptibleSync() {
    Scheduler s = boundScheduler(1);
    try {
      MVar m = new MVar(s.trace);
      Fiber t = s.newFiber(0);
      clearRunq(s);
      t.mask = Abi.MASKED_INTERRUPTIBLE;
      t.next = Info.block(mvarTakeBody(m), 0, Abi.FUNCTION, "b3-mi", 0, 0, 0, 0);
      addRunq(s, t);
      steps(s, 0, 3);
      boolean parked = t.state == FiberState.BLOCKED && t.waitToken != null;
      Fiber snd = s.newFiber(0);
      clearRunq(s);
      AtomicBoolean miContRan = new AtomicBoolean();
      snd.next = contInfo(miContRan);
      Object payload = "b3-mi";
      int st = KillThreadOps.killThread(snd, ThreadId.forFiber(t), payload);
      boolean ok = parked && st == Abi.CONTINUE;
      ok = ok && snd.blockedOn == null;
      ok = ok && t.raised != null && t.raised.payload() == payload && t.deliveringAsync;
      check("pos.kill-interruptible-sync", ok, "st=" + st + " parked=" + parked);
    } finally {
      s.unbindCarrier(0);
    }
  }

  /** Raise arms the USER carrier; re-raising reuses the wrapper (zero-alloc). */
  private static void posRaiseUserCarrier() {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 64, false);
    Object payload = new Object();
    Object other = new Object();
    int st = RaiseOps.raise(f, payload);
    boolean ok = st == Abi.RAISE;
    ok = ok && f.raised != null && HsException.USER.equals(f.raised.tag());
    ok = ok && f.raised.payload() == payload;
    HsException first = f.raised;
    RaiseOps.raise(f, payload);
    ok = ok && f.raised == first;
    RaiseOps.raise(f, other);
    ok = ok && f.raised != first && f.raised.payload() == other;
    check("pos.raise-user-carrier", ok, "carrier identity diverged");
  }

  /** Records the caught value; USER catch# delivers the payload itself. */
  private static final class PayloadHandler extends Code {
    final AtomicReference<Object> seen = new AtomicReference<>();
    Info self;

    @Override
    public int run(int label, Fiber f) {
      seen.set(f.r[0]);
      return Abi.DONE;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  /** An armed raise-resume unwinds synchronously into the catch handler. */
  private static void posRaiseResumeArmed() {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 64, false);
    f.pushInfo(Stop.frame(0, 1));
    PayloadHandler h = new PayloadHandler();
    h.self = Info.block(h, 0, Abi.FUNCTION, "b3-rr-handler", 0, 0, 0, 0);
    if (!CatchFrame.push(f, h.self, Abi.UNMASKED)) {
      check("pos.raise-resume-armed", false, "CatchFrame.push refused");
      return;
    }
    Object payload = "b3-armed";
    f.next = RaiseResume.frame();
    f.raised = new HsException(HsException.USER, payload);
    int st = Dispatcher.run(f);
    boolean ok = st == Abi.DONE && h.seen.get() == payload;
    check("pos.raise-resume-armed", ok, "st=" + st + " seen=" + h.seen.get());
  }

  // -------------------------------------------------------------- negatives

  private static void expectThrow(String leg, Class<? extends Throwable> want, Runnable body) {
    try {
      body.run();
      check(leg, false, "no throw");
    } catch (Throwable t) {
      check(leg, want.isInstance(t), "got " + t.getClass().getName() + ": " + t.getMessage());
    }
  }

  private static void expectMessage(
      String leg, Class<? extends Throwable> want, String message, Runnable body) {
    try {
      body.run();
      check(leg, false, "no throw");
    } catch (Throwable t) {
      boolean ok = want.isInstance(t) && message.equals(t.getMessage());
      check(leg, ok, "got " + t.getClass().getName() + ": " + t.getMessage());
    }
  }

  /** Null arguments refuse with byte-identical messages. */
  private static void negKillNulls() {
    Scheduler s = boundScheduler(1);
    try {
      Fiber t = s.newFiber(0);
      clearRunq(s);
      ThreadId tid = ThreadId.forFiber(t);
      expectMessage("neg.kill-null-sender", NullPointerException.class,
          "killThread#: sender fiber", () -> KillThreadOps.killThread(null, tid, "b3"));
      expectMessage("neg.kill-null-holder", NullPointerException.class,
          "killThread#: ThreadId#", () -> KillThreadOps.killThread(t, null, "b3"));
      expectMessage("neg.kill-null-exception", NullPointerException.class,
          "killThread#: exception", () -> KillThreadOps.killThread(t, tid, null));
    } finally {
      s.unbindCarrier(0);
    }
  }

  /** Non-holder ThreadId# arguments refuse with byte-identical messages. */
  private static void negKillNonHolder() {
    Scheduler s = boundScheduler(1);
    try {
      Fiber snd = s.newFiber(0);
      clearRunq(s);
      expectMessage("neg.kill-string-holder", IllegalArgumentException.class,
          "killThread#: ThreadId# arg is java.lang.String, not a ThreadId holder",
          () -> KillThreadOps.killThread(snd, "not-a-thread", "b3"));
      expectMessage("neg.kill-fiber-holder", IllegalArgumentException.class,
          "killThread#: ThreadId# arg is ghcjvm.rts.Fiber, not a ThreadId holder",
          () -> KillThreadOps.killThread(snd, snd, "b3"));
    } finally {
      s.unbindCarrier(0);
    }
  }

  /** A fiber unknown to ThreadId.forFiber refuses as an unknown thread. */
  private static void negKillUnknownThread() {
    Scheduler s = boundScheduler(1);
    try {
      Fiber t = s.newFiber(0);
      Fiber snd = s.newFiber(0);
      clearRunq(s);
      ThreadId tid = ThreadId.forFiber(t);
      // Detach the target after holder creation and drop its memo: forFiber
      // now refuses, and killThread wraps that refusal without touching the
      // sender.
      t.scheduler = null;
      t.threadId = null;
      try {
        KillThreadOps.killThread(snd, tid, "b3");
        check("neg.kill-unknown-thread", false, "no throw");
      } catch (IllegalArgumentException e) {
        boolean ok = e.getMessage() != null
            && e.getMessage().startsWith("killThread#: unknown thread (")
            && e.getCause() != null;
        check("neg.kill-unknown-thread", ok, e.getMessage());
      }
      boolean ok = snd.state != FiberState.BLOCKED && snd.blockedOn == null;
      check("neg.kill-unknown-sender-pristine", ok, "sender=" + snd.state);
    } finally {
      s.unbindCarrier(0);
    }
  }

  /** A forged second holder for one fiber refuses as non-canonical. */
  private static void negKillNonCanonical() throws Exception {
    Scheduler s = boundScheduler(1);
    try {
      Fiber t = s.newFiber(0);
      Fiber snd = s.newFiber(0);
      clearRunq(s);
      Constructor<ThreadId> ctor = ThreadId.class.getDeclaredConstructor(Fiber.class);
      ctor.setAccessible(true);
      ThreadId forged = ctor.newInstance(t);
      expectMessage("neg.kill-non-canonical", IllegalStateException.class,
          "killThread#: non-canonical ThreadId# holder",
          () -> KillThreadOps.killThread(snd, forged, "b3"));
    } finally {
      s.unbindCarrier(0);
    }
  }

  /** Scheduler-unknown parties refuse before any park or enqueue. */
  private static void negKillSchedulerUnknown() {
    Scheduler s = boundScheduler(1);
    try {
      Fiber t = s.newFiber(0);
      clearRunq(s);
      ThreadId tid = ThreadId.forFiber(t);
      Fiber bare = new Fiber(Abi.DEFAULT_FUEL, 256, false);
      expectMessage("neg.kill-scheduler-unknown", IllegalArgumentException.class,
          "killThread#: scheduler-unknown sender or target",
          () -> KillThreadOps.killThread(bare, tid, "b3"));
    } finally {
      s.unbindCarrier(0);
    }
  }

  /** Cross-scheduler kills refuse without the FFI grant. */
  private static void negKillCrossScheduler() {
    Scheduler s = boundScheduler(1);
    Scheduler s2 = new Scheduler(1);
    try {
      Fiber snd = s.newFiber(0);
      Fiber t2 = s2.newFiber(0);
      clearRunq(s);
      expectMessage("neg.kill-cross-scheduler", IllegalArgumentException.class,
          "killThread#: cross-scheduler kill refused",
          () -> KillThreadOps.killThread(snd, ThreadId.forFiber(t2), "b3"));
      boolean ok = snd.state != FiberState.BLOCKED && snd.blockedOn == null;
      check("neg.kill-cross-scheduler-pristine", ok, "sender=" + snd.state);
    } finally {
      s.unbindCarrier(0);
    }
  }

  /** A cross-fiber kill with no sender continuation refuses loudly. */
  private static void negKillMissingContinuation() {
    Scheduler s = boundScheduler(1);
    try {
      Fiber live = s.newFiber(0);
      Fiber nos = s.newFiber(0);
      clearRunq(s);
      try {
        KillThreadOps.killThread(nos, ThreadId.forFiber(live), "b3-nocont");
        check("neg.kill-missing-continuation", false, "no throw");
      } catch (IllegalStateException e) {
        check("neg.kill-missing-continuation",
            e.getMessage() != null && e.getMessage().contains("continuation"), e.getMessage());
      }
      boolean ok = nos.state != FiberState.BLOCKED && nos.blockedOn == null;
      ok = ok && live.pendingAsyncCount() == 0 && live.raised == null;
      check("neg.kill-missing-continuation-pristine", ok, "refused parties touched");
      // Self-kill needs no continuation (it never parks): still arms RAISE.
      Fiber self = s.newFiber(0);
      clearRunq(s);
      int selfSt = KillThreadOps.killThread(self, ThreadId.forFiber(self), "b3-self-nocont");
      check("neg.kill-self-no-continuation-raise",
          selfSt == Abi.RAISE && self.deliveringAsync, "st=" + selfSt);
    } finally {
      s.unbindCarrier(0);
    }
  }

  /** Fork/entry/guard refusals fail closed with byte-identical verdicts. */
  private static void negForkEntryGuard() {
    Scheduler s = boundScheduler(1);
    try {
      Fiber parent = s.newFiber(0);
      clearRunq(s);
      expectThrow("neg.fork-null-parent", IllegalArgumentException.class,
          () -> ForkOps.fork(null, new Object()));
      expectThrow("neg.fork-null-action", IllegalArgumentException.class,
          () -> ForkOps.fork(parent, null));
      expectThrow("neg.entry-non-thunk", IllegalArgumentException.class,
          () -> CafEntryOps.entry(new Object(), "b3-root"));
      expectThrow("neg.entry-null-cell", IllegalArgumentException.class,
          () -> CafEntryOps.entry(null, "b3-root"));
      // A forced non-action constructor faults loudly through the guard.
      Thunk cell = new Thunk(new ValBody("b3-guard-body", con(15)).self);
      Info entry = CafEntryOps.entry(cell, "b3-guard");
      Fiber f = new Fiber(Abi.DEFAULT_FUEL, 64, false);
      f.pushInfo(Stop.frame(0, 1));
      f.next = entry;
      int st = Dispatcher.run(f);
      boolean ok = st == Abi.FAULT;
      ok = ok && f.faultMessage() != null && f.faultMessage().contains("non-action value");
      check("neg.guard-refuses-non-action", ok, "st=" + st + " fault=" + f.faultMessage());
    } finally {
      s.unbindCarrier(0);
    }
  }

  /** An unarmed raise-resume faults instead of unwinding. */
  private static void negRaiseResumeUnarmed() {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 64, false);
    f.pushInfo(Stop.frame(0, 1));
    f.next = RaiseResume.frame();
    int st = Dispatcher.run(f);
    boolean ok = st == Abi.FAULT;
    ok = ok && f.faultMessage() != null && f.faultMessage().contains("raise-resume");
    check("neg.raise-resume-unarmed", ok, "st=" + st + " fault=" + f.faultMessage());
  }

  /** A missing CAF cell refuses with the exact miss message. */
  private static void negCafMissingCell() {
    isolate();
    Object siteObj = bootstrapSite("b3u", "B3Missing", "sym");
    expectMessage("neg.caf-missing-cell", IllegalStateException.class,
        "CafBootstrap: no CAF cell for B3Missing.sym",
        () -> CafBootstrap.slowGetKeyed((CafBootstrap.CafSite) siteObj, "B3Missing.sym"));
    isolate();
  }

  // ------------------------------------------------------------------ JMM

  /** Concurrent seal misses all observe the single published value. */
  private static void jmmSealPublishedOnce() throws Exception {
    isolate();
    Con cv = con(21);
    Thunk cell = new Thunk(new ValBody("b3-jmm-body", cv).self);
    cell.publish(cv);
    CafRegistry.register("B3Jmm.caf", cell);
    Object siteObj = bootstrapSite("b3u", "B3Jmm", "caf");
    CafBootstrap.CafSite site = (CafBootstrap.CafSite) siteObj;
    int threads = 8;
    int iters = 500;
    CountDownLatch ready = new CountDownLatch(threads);
    CountDownLatch go = new CountDownLatch(1);
    List<Thread> js = new ArrayList<>();
    List<Object> seen = Collections.synchronizedList(new ArrayList<>());
    AtomicReference<Throwable> err = new AtomicReference<>();
    for (int t = 0; t < threads; t++) {
      Thread j = new Thread(() -> {
        ready.countDown();
        try {
          go.await();
        } catch (InterruptedException e) {
          Thread.currentThread().interrupt();
          return;
        }
        try {
          for (int i = 0; i < iters; i++) {
            seen.add(CafBootstrap.slowGetKeyed(site, "B3Jmm.caf"));
          }
        } catch (Throwable th) {
          err.compareAndSet(null, th);
        }
      });
      js.add(j);
      j.start();
    }
    ready.await();
    go.countDown();
    for (Thread j : js) {
      j.join();
    }
    boolean ok = err.get() == null;
    for (Object v : seen) {
      if (v != cv && v != cell) {
        ok = false;
        break;
      }
    }
    check("jmm.seal-published-once", ok, err.get() == null ? "split value" : err.get().toString());
    isolate();
  }

  /** Reset is visible: the site leaves the sealed state for every reader. */
  private static void jmmResetVisibility() throws Exception {
    isolate();
    Con cv = con(22);
    Thunk cell = new Thunk(new ValBody("b3-jmmreset-body", cv).self);
    cell.publish(cv);
    CafRegistry.register("B3JmmReset.caf", cell);
    Object siteObj = bootstrapSite("b3u", "B3JmmReset", "caf");
    java.lang.invoke.CallSite site = (java.lang.invoke.CallSite) siteObj;
    CafBootstrap.slowGetKeyed((CafBootstrap.CafSite) siteObj, "B3JmmReset.caf");
    boolean ok = CafBootstrap.isSealedForTest(site);
    CafBootstrap.resetAll();
    ok = ok && !CafBootstrap.isSealedForTest(site);
    Object again = CafBootstrap.slowGetKeyed((CafBootstrap.CafSite) siteObj, "B3JmmReset.caf");
    ok = ok && again == cv && CafBootstrap.isSealedForTest(site);
    check("jmm.reset-visibility", ok, "reset not visible");
    isolate();
  }

  /** The batched fence publishes the sealed constant to every reader. */
  private static void jmmFlushSealVisible() throws Exception {
    isolate();
    Con cv = con(23);
    Thunk cell = new Thunk(new ValBody("b3-jmmflush-body", cv).self);
    CafRegistry.register("B3JmmFlush.caf", cell);
    Object siteObj = bootstrapSite("b3u", "B3JmmFlush", "caf");
    cell.publish(cv);
    CafBootstrap.slowGetKeyed((CafBootstrap.CafSite) siteObj, "B3JmmFlush.caf");
    int fenced = CafBootstrap.flushPendingSeals();
    boolean ok = fenced >= 1 && CafBootstrap.pendingSealCountForTest() == 0;
    Object seen = invokeTarget((java.lang.invoke.CallSite) siteObj);
    for (int i = 0; i < 2000 && ok; i++) {
      if (invokeTarget((java.lang.invoke.CallSite) siteObj) != seen) {
        ok = false;
      }
    }
    ok = ok && seen == cv;
    check("jmm.flush-seal-visible", ok, "seal not visible after flush");
    isolate();
  }
}
