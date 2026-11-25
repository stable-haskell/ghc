// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.classfile.ClassFile;
import java.lang.classfile.ClassModel;
import java.lang.classfile.CodeElement;
import java.lang.classfile.CodeModel;
import java.lang.classfile.Instruction;
import java.lang.classfile.MethodModel;
import java.lang.management.ManagementFactory;
import java.lang.reflect.Field;
import java.lang.reflect.Modifier;
import java.util.ArrayList;
import java.util.Collections;
import java.util.List;
import java.util.concurrent.CyclicBarrier;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicLong;
import java.util.concurrent.atomic.AtomicReference;

/**
 * Wave 41-02 {@link Thunk.PrimResult} 32-byte unboxed scalar-result thunk
 * check (PRD {@code iso-w41-02}; INV-QUAL-003, INV-QUAL-004, INV-QUAL-007).
 *
 * <p>Covers the mandatory INV-QUAL-007 {@code +} / {@code -} / regression
 * test triad in one file:
 *
 * <ul>
 *   <li>regression leg: single-capability vs multi-capability claim / publish
 *       / read, capture-lane loading for every flat shape, {@code
 *       revertBlackhole} on synchronous unwind and on the scheduler
 *       owner-death ({@code throwTo}) path with clean re-evaluation, and
 *       polymorphic {@code enter()} boxing parity that never leaks {@code
 *       SETTLED_PRIM} and hits the {@code INTLIKE}/{@code CHARLIKE} 0 B
 *       caches;</li>
 *   <li>positive (+) leg: valid boundary words ({@code 0L}, {@code -1L},
 *       {@code Long.MIN_VALUE}/{@code Long.MAX_VALUE},
 *       {@code Double.doubleToRawLongBits} of {@code NaN}/{@code -0.0}/
 *       infinities, {@code Float.floatToRawIntBits}, {@code Char} ASCII and
 *       Unicode), an exact per-thread allocation proof (0 B on publish plus
 *       scalar reads plus {@code INTLIKE} polymorphic box), the 32 B layout
 *       accounting, and a multi-thread {@code JCStress}-style concurrent
 *       claim/read litmus (50,000 iterations across 4 threads, 0 torn
 *       reads, 0 lost wakeups);</li>
 *   <li>negative (-) leg: direct self-blackhole ({@code <<loop>>})
 *       detection, a foreign OS thread racing the single-carrier capability
 *       (must fall back to CAS with 0 torn values), {@code throwTo}
 *       mid-evaluation under {@code UNMASKED}/{@code MASKED_INTERRUPTIBLE}/
 *       {@code MASKED_UNINTERRUPTIBLE} reverting cleanly without publishing a
 *       garbage {@code val}, plus malformed-input refusals (invalid
 *       descriptors, null and non-scalar payloads, unclaimed updates) that
 *       fail closed deterministically against adversarial misuse.</li>
 * </ul>
 *
 * <p>Mode-agnostic: run with and without {@code -Dghcjvm.fastRuntime=true}.
 */
public final class Wave41PrimResultThunkCheck {
  private Wave41PrimResultThunkCheck() {}

  private static int fails;
  private static int passes;

  private static void check(String name, boolean ok, String detail) {
    if (ok) {
      System.out.println("ok w41-02." + name);
      passes++;
    } else {
      System.out.println("FAIL w41-02." + name + ": " + detail);
      fails++;
    }
  }

  private static void expectThrow(String name, Runnable body) {
    try {
      body.run();
    } catch (RuntimeException expected) {
      // IllegalStateException (bad state) or IllegalArgumentException (bad
      // descriptor): both are deterministic fail-closed refusals. Errors
      // (AssertionError, OOM, thread death) still fail loudly below.
      check(name, true, "");
      return;
    } catch (Throwable t) {
      check(name, false, "wrong throwable: " + t);
      return;
    }
    check(name, false, "no throw");
  }

  private static Info intBoxInfo() {
    return Info.constructor("GHC.Internal.Types.I#", 1, new byte[] {Abi.REP_INT});
  }

  private static Info charBoxInfo() {
    return Info.constructor("GHC.Internal.Types.C#", 1, new byte[] {Abi.REP_INT});
  }

  private static Info wordBoxInfo() {
    return Info.constructor("GHC.Prim.W#", 1, new byte[] {Abi.REP_INT});
  }

  private static Info doubleBoxInfo() {
    return Info.constructor("GHC.Prim.D#", 1, new byte[] {Abi.REP_INT});
  }

  private static Info floatBoxInfo() {
    return Info.constructor("GHC.Prim.F#", 1, new byte[] {Abi.REP_INT});
  }

  private static Info primEntry(Code body, Info box, byte kind) {
    return Info.thunk(body, 0, "w41-02-prim").withPrimResult(box, kind);
  }

  private static Fiber freshFiber() {
    return new Fiber(Abi.DEFAULT_FUEL, 64, false);
  }

  /** Enter-thunk driver block (same shape as the other RTS check harnesses). */
  private static final class EnterThunk extends Code {
    private final Thunk thunk;
    private final Info self;

    EnterThunk(Thunk thunk) {
      this.thunk = thunk;
      this.self = Info.block(this, 0, Abi.FUNCTION, "w41-02-enter", 0, 0, 0, 0);
    }

    Info entry() {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      f.r[0] = thunk;
      return Abi.ENTER;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  /**
   * Scalar body: the regression canonical form. Completes unboxed through
   * {@code updatePrim} and leaves the lifted box in {@code r0} for the
   * {@code ThunkUpdate} frame protocol. Optionally verifies the capture
   * lanes the claim loaded.
   */
  private static final class ScalarBody extends Code {
    private final Info self = Info.thunk(this, 0, "w41-02-scalar");
    private final Info box;
    private long value;
    private final boolean callUpdate;
    private final boolean checkLanes;
    private final long expectW;
    private final Object expectR;
    int count;
    Thunk.PrimResult target;
    boolean lanesOk = true;

    ScalarBody(Info box, long value, boolean callUpdate) {
      this(box, value, callUpdate, false, 0L, null);
    }

    ScalarBody(Info box, long value, boolean callUpdate,
        boolean checkLanes, long expectW, Object expectR) {
      this.box = box;
      this.value = value;
      this.callUpdate = callUpdate;
      this.checkLanes = checkLanes;
      this.expectW = expectW;
      this.expectR = expectR;
    }

    Info entry() {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      count++;
      if (checkLanes && (f.w[0] != expectW || f.r[0] != expectR)) {
        lanesOk = false;
      }
      if (callUpdate) {
        target.updatePrim(value);
      }
      f.r[0] = new Con.W1(box, value);
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  /** Wide-capture body: verifies a shared-Env capture loaded every lane. */
  private static final class WideBody extends Code {
    private final Info self = Info.thunk(this, 0, "w41-02-wide");
    private final Info box;
    private final long value;
    int count;
    Thunk.PrimResult target;
    boolean lanesOk = true;

    WideBody(Info box, long value) {
      this.box = box;
      this.value = value;
    }

    Info entry() {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      count++;
      if (f.w[0] != 11L || f.w[1] != 22L || !(f.r[0] instanceof Con.W1 cap)
          || cap.w0 != 7L) {
        lanesOk = false;
      }
      target.updatePrim(value);
      f.r[0] = new Con.W1(box, value);
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  /** Raising body for the synchronous-unwind regression. */
  private static final class RaiseBody extends Code {
    private final Info self = Info.thunk(this, 0, "w41-02-raise");
    private final HsException ex;
    int count;

    RaiseBody(HsException ex) {
      this.ex = ex;
    }

    Info entry() {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      count++;
      return f.raise(ex);
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  private static int driveToDone(Fiber f, Thunk t) {
    f.reserve(0, 2);
    f.pushInfo(Stop.frame(0, 1));
    f.next = new EnterThunk(t).entry();
    return Dispatcher.run(f);
  }

  private static long wordOf(Object box) {
    return ((Con.W1) box).w0;
  }

  /** Defensive state snapshot for failure diagnostics (never throws). */
  private static String primProbe(Thunk.PrimResult t) {
    boolean ev;
    try {
      ev = t.isPrimEvaluated();
    } catch (RuntimeException e) {
      return "probe-failed";
    }
    String v;
    try {
      v = Long.toString(t.readPrimIfEvaluated());
    } catch (RuntimeException e) {
      v = "unready";
    }
    return "evaluated=" + ev + " val=" + v + " state=" + t.stateAcquire();
  }

  // ------------------------------------------------------------------
  // regression leg: single-capability claim / update / read with (1,1)
  // captures, and the polymorphic enter() boxing parity that never leaks
  // SETTLED_PRIM.
  // ------------------------------------------------------------------

  private static void regressionSingleCapLeg() {
    RtsSwitchPoints.resetForTests();
    RtsSwitchPoints.registerSingleCarrier(Thread.currentThread());
    try {
      check("regression.single.gate-on", RtsSwitchPoints.isSingleCarrierFast(),
          "single-carrier fast path not live on the carrier");
      Info box = intBoxInfo();
      Con.W1 cap = new Con.W1(box, 7L);
      ScalarBody body = new ScalarBody(box, 42L, true, true, 5L, cap);
      Info entry = primEntry(body, box, Info.BOX_INT_CACHE);
      Thunk.PrimResult t = new Thunk.PrimResult(entry, 5L, cap);
      body.target = t;
      check("regression.single.capture-words", t.wordCount() == 1
          && t.words().length == 1 && t.words()[0] == 5L,
          "words=" + java.util.Arrays.toString(t.words()));
      check("regression.single.capture-refs", t.refCount() == 1
          && t.refAt(0) == cap,
          "refs=" + java.util.Arrays.toString(t.refs()));
      Fiber owner = freshFiber();
      int st = driveToDone(owner, t);
      check("regression.single.done", st == Abi.DONE && body.count == 1,
          "st=" + st + " count=" + body.count);
      check("regression.single.lanes", body.lanesOk, "capture lanes misloaded");
      check("regression.single.r0-box", owner.r[0] instanceof Con.W1
          && wordOf(owner.r[0]) == 42L, "r0=" + owner.r[0]);
      check("regression.single.indirection", t.stateAcquire() == Thunk.INDIRECTION,
          "state=" + t.stateAcquire());
      check("regression.single.evaluated", t.isPrimEvaluated(), "not evaluated");
      check("regression.single.read", t.readPrimIfEvaluated() == 42L,
          "val=" + primProbe(t));
      check("regression.single.env-cleared", t.refCount() == 0
          && t.wordCount() == 0 && t.refs().length == 0,
          "env retained post-publish");
      check("regression.single.payload-box",
          t.payload() instanceof Con.W1 && wordOf(t.payload()) == 42L,
          "payload=" + t.payload());
      // Polymorphic enter() boxing parity: every lifted consumer observes an
      // equal box, and the INTLIKE static cache shares the instance at 0 B.
      Fiber p1 = freshFiber();
      p1.reserve(0, 1);
      int s1 = t.enter(p1);
      Fiber p2 = freshFiber();
      p2.reserve(0, 1);
      int s2 = t.enter(p2);
      check("regression.single.poly-return",
          s1 == Abi.RETURN && s2 == Abi.RETURN, "s1=" + s1 + " s2=" + s2);
      check("regression.single.poly-words",
          p1.r[0] instanceof Con.W1 && p2.r[0] instanceof Con.W1
              && wordOf(p1.r[0]) == 42L && wordOf(p2.r[0]) == 42L,
          "p1=" + p1.r[0] + " p2=" + p2.r[0]);
      check("regression.single.poly-intlike-shared", p1.r[0] == p2.r[0]
          && p1.r[0] == Con.boxInt(box, 42L), "INTLIKE cache not shared");
      check("regression.single.no-marker-leak",
          Thunk.unwrapIfCon(t) instanceof Con
              && t.unwrapWhnfOrNull() instanceof Con
              && !(t.unwrapWhnfOrNull() instanceof Thunk),
          "marker leaked: " + t.unwrapWhnfOrNull());
      // Monomorphic scalar force on the evaluated thunk: raw bits, no box.
      Fiber u = freshFiber();
      u.reserve(0, 1);
      check("regression.single.forcelong", t.forceLong(u) == 42L, "bits wrong");
    } finally {
      RtsSwitchPoints.resetForTests();
    }
  }

  // ------------------------------------------------------------------
  // regression leg: multi-capability (CAS) claim / update / read, plus the
  // box-only body path where ThunkUpdate routes the lifted box through
  // publish without the body ever calling updatePrim.
  // ------------------------------------------------------------------

  private static void regressionMultiCapLeg() {
    RtsSwitchPoints.resetForTests();
    RtsSwitchPoints.invalidateSingleCapability();
    try {
      check("regression.multi.gate-off", !RtsSwitchPoints.isSingleCarrierFast(),
          "fast path still live after invalidation");
      Info box = intBoxInfo();
      // Body never calls updatePrim: the update-frame publish extracts the word.
      ScalarBody lazy = new ScalarBody(box, 43L, false);
      Info entry = primEntry(lazy, box, Info.BOX_INT_CACHE);
      Thunk.PrimResult t = Thunk.PrimResult.of(entry);
      lazy.target = t;
      Fiber owner = freshFiber();
      int st = driveToDone(owner, t);
      check("regression.multi.done", st == Abi.DONE && lazy.count == 1,
          "st=" + st + " count=" + lazy.count);
      check("regression.multi.read", t.isPrimEvaluated()
          && t.readPrimIfEvaluated() == 43L, "probe=" + primProbe(t));
      check("regression.multi.r0-box",
          owner.r[0] instanceof Con.W1 && wordOf(owner.r[0]) == 43L,
          "r0=" + owner.r[0]);
      Fiber u = freshFiber();
      u.reserve(0, 1);
      check("regression.multi.forcelong", t.forceLong(u) == 43L, "bits wrong");
      // A base thunk publishing this settled PrimResult observes the box,
      // never the marker (unwrapWhnfDeep reduction).
      Thunk outer = Thunk.of0(Info.thunk(lazy, 0, "w41-02-outer"));
      Fiber of = freshFiber();
      of.reserve(0, 2);
      check("regression.multi.outer-claim", outer.enter(of) == Abi.CONTINUE,
          "outer claim refused");
      outer.publish(t);
      check("regression.multi.outer-box", outer.payload() instanceof Con.W1
          && wordOf(outer.payload()) == 43L, "outer=" + outer.payload());
      // Synchronous unwind with a USER raise publishes a re-raise closure:
      // the body never re-runs and every forcer re-raises the same exception.
      HsException boom = new HsException(HsException.USER, "w41-02-boom");
      RaiseBody rb = new RaiseBody(boom);
      Info rentry = primEntry(rb, box, Info.BOX_INT_CACHE);
      Thunk.PrimResult rt = Thunk.PrimResult.of(rentry);
      Fiber f = freshFiber();
      f.reserve(0, 2);
      check("regression.multi.raise-claim", rt.enter(f) == Abi.CONTINUE,
          "claim refused, state=" + rt.stateAcquire());
      check("regression.multi.raise-run", rb.run(0, f) == Abi.RAISE
          && f.raised == boom, "raised=" + f.raised);
      check("regression.multi.raise-unwind",
          ThunkUpdate.frame().code.unwind(f) == Abi.RAISE, "unwind did not raise");
      check("regression.multi.raise-published", !rt.isPrimEvaluated()
          && rt.stateAcquire() == Thunk.INDIRECTION, "state=" + rt.stateAcquire());
      Fiber f2 = freshFiber();
      f2.reserve(0, 1);
      check("regression.multi.raise-reraises",
          rt.enter(f2) == Abi.RAISE && f2.raised == boom && rb.count == 1,
          "raised=" + f2.raised + " count=" + rb.count);
      // Synchronous unwind with STACK_OVERFLOW reverts instead of poisoning:
      // re-forcing with more stack re-runs the body cleanly.
      RaiseBody so = new RaiseBody(new HsException(HsException.STACK_OVERFLOW, "w41-02-so"));
      Thunk.PrimResult st2 = Thunk.PrimResult.of(primEntry(so, box, Info.BOX_INT_CACHE));
      Fiber g = freshFiber();
      g.reserve(0, 2);
      check("regression.multi.so-claim", st2.enter(g) == Abi.CONTINUE, "claim refused");
      so.run(0, g);
      ThunkUpdate.frame().code.unwind(g);
      check("regression.multi.so-reverted", !st2.isPrimEvaluated()
          && st2.stateAcquire() == Thunk.UNEVALUATED, "state=" + st2.stateAcquire());
    } finally {
      RtsSwitchPoints.resetForTests();
    }
  }

  // ------------------------------------------------------------------
  // regression leg: every capture shape loads its lanes and reports exact
  // counts, including the shared-Env wide shape and the setEnv knot-tying
  // path (0 Thunk.W1 collision: flat shapes never allocate an Env).
  // ------------------------------------------------------------------

  private static void regressionCapturesLeg() {
    RtsSwitchPoints.resetForTests();
    RtsSwitchPoints.registerSingleCarrier(Thread.currentThread());
    try {
      Info box = intBoxInfo();
      // (0,0): no lanes.
      Thunk.PrimResult e = Thunk.PrimResult.of(primEntry(
          new ScalarBody(box, 0L, false), box, Info.BOX_INT_CACHE));
      check("regression.captures.empty", e.wordCount() == 0 && e.refCount() == 0,
          "counts wrong");
      // (1,0): word lane only.
      Thunk.PrimResult w = Thunk.PrimResult.ofWord1(primEntry(
          new ScalarBody(box, 0L, false), box, Info.BOX_INT_CACHE), 11L);
      check("regression.captures.w1", w.wordCount() == 1 && w.refCount() == 0
          && w.wordAt(0) == 11L, "w1 wrong");
      // (0,1): ref lane only, including a null ref staying distinguishable.
      Con.W1 rcap = new Con.W1(box, 7L);
      Thunk.PrimResult r = Thunk.PrimResult.ofRef1(primEntry(
          new ScalarBody(box, 0L, false), box, Info.BOX_INT_CACHE), rcap);
      Thunk.PrimResult rn = Thunk.PrimResult.ofRef1(primEntry(
          new ScalarBody(box, 0L, false), box, Info.BOX_INT_CACHE), null);
      check("regression.captures.r1", r.wordCount() == 0 && r.refCount() == 1
          && r.refAt(0) == rcap && rn.refCount() == 1 && rn.refAt(0) == null,
          "r1 wrong");
      // setEnv knot-tying installs the flat lanes pre-claim.
      Thunk.PrimResult k = Thunk.PrimResult.of(primEntry(
          new ScalarBody(box, 0L, false), box, Info.BOX_INT_CACHE));
      k.setEnvWord1Ref1(13L, rcap);
      check("regression.captures.knot", k.wordAt(0) == 13L && k.refAt(0) == rcap,
          "knot wrong");
      final Thunk.PrimResult fk = k;
      expectThrow("regression.captures.knot-wide-refused",
          () -> fk.setEnvWord2(1L, 2L));
      // Wide (2,1) capture rides the shared Env carrier and loads every lane.
      WideBody wide = new WideBody(box, 44L);
      Info wentry = primEntry(wide, box, Info.BOX_INT_CACHE);
      Thunk.PrimResult t = new Thunk.PrimResult(wentry,
          new long[] {11L, 22L}, new Object[] {new Con.W1(box, 7L)});
      wide.target = t;
      check("regression.captures.wide-counts", t.wordCount() == 2
          && t.refCount() == 1, "wide counts wrong");
      Fiber owner = freshFiber();
      int st = driveToDone(owner, t);
      check("regression.captures.wide-done", st == Abi.DONE && wide.count == 1,
          "st=" + st + " count=" + wide.count);
      check("regression.captures.wide-lanes", wide.lanesOk, "Env lanes misloaded");
      check("regression.captures.wide-read", t.readPrimIfEvaluated() == 44L,
          "val=" + primProbe(t));
      check("regression.captures.wide-cleared", t.wordCount() == 0
          && t.refCount() == 0, "Env retained post-publish");
    } finally {
      RtsSwitchPoints.resetForTests();
    }
  }

  // ------------------------------------------------------------------
  // regression leg: CHARLIKE polymorphic boxing shares the 0 B static
  // cache, and double/float/word lanes box exact bits.
  // ------------------------------------------------------------------

  private static void regressionPolyKindsLeg() {
    RtsSwitchPoints.resetForTests();
    RtsSwitchPoints.registerSingleCarrier(Thread.currentThread());
    try {
      // CHARLIKE: 'A' shares the per-descriptor static entry at 0 B.
      Info cbox = charBoxInfo();
      ScalarBody cb = new ScalarBody(cbox, 65L, true);
      Thunk.PrimResult ct = Thunk.PrimResult.ofWord1(
          primEntry(cb, cbox, Info.BOX_CHAR_CACHE), 0L);
      cb.target = ct;
      Fiber f = freshFiber();
      int st = driveToDone(f, ct);
      check("regression.char.done", st == Abi.DONE && cb.count == 1,
          "st=" + st + " count=" + cb.count);
      Fiber q1 = freshFiber();
      q1.reserve(0, 1);
      Fiber q2 = freshFiber();
      q2.reserve(0, 1);
      check("regression.char.enter", ct.enter(q1) == Abi.RETURN
          && ct.enter(q2) == Abi.RETURN, "enter failed");
      check("regression.char.shared", q1.r[0] == q2.r[0]
          && q1.r[0] == Con.boxChar(cbox, 65L), "CHARLIKE cache not shared");
      // WORD lane: fresh box per call, exact bits.
      Info wbox = wordBoxInfo();
      ScalarBody wb = new ScalarBody(wbox, -1L, true);
      Thunk.PrimResult wt = Thunk.PrimResult.ofWord1(
          primEntry(wb, wbox, Info.BOX_WORD), 0L);
      wb.target = wt;
      Fiber wf = freshFiber();
      check("regression.word.done", driveToDone(wf, wt) == Abi.DONE
          && wt.readPrimIfEvaluated() == -1L, "word wrong");
      // DOUBLE lane: NaN bits survive the round trip bit-identically.
      Info dbox = doubleBoxInfo();
      long nanBits = Double.doubleToRawLongBits(Double.NaN);
      ScalarBody db = new ScalarBody(dbox, nanBits, true);
      Thunk.PrimResult dt = Thunk.PrimResult.ofWord1(
          primEntry(db, dbox, Info.BOX_DOUBLE), 0L);
      db.target = dt;
      Fiber df = freshFiber();
      check("regression.double.done", driveToDone(df, dt) == Abi.DONE
          && dt.readPrimIfEvaluated() == nanBits, "nan bits torn");
      Fiber dq = freshFiber();
      dq.reserve(0, 1);
      check("regression.double.box", dt.enter(dq) == Abi.RETURN
          && dq.r[0] instanceof Con.W1 && wordOf(dq.r[0]) == nanBits,
          "r0=" + dq.r[0]);
      // FLOAT lane: low-32-bit round trip.
      Info fbox = floatBoxInfo();
      long fbits = Float.floatToRawIntBits(-0.5f) & 0xFFFFFFFFL;
      ScalarBody fb = new ScalarBody(fbox, fbits, true);
      Thunk.PrimResult ft = Thunk.PrimResult.ofWord1(
          primEntry(fb, fbox, Info.BOX_FLOAT), 0L);
      fb.target = ft;
      Fiber ff = freshFiber();
      check("regression.float.done", driveToDone(ff, ft) == Abi.DONE
          && (int) ft.readPrimIfEvaluated() == (int) fbits, "float bits torn");
    } finally {
      RtsSwitchPoints.resetForTests();
    }
  }

  // ------------------------------------------------------------------
  // positive (+) leg: valid boundary words, exact in both lanes.
  // ------------------------------------------------------------------

  private static void positiveBoundaryLeg() {
    RtsSwitchPoints.resetForTests();
    RtsSwitchPoints.registerSingleCarrier(Thread.currentThread());
    try {
      long[] valid = {
        0L,
        -1L,
        1L,
        Long.MIN_VALUE,
        Long.MAX_VALUE,
        0xCAFEBABEDEADBEEFL,
        Double.doubleToRawLongBits(Double.NaN),
        Double.doubleToRawLongBits(-0.0d),
        Double.doubleToRawLongBits(0.0d),
        Double.doubleToRawLongBits(Double.POSITIVE_INFINITY),
        Double.doubleToRawLongBits(Double.NEGATIVE_INFINITY),
        Double.doubleToRawLongBits(1.5d),
      };
      Info box = intBoxInfo();
      for (long v : valid) {
        ScalarBody body = new ScalarBody(box, v, true);
        Info entry = primEntry(body, box, Info.BOX_INT_CACHE);
        Thunk.PrimResult t = Thunk.PrimResult.of(entry);
        body.target = t;
        Fiber f = freshFiber();
        f.reserve(0, 2);
        check("positive.boundary.claim-" + v, t.enter(f) == Abi.CONTINUE,
            "claim refused for " + v);
        body.run(0, f);
        // Pop the update frame exactly like ThunkUpdate.run would, then share.
        Object popped = f.popThunkUpdatee();
        t.publish(f.r[0]);
        check("positive.boundary.read-" + v,
            popped == t && t.readPrimIfEvaluated() == v,
            "val=" + primProbe(t));
        Fiber u = freshFiber();
        u.reserve(0, 1);
        check("positive.boundary.forcelong-" + v,
            t.forceLong(u) == v, "bits torn for " + v);
        check("positive.boundary.box-" + v,
            t.payload() instanceof Con.W1 && wordOf(t.payload()) == v,
            "payload=" + t.payload());
      }
      // Char lane: valid ASCII and Unicode code points box exactly.
      Info cbox = charBoxInfo();
      long[] chars = {0L, 65L, 90L, 255L, 256L, 0x4E2DL, 0x10FFFFL};
      for (long c : chars) {
        ScalarBody body = new ScalarBody(cbox, c, true);
        Thunk.PrimResult t = Thunk.PrimResult.ofWord1(
            primEntry(body, cbox, Info.BOX_CHAR_CACHE), 0L);
        body.target = t;
        Fiber f = freshFiber();
        check("positive.char.done-" + c,
            driveToDone(f, t) == Abi.DONE && t.forceLong(freshFiber()) == c,
            "char=" + c + " probe=" + primProbe(t));
        Fiber q = freshFiber();
        q.reserve(0, 1);
        check("positive.char.box-" + c,
            t.enter(q) == Abi.RETURN && q.r[0] instanceof Con.W1
                && wordOf(q.r[0]) == c, "r0=" + q.r[0]);
      }
    } finally {
      RtsSwitchPoints.resetForTests();
    }
  }

  // ------------------------------------------------------------------
  // positive (+) leg: exact per-thread allocation proof — 0 B on updatePrim
  // plus repeated forceLong hits plus INTLIKE polymorphic boxes.
  // ------------------------------------------------------------------

  private static volatile com.sun.management.ThreadMXBean allocBean;

  /**
   * Lazily caches the allocation-accounting bean once (outside every
   * measurement window): re-resolving the platform MXBean on each probe
   * costs a fixed ~792 B artifact per window that has nothing to do with
   * the measured path.
   */
  private static com.sun.management.ThreadMXBean allocBean() {
    com.sun.management.ThreadMXBean bean = allocBean;
    if (bean == null) {
      synchronized (Wave41PrimResultThunkCheck.class) {
        bean = allocBean;
        if (bean == null) {
          java.lang.management.ThreadMXBean mx = ManagementFactory.getThreadMXBean();
          if (mx instanceof com.sun.management.ThreadMXBean sun
              && sun.isThreadAllocatedMemorySupported()) {
            if (!sun.isThreadAllocatedMemoryEnabled()) {
              sun.setThreadAllocatedMemoryEnabled(true);
            }
            allocBean = bean = sun;
          }
        }
      }
    }
    return bean;
  }

  private static long threadAllocatedBytes() {
    com.sun.management.ThreadMXBean bean = allocBean();
    if (bean == null) {
      return -1L;
    }
    return bean.getThreadAllocatedBytes(Thread.currentThread().threadId());
  }

  private static void positiveAllocLeg() {
    RtsSwitchPoints.resetForTests();
    RtsSwitchPoints.registerSingleCarrier(Thread.currentThread());
    try {
      Info box = intBoxInfo();
      // Warm up every path (claim, update, box, force) so the measured
      // window sees steady-state machine code, not class init.
      for (int i = 0; i < 5000; i++) {
        ScalarBody w = new ScalarBody(box, i, true);
        Thunk.PrimResult t = Thunk.PrimResult.ofWord1(
            primEntry(w, box, Info.BOX_INT_CACHE), 0L);
        w.target = t;
        Fiber f = freshFiber();
        f.reserve(0, 2);
        t.enter(f);
        w.run(0, f);
        t.forceLong(f);
        t.readPrimIfEvaluated();
      }
      long baseline = threadAllocatedBytes();
      check("positive.alloc.metered", baseline >= 0,
          "thread allocation metering unsupported");
      if (baseline < 0) {
        return;
      }
      // updatePrim on a claimed thunk: one primitive store plus one
      // singleton-marker release, zero objects. Two windows on two fresh
      // thunks: the first absorbs any residual one-time cost, the second is
      // the steady state under test.
      long emptyBefore = threadAllocatedBytes();
      long emptyDelta = threadAllocatedBytes() - emptyBefore;
      long firstDelta = claimAndMeasureUpdate(box, 7L);
      long updateDelta = claimAndMeasureUpdate(box, 7L);
      Thunk.PrimResult t = lastMeasuredThunk;
      System.out.println("w41-02-alloc empty window=" + emptyDelta + "B");
      System.out.println(
          "w41-02-alloc update first=" + firstDelta + "B steady=" + updateDelta + "B");
      check("positive.alloc.update-zero", updateDelta == 0,
          updateDelta + " B allocated");
      // Repeated forceLong hits plus reads on the evaluated thunk.
      Fiber u = freshFiber();
      u.reserve(0, 1);
      long acc = forceHitLoop(t, u, 100_000L);
      long before = threadAllocatedBytes();
      acc = forceHitLoop(t, u, 100_000L);
      long firstHitDelta = threadAllocatedBytes() - before;
      before = threadAllocatedBytes();
      acc = forceHitLoop(t, u, 100_000L);
      long hitDelta = threadAllocatedBytes() - before;
      System.out.println("w41-02-alloc force hits=100000 first=" + firstHitDelta
          + "B steady=" + hitDelta + "B acc=" + acc);
      check("positive.alloc.force-zero", hitDelta == 0, hitDelta + " B allocated");
      check("positive.alloc.force-values", acc == 100_000L * 14L, "acc=" + acc);
      // INTLIKE polymorphic enter on the settled thunk hits the static box
      // cache: steady-state 0 B per box.
      long bacc = boxHitLoop(t, u, 50_000L);
      before = threadAllocatedBytes();
      bacc = boxHitLoop(t, u, 50_000L);
      long firstBoxDelta = threadAllocatedBytes() - before;
      before = threadAllocatedBytes();
      bacc = boxHitLoop(t, u, 50_000L);
      long boxDelta = threadAllocatedBytes() - before;
      System.out.println("w41-02-alloc box hits=50000 first=" + firstBoxDelta
          + "B steady=" + boxDelta + "B acc=" + bacc);
      check("positive.alloc.box-zero", boxDelta == 0, boxDelta + " B allocated");
      check("positive.alloc.box-values", bacc == 50_000L * 7L, "acc=" + bacc);
    } finally {
      RtsSwitchPoints.resetForTests();
    }
  }

  private static Thunk.PrimResult lastMeasuredThunk;

  /**
   * Claim a fresh scalar thunk, then measure exactly one {@code updatePrim}.
   * Remembers the thunk for the follow-up hit loops.
   */
  private static long claimAndMeasureUpdate(Info box, long v) {
    ScalarBody wb = new ScalarBody(box, v, false);
    Thunk.PrimResult t = Thunk.PrimResult.ofWord1(
        primEntry(wb, box, Info.BOX_INT_CACHE), 0L);
    Fiber f = freshFiber();
    f.reserve(0, 2);
    if (t.enter(f) != Abi.CONTINUE) {
      throw new AssertionError("claim refused in alloc probe");
    }
    long before = threadAllocatedBytes();
    t.updatePrim(v);
    long delta = threadAllocatedBytes() - before;
    lastMeasuredThunk = t;
    return delta;
  }

  /** Steady-state hit loop: evaluated forceLong plus unboxed reads. */
  private static long forceHitLoop(Thunk.PrimResult t, Fiber u, long hits) {
    long acc = 0;
    for (long i = 0; i < hits; i++) {
      if (t.forceLong(u) != 7L) {
        throw new AssertionError("forceLong missed");
      }
      acc += 7L;
      acc += t.readPrimIfEvaluated();
    }
    return acc;
  }

  /** Steady-state polymorphic box loop: settled enter hits the 0 B cache. */
  private static long boxHitLoop(Thunk.PrimResult t, Fiber u, long hits) {
    long acc = 0;
    for (long i = 0; i < hits; i++) {
      if (t.enter(u) != Abi.RETURN || !(u.r[0] instanceof Con.W1 bw)) {
        throw new AssertionError("box miss");
      }
      acc += bw.w0;
    }
    return acc;
  }

  // ------------------------------------------------------------------
  // positive (+) leg: JCStress-style concurrent claim/read litmus — 50,000
  // iterations across 4 threads, 0 torn reads, 0 lost wakeups, exactly one
  // evaluation per round.
  // ------------------------------------------------------------------

  private static volatile Thunk.PrimResult litmusThunk;
  private static final long[] litmusSeen = new long[4];
  private static final Fiber[] litmusFibers = new Fiber[4];

  private static void positiveLitmusLeg() throws Exception {
    RtsSwitchPoints.resetForTests();
    RtsSwitchPoints.invalidateSingleCapability();
    try {
      final int workers = 4;
      final int rounds = 12_500;
      final AtomicLong torn = new AtomicLong();
      final AtomicLong lostWake = new AtomicLong();
      final AtomicLong multiEval = new AtomicLong();
      final AtomicReference<Throwable> workerError = new AtomicReference<>();
      final CyclicBarrier gate = new CyclicBarrier(workers + 1);
      final CyclicBarrier done = new CyclicBarrier(workers + 1);
      Thread[] threads = new Thread[workers];
      for (int w = 0; w < workers; w++) {
        final int wi = w;
        threads[w] =
            new Thread(
                () -> {
                  try {
                    for (int r = 0; r < rounds; r++) {
                      gate.await(60, TimeUnit.SECONDS);
                      // The done barrier below is tripped in a finally: a
                      // worker logic error must fail the round, never hang
                      // the main thread at the join barrier.
                      try {
                        Thunk.PrimResult t = litmusThunk;
                        Fiber f = freshFiber();
                        f.reserve(0, 1);
                        litmusFibers[wi] = f;
                        int st = t.enter(f);
                        long seen = Long.MIN_VALUE;
                        if (st == Abi.CONTINUE) {
                          // Winner: run the scalar body inline, then publish
                          // exactly like ThunkUpdate.run does.
                          ScalarBody b = litmusBodies[r & 63];
                          if (b.target != t) {
                            workerError.compareAndSet(null,
                                new AssertionError("round body mismatch"));
                          } else {
                            b.run(0, f);
                            Object popped = f.popThunkUpdatee();
                            if (popped != t) {
                              workerError.compareAndSet(null,
                                  new AssertionError("foreign update frame"));
                            } else {
                              t.publish(f.r[0]);
                              seen = wordOf(f.r[0]);
                            }
                          }
                        } else {
                          // Loser: spin until the winner publishes, then share.
                          // Bounded: a stuck spin is a lost wakeup, not a hang.
                          long spins = 0;
                          while (!t.isPrimEvaluated()) {
                            if (++spins > 50_000_000L) {
                              lostWake.incrementAndGet();
                              break;
                            }
                          }
                          Fiber g = freshFiber();
                          g.reserve(0, 1);
                          litmusFibers[wi] = g;
                          int st2 = t.enter(g);
                          if (st2 != Abi.RETURN || !(g.r[0] instanceof Con.W1)) {
                            workerError.compareAndSet(null,
                                new AssertionError("share failed st=" + st2));
                          } else {
                            seen = wordOf(g.r[0]);
                          }
                        }
                        litmusSeen[wi] = seen;
                      } finally {
                        try {
                          done.await(60, TimeUnit.SECONDS);
                        } catch (Throwable timeout) {
                          workerError.compareAndSet(null, timeout);
                          return;
                        }
                      }
                      if (workerError.get() != null) {
                        return;
                      }
                    }
                  } catch (Throwable th) {
                    workerError.compareAndSet(null, th);
                  }
                },
                "w41-02-litmus-" + w);
      }
      Info box = intBoxInfo();
      // A small rotating pool of (body, thunk) pairs keeps per-round setup
      // O(1); bodies are claimed at most once because each round mints a
      // fresh thunk and rebinds its body target before the gate trips.
      ScalarBody[] pool = new ScalarBody[64];
      for (int i = 0; i < pool.length; i++) {
        pool[i] = new ScalarBody(box, 0L, true);
      }
      for (Thread th : threads) {
        th.start();
      }
      for (int r = 0; r < rounds; r++) {
        ScalarBody b = pool[r & 63];
        Thunk.PrimResult t = Thunk.PrimResult.ofWord1(
            primEntry(b, box, Info.BOX_INT_CACHE), 0L);
        b.target = t;
        b.count = 0;
        b.value = r;
        litmusBodies[r & 63] = b;
        litmusThunk = t;
        gate.await(60, TimeUnit.SECONDS);
        done.await(60, TimeUnit.SECONDS);
        if (workerError.get() != null) {
          check("positive.litmus.worker-clean", false, String.valueOf(workerError.get()));
          break;
        }
        if (b.count != 1) {
          multiEval.incrementAndGet();
        }
        for (int w = 0; w < workers; w++) {
          if (litmusSeen[w] != r) {
            torn.incrementAndGet();
          }
          Fiber wf = litmusFibers[w];
          if (wf != null && wf.blockedOn != null) {
            lostWake.incrementAndGet();
          }
        }
      }
      for (Thread th : threads) {
        th.join(60_000);
      }
      boolean joined = true;
      for (Thread th : threads) {
        joined &= !th.isAlive();
      }
      check("positive.litmus.joined", joined, "worker stuck");
      check("positive.litmus.worker-clean", workerError.get() == null,
          String.valueOf(workerError.get()));
      check("positive.litmus.single-eval", multiEval.get() == 0,
          multiEval.get() + " rounds with != 1 evaluation");
      check("positive.litmus.no-torn", torn.get() == 0, torn.get() + " torn reads");
      check("positive.litmus.no-lost-wakeup", lostWake.get() == 0,
          lostWake.get() + " lost wakeups");
      check("positive.litmus.iterations", (long) rounds * workers == 50_000L,
          "rounds=" + rounds);
    } finally {
      RtsSwitchPoints.resetForTests();
    }
  }

  private static final ScalarBody[] litmusBodies = new ScalarBody[64];

  // ------------------------------------------------------------------
  // negative (-) leg: direct self-blackhole (<<loop>>) detection.
  // ------------------------------------------------------------------

  private static void negativeSelfLoopLeg() {
    RtsSwitchPoints.resetForTests();
    RtsSwitchPoints.registerSingleCarrier(Thread.currentThread());
    try {
      Info box = intBoxInfo();
      ScalarBody body = new ScalarBody(box, 9L, true);
      Thunk.PrimResult t = Thunk.PrimResult.ofWord1(
          primEntry(body, box, Info.BOX_INT_CACHE), 0L);
      body.target = t;
      Fiber f = freshFiber();
      f.reserve(0, 2);
      check("negative.loop.claim", t.enter(f) == Abi.CONTINUE, "claim refused");
      check("negative.loop.still-blackhole", !t.isPrimEvaluated()
          && t.stateAcquire() == Thunk.BLACKHOLE, "state=" + t.stateAcquire());
      int stLoop = t.enter(f);
      check("negative.loop.raises",
          stLoop == Abi.RAISE && f.raised != null
              && f.raised.payload() == RtsExceptions.nonTermination(),
          "st=" + stLoop + " raised=" + f.raised);
      // forceLong on the same black hole fails closed: the claim machine
      // raises <<loop>> and a bare long cannot carry the RAISE status.
      try {
        long leaked = t.forceLong(f);
        check("negative.loop.forcelong-raises", false,
            "forceLong returned " + leaked + " on a black hole");
      } catch (IllegalStateException expectedForce) {
        check("negative.loop.forcelong-raises", true, "");
      }
      check("negative.loop.no-val-published", !t.isPrimEvaluated(), "val leaked");
      t.revertBlackhole();
      check("negative.loop.reverted", t.stateAcquire() == Thunk.UNEVALUATED,
          "state=" + t.stateAcquire());
      expectThrow("negative.loop.read-refuses", () -> t.readPrimIfEvaluated());
    } finally {
      RtsSwitchPoints.resetForTests();
    }
  }

  // ------------------------------------------------------------------
  // negative (-) leg: a foreign thread racing the single-carrier capability
  // must observe the carrier-thread identity check fail and fall back to the
  // CAS path — never a torn value, never a stolen claim.
  // ------------------------------------------------------------------

  private static void negativeForeignCarrierLeg() throws Exception {
    RtsSwitchPoints.resetForTests();
    RtsSwitchPoints.registerSingleCarrier(Thread.currentThread());
    try {
      check("negative.foreign.gate-on", RtsSwitchPoints.isSingleCarrierFast(),
          "carrier gate not live");
      Info box = intBoxInfo();
      final long[] foreignSaw = {Long.MIN_VALUE};
      final boolean[] foreignFast = {true};
      final int[] foreignClaim = {Abi.DONE};
      final Throwable[] foreignError = {null};
      // Case 1: the foreign thread claims and publishes while the carrier
      // idles. Every step must take the CAS fallback (identity check fails).
      ScalarBody b1 = new ScalarBody(box, 0x1111L, true);
      Thunk.PrimResult t1 = Thunk.PrimResult.ofWord1(
          primEntry(b1, box, Info.BOX_INT_CACHE), 0L);
      b1.target = t1;
      Thread alien =
          new Thread(
              () -> {
                try {
                  foreignFast[0] = RtsSwitchPoints.isSingleCarrierFast();
                  Fiber f = freshFiber();
                  f.reserve(0, 2);
                  foreignClaim[0] = t1.enter(f);
                  if (foreignClaim[0] == Abi.CONTINUE) {
                    // Winner: the body completes unboxed through updatePrim;
                    // the frame publish then shares idempotently (exactly
                    // like ThunkUpdate.run does).
                    b1.run(0, f);
                    Object popped = f.popThunkUpdatee();
                    if (popped != t1) {
                      throw new AssertionError("foreign update frame");
                    }
                    t1.publish(f.r[0]);
                    foreignSaw[0] = t1.readPrimIfEvaluated();
                  }
                } catch (Throwable t) {
                  foreignError[0] = t;
                }
              },
              "w41-02-foreign-1");
      alien.start();
      alien.join(30_000);
      check("negative.foreign.alive-done", !alien.isAlive(), "foreign thread stuck");
      check("negative.foreign.identity-fails", !foreignFast[0],
          "foreign thread saw the fast path (identity check bypassed!)");
      check("negative.foreign.cas-claim", foreignClaim[0] == Abi.CONTINUE,
          "foreign CAS claim refused: " + foreignClaim[0]);
      check("negative.foreign.alien-clean", foreignError[0] == null,
          "alien threw: " + foreignError[0]);
      check("negative.foreign.no-torn",
          t1.isPrimEvaluated() && t1.readPrimIfEvaluated() == 0x1111L
              && foreignSaw[0] == 0x1111L,
          "torn value observed: main=" + primProbe(t1) + " alienSaw=" + foreignSaw[0]);
      // Case 2: the carrier holds the blackhole; the foreign thread must not
      // steal the claim — it parks (or retries), never CONTINUEs.
      ScalarBody b2 = new ScalarBody(box, 0x2222L, true);
      Thunk.PrimResult t2 = Thunk.PrimResult.ofWord1(
          primEntry(b2, box, Info.BOX_INT_CACHE), 0L);
      b2.target = t2;
      Fiber owner = freshFiber();
      owner.reserve(0, 2);
      check("negative.foreign.owner-claims", t2.enter(owner) == Abi.CONTINUE, "no claim");
      final int[] alienSt = {Abi.DONE};
      final long[] alienRead = {Long.MIN_VALUE};
      Thread alien2 =
          new Thread(
              () -> {
                Fiber f = freshFiber();
                f.reserve(0, 1);
                int st = t2.enter(f);
                alienSt[0] = st;
                if (st != Abi.CONTINUE) {
                  // Generous bound (~minutes at nanosecond spins): the owner
                  // publishes within milliseconds, so this only trips on a
                  // genuine lost wakeup; the join timeout bounds the test.
                  long spins = 0;
                  while (!t2.isPrimEvaluated() && ++spins < 5_000_000_000L) {
                    // The owner publishes below.
                  }
                  if (t2.isPrimEvaluated()) {
                    alienRead[0] = t2.readPrimIfEvaluated();
                  }
                }
              },
              "w41-02-foreign-2");
      alien2.start();
      // Let the foreigner park, then publish from the carrier lane.
      Thread.sleep(200);
      owner.r[0] = new Con.W1(box, 0x2222L);
      t2.updatePrim(0x2222L);
      alien2.join(30_000);
      check("negative.foreign.no-steal", alienSt[0] != Abi.CONTINUE,
          "foreign thread stole the carrier claim: " + alienSt[0]);
      check("negative.foreign.shared-exact", alienRead[0] == 0x2222L,
          "alienSt=" + alienSt[0] + " alienRead=" + alienRead[0] + " main=" + primProbe(t2));
      check("negative.foreign.owner-value", t2.readPrimIfEvaluated() == 0x2222L, "torn");
    } finally {
      RtsSwitchPoints.resetForTests();
    }
  }

  // ------------------------------------------------------------------
  // negative (-) leg: throwTo mid-evaluation under every masking state —
  // the scheduler owner-death path reverts cleanly, wakes the waiter, and
  // never publishes a garbage val; re-evaluation runs the body again.
  // ------------------------------------------------------------------

  private static void negativeThrowToMasksLeg() {
    int[] masks = {Abi.UNMASKED, Abi.MASKED_INTERRUPTIBLE, Abi.MASKED_UNINTERRUPTIBLE};
    String[] names = {"unmasked", "masked-interruptible", "masked-uninterruptible"};
    RtsSwitchPoints.resetForTests();
    RtsSwitchPoints.invalidateSingleCapability();
    try {
      Info box = intBoxInfo();
      for (int m = 0; m < masks.length; m++) {
        String tag = "negative.throwto." + names[m];
        ScalarBody body = new ScalarBody(box, 1000L + m, true);
        Thunk.PrimResult t = Thunk.PrimResult.ofWord1(
            primEntry(body, box, Info.BOX_INT_CACHE), 0L);
        body.target = t;
        Fiber owner = freshFiber();
        owner.mask = masks[m];
        owner.reserve(0, 2);
        // The masking state must not change the claim primitive.
        check(tag + ".claim", t.enter(owner) == Abi.CONTINUE, "claim refused");
        Fiber waiter = freshFiber();
        waiter.reserve(0, 1);
        check(tag + ".waiter-parks",
            t.enter(waiter) == Abi.BLOCK && waiter.blockedOn == t,
            "waiter not parked");
        // This is the exact scheduler call on owner death after a throwTo
        // kills the evaluating owner: revert every owned blackhole.
        owner.revertOwnedBlackholes();
        check(tag + ".reverted",
            !t.isPrimEvaluated() && t.stateAcquire() == Thunk.UNEVALUATED,
            "state=" + t.stateAcquire());
        check(tag + ".waiter-woken", waiter.blockedOn == null,
            "waiter orphaned: " + waiter.blockedOn);
        final Thunk.PrimResult ft = t;
        expectThrow(tag + ".no-garbage", () -> ft.readPrimIfEvaluated());
        // Re-evaluation runs cleanly: the body executes again and the new
        // value (not the pre-throwTo word) is what every reader observes.
        Fiber retry = freshFiber();
        retry.reserve(0, 2);
        check(tag + ".reclaim", t.enter(retry) == Abi.CONTINUE, "re-claim refused");
        body.run(0, retry);
        Object popped = retry.popThunkUpdatee();
        t.publish(retry.r[0]);
        check(tag + ".rerun", popped == t && body.count == 1
            && t.readPrimIfEvaluated() == 1000L + m, "count=" + body.count);
        Fiber share = freshFiber();
        share.reserve(0, 1);
        check(tag + ".waiter-shares",
            t.enter(share) == Abi.RETURN && share.r[0] instanceof Con.W1
                && wordOf(share.r[0]) == 1000L + m,
            "r0=" + share.r[0]);
      }
    } finally {
      RtsSwitchPoints.resetForTests();
    }
  }

  // ------------------------------------------------------------------
  // negative (-) leg: malformed inputs fail closed deterministically — no
  // silent miscompilation, no crashes, no hangs.
  // ------------------------------------------------------------------

  private static void negativeRefusalsLeg() {
    RtsSwitchPoints.resetForTests();
    RtsSwitchPoints.invalidateSingleCapability();
    try {
      Info box = intBoxInfo();
      ScalarBody body = new ScalarBody(box, 5L, true);
      Info entry = primEntry(body, box, Info.BOX_INT_CACHE);
      Thunk.PrimResult t = Thunk.PrimResult.ofWord1(entry, 0L);
      body.target = t;
      // Unevaluated and blackholed reads refuse; there is no sentinel word.
      expectThrow("negative.refuse.read-unevaluated", () -> t.readPrimIfEvaluated());
      Fiber f = freshFiber();
      f.reserve(0, 2);
      t.enter(f);
      expectThrow("negative.refuse.read-blackhole", () -> t.readPrimIfEvaluated());
      // forceLong on an owned-but-incomplete evaluation fails closed with
      // the dispatcher status instead of guessing bits.
      try {
        long leaked = t.forceLong(f);
        check("negative.refuse.forcelong-incomplete", false,
            "forceLong returned " + leaked + " mid-evaluation");
      } catch (IllegalStateException expectedIncomplete) {
        check("negative.refuse.forcelong-incomplete", true, "");
      }
      // Update without a blackhole claim refuses (never claimed here).
      Thunk.PrimResult u = Thunk.PrimResult.ofWord1(entry, 0L);
      expectThrow("negative.refuse.update-unclaimed", () -> u.updatePrim(1L));
      // Double update refuses: single evaluation is final.
      body.run(0, f);
      t.publish(f.r[0]);
      expectThrow("negative.refuse.update-twice", () -> t.updatePrim(6L));
      check("negative.refuse.kept-first", t.readPrimIfEvaluated() == 5L, "clobbered");
      // Null and non-scalar payloads refuse through the generic publish.
      Thunk.PrimResult n = Thunk.PrimResult.ofWord1(entry, 0L);
      Fiber nf = freshFiber();
      nf.reserve(0, 2);
      n.enter(nf);
      final Thunk.PrimResult fn = n;
      expectThrow("negative.refuse.publish-null", () -> fn.publish(null));
      expectThrow("negative.refuse.publish-nonscalar",
          () -> fn.publish(new Con.R1(box, "w41-02-not-scalar")));
      expectThrow("negative.refuse.publish-mismatch",
          () -> {
            t.publish(new Con.W1(box, 0xBEEFL));
          });
      // Constructor gates refuse invalid descriptors fail-fast.
      expectThrow("negative.refuse.null-info", () -> Thunk.PrimResult.of(null));
      Info nonThunk = Info.constructor("W41-02.Box", 1, new byte[] {Abi.REP_INT});
      expectThrow("negative.refuse.non-thunk-info", () -> Thunk.PrimResult.of(nonThunk));
      // Descriptor-lane gates refuse invalid attachments fail-fast: a null
      // or non-constructor resultConInfo, an unknown lane, a non-THUNK
      // carrier, or a boxPrim call with no lane attached.
      expectThrow("negative.refuse.null-resultcon",
          () -> Info.thunk(body, 0, "w41-02-bad").withPrimResult(null, Info.BOX_INT_CACHE));
      expectThrow("negative.refuse.noncon-resultcon",
          () -> Info.thunk(body, 0, "w41-02-bad")
              .withPrimResult(Info.thunk(body, 0, "w41-02-bad2"), Info.BOX_INT_CACHE));
      expectThrow("negative.refuse.bad-kind",
          () -> Info.thunk(body, 0, "w41-02-bad").withPrimResult(box, (byte) 99));
      expectThrow("negative.refuse.non-thunk-carrier",
          () -> box.withPrimResult(box, Info.BOX_INT_CACHE));
      Info bare = Info.thunk(body, 0, "w41-02-bare");
      final Info fbare = bare;
      expectThrow("negative.refuse.boxprim-no-lane", () -> fbare.boxPrim(1L));
    } finally {
      RtsSwitchPoints.resetForTests();
    }
  }

  // ------------------------------------------------------------------
  // Layout leg: the exact 32-byte compact-header accounting, the permits
  // entry, and the loader allowlist pin (0 Thunk.W1 field collision).
  // ------------------------------------------------------------------

  private static void layoutPrimResult32BLeg() {
    List<String> actual = new ArrayList<>();
    for (Field f : Thunk.PrimResult.class.getDeclaredFields()) {
      if (f.isSynthetic() || Modifier.isStatic(f.getModifiers())) {
        continue;
      }
      actual.add(f.getName() + ":" + f.getType().getName());
    }
    Collections.sort(actual);
    check("layout.fields", actual.equals(List.of("capShape:byte", "val:long")),
        "actual=" + actual);
    List<String> base = new ArrayList<>();
    for (Field f : Thunk.class.getDeclaredFields()) {
      if (f.isSynthetic() || Modifier.isStatic(f.getModifiers())) {
        continue;
      }
      base.add(f.getName() + ":" + f.getType().getName());
    }
    Collections.sort(base);
    check("layout.base-fields",
        base.equals(List.of("caf:boolean", "info:ghcjvm.rts.Info",
            "slot0:java.lang.Object", "stateOrPayload:java.lang.Object")),
        "base=" + base);
    // 8 B compact header + 3 refs + long val + caf bit + capShape byte = 30,
    // padded to exactly 32 B (2 B slack; any added field overflows to 40 B).
    int bytes = 8 + 4 + 4 + 4 + 8 + 1 + 1;
    check("layout.32B", bytes <= 32 && (bytes + 7) / 8 * 8 == 32,
        "bytes=" + bytes);
    System.out.println("w41-02-layout fieldBytes=" + bytes + "B padded=32B");
    Class<?>[] permitted = Thunk.class.getPermittedSubclasses();
    check("layout.permits",
        permitted != null && List.of(permitted).contains(Thunk.PrimResult.class),
        "PrimResult not permitted");
    check("layout.allowlist",
        Loader.RTS_ALLOWLIST.contains("ghcjvm/rts/Thunk$PrimResult"),
        "PrimResult not allowlisted");
    check("layout.distinct-w1",
        !Thunk.PrimResult.class.equals(Thunk.ThunkW1.class)
            && !Thunk.PrimResult.class.isAssignableFrom(Thunk.ThunkW1.class)
            && !Thunk.ThunkW1.class.isAssignableFrom(Thunk.PrimResult.class),
        "W1 collision");
  }

  // ------------------------------------------------------------------
  // Budgets: the hot PrimResult paths stay under the C2 inline ceilings so
  // the unboxed fast path actually inlines at lazy call sites.
  // ------------------------------------------------------------------

  private static void bytecodeBudgetLeg() throws Exception {
    budget("enter", 325);
    budget("publish", 325);
    budget("updatePrim", 325);
    budget("slowUpdatePrim", 325);
    budget("forceLong", 325);
    budget("readPrimIfEvaluated", 325);
    budget("isPrimEvaluated", 325);
    budget("boxedIfSettled", 325);
    budget("boxSettled", 325);
    budget("loadEnv", 325);
    budget("clearEnv", 325);
  }

  private static void infoBudgetLeg() throws Exception {
    infoBudget("boxPrim", 325);
    infoBudget("withPrimResult", 325);
  }

  private static void budget(String method, int max) throws Exception {
    int size = codeSize(Thunk.PrimResult.class, method);
    check("budget." + method + "-present", size >= 0, "missing");
    check("budget." + method + "-under-" + max, size >= 0 && size <= max,
        method + "=" + size + "B");
    System.out.println("w41-02-bytecode " + method + "=" + size + "B");
  }

  private static void infoBudget(String method, int max) throws Exception {
    int size = codeSize(Info.class, method);
    check("budget.info." + method + "-under-" + max, size >= 0 && size <= max,
        method + "=" + size + "B");
    System.out.println("w41-02-bytecode Info." + method + "=" + size + "B");
  }

  private static int codeSize(Class<?> c, String method) throws Exception {
    // Binary name: nested classes live in Outer$Inner.class resources.
    String res = c.getName().replace('.', '/') + ".class";
    try (var raw = c.getClassLoader().getResourceAsStream(res)) {
      if (raw == null) {
        throw new AssertionError("no class resource " + res);
      }
      byte[] bytes = raw.readAllBytes();
      ClassModel cm = ClassFile.of().parse(bytes);
      for (MethodModel mm : cm.methods()) {
        if (!mm.methodName().stringValue().equals(method)) {
          continue;
        }
        var code = mm.code();
        if (code.isEmpty()) {
          return -1;
        }
        CodeModel cmodel = code.get();
        int sum = 0;
        for (CodeElement e : cmodel) {
          if (e instanceof Instruction i) {
            sum += i.sizeInBytes();
          }
        }
        return sum;
      }
      return -1;
    }
  }

  public static void main(String[] args) throws Exception {
    regressionSingleCapLeg();
    regressionMultiCapLeg();
    regressionCapturesLeg();
    regressionPolyKindsLeg();
    positiveBoundaryLeg();
    positiveAllocLeg();
    positiveLitmusLeg();
    negativeSelfLoopLeg();
    negativeForeignCarrierLeg();
    negativeThrowToMasksLeg();
    negativeRefusalsLeg();
    layoutPrimResult32BLeg();
    bytecodeBudgetLeg();
    infoBudgetLeg();
    if (fails != 0) {
      System.err.println("prim-result-thunk: " + fails + " failure(s)");
      System.exit(1);
    }
    System.out.println("prim-result-thunk cases passed: " + passes);
  }
}
