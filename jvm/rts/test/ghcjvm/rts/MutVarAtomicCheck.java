// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.List;

/**
 * W2-ATOMIC-HELPER checks for {@link MutVar#modify2} / {@link MutVar#modify} and the nested
 * {@code AtomicApply} / {@code AtomicSelectEnter} / {@code AtomicSelectCont} bodies.
 *
 * <p>Harness boundary (by design, not a gap): the install calls themselves are plain Java calls
 * with no {@link Fiber} — allocate/install only per the frozen seam. Every force/evaluation runs
 * through {@link Dispatcher} on a bare fiber under a {@link Stop} frame (the existing bare-fiber
 * seam). Checked fibers ({@code checking=true}) prove live extent, including the selector
 * continuation's {@code r[1+]} clearing at the UPDATE boundary. Thunk-function applications and
 * under-saturated applications also run on checked fibers to enforce the reference live extent.
 */
public final class MutVarAtomicCheck {
  private MutVarAtomicCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();
  private static int passed;

  private static final Info IHASH = Info.constructor("I#", 1, new byte[] {Abi.REP_INT});
  private static final Info PAIR = Info.constructor("(,)", 1, new byte[] {Abi.REP_REF, Abi.REP_REF});
  private static final Info SOLO = Info.constructor("Solo", 1, new byte[] {Abi.REP_REF});
  private static final Info REC =
      Info.constructor("Rec", 1, new byte[] {Abi.REP_REF, Abi.REP_INT, Abi.REP_REF});

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (ok) {
      passed++;
    } else {
      FAILURES.add(name);
    }
  }

  public static void main(String[] args) {
    modify2InstallShape();
    raisingNeverForcedByInstall();
    applyRaisePropagatesAndShares();
    thunkFunctionToPapUndersaturates();
    functionPapUndersaturates();
    selectorFieldPair();
    selectorFieldSolo();
    selectorFieldConN();
    modifyInstallsZItself();
    secondModify2IgnoresOld();
    if (!FAILURES.isEmpty()) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
    System.out.println("mutvar-atomic-cases " + passed);
  }

  private static Fiber bareFiber(boolean checking) {
    return new Fiber(Abi.DEFAULT_FUEL, 64, checking);
  }

  private static Con iHash(long v) {
    return new Con.W1(IHASH, v);
  }

  // ---------------------------------------------------------- install-shape cases

  private static void modify2InstallShape() {
    Con ten = iHash(10);
    MutVar mv = new MutVar(ten);
    Pap fn = Pap.ofFunction(new PairFn().entry());
    Object[] res = MutVar.modify2(mv, fn);
    check("modify2: result is a fresh 2-slot scratch array",
        res != null && res.length == 2, "res=" + java.util.Arrays.toString(res));
    check("modify2: raw old returned by identity", res[0] == ten, "old=" + res[0]);
    boolean zShape = res[1] instanceof Thunk z
        && z.info == MutVar.AtomicApply.APP_INFO
        && z.info.kind == Abi.THUNK
        && z.info.refArgs == 2
        && z.refs().length == 2
        && z.refs()[0] == fn
        && z.refs()[1] == ten
        && z.stateAcquire() == Thunk.UNEVALUATED;
    check("modify2: z is an unevaluated APP thunk capturing [function, old]", zShape,
        "z=" + res[1]);
    Object installed = mv.read();
    boolean yShape = installed instanceof Thunk y
        && y.info == MutVar.AtomicSelectEnter.SEL_INFO
        && y.info.kind == Abi.THUNK
        && y.info.refArgs == 1
        && y.refs().length == 1
        && y.refs()[0] == res[1]
        && y.stateAcquire() == Thunk.UNEVALUATED;
    check("modify2: CAS installs an unevaluated selector over the SAME z object", yShape,
        "installed=" + installed);
    Info cont = MutVar.AtomicSelectCont.SEL_CONT;
    check("modify2: selector continuation is a zero-payload return point",
        cont.kind == Abi.RETURN_POINT && cont.refArgs == 1 && cont.refSlots == 0
            && cont.wordSlots == 0,
        "cont=" + cont.name + " kind=" + cont.kind + " refArgs=" + cont.refArgs);
  }

  private static void raisingNeverForcedByInstall() {
    Con ten = iHash(10);
    MutVar mv = new MutVar(ten);
    CountingRaiser body = new CountingRaiser();
    Thunk fn = new Thunk(body.entry());
    Object[] res = MutVar.modify2(mv, fn);
    check("raising: install runs no user code",
        body.count == 0 && fn.stateAcquire() == Thunk.UNEVALUATED
            && ((Thunk) res[1]).stateAcquire() == Thunk.UNEVALUATED
            && ((Thunk) mv.read()).stateAcquire() == Thunk.UNEVALUATED,
        "count=" + body.count);
    // Prove the thunk is live and the counter works: force it directly (checked).
    Fiber f = bareFiber(true);
    f.pushInfo(Stop.frame(0, 0));
    RecordingHandler h = new RecordingHandler();
    if (!CatchFrame.push(f, h.self(), Abi.UNMASKED)) {
      check("raising: catch push", false, "reserve failed");
      return;
    }
    f.next = new EnterThunk(fn).entry();
    int st = Dispatcher.run(f);
    check("raising: direct force raises the payload once",
        st == Abi.DONE && body.count == 1 && h.got == body.firstPayload,
        "st=" + st + " count=" + body.count + " fault=" + f.faultMessage());
  }

  private static void applyRaisePropagatesAndShares() {
    // Checked fibers prove the apply path clears the consumed function and old references.
    Con ten = iHash(10);
    MutVar mv = new MutVar(ten);
    CountingRaiser body = new CountingRaiser();
    Thunk fn = new Thunk(body.entry());
    Object[] res = MutVar.modify2(mv, fn);
    Thunk z = (Thunk) res[1];
    Thunk y = (Thunk) mv.read();
    Fiber f = bareFiber(true);
    f.pushInfo(Stop.frame(0, 0));
    RecordingHandler h = new RecordingHandler();
    if (!CatchFrame.push(f, h.self(), Abi.UNMASKED)) {
      check("raise-share: catch push", false, "reserve failed");
      return;
    }
    f.next = new EnterThunk(z).entry();
    int st = Dispatcher.run(f);
    check("raise-share: forcing z raises through the apply path",
        st == Abi.DONE && body.count == 1 && h.got == body.firstPayload
            && z.stateAcquire() == Thunk.INDIRECTION,
        "st=" + st + " count=" + body.count + " zstate=" + z.stateAcquire()
            + " fault=" + f.faultMessage());
    Fiber g = bareFiber(true);
    g.pushInfo(Stop.frame(0, 0));
    RecordingHandler h2 = new RecordingHandler();
    if (!CatchFrame.push(g, h2.self(), Abi.UNMASKED)) {
      check("raise-share: second catch push", false, "reserve failed");
      return;
    }
    g.next = new EnterThunk(y).entry();
    int st2 = Dispatcher.run(g);
    check("raise-share: forcing the selector re-raises the SAME payload without re-running",
        st2 == Abi.DONE && body.count == 1 && h2.got == body.firstPayload
            && y.stateAcquire() == Thunk.INDIRECTION,
        "st=" + st2 + " count=" + body.count + " ystate=" + y.stateAcquire()
            + " fault=" + g.faultMessage());
  }

  private static void thunkFunctionToPapUndersaturates() {
    Con ten = iHash(10);
    MutVar mv = new MutVar(ten);
    Thunk fn = new Thunk(new FunctionReturningPap().entry());
    Object[] res = MutVar.modify(mv, fn);
    Thunk z = (Thunk) res[1];
    Fiber f = forceChecked(z);
    if (f == null) {
      return;
    }
    // W13-fix: undersaturation legs assert through the lane seams
    // (wordCount/refCount/refAt), not the array-backed sharing accessors:
    // flat-preserving adopt (Wave 26A) keeps lane-only extensions in flat
    // shapes whose arrayWordsOrNull/arrayRefsOrNull are the shared EMPTY
    // singletons by contract. Same verification power (arity 1, zero words,
    // exactly one captured ref identical to old) under flat and array-backed
    // shapes alike.
    check("thunk-function: forcing to a 2-argument PAP then applying old returns a 1-argument PAP",
        f.r[0] instanceof Pap p && p.arityLeft == 1 && p.wordCount() == 0
            && p.refCount() == 1 && p.refAt(0) == ten,
        "r0=" + f.r[0]);
    check("thunk-function: the target thunk was evaluated once",
        fn.stateAcquire() == Thunk.INDIRECTION,
        "fnstate=" + fn.stateAcquire());
  }

  private static void functionPapUndersaturates() {
    Con ten = iHash(10);
    MutVar mv = new MutVar(ten);
    Pap fn = Pap.ofFunction(new TwoArgFn().entry());
    Object[] res = MutVar.modify(mv, fn);
    Fiber f = forceChecked(res[1]);
    if (f == null) {
      return;
    }
    check("function-value: _# application returns an under-saturated PAP",
        f.r[0] instanceof Pap p && p.arityLeft == 1 && p.wordCount() == 0
            && p.refCount() == 1 && p.refAt(0) == ten,
        "r0=" + f.r[0]);
  }

  // ---------------------------------------------------------- selector cases

  /** Force {@code target} on a checked fiber; exactly one ref result is expected. */
  private static Fiber forceChecked(Object target) {
    Fiber f = bareFiber(true);
    f.pushInfo(Stop.frame(0, 1));
    f.next = new EnterThunk((Thunk) target).entry();
    int st = Dispatcher.run(f);
    if (st != Abi.DONE) {
      check("force-checked: dispatch", false,
          "st=" + st + " fault=" + f.faultMessage() + " target=" + target);
      return null;
    }
    return f;
  }

  private static void selectorFieldPair() {
    Con ten = iHash(10);
    MutVar mv = new MutVar(ten);
    Pap fn = Pap.ofFunction(new PairFn().entry());
    Object[] res = MutVar.modify2(mv, fn);
    Thunk z = (Thunk) res[1];
    Thunk y = (Thunk) mv.read();
    Fiber f = forceChecked(y);
    if (f == null) {
      return;
    }
    boolean fieldOk = f.r[0] instanceof Con.W1 w && w.w0 == 11;
    check("selector/R2: cell forces to field 0 (I# 11)", fieldOk, "r0=" + f.r[0]);
    check("selector/R2: selector published the entered field",
        y.stateAcquire() == Thunk.INDIRECTION && y.payload() == f.r[0],
        "ystate=" + y.stateAcquire());
    boolean recordOk = z.stateAcquire() == Thunk.INDIRECTION
        && z.payload() instanceof Con.R2 p
        && p.r0 == f.r[0];
    check("selector/R2: shared z published the whole pair record", recordOk,
        "zstate=" + z.stateAcquire() + " payload=" + z.payload());
  }

  private static void selectorFieldSolo() {
    Con ten = iHash(10);
    MutVar mv = new MutVar(ten);
    Pap fn = Pap.ofFunction(new SoloFn().entry());
    Object[] res = MutVar.modify2(mv, fn);
    Thunk y = (Thunk) mv.read();
    Fiber f = forceChecked(y);
    if (f == null) {
      return;
    }
    boolean fieldOk = f.r[0] instanceof Con.W1 w && w.w0 == 11;
    check("selector/R1: cell forces to field 0 (I# 11)", fieldOk, "r0=" + f.r[0]);
    // INV-HEAP-002: evaluation publishes the field and releases the
    // selector's captured environment (the pre-evaluation capture identity
    // stays pinned by modify2InstallShape on the unevaluated thunk).
    check("selector/R1: evaluated selector releases its captured environment",
        ((Thunk) mv.read()).refs().length == 0,
        "refs=" + java.util.Arrays.toString(((Thunk) mv.read()).refs()));
  }

  private static void selectorFieldConN() {
    Con ten = iHash(10);
    Con marker = iHash(42);
    MutVar mv = new MutVar(ten);
    Pap fn = Pap.ofFunction(new RecFn(marker).entry());
    Object[] res = MutVar.modify2(mv, fn);
    Thunk z = (Thunk) res[1];
    Thunk y = (Thunk) mv.read();
    Fiber f = forceChecked(y);
    if (f == null) {
      return;
    }
    boolean fieldOk = f.r[0] instanceof Con.W1 w && w.w0 == 11;
    check("selector/ConN: 3-field record forces to field 0 (I# 11)", fieldOk, "r0=" + f.r[0]);
    boolean restOk = z.payload() instanceof Con.ConN n && n.w(0) == 5L && n.r(1) == marker;
    check("selector/ConN: later word/ref fields intact on the shared record", restOk,
        "payload=" + z.payload());
  }

  // ---------------------------------------------------------- modify + retry cases

  private static void modifyInstallsZItself() {
    Con ten = iHash(10);
    MutVar mv = new MutVar(ten);
    Pap fn = Pap.ofFunction(new IncFn().entry());
    Object[] res = MutVar.modify(mv, fn);
    check("modify_: raw old returned by identity", res[0] == ten, "old=" + res[0]);
    check("modify_: installs z itself, not a selector",
        mv.read() == res[1]
            && res[1] instanceof Thunk z
            && z.info == MutVar.AtomicApply.APP_INFO
            && z.stateAcquire() == Thunk.UNEVALUATED,
        "installed=" + mv.read());
    Fiber f = forceChecked(mv.read());
    if (f == null) {
      return;
    }
    boolean valOk = f.r[0] instanceof Con.W1 w && w.w0 == 11;
    check("modify_: forcing z applies the function (I# 11)", valOk, "r0=" + f.r[0]);
  }

  private static void secondModify2IgnoresOld() {
    MutVar mv = new MutVar(iHash(10));
    CountingRaiser body = new CountingRaiser();
    Thunk f1 = new Thunk(body.entry());
    MutVar.modify2(mv, f1);
    Object y1 = mv.read();
    Pap f2 = Pap.ofFunction(new ConstPairFn().entry());
    Object[] res2 = MutVar.modify2(mv, f2);
    check("second-modify2: old is the raw installed selector, unforced",
        res2[0] == y1 && body.count == 0, "old=" + res2[0] + " count=" + body.count);
    check("second-modify2: new z captures the unforced old selector",
        res2[1] instanceof Thunk z2 && z2.refs()[1] == y1, "z2=" + res2[1]);
    Fiber f = forceChecked(mv.read());
    if (f == null) {
      return;
    }
    boolean valOk = f.r[0] instanceof Con.W1 w && w.w0 == 7;
    check("second-modify2: constant update wins (I# 7)", valOk, "r0=" + f.r[0]);
    check("second-modify2: first update's function never executed", body.count == 0,
        "count=" + body.count);
  }

  // ---------------------------------------------------------- harness bodies

  private static final class EnterThunk extends Code {
    private final Thunk thunk;
    private final Info self;

    EnterThunk(Thunk thunk) {
      this.thunk = thunk;
      this.self = Info.block(this, 0, Abi.FUNCTION, "enter-thunk", 0, 0, 0, 0);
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

  private static final class RecordingHandler extends Code {
    private final Info self = Info.block(this, 0, Abi.FUNCTION, "rec-handler", 0, 1, 0, 0);
    Object got;

    Info self() {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      got = f.r[0];
      return Abi.DONE;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  private static final class CountingRaiser extends Code {
    private final Info self = Info.thunk(this, 0, "counting-raiser");
    int count;
    Object firstPayload;

    Info entry() {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      count++;
      Object payload = new Object();
      if (firstPayload == null) {
        firstPayload = payload;
      }
      return f.raise(new HsException(HsException.USER, payload));
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  private static final class FunctionReturningPap extends Code {
    private final Info self = Info.thunk(this, 0, "function-returning-pap");
    private final Pap result = Pap.ofFunction(new TwoArgFn().entry());

    Info entry() {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      f.r[0] = result;
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  private static final class TwoArgFn extends Code {
    private final Info self = Info.blockWithFormal(this, 0, Abi.FUNCTION, "two-arg-fn", 0, 2, 2, 0, 0);

    Info entry() {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      return f.fault("two-argument function should remain under-saturated");
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  /** One-argument function value body shared by the record tests. Reads I# old. */
  private abstract static class Fn1 extends Code {
    private final Info self;

    Fn1(String name) {
      this.self = Info.blockWithFormal(this, 0, Abi.FUNCTION, name, 0, 1, 1, 0, 0);
    }

    Info entry() {
      return self;
    }

    abstract Object apply(long old);

    @Override
    public int run(int label, Fiber f) {
      if (!(f.r[0] instanceof Con.W1 w)) {
        return f.fault("atomic-check function expects I# old, got " + f.r[0]);
      }
      f.r[0] = apply(w.w0);
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  private static final class PairFn extends Fn1 {
    PairFn() {
      super("pair-fn");
    }

    @Override
    Object apply(long old) {
      return new Con.R2(PAIR, new Con.W1(IHASH, old + 1), new Con.W1(IHASH, 99));
    }
  }

  private static final class SoloFn extends Fn1 {
    SoloFn() {
      super("solo-fn");
    }

    @Override
    Object apply(long old) {
      return new Con.R1(SOLO, new Con.W1(IHASH, old + 1));
    }
  }

  private static final class RecFn extends Fn1 {
    private final Con marker;

    RecFn(Con marker) {
      super("rec-fn");
      this.marker = marker;
    }

    @Override
    Object apply(long old) {
      return new Con.ConN(REC, new long[] {5L}, new Object[] {new Con.W1(IHASH, old + 1), marker});
    }
  }

  private static final class IncFn extends Fn1 {
    IncFn() {
      super("inc-fn");
    }

    @Override
    Object apply(long old) {
      return new Con.W1(IHASH, old + 1);
    }
  }

  private static final class ConstPairFn extends Code {
    private final Info self = Info.blockWithFormal(this, 0, Abi.FUNCTION, "const-pair-fn", 0, 1, 1, 0, 0);

    Info entry() {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      // Ignores r[0] (the old value) by construction: never entered, never forced.
      f.r[0] = new Con.R2(PAIR, new Con.W1(IHASH, 7), new Con.W1(IHASH, 8));
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }
}
