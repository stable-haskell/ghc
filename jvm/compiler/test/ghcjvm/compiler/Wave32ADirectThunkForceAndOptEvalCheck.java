// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.compiler.Jstg.Alt;
import ghcjvm.compiler.Jstg.AltType;
import ghcjvm.compiler.Jstg.App;
import ghcjvm.compiler.Jstg.Arg;
import ghcjvm.compiler.Jstg.Bind;
import ghcjvm.compiler.Jstg.BindGroup;
import ghcjvm.compiler.Jstg.Binder;
import ghcjvm.compiler.Jstg.CaseE;
import ghcjvm.compiler.Jstg.Closure;
import ghcjvm.compiler.Jstg.ConE;
import ghcjvm.compiler.Jstg.Constructor;
import ghcjvm.compiler.Jstg.Doc;
import ghcjvm.compiler.Jstg.Expr;
import ghcjvm.compiler.Jstg.Ident;
import ghcjvm.compiler.Jstg.Interface;
import ghcjvm.compiler.Jstg.Item;
import ghcjvm.compiler.Jstg.LetE;
import ghcjvm.compiler.Jstg.Lit;
import ghcjvm.compiler.Jstg.LitArg;
import ghcjvm.compiler.Jstg.LitE;
import ghcjvm.compiler.Jstg.Op;
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.compiler.Jstg.VarArg;
import ghcjvm.rts.Abi;
import ghcjvm.rts.ApplyFrame;
import ghcjvm.rts.CatchFrame;
import ghcjvm.rts.Code;
import ghcjvm.rts.Con;
import ghcjvm.rts.Dispatcher;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.HsException;
import ghcjvm.rts.Info;
import ghcjvm.rts.Json;
import ghcjvm.rts.Linker;
import ghcjvm.rts.Loader;
import ghcjvm.rts.Pap;
import ghcjvm.rts.RtsExceptions;
import ghcjvm.rts.Stop;
import ghcjvm.rts.Thunk;
import java.lang.classfile.ClassFile;
import java.lang.classfile.CodeElement;
import java.lang.classfile.MethodModel;
import java.lang.classfile.instruction.InvokeInstruction;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

/**
 * Wave 32A check: bounded direct thunk forcing
 * ({@link Thunk#forceDirect} plus the loop-preserving {@code CaseE} slow
 * lane) and Tier-2 {@link OptimisticEval} admission for worker-wrapped
 * unboxed {@code $w} helpers.
 *
 * <ul>
 *   <li>Lazy-stream fold: updating thunks ({@code W1}, {@code R2},
 *   {@code W1R1}) plus {@code SingleEntry} thunks force to the exact sum,
 *   publish to WHNF indirections (a second traversal shares values without
 *   re-running bodies), and leave the fiber and direct depth clean.</li>
 *   <li>Self-referential {@code <<loop>>} blackholes still raise
 *   non-termination through the normal unwind into {@code catch#}.</li>
 *   <li>A synchronous {@code raise#} inside a forced thunk publishes a
 *   re-raising closure: a second force re-raises without re-evaluating.</li>
 *   <li>A 200-deep chain of nested thunks evaluates to the exact result
 *   with a bounded Java stack (no {@code StackOverflowError}).</li>
 *   <li>A thunk whose body leaves an over-saturated {@link ApplyFrame}
 *   computation trips the depth guard, leaves frames intact for the
 *   dispatcher, and produces the exact result.</li>
 *   <li>Tier-2 speculation over an unboxed {@code $w} helper is eager and
 *   exact, and a guarded division by zero stays lazy (bottom preserved).</li>
 *   <li>A compiled recursive loop scrutinizing a thunk emits the
 *   {@code forceDirect} slow lane and folds to the exact sum.</li>
 * </ul>
 */
public final class Wave32ADirectThunkForceAndOptEvalCheck {
  private Wave32ADirectThunkForceAndOptEvalCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();

  /** Callable from a harness; returns failure count. */
  public static int run() {
    FAILURES.clear();
    forceDirectStreamSum();
    forceDirectSelectorDelegation();
    forceDirectKillSwitch();
    loopBlackholeCaught();
    raiseReraisesWithoutReeval();
    deepChainBounded();
    overSaturatedApplyFrame();
    tier2UnboxedWorker();
    tier2BottomPreserved();
    codegenLoopWiring();
    return FAILURES.size();
  }

  public static void main(String[] args) {
    int n = run();
    if (n != 0) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
    System.out.println("wave32a-direct-thunk-force-and-opteval-cases ok");
  }

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (!ok) {
      FAILURES.add(name);
    }
  }

  /** True when the fast runtime gates are open (direct paths may engage). */
  private static boolean isFast() {
    return Boolean.getBoolean("ghcjvm.fastRuntime")
        || Boolean.getBoolean("ghcjvm.allowUserFfi");
  }

  // ------------------------------------------------------------ JSTG builders

  private static Ident gid(String unit, String module, String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("module", module);
    m.put("name", name);
    m.put("ns", "v");
    m.put("unit", unit);
    return new Ident(Json.render(m), "binding", unit, module, "v", name, null, -1);
  }

  private static Ident lid(String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("name", name);
    m.put("ns", "v");
    m.put("unit", "u");
    return new Ident(Json.render(m), "binding", "u", null, "v", name, null, 0);
  }

  private static Ident conIdent(String unit, String module, String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "constructor");
    m.put("module", module);
    m.put("name", name);
    m.put("ns", "d");
    m.put("unit", unit);
    return new Ident(Json.render(m), "constructor", unit, module, "d", name, null, -1);
  }

  private static Binder topBinder(Ident id, List<Rep> reps) {
    return new Binder(id, reps, true);
  }

  private static Binder localBinder(Ident id, List<Rep> reps) {
    return new Binder(id, reps, false);
  }

  private static Lit intLit(String value) {
    return new Lit("number", "int", value, null, null, null, null, null);
  }

  private static Op primop(String name) {
    return new Op("primop", name, null, null, null, null, null);
  }

  private static final List<Rep> INT = List.of(Rep.INT);
  private static final List<Rep> LIFTED = List.of(Rep.LIFTED);

  private static Ident intBoxId() {
    return conIdent("ghc-internal", "GHC.Internal.Types", "I#");
  }

  private static Constructor intBoxCtor() {
    return new Constructor(intBoxId(), null, 1, 1, INT, null);
  }

  private static Bind fun(Ident id, List<Binder> formals, List<Rep> typeReps, Expr body) {
    return new Bind(topBinder(id, typeReps),
        new Closure("reentrant", "none", List.of(), formals, body, typeReps, false));
  }

  private static Bind thunk(Binder binder, Expr body) {
    return new Bind(binder,
        new Closure("updatable", "none", List.of(), List.of(), body, LIFTED, false));
  }

  private record Compiled(Codegen cg, byte[] bytes, List<Admission.Verdict> order) {}

  private static Compiled compileDoc(Doc doc) throws Exception {
    Admission admission = new Admission(Map.of(doc.module(), doc));
    Map<String, Admission.Verdict> verdicts = new LinkedHashMap<>();
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup g) {
        for (Bind b : g.binds()) {
          Admission.Verdict v = admission.admitBind(doc, b);
          if (v.refusal() != null) {
            throw new IllegalStateException(
                "refused " + b.binder().id() + ": " + v.refusal());
          }
          verdicts.put(v.id().key(), v);
        }
      }
    }
    Codegen cg = new Codegen(admission, doc, verdicts);
    return new Compiled(cg, cg.compile(), new ArrayList<>(verdicts.values()));
  }

  private static Doc docOf(String module, List<BindGroup> groups, Map<String, Constructor> ctors) {
    return new Doc("u", module, List.of(), new ArrayList<Item>(groups), ctors,
        Map.of(), Map.of(),
        new Interface("aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", Map.of()));
  }

  private static Doc singleGroup(String module, List<Bind> binds, boolean rec,
      Map<String, Constructor> ctors) {
    return docOf(module, List.of(new BindGroup(rec, binds)), ctors);
  }

  private static List<CodeElement> codeOf(MethodModel m) {
    if (m.code().isEmpty()) {
      return List.of();
    }
    return new ArrayList<>(m.code().get().elementList());
  }

  /** True when any method invokes {@code owner.name} (Loader-cleanliness probe). */
  private static boolean hasInvoke(byte[] bytes, String owner, String name) throws Exception {
    for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
      for (CodeElement el : codeOf(m)) {
        if (el instanceof InvokeInstruction inv
            && inv.method().owner().asInternalName().equals(owner)
            && inv.method().name().stringValue().equals(name)) {
          return true;
        }
      }
    }
    return false;
  }

  /** True when the class allocates any {@code Thunk} (flat factory or constructor). */
  private static boolean allocatesThunk(byte[] bytes) throws Exception {
    return hasInvoke(bytes, "ghcjvm/rts/Thunk", "<init>")
        || hasInvoke(bytes, "ghcjvm/rts/Thunk", "of")
        || hasInvoke(bytes, "ghcjvm/rts/Thunk", "of0")
        || hasInvoke(bytes, "ghcjvm/rts/Thunk", "ofRef1")
        || hasInvoke(bytes, "ghcjvm/rts/Thunk", "ofRef2")
        || hasInvoke(bytes, "ghcjvm/rts/Thunk", "ofWord1")
        || hasInvoke(bytes, "ghcjvm/rts/Thunk", "ofWord1Ref1");
  }

  private static void checkLoader(Compiled c, String what) {
    try {
      Loader.check(c.cg().className, c.cg().className, c.bytes());
      check("w32: " + what + " passes Loader.check", true, "");
    } catch (Loader.Rejected rej) {
      check("w32: " + what + " passes Loader.check", false, String.valueOf(rej));
    }
  }

  private static Info linkEntry(Compiled c, String module, String entry, int arity,
      List<String> argReps, List<String> resultReps) throws Exception {
    Map<String, byte[]> files = new LinkedHashMap<>();
    files.put(c.cg().className + ".class", c.bytes());
    files.put(c.cg().className + ".link.json",
        c.cg().manifest(c.order()).getBytes(java.nio.charset.StandardCharsets.UTF_8));
    return new Linker(files).link(module, entry, arity, argReps, resultReps);
  }

  private static int runToDone(Fiber f) {
    int status = Dispatcher.run(f);
    while (status == Abi.YIELD) {
      status = Dispatcher.run(f);
    }
    return status;
  }

  private static String siteReason(Compiled c, String module, String localName) {
    String needle = "\"name\":\"" + localName + "\"";
    for (Map.Entry<String, String> e : c.cg().optimisticSiteOutcomes().entrySet()) {
      if (e.getKey().startsWith(module + "::") && e.getKey().contains(needle)) {
        return e.getValue();
      }
    }
    return "<missing>";
  }

  // ------------------------------------------------------------ RTS fixtures

  private static Info intBoxInfo() {
    return Info.constructor("I#", 1, new byte[] {Abi.REP_INT});
  }

  private static Con intCon(long v) {
    return Con.make(intBoxInfo(), new long[] {v}, new Object[0]);
  }

  /** Thunk body returning a preset value while counting evaluations. */
  private static final class CountingBody extends Code {
    final Object value;
    int runs;
    private final Info self;

    CountingBody(Object value, String name) {
      this.value = value;
      this.self = Info.thunk(this, 0, name);
    }

    Info entry() {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      runs++;
      f.r[0] = value;
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  /** Thunk body returning the constructor of its captured word lane. */
  private static final class WordBody extends Code {
    int runs;
    private final Info self;

    WordBody(String name) {
      this.self = Info.thunk(this, 0, name);
    }

    Info entry() {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      runs++;
      f.r[0] = intCon(f.w[0]);
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  /** Thunk body returning its first captured reference (identity). */
  private static final class RefBody extends Code {
    int runs;
    private final Info self;

    RefBody(String name) {
      this.self = Info.thunk(this, 0, name);
    }

    Info entry() {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      runs++;
      f.r[0] = f.r[0];
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  /**
   * One-shot driver mimicking the generated {@code CaseE} slow path: pushes
   * the return frame, records the depth, and calls {@link Thunk#forceDirect}.
   * On {@link Integer#MIN_VALUE} the value is recorded and delivered to the
   * frame below the (already popped) return frame; any other status is
   * returned to the dispatcher with the stack intact.
   */
  private static final class ForceDriver extends Code {
    final Thunk scrut;
    final Info ret;
    final Info entry;
    final List<Object> minValues = new ArrayList<>();
    int lastStatus = -999;

    ForceDriver(Thunk scrut, Info ret) {
      this.scrut = scrut;
      this.ret = ret;
      this.entry = Info.block(this, 0, Abi.FUNCTION, "w32-force-driver", 0, 0, 0, 0);
    }

    @Override
    public int run(int label, Fiber f) {
      if (!f.reserve(0, 1)) {
        return f.reserveFailed();
      }
      f.pushInfo(ret);
      int depth = f.stackDepthRefs();
      int st = Thunk.forceDirect(f, scrut, ret, depth);
      lastStatus = st;
      if (st == Integer.MIN_VALUE) {
        minValues.add(f.r[0]);
        return Abi.RETURN;
      }
      return st;
    }

    @Override
    public Info info(int label) {
      return entry;
    }
  }

  /**
   * Zero-slot return point recording whatever the dispatcher delivers. Like
   * every generated return block, it pops its own frame on entry: the
   * dispatcher resumes the top frame without popping it, so a bare
   * recording resume would re-run forever.
   */
  private static final class ReturnSink extends Code {
    final List<Object> delivered = new ArrayList<>();
    final Info frame;

    ReturnSink(String name) {
      this.frame = Info.block(this, 0, Abi.RETURN_POINT, name, 0, 1, 0, 0);
    }

    @Override
    public int run(int label, Fiber f) {
      f.popFrame(frame);
      delivered.add(f.r[0]);
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return frame;
    }
  }

  private static Fiber freshFiber() {
    return new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
  }

  private static void checkClean(String name, Fiber f) {
    check("w32: " + name + " leaves ref depth zero", f.stackDepthRefs() == 0,
        "refs=" + f.stackDepthRefs());
    check("w32: " + name + " leaves word depth zero", f.stackDepthWords() == 0,
        "words=" + f.stackDepthWords());
    check("w32: " + name + " leaves direct depth zero", f.directDepth == 0,
        "directDepth=" + f.directDepth);
  }

  private static long conWord(Object o) {
    if (!(o instanceof Con c)) {
      throw new IllegalStateException("expected Con, got " + o);
    }
    return c.word(0);
  }

  /** Drive one scrutinee through the slow-path driver to DONE. */
  private static int driveToDone(ForceDriver d) {
    Fiber f = freshFiber();
    if (!f.reserve(4, 8)) {
      throw new IllegalStateException("reserve: " + f.faultMessage());
    }
    f.pushInfo(Stop.frame(0, 1));
    f.next = d.entry;
    return runToDone(f);
  }

  // ------------------------------------------------- 1: lazy-stream fold sum

  /**
   * Fifty updating thunks ({@code W1}, {@code R2}, {@code W1R1}, base) plus
   * ten {@code SingleEntry} thunks force to the exact sum. A second traversal
   * shares published values without re-running updating bodies; the fiber and
   * direct depth are clean after every force.
   */
  private static void forceDirectStreamSum() {
    try {
      int n = 50;
      List<Thunk> updating = new ArrayList<>();
      List<Thunk> singleEntry = new ArrayList<>();
      List<WordBody> wordBodies = new ArrayList<>();
      List<RefBody> refBodies = new ArrayList<>();
      List<CountingBody> constBodies = new ArrayList<>();
      List<CountingBody> seBodies = new ArrayList<>();
      long expect = 0;
      for (int i = 1; i <= n; i++) {
        expect += i;
        switch (i % 5) {
          case 0 -> {
            CountingBody b = new CountingBody(intCon(i), "w32-stream-c" + i);
            constBodies.add(b);
            updating.add(Thunk.of0(b.entry()));
          }
          case 1, 3 -> {
            WordBody b = new WordBody("w32-stream-w" + i);
            wordBodies.add(b);
            if (i % 5 == 1) {
              updating.add(Thunk.ofWord1(b.entry(), i));
            } else {
              updating.add(Thunk.ofWord1Ref1(b.entry(), i, intCon(-i)));
            }
          }
          case 2 -> {
            RefBody b = new RefBody("w32-stream-r" + i);
            refBodies.add(b);
            updating.add(Thunk.ofRef2(b.entry(), intCon(i), intCon(-i)));
          }
          default -> {
            CountingBody b = new CountingBody(intCon(i), "w32-stream-se" + i);
            seBodies.add(b);
            singleEntry.add(new Thunk.SingleEntry(b.entry(), new long[0], new Object[0]));
          }
        }
      }
      List<Thunk> all = new ArrayList<>(updating);
      all.addAll(singleEntry);
      long[] sums = {0L, 0L};
      for (int pass = 0; pass < 2; pass++) {
        long sum = 0;
        for (Thunk t : all) {
          ReturnSink sink = new ReturnSink("w32-stream-ret");
          ForceDriver d = new ForceDriver(t, sink.frame);
          Fiber f = freshFiber();
          if (!f.reserve(4, 8)) {
            throw new IllegalStateException("reserve: " + f.faultMessage());
          }
          f.pushInfo(Stop.frame(0, 1));
          f.next = d.entry;
          int status = runToDone(f);
          if (status != Abi.DONE) {
            check("w32: stream force reaches DONE", false,
                "status=" + status + " fault=" + f.faultMessage());
            return;
          }
          Object got;
          if (isFast()) {
            if (d.lastStatus != Integer.MIN_VALUE || d.minValues.size() != 1) {
              check("w32: fast stream force takes the direct lane", false,
                  "status=" + d.lastStatus + " min=" + d.minValues.size());
              return;
            }
            got = d.minValues.get(0);
          } else {
            if (d.lastStatus != Abi.ENTER) {
              check("w32: slow stream force bounces", false, "status=" + d.lastStatus);
              return;
            }
            if (sink.delivered.size() != 1) {
              check("w32: slow stream force delivers once", false,
                  "delivered=" + sink.delivered.size());
              return;
            }
            got = sink.delivered.get(0);
          }
          sum += conWord(got);
          checkClean("stream force", f);
        }
        sums[pass] = sum;
      }
      check("w32: stream fold sums to " + expect, sums[0] == expect, "sum=" + sums[0]);
      check("w32: second traversal shares values", sums[1] == expect, "sum=" + sums[1]);
      int updatingRuns = 0;
      for (CountingBody b : constBodies) {
        updatingRuns += b.runs;
      }
      for (WordBody b : wordBodies) {
        updatingRuns += b.runs;
      }
      for (RefBody b : refBodies) {
        updatingRuns += b.runs;
      }
      check("w32: updating bodies run once across two traversals",
          updatingRuns == updating.size(), "runs=" + updatingRuns + " thunks=" + updating.size());
      int seRuns = 0;
      for (CountingBody b : seBodies) {
        seRuns += b.runs;
      }
      check("w32: single-entry bodies run per force (no memoization)",
          seRuns == 2 * singleEntry.size(), "runs=" + seRuns);
      boolean published = true;
      for (int k = 0; k < updating.size(); k++) {
        Object settled = updating.get(k).unwrapWhnfOrNull();
        if (!(settled instanceof Con)) {
          published = false;
          break;
        }
      }
      check("w32: updating thunks publish to WHNF indirections", published, "unpublished");
      boolean seBare = true;
      for (Thunk t : singleEntry) {
        if (t.unwrapWhnfOrNull() != null) {
          seBare = false;
          break;
        }
      }
      check("w32: single-entry thunks never publish", seBare, "published");
    } catch (Throwable t) {
      check("w32: stream fold", false, String.valueOf(t));
    }
  }

  /** A {@code Selector} over an unevaluated target delegates to ENTER cleanly. */
  private static void forceDirectSelectorDelegation() {
    try {
      Con c1 = intCon(11);
      Con c2 = intCon(22);
      Info pairInfo = Info.constructor("Pair", 0, new byte[] {Abi.REP_REF, Abi.REP_REF});
      Con pair = Con.make(pairInfo, new long[0], new Object[] {c1, c2});
      CountingBody body = new CountingBody(pair, "w32-sel-target");
      Thunk target = Thunk.of0(body.entry());
      CountingBody selCode = new CountingBody(null, "w32-sel-info");
      Thunk selector = new Thunk.Selector(Info.thunk(selCode, 0, "w32-sel"), target, 0);
      ReturnSink sink = new ReturnSink("w32-sel-ret");
      ForceDriver d = new ForceDriver(selector, sink.frame);
      Fiber f = freshFiber();
      if (!f.reserve(4, 8)) {
        throw new IllegalStateException("reserve: " + f.faultMessage());
      }
      f.pushInfo(Stop.frame(0, 1));
      f.next = d.entry;
      int status = runToDone(f);
      check("w32: selector delegation reaches DONE", status == Abi.DONE,
          "status=" + status + " fault=" + f.faultMessage());
      check("w32: selector delegation takes the ENTER lane", d.lastStatus == Abi.ENTER,
          "status=" + d.lastStatus);
      check("w32: selector projects field zero",
          sink.delivered.size() == 1 && sink.delivered.get(0) == c1,
          "delivered=" + sink.delivered);
      check("w32: selector target body runs once", body.runs == 1, "runs=" + body.runs);
      checkClean("selector delegation", f);
    } catch (Throwable t) {
      check("w32: selector delegation", false, String.valueOf(t));
    }
  }

  /** The {@code -Dghcjvm.rts.directThunkForce=false} kill switch bounces cleanly. */
  private static void forceDirectKillSwitch() {
    String prev = System.getProperty("ghcjvm.rts.directThunkForce");
    try {
      System.setProperty("ghcjvm.rts.directThunkForce", "false");
      Thunk.refreshDirectThunkForceFlag();
      CountingBody body = new CountingBody(intCon(7), "w32-killsw");
      Thunk t = Thunk.of0(body.entry());
      ReturnSink sink = new ReturnSink("w32-killsw-ret");
      ForceDriver d = new ForceDriver(t, sink.frame);
      int status = driveToDone(d);
      check("w32: killed switch still reaches DONE", status == Abi.DONE, "status=" + status);
      check("w32: killed switch bounces with ENTER", d.lastStatus == Abi.ENTER,
          "status=" + d.lastStatus);
      check("w32: killed switch delivers exactly",
          sink.delivered.size() == 1 && conWord(sink.delivered.get(0)) == 7L,
          "delivered=" + sink.delivered);
      check("w32: killed switch evaluates once", body.runs == 1, "runs=" + body.runs);
    } catch (Throwable t) {
      check("w32: kill switch", false, String.valueOf(t));
    } finally {
      if (prev == null) {
        System.clearProperty("ghcjvm.rts.directThunkForce");
        Thunk.refreshDirectThunkForceFlag();
      } else {
        System.setProperty("ghcjvm.rts.directThunkForce", prev);
        Thunk.refreshDirectThunkForceFlag();
      }
    }
  }

  // ------------------------------------------------- 2: <<loop>> blackhole

  /** Thunk body that enters its own cell (self-blackhole). */
  private static final class SelfBody extends Code {
    Thunk self;
    int runs;
    private final Info entry;

    SelfBody() {
      this.entry = Info.thunk(this, 0, "w32-self");
    }

    @Override
    public int run(int label, Fiber f) {
      runs++;
      f.r[0] = self;
      return Abi.ENTER;
    }

    @Override
    public Info info(int label) {
      return entry;
    }
  }

  /** Direct {@code catch#} handler recording its payload. */
  private static final class CatchHandler extends Code {
    final List<Object> caught = new ArrayList<>();
    private final Info entry;

    CatchHandler() {
      this.entry = Info.block(this, 0, Abi.FUNCTION, "w32-catch", 0, 0, 0, 0);
    }

    @Override
    public int run(int label, Fiber f) {
      caught.add(f.r[0]);
      f.r[0] = intCon(777);
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return entry;
    }
  }

  /**
   * {@code let x = x in case x of ...} raises non-termination through the
   * normal unwind into {@code catch#}, identically with and without the
   * direct lane.
   */
  private static void loopBlackholeCaught() {
    try {
      SelfBody body = new SelfBody();
      Thunk self = Thunk.of0(body.entry);
      body.self = self;
      CatchHandler handler = new CatchHandler();
      ReturnSink sink = new ReturnSink("w32-loop-ret");
      ForceDriver d = new ForceDriver(self, sink.frame);
      Fiber f = freshFiber();
      if (!f.reserve(4, 8)) {
        throw new IllegalStateException("reserve: " + f.faultMessage());
      }
      f.pushInfo(Stop.frame(0, 1));
      if (!CatchFrame.push(f, handler.entry, Abi.UNMASKED)) {
        throw new IllegalStateException("catch push: " + f.faultMessage());
      }
      f.next = d.entry;
      int status = runToDone(f);
      check("w32: <<loop>> reaches DONE via catch", status == Abi.DONE,
          "status=" + status + " fault=" + f.faultMessage());
      check("w32: <<loop>> handler catches non-termination",
          handler.caught.size() == 1 && handler.caught.get(0) == RtsExceptions.nonTermination(),
          "caught=" + handler.caught);
      check("w32: <<loop>> self body runs once", body.runs == 1, "runs=" + body.runs);
      check("w32: <<loop>> never takes the direct lane", d.lastStatus == Abi.ENTER,
          "status=" + d.lastStatus);
      checkClean("<<loop>> catch", f);
    } catch (Throwable t) {
      check("w32: loop blackhole", false, String.valueOf(t));
    }
  }

  // ------------------------------------------------- 3: raise re-raise

  /** Thunk body raising a synchronous user exception while counting runs. */
  private static final class RaiseBody extends Code {
    final HsException ex;
    int runs;
    private final Info entry;

    RaiseBody(HsException ex) {
      this.ex = ex;
      this.entry = Info.thunk(this, 0, "w32-raise");
    }

    @Override
    public int run(int label, Fiber f) {
      runs++;
      return f.raise(ex);
    }

    @Override
    public Info info(int label) {
      return entry;
    }
  }

  /**
   * A synchronous {@code raise#} inside a forced thunk publishes a
   * re-raising closure: the first force faults uncaught, and a second force
   * re-raises without re-evaluating the body.
   */
  private static void raiseReraisesWithoutReeval() {
    try {
      RaiseBody body = new RaiseBody(new HsException(HsException.USER, intCon(99)));
      Thunk t = Thunk.of0(body.entry);
      ReturnSink sink1 = new ReturnSink("w32-raise-ret1");
      ForceDriver d1 = new ForceDriver(t, sink1.frame);
      int st1 = driveToDone(d1);
      check("w32: synchronous raise faults uncaught", st1 == Abi.FAULT, "status=" + st1);
      check("w32: raising force returns RAISE on the direct lane, ENTER bounced",
          isFast() ? d1.lastStatus == Abi.RAISE : d1.lastStatus == Abi.ENTER,
          "status=" + d1.lastStatus);
      check("w32: raising body runs once", body.runs == 1, "runs=" + body.runs);
      Object settled = t.unwrapWhnfOrNull();
      check("w32: raised thunk publishes a re-raising closure",
          settled != null && !(settled instanceof Con) && !(settled instanceof Thunk),
          "settled=" + settled);
      ReturnSink sink2 = new ReturnSink("w32-raise-ret2");
      ForceDriver d2 = new ForceDriver(t, sink2.frame);
      int st2 = driveToDone(d2);
      check("w32: second force re-raises", st2 == Abi.FAULT, "status=" + st2);
      check("w32: second force delegates with ENTER", d2.lastStatus == Abi.ENTER,
          "status=" + d2.lastStatus);
      check("w32: second force never re-evaluates", body.runs == 1, "runs=" + body.runs);
    } catch (Throwable t) {
      check("w32: raise re-raise", false, String.valueOf(t));
    }
  }

  // ------------------------------------------------- 4: deep thunk chain

  /**
   * Chain-link body depending on the next link (or the final value). Like
   * every real thunk body, a link that needs another thunk ENTERs it;
   * only the innermost link RETURNs a value.
   */
  private static final class ChainBody extends Code {
    final Object next;
    int runs;
    private final Info entry;

    ChainBody(Object next) {
      this.next = next;
      this.entry = Info.thunk(this, 0, "w32-chain");
    }

    @Override
    public int run(int label, Fiber f) {
      runs++;
      f.r[0] = next;
      return (next instanceof Thunk) ? Abi.ENTER : Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return entry;
    }
  }

  /**
   * Looping driver that re-invokes {@link Thunk#forceDirect} on every
   * {@link Abi#ENTER} delivering a fresh thunk. Each call is a bounded leaf:
   * Java stack stays flat no matter how deep the chain is.
   */
  private static final class ChainDriver extends Code {
    Thunk cur;
    final Info ret;
    final Info entry;
    final List<Object> minValues = new ArrayList<>();
    int steps;
    int lastStatus = -999;

    ChainDriver(Thunk cur, Info ret) {
      this.cur = cur;
      this.ret = ret;
      this.entry = Info.block(this, 0, Abi.FUNCTION, "w32-chain-driver", 0, 0, 0, 0);
    }

    @Override
    public int run(int label, Fiber f) {
      if (!f.reserve(0, 1)) {
        return f.reserveFailed();
      }
      f.pushInfo(ret);
      int depth = f.stackDepthRefs();
      int st = Thunk.forceDirect(f, cur, ret, depth);
      while (st == Abi.ENTER && f.r[0] instanceof Thunk next && next != cur) {
        cur = next;
        steps++;
        st = Thunk.forceDirect(f, cur, ret, depth);
      }
      lastStatus = st;
      if (st == Integer.MIN_VALUE) {
        minValues.add(f.r[0]);
        return Abi.RETURN;
      }
      return st;
    }

    @Override
    public Info info(int label) {
      return entry;
    }
  }

  /**
   * A 200-deep chain of nested thunks (deeper than {@code 6 *
   * Fiber.MAX_DIRECT_DEPTH}) evaluates to the exact result with a bounded
   * Java stack: zero {@code StackOverflowError}, every link published, and
   * a second force of the settled outer link resolves inline.
   */
  private static void deepChainBounded() {
    try {
      int depth = 200;
      Con seven = intCon(7);
      List<ChainBody> bodies = new ArrayList<>();
      ChainBody first = new ChainBody(seven);
      bodies.add(first);
      Thunk cur = Thunk.of0(first.entry);
      List<Thunk> links = new ArrayList<>();
      links.add(cur);
      for (int k = 1; k < depth; k++) {
        ChainBody b = new ChainBody(cur);
        bodies.add(b);
        cur = Thunk.of0(b.entry);
        links.add(cur);
      }
      Thunk outer = cur;
      ReturnSink sink = new ReturnSink("w32-chain-ret");
      ChainDriver d = new ChainDriver(outer, sink.frame);
      Fiber f = freshFiber();
      if (!f.reserve(4, 8)) {
        throw new IllegalStateException("reserve: " + f.faultMessage());
      }
      f.pushInfo(Stop.frame(0, 1));
      f.next = d.entry;
      int status = runToDone(f);
      check("w32: deep chain reaches DONE", status == Abi.DONE,
          "status=" + status + " fault=" + f.faultMessage());
      if (isFast()) {
        check("w32: deep chain stays on the direct lane", d.steps == depth - 1,
            "steps=" + d.steps);
      } else {
        check("w32: slow deep chain bounces once", d.steps == 0 && d.lastStatus == Abi.ENTER,
            "steps=" + d.steps + " status=" + d.lastStatus);
      }
      check("w32: deep chain delivers exactly",
          sink.delivered.size() == 1 && sink.delivered.get(0) == seven,
          "delivered=" + sink.delivered);
      int runs = 0;
      for (ChainBody b : bodies) {
        runs += b.runs;
      }
      check("w32: every chain link runs once", runs == depth, "runs=" + runs);
      boolean shared = true;
      for (Thunk t : links) {
        if (t.unwrapWhnfOrNull() != seven) {
          shared = false;
          break;
        }
      }
      check("w32: every chain link publishes the shared value", shared, "unshared");
      checkClean("deep chain", f);
      // Second force of the settled outer link: inline in the fast lane,
      // one ENTER delegation otherwise; no body re-runs either way.
      ReturnSink sink2 = new ReturnSink("w32-chain-ret2");
      ForceDriver d2 = new ForceDriver(outer, sink2.frame);
      Fiber g = freshFiber();
      if (!g.reserve(4, 8)) {
        throw new IllegalStateException("reserve: " + g.faultMessage());
      }
      g.pushInfo(Stop.frame(0, 1));
      g.next = d2.entry;
      int st2 = runToDone(g);
      check("w32: settled chain re-force reaches DONE", st2 == Abi.DONE, "status=" + st2);
      if (isFast()) {
        check("w32: settled chain re-force resolves inline",
            d2.lastStatus == Integer.MIN_VALUE
                && d2.minValues.size() == 1
                && d2.minValues.get(0) == seven,
            "status=" + d2.lastStatus + " min=" + d2.minValues);
      } else {
        check("w32: settled slow chain re-force delegates",
            d2.lastStatus == Abi.ENTER
                && sink2.delivered.size() == 1
                && sink2.delivered.get(0) == seven,
            "status=" + d2.lastStatus + " delivered=" + sink2.delivered);
      }
      int runs2 = 0;
      for (ChainBody b : bodies) {
        runs2 += b.runs;
      }
      check("w32: settled chain re-force runs no body", runs2 == depth, "runs=" + runs2);
      checkClean("deep chain re-force", g);
    } catch (Throwable t) {
      check("w32: deep chain", false, String.valueOf(t));
    }
  }

  // ------------------------------------------------- 5: over-saturated ApplyFrame

  /** Two-word addition returning a boxed constructor. */
  private static final class AddCode extends Code {
    private final Info entry;

    AddCode() {
      this.entry = Info.block(this, 0, Abi.FUNCTION, "w32-add", 2, 0, 0, 0);
    }

    @Override
    public int run(int label, Fiber f) {
      f.r[0] = intCon(f.w[0] + f.w[1]);
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return entry;
    }
  }

  /** One-word function returning a partial application awaiting one more word. */
  private static final class MkPapCode extends Code {
    final Info papInfo;
    final Info addInfo;
    private final Info entry;

    MkPapCode(Info papInfo, Info addInfo) {
      this.papInfo = papInfo;
      this.addInfo = addInfo;
      this.entry = Info.block(this, 0, Abi.FUNCTION, "w32-mkpap", 1, 0, 0, 0);
    }

    @Override
    public int run(int label, Fiber f) {
      f.r[0] = Pap.ofW1(papInfo, addInfo, f.w[0], new byte[] {Abi.REP_INT}, 1);
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return entry;
    }
  }

  /** Never-running code object backing hand-built PAP descriptors. */
  private static final class NopCode extends Code {
    private final Info entry;

    NopCode() {
      this.entry = Info.block(this, 0, Abi.PAP, "w32-nop", 0, 0, 0, 0);
    }

    @Override
    public int run(int label, Fiber f) {
      return f.fault("w32-nop ran");
    }

    @Override
    public Info info(int label) {
      return entry;
    }
  }

  /**
   * Thunk body entering a one-argument function with two {@link ApplyFrame}
   * words on the stack: the top frame saturates, the deeper one is surplus.
   */
  private static final class OverSatBody extends Code {
    final Pap fun;
    int runs;
    private final Info entry;

    OverSatBody(Pap fun) {
      this.fun = fun;
      this.entry = Info.thunk(this, 0, "w32-oversat");
    }

    @Override
    public int run(int label, Fiber f) {
      runs++;
      if (!f.reserve(2, 2)) {
        return f.reserveFailed();
      }
      f.pushW(1L);
      f.pushInfo(ApplyFrame.word());
      f.pushW(41L);
      f.pushInfo(ApplyFrame.word());
      f.r[0] = fun;
      return Abi.ENTER;
    }

    @Override
    public Info info(int label) {
      return entry;
    }
  }

  /**
   * A thunk returning an over-saturated {@link ApplyFrame} computation trips
   * the depth guard (no inline resume), leaves the surplus frames intact for
   * {@link Dispatcher}, and produces the exact result {@code 42}.
   */
  private static void overSaturatedApplyFrame() {
    try {
      NopCode nop = new NopCode();
      AddCode add = new AddCode();
      MkPapCode mk = new MkPapCode(nop.entry, add.entry);
      Pap fun = Pap.of0(nop.entry, mk.entry, 1);
      OverSatBody body = new OverSatBody(fun);
      Thunk t = Thunk.of0(body.entry);
      ReturnSink sink = new ReturnSink("w32-oversat-ret");
      ForceDriver d = new ForceDriver(t, sink.frame);
      Fiber f = freshFiber();
      if (!f.reserve(4, 8)) {
        throw new IllegalStateException("reserve: " + f.faultMessage());
      }
      f.pushInfo(Stop.frame(0, 1));
      f.next = d.entry;
      int status = runToDone(f);
      check("w32: over-saturated computation reaches DONE", status == Abi.DONE,
          "status=" + status + " fault=" + f.faultMessage());
      check("w32: over-saturated computation trips the guard (ENTER, not inline)",
          d.lastStatus == Abi.ENTER && d.minValues.isEmpty(),
          "status=" + d.lastStatus + " min=" + d.minValues.size());
      check("w32: over-saturated computation yields 42",
          sink.delivered.size() == 1 && conWord(sink.delivered.get(0)) == 42L,
          "delivered=" + sink.delivered);
      check("w32: over-saturated body runs once", body.runs == 1, "runs=" + body.runs);
      Object settled = t.unwrapWhnfOrNull();
      check("w32: over-saturated thunk publishes 42",
          settled instanceof Con && conWord(settled) == 42L, "settled=" + settled);
      checkClean("over-saturated apply", f);
    } catch (Throwable t) {
      check("w32: over-saturated apply", false, String.valueOf(t));
    }
  }

  // ------------------------------------------------- 6: Tier-2 unboxed worker

  /**
   * {@code let t = case $wcalc x# y# of r# -> ...} over an unboxed worker
   * (four literal arms plus default, twelve nodes: past the Tier-1 budget,
   * inside the Tier-2 budget) speculates eagerly with exact dispatch.
   */
  private static void tier2UnboxedWorker() {
    try {
      Map<String, Constructor> ctors = Map.of(intBoxId().key(), intBoxCtor());
      Ident wcalc = gid("u", "W32U", "wcalc");
      Ident go = gid("u", "W32U", "goBox");
      Ident a = lid("w32ua");
      Ident b = lid("w32ub");
      Ident x = lid("w32ux");
      Ident y = lid("w32uy");
      Ident t = lid("w32ut");
      Ident r = lid("w32ur");
      Ident v = lid("w32uv");
      Ident cc = lid("w32ucc");
      Expr wbody = new OpE(primop("+#"), List.of(new VarArg(a), new VarArg(b)), INT, null);
      Bind wbind = new Bind(topBinder(wcalc, INT),
          new Closure("reentrant", "none", List.of(),
              List.of(localBinder(a, INT), localBinder(b, INT)), wbody, INT, false));
      List<Alt> alts = new ArrayList<>();
      String[] keys = {"0", "1", "2", "3"};
      String[] vals = {"100", "101", "102", "103"};
      for (int k = 0; k < keys.length; k++) {
        alts.add(new Alt("lit", null, intLit(keys[k]), List.of(),
            new ConE(intBoxId(), List.of(new LitArg(intLit(vals[k]))), List.of(INT))));
      }
      alts.add(new Alt("default", null, null, List.of(),
          new ConE(intBoxId(), List.of(new VarArg(r)), List.of(INT))));
      Expr tbody = new CaseE(new App(wcalc, List.of(new VarArg(x), new VarArg(y))),
          localBinder(r, INT), new AltType("prim", 0, null, Rep.INT), alts);
      Expr body = new LetE(false, false, List.of(thunk(localBinder(t, LIFTED), tbody)),
          new CaseE(new App(t, List.of()), localBinder(cc, LIFTED),
              new AltType("alg", 0, null, null),
              List.of(new Alt("data", intBoxId(), null, List.of(localBinder(v, INT)),
                  new App(v, List.of())))));
      Bind goBind = fun(go, List.of(localBinder(x, INT), localBinder(y, INT)), INT, body);
      Compiled c = compileDoc(docOf("W32U",
          List.of(new BindGroup(false, List.of(wbind)), new BindGroup(false, List.of(goBind))),
          ctors));
      checkLoader(c, "tier-2 worker module");
      check("w32: $w worker site is tier-2 eager",
          siteReason(c, "W32U", "w32ut").startsWith("tier2:"),
          siteReason(c, "W32U", "w32ut"));
      check("w32: $w worker module allocates no Thunk", !allocatesThunk(c.bytes()),
          "thunk found");
      Info info = linkEntry(c, "W32U", "goBox", 2, List.of("int", "int"), List.of("int"));
      Fiber f1 = freshFiber();
      if (!f1.reserve(4, 8)) {
        throw new IllegalStateException("reserve: " + f1.faultMessage());
      }
      f1.pushInfo(Stop.frame(1, 0));
      f1.w[0] = 1L;
      f1.w[1] = 1L;
      f1.next = info;
      check("w32: $w worker dispatches lit arm", runToDone(f1) == Abi.DONE
          && f1.w[0] == 102L, "w0=" + f1.w[0] + " fault=" + f1.faultMessage());
      Fiber f2 = freshFiber();
      if (!f2.reserve(4, 8)) {
        throw new IllegalStateException("reserve: " + f2.faultMessage());
      }
      f2.pushInfo(Stop.frame(1, 0));
      f2.w[0] = 3L;
      f2.w[1] = 4L;
      f2.next = info;
      check("w32: $w worker dispatches default arm", runToDone(f2) == Abi.DONE
          && f2.w[0] == 7L, "w0=" + f2.w[0] + " fault=" + f2.faultMessage());
    } catch (Throwable t) {
      check("w32: tier-2 unboxed worker", false, String.valueOf(t));
    }
  }

  /**
   * {@code let t = case quotInt# x# 0# of r# -> I# r# in 42} stays lazy: the
   * guarded division by zero never fires and the entry yields {@code 42}.
   */
  private static void tier2BottomPreserved() {
    try {
      Map<String, Constructor> ctors = Map.of(intBoxId().key(), intBoxCtor());
      Ident go = gid("u", "W32B", "goConst");
      Ident dum = lid("w32bdum");
      Ident bad = lid("w32bbad");
      Ident r = lid("w32br");
      Expr quot = new OpE(primop("quotInt#"),
          List.of(new VarArg(dum), new LitArg(intLit("0"))), INT, null);
      Expr badBody = new CaseE(quot, localBinder(r, INT), new AltType("prim", 0, null, Rep.INT),
          List.of(new Alt("default", null, null, List.of(),
              new ConE(intBoxId(), List.of(new VarArg(r)), List.of(INT)))));
      Expr body = new LetE(false, false, List.of(thunk(localBinder(bad, LIFTED), badBody)),
          new LitE(intLit("42")));
      Compiled c = compileDoc(
          singleGroup("W32B", List.of(fun(go, List.of(localBinder(dum, INT)), INT, body)),
              false, ctors));
      checkLoader(c, "bottom-preservation module");
      check("w32: guarded-division site stays lazy",
          siteReason(c, "W32B", "w32bbad").startsWith("lazy:"),
          siteReason(c, "W32B", "w32bbad"));
      check("w32: guarded-division site keeps a lazy Thunk", allocatesThunk(c.bytes()),
          "no thunk");
      Info info = linkEntry(c, "W32B", "goConst", 1, List.of("int"), List.of("int"));
      Fiber f = freshFiber();
      if (!f.reserve(4, 8)) {
        throw new IllegalStateException("reserve: " + f.faultMessage());
      }
      f.pushInfo(Stop.frame(1, 0));
      f.w[0] = 5L;
      f.next = info;
      check("w32: const entry ignores the bottom and yields 42",
          runToDone(f) == Abi.DONE && f.w[0] == 42L,
          "w0=" + f.w[0] + " fault=" + f.faultMessage());
    } catch (Throwable t) {
      check("w32: bottom preservation", false, String.valueOf(t));
    }
  }

  // ------------------------------------------------- 7: compiled loop wiring

  /**
   * A recursive loop scrutinizing a thunk emits the {@code forceDirect} slow
   * lane and folds {@code 5 + 4 + 3 + 2 + 1 + 0} to {@code 15}: the first
   * iteration forces the argument thunk through the slow lane, later
   * iterations resume inline.
   */
  private static void codegenLoopWiring() {
    try {
      Map<String, Constructor> ctors = Map.of(intBoxId().key(), intBoxCtor());
      Ident go = gid("u", "W32L", "goSum");
      Ident n = lid("w32ln");
      Ident acc = lid("w32lacc");
      Ident i = lid("w32li");
      Ident m = lid("w32lm");
      Ident t1 = lid("w32lt1");
      Ident t2 = lid("w32lt2");
      Ident ab = lid("w32lab");
      Ident af = lid("w32laf");
      Ident s = lid("w32ls");
      Expr accVal = new App(acc, List.of());
      Expr decBox = new CaseE(
          new OpE(primop("-#"), List.of(new VarArg(i), new LitArg(intLit("1"))), INT, null),
          localBinder(m, INT), new AltType("prim", 0, null, Rep.INT),
          List.of(new Alt("default", null, null, List.of(),
              new ConE(intBoxId(), List.of(new VarArg(m)), List.of(INT)))));
      Expr addBox = new CaseE(new App(acc, List.of()), localBinder(ab, LIFTED),
          new AltType("alg", 0, null, null),
          List.of(new Alt("data", intBoxId(), null, List.of(localBinder(af, INT)),
              new CaseE(
                  new OpE(primop("+#"), List.of(new VarArg(af), new VarArg(i)), INT, null),
                  localBinder(s, INT), new AltType("prim", 0, null, Rep.INT),
                  List.of(new Alt("default", null, null, List.of(),
                      new ConE(intBoxId(), List.of(new VarArg(s)), List.of(INT))))))));
      Expr rec = new App(go, List.of(new VarArg(t1), new VarArg(t2)));
      Expr step = new LetE(false, false,
          List.of(thunk(localBinder(t1, LIFTED), decBox),
              thunk(localBinder(t2, LIFTED), addBox)),
          rec);
      Expr inner = new CaseE(new App(i, List.of()), localBinder(m, INT),
          new AltType("prim", 0, null, Rep.INT),
          List.of(new Alt("lit", null, intLit("0"), List.of(), accVal),
              new Alt("default", null, null, List.of(), step)));
      Expr goBody = new CaseE(new App(n, List.of()), localBinder(n, LIFTED),
          new AltType("alg", 0, null, null),
          List.of(new Alt("data", intBoxId(), null, List.of(localBinder(i, INT)), inner),
              new Alt("default", null, null, List.of(), accVal)));
      Bind goBind = fun(go, List.of(localBinder(n, LIFTED), localBinder(acc, LIFTED)), LIFTED,
          goBody);
      Compiled c = compileDoc(singleGroup("W32L", List.of(goBind), true, ctors));
      checkLoader(c, "loop wiring module");
      check("w32: loop module emits the forceDirect slow lane",
          hasInvoke(c.bytes(), "ghcjvm/rts/Thunk", "forceDirect"), "no forceDirect call");
      Info info = linkEntry(c, "W32L", "goSum", 2, List.of("lifted", "lifted"),
          List.of("lifted"));
      CountingBody argBody = new CountingBody(intCon(5), "w32-loop-arg");
      Thunk argThunk = Thunk.of0(argBody.entry());
      Fiber f = freshFiber();
      if (!f.reserve(4, 8)) {
        throw new IllegalStateException("reserve: " + f.faultMessage());
      }
      f.pushInfo(Stop.frame(0, 1));
      f.r[0] = argThunk;
      f.r[1] = intCon(0);
      f.next = info;
      int status = runToDone(f);
      check("w32: compiled loop folds to 15", status == Abi.DONE && conWord(f.r[0]) == 15L,
          "status=" + status + " r0=" + f.r[0] + " fault=" + f.faultMessage());
      check("w32: loop argument thunk forced once", argBody.runs == 1, "runs=" + argBody.runs);
      checkClean("compiled loop", f);
    } catch (Throwable t) {
      check("w32: loop wiring", false, String.valueOf(t));
    }
  }
}
