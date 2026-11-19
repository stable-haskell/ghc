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
import ghcjvm.compiler.Jstg.ConRhs;
import ghcjvm.compiler.Jstg.Constructor;
import ghcjvm.compiler.Jstg.Doc;
import ghcjvm.compiler.Jstg.Expr;
import ghcjvm.compiler.Jstg.External;
import ghcjvm.compiler.Jstg.Ident;
import ghcjvm.compiler.Jstg.Interface;
import ghcjvm.compiler.Jstg.Item;
import ghcjvm.compiler.Jstg.LetE;
import ghcjvm.compiler.Jstg.Lit;
import ghcjvm.compiler.Jstg.LitArg;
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
import ghcjvm.rts.Stop;
import ghcjvm.rts.Thunk;
import java.lang.classfile.ClassFile;
import java.lang.classfile.CodeElement;
import java.lang.classfile.MethodModel;
import java.lang.classfile.instruction.InvokeInstruction;
import java.lang.invoke.MethodHandle;
import java.lang.invoke.MethodHandles;
import java.lang.invoke.MethodType;
import java.lang.reflect.Field;
import java.lang.reflect.Method;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

/**
 * Wave 33E Gate-1 check: bounded {@code CONTINUE} step loops in the direct
 * thunk forcers, runtime-WHNF-guarded optimistic evaluation, and the
 * unboxed-pair {@code integerQuotRem#}/{@code integerDivMod#} fast path.
 */
public final class Wave33EStreamForceAndGuardedOptEvalCheck {
  private Wave33EStreamForceAndGuardedOptEvalCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();

  /** Callable from a harness; returns failure count. */
  public static int run() {
    FAILURES.clear();
    forceDirectStreamContinue();
    enterForCaseReturnContinue();
    forceForApplyDirectContinue();
    applyBootstrapDirectThunks();
    catchFrameSpecialClean();
    gateBailouts();
    staticProvenIncrementEager();
    guardedWhnfEndToEnd();
    guardedDefaultOnly();
    guardedBox3Rebuild();
    nestedLetEAndPap();
    pairFastPath();
    nonTailScalarContinueInDirectThunk();
    return FAILURES.size();
  }

  public static void main(String[] args) {
    int n = run();
    if (n != 0) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
    System.out.println("wave33e-stream-force-and-guarded-opteval-cases ok");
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
  private static final List<Rep> LIFTED2 = List.of(Rep.LIFTED, Rep.LIFTED);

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

  private static Compiled compileDoc(Doc doc, Map<String, Doc> extraModules) throws Exception {
    Map<String, Doc> all = new LinkedHashMap<>();
    all.put(doc.module(), doc);
    if (extraModules != null) {
      all.putAll(extraModules);
    }
    Admission admission = new Admission(all);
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

  private static Doc docOf(String module, List<BindGroup> groups, Map<String, Constructor> ctors,
      Map<String, External> externals) {
    return new Doc("u", module, List.of(), new ArrayList<Item>(groups), ctors,
        Map.of(), externals,
        new Interface("aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", Map.of()));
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
      check("w33e: " + what + " passes Loader.check", true, "");
    } catch (Loader.Rejected rej) {
      check("w33e: " + what + " passes Loader.check", false, String.valueOf(rej));
    }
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

  private static Info linkEntry(Map<String, byte[]> files, String module, String entry, int arity,
      List<String> argReps, List<String> resultReps) throws Exception {
    return new Linker(files).link(module, entry, arity, argReps, resultReps);
  }

  private static Map<String, byte[]> filesOf(String className, byte[] bytes, Codegen cg,
      List<Admission.Verdict> order) throws Exception {
    Map<String, byte[]> files = new LinkedHashMap<>();
    files.put(className + ".class", bytes);
    files.put(className + ".link.json",
        cg.manifest(order).getBytes(java.nio.charset.StandardCharsets.UTF_8));
    return files;
  }

  private static int pump(Fiber f) {
    int status = Dispatcher.run(f);
    while (status == Abi.YIELD) {
      status = Dispatcher.run(f);
    }
    return status;
  }

  private static int runToDone(Fiber f) {
    int status = pump(f);
    if (status != Abi.DONE) {
      throw new IllegalStateException(
          "expected DONE, got " + status + " fault=" + f.faultMessage());
    }
    return status;
  }

  private static Fiber runWith(Info info, long[] words, Object[] refs) throws Exception {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
    if (!f.reserve(4, 8)) {
      throw new IllegalStateException("reserve: " + f.faultMessage());
    }
    f.pushInfo(Stop.frame(0, 1));
    for (int i = 0; i < words.length; i++) {
      f.w[i] = words[i];
    }
    for (int i = 0; i < refs.length; i++) {
      f.r[i] = refs[i];
    }
    f.next = info;
    runToDone(f);
    return f;
  }

  private static int specialTop(Fiber f) {
    try {
      Field fld = Fiber.class.getDeclaredField("specialTop");
      fld.setAccessible(true);
      return fld.getInt(f);
    } catch (ReflectiveOperationException e) {
      throw new IllegalStateException(e);
    }
  }

  // ------------------------------------------------------------ RTS fixtures

  private static Info intBoxInfo() {
    return Info.constructor("I#", 1, new byte[] {Abi.REP_INT});
  }

  private static Con intCon(long v) {
    return Con.make(intBoxInfo(), new long[] {v}, new Object[0]);
  }

  private static Fiber freshFiber() {
    return new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
  }

  private static long conWord(Object o) {
    if (!(o instanceof Con c)) {
      throw new IllegalStateException("expected Con, got " + o);
    }
    return c.word(0);
  }

  /**
   * Zero-slot return point recording whatever the dispatcher delivers. Like
   * every generated return block, it pops its own frame on entry.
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

  /**
   * One-shot driver mimicking the generated {@code CaseE} slow path: pushes
   * the return frame, records the depth, and calls {@link Thunk#forceDirect}.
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
      this.entry = Info.block(this, 0, Abi.FUNCTION, "w33e-force-driver", 0, 0, 0, 0);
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

  // --------------------------------------------- Pillar 1: stream CONTINUEs

  /**
   * Stream head: runs once, then tail-jumps via {@code CONTINUE} to the mid
   * step. Mirrors an {@code efdtInt} tail ({@code f.next = infos[k]} plus
   * {@code return CONTINUE}).
   */
  private static final class StreamHead extends Code {
    int runs;
    final Info mid;
    private final Info entry;

    StreamHead(Info mid) {
      this.mid = mid;
      this.entry = Info.thunk(this, 0, "w33e-stream-head");
    }

    Info entry() {
      return entry;
    }

    @Override
    public int run(int label, Fiber f) {
      runs++;
      f.next = mid;
      return Abi.CONTINUE;
    }

    @Override
    public Info info(int label) {
      return entry;
    }
  }

  /** Stream mid: runs once, then tail-jumps via {@code CONTINUE} to the tail. */
  private static final class StreamMid extends Code {
    int runs;
    boolean jamGate;
    final Info tail;
    private final Info entry;

    StreamMid(Info tail) {
      this.tail = tail;
      this.entry = Info.thunk(this, 0, "w33e-stream-mid");
    }

    Info entry() {
      return entry;
    }

    @Override
    public int run(int label, Fiber f) {
      runs++;
      if (jamGate) {
        f.skipAsyncPoll = true;
      }
      f.next = tail;
      return Abi.CONTINUE;
    }

    @Override
    public Info info(int label) {
      return entry;
    }
  }

  /** Stream tail: runs once, delivering the final value with {@code RETURN}. */
  private static final class StreamTail extends Code {
    final Object value;
    int runs;
    private final Info entry;

    StreamTail(Object value, String name) {
      this.value = value;
      this.entry = Info.thunk(this, 0, name);
    }

    Info entry() {
      return entry;
    }

    @Override
    public int run(int label, Fiber f) {
      runs++;
      f.skipAsyncPoll = false;
      f.r[0] = value;
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return entry;
    }
  }

  private record Stream(Thunk thunk, StreamHead head, StreamMid mid, StreamTail tail) {}

  private static Stream streamThunk(Object value, String name) {
    StreamTail tail = new StreamTail(value, name + "-tail");
    StreamMid mid = new StreamMid(tail.entry());
    StreamHead head = new StreamHead(mid.entry());
    return new Stream(Thunk.of0(head.entry()), head, mid, tail);
  }

  private static void checkClean(String name, Fiber f) {
    check("w33e: " + name + " leaves ref depth zero", f.stackDepthRefs() == 0,
        "refs=" + f.stackDepthRefs());
    check("w33e: " + name + " leaves word depth zero", f.stackDepthWords() == 0,
        "words=" + f.stackDepthWords());
    check("w33e: " + name + " leaves direct depth zero", f.directDepth == 0,
        "directDepth=" + f.directDepth);
  }

  /**
   * Pillar 1: a two-hop {@code CONTINUE} stream forced via
   * {@link Thunk#forceDirect} completes inline ({@code MIN_VALUE}) with the
   * exact value, publishing once; a second force shares without re-running.
   */
  private static void forceDirectStreamContinue() {
    try {
      Stream s = streamThunk(intCon(42), "w33e-fd");
      ReturnSink sink = new ReturnSink("w33e-fd-ret");
      ForceDriver d = new ForceDriver(s.thunk(), sink.frame);
      int status = driveToDone(d);
      check("w33e: stream force reaches DONE", status == Abi.DONE, "status=" + status);
      check("w33e: stream force completes inline",
          isFast() ? d.lastStatus == Integer.MIN_VALUE : d.lastStatus != Integer.MIN_VALUE,
          "status=" + d.lastStatus);
      if (isFast()) {
        check("w33e: stream force publishes 42",
            d.minValues.size() == 1 && conWord(d.minValues.get(0)) == 42L,
            "min=" + d.minValues);
      } else {
        check("w33e: stream force delivers 42",
            sink.delivered.size() == 1 && conWord(sink.delivered.get(0)) == 42L,
            "delivered=" + sink.delivered);
      }
      check("w33e: stream head runs once", s.head().runs == 1, "runs=" + s.head().runs);
      check("w33e: stream mid runs once", s.mid().runs == 1, "runs=" + s.mid().runs);
      check("w33e: stream tail runs once", s.tail().runs == 1, "runs=" + s.tail().runs);
      Object settled = s.thunk().unwrapWhnfOrNull();
      check("w33e: stream thunk publishes 42",
          settled instanceof Con && conWord(settled) == 42L, "settled=" + settled);
      ReturnSink sink2 = new ReturnSink("w33e-fd-ret2");
      ForceDriver d2 = new ForceDriver(s.thunk(), sink2.frame);
      int status2 = driveToDone(d2);
      check("w33e: second stream force reaches DONE", status2 == Abi.DONE,
          "status=" + status2);
      check("w33e: second stream force never re-runs the body",
          s.head().runs == 1 && s.mid().runs == 1 && s.tail().runs == 1,
          "head=" + s.head().runs + " mid=" + s.mid().runs + " tail=" + s.tail().runs);
    } catch (Throwable t) {
      check("w33e: forceDirect stream", false, String.valueOf(t));
    }
  }

  /** Driver for {@link Thunk#enterForCaseReturn} over a stream thunk. */
  private static final class CaseDriver extends Code {
    final Thunk scrut;
    final ReturnSink sink;
    final Info entry;
    int lastStatus = -999;

    CaseDriver(Thunk scrut, ReturnSink sink) {
      this.scrut = scrut;
      this.sink = sink;
      this.entry = Info.block(this, 0, Abi.FUNCTION, "w33e-case-driver", 0, 0, 0, 0);
    }

    @Override
    public int run(int label, Fiber f) {
      if (!f.reserve(0, 1)) {
        return f.reserveFailed();
      }
      f.pushInfo(sink.frame);
      int st = Thunk.enterForCaseReturn(f, scrut);
      lastStatus = st;
      return st;
    }

    @Override
    public Info info(int label) {
      return entry;
    }
  }

  /**
   * Pillar 1: a two-hop {@code CONTINUE} stream forced via
   * {@link Thunk#enterForCaseReturn} returns {@code RETURN} with the exact
   * value and the caller's return frame intact.
   */
  private static void enterForCaseReturnContinue() {
    try {
      Stream s = streamThunk(intCon(7), "w33e-ec");
      ReturnSink sink = new ReturnSink("w33e-ec-ret");
      CaseDriver d = new CaseDriver(s.thunk(), sink);
      Fiber f = freshFiber();
      if (!f.reserve(4, 8)) {
        throw new IllegalStateException("reserve: " + f.faultMessage());
      }
      f.pushInfo(Stop.frame(0, 1));
      f.next = d.entry;
      int status = runToDone(f);
      check("w33e: case-enter stream reaches DONE", status == Abi.DONE, "status=" + status);
      check("w33e: case-enter stream returns RETURN",
          isFast() ? d.lastStatus == Abi.RETURN : d.lastStatus == Abi.ENTER,
          "status=" + d.lastStatus);
      check("w33e: case-enter stream delivers 7",
          sink.delivered.size() == 1 && conWord(sink.delivered.get(0)) == 7L,
          "delivered=" + sink.delivered);
      check("w33e: case-enter stream runs every step once",
          s.head().runs == 1 && s.mid().runs == 1 && s.tail().runs == 1,
          "head=" + s.head().runs + " mid=" + s.mid().runs + " tail=" + s.tail().runs);
      check("w33e: case-enter leaves specialTop clean", specialTop(f) == 0,
          "specialTop=" + specialTop(f));
      checkClean("case-enter stream", f);
    } catch (Throwable t) {
      check("w33e: enterForCaseReturn stream", false, String.valueOf(t));
    }
  }

  /** Constant function probe returning a preset value. */
  private static final class ConstCode extends Code {
    final Object value;
    private final Info entry;

    ConstCode(Object value, String name) {
      this.value = value;
      this.entry = Info.block(this, 0, Abi.FUNCTION, name, 0, 0, 0, 0);
    }

    Info entry() {
      return entry;
    }

    @Override
    public int run(int label, Fiber f) {
      f.r[0] = value;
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

    NopCode(String name) {
      this.entry = Info.block(this, 0, Abi.PAP, name, 0, 0, 0, 0);
    }

    NopCode(String name, int kind, int formalArity, int wordArgs, int refArgs) {
      this.entry = Info.blockWithFormal(
          this, 0, kind, name, wordArgs, refArgs, formalArity, 0, 0);
    }

    @Override
    public int run(int label, Fiber f) {
      return f.fault("w33e-nop ran");
    }

    @Override
    public Info info(int label) {
      return entry;
    }
  }

  /** Driver for {@link Thunk#forceForApplyDirect} over a Pap-valued stream. */
  private static final class ApplyForceDriver extends Code {
    final Thunk root;
    final Info top;
    final Info entry;
    final List<Object> minValues = new ArrayList<>();
    int lastStatus = -999;

    ApplyForceDriver(Thunk root) {
      this.root = root;
      this.top = ApplyFrame.ref();
      this.entry = Info.block(this, 0, Abi.FUNCTION, "w33e-apply-driver", 0, 0, 0, 0);
    }

    @Override
    public int run(int label, Fiber f) {
      if (!f.reserve(0, 3)) {
        return f.reserveFailed();
      }
      // Mirror the real Apply caller: the target rides in r[0] under the
      // pushed ApplyFrame, so a declined ENTER re-enters it normally.
      f.r[0] = root;
      f.pushR(intCon(0));
      f.pushInfo(top);
      int depth = f.stackDepthRefs();
      int st = Thunk.forceForApplyDirect(f, root, top, depth);
      lastStatus = st;
      if (st == Integer.MIN_VALUE) {
        minValues.add(f.r[0]);
        f.popFrame(top);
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
   * Pillar 1: a two-hop {@code CONTINUE} stream resolving to a {@code Pap},
   * forced via {@link Thunk#forceForApplyDirect}, completes inline
   * ({@code MIN_VALUE}) with the exact function value, leaving the
   * caller's {@code ApplyFrame} for the caller to pop.
   */
  private static void forceForApplyDirectContinue() {
    try {
      NopCode nop = new NopCode("w33e-papdesc");
      ConstCode fun = new ConstCode(intCon(98), "w33e-applyfun");
      Pap pap = Pap.of0(nop.entry, fun.entry(), 1);
      Stream s = streamThunk(pap, "w33e-fa");
      ApplyForceDriver d = new ApplyForceDriver(s.thunk());
      Fiber f = freshFiber();
      if (!f.reserve(4, 8)) {
        throw new IllegalStateException("reserve: " + f.faultMessage());
      }
      f.pushInfo(Stop.frame(0, 1));
      ReturnSink sink = new ReturnSink("w33e-fa-ret");
      f.pushInfo(sink.frame);
      f.next = d.entry;
      int status = runToDone(f);
      check("w33e: apply-force stream reaches DONE", status == Abi.DONE, "status=" + status);
      check("w33e: apply-force stream completes inline",
          isFast() ? d.lastStatus == Integer.MIN_VALUE : d.lastStatus == Abi.ENTER,
          "status=" + d.lastStatus);
      if (isFast()) {
        check("w33e: apply-force stream publishes the Pap",
            d.minValues.size() == 1 && d.minValues.get(0) == pap, "min=" + d.minValues);
        check("w33e: apply-force stream delivers the Pap",
            sink.delivered.size() == 1 && sink.delivered.get(0) == pap,
            "delivered=" + sink.delivered);
      } else {
        check("w33e: slow apply-force still applies to 98",
            sink.delivered.size() == 1 && conWord(sink.delivered.get(0)) == 98L,
            "delivered=" + sink.delivered);
      }
      check("w33e: apply-force stream runs every step once",
          s.head().runs == 1 && s.mid().runs == 1 && s.tail().runs == 1,
          "head=" + s.head().runs + " mid=" + s.mid().runs + " tail=" + s.tail().runs);
      check("w33e: apply-force leaves specialTop clean", specialTop(f) == 0,
          "specialTop=" + specialTop(f));
    } catch (Throwable t) {
      check("w33e: forceForApplyDirect stream", false, String.valueOf(t));
    }
  }

  /** Direct-entry function probes behind the {@code ApplyBootstrap} Pap checks. */
  private static int refFunEntry(Fiber f, Object a) {
    f.r[0] = intCon(conWord(a) + 1);
    return Abi.RETURN;
  }

  private static int wordFunEntry(Fiber f, long a, long b) {
    f.r[0] = intCon(a + b);
    return Abi.RETURN;
  }

  private static int voidFunEntry(Fiber f) {
    f.r[0] = intCon(42);
    return Abi.RETURN;
  }

  private static MethodHandle staticEntry(String name, MethodType type) {
    try {
      return MethodHandles.lookup().findStatic(
          Wave33EStreamForceAndGuardedOptEvalCheck.class, name, type);
    } catch (ReflectiveOperationException e) {
      throw new IllegalStateException(e);
    }
  }

  private static MethodHandle codeHandle(Code code) {
    try {
      MethodHandle mh = MethodHandles.lookup().findVirtual(Code.class, "run",
          MethodType.methodType(int.class, int.class, Fiber.class));
      return MethodHandles.insertArguments(mh.bindTo(code), 0, 0);
    } catch (ReflectiveOperationException e) {
      throw new IllegalStateException(e);
    }
  }

  private static Method bootstrapMethod(String name, Class<?>... params) {
    try {
      Method m = Class.forName("ghcjvm.rts.ApplyBootstrap").getDeclaredMethod(name, params);
      m.setAccessible(true);
      return m;
    } catch (ReflectiveOperationException e) {
      throw new IllegalStateException(e);
    }
  }

  /**
   * Pillar 1: the three {@code ApplyBootstrap} direct-thunk forcers drain a
   * {@code CONTINUE} stream through the bounded loop, publish the exact
   * value, and complete through the direct entry without re-running.
   */
  private static void applyBootstrapDirectThunks() {
    try {
      NopCode nop = new NopCode("w33e-bpapdesc");
      NopCode refFun = new NopCode("w33e-reffun", Abi.FUNCTION, 1, 0, 1);
      NopCode wordFun = new NopCode("w33e-wordfun", Abi.FUNCTION, 2, 2, 0);
      NopCode voidFun = new NopCode("w33e-voidfun", Abi.FUNCTION, 1, 0, 0);
      // Ref lane: Pap.of0 (0 words, 0 refs, one arg left).
      {
        Pap pap = Pap.of0(nop.entry, refFun.entry, 1);
        Stream s = streamThunk(pap, "w33e-bref");
        Fiber f = freshFiber();
        if (!f.reserve(0, 8)) {
          throw new IllegalStateException("reserve: " + f.faultMessage());
        }
        Method m = bootstrapMethod("directThunkRef", Fiber.class, Object.class, Object.class,
            Info.class, MethodHandle.class, Info.class, int.class, int.class, MethodHandle.class);
        Object arg = intCon(41);
        MethodHandle funMh = staticEntry("refFunEntry",
            MethodType.methodType(int.class, Fiber.class, Object.class));
        int st = (int) m.invoke(null, f, s.thunk(), arg, s.head().entry(), codeHandle(s.head()),
            refFun.entry, 0, 0, funMh);
        check("w33e: directThunkRef drains CONTINUE and returns",
            isFast() ? st == Abi.RETURN : st == Abi.ENTER, "status=" + st);
        if (isFast()) {
          check("w33e: directThunkRef computes 42", conWord(f.r[0]) == 42L,
              "r0=" + f.r[0]);
          check("w33e: directThunkRef runs the stream once",
              s.head().runs == 1 && s.mid().runs == 1 && s.tail().runs == 1,
              "head=" + s.head().runs + " mid=" + s.mid().runs + " tail=" + s.tail().runs);
          Object settled = s.thunk().unwrapWhnfOrNull();
          check("w33e: directThunkRef publishes the Pap", settled == pap,
              "settled=" + settled);
          check("w33e: directThunkRef leaves stack clean", f.stackDepthRefs() == 0,
              "refs=" + f.stackDepthRefs());
        } else {
          check("w33e: directThunkRef stages ApplyFrame on ENTER", f.stackDepthRefs() == 2,
              "refs=" + f.stackDepthRefs());
        }
        check("w33e: directThunkRef leaves specialTop clean", specialTop(f) == 0,
            "specialTop=" + specialTop(f));
        check("w33e: directThunkRef leaves direct depth zero", f.directDepth == 0,
            "directDepth=" + f.directDepth);
      }
      // Word lane: Pap.ofW1 (1 word captured, one word arg left).
      {
        Pap pap = Pap.ofW1(nop.entry, wordFun.entry, 40L, new byte[] {Abi.REP_INT}, 1);
        Stream s = streamThunk(pap, "w33e-bword");
        Fiber f = freshFiber();
        if (!f.reserve(1, 8)) {
          throw new IllegalStateException("reserve: " + f.faultMessage());
        }
        Method m = bootstrapMethod("directThunkWord", Fiber.class, Object.class, long.class,
            Info.class, MethodHandle.class, Info.class, int.class, int.class, MethodHandle.class);
        MethodHandle funMh = staticEntry("wordFunEntry",
            MethodType.methodType(int.class, Fiber.class, long.class, long.class));
        int st = (int) m.invoke(null, f, s.thunk(), 2L, s.head().entry(), codeHandle(s.head()),
            wordFun.entry, 1, 0, funMh);
        check("w33e: directThunkWord drains CONTINUE and returns",
            isFast() ? st == Abi.RETURN : st == Abi.ENTER, "status=" + st);
        if (isFast()) {
          check("w33e: directThunkWord computes 42", conWord(f.r[0]) == 42L,
              "r0=" + f.r[0]);
          check("w33e: directThunkWord runs the stream once",
              s.head().runs == 1 && s.mid().runs == 1 && s.tail().runs == 1,
              "head=" + s.head().runs + " mid=" + s.mid().runs + " tail=" + s.tail().runs);
          Object settled = s.thunk().unwrapWhnfOrNull();
          check("w33e: directThunkWord publishes the Pap", settled == pap,
              "settled=" + settled);
          check("w33e: directThunkWord leaves stack clean",
              f.stackDepthRefs() == 0 && f.stackDepthWords() == 0,
              "refs=" + f.stackDepthRefs() + " words=" + f.stackDepthWords());
        } else {
          check("w33e: directThunkWord stages ApplyFrame on ENTER",
              f.stackDepthRefs() == 1 && f.stackDepthWords() == 1,
              "refs=" + f.stackDepthRefs() + " words=" + f.stackDepthWords());
        }
        check("w33e: directThunkWord leaves specialTop clean", specialTop(f) == 0,
            "specialTop=" + specialTop(f));
        check("w33e: directThunkWord leaves direct depth zero", f.directDepth == 0,
            "directDepth=" + f.directDepth);
      }
      // Void lane: Pap.of0 saturated by a void call.
      {
        Pap pap = Pap.of0(nop.entry, voidFun.entry, 1);
        Stream s = streamThunk(pap, "w33e-bvoid");
        Fiber f = freshFiber();
        if (!f.reserve(0, 8)) {
          throw new IllegalStateException("reserve: " + f.faultMessage());
        }
        Method m = bootstrapMethod("directThunkVoid", Fiber.class, Object.class,
            Info.class, MethodHandle.class, Info.class, int.class, int.class, MethodHandle.class);
        MethodHandle funMh = staticEntry("voidFunEntry",
            MethodType.methodType(int.class, Fiber.class));
        int st = (int) m.invoke(null, f, s.thunk(), s.head().entry(), codeHandle(s.head()),
            voidFun.entry, 0, 0, funMh);
        check("w33e: directThunkVoid drains CONTINUE and returns",
            isFast() ? st == Abi.RETURN : st == Abi.ENTER, "status=" + st);
        if (isFast()) {
          check("w33e: directThunkVoid computes 42", conWord(f.r[0]) == 42L,
              "r0=" + f.r[0]);
          check("w33e: directThunkVoid runs the stream once",
              s.head().runs == 1 && s.mid().runs == 1 && s.tail().runs == 1,
              "head=" + s.head().runs + " mid=" + s.mid().runs + " tail=" + s.tail().runs);
          Object settled = s.thunk().unwrapWhnfOrNull();
          check("w33e: directThunkVoid publishes the Pap", settled == pap,
              "settled=" + settled);
          check("w33e: directThunkVoid leaves stack clean", f.stackDepthRefs() == 0,
              "refs=" + f.stackDepthRefs());
        } else {
          check("w33e: directThunkVoid stages ApplyFrame on ENTER", f.stackDepthRefs() == 1,
              "refs=" + f.stackDepthRefs());
        }
        check("w33e: directThunkVoid leaves specialTop clean", specialTop(f) == 0,
            "specialTop=" + specialTop(f));
        check("w33e: directThunkVoid leaves direct depth zero", f.directDepth == 0,
            "directDepth=" + f.directDepth);
      }
    } catch (Throwable t) {
      check("w33e: ApplyBootstrap direct thunks", false, String.valueOf(t));
    }
  }

  /** Direct {@code catch#} handler recording its payload. */
  private static final class CatchHandler extends Code {
    final List<Object> caught = new ArrayList<>();
    private final Info entry;

    CatchHandler() {
      this.entry = Info.block(this, 0, Abi.FUNCTION, "w33e-catch", 0, 0, 0, 0);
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
   * Pillar 1: with a {@code CatchFrame} live below on the stack, a direct
   * force that pops its {@code ThunkUpdate} frame leaves no stale
   * side-stack entry ({@code specialTop} drops back to the live catch).
   */
  private static void catchFrameSpecialClean() {
    try {
      Stream s = streamThunk(intCon(11), "w33e-cf");
      CatchHandler handler = new CatchHandler();
      ReturnSink sink = new ReturnSink("w33e-cf-ret");
      ForceDriver d = new ForceDriver(s.thunk(), sink.frame);
      Fiber f = freshFiber();
      if (!f.reserve(4, 8)) {
        throw new IllegalStateException("reserve: " + f.faultMessage());
      }
      f.pushInfo(Stop.frame(0, 1));
      if (!CatchFrame.push(f, handler.entry, Abi.UNMASKED)) {
        throw new IllegalStateException("catch push: " + f.faultMessage());
      }
      f.pushInfo(sink.frame);
      int before = specialTop(f);
      f.pushInfo(d.ret);
      int depth = f.stackDepthRefs();
      int st = Thunk.forceDirect(f, s.thunk(), d.ret, depth);
      check("w33e: catch-nested force completes inline",
          isFast() ? st == Integer.MIN_VALUE : st == Abi.ENTER, "status=" + st);
      if (isFast()) {
        check("w33e: catch-nested force publishes 11", conWord(f.r[0]) == 11L,
            "r0=" + f.r[0]);
        f.popFrame(sink.frame);
      }
      check("w33e: catch-nested force keeps only the live catch",
          specialTop(f) == before, "specialTop=" + specialTop(f) + " before=" + before);
      if (isFast()) {
        check("w33e: catch-nested stream runs every step once",
            s.head().runs == 1 && s.mid().runs == 1 && s.tail().runs == 1,
            "head=" + s.head().runs + " mid=" + s.mid().runs + " tail=" + s.tail().runs);
      } else {
        check("w33e: slow catch-nested force never runs the body",
            s.head().runs == 0 && s.mid().runs == 0 && s.tail().runs == 0,
            "head=" + s.head().runs + " mid=" + s.mid().runs + " tail=" + s.tail().runs);
      }
    } catch (Throwable t) {
      check("w33e: catch frame special clean", false, String.valueOf(t));
    }
  }

  /**
   * Pillar 1: gate bailouts are preserved. A starved-fuel fiber declines the
   * direct lane ({@code ENTER}) yet still delivers the exact value through
   * the normal path; a mid-drain async arming stops the bounded loop with
   * {@code CONTINUE} while every step still runs exactly once.
   */
  private static void gateBailouts() {
    try {
      // Starved fuel declines the direct lane.
      Stream s = streamThunk(intCon(13), "w33e-gf");
      ReturnSink sink = new ReturnSink("w33e-gf-ret");
      ForceDriver d = new ForceDriver(s.thunk(), sink.frame);
      Fiber f = new Fiber(2, 1 << 20, false);
      if (!f.reserve(4, 8)) {
        throw new IllegalStateException("reserve: " + f.faultMessage());
      }
      f.pushInfo(Stop.frame(0, 1));
      f.next = d.entry;
      int status = runToDone(f);
      check("w33e: starved-fuel force reaches DONE", status == Abi.DONE, "status=" + status);
      check("w33e: starved-fuel force declines the direct lane", d.lastStatus == Abi.ENTER,
          "status=" + d.lastStatus);
      check("w33e: starved-fuel force still delivers 13",
          sink.delivered.size() == 1 && conWord(sink.delivered.get(0)) == 13L,
          "delivered=" + sink.delivered);
      // Mid-drain async arming stops the bounded loop.
      Stream s2 = streamThunk(intCon(17), "w33e-ga");
      s2.mid().jamGate = true;
      ReturnSink sink2 = new ReturnSink("w33e-ga-ret");
      ForceDriver d2 = new ForceDriver(s2.thunk(), sink2.frame);
      Fiber f2 = freshFiber();
      if (!f2.reserve(4, 8)) {
        throw new IllegalStateException("reserve: " + f2.faultMessage());
      }
      f2.pushInfo(Stop.frame(0, 1));
      f2.next = d2.entry;
      int status2 = runToDone(f2);
      check("w33e: gate-jammed force reaches DONE", status2 == Abi.DONE, "status=" + status2);
      check("w33e: gate-jammed force stops the drain with CONTINUE",
          isFast() ? d2.lastStatus == Abi.CONTINUE : d2.lastStatus == Abi.ENTER,
          "status=" + d2.lastStatus);
      check("w33e: gate-jammed force still delivers 17",
          sink2.delivered.size() == 1 && conWord(sink2.delivered.get(0)) == 17L,
          "delivered=" + sink2.delivered);
      check("w33e: gate-jammed stream runs every step once",
          s2.head().runs == 1 && s2.mid().runs == 1 && s2.tail().runs == 1,
          "head=" + s2.head().runs + " mid=" + s2.mid().runs + " tail=" + s2.tail().runs);
    } catch (Throwable t) {
      check("w33e: gate bailouts", false, String.valueOf(t));
    }
  }

  // ------------------------------------------------- Pillar 2: OptEval

  private static OptimisticEval.Ctx evalCtx(String selfKey, java.util.Set<String> available,
      java.util.Set<String> evaluated, Map<String, Constructor> ctors,
      java.util.function.Function<String, Ident> ctorOf,
      java.util.function.Function<String, Closure> callees, java.util.Set<String> staticRefs) {
    Map<String, Boolean> refOf = new LinkedHashMap<>();
    for (String k : available) {
      refOf.put(k, Boolean.TRUE);
    }
    return new OptimisticEval.Ctx(selfKey, available, evaluated, refOf, ctorOf, ctors, callees,
        staticRefs, "w33e-site", k -> java.util.Set.of(), (k, i) -> null);
  }

  /** `case x of I# n# -> I# (n# +# 1#)` trees shared by the increment tests. */
  private static CaseE incrementCase(Ident x, Ident caseBinder, Ident nBinder) {
    OpE bump = new OpE(primop("+#"),
        List.of(new VarArg(nBinder), new LitArg(intLit("1"))), INT, null);
    ConE rebuilt = new ConE(intBoxId(), List.of(new VarArg(nBinder)), List.of(INT));
    Alt innerDefault = new Alt("default", null, null, List.of(), rebuilt);
    CaseE inner = new CaseE(bump, localBinder(nBinder, INT),
        new AltType("prim", 0, null, Rep.INT), List.of(innerDefault));
    Alt data = new Alt("data", intBoxId(), null, List.of(localBinder(nBinder, INT)), inner);
    return new CaseE(new App(x, List.of()), localBinder(caseBinder, LIFTED),
        new AltType("alg", 0, null, null), List.of(data));
  }

  /**
   * Pillar 2: a statically proven `case x of I# n# -> I# (n# +# 1#)` is
   * unconditionally Tier-1 eager, and compiles with zero {@code Thunk}
   * allocation.
   */
  private static void staticProvenIncrementEager() {
    try {
      Map<String, Constructor> ctors = new LinkedHashMap<>();
      ctors.put(intBoxId().key(), intBoxCtor());
      Ident x = lid("w33e-s-x");
      Ident cb = lid("w33e-s-c");
      Ident n = lid("w33e-s-n");
      CaseE body = incrementCase(x, cb, n);
      OptimisticEval.Ctx ctx = evalCtx("w33e-s-t", java.util.Set.of(x.key()),
          java.util.Set.of(x.key()), ctors, k -> k.equals(x.key()) ? intBoxId() : null,
          key -> null, java.util.Set.of());
      OptimisticEval.Decision d = OptimisticEval.classify(body, ctx);
      check("w33e: proven increment classifies eager", d.eager(), d.reason());
      check("w33e: proven increment is unconditional tier1",
          d.outcome() == OptimisticEval.Outcome.EAGER_TIER1
              && d.reason().equals("tier1:total-tree") && d.runtimeGuards().isEmpty(),
          d.reason() + " guards=" + d.runtimeGuards());
      // End to end: `go d = let x = I# 41 in let t = <increment> in t`.
      Ident xid = lid("w33e-s-bx");
      Ident tid = lid("w33e-s-bt");
      Ident dummy = lid("w33e-s-d");
      ConE box41 = new ConE(intBoxId(), List.of(new LitArg(intLit("41"))), List.of(INT));
      Bind bx = new Bind(localBinder(xid, LIFTED),
          new Closure("updatable", "none", List.of(), List.of(), box41, LIFTED, false));
      CaseE tBody = new CaseE(new App(xid, List.of()), localBinder(cb, LIFTED),
          new AltType("alg", 0, null, null),
          List.of(new Alt("data", intBoxId(), null, List.of(localBinder(n, INT)),
              new CaseE(new OpE(primop("+#"),
                  List.of(new VarArg(n), new LitArg(intLit("1"))), INT, null),
                  localBinder(n, INT), new AltType("prim", 0, null, Rep.INT),
                  List.of(new Alt("default", null, null, List.of(),
                      new ConE(intBoxId(), List.of(new VarArg(n)), List.of(INT))))))));
      Bind bt = new Bind(localBinder(tid, LIFTED),
          new Closure("updatable", "none", List.of(), List.of(), tBody, LIFTED, false));
      Bind go = fun(gid("u", "W33E", "goStatic"), List.of(localBinder(dummy, LIFTED)), LIFTED,
          new LetE(false, false, List.of(bx),
              new LetE(false, false, List.of(bt), new App(tid, List.of()))));
      Doc doc = docOf("W33E", List.of(new BindGroup(false, List.of(go))), ctors, Map.of());
      Compiled c = compileDoc(doc, Map.of());
      checkLoader(c, "proven increment module");
      check("w33e: proven increment site is unconditional",
          siteReason(c, "W33E", "w33e-s-bt").equals("tier1:total-tree"),
          siteReason(c, "W33E", "w33e-s-bt"));
      check("w33e: proven increment allocates no Thunk", !allocatesThunk(c.bytes()),
          "found Thunk allocation");
      Info goInfo = linkEntry(filesOf(c.cg().className, c.bytes(), c.cg(), c.order()),
          "W33E", "goStatic", 1, List.of("lifted"), List.of("lifted"));
      Fiber f = runWith(goInfo, new long[0], new Object[] {intCon(0)});
      check("w33e: proven increment computes 42", conWord(f.r[0]) == 42L,
          "r0=" + f.r[0]);
    } catch (Throwable t) {
      check("w33e: static proven increment", false, String.valueOf(t));
    }
  }

  /** Thunk body counting runs, then raising (never runs on the guard-miss path). */
  private static final class RaiseCountingBody extends Code {
    final HsException ex;
    int runs;
    private final Info entry;

    RaiseCountingBody(HsException ex, String name) {
      this.ex = ex;
      this.entry = Info.thunk(this, 0, name);
    }

    Info entry() {
      return entry;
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
   * Pillar 2: `let t = case ipv of I# n# -> I# (n# +# 1#)` with an outer
   * formal scrutinee is Tier-1 eager behind one {@code ConGuard}. A linked
   * {@code I# 41} evaluates straight to {@code I# 42}; an unevaluated
   * raising thunk in a lazy pair position allocates the fallback
   * {@code Thunk} and delivers without forcing (bottom preserved).
   */
  private static void guardedWhnfEndToEnd() {
    try {
      Map<String, Constructor> ctors = new LinkedHashMap<>();
      ctors.put(intBoxId().key(), intBoxCtor());
      Ident ipv = lid("w33e-g-ipv");
      Ident cb = lid("w33e-g-c");
      Ident n = lid("w33e-g-n");
      CaseE body = incrementCase(ipv, cb, n);
      OptimisticEval.Ctx ctx = evalCtx("w33e-g-t", java.util.Set.of(ipv.key()),
          java.util.Set.of(), ctors, k -> null, key -> null, java.util.Set.of());
      OptimisticEval.Decision d = OptimisticEval.classify(body, ctx);
      check("w33e: guarded increment classifies eager", d.eager(), d.reason());
      check("w33e: guarded increment carries one con guard",
          d.outcome() == OptimisticEval.Outcome.EAGER_TIER1
              && d.reason().equals("tier1:guarded-whnf")
              && d.runtimeGuards().size() == 1
              && d.runtimeGuards().get(0).var().key().equals(ipv.key())
              && d.runtimeGuards().get(0).conOrNull() != null
              && d.runtimeGuards().get(0).conOrNull().key().equals(intBoxId().key()),
          d.reason() + " guards=" + d.runtimeGuards());
      // End to end: builder plus two consumers in one module.
      Ident mkW = lid("w33e-g-w");
      Bind mkIBox = fun(gid("u", "W33E", "mkIBox"), List.of(localBinder(mkW, INT)), LIFTED,
          new ConE(intBoxId(), List.of(new VarArg(mkW)), List.of(INT)));
      Ident tid = lid("w33e-g-t");
      Bind tBind = thunk(localBinder(tid, LIFTED), incrementCase(ipv, cb, n));
      Bind goPos = fun(gid("u", "W33E", "goPos"), List.of(localBinder(ipv, LIFTED)), LIFTED,
          new LetE(false, false, List.of(tBind), new App(tid, List.of())));
      Ident base = lid("w33e-g-base");
      Ident pairId = conIdent("u", "W33E", "MkPair");
      Constructor pairCtor =
          new Constructor(pairId, null, 1, 2, List.of(Rep.LIFTED, Rep.LIFTED), null);
      ctors.put(pairId.key(), pairCtor);
      Bind goBot = fun(gid("u", "W33E", "goBot"),
          List.of(localBinder(ipv, LIFTED), localBinder(base, LIFTED)), LIFTED,
          new LetE(false, false, List.of(tBind),
              new ConE(pairId, List.of(new VarArg(base), new VarArg(tid)),
                  List.of(LIFTED, LIFTED))));
      Doc doc = docOf("W33E",
          List.of(new BindGroup(false, List.of(mkIBox, goPos, goBot))), ctors, Map.of());
      Compiled c = compileDoc(doc, Map.of());
      checkLoader(c, "guarded increment module");
      check("w33e: guarded increment site pins guarded-whnf",
          siteReason(c, "W33E", "w33e-g-t").contains("guarded-whnf"),
          siteReason(c, "W33E", "w33e-g-t"));
      check("w33e: guarded increment keeps a lazy fallback",
          allocatesThunk(c.bytes()), "no Thunk allocation");
      Map<String, byte[]> files = filesOf(c.cg().className, c.bytes(), c.cg(), c.order());
      Linker linkerPos = new Linker(files);
      Info[] pairPos = linkerPos.linkUnion("W33E", "mkIBox", 1, List.of("int"),
          List.of("lifted"), "W33E", "goPos", 1, List.of("lifted"), List.of("lifted"));
      Fiber built = runWith(pairPos[0], new long[] {41L}, new Object[0]);
      Fiber pos = runWith(pairPos[1], new long[0], new Object[] {built.r[0]});
      check("w33e: guarded increment computes 42 directly",
          pos.r[0] instanceof Con && conWord(pos.r[0]) == 42L, "r0=" + pos.r[0]);
      Linker linkerBot = new Linker(files);
      Info[] pairBot = linkerBot.linkUnion("W33E", "mkIBox", 1, List.of("int"),
          List.of("lifted"), "W33E", "goBot", 2, List.of("lifted", "lifted"),
          List.of("lifted"));
      Fiber built2 = runWith(pairBot[0], new long[] {41L}, new Object[0]);
      Fiber bot = runWith(pairBot[1], new long[0], new Object[] {built2.r[0], intCon(99)});
      check("w33e: guarded pair carries 99",
          bot.r[0] instanceof Con b && b.ref(0) instanceof Con c99 && conWord(c99) == 99L,
          "r0=" + bot.r[0]);
      check("w33e: guarded pair holds I# 42",
          bot.r[0] instanceof Con b2 && b2.ref(1) instanceof Con c42 && conWord(c42) == 42L,
          "r0=" + bot.r[0]);
      RaiseCountingBody boom =
          new RaiseCountingBody(new HsException(HsException.USER, intCon(7)), "w33e-boom");
      Thunk divThunk = Thunk.of0(boom.entry());
      Fiber botLazy = runWith(pairBot[1], new long[0], new Object[] {divThunk, intCon(99)});
      check("w33e: bottom preserved under a lazy scrutinee",
          botLazy.r[0] instanceof Con bl && bl.ref(0) instanceof Con c0 && conWord(c0) == 99L
              && bl.ref(1) instanceof Thunk,
          "r0=" + botLazy.r[0]);
      check("w33e: lazy scrutinee never forced", boom.runs == 0, "runs=" + boom.runs);
    } catch (Throwable t) {
      check("w33e: guarded WHNF end to end", false, String.valueOf(t));
    }
  }

  /**
   * Pillar 2: a default-only `case e of _ -> y` over two outer formals is
   * Tier-1 eager behind two {@code WhnfGuard}s. Two live boxes copy
   * through; any lazy side falls back to a {@code Thunk} without forcing.
   */
  private static void guardedDefaultOnly() {
    try {
      Map<String, Constructor> ctors = new LinkedHashMap<>();
      ctors.put(intBoxId().key(), intBoxCtor());
      Ident e = lid("w33e-d-e");
      Ident y = lid("w33e-d-y");
      Ident cb = lid("w33e-d-c");
      CaseE body = new CaseE(new App(e, List.of()), localBinder(cb, LIFTED),
          new AltType("alg", 0, null, null),
          List.of(new Alt("default", null, null, List.of(), new App(y, List.of()))));
      OptimisticEval.Ctx ctx = evalCtx("w33e-d-t",
          java.util.Set.of(e.key(), y.key()), java.util.Set.of(), ctors,
          k -> null, key -> null, java.util.Set.of());
      OptimisticEval.Decision d = OptimisticEval.classify(body, ctx);
      check("w33e: default-only classifies eager", d.eager(), d.reason());
      check("w33e: default-only carries two whnf guards",
          d.outcome() == OptimisticEval.Outcome.EAGER_TIER1
              && d.reason().equals("tier1:guarded-whnf") && d.runtimeGuards().size() == 2
              && d.runtimeGuards().stream().allMatch(g -> g.conOrNull() == null),
          d.reason() + " guards=" + d.runtimeGuards());
      Ident mkW = lid("w33e-d-w");
      Ident pairId = conIdent("u", "W33E", "MkPairD");
      Constructor pairCtor =
          new Constructor(pairId, null, 1, 2, List.of(Rep.LIFTED, Rep.LIFTED), null);
      ctors.put(pairId.key(), pairCtor);
      Bind mkIBox = fun(gid("u", "W33E", "mkIBoxD"), List.of(localBinder(mkW, INT)), LIFTED,
          new ConE(intBoxId(), List.of(new VarArg(mkW)), List.of(INT)));
      Ident tid = lid("w33e-d-t");
      Bind tBind = thunk(localBinder(tid, LIFTED), body);
      Bind goD = fun(gid("u", "W33E", "goDefault"),
          List.of(localBinder(e, LIFTED), localBinder(y, LIFTED)), LIFTED,
          new LetE(false, false, List.of(tBind),
              new ConE(pairId, List.of(new VarArg(tid), new VarArg(tid)),
                  List.of(LIFTED, LIFTED))));
      Doc doc = docOf("W33E",
          List.of(new BindGroup(false, List.of(mkIBox, goD))), ctors, Map.of());
      Compiled c = compileDoc(doc, Map.of());
      checkLoader(c, "default-only module");
      check("w33e: default-only site pins guarded-whnf",
          siteReason(c, "W33E", "w33e-d-t").contains("guarded-whnf"),
          siteReason(c, "W33E", "w33e-d-t"));
      Map<String, byte[]> files = filesOf(c.cg().className, c.bytes(), c.cg(), c.order());
      Linker linker = new Linker(files);
      Info[] pair = linker.linkUnion("W33E", "mkIBoxD", 1, List.of("int"), List.of("lifted"),
          "W33E", "goDefault", 2, List.of("lifted", "lifted"), List.of("lifted"));
      Fiber eb = runWith(pair[0], new long[] {10L}, new Object[0]);
      Fiber yb = runWith(pair[0], new long[] {20L}, new Object[0]);
      Fiber both = runWith(pair[1], new long[0], new Object[] {eb.r[0], yb.r[0]});
      check("w33e: default-only copies 20 through",
          both.r[0] instanceof Con dp && dp.ref(0) instanceof Con dc && conWord(dc) == 20L,
          "r0=" + both.r[0]);
      RaiseCountingBody boomE =
          new RaiseCountingBody(new HsException(HsException.USER, intCon(7)), "w33e-boomD");
      Thunk lazyE = Thunk.of0(boomE.entry());
      Fiber lazySide = runWith(pair[1], new long[0], new Object[] {lazyE, yb.r[0]});
      check("w33e: lazy scrutinee falls back to a Thunk",
          lazySide.r[0] instanceof Con lp && lp.ref(0) instanceof Thunk, "r0=" + lazySide.r[0]);
      check("w33e: fallback never forces the scrutinee", boomE.runs == 0,
          "runs=" + boomE.runs);
      RaiseCountingBody boomY =
          new RaiseCountingBody(new HsException(HsException.USER, intCon(8)), "w33e-boomY");
      Thunk lazyY = Thunk.of0(boomY.entry());
      Fiber lazyRes = runWith(pair[1], new long[0], new Object[] {eb.r[0], lazyY});
      check("w33e: lazy result falls back to a Thunk",
          lazyRes.r[0] instanceof Con rp && rp.ref(0) instanceof Thunk, "r0=" + lazyRes.r[0]);
      check("w33e: fallback never forces the result", boomY.runs == 0, "runs=" + boomY.runs);
    } catch (Throwable t) {
      check("w33e: guarded default-only", false, String.valueOf(t));
    }
  }

  /**
   * Pillar 2: `case e of Box3 a b c -> Box3 a b c` over an outer formal is
   * Tier-1 eager behind one {@code ConGuard}; lazy fields are reboxed,
   * never forced.
   */
  private static void guardedBox3Rebuild() {
    try {
      Ident box3Id = conIdent("u", "W33E", "Box3");
      Constructor box3Ctor =
          new Constructor(box3Id, null, 1, 3, List.of(Rep.LIFTED, Rep.LIFTED, Rep.LIFTED), null);
      Map<String, Constructor> ctors = new LinkedHashMap<>();
      ctors.put(box3Id.key(), box3Ctor);
      Ident e = lid("w33e-b-e");
      Ident cb = lid("w33e-b-c");
      Ident a = lid("w33e-b-a");
      Ident b = lid("w33e-b-b");
      Ident cc = lid("w33e-b-c3");
      ConE rebuild = new ConE(box3Id,
          List.of(new VarArg(a), new VarArg(b), new VarArg(cc)),
          List.of(LIFTED, LIFTED, LIFTED));
      Ident pairBId = conIdent("u", "W33E", "MkPairB");
      Constructor pairBCtor =
          new Constructor(pairBId, null, 1, 2, List.of(Rep.LIFTED, Rep.LIFTED), null);
      ctors.put(pairBId.key(), pairBCtor);
      CaseE body = new CaseE(new App(e, List.of()), localBinder(cb, LIFTED),
          new AltType("alg", 0, null, null),
          List.of(new Alt("data", box3Id, null,
              List.of(localBinder(a, LIFTED), localBinder(b, LIFTED),
                  localBinder(cc, LIFTED)),
              rebuild)));
      OptimisticEval.Ctx ctx = evalCtx("w33e-b-t", java.util.Set.of(e.key()),
          java.util.Set.of(), ctors, k -> null, key -> null, java.util.Set.of());
      OptimisticEval.Decision d = OptimisticEval.classify(body, ctx);
      check("w33e: box3 rebuild classifies eager", d.eager(), d.reason());
      check("w33e: box3 rebuild carries one con guard",
          d.outcome() == OptimisticEval.Outcome.EAGER_TIER1
              && d.reason().equals("tier1:guarded-whnf") && d.runtimeGuards().size() == 1
              && d.runtimeGuards().get(0).conOrNull() != null
              && d.runtimeGuards().get(0).conOrNull().key().equals(box3Id.key()),
          d.reason() + " guards=" + d.runtimeGuards());
      Ident fa = lid("w33e-b-fa");
      Ident fb = lid("w33e-b-fb");
      Ident fc = lid("w33e-b-fc");
      Bind mkBox3 = fun(gid("u", "W33E", "mkBox3"),
          List.of(localBinder(fa, LIFTED), localBinder(fb, LIFTED), localBinder(fc, LIFTED)),
          LIFTED, new ConE(box3Id,
              List.of(new VarArg(fa), new VarArg(fb), new VarArg(fc)),
              List.of(LIFTED, LIFTED, LIFTED)));
      Ident tid = lid("w33e-b-t");
      Bind tBind = thunk(localBinder(tid, LIFTED), body);
      Bind goB = fun(gid("u", "W33E", "goBox3"), List.of(localBinder(e, LIFTED)), LIFTED,
          new LetE(false, false, List.of(tBind),
              new ConE(pairBId, List.of(new VarArg(tid), new VarArg(tid)),
                  List.of(LIFTED, LIFTED))));
      Doc doc = docOf("W33E",
          List.of(new BindGroup(false, List.of(mkBox3, goB))), ctors, Map.of());
      Compiled c = compileDoc(doc, Map.of());
      checkLoader(c, "box3 rebuild module");
      check("w33e: box3 rebuild site pins guarded-whnf",
          siteReason(c, "W33E", "w33e-b-t").contains("guarded-whnf"),
          siteReason(c, "W33E", "w33e-b-t"));
      Map<String, byte[]> files = filesOf(c.cg().className, c.bytes(), c.cg(), c.order());
      Linker linker = new Linker(files);
      Info[] pair = linker.linkUnion("W33E", "mkBox3", 3,
          List.of("lifted", "lifted", "lifted"), List.of("lifted"), "W33E", "goBox3", 1,
          List.of("lifted"), List.of("lifted"));
      RaiseCountingBody ra =
          new RaiseCountingBody(new HsException(HsException.USER, intCon(1)), "w33e-fa");
      RaiseCountingBody rb =
          new RaiseCountingBody(new HsException(HsException.USER, intCon(2)), "w33e-fb");
      RaiseCountingBody rc =
          new RaiseCountingBody(new HsException(HsException.USER, intCon(3)), "w33e-fc");
      Thunk ta = Thunk.of0(ra.entry());
      Thunk tb = Thunk.of0(rb.entry());
      Thunk tc = Thunk.of0(rc.entry());
      Fiber built = runWith(pair[0], new long[0], new Object[] {ta, tb, tc});
      Fiber done = runWith(pair[1], new long[0], new Object[] {built.r[0]});
      check("w33e: box3 rebuild keeps every lazy field identical",
          done.r[0] instanceof Con bp && bp.ref(0) instanceof Con r
              && r.ref(0) == ta && r.ref(1) == tb && r.ref(2) == tc,
          "r0=" + done.r[0]);
      check("w33e: box3 rebuild never forces a field",
          ra.runs == 0 && rb.runs == 0 && rc.runs == 0,
          "runs=" + ra.runs + "," + rb.runs + "," + rc.runs);
      RaiseCountingBody boom =
          new RaiseCountingBody(new HsException(HsException.USER, intCon(9)), "w33e-boomB");
      Thunk lazyE = Thunk.of0(boom.entry());
      Fiber lazy = runWith(pair[1], new long[0], new Object[] {lazyE});
      check("w33e: lazy box3 scrutinee falls back to a Thunk",
          lazy.r[0] instanceof Con lbp && lbp.ref(0) instanceof Thunk, "r0=" + lazy.r[0]);
      check("w33e: fallback never forces the scrutinee", boom.runs == 0, "runs=" + boom.runs);
    } catch (Throwable t) {
      check("w33e: guarded box3 rebuild", false, String.valueOf(t));
    }
  }

  /**
   * Pillar 2: a nested {@code LetE} of {@code ConRhs} boxes and an
   * undersaturated same-module {@code Pap} application are Tier-1 eager.
   * Both compile {@link Loader}-clean; the box tree evaluates to the exact
   * value and the partial application builds a one-arg-left {@code Pap}.
   */
  private static void nestedLetEAndPap() {
    try {
      Ident isId = conIdent("ghc-internal", "GHC.Internal.Bignum.Integer", "IS");
      Constructor isCtor = new Constructor(isId, null, 1, 1, INT, null);
      Ident k2Id = conIdent("u", "W33E", "K2");
      Constructor k2Ctor =
          new Constructor(k2Id, null, 1, 2, List.of(Rep.LIFTED, Rep.LIFTED), null);
      Map<String, Constructor> ctors = new LinkedHashMap<>();
      ctors.put(isId.key(), isCtor);
      ctors.put(k2Id.key(), k2Ctor);
      Ident b1 = lid("w33e-n-b1");
      Ident b2 = lid("w33e-n-b2");
      LetE nest = new LetE(false, false,
          List.of(new Bind(localBinder(b1, LIFTED),
              new ConRhs("", isId, List.of(new LitArg(intLit("3"))), List.of())),
              new Bind(localBinder(b2, LIFTED),
                  new ConRhs("", isId, List.of(new LitArg(intLit("4"))), List.of()))),
          new ConE(k2Id, List.of(new VarArg(b1), new VarArg(b2)),
              List.of(LIFTED, LIFTED)));
      OptimisticEval.Ctx nctx = evalCtx("w33e-n-p", java.util.Set.of(), java.util.Set.of(),
          ctors, k -> null, key -> null, java.util.Set.of());
      OptimisticEval.Decision dn = OptimisticEval.classify(nest, nctx);
      check("w33e: nested ConRhs let classifies eager", dn.eager(), dn.reason());
      check("w33e: nested ConRhs let is unconditional tier1",
          dn.outcome() == OptimisticEval.Outcome.EAGER_TIER1
              && dn.reason().equals("tier1:total-tree") && dn.runtimeGuards().isEmpty(),
          dn.reason() + " guards=" + dn.runtimeGuards());
      // Undersaturated Pap: add2 x saturates 1 of 2 formals.
      Ident add2 = gid("u", "W33E", "partialAdd");
      Ident px = lid("w33e-n-x");
      Ident py = lid("w33e-n-y");
      Closure add2Closure = new Closure("reentrant", "none", List.of(),
          List.of(localBinder(px, LIFTED), localBinder(py, LIFTED)), new App(px, List.of()),
          LIFTED, false);
      App partial = new App(add2, List.of(new VarArg(px)));
      OptimisticEval.Ctx pctx = evalCtx("w33e-n-q", java.util.Set.of(px.key()),
          java.util.Set.of(px.key()), ctors, k -> null,
          k -> k.equals(add2.key()) ? add2Closure : null, java.util.Set.of());
      OptimisticEval.Decision dp = OptimisticEval.classify(partial, pctx);
      check("w33e: undersaturated Pap classifies eager", dp.eager(), dp.reason());
      check("w33e: undersaturated Pap is unconditional tier1",
          dp.outcome() == OptimisticEval.Outcome.EAGER_TIER1
              && dp.reason().equals("tier1:total-tree") && dp.runtimeGuards().isEmpty(),
          dp.reason() + " guards=" + dp.runtimeGuards());
      App saturated =
          new App(add2, List.of(new VarArg(px), new VarArg(px)));
      OptimisticEval.Ctx sctx = evalCtx("w33e-n-s", java.util.Set.of(px.key()),
          java.util.Set.of(), ctors, k -> null,
          k -> k.equals(add2.key()) ? add2Closure : null, java.util.Set.of());
      OptimisticEval.Decision ds = OptimisticEval.classify(saturated, sctx);
      check("w33e: saturated call stays lazy", !ds.eager(), ds.reason());
      // End to end: both shapes in one module.
      Ident pid = lid("w33e-n-p");
      Ident qid = lid("w33e-n-q");
      Ident dd = lid("w33e-n-d");
      Ident gx = lid("w33e-n-gx");
      Bind pBind = thunk(localBinder(pid, LIFTED), nest);
      Bind goNest = fun(gid("u", "W33E", "goNest"), List.of(localBinder(dd, LIFTED)), LIFTED,
          new LetE(false, false, List.of(pBind), new App(pid, List.of())));
      Bind add2Bind = new Bind(topBinder(add2, LIFTED), add2Closure);
      Ident qSum = lid("w33e-n-qs");
      Bind qBind = thunk(localBinder(qid, LIFTED),
          new CaseE(new OpE(primop("+#"), List.of(new LitArg(intLit("1")), new LitArg(intLit("2"))),
              INT, null), localBinder(qSum, INT), new AltType("prim", 0, null, Rep.INT),
              List.of(new Alt("default", null, null, List.of(),
                  new App(add2, List.of(new VarArg(gx)))))));
      Bind goPap = fun(gid("u", "W33E", "goPap"), List.of(localBinder(gx, LIFTED)), LIFTED,
          new LetE(false, false, List.of(qBind), new App(qid, List.of())));
      Ident ay = lid("w33e-n-ay");
      Bind goApply = fun(gid("u", "W33E", "goApply"),
          List.of(localBinder(qid, LIFTED), localBinder(ay, LIFTED)), LIFTED,
          new App(qid, List.of(new VarArg(ay))));
      Doc doc = docOf("W33E",
          List.of(new BindGroup(false, List.of(add2Bind, goNest, goPap, goApply))), ctors,
          Map.of());
      Compiled c = compileDoc(doc, Map.of());
      checkLoader(c, "nested let and Pap module");
      check("w33e: nested let site is unconditional",
          siteReason(c, "W33E", "w33e-n-p").equals("tier1:total-tree"),
          siteReason(c, "W33E", "w33e-n-p"));
      check("w33e: pap site is unconditional",
          siteReason(c, "W33E", "w33e-n-q").equals("tier1:total-tree"),
          siteReason(c, "W33E", "w33e-n-q"));
      check("w33e: nested let allocates no Thunk", !allocatesThunk(c.bytes()),
          "found Thunk allocation");
      Map<String, byte[]> files = filesOf(c.cg().className, c.bytes(), c.cg(), c.order());
      Info goNestInfo = linkEntry(files, "W33E", "goNest", 1, List.of("lifted"),
          List.of("lifted"));
      Fiber nestDone = runWith(goNestInfo, new long[0], new Object[] {intCon(0)});
      check("w33e: nested let builds K2(IS 3, IS 4)",
          nestDone.r[0] instanceof Con k && k.ref(0) instanceof Con f1 && conWord(f1) == 3L
              && k.ref(1) instanceof Con f2 && conWord(f2) == 4L,
          "r0=" + nestDone.r[0]);
      Info goPapInfo = linkEntry(files, "W33E", "goPap", 1, List.of("lifted"),
          List.of("lifted"));
      Fiber papDone = runWith(goPapInfo, new long[0], new Object[] {intCon(41)});
      check("w33e: undersaturated Pap builds a one-arg Pap",
          papDone.r[0] instanceof Pap p && p.arityLeft == 1, "r0=" + papDone.r[0]);
      Info goApplyInfo = linkEntry(files, "W33E", "goApply", 2, List.of("lifted", "lifted"),
          List.of("lifted"));
      Fiber applyDone =
          runWith(goApplyInfo, new long[0], new Object[] {papDone.r[0], intCon(7)});
      check("w33e: built Pap applies to the captured 41",
          applyDone.r[0] instanceof Con && conWord(applyDone.r[0]) == 41L,
          "r0=" + applyDone.r[0]);
    } catch (Throwable t) {
      check("w33e: nested let and Pap", false, String.valueOf(t));
    }
  }

  // ------------------------------------------------- Pillar 3: pair path

  private static Ident integerFun(String name) {
    return gid("ghc-internal", "GHC.Internal.Bignum.Integer", name);
  }

  private static Constructor integerISConstructor() {
    Ident id = conIdent("ghc-internal", "GHC.Internal.Bignum.Integer", "IS");
    return new Constructor(id, null, 1, 1, INT, null);
  }

  private static External integerExternal(String name) {
    Ident id = integerFun(name);
    return new External(id, 2, "function", "", LIFTED2, false);
  }

  private static void withBootstrapForce(Runnable body) {
    String key = "ghcjvm.codegen.importBootstrapForce";
    String before = System.getProperty(key);
    System.setProperty(key, "true");
    try {
      body.run();
    } finally {
      if (before == null) {
        System.clearProperty(key);
      } else {
        System.setProperty(key, before);
      }
    }
  }

  private static Fiber runPair(Info info, Object[] refs) throws Exception {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
    if (!f.reserve(4, 8)) {
      throw new IllegalStateException("reserve: " + f.faultMessage());
    }
    f.pushInfo(Stop.frame(0, 2));
    for (int i = 0; i < refs.length; i++) {
      f.r[i] = refs[i];
    }
    f.next = info;
    runToDone(f);
    return f;
  }

  private static void checkPair(String name, Fiber f, long q, long r) {
    boolean ok = f.r[0] instanceof Con cq && conWord(cq) == q
        && f.r[1] instanceof Con cr && conWord(cr) == r;
    check("w33e: " + name, ok, "r0=" + f.r[0] + " r1=" + f.r[1]);
  }

  private static void checkSentinel(String name, Fiber f) {
    boolean ok = f.r[0] instanceof Con c && conWord(c) == 999L;
    check("w33e: " + name, ok, "r0=" + f.r[0]);
  }

  /**
   * Pillar 3: saturated {@code integerQuotRem#} and {@code integerDivMod#}
   * run the inline {@code IS} fast path with exact truncating/flooring
   * semantics; zero divisors, {@code Long.MIN_VALUE / -1}, and non-{@code
   * IS} boxes take the imported slow path.
   */
  private static void pairFastPath() {
    withBootstrapForce(() -> {
      try {
        Constructor is = integerISConstructor();
        Map<String, Constructor> ctorsB = new LinkedHashMap<>();
        ctorsB.put(is.id().key(), is);
        List<Bind> bbinds = new ArrayList<>();
        Ident ba = lid("w33e-pB-a");
        Ident bb = lid("w33e-pB-b");
        ConE sentinel = new ConE(is.id(), List.of(new LitArg(intLit("999"))), List.of(INT));
        for (String name : List.of("integerQuotRem#", "integerDivMod#")) {
          bbinds.add(fun(integerFun(name),
              List.of(localBinder(ba, LIFTED), localBinder(bb, LIFTED)), LIFTED2, sentinel));
        }
        Doc docB = new Doc("ghc-internal", "GHC.Internal.Bignum.Integer", List.of(),
            new ArrayList<Item>(List.of(new BindGroup(false, bbinds))), ctorsB, Map.of(),
            Map.of(), new Interface("aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", Map.of()));
        Map<String, Constructor> ctorsA = new LinkedHashMap<>();
        ctorsA.put(is.id().key(), is);
        Ident w = lid("w33e-p-w");
        Ident a = lid("w33e-p-a");
        Ident b = lid("w33e-p-b");
        Bind mkIS = fun(gid("u", "W33E", "mkIS"), List.of(localBinder(w, INT)), LIFTED,
            new ConE(is.id(), List.of(new VarArg(w)), List.of(INT)));
        Bind goQR = fun(gid("u", "W33E", "goQuotRem"),
            List.of(localBinder(a, LIFTED), localBinder(b, LIFTED)), LIFTED2,
            new App(integerFun("integerQuotRem#"),
                List.of(new VarArg(a), new VarArg(b))));
        Bind goDM = fun(gid("u", "W33E", "goDivMod"),
            List.of(localBinder(a, LIFTED), localBinder(b, LIFTED)), LIFTED2,
            new App(integerFun("integerDivMod#"),
                List.of(new VarArg(a), new VarArg(b))));
        Map<String, External> externals = new LinkedHashMap<>();
        externals.put(integerFun("integerQuotRem#").key(),
            integerExternal("integerQuotRem#"));
        externals.put(integerFun("integerDivMod#").key(), integerExternal("integerDivMod#"));
        Doc docA = docOf("W33E",
            List.of(new BindGroup(false, List.of(mkIS, goQR, goDM))), ctorsA, externals);
        Compiled c = compileDoc(docA, Map.of(docB.module(), docB));
        checkLoader(c, "pair fast-path module");
        Compiled cb = compileDoc(docB, Map.of(docA.module(), docA));
        checkLoader(cb, "pair stub module");
        check("w33e: pair module emits boxIS fast path",
            hasInvoke(c.bytes(), "ghcjvm/rts/BigNatOps", "boxIS"), "no boxIS");
        Map<String, byte[]> files = new LinkedHashMap<>();
        files.putAll(filesOf(c.cg().className, c.bytes(), c.cg(), c.order()));
        files.putAll(filesOf(cb.cg().className, cb.bytes(), cb.cg(), cb.order()));
        Linker linkerQR = new Linker(files);
        Info[] pairQR = linkerQR.linkUnion("W33E", "mkIS", 1, List.of("int"),
            List.of("lifted"), "W33E", "goQuotRem", 2, List.of("lifted", "lifted"),
            List.of("lifted", "lifted"));
        Info mkISInfo = pairQR[0];
        Info goQRInfo = pairQR[1];
        long[][] cases = {{7, 3}, {-7, 3}, {7, -3}, {-7, -3}};
        long[][] quotRem = {{2, 1}, {-2, -1}, {-2, 1}, {2, -1}};
        long[][] divMod = {{2, 1}, {-3, 2}, {-3, -2}, {2, -1}};
        for (int i = 0; i < cases.length; i++) {
          Fiber xa = runWith(mkISInfo, new long[] {cases[i][0]}, new Object[0]);
          Fiber xb = runWith(mkISInfo, new long[] {cases[i][1]}, new Object[0]);
          checkPair("quotRem(" + cases[i][0] + "," + cases[i][1] + ")",
              runPair(goQRInfo, new Object[] {xa.r[0], xb.r[0]}), quotRem[i][0],
              quotRem[i][1]);
        }
        Linker linkerDM = new Linker(files);
        Info[] pairDM = linkerDM.linkUnion("W33E", "mkIS", 1, List.of("int"),
            List.of("lifted"), "W33E", "goDivMod", 2, List.of("lifted", "lifted"),
            List.of("lifted", "lifted"));
        Info goDMInfo = pairDM[1];
        for (int i = 0; i < cases.length; i++) {
          Fiber xa = runWith(pairDM[0], new long[] {cases[i][0]}, new Object[0]);
          Fiber xb = runWith(pairDM[0], new long[] {cases[i][1]}, new Object[0]);
          checkPair("divMod(" + cases[i][0] + "," + cases[i][1] + ")",
              runPair(goDMInfo, new Object[] {xa.r[0], xb.r[0]}), divMod[i][0],
              divMod[i][1]);
        }
        // Zero divisor and MIN_VALUE / -1 take the slow path (sentinel).
        Fiber seven = runWith(mkISInfo, new long[] {7L}, new Object[0]);
        Fiber zero = runWith(mkISInfo, new long[] {0L}, new Object[0]);
        checkSentinel("quotRem by zero takes the slow path",
            runPair(goQRInfo, new Object[] {seven.r[0], zero.r[0]}));
        Fiber min = runWith(mkISInfo, new long[] {Long.MIN_VALUE}, new Object[0]);
        Fiber negOne = runWith(mkISInfo, new long[] {-1L}, new Object[0]);
        checkSentinel("quotRem MIN_VALUE / -1 takes the slow path",
            runPair(goQRInfo, new Object[] {min.r[0], negOne.r[0]}));
        checkSentinel("divMod MIN_VALUE / -1 takes the slow path",
            runPair(goDMInfo, new Object[] {min.r[0], negOne.r[0]}));
        // A non-IS single-word box (IP shape, foreign info and tag) takes the
        // slow path too.
        Con ipLike = Con.make(Info.constructor("IP", 2, new byte[] {Abi.REP_INT}),
            new long[] {5L}, new Object[0]);
        Fiber isBox = runWith(mkISInfo, new long[] {3L}, new Object[0]);
        checkSentinel("quotRem over IP takes the slow path",
            runPair(goQRInfo, new Object[] {ipLike, isBox.r[0]}));
        checkSentinel("divMod over IP takes the slow path",
            runPair(goDMInfo, new Object[] {isBox.r[0], ipLike}));
      } catch (Throwable t) {
        check("w33e: pair fast path", false, String.valueOf(t));
      }
    });
  }

  /**
   * Regression for NoFib {@code real/hpg}: a thunk forced through {@code
   * ApplyBootstrap.directThunkRef} whose body pushes an inner continuation
   * frame and transfers via {@code Abi.CONTINUE} to a scalar-returning callee
   * ({@code f.r[0] == null}, {@code st == Abi.RETURN}) must NOT chase the
   * non-tail {@code CONTINUE} or rewrite a disturbed-stack {@code RETURN} into
   * {@code ENTER} (which previously faulted with {@code ENTER of non-closure:
   * null}).
   */
  private static final class NonTailScalarThunkCode extends Code {
    final Pap resultPap;
    final Info thunkEntry;
    final Info scalarCallee;
    final Info innerReturn;

    NonTailScalarThunkCode(Pap resultPap) {
      this.resultPap = resultPap;
      this.thunkEntry = Info.thunk(this, 0, "w33e-hpg-thunk");
      this.scalarCallee = Info.block(this, 1, Abi.FUNCTION, "w33e-hpg-scalar", 0, 0, 0, 0);
      this.innerReturn = Info.block(this, 2, Abi.RETURN_POINT, "w33e-hpg-ret", 1, 0, 0, 0);
    }

    @Override
    public int run(int label, Fiber f) {
      if (label == 0) {
        if (!f.reserve(0, 1)) {
          return f.reserveFailed();
        }
        f.pushInfo(innerReturn);
        f.r[0] = null;
        f.next = scalarCallee;
        return Abi.CONTINUE;
      }
      if (label == 1) {
        f.w[0] = 41L;
        f.r[0] = null;
        return Abi.RETURN;
      }
      if (f.w[0] != 41L) {
        return f.fault("expected w0=41, got " + f.w[0]);
      }
      f.popFrame(innerReturn);
      f.r[0] = resultPap;
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return switch (label) {
        case 0 -> thunkEntry;
        case 1 -> scalarCallee;
        case 2 -> innerReturn;
        default -> throw new IllegalArgumentException("label=" + label);
      };
    }
  }

  private static void nonTailScalarContinueInDirectThunk() {
    try {
      Code refFun = new Code() {
        final Info entry = Info.blockWithFormal(this, 0, Abi.FUNCTION, "w33e-hpg-fun", 0, 0, 1, 0, 1);
        @Override
        public int run(int label, Fiber f) {
          Object a = f.takeR(0);
          f.r[0] = intCon(conWord(a) + 1);
          return Abi.RETURN;
        }
        @Override
        public Info info(int label) {
          return entry;
        }
      };
      NopCode nop = new NopCode("w33e-hpg-papdesc");
      Pap pap = Pap.of0(nop.entry, refFun.info(0), 1);
      NonTailScalarThunkCode thunkCode = new NonTailScalarThunkCode(pap);
      Thunk thunk = Thunk.of0(thunkCode.thunkEntry);

      Fiber f = freshFiber();
      if (!f.reserve(4, 12)) {
        throw new IllegalStateException("reserve: " + f.faultMessage());
      }
      f.pushInfo(Stop.frame(0, 1));
      ReturnSink sink = new ReturnSink("w33e-hpg-sink");
      f.pushInfo(sink.frame);

      Method m = bootstrapMethod("directThunkRef", Fiber.class, Object.class, Object.class,
          Info.class, MethodHandle.class, Info.class, int.class, int.class, MethodHandle.class);
      Object arg = intCon(99);
      MethodHandle funMh = staticEntry("refFunEntry",
          MethodType.methodType(int.class, Fiber.class, Object.class));
      int st0 = (int) m.invoke(null, f, thunk, arg, thunkCode.thunkEntry, codeHandle(thunkCode),
          refFun.info(0), 0, 0, funMh);
      // Step into Dispatcher from st0 to finish the pushed inner continuation + ApplyFrame.
      int status;
      if (st0 == Abi.CONTINUE) {
        status = runToDone(f);
      } else if (st0 == Abi.ENTER) {
        Info enterBootstrap = Info.block(new Code() {
          @Override
          public int run(int l, Fiber fb) {
            return Abi.ENTER;
          }
          @Override
          public Info info(int l) {
            return null;
          }
        }, 0, Abi.FUNCTION, "w33e-hpg-enter", 0, 0, 0, 0);
        f.next = enterBootstrap;
        status = runToDone(f);
      } else {
        status = st0;
      }
      check("w33e: non-tail scalar thunk reaches DONE without null ENTER fault",
          status == Abi.DONE, "status=" + status + " fault=" + f.faultMessage());
      check("w33e: non-tail scalar thunk delivers 100",
          sink.delivered.size() == 1 && conWord(sink.delivered.get(0)) == 100L,
          "delivered=" + sink.delivered);
      check("w33e: non-tail scalar thunk leaves directDepth zero",
          f.directDepth == 0, "directDepth=" + f.directDepth);
    } catch (Throwable t) {
      check("w33e: non-tail scalar thunk", false, String.valueOf(t));
    }
  }
}



