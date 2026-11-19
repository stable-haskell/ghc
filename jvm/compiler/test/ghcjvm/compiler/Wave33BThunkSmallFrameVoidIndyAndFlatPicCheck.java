// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.compiler.Jstg.Alt;
import ghcjvm.compiler.Jstg.AltType;
import ghcjvm.compiler.Jstg.App;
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
import ghcjvm.rts.Apply;
import ghcjvm.rts.ApplyBootstrap;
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
import java.io.InputStream;
import java.lang.classfile.ClassFile;
import java.lang.classfile.ClassModel;
import java.lang.classfile.CodeElement;
import java.lang.classfile.MethodModel;
import java.lang.classfile.attribute.CodeAttribute;
import java.lang.classfile.instruction.InvokeDynamicInstruction;
import java.lang.classfile.instruction.InvokeInstruction;
import java.lang.constant.ClassDesc;
import java.lang.invoke.CallSite;
import java.lang.invoke.MethodHandle;
import java.lang.invoke.MethodHandles;
import java.lang.invoke.MethodType;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

/**
 * Wave 33B focused Gate-1 check: local-thunk small frames, single-void
 * unknown applies through {@code indy applyVoid}, and flat exact-class PIC
 * guards with specialized direct targets.
 *
 * <ul>
 *   <li>Pillar 1: a sieve-style module with a local {@code Abi.THUNK} whose
 *   body makes a non-tail same-module call plus a {@code CaseE} emits the
 *   direct lane ({@code tryEnterDirect} plus a same-class {@code $direct}
 *   call) where {@code -Dghcjvm.codegen.localThunkSmallFrame=false} keeps
 *   the legacy shape; both pass {@code Loader.check} and compute the exact
 *   result. A produced local thunk forces synchronously inside {@code
 *   Thunk.forceDirect} with zero dispatcher bounces for bounded depth, and
 *   a compiled non-tail countdown falls back gracefully past
 *   {@code MAX_DIRECT_DEPTH} with no {@code StackOverflowError}. A 24-deep
 *   chain of local-thunk-bearing {@code CaseE}s stays under 3000 constant
 *   pool entries.</li>
 *   <li>Pillar 2: a {@code $wgo} loop applying an unknown single-
 *   {@code void#} action in tail and non-tail positions emits {@code
 *   invokedynamic applyVoid} (plus {@code tryDirectUnknownReturn} and the
 *   inlined continuation on the non-tail leg, no legacy
 *   {@code Queue2VoidApply} call); both link, pass {@code Loader.check},
 *   and run exactly. {@code Pap} ({@code C0}/{@code R1}/{@code W1R1}),
 *   settled-{@code Thunk} to {@code Pap}, bare {@code Info} (formal arity
 *   1 and 0), a raising {@code IO} action under {@code catch#}, and
 *   faulting {@code Con}/{@code null} targets behave with exact fault
 *   parity against {@code Apply.applyVoid}.</li>
 *   <li>Pillar 3: {@code applyVoid}/{@code applyRef}/{@code applyWord}/
 *   {@code applyRefVoid}/{@code applyWordVoid} indy sites across {@code
 *   Pap.C0}/{@code W1}/{@code W2}/{@code R1}/{@code R2}/{@code W1R1}
 *   install the exact-class guard plus the specialized direct target (the
 *   bound {@code $direct} entry runs exactly once in fast mode with zero
 *   megamorphic dispatches, word-before-ref lane order on {@code W1R1}),
 *   generalize cleanly when a second exact class arrives ({@code Pap.N}
 *   after {@code Pap.W1}, settled-{@code Thunk} indirection after {@code
 *   Pap.W2}, bare-{@code Info} after {@code Pap.C0}), and keep {@code
 *   testExactPap} at or under 40 bytes and {@code directRefW2} at or under
 *   80 bytes of bytecode.</li>
 * </ul>
 *
 * <p>Run in both modes: {@code java ... ghcjvm.compiler.Wave33BThunkSmallFrameVoidIndyAndFlatPicCheck}
 * with default flags and with {@code -Dghcjvm.fastRuntime=true
 * -Dghcjvm.allowUserFfi=true}.
 */
public final class Wave33BThunkSmallFrameVoidIndyAndFlatPicCheck {
  private Wave33BThunkSmallFrameVoidIndyAndFlatPicCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();

  /** Callable from a harness; returns failure count. */
  public static int run() {
    FAILURES.clear();
    localThunkSmallFrame();
    localThunkForceDirect();
    localThunkCountdownDepth();
    deepChainCompact();
    voidTailEmission();
    voidNonTailEpilogue();
    voidKillSwitch();
    voidRtsParity();
    PropGuard optIn = new PropGuard("ghcjvm.rts.flatExactPic", "true");
    try {
      flatExactPaths();
      flatExactGeneralize();
    } finally {
      optIn.close();
    }
    flatExactSizes();
    return FAILURES.size();
  }

  public static void main(String[] args) {
    int n = run();
    if (n != 0) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
    System.out.println("wave33b-thunk-small-frame-void-indy-and-flat-pic-cases ok");
  }

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (!ok) {
      FAILURES.add(name);
    }
  }

  private static boolean isFast() {
    return Boolean.getBoolean("ghcjvm.fastRuntime")
        || Boolean.getBoolean("ghcjvm.allowUserFfi");
  }

  private static String savedProp(String key) {
    return System.getProperty(key);
  }

  private static void restoreProp(String key, String saved) {
    if (saved == null) {
      System.clearProperty(key);
    } else {
      System.setProperty(key, saved);
    }
  }

  private interface ThrowingRunnable {
    void run() throws Exception;
  }

  private static void withProp(String key, String value, ThrowingRunnable body) throws Exception {
    String saved = savedProp(key);
    System.setProperty(key, value);
    try {
      body.run();
    } finally {
      restoreProp(key, saved);
    }
  }

  private static Fiber freshFiber() {
    return new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
  }

  private static int pump(Fiber f) {
    int status = Dispatcher.run(f);
    while (status == Abi.YIELD) {
      status = Dispatcher.run(f);
    }
    return status;
  }

  // ------------------------------------------------------- JSTG fixtures

  private static final List<Rep> LIFTED = List.of(Rep.LIFTED);
  private static final List<Rep> INTS = List.of(Rep.INT);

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

  private static Binder localBinder(Ident id, List<Rep> reps) {
    return new Binder(id, reps, false);
  }

  private static Binder topBinder(Ident id, List<Rep> reps) {
    return new Binder(id, reps, true);
  }

  private static Lit intLit(String value) {
    return new Lit("number", "int", value, null, null, null, null, null);
  }

  private static Op primop(String name) {
    return new Op("primop", name, null, null, null, null, null);
  }

  private static Bind fun(Ident id, List<Binder> formals, List<Rep> typeReps, Expr body) {
    return new Bind(topBinder(id, typeReps),
        new Closure("reentrant", "none", List.of(), formals, body, typeReps, false));
  }

  private static Ident intBoxId() {
    return conIdent("ghc-internal", "GHC.Internal.Types", "I#");
  }

  private static Constructor intBoxCtor() {
    return new Constructor(intBoxId(), null, 1, 1, INTS, null);
  }

  private static Ident boxId() {
    return conIdent("u", "W33B", "Box");
  }

  private static Constructor boxCtor() {
    return new Constructor(boxId(), null, 1, 1, LIFTED, null);
  }

  private static Doc docOf(String module, List<Bind> binds, boolean rec) {
    Map<String, Constructor> ctors = Map.of(intBoxId().key(), intBoxCtor());
    return new Doc("u", module, List.of(), List.of(new BindGroup(rec, binds)), ctors,
        Map.of(), Map.of(), new Interface("aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", Map.of()));
  }

  private static Doc docOfBox(String module, List<Bind> binds, boolean rec) {
    Map<String, Constructor> ctors =
        Map.of(intBoxId().key(), intBoxCtor(), boxId().key(), boxCtor());
    return new Doc("u", module, List.of(), List.of(new BindGroup(rec, binds)), ctors,
        Map.of(), Map.of(), new Interface("aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", Map.of()));
  }

  private record Compiled(Codegen cg, byte[] bytes, List<Admission.Verdict> order) {}

  private static Compiled compileSingle(Doc doc) throws Exception {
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

  private static void checkLoader(Compiled c, String what) {
    try {
      Loader.check(c.cg().className, c.cg().className, c.bytes());
      check("w33b: " + what + " passes Loader.check", true, "");
    } catch (Loader.Rejected rej) {
      check("w33b: " + what + " passes Loader.check", false, String.valueOf(rej));
    }
  }

  private static Info linkSingle(Compiled c, String module, String entry, int arity,
      List<String> argReps, List<String> resultReps) throws Exception {
    Map<String, byte[]> files = new LinkedHashMap<>();
    files.put(c.cg().className + ".class", c.bytes());
    files.put(c.cg().className + ".link.json",
        c.cg().manifest(c.order()).getBytes(StandardCharsets.UTF_8));
    return new Linker(files).link(module, entry, arity, argReps, resultReps);
  }

  private static Info intBoxInfo() {
    return Info.constructor("I#", 1, new byte[] {Abi.REP_INT});
  }

  private static Con intCon(long v) {
    return Con.make(intBoxInfo(), new long[] {v}, new Object[0]);
  }

  private static long conWord(Object o) {
    if (!(o instanceof Con.W1 w)) {
      throw new IllegalStateException("expected Con.W1, got " + o);
    }
    return w.w0;
  }

  /** Names of methods invoking {@code owner.op} and a same-class {@code b$direct}. */
  private static List<String> directLaneMethods(byte[] bytes, String internal) throws Exception {
    List<String> out = new ArrayList<>();
    for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
      if (m.code().isEmpty()) {
        continue;
      }
      boolean tryEnter = false;
      boolean direct = false;
      for (CodeElement el : m.code().get().elementList()) {
        if (el instanceof InvokeInstruction inv) {
          String o = inv.method().owner().asInternalName();
          String nm = inv.method().name().stringValue();
          if (o.equals("ghcjvm/rts/Fiber") && nm.equals("tryEnterDirect")) {
            tryEnter = true;
          }
          if (o.equals(internal) && nm.matches("b[0-9]+\\$direct")) {
            direct = true;
          }
        }
      }
      if (tryEnter && direct) {
        out.add(m.methodName().stringValue());
      }
    }
    return out;
  }

  /** Same-class {@code b$direct} callees per method (diagnostic). */
  private static Map<String, List<String>> directCallees2(byte[] bytes, String internal)
      throws Exception {
    Map<String, List<String>> out = new LinkedHashMap<>();
    for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
      if (m.code().isEmpty()) {
        continue;
      }
      List<String> callees = new ArrayList<>();
      for (CodeElement el : m.code().get().elementList()) {
        if (el instanceof InvokeInstruction inv
            && inv.method().owner().asInternalName().equals(internal)
            && inv.method().name().stringValue().matches("b[0-9]+\\$direct")) {
          callees.add(inv.method().name().stringValue());
        }
      }
      if (!callees.isEmpty()) {
        out.put(m.methodName().stringValue(), callees);
      }
    }
    return out;
  }

  /**
   * True when some method invokes {@code tryEnterDirect} and a same-class
   * {@code b$direct} other than its own direct entry (a genuine cross-block
   * direct call; entry trampolines and self tail loops do not count).
   */
  private static boolean methodHasDirectLane(byte[] bytes, String internal) throws Exception {
    for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
      if (m.code().isEmpty()) {
        continue;
      }
      String self = m.methodName().stringValue();
      boolean tryEnter = false;
      boolean direct = false;
      for (CodeElement el : m.code().get().elementList()) {
        if (el instanceof InvokeInstruction inv) {
          String o = inv.method().owner().asInternalName();
          String nm = inv.method().name().stringValue();
          if (o.equals("ghcjvm/rts/Fiber") && nm.equals("tryEnterDirect")) {
            tryEnter = true;
          }
          // A genuine cross-block direct/pureRec/jvmDirect call (all gated on
          // m.smallFrame via directCallBudgetOk): entry trampolines (which lack
          // the grant check) and self tail loops (same block) do not count.
          if (o.equals(internal)
              && nm.matches("b[0-9]+\\$(direct|pureRec|jvmDirect)")
              && !nm.equals(self + "$direct") && !nm.equals(self)) {
            direct = true;
          }
        }
      }
      if (tryEnter && direct) {
        return true;
      }
    }
    return false;
  }

  /** True when any {@code b<N>$direct} method invokes same-class {@code b<M>$direct}. */
  private static boolean directInvokesDirect(byte[] bytes, String internalClass) throws Exception {
    for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
      if (!m.methodName().stringValue().matches("b[0-9]+\\$direct")) {
        continue;
      }
      if (m.code().isEmpty()) {
        continue;
      }
      for (CodeElement el : m.code().get().elementList()) {
        if (el instanceof InvokeInstruction inv
            && inv.method().owner().asInternalName().equals(internalClass)
            && inv.method().name().stringValue().matches("b[0-9]+\\$direct")) {
          return true;
        }
      }
    }
    return false;
  }

  private static int constantPoolSize(byte[] bytes) throws Exception {
    return ClassFile.of().parse(bytes).constantPool().size();
  }

  private static List<String> indyApplyCalls(byte[] bytes) throws Exception {
    List<String> out = new ArrayList<>();
    for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
      if (m.code().isEmpty()) {
        continue;
      }
      for (CodeElement el : m.code().get().elementList()) {
        if (el instanceof InvokeDynamicInstruction indy) {
          java.lang.constant.DirectMethodHandleDesc bsm = indy.bootstrapMethod();
          if (bsm != null && bsm.owner().equals(ClassDesc.of("ghcjvm.rts.ApplyBootstrap"))) {
            out.add(indy.name().stringValue());
          }
        }
      }
    }
    return out;
  }

  private static boolean hasInvoke(byte[] bytes, String owner, String name) throws Exception {
    for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
      if (m.code().isEmpty()) {
        continue;
      }
      for (CodeElement el : m.code().get().elementList()) {
        if (el instanceof InvokeInstruction inv
            && inv.method().owner().asInternalName().equals(owner)
            && inv.method().name().stringValue().equals(name)) {
          return true;
        }
      }
    }
    return false;
  }

  // --------------------------------------------- Pillar 1: local thunks

  /**
   * {@code go1} helper shared by the sieve fixtures: a tail-recursive
   * countdown over the raw lane ({@code v -> 0#}). The self tail call
   * lowers to an intra-block loop backedge (no {@code $direct} call, no
   * grant check, invisible to the direct-lane predicate), while the
   * recursion itself keeps the callee off the pure-leaf fast path (which
   * ignores the caller frame budget). The thunk's known call therefore
   * takes the eager {@code $direct} lane exactly when the caller's small
   * frame (Wave 33B) admits it, and a bounded countdown completes
   * synchronously inside {@code Thunk.forceDirect}.
   */
  private static Bind go1Bind(Ident go1) {
    Ident v = lid("w33b-gv");
    Ident dc = lid("w33b-gc");
    Ident dm = lid("w33b-gm");
    Expr tailCall = new App(go1, List.of(new VarArg(dm)));
    Expr body = new CaseE(
        new OpE(primop("==#"), List.of(new VarArg(v), new LitArg(intLit("0"))),
            List.of(Rep.INT), null),
        localBinder(dc, List.of(Rep.INT)),
        new AltType("prim", 0, null, Rep.INT),
        List.of(
            new Alt("lit", null, intLit("0"), List.of(), new LitE(intLit("0"))),
            new Alt("default", null, null, List.of(),
                new CaseE(
                    new OpE(primop("-#"), List.of(new VarArg(v), new LitArg(intLit("1"))),
                        List.of(Rep.INT), null),
                    localBinder(dm, List.of(Rep.INT)),
                    new AltType("prim", 0, null, Rep.INT),
                    List.of(new Alt("default", null, null, List.of(), tailCall))))));
    return fun(go1, List.of(localBinder(v, List.of(Rep.INT))), List.of(Rep.INT), body);
  }

  /**
   * Thunk right-hand side shared by the sieve fixtures: {@code case five of
   * I# u -> case go1 u of s -> I# (s +# 10)} (non-tail same-module call
   * over a raw lane plus algebraic/prim {@code CaseE}s).
   */
  private static Expr sieveThunkRhs(Ident five, Ident go1) {
    Ident u = lid("w33b-tu");
    Ident s = lid("w33b-ts");
    Ident r = lid("w33b-tr");
    Expr add = new CaseE(
        new OpE(primop("+#"), List.of(new VarArg(s), new LitArg(intLit("10"))), INTS, null),
        localBinder(r, INTS),
        new AltType("prim", 0, null, Rep.INT),
        List.of(new Alt("default", null, null, List.of(),
            new ConE(intBoxId(), List.of(new VarArg(r)), List.of(INTS)))));
    Expr call = new CaseE(new App(go1, List.of(new VarArg(u))), localBinder(s, INTS),
        new AltType("prim", 0, null, Rep.INT),
        List.of(new Alt("default", null, null, List.of(), add)));
    return new CaseE(new App(five, List.of()), localBinder(u, LIFTED),
        new AltType("alg", 0, null, null),
        List.of(new Alt("data", intBoxId(), null, List.of(localBinder(u, INTS)), call)));
  }

  /**
   * Sieve-style module: {@code main} allocates a local {@code Abi.THUNK}
   * {@code t = case five of I# u -> case go1 u of s -> I# (s +# 10)}
   * (non-tail same-module call over a raw lane plus algebraic/prim {@code
   * CaseE}s) and returns {@code I# (v +# 100)}. With {@code five = 5}:
   * {@code go1 5 = 0} (countdown), {@code t = 10}, {@code main = 110}.
   */
  private static Compiled compileSieve(String module, String mainName, String goName)
      throws Exception {
    Ident go1 = gid("u", module, goName);
    Ident five = lid("w33b-five");
    Ident t = lid("w33b-t");
    Expr thunkRhs = sieveThunkRhs(five, go1);
    Bind fiveBind = new Bind(localBinder(five, LIFTED),
        new ConRhs("none", intBoxId(), List.of(new LitArg(intLit("5"))), List.of()));
    Bind tBind = new Bind(localBinder(t, LIFTED),
        new Closure("updatable", "none", List.of(), List.of(), thunkRhs, LIFTED, false));
    Ident w = lid("w33b-w");
    Ident r = lid("w33b-r");
    Ident s3 = lid("w33b-s3");
    // Non-recursive lets scope siblings only for the body, so the captured
    // value lives in an outer let around the thunk-bearing inner let.
    Expr mainBody = sieveLets(five, t, go1,
        new CaseE(new App(t, List.of()), localBinder(w, LIFTED),
            new AltType("alg", 0, null, null),
            List.of(new Alt("data", intBoxId(), null, List.of(localBinder(r, INTS)),
                new CaseE(
                    new OpE(primop("+#"), List.of(new VarArg(r), new LitArg(intLit("100"))),
                        INTS, null),
                    localBinder(s3, INTS),
                    new AltType("prim", 0, null, Rep.INT),
                    List.of(new Alt("default", null, null, List.of(),
                        new ConE(intBoxId(), List.of(new VarArg(s3)),
                            List.of(INTS)))))))));
    Bind mainBind = fun(gid("u", module, mainName),
        List.of(localBinder(lid("w33b-arg"), LIFTED)), LIFTED, mainBody);
    // A second entry boxing the same local thunk, so the test can force the
    // genuine compiler-built thunk (environment filled by generated code).
    Bind mkBind = fun(gid("u", module, "mkBox"),
        List.of(localBinder(lid("w33b-arg"), LIFTED)), LIFTED,
        sieveLets(five, t, go1,
            new ConE(boxId(), List.of(new VarArg(t)), List.of(LIFTED))));
    return compileSingle(
        docOfBox(module, List.of(go1Bind(go1), mainBind, mkBind), true));
  }

  /**
   * Fresh {@code let five = I# 5 in let t = <thunk> in body} nest (fresh
   * binders per use so sibling entries never share scope state).
   */
  private static Expr sieveLets(Ident five, Ident t, Ident go1, Expr body) {
    Bind fiveBind = new Bind(localBinder(five, LIFTED),
        new ConRhs("none", intBoxId(), List.of(new LitArg(intLit("5"))), List.of()));
    Bind tBind = new Bind(localBinder(t, LIFTED),
        new Closure("updatable", "none", List.of(), List.of(), sieveThunkRhs(five, go1),
            LIFTED, false));
    return new LetE(false, false, List.of(fiveBind),
        new LetE(false, false, List.of(tBind), body));
  }

  private static void localThunkSmallFrame() {
    try {
      Compiled c = compileSieve("W33BSieve", "main", "go1");
      checkLoader(c, "sieve module");
      System.out.println("w33b direct-lane methods (on): "
          + directLaneMethods(c.bytes(), c.cg().className));
      System.out.println("w33b all $direct calls (on): "
          + directCallees2(c.bytes(), c.cg().className));
      check("w33b: local thunk body takes the direct lane",
          methodHasDirectLane(c.bytes(), c.cg().className), "no tryEnterDirect+$direct method");
      Info entry = linkSingle(c, "W33BSieve", "main", 1, List.of("lifted"), List.of("lifted"));
      Fiber f = freshFiber();
      if (!f.reserve(4, 8)) {
        throw new IllegalStateException("reserve: " + f.faultMessage());
      }
      f.pushInfo(Stop.frame(0, 1));
      f.r[0] = intCon(0);
      f.next = entry;
      int status = pump(f);
      check("w33b: sieve program runs exact",
          status == Abi.DONE && conWord(f.r[0]) == 110L,
          "status=" + status + " r0=" + f.r[0] + " fault=" + f.faultMessage());
      check("w33b: sieve leaves stacks clean",
          f.stackDepthRefs() == 0 && f.stackDepthWords() == 0 && f.directDepth == 0,
          "refs=" + f.stackDepthRefs() + " words=" + f.stackDepthWords()
              + " direct=" + f.directDepth);
    } catch (Throwable t) {
      check("w33b: local thunk small frame", false, String.valueOf(t));
    }
    // Kill-switch control: legacy emission keeps the boxed lane.
    PropGuard legacyGuard = new PropGuard("ghcjvm.codegen.localThunkSmallFrame", "false");
    try {
      Compiled c = compileSieve("W33BSieveLegacy", "main", "go1");
      checkLoader(c, "legacy sieve module");
      System.out.println("w33b direct-lane methods (off): "
          + directLaneMethods(c.bytes(), c.cg().className));
      check("w33b: legacy local thunk keeps the boxed lane",
          !methodHasDirectLane(c.bytes(), c.cg().className), "unexpected direct lane");
      Info entry =
          linkSingle(c, "W33BSieveLegacy", "main", 1, List.of("lifted"), List.of("lifted"));
      Fiber f = freshFiber();
      if (!f.reserve(4, 8)) {
        throw new IllegalStateException("reserve: " + f.faultMessage());
      }
      f.pushInfo(Stop.frame(0, 1));
      f.r[0] = intCon(0);
      f.next = entry;
      int status = pump(f);
      check("w33b: legacy sieve program runs exact",
          status == Abi.DONE && conWord(f.r[0]) == 110L,
          "status=" + status + " r0=" + f.r[0] + " fault=" + f.faultMessage());
    } catch (Throwable t) {
      check("w33b: local thunk legacy lane", false, String.valueOf(t));
    } finally {
      legacyGuard.close();
    }
  }

  /** Auto-restore guard for compiler/RTS kill-switch properties. */
  private static final class PropGuard implements AutoCloseable {
    private final String key;
    private final String saved;

    PropGuard(String key, String value) {
      this.key = key;
      this.saved = System.getProperty(key);
      System.setProperty(key, value);
    }

    @Override
    public void close() {
      restoreProp(key, saved);
    }
  }

  /** One-shot driver pushing the return frame and calling {@code Thunk.forceDirect}. */
  private static final class ForceDriver extends Code {
    final Thunk scrut;
    final Info ret;
    final Info entry;
    int lastStatus = -999;

    ForceDriver(Thunk scrut, Info ret) {
      this.scrut = scrut;
      this.ret = ret;
      this.entry = Info.block(this, 0, Abi.FUNCTION, "w33b-force-driver", 0, 0, 0, 0);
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
        // Thunk.forceDirect already popped ret and left the WHNF Con in f.r[0].
        if (ret.code instanceof ReturnSink rs) {
          rs.delivered.add(f.r[0]);
        }
        return Abi.RETURN;
      }
      return st;
    }

    @Override
    public Info info(int label) {
      return entry;
    }
  }

  /** Driver running one indy transfer inside {@code run} so ENTER bounces resolve. */
  private static final class IndyDriver extends Code {
    final MethodHandle inv;
    final Object target;
    final Object[] args;
    final Info entry;
    int lastStatus = -999;

    IndyDriver(String name, MethodHandle inv, Object target, Object... args) {
      this.inv = inv;
      this.target = target;
      this.args = args;
      this.entry = Info.block(this, 0, Abi.FUNCTION, name, 0, 0, 0, 0);
    }

    @Override
    public int run(int label, Fiber f) {
      try {
        List<Object> call = new ArrayList<>();
        call.add(f);
        call.add(target);
        call.addAll(List.of(args));
        lastStatus = (int) inv.invokeWithArguments(call);
        return lastStatus;
      } catch (Throwable t) {
        throw new RuntimeException(t);
      }
    }

    @Override
    public Info info(int label) {
      return entry;
    }
  }

  /** Zero-slot return point recording the delivered value. */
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

  private static void localThunkForceDirect() {
    try {
      Compiled c = compileSieve("W33BSieveForce", "main", "go1");
      checkLoader(c, "force module");
      Info entry =
          linkSingle(c, "W33BSieveForce", "mkBox", 1, List.of("lifted"), List.of("lifted"));
      Fiber f = freshFiber();
      if (!f.reserve(4, 8)) {
        throw new IllegalStateException("reserve: " + f.faultMessage());
      }
      f.pushInfo(Stop.frame(0, 1));
      f.r[0] = intCon(0);
      f.next = entry;
      int status = pump(f);
      if (!(status == Abi.DONE && f.r[0] instanceof Con box)) {
        check("w33b: boxed thunk builds", false,
            "status=" + status + " r0=" + f.r[0] + " fault=" + f.faultMessage());
        return;
      }
      Object payload = box.ref(0);
      if (!(payload instanceof Thunk thunk)) {
        check("w33b: boxed payload is a Thunk", false, String.valueOf(payload));
        return;
      }
      check("w33b: boxed payload is a Thunk", true, "");
      ReturnSink sink = new ReturnSink("w33b-box-ret");
      ForceDriver d = new ForceDriver(thunk, sink.frame);
      Fiber g = freshFiber();
      if (!g.reserve(4, 8)) {
        throw new IllegalStateException("reserve: " + g.faultMessage());
      }
      g.pushInfo(Stop.frame(0, 1));
      g.next = d.entry;
      int done = pump(g);
      if (isFast()) {
        check("w33b: local thunk forces synchronously", d.lastStatus == Integer.MIN_VALUE,
            "st=" + d.lastStatus);
      } else {
        check("w33b: default local thunk bounces once", d.lastStatus == Abi.ENTER,
            "st=" + d.lastStatus);
      }
      check("w33b: forced local thunk delivers exact",
          done == Abi.DONE && sink.delivered.size() == 1
              && sink.delivered.get(0) instanceof Con.W1 w1 && w1.w0 == 10L,
          "done=" + done + " delivered=" + sink.delivered);
      check("w33b: force leaves stacks clean",
          g.stackDepthRefs() == 0 && g.stackDepthWords() == 0 && g.directDepth == 0,
          "refs=" + g.stackDepthRefs() + " words=" + g.stackDepthWords()
              + " direct=" + g.directDepth);
    } catch (Throwable t) {
      check("w33b: local thunk forceDirect", false, String.valueOf(t));
    }
  }

  /**
   * Direct-depth fallback: with the fiber's {@code directDepth} pre-filled
   * to {@code Fiber.MAX_DIRECT_DEPTH}, the local thunk's direct grant is
   * declined and the call falls back to the dispatcher bounce, reaching
   * {@code DONE} with the exact result and no {@code StackOverflowError}
   * (bounded depth takes the synchronous direct lane; past the cap it
   * degrades gracefully).
   */
  private static void localThunkCountdownDepth() {
    try {
      Compiled c = compileSieve("W33BSieveDepth", "main", "go1");
      checkLoader(c, "depth module");
      Info entry =
          linkSingle(c, "W33BSieveDepth", "main", 1, List.of("lifted"), List.of("lifted"));
      Fiber f = freshFiber();
      if (!f.reserve(4, 8)) {
        throw new IllegalStateException("reserve: " + f.faultMessage());
      }
      f.pushInfo(Stop.frame(0, 1));
      f.r[0] = intCon(0);
      f.next = entry;
      int grants = 0;
      while (f.tryEnterDirect()) {
        grants++;
      }
      check("w33b: depth prefill reaches the cap", grants == Fiber.MAX_DIRECT_DEPTH,
          "grants=" + grants);
      int status = pump(f);
      check("w33b: capped-depth program reaches DONE", status == Abi.DONE,
          "status=" + status + " fault=" + f.faultMessage());
      check("w33b: capped-depth program runs exact",
          status == Abi.DONE && conWord(f.r[0]) == 110L, "r0=" + f.r[0]);
      while (f.directDepth > 0) {
        f.leaveDirect();
      }
      check("w33b: depth accounting balances",
          f.directDepth == 0 && f.stackDepthRefs() == 0 && f.stackDepthWords() == 0,
          "direct=" + f.directDepth + " refs=" + f.stackDepthRefs()
              + " words=" + f.stackDepthWords());
    } catch (Throwable t) {
      check("w33b: countdown depth fallback", false, String.valueOf(t));
    }
  }

  /**
   * A 24-deep {@code CaseE} chain with a local thunk at every level stays
   * compact (under 3000 constant-pool entries): cold-fallback propagation
   * keeps the cold copies from re-forking.
   */
  private static void deepChainCompact() {
    try {
      Ident t = gid("u", "W33D", "t");
      Ident u = lid("w33b-du");
      Expr chain = new ConE(intBoxId(), List.of(new LitArg(intLit("24"))), List.of(INTS));
      for (int i = 0; i < 24; i++) {
        Ident ti = lid("w33b-dt" + i);
        Bind tiBind = new Bind(localBinder(ti, LIFTED),
            new Closure("updatable", "none", List.of(), List.of(),
                new App(t, List.of()), LIFTED, false));
        Expr scrut = new App(ti, List.of());
        chain = new LetE(false, false, List.of(tiBind),
            new CaseE(scrut, localBinder(u, LIFTED),
                new AltType("alg", 0, null, null),
                List.of(new Alt("default", null, null, List.of(), chain))));
      }
      Bind tBind = new Bind(topBinder(t, LIFTED),
          new Closure("updatable", "none", List.of(), List.of(),
              new ConE(intBoxId(), List.of(new LitArg(intLit("7"))), List.of(INTS)), LIFTED,
              false));
      Bind mainBind = fun(gid("u", "W33D", "main24"),
          List.of(localBinder(lid("w33b-darg"), LIFTED)), LIFTED, chain);
      Compiled c = compileSingle(docOf("W33D", List.of(tBind, mainBind), true));
      checkLoader(c, "deep chain module");
      int cp = constantPoolSize(c.bytes());
      System.out.println("w33b deep-chain CP entries = " + cp);
      check("w33b: 24-deep local-thunk chain stays compact", cp < 3000, "cp=" + cp);
      Info entry = linkSingle(c, "W33D", "main24", 1, List.of("lifted"), List.of("lifted"));
      Fiber f = freshFiber();
      if (!f.reserve(4, 8)) {
        throw new IllegalStateException("reserve: " + f.faultMessage());
      }
      f.pushInfo(Stop.frame(0, 1));
      f.r[0] = intCon(0);
      f.next = entry;
      int status = pump(f);
      check("w33b: 24-deep chain runs exact",
          status == Abi.DONE && f.r[0] instanceof Con.W1 cw && cw.w0 == 24L,
          "status=" + status + " r0=" + f.r[0] + " fault=" + f.faultMessage());
    } catch (Throwable t) {
      check("w33b: deep chain compact", false, String.valueOf(t));
    }
  }

  // --------------------------------------- Pillar 2: single-void indy

  private static Map<String, Object> jlid(String name) {
    return Map.of("entity", "binding", "ns", "v", "name", name, "ord", 0);
  }

  private static Map<String, Object> jvar(String name) {
    return Map.of("var", jlid(name));
  }

  private static Map<String, Object> japp(Object fun, List<?> args) {
    return Map.of("e", "app", "fun", fun, "args", args);
  }

  private static Map<String, Object> jformal(String name, List<String> reps) {
    return Map.of("id", jlid(name), "reps", reps);
  }

  private static Map<String, Object> voidDoc(String module, String entry, boolean nonTail) {
    List<Object> formals = List.of(jformal("f", List.of("lifted")), jformal("s", List.of()));
    Object scrut = japp(jlid("f"), List.of(jvar("s")));
    Object body = scrut;
    if (nonTail) {
      body = Map.of("e", "case", "scrut", scrut,
          "binder", Map.of("id", jlid("u"), "reps", List.of("lifted")),
          "alt_type", Map.of("t", "poly"),
          "alts", List.of(Map.of("con", Map.of("c", "default"), "binders", List.of(),
              "rhs", japp(jlid("u"), List.of()))));
    }
    Map<String, Object> rhs = new LinkedHashMap<>(Map.of("kind", "closure",
        "update", "reentrant", "ccs", "dont-care", "free", List.of(), "args", formals,
        "body", body));
    rhs.put("type_reps", List.of("lifted"));
    List<Object> bindings = List.of(Map.of("kind", "bind", "rec", false, "binds",
        List.of(Map.of("binder", Map.of("id",
            Map.of("entity", "binding", "unit", "main", "module", module, "ns", "v",
                "name", entry),
            "reps", List.of("lifted"), "exported", true),
            "rhs", rhs))));
    return Map.ofEntries(Map.entry("format", "jstg"), Map.entry("version", "2.0-draft"),
        Map.entry("module", Map.of("unit", "main", "name", module)),
        Map.entry("producer", Map.of("ghc", "9.14", "frontend", "wave33b-check")),
        Map.entry("profile", Map.of("profile_id", "stable-ghc-9.14",
            "source_profile", "stable-ghc-9.14", "jstg_abi", "jstg-2.0-draft",
            "machine_model", "jvm64", "word_bits", 64)),
        Map.entry("interface", Map.of("hash", "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa",
            "imports", List.of())),
        Map.entry("opt", "-O0"), Map.entry("opt_flags", List.of()),
        Map.entry("requires", List.of()), Map.entry("bindings", bindings),
        Map.entry("constructors", List.of()), Map.entry("tycons", List.of()),
        Map.entry("externals", List.of()));
  }

  private static Map<String, byte[]> jcompile(String module, Map<String, Object> doc)
      throws Exception {
    Path work = Files.createTempDirectory("w33b-");
    Path path = work.resolve(module + ".json");
    Files.writeString(path, Json.render(doc), StandardCharsets.UTF_8);
    return Main.compile(List.of(path));
  }

  private static byte[] classBytes(Map<String, byte[]> files, String module) {
    String prefix = "hs/main/" + module;
    byte[] bytes = files.get(prefix + ".class");
    if (bytes == null) {
      bytes = files.get(prefix);
    }
    if (bytes == null) {
      throw new IllegalStateException("no class bytes for " + module + ": " + files.keySet());
    }
    return bytes;
  }

  private static Map<String, byte[]> classesOnly(Map<String, byte[]> files) {
    Map<String, byte[]> out = new LinkedHashMap<>();
    for (Map.Entry<String, byte[]> e : files.entrySet()) {
      if (e.getKey().endsWith(".class")) {
        out.put(e.getKey().substring(0, e.getKey().length() - ".class".length()), e.getValue());
      }
    }
    return out;
  }

  private static List<String> staticCalls(byte[] bytes, String owner) throws Exception {
    List<String> out = new ArrayList<>();
    for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
      if (m.code().isEmpty()) {
        continue;
      }
      for (CodeElement el : m.code().get().elementList()) {
        if (el instanceof InvokeInstruction inv
            && inv.method().owner().asInternalName().equals(owner)) {
          out.add(inv.method().name().stringValue());
        }
      }
    }
    return out;
  }

  /** Probe whose body records the call and returns a fixed result. */
  private static final class ActionProbe extends Code {
    final Object result;
    boolean ran;
    private final Info self;

    ActionProbe(Object result, int words, int refs, int arity, String name) {
      this.result = result;
      this.self = Info.blockWithFormal(this, 0, Abi.FUNCTION, name, words, refs, arity, 0, 0);
    }

    Info entry() {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      ran = true;
      f.r[0] = result;
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  /** Raising action: sets {@code f.raised} and returns {@code RAISE}. */
  private static final class RaiseAction extends Code {
    final HsException ex;
    private final Info self;

    RaiseAction(HsException ex) {
      this.ex = ex;
      this.self = Info.blockWithFormal(this, 0, Abi.FUNCTION, "w33b-raise", 0, 0, 1, 0, 0);
    }

    @Override
    public int run(int label, Fiber f) {
      f.raised = ex;
      return Abi.RAISE;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  /** Catch handler: records the run and delivers a fixed result. */
  private static final class CatchHandler extends Code {
    final Object result;
    int runs;
    private final Info self;

    CatchHandler(Object result) {
      this.result = result;
      this.self = Info.blockWithFormal(this, 0, Abi.FUNCTION, "w33b-catch-h", 0, 1, 2, 0, 0);
    }

    Info entry() {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      runs++;
      f.r[0] = result;
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  private static Fiber runVoidEntry(Info entry, Object target) {
    Fiber f = new Fiber(1000, 1 << 20, true);
    f.pushInfo(Stop.frame(0, 1));
    f.r[0] = target;
    f.next = entry;
    int status = Dispatcher.run(f);
    while (status == Abi.YIELD) {
      status = Dispatcher.run(f);
    }
    if (status != Abi.DONE && status != Abi.FAULT) {
      throw new IllegalStateException("unexpected status " + status);
    }
    return f;
  }

  private static void voidTailEmission() {
    try {
      String module = "W33BV";
      Map<String, byte[]> files = jcompile(module, voidDoc(module, "go", false));
      byte[] bytes = classBytes(files, module);
      new Loader(classesOnly(files)).verify("hs/main/" + module, "hs/main/" + module);
      check("w33b: tail void emits indy applyVoid",
          indyApplyCalls(bytes).contains("applyVoid"), "indy=" + indyApplyCalls(bytes));
      check("w33b: tail void drops Queue2VoidApply",
          !staticCalls(bytes, "ghcjvm/rts/Queue2VoidApply").contains("applyVoids"),
          "calls=" + staticCalls(bytes, "ghcjvm/rts/Queue2VoidApply"));
      Info entry = new Linker(files).link(module, "go", 2, List.of("lifted"), List.of("lifted"));
      // Pap target runs exactly.
      Con expected = intCon(71);
      ActionProbe probe = new ActionProbe(expected, 0, 0, 1, "w33b-v-pap");
      Pap pap = Pap.ofFunction(probe.entry());
      Fiber f = runVoidEntry(entry, pap);
      check("w33b: tail void Pap runs exact",
          probe.ran && f.r[0] == expected, "ran=" + probe.ran + " r0=" + f.r[0]);
      // Settled-Thunk indirection over the Pap resolves identically.
      Con expected2 = intCon(72);
      ActionProbe probe2 = new ActionProbe(expected2, 0, 0, 1, "w33b-v-thunk");
      Pap pap2 = Pap.ofFunction(probe2.entry());
      Thunk settled = new Thunk(Info.thunk(new ActionProbe(null, 0, 0, 1, "w33b-v-dummy"),
          0, "w33b-v-ind-thunk"));
      settled.publish(pap2);
      Fiber f2 = runVoidEntry(entry, settled);
      check("w33b: tail void settled-Thunk runs exact",
          probe2.ran && f2.r[0] == expected2, "ran=" + probe2.ran + " r0=" + f2.r[0]);
      // Bare formal-1 Info enters like its Pap image.
      Con expected3 = intCon(73);
      ActionProbe probe3 = new ActionProbe(expected3, 0, 0, 1, "w33b-v-info1");
      Fiber f3 = runVoidEntry(entry, probe3.entry());
      check("w33b: tail void bare Info/1 runs exact",
          probe3.ran && f3.r[0] == expected3, "ran=" + probe3.ran + " r0=" + f3.r[0]);
      // Bare formal-0 Info enters behind the void frame.
      Con expected4 = intCon(74);
      ActionProbe probe4 = new ActionProbe(expected4, 0, 0, 0, "w33b-v-info0");
      Fiber f4 = runVoidEntry(entry, probe4.entry());
      check("w33b: tail void bare Info/0 runs exact",
          probe4.ran && f4.r[0] == expected4, "ran=" + probe4.ran + " r0=" + f4.r[0]);
    } catch (Throwable t) {
      check("w33b: tail void emission", false, String.valueOf(t));
    }
  }

  private static void voidNonTailEpilogue() {
    try {
      String module = "W33BVN";
      Map<String, byte[]> files = jcompile(module, voidDoc(module, "go", true));
      byte[] bytes = classBytes(files, module);
      new Loader(classesOnly(files)).verify("hs/main/" + module, "hs/main/" + module);
      check("w33b: non-tail void emits indy applyVoid",
          indyApplyCalls(bytes).contains("applyVoid"), "indy=" + indyApplyCalls(bytes));
      check("w33b: non-tail void emits unknown-return epilogue",
          hasInvoke(bytes, "ghcjvm/rts/Fiber", "tryDirectUnknownReturn"), "missing");
      check("w33b: non-tail void drops Queue2VoidApply",
          !staticCalls(bytes, "ghcjvm/rts/Queue2VoidApply").contains("applyVoids"),
          "calls=" + staticCalls(bytes, "ghcjvm/rts/Queue2VoidApply"));
      Info entry = new Linker(files).link(module, "go", 2, List.of("lifted"), List.of("lifted"));
      // R1-shaped Pap (one captured ref) through the non-tail path.
      Con expected = intCon(75);
      ActionProbe probe = new ActionProbe(expected, 0, 1, 1, "w33b-vn-r1");
      Pap pap = new Pap.R1(probe.entry(), new Object(), 1);
      Fiber f = runVoidEntry(entry, pap);
      check("w33b: non-tail void R1 Pap runs exact",
          probe.ran && f.r[0] == expected, "ran=" + probe.ran + " r0=" + f.r[0]);
      // W1R1-shaped Pap (word-before-ref lane order in the callee image).
      Con expected2 = intCon(76);
      ActionProbe probe2 = new ActionProbe(expected2, 1, 1, 1, "w33b-vn-w1r1");
      Pap pap2 = new Pap.W1R1(probe2.entry(), 9L, new Object(),
          new byte[] {Abi.REP_INT, Abi.REP_REF}, 1);
      Fiber f2 = runVoidEntry(entry, pap2);
      check("w33b: non-tail void W1R1 Pap runs exact",
          probe2.ran && f2.r[0] == expected2, "ran=" + probe2.ran + " r0=" + f2.r[0]);
      check("w33b: non-tail void leaves stacks clean",
          f2.stackDepthRefs() == 0 && f2.stackDepthWords() == 0,
          "refs=" + f2.stackDepthRefs() + " words=" + f2.stackDepthWords());
    } catch (Throwable t) {
      check("w33b: non-tail void epilogue", false, String.valueOf(t));
    }
  }

  private static void voidKillSwitch() {
    PropGuard voidGuard = new PropGuard("ghcjvm.codegen.voidUnknownIndy", "false");
    try {
      {
        String module = "W33BVLegacy";
        Map<String, byte[]> files = jcompile(module, voidDoc(module, "go", false));
        byte[] bytes = classBytes(files, module);
        new Loader(classesOnly(files)).verify("hs/main/" + module, "hs/main/" + module);
        check("w33b: legacy void keeps applyVoids",
            staticCalls(bytes, "ghcjvm/rts/Queue2VoidApply").contains("applyVoids"),
            "calls=" + staticCalls(bytes, "ghcjvm/rts/Queue2VoidApply"));
        check("w33b: legacy void emits no indy applyVoid",
            !indyApplyCalls(bytes).contains("applyVoid"), "indy=" + indyApplyCalls(bytes));
        Info entry =
            new Linker(files).link(module, "go", 2, List.of("lifted"), List.of("lifted"));
        Con expected = intCon(77);
        ActionProbe probe = new ActionProbe(expected, 0, 0, 1, "w33b-v-legacy");
        Fiber f = runVoidEntry(entry, Pap.ofFunction(probe.entry()));
        check("w33b: legacy void runs exact",
            probe.ran && f.r[0] == expected, "ran=" + probe.ran + " r0=" + f.r[0]);
      }
    } catch (Throwable t) {
      check("w33b: void kill switch", false, String.valueOf(t));
    } finally {
      voidGuard.close();
    }
  }

  /** Fault parity plus the raising-action catch path for the void site. */
  private static void voidRtsParity() {
    try {
      String module = "W33BVF";
      Map<String, byte[]> files = jcompile(module, voidDoc(module, "go", false));
      byte[] bytes = classBytes(files, module);
      new Loader(classesOnly(files)).verify("hs/main/" + module, "hs/main/" + module);
      Info entry = new Linker(files).link(module, "go", 2, List.of("lifted"), List.of("lifted"));
      // Faulting Con target: compiled-site fault matches Apply.applyVoid.
      Con bad = intCon(78);
      Fiber fCon = new Fiber(1000, 1 << 20, true);
      fCon.pushInfo(Stop.frame(0, 1));
      fCon.r[0] = bad;
      fCon.next = entry;
      int conStatus = pump(fCon);
      Fiber refCon = new Fiber(1000, 1 << 20, true);
      int refStatus = Apply.applyVoid(refCon, bad);
      check("w33b: Con fault parity", conStatus == Abi.FAULT && refStatus == Abi.FAULT
          && String.valueOf(fCon.faultMessage()).equals(String.valueOf(refCon.faultMessage()))
          && String.valueOf(fCon.faultMessage())
              .contains("apply of void# to a non-function value"),
          "site=" + conStatus + "/" + fCon.faultMessage() + " ref=" + refStatus + "/"
              + refCon.faultMessage());
      // Null target: same fault parity.
      Fiber fNull = new Fiber(1000, 1 << 20, true);
      fNull.pushInfo(Stop.frame(0, 1));
      fNull.r[0] = null;
      fNull.next = entry;
      int nullStatus = pump(fNull);
      Fiber refNull = new Fiber(1000, 1 << 20, true);
      int refNullStatus = Apply.applyVoid(refNull, null);
      check("w33b: null fault parity", nullStatus == Abi.FAULT && refNullStatus == Abi.FAULT
          && String.valueOf(fNull.faultMessage()).equals(String.valueOf(refNull.faultMessage())),
          "site=" + nullStatus + "/" + fNull.faultMessage() + " ref=" + refNullStatus + "/"
              + refNull.faultMessage());
      // Raising IO action under catch#: handler delivers the mapped result.
      Con mapped = intCon(79);
      CatchHandler handlerCode = new CatchHandler(mapped);
      Pap handler = Pap.ofFunction(handlerCode.entry());
      HsException ex = new HsException(HsException.USER, intCon(80));
      RaiseAction raise = new RaiseAction(ex);
      Pap raising = Pap.ofFunction(raise.self);
      Code trampCode = new Code() {
        final Info self = Info.block(this, 0, Abi.FUNCTION, "<catch-handler>", 0, 2, 0, 0);

        @Override
        public int run(int label, Fiber f) {
          return Apply.applyRefVoid(f, f.r[1], f.r[0]);
        }

        @Override
        public Info info(int label) {
          return self;
        }
      };
      Info trampoline = trampCode.info(0);
      ReturnSink sink = new ReturnSink("w33b-void-catch-ret");
      Fiber f = new Fiber(1000, 1 << 20, true);
      f.mask = Abi.UNMASKED;
      if (!f.reserve(4, 8)) {
        throw new IllegalStateException("reserve: " + f.faultMessage());
      }
      f.pushInfo(Stop.frame(0, 1));
      if (!f.reserve(0, 1)) {
        throw new IllegalStateException("reserve: " + f.faultMessage());
      }
      f.pushInfo(sink.frame);
      if (!CatchFrame.pushCompiledWithPop(f, trampoline, handler, Abi.UNMASKED, sink.frame)) {
        throw new IllegalStateException("push: " + f.faultMessage());
      }
      f.r[0] = raising;
      f.next = entry;
      int done = pump(f);
      check("w33b: raising void action caught", done == Abi.DONE, "done=" + done);
      check("w33b: raising void action delivers",
          sink.delivered.size() == 1 && sink.delivered.get(0) == mapped,
          "delivered=" + sink.delivered);
      check("w33b: raising void handler ran once", handlerCode.runs == 1,
          "runs=" + handlerCode.runs);
    } catch (Throwable t) {
      check("w33b: void RTS parity", false, String.valueOf(t));
    }
  }

  // --------------------------------------- Pillar 3: flat exact PIC

  /**
   * Probe carrying one bound {@code $direct} worker per saturated lane
   * image plus the megamorphic {@code runDirect*} dispatch counters (which
   * must stay zero on the exact path).
   */
  private static final class ExactProbe extends Code {
    final Info self;
    final Object result;
    final long[] seenW = new long[4];
    final Object[] seenR = new Object[4];
    int boundCalls;
    int directCalls;

    ExactProbe(String name, int words, int refs, int arity, Object result) {
      this.result = result;
      this.self = Info.blockWithFormal(this, 0, Abi.FUNCTION, name, words, refs, arity, 0, 0);
    }

    void reset() {
      boundCalls = 0;
      directCalls = 0;
      java.util.Arrays.fill(seenW, Long.MIN_VALUE);
      java.util.Arrays.fill(seenR, null);
    }

    public int e00(Fiber f) {
      boundCalls++;
      f.r[0] = result;
      return Abi.RETURN;
    }

    public int eW1(Fiber f, long w0) {
      boundCalls++;
      seenW[0] = w0;
      f.r[0] = result;
      return Abi.RETURN;
    }

    public int eW2(Fiber f, long w0, long w1) {
      boundCalls++;
      seenW[0] = w0;
      seenW[1] = w1;
      f.r[0] = result;
      return Abi.RETURN;
    }

    public int eW3(Fiber f, long w0, long w1, long w2) {
      boundCalls++;
      seenW[0] = w0;
      seenW[1] = w1;
      seenW[2] = w2;
      f.r[0] = result;
      return Abi.RETURN;
    }

    public int eR1(Fiber f, Object r0) {
      boundCalls++;
      seenR[0] = r0;
      f.r[0] = result;
      return Abi.RETURN;
    }

    public int eR2(Fiber f, Object r0, Object r1) {
      boundCalls++;
      seenR[0] = r0;
      seenR[1] = r1;
      f.r[0] = result;
      return Abi.RETURN;
    }

    public int eR3(Fiber f, Object r0, Object r1, Object r2) {
      boundCalls++;
      seenR[0] = r0;
      seenR[1] = r1;
      seenR[2] = r2;
      f.r[0] = result;
      return Abi.RETURN;
    }

    public int eW1R1(Fiber f, long w0, Object r0) {
      boundCalls++;
      seenW[0] = w0;
      seenR[0] = r0;
      f.r[0] = result;
      return Abi.RETURN;
    }

    public int eW2R1(Fiber f, long w0, long w1, Object r0) {
      boundCalls++;
      seenW[0] = w0;
      seenW[1] = w1;
      seenR[0] = r0;
      f.r[0] = result;
      return Abi.RETURN;
    }

    public int eW1R2(Fiber f, long w0, Object r0, Object r1) {
      boundCalls++;
      seenW[0] = w0;
      seenR[0] = r0;
      seenR[1] = r1;
      f.r[0] = result;
      return Abi.RETURN;
    }

    @Override
    public int run(int label, Fiber f) {
      seenW[0] = f.w[0];
      seenW[1] = f.w[1];
      seenW[2] = f.w[2];
      seenW[3] = f.w[3];
      seenR[0] = f.r[0];
      seenR[1] = f.r[1];
      seenR[2] = f.r[2];
      seenR[3] = f.r[3];
      f.r[0] = result;
      return Abi.RETURN;
    }

    @Override
    public int runDirect0(int label, Fiber f) {
      directCalls++;
      return super.runDirect0(label, f);
    }

    @Override
    public int runDirectW1(int label, Fiber f, long w0) {
      directCalls++;
      return super.runDirectW1(label, f, w0);
    }

    @Override
    public int runDirectW2(int label, Fiber f, long w0, long w1) {
      directCalls++;
      return super.runDirectW2(label, f, w0, w1);
    }

    @Override
    public int runDirectW3(int label, Fiber f, long w0, long w1, long w2) {
      directCalls++;
      return super.runDirectW3(label, f, w0, w1, w2);
    }

    @Override
    public int runDirectR1(int label, Fiber f, Object r0) {
      directCalls++;
      return super.runDirectR1(label, f, r0);
    }

    @Override
    public int runDirectR2(int label, Fiber f, Object r0, Object r1) {
      directCalls++;
      return super.runDirectR2(label, f, r0, r1);
    }

    @Override
    public int runDirectR3(int label, Fiber f, Object r0, Object r1, Object r2) {
      directCalls++;
      return super.runDirectR3(label, f, r0, r1, r2);
    }

    @Override
    public int runDirectW1R1(int label, Fiber f, long w0, Object r0) {
      directCalls++;
      return super.runDirectW1R1(label, f, w0, r0);
    }

    @Override
    public int runDirectW2R1(int label, Fiber f, long w0, long w1, Object r0) {
      directCalls++;
      return super.runDirectW2R1(label, f, w0, w1, r0);
    }

    @Override
    public int runDirectW1R2(int label, Fiber f, long w0, Object r0, Object r1) {
      directCalls++;
      return super.runDirectW1R2(label, f, w0, r0, r1);
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  /** Build the flat {@code Pap} of the named shape over {@code fun}. */
  private static Pap makeFlatPap(String shape, Info fun, int arity, long[] capW, Object[] capR) {
    return switch (shape) {
      case "C0" -> new Pap.C0(fun, arity);
      case "W1" -> new Pap.W1(fun, capW[0], arity);
      case "W2" -> new Pap.W2(fun, capW[0], capW[1], arity);
      case "R1" -> new Pap.R1(fun, capR[0], arity);
      case "R2" -> new Pap.R2(fun, capR[0], capR[1], arity);
      case "W1R1" -> new Pap.W1R1(fun, capW[0], capR[0],
          new byte[] {Abi.REP_INT, Abi.REP_REF}, arity);
      default -> throw new IllegalArgumentException("shape " + shape);
    };
  }

  private static long[] longs(long... vs) {
    return vs;
  }

  private static Object[] refs(Object... vs) {
    return vs;
  }

  /**
   * One exact-class combo: bootstrap the named site, populate it with the
   * flat {@code Pap}, assert {@code Apply} parity on the miss path, then
   * assert the guarded call delivers the exact result (fast mode: through
   * the bound {@code $direct} entry with zero megamorphic dispatches).
   * {@code siteArgs} are the trailing site arguments; {@code expW}/{@code
   * expR} are the lane images the bound entry must observe (words first).
   */
  private static void exactCombo(String site, int words, int refs, int arity,
      String papShape, long[] capW, Object[] capR, Object[] siteArgs,
      String boundMethod, MethodType boundMt,
      long[] expW, Object[] expR, String tag) throws Throwable {
    MethodHandles.Lookup lookup = MethodHandles.lookup();
    Con expected = intCon(1000 + tag.hashCode() % 500);
    ExactProbe probe = new ExactProbe("w33b-" + tag, words, refs, arity, expected);
    MethodHandle entry =
        lookup.findVirtual(ExactProbe.class, boundMethod, boundMt).bindTo(probe);
    probe.self.attachDirectEntry(entry);
    Pap pap = makeFlatPap(papShape, probe.self, arity, capW, capR);
    MethodType siteMt;
    CallSite callSite;
    switch (site) {
      case "Void" -> {
        siteMt = MethodType.methodType(int.class, Fiber.class, Object.class);
        callSite = ApplyBootstrap.bootstrapVoid(lookup, "applyVoid", siteMt);
      }
      case "Ref" -> {
        siteMt = MethodType.methodType(int.class, Fiber.class, Object.class, Object.class);
        callSite = ApplyBootstrap.bootstrapRef(lookup, "applyRef", siteMt);
      }
      case "Word" -> {
        siteMt = MethodType.methodType(int.class, Fiber.class, Object.class, long.class);
        callSite = ApplyBootstrap.bootstrapWord(lookup, "applyWord", siteMt);
      }
      case "RV" -> {
        siteMt = MethodType.methodType(int.class, Fiber.class, Object.class, Object.class);
        callSite = ApplyBootstrap.bootstrapRV(lookup, "applyRefVoid", siteMt);
      }
      case "WV" -> {
        siteMt = MethodType.methodType(int.class, Fiber.class, Object.class, long.class);
        callSite = ApplyBootstrap.bootstrapWV(lookup, "applyWordVoid", siteMt);
      }
      default -> throw new IllegalArgumentException("site " + site);
    }
    MethodHandle inv = callSite.dynamicInvoker();
    List<Object> popArgs = new ArrayList<>();
    Fiber f0 = freshFiber();
    popArgs.add(f0);
    popArgs.add(pap);
    popArgs.addAll(List.of(siteArgs));
    int populateSt = (int) inv.invokeWithArguments(popArgs);
    Fiber g0 = freshFiber();
    int applySt = applyParity(site, g0, pap, siteArgs);
    check("w33b: " + tag + " populate status identical",
        populateSt == applySt, "pic=" + populateSt + " apply=" + applySt);
    check("w33b: " + tag + " populate stack identical",
        f0.stackDepthRefs() == g0.stackDepthRefs()
            && f0.stackDepthWords() == g0.stackDepthWords() && f0.next == g0.next,
        "pic=" + f0.stackDepthRefs() + " apply=" + g0.stackDepthRefs());
    probe.reset();
    Fiber f1 = freshFiber();
    ReturnSink sink = null;
    if (!isFast()) {
      if (!f1.reserve(4, 8)) {
        throw new IllegalStateException("reserve: " + f1.faultMessage());
      }
      f1.pushInfo(Stop.frame(0, 1));
      sink = new ReturnSink("w33b-exact-ret-" + tag);
      if (!f1.reserve(0, 1)) {
        throw new IllegalStateException("reserve: " + f1.faultMessage());
      }
      f1.pushInfo(sink.frame);
    }
    List<Object> guardArgs = new ArrayList<>();
    guardArgs.add(f1);
    guardArgs.add(pap);
    guardArgs.addAll(List.of(siteArgs));
    int guardedSt = (int) inv.invokeWithArguments(guardArgs);
    if (isFast()) {
      check("w33b: " + tag + " guarded delivers exact",
          guardedSt == Abi.RETURN && f1.r[0] == expected,
          "st=" + guardedSt + " r0=" + f1.r[0]);
      check("w33b: " + tag + " guarded runs the bound entry inline", probe.boundCalls == 1,
          "bound=" + probe.boundCalls);
      check("w33b: " + tag + " guarded skips megamorphic dispatch", probe.directCalls == 0,
          "direct=" + probe.directCalls);
      boolean lanesOk = true;
      for (int i = 0; i < expW.length; i++) {
        lanesOk &= probe.seenW[i] == expW[i];
      }
      for (int i = 0; i < expR.length; i++) {
        lanesOk &= probe.seenR[i] == expR[i];
      }
      check("w33b: " + tag + " guarded observes lane order", lanesOk,
          "w=" + java.util.Arrays.toString(probe.seenW) + " r="
              + java.util.Arrays.toString(probe.seenR));
    } else {
      Fiber g1 = freshFiber();
      int refSt = applyParity(site, g1, pap, siteArgs);
      check("w33b: " + tag + " default keeps register path",
          guardedSt == Abi.CONTINUE && guardedSt == refSt && probe.boundCalls == 0
              && f1.next == probe.self,
          "st=" + guardedSt + " ref=" + refSt + " bound=" + probe.boundCalls);
      int done = pump(f1);
      check("w33b: " + tag + " default delivers exact",
          done == Abi.DONE && sink.delivered.size() == 1 && sink.delivered.get(0) == expected,
          "done=" + done + " delivered=" + sink.delivered);
    }
  }

  /** The {@code Apply} entrypoint matching the named indy site (parity twin). */
  private static int applyParity(String site, Fiber f, Pap pap, Object[] siteArgs) {
    return switch (site) {
      case "Void" -> Apply.applyVoid(f, pap);
      case "Ref" -> Apply.apply1R(f, pap, siteArgs[0]);
      case "Word" -> Apply.apply1W(f, pap, (long) siteArgs[0]);
      case "RV" -> Apply.applyRefVoid(f, pap, siteArgs[0]);
      case "WV" -> Apply.applyWordVoid(f, pap, (long) siteArgs[0]);
      default -> throw new IllegalArgumentException("site " + site);
    };
  }

  /** Method type of a bound entry: {@code (Fiber, lanes..., result ignored)}. */
  private static MethodType entryMt(Class<?>... lanes) {
    Class<?>[] params = new Class<?>[1 + lanes.length];
    params[0] = Fiber.class;
    System.arraycopy(lanes, 0, params, 1, lanes.length);
    return MethodType.methodType(int.class, params);
  }

  private static void flatExactPaths() {
    Object a0 = new Object();
    Object a1 = new Object();
    Object a2 = new Object();
    long w0 = 0x1111111111111111L;
    long w1 = 0x2222222222222222L;
    long w2 = 0x3333333333333333L;
    Con conArg = intCon(91);
    try {
      // fastVoid: saturated (cw, cr) == fun lanes, arityLeft 1.
      exactCombo("Void", 0, 0, 1, "C0", longs(), refs(), new Object[] {},
          "e00", entryMt(), longs(), refs(), "void-c0");
      exactCombo("Void", 1, 0, 1, "W1", longs(w0), refs(), new Object[] {},
          "eW1", entryMt(long.class), longs(w0), refs(), "void-w1");
      exactCombo("Void", 2, 0, 1, "W2", longs(w0, w1), refs(), new Object[] {},
          "eW2", entryMt(long.class, long.class), longs(w0, w1), refs(), "void-w2");
      exactCombo("Void", 0, 1, 1, "R1", longs(), refs(a0), new Object[] {},
          "eR1", entryMt(Object.class), longs(), refs(a0), "void-r1");
      exactCombo("Void", 0, 2, 1, "R2", longs(), refs(a0, a1), new Object[] {},
          "eR2", entryMt(Object.class, Object.class), longs(), refs(a0, a1), "void-r2");
      exactCombo("Void", 1, 1, 1, "W1R1", longs(w0), refs(a0), new Object[] {},
          "eW1R1", entryMt(long.class, Object.class), longs(w0), refs(a0), "void-w1r1");
      // fastRef: saturated (cw, cr + 1); the opaque-pap W2 shape takes a Con arg.
      exactCombo("Ref", 0, 1, 1, "C0", longs(), refs(), new Object[] {a0},
          "eR1", entryMt(Object.class), longs(), refs(a0), "ref-c0");
      exactCombo("Ref", 1, 1, 1, "W1", longs(w0), refs(), new Object[] {a1},
          "eW1R1", entryMt(long.class, Object.class), longs(w0), refs(a1), "ref-w1");
      exactCombo("Ref", 2, 1, 1, "W2", longs(w0, w1), refs(), new Object[] {conArg},
          "eW2R1", entryMt(long.class, long.class, Object.class), longs(w0, w1),
          refs(conArg), "ref-w2");
      exactCombo("Ref", 0, 2, 1, "R1", longs(), refs(a0), new Object[] {a1},
          "eR2", entryMt(Object.class, Object.class), longs(), refs(a0, a1), "ref-r1");
      exactCombo("Ref", 0, 3, 1, "R2", longs(), refs(a0, a1), new Object[] {a2},
          "eR3", entryMt(Object.class, Object.class, Object.class), longs(),
          refs(a0, a1, a2), "ref-r2");
      exactCombo("Ref", 1, 2, 1, "W1R1", longs(w0), refs(a0), new Object[] {a1},
          "eW1R2", entryMt(long.class, Object.class, Object.class), longs(w0),
          refs(a0, a1), "ref-w1r1");
      // fastWord: saturated (cw + 1, cr); W1R1 keeps words-before-refs.
      exactCombo("Word", 1, 0, 1, "C0", longs(), refs(), new Object[] {w2},
          "eW1", entryMt(long.class), longs(w2), refs(), "word-c0");
      exactCombo("Word", 2, 0, 1, "W1", longs(w0), refs(), new Object[] {w2},
          "eW2", entryMt(long.class, long.class), longs(w0, w2), refs(), "word-w1");
      exactCombo("Word", 3, 0, 1, "W2", longs(w0, w1), refs(), new Object[] {w2},
          "eW3", entryMt(long.class, long.class, long.class), longs(w0, w1, w2),
          refs(), "word-w2");
      exactCombo("Word", 1, 1, 1, "R1", longs(), refs(a0), new Object[] {w2},
          "eW1R1", entryMt(long.class, Object.class), longs(w2), refs(a0), "word-r1");
      exactCombo("Word", 1, 2, 1, "R2", longs(), refs(a0, a1), new Object[] {w2},
          "eW1R2", entryMt(long.class, Object.class, Object.class), longs(w2),
          refs(a0, a1), "word-r2");
      exactCombo("Word", 2, 1, 1, "W1R1", longs(w0), refs(a0), new Object[] {w2},
          "eW2R1", entryMt(long.class, long.class, Object.class), longs(w0, w2),
          refs(a0), "word-w1r1");
      // fastRV / fastWV: two-lane saturation, arityLeft 2.
      exactCombo("RV", 0, 1, 2, "C0", longs(), refs(), new Object[] {a0},
          "eR1", entryMt(Object.class), longs(), refs(a0), "rv-c0");
      exactCombo("RV", 1, 1, 2, "W1", longs(w0), refs(), new Object[] {a1},
          "eW1R1", entryMt(long.class, Object.class), longs(w0), refs(a1), "rv-w1");
      exactCombo("RV", 2, 1, 2, "W2", longs(w0, w1), refs(), new Object[] {a2},
          "eW2R1", entryMt(long.class, long.class, Object.class), longs(w0, w1),
          refs(a2), "rv-w2");
      exactCombo("RV", 0, 2, 2, "R1", longs(), refs(a0), new Object[] {a1},
          "eR2", entryMt(Object.class, Object.class), longs(), refs(a0, a1), "rv-r1");
      exactCombo("RV", 0, 3, 2, "R2", longs(), refs(a0, a1), new Object[] {a2},
          "eR3", entryMt(Object.class, Object.class, Object.class), longs(),
          refs(a0, a1, a2), "rv-r2");
      exactCombo("RV", 1, 2, 2, "W1R1", longs(w0), refs(a0), new Object[] {a1},
          "eW1R2", entryMt(long.class, Object.class, Object.class), longs(w0),
          refs(a0, a1), "rv-w1r1");
      exactCombo("WV", 1, 0, 2, "C0", longs(), refs(), new Object[] {w2},
          "eW1", entryMt(long.class), longs(w2), refs(), "wv-c0");
      exactCombo("WV", 2, 0, 2, "W1", longs(w0), refs(), new Object[] {w2},
          "eW2", entryMt(long.class, long.class), longs(w0, w2), refs(), "wv-w1");
      exactCombo("WV", 3, 0, 2, "W2", longs(w0, w1), refs(), new Object[] {w2},
          "eW3", entryMt(long.class, long.class, long.class), longs(w0, w1, w2),
          refs(), "wv-w2");
      exactCombo("WV", 1, 1, 2, "R1", longs(), refs(a0), new Object[] {w2},
          "eW1R1", entryMt(long.class, Object.class), longs(w2), refs(a0), "wv-r1");
      exactCombo("WV", 1, 2, 2, "R2", longs(), refs(a0, a1), new Object[] {w2},
          "eW1R2", entryMt(long.class, Object.class, Object.class), longs(w2),
          refs(a0, a1), "wv-r2");
      exactCombo("WV", 2, 1, 2, "W1R1", longs(w0), refs(a0), new Object[] {w2},
          "eW2R1", entryMt(long.class, long.class, Object.class), longs(w0, w2),
          refs(a0), "wv-w1r1");
    } catch (Throwable t) {
      check("w33b: flat exact paths", false, String.valueOf(t));
    }
  }

  /** Generalization: a second exact class (or Thunk/bare-Info) keeps results exact. */
  private static void flatExactGeneralize() {
    try {
      MethodHandles.Lookup lookup = MethodHandles.lookup();
      // W1 then N over the same (fun, 1, 0, 1): exact generalizes to the
      // class-agnostic guard with identical results.
      {
        Con expected = intCon(201);
        ExactProbe probe = new ExactProbe("w33b-gen-w1", 1, 1, 1, expected);
        MethodHandle entry = lookup.findVirtual(ExactProbe.class, "eW1R1",
            entryMt(long.class, Object.class)).bindTo(probe);
        probe.self.attachDirectEntry(entry);
        Pap w1 = new Pap.W1(probe.self, 0xAL, 1);
        Object arg = new Object();
        CallSite site = ApplyBootstrap.bootstrapRef(lookup, "applyRef",
            MethodType.methodType(int.class, Fiber.class, Object.class, Object.class));
        MethodHandle inv = site.dynamicInvoker();
        Fiber f0 = freshFiber();
        check("w33b: generalize W1 populates",
            (int) inv.invokeWithArguments(List.of(f0, (Object) w1, arg)) >= 0, "populate");
        probe.reset();
        Fiber f1 = freshFiber();
        int st1 = (int) inv.invokeWithArguments(List.of(f1, (Object) w1, arg));
        boolean firstOk = isFast()
            ? (st1 == Abi.RETURN && f1.r[0] == expected && probe.boundCalls == 1)
            : (st1 == Abi.CONTINUE);
        check("w33b: generalize W1 first call exact", firstOk,
            "st=" + st1 + " bound=" + probe.boundCalls);
        Pap n = Pap.ofN(Pap.descriptor("w33b/gen-n"), probe.self, new long[] {0xAL},
            new Object[0], new byte[] {Abi.REP_INT}, 1);
        Fiber f2 = freshFiber();
        ReturnSink sink = null;
        if (!isFast()) {
          if (!f2.reserve(4, 8)) {
            throw new IllegalStateException("reserve");
          }
          f2.pushInfo(Stop.frame(0, 1));
          sink = new ReturnSink("w33b-gen-n-ret");
          if (!f2.reserve(0, 1)) {
            throw new IllegalStateException("reserve");
          }
          f2.pushInfo(sink.frame);
        }
        int st2 = (int) inv.invokeWithArguments(List.of(f2, (Object) n, arg));
        if (isFast()) {
          check("w33b: generalize N call delivers exact",
              st2 == Abi.RETURN && f2.r[0] == expected, "st=" + st2 + " r0=" + f2.r[0]);
        } else {
          int done = pump(f2);
          check("w33b: generalize N call delivers exact",
              done == Abi.DONE && sink.delivered.size() == 1
                  && sink.delivered.get(0) == expected,
              "done=" + done + " delivered=" + sink.delivered);
        }
        probe.reset();
        Fiber f3 = freshFiber();
        ReturnSink sink3 = null;
        if (!isFast()) {
          if (!f3.reserve(4, 8)) {
            throw new IllegalStateException("reserve");
          }
          f3.pushInfo(Stop.frame(0, 1));
          sink3 = new ReturnSink("w33b-gen-w1-ret");
          if (!f3.reserve(0, 1)) {
            throw new IllegalStateException("reserve");
          }
          f3.pushInfo(sink3.frame);
        }
        int st3 = (int) inv.invokeWithArguments(List.of(f3, (Object) w1, arg));
        if (isFast()) {
          check("w33b: generalize W1 post-generalization exact",
              st3 == Abi.RETURN && f3.r[0] == expected, "st=" + st3 + " r0=" + f3.r[0]);
        } else {
          int done = pump(f3);
          check("w33b: generalize W1 post-generalization exact",
              done == Abi.DONE && sink3.delivered.size() == 1
                  && sink3.delivered.get(0) == expected,
              "done=" + done + " delivered=" + sink3.delivered);
        }
      }
      // Thunk indirection over Pap.W2 then the Pap itself: both exact.
      {
        Con expected = intCon(202);
        ExactProbe probe = new ExactProbe("w33b-gen-thunk", 2, 1, 1, expected);
        MethodHandle entry = lookup.findVirtual(ExactProbe.class, "eW2R1",
            entryMt(long.class, long.class, Object.class)).bindTo(probe);
        probe.self.attachDirectEntry(entry);
        Pap w2 = new Pap.W2(probe.self, 0xBL, 0xCL, 1);
        Object arg = intCon(203);
        CallSite site = ApplyBootstrap.bootstrapRef(lookup, "applyRef",
            MethodType.methodType(int.class, Fiber.class, Object.class, Object.class));
        MethodHandle inv = site.dynamicInvoker();
        Fiber f0 = freshFiber();
        check("w33b: thunk-site W2 populates",
            (int) inv.invokeWithArguments(List.of(f0, (Object) w2, arg)) >= 0, "populate");
        Thunk settled = new Thunk(
            Info.thunk(new ExactProbe("w33b-gen-dummy", 0, 0, 1, null), 0, "w33b-gen-ind"));
        settled.publish(w2);
        if (isFast()) {
          Fiber f1 = freshFiber();
          int st1 = (int) inv.invokeWithArguments(List.of(f1, (Object) settled, arg));
          check("w33b: Thunk-over-W2 delivers exact",
              st1 == Abi.RETURN && f1.r[0] == expected, "st=" + st1 + " r0=" + f1.r[0]);
          probe.reset();
          Fiber f1b = freshFiber();
          int st1b = (int) inv.invokeWithArguments(List.of(f1b, (Object) settled, arg));
          check("w33b: Thunk-over-W2 hits generalized bound PIC on repeat",
              st1b == Abi.RETURN && f1b.r[0] == expected && probe.boundCalls == 1,
              "st=" + st1b + " bound=" + probe.boundCalls);
        } else {
          // Default mode declines the synchronous force (ENTER): drive the
          // transfer inside a fiber entry so the dispatcher resolves it.
          Fiber f1 = freshFiber();
          if (!f1.reserve(4, 8)) {
            throw new IllegalStateException("reserve");
          }
          f1.pushInfo(Stop.frame(0, 1));
          ReturnSink sink = new ReturnSink("w33b-gen-thunk-ret");
          if (!f1.reserve(0, 1)) {
            throw new IllegalStateException("reserve");
          }
          f1.pushInfo(sink.frame);
          IndyDriver driver = new IndyDriver("w33b-gen-thunk-drv", inv, settled, arg);
          f1.next = driver.entry;
          int done = pump(f1);
          check("w33b: Thunk-over-W2 delivers exact",
              done == Abi.DONE && sink.delivered.size() == 1
                  && sink.delivered.get(0) == expected,
              "done=" + done + " delivered=" + sink.delivered
                  + " drv=" + driver.lastStatus + " fault=" + f1.faultMessage());
        }
        probe.reset();
        Fiber f2 = freshFiber();
        int st2 = (int) inv.invokeWithArguments(List.of(f2, (Object) w2, arg));
        if (isFast()) {
          check("w33b: W2 after Thunk still exact",
              st2 == Abi.RETURN && f2.r[0] == expected && probe.boundCalls == 1,
              "st=" + st2 + " bound=" + probe.boundCalls);
        } else {
          Fiber g2 = freshFiber();
          int refSt = Apply.apply1R(g2, w2, arg);
          check("w33b: W2 after Thunk keeps parity", st2 == refSt, "st=" + st2);
        }
      }
      // Bare Info after Pap.C0 on the void site: both exact, no miscast.
      {
        Con expected = intCon(204);
        ExactProbe probe = new ExactProbe("w33b-gen-info", 0, 0, 1, expected);
        MethodHandle entry =
            lookup.findVirtual(ExactProbe.class, "e00", entryMt()).bindTo(probe);
        probe.self.attachDirectEntry(entry);
        Pap c0 = new Pap.C0(probe.self, 1);
        CallSite site = ApplyBootstrap.bootstrapVoid(lookup, "applyVoid",
            MethodType.methodType(int.class, Fiber.class, Object.class));
        MethodHandle inv = site.dynamicInvoker();
        Fiber f0 = freshFiber();
        check("w33b: void-site C0 populates",
            (int) inv.invokeWithArguments(List.of(f0, (Object) c0)) >= 0, "populate");
        Fiber f1 = freshFiber();
        ReturnSink sink = null;
        if (!isFast()) {
          if (!f1.reserve(4, 8)) {
            throw new IllegalStateException("reserve");
          }
          f1.pushInfo(Stop.frame(0, 1));
          sink = new ReturnSink("w33b-gen-info-ret");
          if (!f1.reserve(0, 1)) {
            throw new IllegalStateException("reserve");
          }
          f1.pushInfo(sink.frame);
        }
        int st1 = (int) inv.invokeWithArguments(List.of(f1, (Object) probe.self));
        if (isFast()) {
          check("w33b: bare Info after C0 delivers exact",
              st1 == Abi.RETURN && f1.r[0] == expected, "st=" + st1 + " r0=" + f1.r[0]);
        } else {
          int done = pump(f1);
          check("w33b: bare Info after C0 delivers exact",
              done == Abi.DONE && sink.delivered.size() == 1
                  && sink.delivered.get(0) == expected,
              "done=" + done + " delivered=" + sink.delivered);
        }
        Fiber f2 = freshFiber();
        int st2 = (int) inv.invokeWithArguments(List.of(f2, (Object) c0));
        if (isFast()) {
          check("w33b: C0 after bare Info still exact",
              st2 == Abi.RETURN && f2.r[0] == expected, "st=" + st2 + " r0=" + f2.r[0]);
        } else {
          Fiber g2 = freshFiber();
          int refSt = Apply.applyVoid(g2, c0);
          check("w33b: C0 after bare Info keeps parity", st2 == refSt, "st=" + st2);
        }
      }
      // Kill-switch parity: the general path delivers identical results.
      PropGuard picGuard = new PropGuard("ghcjvm.rts.flatExactPic", "false");
      try {
        Con expected = intCon(205);
        ExactProbe probe = new ExactProbe("w33b-gen-off", 2, 1, 1, expected);
        MethodHandle entry = lookup.findVirtual(ExactProbe.class, "eW2R1",
            entryMt(long.class, long.class, Object.class)).bindTo(probe);
        probe.self.attachDirectEntry(entry);
        Pap w2 = new Pap.W2(probe.self, 0xDL, 0xEL, 1);
        Object arg = intCon(206);
        CallSite site = ApplyBootstrap.bootstrapRef(lookup, "applyRef",
            MethodType.methodType(int.class, Fiber.class, Object.class, Object.class));
        MethodHandle inv = site.dynamicInvoker();
        Fiber f0 = freshFiber();
        check("w33b: flatExactPic=false populates",
            (int) inv.invokeWithArguments(List.of(f0, (Object) w2, arg)) >= 0, "populate");
        Fiber f1 = freshFiber();
        ReturnSink sink = null;
        if (!isFast()) {
          if (!f1.reserve(4, 8)) {
            throw new IllegalStateException("reserve");
          }
          f1.pushInfo(Stop.frame(0, 1));
          sink = new ReturnSink("w33b-gen-off-ret");
          if (!f1.reserve(0, 1)) {
            throw new IllegalStateException("reserve");
          }
          f1.pushInfo(sink.frame);
        }
        int st1 = (int) inv.invokeWithArguments(List.of(f1, (Object) w2, arg));
        if (isFast()) {
          check("w33b: flatExactPic=false delivers exact",
              st1 == Abi.RETURN && f1.r[0] == expected, "st=" + st1 + " r0=" + f1.r[0]);
        } else {
          int done = pump(f1);
          check("w33b: flatExactPic=false delivers exact",
              done == Abi.DONE && sink.delivered.size() == 1
                  && sink.delivered.get(0) == expected,
              "done=" + done + " delivered=" + sink.delivered);
        }
      } finally {
        picGuard.close();
      }
    } catch (Throwable t) {
      check("w33b: flat exact generalization", false, String.valueOf(t));
    }
  }

  /** Bytecode compactness of the exact guard and one specialization. */
  private static void flatExactSizes() {
    try {
      byte[] bytes;
      try (InputStream in =
          ApplyBootstrap.class.getResourceAsStream("ApplyBootstrap.class")) {
        if (in == null) {
          check("w33b: ApplyBootstrap bytes load", false, "no resource");
          return;
        }
        bytes = in.readAllBytes();
      }
      int guardLen = codeLengthOf(bytes, "testExactPap");
      int guardVoidLen = codeLengthOf(bytes, "testExactVoid");
      int guardRefLen = codeLengthOf(bytes, "testExactRef");
      int guardWordLen = codeLengthOf(bytes, "testExactWord");
      int directLen = codeLengthOf(bytes, "directRefW2");
      System.out.println("w33b testExactPap code length = " + guardLen);
      System.out.println("w33b testExactRef code length = " + guardRefLen);
      System.out.println("w33b directRefW2 code length = " + directLen);
      check("w33b: testExactPap stays tiny", guardLen >= 0 && guardLen <= 40,
          "len=" + guardLen);
      check("w33b: testExactVoid stays tiny", guardVoidLen >= 0 && guardVoidLen <= 45,
          "len=" + guardVoidLen);
      check("w33b: testExactRef stays tiny", guardRefLen >= 0 && guardRefLen <= 45,
          "len=" + guardRefLen);
      check("w33b: testExactWord stays tiny", guardWordLen >= 0 && guardWordLen <= 45,
          "len=" + guardWordLen);
      check("w33b: directRefW2 stays tiny", directLen >= 0 && directLen <= 80,
          "len=" + directLen);
    } catch (Throwable t) {
      check("w33b: flat exact sizes", false, String.valueOf(t));
    }
  }

  private static int codeLengthOf(byte[] bytes, String methodName) throws Exception {
    for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
      if (!m.methodName().stringValue().equals(methodName)) {
        continue;
      }
      if (m.code().orElse(null) instanceof CodeAttribute attr) {
        return attr.codeLength();
      }
    }
    return -1;
  }
}
