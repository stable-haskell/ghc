// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.compiler.Jstg.Alt;
import ghcjvm.compiler.Jstg.App;
import ghcjvm.compiler.Jstg.Arg;
import ghcjvm.compiler.Jstg.Bind;
import ghcjvm.compiler.Jstg.BindGroup;
import ghcjvm.compiler.Jstg.Binder;
import ghcjvm.compiler.Jstg.AltType;
import ghcjvm.compiler.Jstg.CaseE;
import ghcjvm.compiler.Jstg.Closure;
import ghcjvm.compiler.Jstg.ConE;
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
import ghcjvm.compiler.Jstg.LitE;
import ghcjvm.compiler.Jstg.Op;
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.compiler.Jstg.VarArg;
import ghcjvm.compiler.opt.JstgOpt;
import ghcjvm.compiler.opt.OptCtx;
import ghcjvm.compiler.opt.PeepholeLicmPass;
import ghcjvm.rts.Abi;
import ghcjvm.rts.BigNatOps;
import ghcjvm.rts.ByteArray;
import ghcjvm.rts.Code;
import ghcjvm.rts.Con;
import ghcjvm.rts.FfiDowncallBootstrap;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.Info;
import ghcjvm.rts.MallocOps;
import ghcjvm.rts.Thunk;
import ghcjvm.rts.Weak;
import java.lang.invoke.CallSite;
import java.lang.invoke.ConstantCallSite;
import java.lang.invoke.MethodHandle;
import java.lang.invoke.MethodHandles;
import java.lang.invoke.MethodType;
import java.math.BigInteger;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Set;

/**
 * Wave 34V gate: exact {@code (int)int} verified-leaf downcalls, the
 * lock-free {@code Weak} trigger fast path, the inlined unboxed
 * {@code FoldShowLowering} consumer, and the {@code (2 :: Integer) ^ bits}
 * {@code pow2} outline.
 *
 * <p>Covers the four WO-W34V slices against independent oracles (every
 * oracle lives only inside this test): (1) a compiled C
 * {@code word32 -> word32} leaf resolves a verified plan whose pristine
 * {@code critical(false)} handle already has the {@code (int)int}
 * call-site type (zero adapters), with bit-identical signed/unsigned
 * boundary values through the bootstrap and the boxed oracle; (2) the
 * {@code Weak} trigger fast path preserves {@code mk}/explicit-finalize
 * semantics; (3) a known 2-argument reentrant consumer fuses into a
 * 4-formal unboxed loop with no higher-order call, while an opaque
 * consumer keeps the legacy call; (4) a nested {@code 2 ^ bits} outlines
 * into a whole-body {@code pow2} helper (which the existing prelude
 * routes to {@link BigNatOps#pow2}), while lifted exponents and
 * whole-body sites stay untouched.
 *
 * <p>Run: {@code java -cp <rts>:<compiler>:<compiler-test>
 * ghcjvm.compiler.Wave34VBignumAndFfiSub2xCheck}. Prints one deterministic
 * summary line; any failure throws.
 */
public final class Wave34VBignumAndFfiSub2xCheck {
  private Wave34VBignumAndFfiSub2xCheck() {}

  private static int checks;

  private static void check(String name, boolean ok) {
    if (!ok) {
      throw new AssertionError("Wave34VBignumAndFfiSub2xCheck: " + name);
    }
    checks++;
  }

  public static void main(String[] args) throws Throwable {
    exactLeafDowncall();
    weakTriggerFastPath();
    foldShowInlineConsumer();
    pow2Outline();
    pow2Endpoint();
    System.out.println("wave34v-bignum-and-ffi-sub2x-cases " + checks);
  }

  // ---------------------------------------------------------- synthetic JSTG

  private static Ident id(String key, String unit, String module, String name) {
    return new Ident(key, "id", unit, module, "value", name, null, 0);
  }

  private static Ident localId(String name) {
    return new Ident(name, "id", null, null, "value", name, null, 0);
  }

  private static Lit intLit(String value) {
    return new Lit("number", "int", value, null, null, null, null, null);
  }

  private static Op primop(String name) {
    return new Op("primop", name, null, null, null, null, null);
  }

  private static Closure thunk(Expr body) {
    return new Closure("reentrant", "none", List.of(), List.of(), body, null, false);
  }

  // ------------------------------------------------- (1) exact (int)int leaf

  private static final String LEAF_C = """
      #include <stdint.h>
      uint32_t w34v_add_u32(uint32_t a, uint32_t b) { return a + b; }
      """;

  private static String compileLeafLib() throws Exception {
    String cc = null;
    for (String cand : new String[] {"cc", "clang", "gcc"}) {
      for (String dir : System.getenv("PATH").split(java.io.File.pathSeparator)) {
        java.nio.file.Path p = java.nio.file.Path.of(dir, cand);
        if (java.nio.file.Files.isExecutable(p)) {
          cc = p.toString();
          break;
        }
      }
      if (cc != null) {
        break;
      }
    }
    check("w34v: C compiler on PATH", cc != null);
    boolean darwin =
        System.getProperty("os.name", "").toLowerCase(java.util.Locale.ROOT).contains("mac");
    java.nio.file.Path dir = java.nio.file.Files.createTempDirectory("w34vleaf-");
    java.nio.file.Path src = dir.resolve("w34vleaf.c");
    java.nio.file.Files.writeString(src, LEAF_C);
    java.nio.file.Path lib =
        dir.resolve(darwin ? "libw34vleaf.dylib" : "libw34vleaf.so");
    List<String> cmd = new ArrayList<>();
    cmd.add(cc);
    if (darwin) {
      cmd.addAll(List.of("-dynamiclib", "-O2", "-o", lib.toString(), src.toString()));
    } else {
      cmd.addAll(List.of("-shared", "-fPIC", "-O2", "-o", lib.toString(), src.toString()));
    }
    Process p = new ProcessBuilder(cmd).redirectErrorStream(true).start();
    String out = new String(p.getInputStream().readAllBytes());
    check("w34v: leaf lib compiled rc=0 out=" + out, p.waitFor() == 0);
    return lib.toString();
  }

  private static void exactLeafDowncall() throws Throwable {
    String lib = compileLeafLib();
    System.setProperty("ghcjvm.user.libs", lib);
    String sym = "w34v_add_u32";
    String sig = "word32,word32->word32";
    Object plan = MallocOps.resolveDowncallPlan(sym, sig);
    check("w34v: leaf plan resolves verified", plan != null && MallocOps.planIsVerifiedLeaf(plan));

    // The pristine handle already has the (int)int call-site type: zero
    // adapters between the ConstantCallSite and the critical(false) FFM
    // downcall.
    MethodType int2 = MethodType.methodType(int.class, int.class, int.class);
    MethodHandle exact = MallocOps.planExactLeafHandle(plan, int2);
    check("w34v: pristine exact (int)int handle", exact != null && exact.type().equals(int2));

    // Fail-closed: a mismatched type, a null plan, and a non-plan refuse.
    check("w34v: long type refuses",
        MallocOps.planExactLeafHandle(plan,
            MethodType.methodType(long.class, long.class, long.class))
            == null);
    check("w34v: null plan refuses", MallocOps.planExactLeafHandle(null, int2) == null);
    check("w34v: non-plan refuses",
        MallocOps.planExactLeafHandle(new Object(), int2) == null);
    Object missing = MallocOps.resolveDowncallPlan("w34v_no_such_fn", "word32->word32");
    check("w34v: missing symbol unplannable",
        missing == null || MallocOps.planExactLeafHandle(missing, int2) == null);

    // The bootstrap binds the exact handle directly.
    MethodHandles.Lookup lookup = MethodHandles.lookup();
    CallSite site = FfiDowncallBootstrap.bootstrapPlan2(lookup, sym, int2, sig);
    check("w34v: bootstrap constant site", site instanceof ConstantCallSite);
    check("w34v: bootstrap exact type", site.getTarget().type().equals(int2));
    check("w34v: bootstrap value", (int) site.getTarget().invokeExact(40, 2) == 42);

    // Unsigned boundary parity: 0xFFFFFFFE + 3 wraps to 1; 0xFFFFFFFF is
    // -1 as int and 4294967295 as an unsigned word. The boxed oracle agrees
    // bit-for-bit.
    check("w34v: wrap value", (int) site.getTarget().invokeExact(0xFFFFFFFE, 3) == 1);
    Object boxedWrap = MallocOps.invokeForeign(sym, sig, new Object[] {0xFFFFFFFEL, 3L});
    check("w34v: wrap oracle",
        boxedWrap instanceof Number && ((Number) boxedWrap).longValue() == 1L);
    check("w34v: sign value", (int) site.getTarget().invokeExact(0xFFFFFFFF, 0) == -1);
    Object boxedSign = MallocOps.invokeForeign(sym, sig, new Object[] {0xFFFFFFFFL, 0L});
    check("w34v: sign oracle", boxedSign instanceof Number
        && ((Number) boxedSign).longValue() == 0xFFFFFFFFL
        && (int) ((Number) boxedSign).longValue() == -1);
  }

  // ------------------------------------------------- (2) Weak trigger path

  private static final Info BOX_INFO =
      Info.constructor("W34V.Box", 1, new byte[] {Abi.REP_REF});

  private static final class NeverEntered extends Code {
    @Override
    public int run(int label, Fiber f) {
      throw new AssertionError("Wave34VBignumAndFfiSub2xCheck: thunk entered");
    }

    @Override
    public Info info(int label) {
      throw new AssertionError("Wave34VBignumAndFfiSub2xCheck: thunk info read");
    }
  }

  private static void weakTriggerFastPath() {
    Fiber f = new Fiber(100000, 100000, false);
    Con key = new Con.R1(BOX_INFO, "k");
    Con val = new Con.R1(BOX_INFO, "v");
    Thunk act = new Thunk(Info.thunk(new NeverEntered(), 0, "w34v-act"));
    // The common far-below-threshold path answers RETURN with no monitor
    // enter; semantics are unchanged end to end.
    check("w34v: weak mk returns", Weak.mk(f, key, val, act) == Abi.RETURN);
    Object w = f.r[0];
    check("w34v: weak wrapper published", w instanceof Weak);
    check("w34v: weak deref live",
        Weak.deRef(f, w) == Abi.RETURN && f.w[0] == 1 && f.r[0] == val);
    check("w34v: weak explicit finalize",
        Weak.finalizeExplicit(f, w) == Abi.RETURN && f.w[0] == 1 && f.r[0] == act);
    check("w34v: weak deref dead",
        Weak.deRef(f, w) == Abi.RETURN && f.w[0] == 0 && f.r[0] == Weak.DUMMY);
    check("w34v: weak double finalize loses",
        Weak.finalizeExplicit(f, w) == Abi.RETURN && f.w[0] == 0);
  }

  // --------------------------------------- (3) FoldShow inline consumer

  private static Map<String, Constructor> charCtors() {
    Ident tycon = id("Char", "ghc-internal", "GHC.Internal.Types", "Char");
    Ident ch = id("C#", "ghc-internal", "GHC.Internal.Types", "C#");
    return Map.of("char", new Constructor(ch, tycon, 1, 1, List.of(Rep.INT), "boxed"));
  }

  private static LetE foldShowGroup(Ident fId, Closure fRhs, List<Rep> zRep) {
    Ident foldFun = id("foldl'", "base", "GHC.Internal.List", "foldl'");
    Ident zId = localId("z");
    Ident listId = localId("list");
    Ident nId = localId("n");
    Ident showFun = id("$fShowInteger_integerToString'", "base", "GHC.Internal.Show",
        "$fShowInteger_integerToString'");
    Ident nilId = id("nil", "base", "GHC.Types", "[]");
    List<Bind> binds = new ArrayList<>();
    binds.add(new Bind(new Binder(fId, List.of(Rep.LIFTED), false), fRhs));
    binds.add(new Bind(new Binder(zId, zRep, false), thunk(new LitE(intLit("0")))));
    binds.add(new Bind(new Binder(listId, List.of(Rep.LIFTED), false),
        thunk(new App(showFun, List.of(new VarArg(nId), new VarArg(nilId))))));
    binds.add(new Bind(new Binder(nId, List.of(Rep.LIFTED), false),
        thunk(new App(nId, List.of()))));
    App fold =
        new App(foldFun, List.of(new VarArg(fId), new VarArg(zId), new VarArg(listId)));
    return new LetE(false, false, binds, fold);
  }

  private static int countAppsWithFunKey(Expr e, String key) {
    int n = 0;
    Expr cur = e;
    while (cur instanceof ghcjvm.compiler.Jstg.TickE t) {
      cur = t.body();
    }
    if (cur instanceof App app) {
      if (app.fun() != null && key.equals(app.fun().key())) {
        n++;
      }
      return n;
    }
    if (cur instanceof ConE c) {
      return 0;
    }
    if (cur instanceof OpE) {
      return 0;
    }
    if (cur instanceof LitE) {
      return 0;
    }
    if (cur instanceof CaseE c) {
      n += countAppsWithFunKey(c.scrut(), key);
      for (Alt a : c.alts()) {
        n += countAppsWithFunKey(a.rhs(), key);
      }
      return n;
    }
    if (cur instanceof LetE l) {
      for (Bind b : l.binds()) {
        if (b.rhs() instanceof Closure cl) {
          n += countAppsWithFunKey(cl.body(), key);
        }
      }
      return n + countAppsWithFunKey(l.body(), key);
    }
    return 0;
  }

  private static int maxClosureArity(Expr e) {
    int best = 0;
    Expr cur = e;
    while (cur instanceof ghcjvm.compiler.Jstg.TickE t) {
      cur = t.body();
    }
    if (cur instanceof App || cur instanceof ConE || cur instanceof OpE || cur instanceof LitE) {
      return 0;
    }
    if (cur instanceof CaseE c) {
      best = Math.max(best, maxClosureArity(c.scrut()));
      for (Alt a : c.alts()) {
        best = Math.max(best, maxClosureArity(a.rhs()));
      }
      return best;
    }
    if (cur instanceof LetE l) {
      for (Bind b : l.binds()) {
        if (b.rhs() instanceof Closure cl) {
          best = Math.max(best, cl.args() == null ? 0 : cl.args().size());
          best = Math.max(best, maxClosureArity(cl.body()));
        }
      }
      return Math.max(best, maxClosureArity(l.body()));
    }
    return 0;
  }

  private static boolean mentionsPrimop(Expr e, String name) {
    Expr cur = e;
    while (cur instanceof ghcjvm.compiler.Jstg.TickE t) {
      cur = t.body();
    }
    if (cur instanceof OpE o) {
      return o.op() != null && name.equals(o.op().name());
    }
    if (cur instanceof CaseE c) {
      if (mentionsPrimop(c.scrut(), name)) {
        return true;
      }
      for (Alt a : c.alts()) {
        if (mentionsPrimop(a.rhs(), name)) {
          return true;
        }
      }
      return false;
    }
    if (cur instanceof LetE l) {
      for (Bind b : l.binds()) {
        if (b.rhs() instanceof Closure cl && mentionsPrimop(cl.body(), name)) {
          return true;
        }
      }
      return mentionsPrimop(l.body(), name);
    }
    return false;
  }

  private static void foldShowInlineConsumer() {
    // Known non-recursive 2-argument reentrant consumer: the fused loop
    // drops f and inlines the body (4-formal go, no higher-order call).
    Ident fId = localId("f");
    Binder accB = new Binder(localId("acc"), List.of(Rep.INT), false);
    Binder chB = new Binder(localId("ch"), List.of(Rep.INT), false);
    Closure known = new Closure("reentrant", "none", List.of(), List.of(accB, chB),
        new OpE(primop("+#"), List.of(new VarArg(accB.id()), new VarArg(chB.id())),
            List.of(Rep.INT), null),
        List.of(Rep.INT), false);
    FoldShowLowering.drainStats();
    FoldShowLowering.drainRefusal();
    LetE firing = foldShowGroup(fId, known, List.of(Rep.INT));
    LetE out = FoldShowLowering.rewriteLet(firing, charCtors(), Set.of());
    check("w34v: fold-show fuses known consumer", out != firing);
    check("w34v: fold-show stats", FoldShowLowering.drainStats().fusedLoops() == 1);
    check("w34v: fold-show no refusal", FoldShowLowering.drainRefusal().isEmpty());
    check("w34v: fold-show inlines to 4 formals", maxClosureArity(out) == 4);
    check("w34v: fold-show drops higher-order call", countAppsWithFunKey(out, "f") == 0);
    check("w34v: fold-show still renders bytes",
        mentionsPrimop(out, "integerToStringBytes#"));

    // Opaque higher-order consumer: legacy 5-formal loop with the call.
    Ident gId = localId("g");
    Binder aB = new Binder(localId("a"), List.of(Rep.LIFTED), false);
    Binder bB = new Binder(localId("b"), List.of(Rep.LIFTED), false);
    Closure opaque = new Closure("reentrant", "none", List.of(), List.of(aB, bB),
        new App(aB.id(), List.of()), List.of(Rep.LIFTED), false);
    FoldShowLowering.drainStats();
    FoldShowLowering.drainRefusal();
    LetE legacy = foldShowGroup(gId, opaque, List.of(Rep.LIFTED));
    LetE legacyOut = FoldShowLowering.rewriteLet(legacy, charCtors(), Set.of());
    check("w34v: fold-show fuses opaque consumer", legacyOut != legacy);
    check("w34v: fold-show opaque keeps call",
        maxClosureArity(legacyOut) == 5 && countAppsWithFunKey(legacyOut, "g") == 1);
  }

  // --------------------------------------- (4) (2 :: Integer) ^ bits outline

  private static Ident hatFun() {
    return id("^", "base", "GHC.Internal.Real", "^");
  }

  private static Ident fromIntFun() {
    return id("integerFromInt", "ghc-internal", "GHC.Internal.Bignum.Integer",
        "integerFromInt");
  }

  private static App powApp(Ident two, Arg exp) {
    return new App(hatFun(), List.of(new VarArg(two), exp));
  }

  /**
   * Nested pow site over ANF lets. The {@code ^} application sits in case-
   * scrutinee position (the STG case-of-application shape real GHC output
   * uses for {@code 2 ^ bits - 159}): nested thunks never capture
   * let-locals, per JstgVerify rule 3.
   */
  private static Bind powSiteBind(List<Rep> expRep, boolean wholeBody) {
    Ident bitsId = localId("bits");
    Ident twoId = localId("two");
    Closure twoThunk = new Closure("updatable", "none", List.of(), List.of(),
        new App(fromIntFun(), List.of(new LitArg(intLit("2")))), List.of(Rep.LIFTED), false);
    List<Bind> binds =
        List.of(new Bind(new Binder(twoId, List.of(Rep.LIFTED), false), twoThunk));
    Expr body;
    if (wholeBody) {
      body = new LetE(false, false, binds, powApp(twoId, new VarArg(bitsId)));
    } else {
      Ident subFun = id("sub", "base", "GHC.Internal.Num", "-");
      Binder pBinder = new Binder(localId("p"), List.of(Rep.LIFTED), false);
      body = new LetE(false, false, binds,
          new CaseE(powApp(twoId, new VarArg(bitsId)), pBinder,
              new AltType("poly", 0, null, null),
              List.of(new Alt("default", null, null, List.of(),
                  new App(subFun,
                      List.of(new VarArg(pBinder.id()), new LitArg(intLit("159"))))))));
    }
    Closure top = new Closure("reentrant", "none", List.of(),
        List.of(new Binder(bitsId, expRep, false)), body, List.of(Rep.LIFTED), false);
    return new Bind(
        new Binder(id("modulus", "u", "Main", "modulus"), List.of(Rep.LIFTED), false), top);
  }

  /**
   * True when the doc carries a synthesized top-level {@code pow2} helper:
   * a {@code pow2_licm} binding whose closure matches the whole-body prelude
   * shape. The input sites themselves are shaped similarly but never carry
   * the synthesized prefix.
   */
  private static boolean hasPow2Helper(Doc doc) {
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup g) {
        for (Bind b : g.binds()) {
          if (b.binder().id().name().startsWith("pow2_licm")
              && b.rhs() instanceof Closure c
              && isPow2Helper(c)) {
            return true;
          }
        }
      }
    }
    return false;
  }

  private static boolean isPow2Helper(Closure cl) {
    if (cl.args() == null || cl.args().size() != 1 || cl.body() == null) {
      return false;
    }
    String formal = cl.args().get(0).id().key();
    Expr cur = cl.body();
    boolean sawTwoThunk = false;
    for (int depth = 0; depth < 8; depth++) {
      while (cur instanceof ghcjvm.compiler.Jstg.TickE t) {
        cur = t.body();
      }
      if (cur instanceof LetE l) {
        if (l.rec()) {
          return false;
        }
        for (Bind b : l.binds()) {
          if (b.rhs() instanceof Closure bc && bc.args() != null && bc.args().isEmpty()) {
            sawTwoThunk = true;
          }
        }
        cur = l.body();
        continue;
      }
      break;
    }
    if (!(cur instanceof App app) || app.fun() == null || !"^".equals(app.fun().name())
        || app.args() == null || app.args().size() != 2) {
      return false;
    }
    return sawTwoThunk && app.args().get(1) instanceof VarArg v
        && formal.equals(v.id().key());
  }

  private static Doc powDoc(List<Rep> expRep, boolean wholeBody) {
    Ident hat = hatFun();
    Ident fromInt = fromIntFun();
    Ident sub = id("sub", "base", "GHC.Internal.Num", "-");
    Map<String, External> externals = new LinkedHashMap<>();
    externals.put(hat.key(),
        new External(hat, 2, null, null, List.of(Rep.LIFTED, Rep.LIFTED, Rep.LIFTED), false));
    externals.put(fromInt.key(),
        new External(fromInt, 1, null, null, List.of(Rep.LIFTED, Rep.LIFTED), false));
    externals.put(sub.key(),
        new External(sub, 2, null, null, List.of(Rep.LIFTED, Rep.LIFTED, Rep.LIFTED), false));
    return new Doc("u", "Main", List.of(),
        List.of(new BindGroup(false, List.of(powSiteBind(expRep, wholeBody)))), Map.of(),
        Map.of(), Map.copyOf(externals),
        new Interface("aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", Map.of()));
  }

  private static void pow2Outline() {
    // Nested site with an unboxed INT exponent outlines into a helper the
    // whole-body pow2 prelude matches (lint verifies free lists).
    Doc nestedOut = JstgOpt.runPasses(powDoc(List.of(Rep.INT), false),
        List.of(new PeepholeLicmPass()), new OptCtx(true, 4));
    check("w34v: nested pow2 outlines", hasPow2Helper(nestedOut));

    // A lifted-Int exponent stays untouched (no helper).
    Doc liftedOut = JstgOpt.runPasses(powDoc(List.of(Rep.LIFTED), false),
        List.of(new PeepholeLicmPass()), new OptCtx(true, 4));
    check("w34v: lifted exponent refuses outline", !hasPow2Helper(liftedOut));

    // A whole-body site keeps its direct shape (the prelude handles it).
    Doc wholeOut = JstgOpt.runPasses(powDoc(List.of(Rep.INT), true),
        List.of(new PeepholeLicmPass()), new OptCtx(true, 4));
    check("w34v: whole-body pow2 not outlined", !hasPow2Helper(wholeOut));
  }

  // --------------------------------------- (5) pow2 bit-shift endpoint

  private static final Info INFO_IS =
      Info.constructor("IS", 1, new byte[] {Abi.REP_INT});
  private static final Info INFO_IP =
      Info.constructor("IP", 2, new byte[] {Abi.REP_REF});
  private static final Info INFO_IN =
      Info.constructor("IN", 3, new byte[] {Abi.REP_REF});

  private static void pow2Endpoint() {
    Fiber f = new Fiber(100000, 100000, false);
    // IS(2) base, 4096-bit exponent: the O(1) bit-shift the outline feeds.
    Con two = new Con.W1(INFO_IS, 2L);
    check("w34v: integerPowInt handles IS(2)^4096",
        BigNatOps.integerPowInt(f, two, 4096L, INFO_IS, INFO_IP, INFO_IN));
    BigInteger got = BigNatOps.toBigInteger((ByteArray) ((Con.R1) f.r[0]).r0);
    check("w34v: integerPowInt value", got.equals(BigInteger.TWO.pow(4096)));
    // A negative exponent falls through to the legacy path (no result).
    Fiber g = new Fiber(100000, 100000, false);
    check("w34v: integerPowInt refuses negative",
        !BigNatOps.integerPowInt(g, two, -1L, INFO_IS, INFO_IP, INFO_IN));
  }
}
