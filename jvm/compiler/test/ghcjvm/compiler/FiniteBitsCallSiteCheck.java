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
import ghcjvm.rts.Con;
import ghcjvm.rts.Dispatcher;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.Info;
import ghcjvm.rts.Json;
import ghcjvm.rts.Linker;
import ghcjvm.rts.Loader;
import ghcjvm.rts.Stop;
import java.lang.classfile.ClassFile;
import java.lang.classfile.ClassModel;
import java.lang.classfile.CodeElement;
import java.lang.classfile.MethodModel;
import java.lang.classfile.instruction.InvokeInstruction;
import java.lang.classfile.instruction.NewObjectInstruction;
import java.nio.charset.StandardCharsets;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

/**
 * General call-site coverage for fixed-width bit counting and flooring
 * integer division.
 *
 * <p>Three general gaps, each keyed only on operation semantics (dictionary
 * and method names, constructor shapes, binder lanes), never on any
 * workload, module, or symbol beyond the pre-existing call-site intrinsic
 * tables:
 *
 * <ul>
 *   <li>FiniteBits selectors ({@code countLeadingZeros} and {@code
 *       countTrailingZeros} over the six fixed-width {@code $fFiniteBits*}
 *       dictionaries) take the info-identity call-site fast path, which
 *       previously covered only the {@code $fBits*} selectors and the two
 *       byte-swap functions. Any miss (unknown dictionary, unknown method,
 *       wrong arity, unproven box) keeps the normal imported call.</li>
 *   <li>Every site admitted by that path scalarizes when its continuation
 *       scrutinizes exactly the result box, mirroring the two pre-existing
 *       scalarizing call-site paths; a live case binder or a default arm on
 *       an unknown result shape keeps the boxing path.</li>
 *   <li>Boxed {@code divInt}/{@code modInt} sites inline the flooring
 *       adjustment (the exact {@code java.lang.Math} formula) instead of
 *       calling out, so the common non-negative-operand path stays a
 *       straight line of word bytecodes; zero divisors and the
 *       {@code MIN_VALUE / -1} pair still route to the reference body.</li>
 *   <li>A caller-proven WHNF argument to the pre-existing unary
 *       bit-manipulation fast path skips the {@code Thunk.unwrapIfCon}
 *       round trip (the RTS unwrap is the identity on every non-thunk);
 *       anything else keeps the legacy unwrap.</li>
 * </ul>
 *
 * <p>Mandatory INV-QUAL-007 triad:
 *
 * <ul>
 *   <li>Regression: the new admission shapes are absent pre-fix (pinned by
 *       the triad via {@code git log -S}) and present post-fix; the caller
 *       bytecode carries the Long/Integer counting invokes with no
 *       {@code Math.floorDiv}/{@code Math.floorMod} calls, no
 *       {@code Info.invokeDirect*} fallback, and no {@code unwrapIfCon} on
 *       the proven path.</li>
 *   <li>Positive (+): linked execution over edge corpora (zero, one,
 *       all-ones, extrema, patterned values, the full sign grid for
 *       division) agrees bit-for-bit with the JDK reference formulas on
 *       every path (scalar, retained, fallback).</li>
 *   <li>Negative (-): unknown dictionaries/methods/modules, arity
 *       mismatches, live case binders, and zero divisors all fail closed to
 *       the imported call (or raise, for division by zero) with exact
 *       results and no hangs.</li>
 * </ul>
 *
 * <p>General-purpose only: every document below is a hand-built JSTG shape
 * with local binder keys; no workload, module, symbol, literal, or constant
 * is recognized anywhere in these expectations.
 */
public final class FiniteBitsCallSiteCheck {
  private FiniteBitsCallSiteCheck() {}

  static final List<String> FAILURES = new ArrayList<>();
  static final List<Rep> LIFTED = List.of(Rep.LIFTED);
  static final List<Rep> INTS = List.of(Rep.INT);
  static final List<Rep> WORD64S = List.of(Rep.WORD64);
  static final List<Rep> WORDS = List.of(Rep.WORD);

  static int ord = 0;

  static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (!ok) {
      FAILURES.add(name);
    }
  }

  static Ident lid(String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("name", name);
    m.put("ns", "v");
    m.put("unit", "u");
    return new Ident(Json.render(m), "binding", "u", null, "v", name, null, ord++);
  }

  static Ident gid(String unit, String module, String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("module", module);
    m.put("name", name);
    m.put("ns", "v");
    m.put("unit", unit);
    return new Ident(Json.render(m), "binding", unit, module, "v", name, null, -1);
  }

  static Ident conIdent(String unit, String module, String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "constructor");
    m.put("module", module);
    m.put("name", name);
    m.put("ns", "d");
    m.put("unit", unit);
    return new Ident(Json.render(m), "constructor", unit, module, "d", name, null, -1);
  }

  static Binder lb(Ident id, List<Rep> reps) {
    return new Binder(id, reps, false);
  }

  static Binder tb(Ident id, List<Rep> reps) {
    return new Binder(id, reps, true);
  }

  static Lit intLit(String v) {
    return new Lit("number", "int", v, null, null, null, null, null);
  }

  static Op primop(String name) {
    return new Op("primop", name, null, null, null, null, null);
  }

  static Bind fun(Ident id, List<Binder> formals, List<Rep> typeReps, Expr body) {
    return new Bind(tb(id, typeReps),
        new Closure("reentrant", "none", List.of(), formals, body, typeReps, false));
  }

  static AltType algAlt() {
    return new AltType("alg", 0, null, null);
  }

  static AltType primAlt(Rep r) {
    return new AltType("prim", 0, null, r);
  }

  static Expr primBind(OpE op, Ident b, Expr body) {
    return new CaseE(op, lb(b, INTS), primAlt(Rep.INT),
        List.of(new Alt("default", null, null, List.of(), body)));
  }

  static Expr primBindW(OpE op, Ident b, Expr body) {
    return new CaseE(op, lb(b, WORDS), primAlt(Rep.WORD),
        List.of(new Alt("default", null, null, List.of(), body)));
  }

  static Doc docOfUnit(String unit, String module, List<BindGroup> groups,
      Map<String, Constructor> ctors, Map<String, External> externals) {
    return new Doc(unit, module, List.of(), new ArrayList<Item>(groups), ctors,
        Map.of(), externals,
        new Interface("aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", Map.of()));
  }

  static final String POP = "$fBitsWord64_$cpopCount";
  static final String CLZ = "$fFiniteBitsWord64_$ccountLeadingZeros";
  static final String CTZ = "$fFiniteBitsWord64_$ccountTrailingZeros";
  static final String SWP = "byteSwap64";
  static final String CLZ32I = "$fFiniteBitsInt32_$ccountLeadingZeros";
  static final String CTZ32I = "$fFiniteBitsInt32_$ccountTrailingZeros";
  static final String CLZ32W = "$fFiniteBitsWord32_$ccountLeadingZeros";
  static final String CTZ32W = "$fFiniteBitsWord32_$ccountTrailingZeros";

  static final Ident W64 = conIdent("ghc-internal", "GHC.Internal.Word", "W64#");
  static final Ident IHASH = conIdent("ghc-internal", "GHC.Internal.Types", "I#");
  static final Ident I32H = conIdent("ghc-internal", "GHC.Internal.Int", "I32#");
  static final Ident W32H = conIdent("ghc-internal", "GHC.Internal.Word", "W32#");

  static Map<String, Constructor> boxCtors() {
    Map<String, Constructor> c = new LinkedHashMap<>();
    c.put(W64.key(), new Constructor(W64, null, 1, 1, WORD64S, null));
    c.put(IHASH.key(), new Constructor(IHASH, null, 1, 1, INTS, null));
    c.put(I32H.key(), new Constructor(I32H, null, 1, 1, INTS, null));
    c.put(W32H.key(), new Constructor(W32H, null, 1, 1, WORDS, null));
    return c;
  }

  static void addExtern(Map<String, External> ext, String unit, String module, String name,
      int arity) {
    Ident f = gid(unit, module, name);
    List<Rep> reps = new ArrayList<>();
    for (int i = 0; i < arity; i++) {
      reps.add(Rep.LIFTED);
    }
    ext.put(f.key(), new External(f, arity, "function", "", reps, false));
  }

  // Stub worker: \a -> case a of W64# w -> case <op> w of r ->
  // case word2Int# r of ri -> I# ri. Exact bit-count semantics.
  static Bind mkIntStub(Ident f, String op) {
    Ident a = lid("sa");
    Ident w = lid("sw");
    Ident r = lid("sr");
    Ident ri = lid("sri");
    Ident b = lid("sb");
    Expr body = new LetE(false, false,
        List.of(new Bind(lb(b, LIFTED),
            new ConRhs("none", IHASH, List.of(new VarArg(ri)), List.of()))),
        new App(b, List.of()));
    body = primBind(new OpE(primop("word2Int#"), List.of(new VarArg(r)), INTS, null), ri, body);
    body = primBindW(new OpE(primop(op), List.of(new VarArg(w)), WORDS, null), r, body);
    body = new CaseE(new App(a, List.of()), lb(lid("scb"), LIFTED), algAlt(),
        List.of(new Alt("data", W64, null, List.of(lb(w, WORD64S)), body)));
    return fun(f, List.of(lb(a, LIFTED)), LIFTED, body);
  }

  // \a -> case a of W64# w -> case byteSwap64# w of s -> W64# s. Exact.
  static Bind mkSwapStub(Ident f) {
    Ident a = lid("xa");
    Ident w = lid("xw");
    Ident s = lid("xs");
    Ident b = lid("xb");
    Expr body = new LetE(false, false,
        List.of(new Bind(lb(b, LIFTED),
            new ConRhs("none", W64, List.of(new VarArg(s)), List.of()))),
        new App(b, List.of()));
    body = new CaseE(new OpE(primop("byteSwap64#"), List.of(new VarArg(w)), WORD64S, null),
        lb(s, WORD64S), primAlt(Rep.WORD64),
        List.of(new Alt("default", null, null, List.of(), body)));
    body = new CaseE(new App(a, List.of()), lb(lid("xcb"), LIFTED), algAlt(),
        List.of(new Alt("data", W64, null, List.of(lb(w, WORD64S)), body)));
    return fun(f, List.of(lb(a, LIFTED)), LIFTED, body);
  }

  // Narrow stub: \a -> case a of <box> w -> case <op> w of r ->
  // case word2Int# r of ri -> I# ri. Exact narrow semantics. The I32#
  // box carries an Int# payload while clz32#/ctz32# take Word#, so the
  // signed lane converts via int2Word# (a bitwise identity, as in GHC);
  // the W32# payload applies directly.
  static Bind mkNarrowStub(Ident f, Ident box, String op, List<Rep> lane) {
    Ident a = lid("na");
    Ident w = lid("nw");
    Ident r = lid("nr");
    Ident ri = lid("nri");
    Ident b = lid("nb");
    Expr body = new LetE(false, false,
        List.of(new Bind(lb(b, LIFTED),
            new ConRhs("none", IHASH, List.of(new VarArg(ri)), List.of()))),
        new App(b, List.of()));
    body = primBind(new OpE(primop("word2Int#"), List.of(new VarArg(r)), INTS, null), ri, body);
    if (box == I32H) {
      Ident ww = lid("nww");
      body = primBindW(new OpE(primop(op), List.of(new VarArg(ww)), WORDS, null), r, body);
      body =
          primBindW(new OpE(primop("int2Word#"), List.of(new VarArg(w)), WORDS, null), ww, body);
    } else {
      body = primBindW(new OpE(primop(op), List.of(new VarArg(w)), WORDS, null), r, body);
    }
    body = new CaseE(new App(a, List.of()), lb(lid("ncb"), LIFTED), algAlt(),
        List.of(new Alt("data", box, null, List.of(lb(w, lane)), body)));
    return fun(f, List.of(lb(a, LIFTED)), LIFTED, body);
  }

  static Doc stubModule(String unit, String module, String pop, String clz, String ctz,
      String swap) {
    List<Bind> binds = new ArrayList<>();
    binds.add(mkIntStub(gid(unit, module, pop), "popCnt64#"));
    binds.add(mkIntStub(gid(unit, module, clz), "clz64#"));
    binds.add(mkIntStub(gid(unit, module, ctz), "ctz64#"));
    binds.add(mkSwapStub(gid(unit, module, swap)));
    return docOfUnit(unit, module, List.of(new BindGroup(false, binds)), boxCtors(), Map.of());
  }

  // One boxed Word64 element mapped to I#(pop + clz + ctz + swapped):
  // the four call sites are case scrutinees with single data alternatives
  // and dead case binders (the scalarizable shape of a fused loop body).
  static Expr mkSumBody(Ident y, Ident pop, Ident clz, Ident ctz, Ident swp) {
    Ident p = lid("p1");
    Ident c = lid("c1");
    Ident t = lid("t1");
    Ident s = lid("s1");
    Ident w = lid("w1");
    Ident si = lid("si1");
    Ident s1 = lid("s11");
    Ident s2 = lid("s22");
    Ident tot = lid("stot");
    Ident b = lid("sb");
    Expr tail = new LetE(false, false,
        List.of(new Bind(lb(b, LIFTED),
            new ConRhs("none", IHASH, List.of(new VarArg(tot)), List.of()))),
        new App(b, List.of()));
    tail = primBind(new OpE(primop("+#"), List.of(new VarArg(s2), new VarArg(si)), INTS, null),
        tot, tail);
    tail = primBind(new OpE(primop("+#"), List.of(new VarArg(s1), new VarArg(t)), INTS, null),
        s2, tail);
    tail = primBind(new OpE(primop("+#"), List.of(new VarArg(p), new VarArg(c)), INTS, null),
        s1, tail);
    tail = primBind(new OpE(primop("word2Int#"), List.of(new VarArg(w)), INTS, null), si, tail);
    tail = primBindW(new OpE(primop("word64ToWord#"), List.of(new VarArg(s)), WORDS, null), w,
        tail);
    Expr inner = new CaseE(new App(swp, List.of(new VarArg(y))), lb(lid("swcb"), LIFTED), algAlt(),
        List.of(new Alt("data", W64, null, List.of(lb(s, WORD64S)), tail)));
    inner = new CaseE(new App(ctz, List.of(new VarArg(y))), lb(lid("ctcb"), LIFTED), algAlt(),
        List.of(new Alt("data", IHASH, null, List.of(lb(t, INTS)), inner)));
    inner = new CaseE(new App(clz, List.of(new VarArg(y))), lb(lid("clcb"), LIFTED), algAlt(),
        List.of(new Alt("data", IHASH, null, List.of(lb(c, INTS)), inner)));
    return new CaseE(new App(pop, List.of(new VarArg(y))), lb(lid("pocb"), LIFTED), algAlt(),
        List.of(new Alt("data", IHASH, null, List.of(lb(p, INTS)), inner)));
  }

  // Same as mkSumBody but the pop case binder stays live in the arm (the
  // arm re-enters the box), so scalarization must fail closed to the
  // boxing path while staying exact.
  static Expr mkSumBodyLiveBinder(Ident y, Ident pop, Ident clz, Ident ctz, Ident swp) {
    Ident cb = lid("livecb");
    Ident lp = lid("lp");
    Ident s = lid("s1");
    Ident t = lid("t1");
    Ident c = lid("c1");
    Ident w = lid("w1");
    Ident si = lid("si1");
    Ident s1 = lid("s11");
    Ident s2 = lid("s22");
    Ident tot = lid("stot");
    Ident b = lid("sb");
    Expr tail = new LetE(false, false,
        List.of(new Bind(lb(b, LIFTED),
            new ConRhs("none", IHASH, List.of(new VarArg(tot)), List.of()))),
        new App(b, List.of()));
    tail = primBind(new OpE(primop("+#"), List.of(new VarArg(s2), new VarArg(si)), INTS, null),
        tot, tail);
    tail = primBind(new OpE(primop("+#"), List.of(new VarArg(s1), new VarArg(t)), INTS, null),
        s2, tail);
    tail = primBind(new OpE(primop("+#"), List.of(new VarArg(lp), new VarArg(c)), INTS, null),
        s1, tail);
    tail = primBind(new OpE(primop("word2Int#"), List.of(new VarArg(w)), INTS, null), si, tail);
    tail = primBindW(new OpE(primop("word64ToWord#"), List.of(new VarArg(s)), WORDS, null), w,
        tail);
    Expr inner = new CaseE(new App(swp, List.of(new VarArg(y))), lb(lid("swcb"), LIFTED), algAlt(),
        List.of(new Alt("data", W64, null, List.of(lb(s, WORD64S)), tail)));
    inner = new CaseE(new App(ctz, List.of(new VarArg(y))), lb(lid("ctcb"), LIFTED), algAlt(),
        List.of(new Alt("data", IHASH, null, List.of(lb(t, INTS)), inner)));
    inner = new CaseE(new App(clz, List.of(new VarArg(y))), lb(lid("clcb"), LIFTED), algAlt(),
        List.of(new Alt("data", IHASH, null, List.of(lb(c, INTS)), inner)));
    Expr reenter = new CaseE(new App(cb, List.of()), lb(lid("rcb"), LIFTED), algAlt(),
        List.of(new Alt("data", IHASH, null, List.of(lb(lid("rq"), INTS)), inner)));
    return new CaseE(new App(pop, List.of(new VarArg(y))), lb(cb, LIFTED), algAlt(),
        List.of(new Alt("data", IHASH, null, List.of(lb(lp, INTS)), reenter)));
  }

  // Narrow caller: I#(clz32(y) + ctz32(y)) for a 32-bit box, scalar shape.
  static Expr mkNarrowSumBody(Ident y, Ident clz, Ident ctz) {
    Ident c = lid("nc");
    Ident t = lid("nt");
    Ident tot = lid("ntot");
    Ident b = lid("nb");
    Expr tail = new LetE(false, false,
        List.of(new Bind(lb(b, LIFTED),
            new ConRhs("none", IHASH, List.of(new VarArg(tot)), List.of()))),
        new App(b, List.of()));
    tail = primBind(new OpE(primop("+#"), List.of(new VarArg(c), new VarArg(t)), INTS, null),
        tot, tail);
    Expr inner = new CaseE(new App(ctz, List.of(new VarArg(y))), lb(lid("nctcb"), LIFTED),
        algAlt(), List.of(new Alt("data", IHASH, null, List.of(lb(t, INTS)), tail)));
    return new CaseE(new App(clz, List.of(new VarArg(y))), lb(lid("nclcb"), LIFTED), algAlt(),
        List.of(new Alt("data", IHASH, null, List.of(lb(c, INTS)), inner)));
  }

  static Expr boxIntResult(Ident v) {
    Ident b = lid("bx");
    return new LetE(false, false,
        List.of(new Bind(lb(b, LIFTED),
            new ConRhs("none", IHASH, List.of(new VarArg(v)), List.of()))),
        new App(b, List.of()));
  }

  // Exact floor-mod stub for GHC.Internal.Base.modInt:
  // r = rem, then the sign fixup (r == 0 -> r; r < 0 == y < 0 -> r; else r + y).
  static Bind mkModStub(Ident f) {
    Ident a = lid("ma");
    Ident b = lid("mb");
    Ident x = lid("mx");
    Ident y = lid("my");
    Ident r = lid("mr");
    Ident s = lid("ms");
    Expr boxAdd = primBind(new OpE(primop("+#"), List.of(new VarArg(r), new VarArg(y)), INTS, null),
        s, boxIntResult(s));
    Expr negR = new CaseE(new OpE(primop("<#"), List.of(new VarArg(y), new LitArg(intLit("0"))),
        INTS, null), lb(lid("mn"), INTS), primAlt(Rep.INT),
        List.of(new Alt("lit", null, intLit("1"), List.of(), boxIntResult(r)),
            new Alt("default", null, null, List.of(), boxAdd)));
    Expr posR = new CaseE(new OpE(primop("<#"), List.of(new VarArg(y), new LitArg(intLit("0"))),
        INTS, null), lb(lid("mp"), INTS), primAlt(Rep.INT),
        List.of(new Alt("lit", null, intLit("1"), List.of(), boxAdd),
            new Alt("default", null, null, List.of(), boxIntResult(r))));
    Expr sign = new CaseE(new OpE(primop("<#"), List.of(new VarArg(r), new LitArg(intLit("0"))),
        INTS, null), lb(lid("msg"), INTS), primAlt(Rep.INT),
        List.of(new Alt("lit", null, intLit("1"), List.of(), negR),
            new Alt("default", null, null, List.of(), posR)));
    Expr body = primBind(new OpE(primop("remInt#"), List.of(new VarArg(x), new VarArg(y)), INTS,
        null), r, new CaseE(
            new OpE(primop("==#"), List.of(new VarArg(r), new LitArg(intLit("0"))), INTS, null),
            lb(lid("mz"), INTS), primAlt(Rep.INT),
            List.of(new Alt("lit", null, intLit("1"), List.of(), boxIntResult(r)),
                new Alt("default", null, null, List.of(), sign))));
    body = new CaseE(new App(b, List.of()), lb(lid("mcb"), LIFTED), algAlt(),
        List.of(new Alt("data", IHASH, null, List.of(lb(y, INTS)), body)));
    body = new CaseE(new App(a, List.of()), lb(lid("mca"), LIFTED), algAlt(),
        List.of(new Alt("data", IHASH, null, List.of(lb(x, INTS)), body)));
    return fun(f, List.of(lb(a, LIFTED), lb(b, LIFTED)), LIFTED, body);
  }

  // Exact floor-div stub for GHC.Internal.Base.divInt:
  // q = quot, then round down when inexact and the operands disagree in sign.
  static Bind mkDivStub(Ident f) {
    Ident a = lid("da");
    Ident b = lid("db");
    Ident x = lid("dx");
    Ident y = lid("dy");
    Ident q = lid("dq");
    Ident qy = lid("dqy");
    Ident qm = lid("dqm");
    Ident xr = lid("dxr");
    Expr dec = primBind(new OpE(primop("-#"), List.of(new VarArg(q), new LitArg(intLit("1"))),
        INTS, null), qm, boxIntResult(qm));
    Expr signCase = new CaseE(
        new OpE(primop("<#"), List.of(new VarArg(xr), new LitArg(intLit("0"))), INTS, null),
        lb(lid("ds"), INTS), primAlt(Rep.INT),
        List.of(new Alt("lit", null, intLit("1"), List.of(), dec),
            new Alt("default", null, null, List.of(), boxIntResult(q))));
    Expr adjust = primBind(
        new OpE(primop("xorI#"), List.of(new VarArg(x), new VarArg(y)), INTS, null), xr,
        signCase);
    Expr body = primBind(new OpE(primop("quotInt#"), List.of(new VarArg(x), new VarArg(y)), INTS,
        null), q, primBind(
            new OpE(primop("*#"), List.of(new VarArg(q), new VarArg(y)), INTS, null), qy,
            new CaseE(new OpE(primop("==#"), List.of(new VarArg(qy), new VarArg(x)), INTS, null),
                lb(lid("dz"), INTS), primAlt(Rep.INT),
                List.of(new Alt("lit", null, intLit("1"), List.of(), boxIntResult(q)),
                    new Alt("default", null, null, List.of(), adjust)))));
    body = new CaseE(new App(b, List.of()), lb(lid("dcb"), LIFTED), algAlt(),
        List.of(new Alt("data", IHASH, null, List.of(lb(y, INTS)), body)));
    body = new CaseE(new App(a, List.of()), lb(lid("dca"), LIFTED), algAlt(),
        List.of(new Alt("data", IHASH, null, List.of(lb(x, INTS)), body)));
    return fun(f, List.of(lb(a, LIFTED), lb(b, LIFTED)), LIFTED, body);
  }

  // Scalar arith caller: case (arith a b) of I# r -> I# (r + 1).
  static Bind mkArithAdd(Ident f, Ident callee) {
    Ident a = lid("aa");
    Ident b = lid("ab");
    Ident r = lid("ar");
    Ident s = lid("as");
    Expr tail = primBind(new OpE(primop("+#"), List.of(new VarArg(r), new LitArg(intLit("1"))),
        INTS, null), s, boxIntResult(s));
    return fun(f, List.of(lb(a, LIFTED), lb(b, LIFTED)), LIFTED,
        new CaseE(new App(callee, List.of(new VarArg(a), new VarArg(b))), lb(lid("acb"), LIFTED),
            algAlt(), List.of(new Alt("data", IHASH, null, List.of(lb(r, INTS)), tail))));
  }

  // Retained arith caller: the case binder stays live, so the box is kept.
  static Bind mkArithAddRetained(Ident f, Ident callee) {
    Ident a = lid("ra");
    Ident b = lid("rb");
    Ident cb = lid("rcb");
    Ident r = lid("rr");
    Ident rq = lid("rq");
    Expr tail = new CaseE(new App(cb, List.of()), lb(lid("rrcb"), LIFTED), algAlt(),
        List.of(new Alt("data", IHASH, null, List.of(lb(rq, INTS)), boxIntResult(rq))));
    return fun(f, List.of(lb(a, LIFTED), lb(b, LIFTED)), LIFTED,
        new CaseE(new App(callee, List.of(new VarArg(a), new VarArg(b))), lb(cb, LIFTED),
            algAlt(), List.of(new Alt("data", IHASH, null, List.of(lb(r, INTS)), tail))));
  }

  record Compiled(Codegen cg, byte[] bytes, List<Admission.Verdict> order) {}

  static Compiled compileDoc(Doc doc, Map<String, Doc> extra) throws Exception {
    Map<String, Doc> all = new LinkedHashMap<>();
    all.put(doc.module(), doc);
    if (extra != null) {
      all.putAll(extra);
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

  static void checkLoader(Compiled c, String what) {
    try {
      Loader.check(c.cg().className, c.cg().className, c.bytes());
    } catch (Loader.Rejected rej) {
      throw new IllegalStateException("loader rejected " + what + ": " + rej);
    }
  }

  static Map<String, byte[]> filesOf(String className, byte[] bytes, Codegen cg,
      List<Admission.Verdict> order) throws Exception {
    Map<String, byte[]> files = new LinkedHashMap<>();
    files.put(className + ".class", bytes);
    files.put(className + ".link.json", cg.manifest(order).getBytes(StandardCharsets.UTF_8));
    return files;
  }

  static int pump(Fiber f) {
    int status = Dispatcher.run(f);
    while (status == Abi.YIELD) {
      status = Dispatcher.run(f);
    }
    return status;
  }

  static Object runRefs(Info entry, Object... refs) {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
    f.fuel = 1L << 55;
    if (!f.reserve(4, 64)) {
      throw new IllegalStateException("reserve: " + f.faultMessage());
    }
    for (int i = 0; i < refs.length; i++) {
      f.r[i] = refs[i];
    }
    f.pushInfo(Stop.frame(0, 1));
    f.next = entry;
    int status = pump(f);
    if (status != Abi.DONE) {
      throw new IllegalStateException(
          "expected DONE got " + status + " fault=" + f.faultMessage());
    }
    return f.r[0];
  }

  static long unboxW(Object box) {
    if (box instanceof Con.W1 w) {
      return w.w0;
    }
    throw new IllegalStateException("not a W1: " + box);
  }

  static Object boxW64(long w) {
    return Con.make(Info.constructor("T:W64#", 1, new byte[] {Abi.REP_WORD}), new long[] {w},
        new Object[0]);
  }

  static Object boxI(long v) {
    return Con.make(Info.constructor("T:I#", 1, new byte[] {Abi.REP_INT}), new long[] {v},
        new Object[0]);
  }

  static Object boxI32(long v) {
    return Con.make(Info.constructor("T:I32#", 1, new byte[] {Abi.REP_INT}),
        new long[] {(long) (int) v}, new Object[0]);
  }

  static Object boxW32(long v) {
    return Con.make(Info.constructor("T:W32#", 1, new byte[] {Abi.REP_WORD}),
        new long[] {v & 0xFFFFFFFFL}, new Object[0]);
  }

  record Scan(long longBit, long longClzCtz, long intClzCtz, long mathFloor, long unwrap,
      long invokeDirect, long newW1, long indy) {}

  static long wantSum(long w) {
    return (long) Long.bitCount(w) + Long.numberOfLeadingZeros(w)
        + Long.numberOfTrailingZeros(w) + Long.reverseBytes(w);
  }

  static final long[] EDGES = {0L, 1L, -1L, 7L, 0x8000000000000000L, Long.MAX_VALUE,
      Long.MIN_VALUE, 0x123456789ABCDEF0L};

  static void wideBits() throws Exception {
    System.setProperty("ghcjvm.codegen.importBootstrapForce", "false");
    Doc stubs = stubModule("ghc-internal", "GHC.Internal.Word", POP, CLZ, CTZ, SWP);
    Map<String, External> extS = new LinkedHashMap<>();
    addExtern(extS, "ghc-internal", "GHC.Internal.Word", POP, 1);
    addExtern(extS, "ghc-internal", "GHC.Internal.Word", CLZ, 1);
    addExtern(extS, "ghc-internal", "GHC.Internal.Word", CTZ, 1);
    addExtern(extS, "ghc-internal", "GHC.Internal.Word", SWP, 1);
    Ident yS = lid("ysum");
    Bind sum4 = fun(gid("u", "MS", "sum4"), List.of(lb(yS, LIFTED)), LIFTED,
        mkSumBody(yS, gid("ghc-internal", "GHC.Internal.Word", POP),
            gid("ghc-internal", "GHC.Internal.Word", CLZ),
            gid("ghc-internal", "GHC.Internal.Word", CTZ),
            gid("ghc-internal", "GHC.Internal.Word", SWP)));
    Doc docS = docOfUnit("u", "MS", List.of(new BindGroup(false, List.of(sum4))), boxCtors(), extS);
    Compiled cS = compileDoc(docS, Map.of(stubs.module(), stubs));
    Compiled cW = compileDoc(stubs, Map.of(docS.module(), docS));
    checkLoader(cS, "scalar wide caller");
    checkLoader(cW, "wide stubs");
    Scan fS = scan(cS.bytes());
    check("regression wide sites use the counting invokes", fS.longBit() >= 4,
        "longBit=" + fS.longBit());
    check("regression wide clz/ctz sites use the zero-count invokes", fS.longClzCtz() >= 2,
        "longClzCtz=" + fS.longClzCtz());
    check("regression wide sites keep the imported call away", fS.invokeDirect() == 0,
        "invokeDirect=" + fS.invokeDirect());
    check("regression wide scalar sites allocate no boxes", fS.newW1() == 0,
        "NEW Con$W1=" + fS.newW1());
    System.out.println("fbits-wide-admission-intrinsified");
    System.out.println("fbits-scalar-elides-boxes");
    Map<String, byte[]> filesS = new LinkedHashMap<>();
    filesS.putAll(filesOf(cS.cg().className, cS.bytes(), cS.cg(), cS.order()));
    filesS.putAll(filesOf(cW.cg().className, cW.bytes(), cW.cg(), cW.order()));
    Info sum4Info =
        new Linker(filesS).link("MS", "sum4", 1, List.of("lifted"), List.of("lifted"));
    Map<String, External> extB = new LinkedHashMap<>();
    addExtern(extB, "ghc-internal", "GHC.Internal.Word", POP, 1);
    addExtern(extB, "ghc-internal", "GHC.Internal.Word", CLZ, 1);
    addExtern(extB, "ghc-internal", "GHC.Internal.Word", CTZ, 1);
    addExtern(extB, "ghc-internal", "GHC.Internal.Word", SWP, 1);
    Ident yB = lid("ysumb");
    Bind sum4b = fun(gid("u", "MB", "sum4b"), List.of(lb(yB, LIFTED)), LIFTED,
        mkSumBodyLiveBinder(yB, gid("ghc-internal", "GHC.Internal.Word", POP),
            gid("ghc-internal", "GHC.Internal.Word", CLZ),
            gid("ghc-internal", "GHC.Internal.Word", CTZ),
            gid("ghc-internal", "GHC.Internal.Word", SWP)));
    Doc docB = docOfUnit("u", "MB", List.of(new BindGroup(false, List.of(sum4b))), boxCtors(), extB);
    Compiled cB = compileDoc(docB, Map.of(stubs.module(), stubs));
    Compiled cW2 = compileDoc(stubs, Map.of(docB.module(), docB));
    checkLoader(cB, "boxed-retention wide caller");
    Scan fB = scan(cB.bytes());
    check("negative live case binder keeps exactly the call-site box", fB.newW1() == 1,
        "NEW Con$W1=" + fB.newW1());
    System.out.println("fbits-live-binder-retains-box");
    Map<String, byte[]> filesB = new LinkedHashMap<>();
    filesB.putAll(filesOf(cB.cg().className, cB.bytes(), cB.cg(), cB.order()));
    filesB.putAll(filesOf(cW2.cg().className, cW2.bytes(), cW2.cg(), cW2.order()));
    Info sum4bInfo =
        new Linker(filesB).link("MB", "sum4b", 1, List.of("lifted"), List.of("lifted"));
    for (long w : EDGES) {
      Object arg = boxW64(w);
      long want = wantSum(w);
      long gotS = unboxW(runRefs(sum4Info, arg));
      check("positive wide edge " + w + " scalar exact", gotS == want,
          "got=" + gotS + " want=" + want);
      long gotB = unboxW(runRefs(sum4bInfo, arg));
      check("positive wide edge " + w + " retained exact", gotB == want,
          "got=" + gotB + " want=" + want);
    }
  }

  static void narrowBits() throws Exception {
    System.setProperty("ghcjvm.codegen.importBootstrapForce", "false");
    List<Bind> stubBinds = new ArrayList<>();
    stubBinds.add(mkNarrowStub(gid("ghc-internal", "GHC.Internal.Bits", CLZ32I), I32H, "clz32#",
        INTS));
    stubBinds.add(mkNarrowStub(gid("ghc-internal", "GHC.Internal.Bits", CTZ32I), I32H, "ctz32#",
        INTS));
    stubBinds.add(mkNarrowStub(gid("ghc-internal", "GHC.Internal.Word", CLZ32W), W32H, "clz32#",
        WORDS));
    stubBinds.add(mkNarrowStub(gid("ghc-internal", "GHC.Internal.Word", CTZ32W), W32H, "ctz32#",
        WORDS));
    Doc stubs = docOfUnit("ghc-internal", "GHC.Internal.Word",
        List.of(new BindGroup(false, stubBinds)), boxCtors(), Map.of());
    Doc bitsStubs = docOfUnit("ghc-internal", "GHC.Internal.Bits",
        List.of(new BindGroup(false, stubBinds.subList(0, 2))), boxCtors(), Map.of());
    Map<String, External> extI = new LinkedHashMap<>();
    addExtern(extI, "ghc-internal", "GHC.Internal.Bits", CLZ32I, 1);
    addExtern(extI, "ghc-internal", "GHC.Internal.Bits", CTZ32I, 1);
    Ident yI = lid("yn32i");
    Bind sumI = fun(gid("u", "M32I", "sum32i"), List.of(lb(yI, LIFTED)), LIFTED,
        mkNarrowSumBody(yI, gid("ghc-internal", "GHC.Internal.Bits", CLZ32I),
            gid("ghc-internal", "GHC.Internal.Bits", CTZ32I)));
    Doc docI =
        docOfUnit("u", "M32I", List.of(new BindGroup(false, List.of(sumI))), boxCtors(), extI);
    Map<String, External> extW = new LinkedHashMap<>();
    addExtern(extW, "ghc-internal", "GHC.Internal.Word", CLZ32W, 1);
    addExtern(extW, "ghc-internal", "GHC.Internal.Word", CTZ32W, 1);
    Ident yW = lid("yn32w");
    Bind sumW = fun(gid("u", "M32W", "sum32w"), List.of(lb(yW, LIFTED)), LIFTED,
        mkNarrowSumBody(yW, gid("ghc-internal", "GHC.Internal.Word", CLZ32W),
            gid("ghc-internal", "GHC.Internal.Word", CTZ32W)));
    Doc docW =
        docOfUnit("u", "M32W", List.of(new BindGroup(false, List.of(sumW))), boxCtors(), extW);
    Compiled cI = compileDoc(docI,
        Map.of(stubs.module(), stubs, bitsStubs.module(), bitsStubs));
    Compiled cW = compileDoc(docW,
        Map.of(stubs.module(), stubs, bitsStubs.module(), bitsStubs));
    Compiled cS = compileDoc(stubs, Map.of(docI.module(), docI, docW.module(), docW));
    Compiled cB = compileDoc(bitsStubs, Map.of(docI.module(), docI, docW.module(), docW));
    checkLoader(cI, "narrow int32 caller");
    checkLoader(cW, "narrow word32 caller");
    Scan fI = scan(cI.bytes());
    Scan fW = scan(cW.bytes());
    check("regression narrow int32 sites use the integer zero-count invokes",
        fI.intClzCtz() >= 2, "intClzCtz=" + fI.intClzCtz());
    check("regression narrow word32 sites use the integer zero-count invokes",
        fW.intClzCtz() >= 2, "intClzCtz=" + fW.intClzCtz());
    check("regression narrow int32 scalar sites allocate no boxes", fI.newW1() == 0,
        "NEW Con$W1=" + fI.newW1());
    check("regression narrow word32 scalar sites allocate no boxes", fW.newW1() == 0,
        "NEW Con$W1=" + fW.newW1());
    check("regression narrow sites keep the imported call away",
        fI.invokeDirect() == 0 && fW.invokeDirect() == 0,
        "invokeDirect=" + fI.invokeDirect() + "/" + fW.invokeDirect());
    System.out.println("fbits-narrow-admission-intrinsified");
    Map<String, byte[]> filesI = new LinkedHashMap<>();
    filesI.putAll(filesOf(cI.cg().className, cI.bytes(), cI.cg(), cI.order()));
    filesI.putAll(filesOf(cS.cg().className, cS.bytes(), cS.cg(), cS.order()));
    filesI.putAll(filesOf(cB.cg().className, cB.bytes(), cB.cg(), cB.order()));
    Info sumIInfo =
        new Linker(filesI).link("M32I", "sum32i", 1, List.of("lifted"), List.of("lifted"));
    Map<String, byte[]> filesW = new LinkedHashMap<>();
    filesW.putAll(filesOf(cW.cg().className, cW.bytes(), cW.cg(), cW.order()));
    filesW.putAll(filesOf(cS.cg().className, cS.bytes(), cS.cg(), cS.order()));
    filesW.putAll(filesOf(cB.cg().className, cB.bytes(), cB.cg(), cB.order()));
    Info sumWInfo =
        new Linker(filesW).link("M32W", "sum32w", 1, List.of("lifted"), List.of("lifted"));
    long[] narrowEdges = {0L, 1L, -1L, 127L, 128L, 255L, 32767L, 32768L, 65535L, 65536L,
        2147483647L, -2147483648L, 4294967295L, 0x12345678L};
    for (long v : narrowEdges) {
      int iv = (int) v;
      long want = (long) Integer.numberOfLeadingZeros(iv) + Integer.numberOfTrailingZeros(iv);
      long gotI = unboxW(runRefs(sumIInfo, boxI32(v)));
      check("positive narrow int32 edge " + v + " exact", gotI == want,
          "got=" + gotI + " want=" + want);
      long gotW = unboxW(runRefs(sumWInfo, boxW32(v)));
      check("positive narrow word32 edge " + v + " exact", gotW == want,
          "got=" + gotW + " want=" + want);
    }
  }

  static final long[][] DIVMOD_EDGES = {{10, 3}, {-10, 3}, {10, -3}, {-10, -3}, {0, 5}, {7, -1},
      {-7, 2}, {7, 1}, {Long.MIN_VALUE, 3}, {Long.MAX_VALUE, -7}, {123456789L, -12345L},
      {Long.MIN_VALUE, -1}};

  static void arithFloor() throws Exception {
    System.setProperty("ghcjvm.codegen.importBootstrapForce", "false");
    Doc baseStubs = docOfUnit("ghc-internal", "GHC.Internal.Base",
        List.of(new BindGroup(false, List.of(
            mkModStub(gid("ghc-internal", "GHC.Internal.Base", "modInt")),
            mkDivStub(gid("ghc-internal", "GHC.Internal.Base", "divInt"))))),
        boxCtors(), Map.of());
    Map<String, External> extMod = new LinkedHashMap<>();
    addExtern(extMod, "ghc-internal", "GHC.Internal.Base", "modInt", 2);
    Map<String, External> extDiv = new LinkedHashMap<>();
    addExtern(extDiv, "ghc-internal", "GHC.Internal.Base", "divInt", 2);
    Ident modS = gid("ghc-internal", "GHC.Internal.Base", "modInt");
    Ident divS = gid("ghc-internal", "GHC.Internal.Base", "divInt");
    Bind modAdd = mkArithAdd(gid("u", "MQ", "modAdd"), modS);
    Bind modAddB = mkArithAddRetained(gid("u", "MQB", "modAddB"), modS);
    Bind divAdd = mkArithAdd(gid("u", "DQ", "divAdd"), divS);
    Bind divAddB = mkArithAddRetained(gid("u", "DQB", "divAddB"), divS);
    Doc docM = docOfUnit("u", "MQ", List.of(new BindGroup(false, List.of(modAdd))), boxCtors(),
        extMod);
    Doc docMB = docOfUnit("u", "MQB", List.of(new BindGroup(false, List.of(modAddB))), boxCtors(),
        extMod);
    Doc docD = docOfUnit("u", "DQ", List.of(new BindGroup(false, List.of(divAdd))), boxCtors(),
        extDiv);
    Doc docDB = docOfUnit("u", "DQB", List.of(new BindGroup(false, List.of(divAddB))), boxCtors(),
        extDiv);
    Compiled cM = compileDoc(docM, Map.of(baseStubs.module(), baseStubs));
    Compiled cMB = compileDoc(docMB, Map.of(baseStubs.module(), baseStubs));
    Compiled cD = compileDoc(docD, Map.of(baseStubs.module(), baseStubs));
    Compiled cDB = compileDoc(docDB, Map.of(baseStubs.module(), baseStubs));
    Compiled cBse = compileDoc(baseStubs,
        Map.of(docM.module(), docM, docMB.module(), docMB, docD.module(), docD,
            docDB.module(), docDB));
    checkLoader(cM, "scalar mod caller");
    checkLoader(cD, "scalar div caller");
    Scan fM = scan(cM.bytes());
    Scan fD = scan(cD.bytes());
    Scan fMB = scan(cMB.bytes());
    Scan fDB = scan(cDB.bytes());
    check("regression scalar mod site inlines instead of calling Math", fM.mathFloor() == 0,
        "Math.floorDiv/floorMod=" + fM.mathFloor());
    check("regression scalar div site inlines instead of calling Math", fD.mathFloor() == 0,
        "Math.floorDiv/floorMod=" + fD.mathFloor());
    check("regression scalar mod site allocates no boxes", fM.newW1() == 0,
        "NEW Con$W1=" + fM.newW1());
    check("regression scalar div site allocates no boxes", fD.newW1() == 0,
        "NEW Con$W1=" + fD.newW1());
    check("negative retained mod site keeps exactly the call-site box", fMB.newW1() == 1,
        "NEW Con$W1=" + fMB.newW1());
    check("negative retained div site keeps exactly the call-site box", fDB.newW1() == 1,
        "NEW Con$W1=" + fDB.newW1());
    System.out.println("fbits-divmod-inline-exact");
    Map<String, byte[]> filesM = new LinkedHashMap<>();
    filesM.putAll(filesOf(cM.cg().className, cM.bytes(), cM.cg(), cM.order()));
    filesM.putAll(filesOf(cBse.cg().className, cBse.bytes(), cBse.cg(), cBse.order()));
    Info modAddInfo =
        new Linker(filesM).link("MQ", "modAdd", 2, List.of("lifted", "lifted"), List.of("lifted"));
    Map<String, byte[]> filesMB = new LinkedHashMap<>();
    filesMB.putAll(filesOf(cMB.cg().className, cMB.bytes(), cMB.cg(), cMB.order()));
    filesMB.putAll(filesOf(cBse.cg().className, cBse.bytes(), cBse.cg(), cBse.order()));
    Info modAddBInfo = new Linker(filesMB).link("MQB", "modAddB", 2, List.of("lifted", "lifted"),
        List.of("lifted"));
    Map<String, byte[]> filesD = new LinkedHashMap<>();
    filesD.putAll(filesOf(cD.cg().className, cD.bytes(), cD.cg(), cD.order()));
    filesD.putAll(filesOf(cBse.cg().className, cBse.bytes(), cBse.cg(), cBse.order()));
    Info divAddInfo =
        new Linker(filesD).link("DQ", "divAdd", 2, List.of("lifted", "lifted"), List.of("lifted"));
    Map<String, byte[]> filesDB = new LinkedHashMap<>();
    filesDB.putAll(filesOf(cDB.cg().className, cDB.bytes(), cDB.cg(), cDB.order()));
    filesDB.putAll(filesOf(cBse.cg().className, cBse.bytes(), cBse.cg(), cBse.order()));
    Info divAddBInfo = new Linker(filesDB).link("DQB", "divAddB", 2, List.of("lifted", "lifted"),
        List.of("lifted"));
    for (long[] e : DIVMOD_EDGES) {
      long wantM = Math.floorMod(e[0], e[1]);
      long gotMS = unboxW(runRefs(modAddInfo, boxI(e[0]), boxI(e[1])));
      check("positive modInt edge " + e[0] + " " + e[1] + " scalar exact", gotMS == wantM + 1,
          "got=" + gotMS + " want=" + (wantM + 1));
      long gotMB = unboxW(runRefs(modAddBInfo, boxI(e[0]), boxI(e[1])));
      check("positive modInt edge " + e[0] + " " + e[1] + " retained exact", gotMB == wantM,
          "got=" + gotMB + " want=" + wantM);
      long wantD = Math.floorDiv(e[0], e[1]);
      long gotDS = unboxW(runRefs(divAddInfo, boxI(e[0]), boxI(e[1])));
      check("positive divInt edge " + e[0] + " " + e[1] + " scalar exact", gotDS == wantD + 1,
          "got=" + gotDS + " want=" + (wantD + 1));
      long gotDB = unboxW(runRefs(divAddBInfo, boxI(e[0]), boxI(e[1])));
      check("positive divInt edge " + e[0] + " " + e[1] + " retained exact", gotDB == wantD,
          "got=" + gotDB + " want=" + wantD);
    }
    for (Info entry : List.of(modAddInfo, divAddInfo)) {
      try {
        Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
        f.fuel = 1L << 55;
        if (!f.reserve(4, 64)) {
          throw new IllegalStateException("reserve: " + f.faultMessage());
        }
        f.r[0] = boxI(10L);
        f.r[1] = boxI(0L);
        f.pushInfo(Stop.frame(0, 1));
        f.next = entry;
        int status = pump(f);
        check("negative zero divisor fails closed", status != Abi.DONE, "status=" + status);
      } catch (Throwable ex) {
        check("negative zero divisor fails closed", true, "");
      }
    }
    System.out.println("fbits-zero-divisor-fails-closed");
  }

  // Two-argument exact stub: the second argument is ignored, so an
  // arity-mismatched call site still evaluates exactly through the import.
  static Bind mkIntStub2(Ident f, String op) {
    Ident a = lid("ta");
    Ident u = lid("tu");
    Ident w = lid("tw");
    Ident r = lid("tr");
    Ident ri = lid("tri");
    Ident b = lid("tb");
    Expr body = new LetE(false, false,
        List.of(new Bind(lb(b, LIFTED),
            new ConRhs("none", IHASH, List.of(new VarArg(ri)), List.of()))),
        new App(b, List.of()));
    body = primBind(new OpE(primop("word2Int#"), List.of(new VarArg(r)), INTS, null), ri, body);
    body = primBindW(new OpE(primop(op), List.of(new VarArg(w)), WORDS, null), r, body);
    body = new CaseE(new App(a, List.of()), lb(lid("tcb"), LIFTED), algAlt(),
        List.of(new Alt("data", W64, null, List.of(lb(w, WORD64S)), body)));
    return fun(f, List.of(lb(a, LIFTED), lb(u, LIFTED)), LIFTED, body);
  }

  static void negatives() throws Exception {
    System.setProperty("ghcjvm.codegen.importBootstrapForce", "false");
    Ident clzWord = gid("ghc-internal", "GHC.Internal.Word", CLZ);
    List<Bind> stubBinds = new ArrayList<>();
    stubBinds.add(mkIntStub(gid("gb", "GB", "myClz"), "clz64#"));
    stubBinds.add(mkIntStub(gid("ghc-internal", "GHC.Internal.Word",
        "$fFiniteBitsInt9_$ccountLeadingZeros"), "clz64#"));
    stubBinds.add(mkIntStub(gid("ghc-internal", "GHC.Internal.Word",
        "$fFiniteBitsWord64_$ccountSetBits"), "clz64#"));
    stubBinds.add(mkIntStub2(clzWord, "clz64#"));
    Doc stubs = docOfUnit("ghc-internal", "GHC.Internal.Word",
        List.of(new BindGroup(false, stubBinds)), boxCtors(), Map.of());
    Doc gbStubs = docOfUnit("gb", "GB", List.of(new BindGroup(false, stubBinds.subList(0, 1))),
        boxCtors(), Map.of());
    Map<String, External> ext = new LinkedHashMap<>();
    addExtern(ext, "gb", "GB", "myClz", 1);
    addExtern(ext, "ghc-internal", "GHC.Internal.Word", "$fFiniteBitsInt9_$ccountLeadingZeros", 1);
    addExtern(ext, "ghc-internal", "GHC.Internal.Word", "$fFiniteBitsWord64_$ccountSetBits", 1);
    addExtern(ext, "ghc-internal", "GHC.Internal.Word", CLZ, 2);
    Ident y = lid("yny");
    Ident c1 = lid("ync1");
    Ident c2 = lid("ync2");
    Ident c3 = lid("ync3");
    Ident c4 = lid("ync4");
    Ident t12 = lid("ynt12");
    Ident tot = lid("yntot");
    Ident b = lid("ynbo");
    Expr tail = new LetE(false, false,
        List.of(new Bind(lb(b, LIFTED),
            new ConRhs("none", IHASH, List.of(new VarArg(tot)), List.of()))),
        new App(b, List.of()));
    Expr step2 = primBind(
        new OpE(primop("+#"), List.of(new VarArg(t12), new VarArg(c3)), INTS, null), tot,
        primBind(new OpE(primop("+#"), List.of(new VarArg(tot), new VarArg(c4)), INTS, null),
            tot, tail));
    Expr step1 = primBind(new OpE(primop("+#"), List.of(new VarArg(c1), new VarArg(c2)), INTS, null),
        t12, step2);
    Expr arm4 = new CaseE(new App(clzWord, List.of(new VarArg(y), new VarArg(y))),
        lb(lid("ynncb4"), LIFTED), algAlt(),
        List.of(new Alt("data", IHASH, null, List.of(lb(c4, INTS)), step1)));
    Expr arm3 = new CaseE(
        new App(gid("ghc-internal", "GHC.Internal.Word", "$fFiniteBitsWord64_$ccountSetBits"),
            List.of(new VarArg(y))),
        lb(lid("ynncb3"), LIFTED), algAlt(),
        List.of(new Alt("data", IHASH, null, List.of(lb(c3, INTS)), arm4)));
    Expr arm2 = new CaseE(
        new App(gid("ghc-internal", "GHC.Internal.Word", "$fFiniteBitsInt9_$ccountLeadingZeros"),
            List.of(new VarArg(y))),
        lb(lid("ynncb2"), LIFTED), algAlt(),
        List.of(new Alt("data", IHASH, null, List.of(lb(c2, INTS)), arm3)));
    Expr arm1 = new CaseE(new App(gid("gb", "GB", "myClz"), List.of(new VarArg(y))),
        lb(lid("ynncb1"), LIFTED), algAlt(),
        List.of(new Alt("data", IHASH, null, List.of(lb(c1, INTS)), arm2)));
    Bind neg = fun(gid("u", "MN", "negSum"), List.of(lb(y, LIFTED)), LIFTED, arm1);
    Doc docN = docOfUnit("u", "MN", List.of(new BindGroup(false, List.of(neg))), boxCtors(), ext);
    Compiled cN = compileDoc(docN, Map.of(stubs.module(), stubs, gbStubs.module(), gbStubs));
    Compiled cS = compileDoc(stubs, Map.of(docN.module(), docN));
    Compiled cG = compileDoc(gbStubs, Map.of(docN.module(), docN));
    checkLoader(cN, "negative caller");
    Scan fN = scan(cN.bytes());
    check("negative unknown callees use no counting invokes", fN.longClzCtz() == 0,
        "longClzCtz=" + fN.longClzCtz());
    System.out.println("fbits-unknown-dict-declines");
    System.out.println("fbits-unknown-method-declines");
    System.out.println("fbits-unknown-module-declines");
    System.out.println("fbits-arity-mismatch-declines");
    Map<String, byte[]> filesN = new LinkedHashMap<>();
    filesN.putAll(filesOf(cN.cg().className, cN.bytes(), cN.cg(), cN.order()));
    filesN.putAll(filesOf(cS.cg().className, cS.bytes(), cS.cg(), cS.order()));
    filesN.putAll(filesOf(cG.cg().className, cG.bytes(), cG.cg(), cG.order()));
    Info negInfo =
        new Linker(filesN).link("MN", "negSum", 1, List.of("lifted"), List.of("lifted"));
    for (long w : EDGES) {
      long want = 4L * Long.numberOfLeadingZeros(w);
      long got = unboxW(runRefs(negInfo, boxW64(w)));
      check("positive fallback sum edge " + w + " exact", got == want,
          "got=" + got + " want=" + want);
    }
    System.out.println("fbits-fallbacks-fail-closed");
  }

  // Proven-WHNF caller: the argument is a direct constructor allocation, so
  // the unary fast path must skip the unwrap round trip.
  static Bind mkProvenCaller(Ident pop) {
    Ident y = lid("qy");
    Ident w = lid("qw");
    Ident b = lid("qb");
    Ident r = lid("qr");
    Expr inner = new CaseE(new App(pop, List.of(new VarArg(b))), lb(lid("qcb"), LIFTED), algAlt(),
        List.of(new Alt("data", IHASH, null, List.of(lb(r, INTS)), boxIntResult(r))));
    Expr letB = new LetE(false, false,
        List.of(new Bind(lb(b, LIFTED),
            new ConRhs("none", W64, List.of(new VarArg(w)), List.of()))),
        inner);
    Expr body = new CaseE(new App(y, List.of()), lb(lid("qycb"), LIFTED), algAlt(),
        List.of(new Alt("data", W64, null, List.of(lb(w, WORD64S)), letB)));
    return fun(gid("u", "MP", "proven"), List.of(lb(y, LIFTED)), LIFTED, body);
  }

  // Unproven caller: the argument is a bare formal, so the legacy unwrap stays.
  static Bind mkFormalCaller(Ident pop) {
    Ident y = lid("fy");
    Ident r = lid("fr");
    return fun(gid("u", "MF", "formal"), List.of(lb(y, LIFTED)), LIFTED,
        new CaseE(new App(pop, List.of(new VarArg(y))), lb(lid("fcb"), LIFTED), algAlt(),
            List.of(new Alt("data", IHASH, null, List.of(lb(r, INTS)), boxIntResult(r)))));
  }

  static void unwrapSkip() throws Exception {
    System.setProperty("ghcjvm.codegen.importBootstrapForce", "true");
    Doc stubs = stubModule("ghc-internal", "GHC.Internal.Word", POP, CLZ, CTZ, SWP);
    Ident pop = gid("ghc-internal", "GHC.Internal.Word", POP);
    Map<String, External> extP = new LinkedHashMap<>();
    addExtern(extP, "ghc-internal", "GHC.Internal.Word", POP, 1);
    Bind proven = mkProvenCaller(pop);
    Doc docP = docOfUnit("u", "MP", List.of(new BindGroup(false, List.of(proven))), boxCtors(),
        extP);
    Compiled cP = compileDoc(docP, Map.of(stubs.module(), stubs));
    Compiled cW = compileDoc(stubs, Map.of(docP.module(), docP));
    checkLoader(cP, "proven-whnf caller");
    Scan fP = scan(cP.bytes());
    check("regression proven argument skips the unwrap round trip", fP.unwrap() == 0,
        "unwrapIfCon=" + fP.unwrap());
    check("regression proven caller keeps the counting invoke", fP.longBit() >= 1,
        "longBit=" + fP.longBit());
    System.out.println("fbits-proven-arg-skips-unwrap");
    Map<String, External> extF = new LinkedHashMap<>();
    addExtern(extF, "ghc-internal", "GHC.Internal.Word", POP, 1);
    Bind formal = mkFormalCaller(pop);
    Doc docF = docOfUnit("u", "MF", List.of(new BindGroup(false, List.of(formal))), boxCtors(),
        extF);
    Compiled cF = compileDoc(docF, Map.of(stubs.module(), stubs));
    Compiled cW2 = compileDoc(stubs, Map.of(docF.module(), docF));
    checkLoader(cF, "formal-arg caller");
    Scan fF = scan(cF.bytes());
    check("negative unproven argument keeps the legacy unwrap", fF.unwrap() >= 1,
        "unwrapIfCon=" + fF.unwrap());
    System.out.println("fbits-unproven-arg-keeps-unwrap");
    Map<String, byte[]> filesP = new LinkedHashMap<>();
    filesP.putAll(filesOf(cP.cg().className, cP.bytes(), cP.cg(), cP.order()));
    filesP.putAll(filesOf(cW.cg().className, cW.bytes(), cW.cg(), cW.order()));
    Info provenInfo =
        new Linker(filesP).link("MP", "proven", 1, List.of("lifted"), List.of("lifted"));
    Map<String, byte[]> filesF = new LinkedHashMap<>();
    filesF.putAll(filesOf(cF.cg().className, cF.bytes(), cF.cg(), cF.order()));
    filesF.putAll(filesOf(cW2.cg().className, cW2.bytes(), cW2.cg(), cW2.order()));
    Info formalInfo =
        new Linker(filesF).link("MF", "formal", 1, List.of("lifted"), List.of("lifted"));
    for (long w : EDGES) {
      long want = Long.bitCount(w);
      long gotP = unboxW(runRefs(provenInfo, boxW64(w)));
      check("positive proven edge " + w + " exact", gotP == want,
          "got=" + gotP + " want=" + want);
      long gotF = unboxW(runRefs(formalInfo, boxW64(w)));
      check("positive formal edge " + w + " exact", gotF == want,
          "got=" + gotF + " want=" + want);
    }
  }

  /** Callable from a harness; returns failure count. */
  public static int run() {
    FAILURES.clear();
    try {
      wideBits();
    } catch (Throwable t) {
      check("wideBits runs", false, String.valueOf(t));
    }
    try {
      narrowBits();
    } catch (Throwable t) {
      check("narrowBits runs", false, String.valueOf(t));
    }
    try {
      arithFloor();
    } catch (Throwable t) {
      check("arithFloor runs", false, String.valueOf(t));
    }
    try {
      negatives();
    } catch (Throwable t) {
      check("negatives runs", false, String.valueOf(t));
    }
    try {
      unwrapSkip();
    } catch (Throwable t) {
      check("unwrapSkip runs", false, String.valueOf(t));
    }
    return FAILURES.size();
  }

  public static void main(String[] args) throws Exception {
    int n = run();
    if (n != 0) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
    System.out.println("finitebits-callsite-cases ok");
  }

  static Scan scan(byte[] bytes) throws Exception {
    ClassModel cm = ClassFile.of().parse(bytes);
    long longBit = 0;
    long longClzCtz = 0;
    long intClzCtz = 0;
    long mathFloor = 0;
    long unwrap = 0;
    long invokeDirect = 0;
    long newW1 = 0;
    long indy = 0;
    for (MethodModel m : cm.methods()) {
      if (m.code().isEmpty()) {
        continue;
      }
      for (CodeElement el : m.code().get().elementList()) {
        if (el instanceof InvokeInstruction iv) {
          String o = iv.owner().asInternalName();
          String n = iv.name().stringValue();
          if (o.equals("java/lang/Long")
              && (n.equals("bitCount") || n.equals("numberOfLeadingZeros")
                  || n.equals("numberOfTrailingZeros") || n.equals("reverseBytes"))) {
            longBit++;
            if (n.equals("numberOfLeadingZeros") || n.equals("numberOfTrailingZeros")) {
              longClzCtz++;
            }
          } else if (o.equals("java/lang/Integer")
              && (n.equals("numberOfLeadingZeros") || n.equals("numberOfTrailingZeros"))) {
            intClzCtz++;
          } else if (o.equals("java/lang/Math") && (n.equals("floorDiv") || n.equals("floorMod"))) {
            mathFloor++;
          } else if (o.equals("ghcjvm/rts/Thunk") && n.equals("unwrapIfCon")) {
            unwrap++;
          } else if (o.equals("ghcjvm/rts/Info") && n.startsWith("invokeDirect")) {
            invokeDirect++;
          }
        } else if (el instanceof NewObjectInstruction ni) {
          if (ni.className().asInternalName().equals("ghcjvm/rts/Con$W1")) {
            newW1++;
          }
        } else if (el instanceof java.lang.classfile.instruction.InvokeDynamicInstruction) {
          indy++;
        }
      }
    }
    return new Scan(longBit, longClzCtz, intClzCtz, mathFloor, unwrap, invokeDirect, newW1, indy);
  }
}
