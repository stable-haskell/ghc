// SPDX-License-Identifier: Apache-2.0
// INV-QUAL-007 triad for fused loop tests and guard-absorbed division in
// $jvmDirect workers (Note [Fused compare-then-branch], Note
// [Guard-absorbed division]). A two-arm word case over a comparison primop
// branches directly with no boolean materialization, and a divisor guard
// whose zero arm is a recognized bottom deopt and whose default arm
// divides the same value needs no dispatch: the guarded division aborts
// to the eager path on a zero divisor exactly as taking the zero arm
// would. The fused case is covered in tail position (trial-division loops,
// including a live binder the true arm re-boxes) and in value position
// (one counting loop per comparison lane); a live binder observes the
// materialized 0L/1L boolean. Every deviation fails closed (a three-arm
// comparison, a value zero arm, a division on an unguarded key): the
// legacy dispatch is kept and still evaluates exactly, and a plain
// word-only tail loop stays on the proven $pureRec worker by precedence.
// All gates key on primop names from the scalar table, alternative counts,
// bottom-call shapes, and lane agreement: no workload, module, or symbol
// recognition beyond the pre-existing bottom-call tables.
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
import ghcjvm.compiler.Jstg.External;
import ghcjvm.compiler.Jstg.Ident;
import ghcjvm.compiler.Jstg.Interface;
import ghcjvm.compiler.Jstg.Item;
import ghcjvm.compiler.Jstg.Lit;
import ghcjvm.compiler.Jstg.LitArg;
import ghcjvm.compiler.Jstg.LitE;
import ghcjvm.compiler.Jstg.Op;
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.compiler.Jstg.TyConEntry;
import ghcjvm.compiler.Jstg.VarArg;
import ghcjvm.compiler.opt.JstgOpt;
import ghcjvm.compiler.opt.JstgVerify;
import ghcjvm.compiler.opt.OptCtx;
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
import java.lang.classfile.CodeModel;
import java.lang.classfile.MethodModel;
import java.lang.classfile.Opcode;
import java.nio.charset.StandardCharsets;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Optional;
import java.util.Set;

public final class JvmDirectLoopBranchFoldCheck {
  private JvmDirectLoopBranchFoldCheck() {}

  static final List<String> FAILURES = new ArrayList<>();
  static final List<Rep> INTS = List.of(Rep.INT);
  static final List<Rep> LIFTED = List.of(Rep.LIFTED);
  static final List<Rep> WORDS = List.of(Rep.WORD);
  static final List<Rep> INT64S = List.of(Rep.INT64);

  static int ord = 0;

  static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok said: " : "FAIL said: ") + name + (ok ? "" : ": " + detail));
    if (!ok) {
      FAILURES.add(name);
    }
  }

  static void checkPositive(String name, boolean ok, String detail) {
    check("POSITIVE " + name, ok, detail);
  }

  static void checkNegative(String name, boolean ok, String detail) {
    check("NEGATIVE " + name, ok, detail);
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

  static Ident conId(String module, String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "constructor");
    m.put("module", module);
    m.put("name", name);
    m.put("ns", "d");
    m.put("unit", "ghc-internal");
    return new Ident(Json.render(m), "constructor", "ghc-internal", module, "d", name, null, -1);
  }

  static Ident tyId(String module, String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "tycon");
    m.put("module", module);
    m.put("name", name);
    m.put("ns", "t");
    m.put("unit", "ghc-internal");
    return new Ident(Json.render(m), "tycon", "ghc-internal", module, "t", name, null, -1);
  }

  static Lit intLit(String v) {
    return new Lit("number", "int", v, null, null, null, null, null);
  }

  static Op primop(String name) {
    return new Op("primop", name, null, null, null, null, null);
  }

  static AltType primAlt() {
    return new AltType("prim", 0, null, Rep.INT);
  }

  static Binder wordBinder(Ident id) {
    return new Binder(id, INTS, false);
  }

  static Alt dflt(Expr rhs) {
    return new Alt("default", null, null, List.of(), rhs);
  }

  static Alt litArm(String v, Expr rhs) {
    return new Alt("lit", null, intLit(v), List.of(), rhs);
  }

  static CaseE wordCase(Expr scrut, Ident binder, List<Alt> alts) {
    return new CaseE(scrut, new Binder(binder, INTS, false), primAlt(), alts);
  }

  static OpE op2(String name, Arg a, Arg b) {
    return new OpE(primop(name), List.of(a, b), INTS, null);
  }

  /** Single-default case over an op scrutinee (alias-style binders). */
  static CaseE single(OpE scrut, Ident binder, Expr body) {
    return new CaseE(scrut, new Binder(binder, INTS, false), primAlt(),
        List.of(dflt(body)));
  }

  static final Ident DZ_MOD_ID = gid("ghc-internal", "GHC.Internal.Real", "divZeroError");
  static final Ident TRUE_ID = conId("GHC.Internal.Types", "True");
  static final Ident FALSE_ID = conId("GHC.Internal.Types", "False");
  static final Ident BOOL_TY = tyId("GHC.Internal.Types", "Bool");

  static Map<String, Constructor> boolCtors() {
    Map<String, Constructor> out = new LinkedHashMap<>();
    out.put(TRUE_ID.key(), new Constructor(TRUE_ID, BOOL_TY, 2, 0, List.of(), null));
    out.put(FALSE_ID.key(), new Constructor(FALSE_ID, BOOL_TY, 1, 0, List.of(), null));
    return out;
  }

  static Map<String, TyConEntry> boolTycons() {
    return Map.of(BOOL_TY.key(), new TyConEntry(BOOL_TY, List.of(FALSE_ID, TRUE_ID), List.of(1, 2)));
  }

  /**
   * Provider stub: the divisor-error import answers {@code True}. A zero
   * divisor can never compute a result (any evaluation must abort), so a
   * clean {@code True} from a zero-divisor call proves the eager zero arm
   * ran after a worker abort.
   */
  static Doc stubDoc() {
    Bind dz = new Bind(new Binder(DZ_MOD_ID, LIFTED, true),
        new Closure("single-entry", "none", List.of(), List.of(),
            new ConE(TRUE_ID, List.of(), List.of()), LIFTED, false));
    return new Doc("ghc-internal", "GHC.Internal.Real", List.of(),
        List.of(new BindGroup(false, List.of(dz))), boolCtors(), boolTycons(), Map.of(),
        new Interface("bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb", Map.of()));
  }

  static Map<String, External> dzExternal() {
    Map<String, External> out = new LinkedHashMap<>();
    out.put(DZ_MOD_ID.key(), new External(DZ_MOD_ID, 0, "thunk", "other", LIFTED, false));
    return out;
  }

  /** Shared trial-division loop skeleton; the zero arm and divisor vary per leg. */
  static final class LoopShape {
    final Ident goId;
    final Ident entryId;
    final Ident n;
    final Ident d;
    final Ident e;
    final boolean threeFormals;
    final Expr zeroArm;
    final boolean divisorIsBinder;
    final String divOp;
    final boolean intResult;
    final boolean liveBinder;

    LoopShape(String module, String tag, boolean threeFormals, Expr zeroArm,
        boolean divisorIsBinder, String divOp, boolean intResult, boolean liveBinder) {
      this.goId = gid("u", module, "go_" + tag);
      this.entryId = gid("u", module, "entry_" + tag);
      this.n = lid("n#");
      this.d = lid("d#");
      this.e = lid("e#");
      this.threeFormals = threeFormals;
      this.zeroArm = zeroArm;
      this.divisorIsBinder = divisorIsBinder;
      this.divOp = divOp;
      this.intResult = intResult;
      this.liveBinder = liveBinder;
    }
  }

  static Expr conTrue() {
    return new ConE(TRUE_ID, List.of(), List.of());
  }

  static Expr conFalse() {
    return new ConE(FALSE_ID, List.of(), List.of());
  }

  static Doc loopDoc(String module, LoopShape s) {
    Ident t = lid("t");
    Ident g = lid("g");
    Ident wd = lid("wd");
    Ident r = lid("r");
    Ident nd = lid("nd");
    Ident s2 = lid("s2");
    List<Binder> formals = s.threeFormals
        ? List.of(wordBinder(s.n), wordBinder(s.d), wordBinder(s.e))
        : List.of(wordBinder(s.n), wordBinder(s.d));
    List<Arg> recArgs = s.threeFormals
        ? List.of(new VarArg(s.n), new VarArg(nd), new VarArg(nd))
        : List.of(new VarArg(s.n), new VarArg(nd));
    List<Arg> entryArgs = s.threeFormals
        ? List.of(new VarArg(s.n), new LitArg(intLit("2")), new LitArg(intLit("2")))
        : List.of(new VarArg(s.n), new LitArg(intLit("2")));
    // NOTE: the wrong-key variant threads the incremented divisor into e
    // so it computes the same values while keying its divisor differently
    // (fail-closed targeting).
    Expr divRhs = s.intResult ? new LitE(intLit("0")) : conFalse();
    Expr divCase = new CaseE(
        new OpE(primop(s.divOp),
            List.of(new VarArg(s.n), new VarArg(s.divisorIsBinder ? wd : s.e)), INTS, null),
        new Binder(r, INTS, false), primAlt(),
        List.of(dflt(single(op2("+#", new VarArg(s.d), new LitArg(intLit("1"))), nd,
            new App(s.goId, recArgs))),
            litArm("0", divRhs)));
    Expr guard = new CaseE(new App(s.d, List.of()), new Binder(wd, INTS, false), primAlt(),
        List.of(dflt(divCase), litArm("0", s.zeroArm)));
    // A live binder is re-boxed by the true arm: g is 1 exactly when
    // t > n, so boxing g computes the same boolean as the constant while
    // keeping the binder live on the fused path.
    Expr trueArm = s.intResult ? new LitE(intLit("1"))
        : s.liveBinder ? new CaseE(new App(g, List.of()), new Binder(s2, INTS, false), primAlt(),
            List.of(dflt(conFalse()), litArm("1", conTrue())))
        : conTrue();
    Expr gt = new CaseE(op2(">#", new VarArg(t), new VarArg(s.n)),
        new Binder(g, INTS, false), primAlt(),
        List.of(dflt(guard), litArm("1", trueArm)));
    Expr goBody = single(op2("*#", new VarArg(s.d), new VarArg(s.d)), t, gt);
    List<Rep> resultReps = s.intResult ? INTS : LIFTED;
    List<Rep> goReps = new ArrayList<>(List.of(Rep.INT, Rep.INT));
    if (s.threeFormals) {
      goReps.add(Rep.INT);
    }
    Bind goBind = new Bind(new Binder(s.goId, goReps, true),
        new Closure("reentrant", "none", List.of(), formals, goBody, resultReps, false));
    // Entry passes (n, 2[, n]) so the divisor starts away from the guard.
    List<Binder> entryFormals = List.of(wordBinder(s.n));
    Bind entryBind = new Bind(new Binder(s.entryId, resultReps, true),
        new Closure("reentrant", "none", List.of(), entryFormals,
            new App(s.goId, entryArgs), resultReps, false));
    return new Doc("u", module, List.of(),
        List.of(new BindGroup(true, List.of(goBind, entryBind))),
        boolCtors(), boolTycons(), dzExternal(),
        new Interface("aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", Map.of()));
  }

  /**
   * Value-position fused comparison: the fused case is the scrutinee of an
   * outer arithmetic case. The live variant threads the binder through
   * both arms.
   */
  static Doc valueLoopDoc(String module, String tag, boolean liveInner, int count, String op,
      List<Rep> lanes) {
    Ident x = lid("x");
    Ident y = lid("y");
    Ident i = lid("i");
    Ident acc = lid("acc");
    Ident c = lid("c");
    Ident g = lid("g");
    Ident s = lid("s");
    Ident s2 = lid("s2");
    Ident ni = lid("ni");
    Ident goId = gid("u", module, "go_" + tag);
    Ident entryId = gid("u", module, "entry_" + tag);
    List<Binder> formals = List.of(new Binder(x, lanes, false), new Binder(y, lanes, false),
        wordBinder(i), wordBinder(acc));
    Expr inner;
    if (liveInner) {
      // The binder flows into both arms: value-position duplication.
      Expr tIn = single(op2("+#", new VarArg(g), new LitArg(intLit("100"))), s2,
          new App(s2, List.of()));
      Expr fIn = single(op2("+#", new VarArg(g), new LitArg(intLit("200"))), s2,
          new App(s2, List.of()));
      inner = new CaseE(new OpE(primop(op), List.of(new VarArg(x), new VarArg(y)), INTS, null),
          new Binder(g, INTS, false), primAlt(), List.of(dflt(fIn), litArm("1", tIn)));
    } else {
      inner = new CaseE(new OpE(primop(op), List.of(new VarArg(x), new VarArg(y)), INTS, null),
          new Binder(g, INTS, false), primAlt(),
          List.of(dflt(new LitE(intLit("0"))), litArm("1", new LitE(intLit("1")))));
    }
    // The fused case is the scrutinee of the middle case (value position).
    Expr useInner = new CaseE(inner, new Binder(s, INTS, false), primAlt(),
        List.of(dflt(single(op2("+#", new VarArg(s), new VarArg(acc)), s,
            single(op2("-#", new VarArg(i), new LitArg(intLit("1"))), ni,
                new App(goId,
                    List.of(new VarArg(x), new VarArg(y), new VarArg(ni), new VarArg(s))))))));
    Expr body = new CaseE(op2(">#", new VarArg(i), new LitArg(intLit("0"))),
        new Binder(c, INTS, false), primAlt(),
        List.of(dflt(new App(acc, List.of())), litArm("1", useInner)));
    Bind goBind = new Bind(
        new Binder(goId,
            List.of(lanes.get(0), lanes.get(0), Rep.INT, Rep.INT), true),
        new Closure("reentrant", "none", List.of(), formals, body, INTS, false));
    Bind entryBind = new Bind(new Binder(entryId, INTS, true),
        new Closure("reentrant", "none", List.of(),
            List.of(new Binder(x, lanes, false), new Binder(y, lanes, false)),
            new App(goId, List.of(new VarArg(x), new VarArg(y), new LitArg(intLit(Integer.toString(count))),
                new LitArg(intLit("0")))),
            INTS, false));
    return new Doc("u", module, List.of(),
        List.of(new BindGroup(true, List.of(goBind, entryBind))), Map.of(), Map.of(), Map.of(),
        new Interface("aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", Map.of()));
  }

  static Doc cmpDoc(String module, String entryName, String op, List<Rep> lanes,
      boolean liveBinder) {
    Ident x = lid("x");
    Ident y = lid("y");
    Ident g = lid("g");
    Ident s = lid("s");
    Ident entryId = gid("u", module, entryName);
    Ident callerId = gid("u", module, "caller_" + entryName);
    CaseE body;
    List<Rep> resultReps;
    if (liveBinder) {
      // The binder flows into both arms: the fused path duplicates the
      // comparison result into a binder temp.
      Expr tArm = single(op2("+#", new VarArg(g), new LitArg(intLit("10"))), s,
          new App(s, List.of()));
      Expr fArm = single(op2("+#", new VarArg(g), new LitArg(intLit("20"))), s,
          new App(s, List.of()));
      body = new CaseE(new OpE(primop(op), List.of(new VarArg(x), new VarArg(y)), INTS, null),
          new Binder(g, INTS, false), primAlt(),
          List.of(dflt(fArm), litArm("1", tArm)));
      resultReps = INTS;
    } else {
      body = new CaseE(new OpE(primop(op), List.of(new VarArg(x), new VarArg(y)), INTS, null),
          new Binder(g, INTS, false), primAlt(),
          List.of(dflt(conFalse()), litArm("1", conTrue())));
      resultReps = LIFTED;
    }
    Bind entryBind = new Bind(new Binder(entryId, resultReps, true),
        new Closure("reentrant", "none", List.of(),
            List.of(new Binder(x, lanes, false), new Binder(y, lanes, false)),
            body, resultReps, false));
    // A passthrough caller roots the worker: acyclic leaves need an
    // external caller, and every leg drives the caller so the worker
    // (not the eager fallback) answers.
    Bind callerBind = new Bind(new Binder(callerId, resultReps, true),
        new Closure("reentrant", "none", List.of(),
            List.of(new Binder(x, lanes, false), new Binder(y, lanes, false)),
            new App(entryId, List.of(new VarArg(x), new VarArg(y))), resultReps, false));
    return new Doc("u", module, List.of(),
        List.of(new BindGroup(false, List.of(entryBind, callerBind))),
        liveBinder ? Map.of() : boolCtors(), liveBinder ? Map.of() : boolTycons(), Map.of(),
        new Interface("aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", Map.of()));
  }

  static Doc threeArmDoc(String module) {
    Ident n = lid("n#");
    Ident d = lid("d#");
    Ident t = lid("t");
    Ident g = lid("g");
    Ident nd = lid("nd");
    Ident goId = gid("u", module, "go_3arm");
    Ident entryId = gid("u", module, "entry_3arm");
    // Three-arm comparison: the legacy dispatch stays. A comparison only
    // yields 0/1, so the default arm is unreachable; the shape is a
    // single test, and the oracle matches that rather than a loop.
    Expr tail = single(op2("+#", new VarArg(d), new LitArg(intLit("1"))), nd,
        new App(goId, List.of(new VarArg(n), new VarArg(nd))));
    Expr gt = new CaseE(op2(">#", new VarArg(t), new VarArg(n)),
        new Binder(g, INTS, false), primAlt(),
        List.of(dflt(tail), litArm("1", conTrue()), litArm("0", conFalse())));
    Expr body = single(op2("*#", new VarArg(d), new VarArg(d)), t, gt);
    Bind goBind = new Bind(new Binder(goId, List.of(Rep.INT, Rep.INT), true),
        new Closure("reentrant", "none", List.of(), List.of(wordBinder(n), wordBinder(d)),
            body, LIFTED, false));
    Bind entryBind = new Bind(new Binder(entryId, LIFTED, true),
        new Closure("reentrant", "none", List.of(), List.of(wordBinder(n)),
            new App(goId, List.of(new VarArg(n), new LitArg(intLit("2")))), LIFTED, false));
    return new Doc("u", module, List.of(),
        List.of(new BindGroup(true, List.of(goBind, entryBind))),
        boolCtors(), boolTycons(), Map.of(),
        new Interface("aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", Map.of()));
  }

  /** Java oracle for the single three-arm test (2 = True, 1 = False). */
  static int ref3ArmSingle(long n, long d) {
    return d * d > n ? 2 : 1;
  }

  /**
   * Cyclic counting loop over one comparison lane. The fused case sits
   * in tail position with a dead binder; the loop runs N iterations so
   * the worker (not the eager fallback) answers every leg.
   */
  static Doc countLoopDoc(String module, String tag, String op, List<Rep> lanes, int count) {
    Ident x = lid("x");
    Ident y = lid("y");
    Ident i = lid("i");
    Ident acc = lid("acc");
    Ident c = lid("c");
    Ident g = lid("g");
    Ident a = lid("a");
    Ident ni = lid("ni");
    Ident goId = gid("u", module, "go_" + tag);
    Ident entryId = gid("u", module, "entry_" + tag);
    List<Binder> formals = List.of(new Binder(x, lanes, false), new Binder(y, lanes, false),
        wordBinder(i), wordBinder(acc));
    Expr tArm = single(op2("+#", new VarArg(acc), new LitArg(intLit("1"))), a,
        single(op2("-#", new VarArg(i), new LitArg(intLit("1"))), ni,
            new App(goId,
                List.of(new VarArg(x), new VarArg(y), new VarArg(ni), new VarArg(a)))));
    Expr fArm = single(op2("-#", new VarArg(i), new LitArg(intLit("1"))), ni,
        new App(goId, List.of(new VarArg(x), new VarArg(y), new VarArg(ni), new VarArg(acc))));
    Expr inner = new CaseE(new OpE(primop(op), List.of(new VarArg(x), new VarArg(y)), INTS, null),
        new Binder(g, INTS, false), primAlt(), List.of(dflt(fArm), litArm("1", tArm)));
    Expr body = new CaseE(op2(">#", new VarArg(i), new LitArg(intLit("0"))),
        new Binder(c, INTS, false), primAlt(),
        List.of(dflt(new App(acc, List.of())), litArm("1", inner)));
    Bind goBind = new Bind(new Binder(goId,
        List.of(lanes.get(0), lanes.get(0), Rep.INT, Rep.INT), true),
        new Closure("reentrant", "none", List.of(), formals, body, INTS, false));
    Bind entryBind = new Bind(new Binder(entryId, INTS, true),
        new Closure("reentrant", "none", List.of(),
            List.of(new Binder(x, lanes, false), new Binder(y, lanes, false)),
            new App(goId, List.of(new VarArg(x), new VarArg(y), new LitArg(intLit(Integer.toString(count))),
                new LitArg(intLit("0")))),
            INTS, false));
    return new Doc("u", module, List.of(),
        List.of(new BindGroup(true, List.of(goBind, entryBind))), Map.of(), Map.of(), Map.of(),
        new Interface("aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", Map.of()));
  }

  /** Compile one doc plus the sentinel provider; Loader-check every class. */
  static final class Compiled {
    final Map<String, byte[]> files = new LinkedHashMap<>();
    final Map<String, Doc> program = new LinkedHashMap<>();
    final Map<String, Map<String, JvmDirectWorkerLowering.Verdict>> verdicts =
        new LinkedHashMap<>();
  }

  static Compiled compileAll(Map<String, Doc> docs) throws Exception {
    Compiled out = new Compiled();
    out.program.putAll(docs);
    out.program.put("GHC.Internal.Real", stubDoc());
    for (Map.Entry<String, Doc> en : out.program.entrySet()) {
      Doc doc = en.getValue();
      JstgVerify.verify(doc);
      OptCtx ctx = new OptCtx(true, 4);
      Doc post = JstgOpt.run(doc, "default", ctx);
      JstgVerify.verify(post);
      Admission admission = new Admission(out.program);
      Map<String, Admission.Verdict> av = new LinkedHashMap<>();
      for (Item item : post.bindings()) {
        if (item instanceof BindGroup bg) {
          for (Bind b : bg.binds()) {
            Admission.Verdict v = admission.admitBind(post, b);
            if (v.refusal() != null) {
              throw new IllegalStateException(
                  "admission refused " + b.binder().id() + ": " + v.refusal());
            }
            av.put(v.id().key(), v);
          }
        }
      }
      Map<String, JvmDirectWorkerLowering.Verdict> jv = new LinkedHashMap<>();
      {
        Map<String, Closure> fns = new LinkedHashMap<>();
        for (Item item : post.bindings()) {
          if (item instanceof BindGroup bg) {
            for (Bind b : bg.binds()) {
              if (b.rhs() instanceof Closure cl) {
                fns.put(b.binder().id().key(), cl);
              }
            }
          }
        }
        Map<String, PureWorkerLowering.Verdict> pv =
            PureWorkerLowering.analyze(fns, fns, k -> {
              Constructor c = post.constructors().get(k);
              return c == null ? null : c.fieldReps();
            }, k -> false, Set.of(), "loop-branch-fold");
        Set<String> called = PureWorkerLowering.calledKeys(fns, fns);
        jv.putAll(JvmDirectWorkerLowering.analyze(fns, fns,
            k -> {
              Constructor c = post.constructors().get(k);
              return c == null ? null : c.fieldReps();
            },
            k -> false, k -> false, k -> false, pv, called, Map.of(), "loop-branch-fold")
            .verdicts());
      }
      out.verdicts.put(en.getKey(), jv);
      Codegen cg = new Codegen(admission, post, av);
      byte[] bytes = cg.compile();
      Loader.check(cg.className, cg.className, bytes);
      out.files.put(cg.className + ".class", bytes);
      out.files.put(cg.className + ".link.json",
          cg.manifest(new ArrayList<>(av.values())).getBytes(StandardCharsets.UTF_8));
    }
    return out;
  }

  /** Run an entry; returns the lifted result tag (1-based) or throws. */
  static long runTag(Map<String, byte[]> files, String module, String entry, long[] words)
      throws Exception {
    return runTag(files, module, entry, words, "int");
  }

  static long runTag(Map<String, byte[]> files, String module, String entry, long[] words,
      String argRep) throws Exception {
    Info info = new Linker(files).link(module, entry, words.length,
        java.util.Collections.nCopies(words.length, argRep), List.of("lifted"));
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
    f.fuel = 1L << 55;
    if (!f.reserve(4, 64)) {
      throw new IllegalStateException("reserve: " + f.faultMessage());
    }
    for (int i = 0; i < words.length; i++) {
      f.w[i] = words[i];
    }
    f.pushInfo(Stop.frame(0, 1));
    f.next = info;
    int status = Dispatcher.run(f);
    int spins = 0;
    while (status == Abi.YIELD && spins < 100000) {
      status = Dispatcher.run(f);
      spins++;
    }
    if (status != Abi.DONE) {
      throw new IllegalStateException("status=" + status + " fault=" + f.faultMessage());
    }
    Object o = f.r[0];
    if (!(o instanceof Con c)) {
      throw new IllegalStateException("not a Con: " + o);
    }
    return c.tag();
  }

  /** Run an entry returning an unboxed word. */
  static long runWord(Map<String, byte[]> files, String module, String entry, long[] words)
      throws Exception {
    return runWord(files, module, entry, words, "int");
  }

  static long runWord(Map<String, byte[]> files, String module, String entry, long[] words,
      String argRep) throws Exception {
    Info info = new Linker(files).link(module, entry, words.length,
        java.util.Collections.nCopies(words.length, argRep), List.of("int"));
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
    f.fuel = 1L << 55;
    if (!f.reserve(4, 64)) {
      throw new IllegalStateException("reserve: " + f.faultMessage());
    }
    for (int i = 0; i < words.length; i++) {
      f.w[i] = words[i];
    }
    f.pushInfo(Stop.frame(1, 0));
    f.next = info;
    int status = Dispatcher.run(f);
    int spins = 0;
    while (status == Abi.YIELD && spins < 100000) {
      status = Dispatcher.run(f);
      spins++;
    }
    if (status != Abi.DONE) {
      throw new IllegalStateException("status=" + status + " fault=" + f.faultMessage());
    }
    return f.w[0];
  }

  /** Java oracle for the trial-division loop shape (2 = True, 1 = False). */
  static int refDivLoop(long n, long d0) {
    long d = d0;
    while (true) {
      if (d * d > n) {
        return 2;
      }
      if (n % d == 0) {
        return 1;
      }
      d++;
      if (d - d0 > (1L << 40)) {
        throw new IllegalStateException("oracle runaway n=" + n + " d0=" + d0);
      }
    }
  }

  /** Java oracle for the quotient-zero loop shape (2 = True, 1 = False). */
  static int refQuotLoop(long n, long d0) {
    long d = d0;
    while (true) {
      if (d * d > n) {
        return 2;
      }
      if (n / d == 0) {
        return 1;
      }
      d++;
      if (d - d0 > (1L << 40)) {
        throw new IllegalStateException("oracle runaway n=" + n + " d0=" + d0);
      }
    }
  }

  /** The $jvmDirect worker method of a compiled class. */
  static MethodModel workerMethod(byte[] classBytes) {
    List<MethodModel> out = workerMethods(classBytes);
    if (out.size() != 1) {
      throw new IllegalStateException("want 1 worker, got " + out.size());
    }
    return out.get(0);
  }

  /** Every $jvmDirect worker method of a compiled class. */
  static List<MethodModel> workerMethods(byte[] classBytes) {
    ClassModel cm = ClassFile.of().parse(classBytes);
    List<MethodModel> out = new ArrayList<>();
    for (MethodModel m : cm.methods()) {
      if (m.methodName().stringValue().contains("$jvmDirect")) {
        out.add(m);
      }
    }
    return out;
  }

  /** Every $pureRec worker method of a compiled class. */
  static List<MethodModel> pureRecMethods(byte[] classBytes) {
    ClassModel cm = ClassFile.of().parse(classBytes);
    List<MethodModel> out = new ArrayList<>();
    for (MethodModel m : cm.methods()) {
      if (m.methodName().stringValue().contains("$pureRec")) {
        out.add(m);
      }
    }
    return out;
  }

  static List<Opcode> opcodes(MethodModel m) {
    Optional<CodeModel> code = m.code();
    if (code.isEmpty()) {
      return List.of();
    }
    List<Opcode> ops = new ArrayList<>();
    for (CodeElement el : code.get().elementList()) {
      if (el instanceof java.lang.classfile.Instruction ins) {
        ops.add(ins.opcode());
      }
    }
    return ops;
  }

  static boolean isConst0(Opcode op) {
    return op == Opcode.LCONST_0 || op == Opcode.ICONST_0;
  }

  static boolean isConst1(Opcode op) {
    return op == Opcode.LCONST_1 || op == Opcode.ICONST_1;
  }

  /**
   * True when the method materializes a boolean through a
   * compare/branch/const/goto/const quintuple (the legacy compare-then-case
   * dispatch and the live-binder fused path share it). A fused dead case
   * whose arms are constants also places const/goto/const adjacently, but
   * its first const follows the arm-transfer GOTO rather than the
   * comparison branch, so only triples directly behind a conditional
   * branch count.
   */
  static boolean hasBoolMaterialization(MethodModel m) {
    List<Opcode> ops = opcodes(m);
    for (int i = 1; i + 2 < ops.size(); i++) {
      if (isCondBranch(ops.get(i - 1))
          && (isConst0(ops.get(i)) || isConst1(ops.get(i)))
          && ops.get(i + 1) == Opcode.GOTO
          && (isConst0(ops.get(i + 2)) || isConst1(ops.get(i + 2)))
          && !ops.get(i).equals(ops.get(i + 2))) {
        return true;
      }
    }
    return false;
  }

  static boolean isCondBranch(Opcode op) {
    return switch (op) {
      case IFEQ, IFNE, IFLT, IFLE, IFGT, IFGE -> true;
      default -> false;
    };
  }

  static int codeSize(MethodModel m) {
    return opcodes(m).size();
  }

  static void positiveDivLoop(Compiled c) throws Exception {
    Map<String, byte[]> files = c.files;
    long[] inputs = {2, 3, 4, 5, 17, 25, 97, 100, 1009, 17389, 99991, 0, 1, -1, -5,
        -100, Long.MIN_VALUE, Long.MIN_VALUE + 1};
    for (long n : inputs) {
      long got = runTag(files, "Mdiv", "entry_g", new long[] {n});
      int want = refDivLoop(n, 2);
      checkPositive("divLoop entry n=" + n, got == want, "got=" + got + " want=" + want);
    }
    long[][] direct = {{17389, 2}, {17389, -1}, {17389, 1}, {17389, 3}, {100, 7}, {97, 2},
        {-100, 2}, {-100, -1}, {Long.MIN_VALUE, 2}, {Long.MIN_VALUE, -1}, {Long.MIN_VALUE, 3},
        {7, 2}, {8, 2}, {9, 3}};
    for (long[] nd : direct) {
      long got = runTag(files, "Mdiv", "go_g", nd);
      int want = refDivLoop(nd[0], nd[1]);
      checkPositive("divLoop go n=" + nd[0] + " d=" + nd[1], got == want,
          "got=" + got + " want=" + want);
    }
  }

  static void positiveZeroDivisor(Compiled c) throws Exception {
    // A zero divisor must abort the worker and run the eager zero arm
    // (the stub answers True); it must never compute or hang.
    Info info =
        new Linker(c.files).link("Mdiv", "go_g", 2, List.of("int", "int"), List.of("lifted"));
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
    f.fuel = 1L << 55;
    if (!f.reserve(4, 64)) {
      throw new IllegalStateException("reserve: " + f.faultMessage());
    }
    f.w[0] = 17389;
    f.w[1] = 0;
    f.pushInfo(Stop.frame(0, 1));
    f.next = info;
    int status = Dispatcher.run(f);
    int spins = 0;
    while (status == Abi.YIELD && spins < 100000) {
      status = Dispatcher.run(f);
      spins++;
    }
    boolean done = status == Abi.DONE;
    long tag = -1;
    if (done && f.r[0] instanceof Con con) {
      tag = con.tag();
    }
    checkPositive("zeroDivisor aborts to eager zero arm",
        done && tag == 2 && f.jvmDirectAborts >= 1 && f.jvmDirectEnters >= 1,
        "status=" + status + " tag=" + tag + " aborts=" + f.jvmDirectAborts + " enters="
            + f.jvmDirectEnters + " fault=" + f.faultMessage());
  }

  static void positiveQuotLoop(Compiled c) throws Exception {
    long[][] inputs = {{100, 2}, {17, 3}, {25, 5}, {7, 2}, {8, 3}, {-7, 2}, {-7, -3},
        {Long.MIN_VALUE, 2}, {Long.MIN_VALUE, -1}, {Long.MIN_VALUE, 1}, {Long.MIN_VALUE, -3},
        {1, 2}, {0, 2}, {-1, 2}};
    for (long[] nd : inputs) {
      long got = runTag(c.files, "Mq", "entry_q", new long[] {nd[0]});
      int want = refQuotLoop(nd[0], 2);
      checkPositive("quotLoop entry n=" + nd[0], got == want, "got=" + got + " want=" + want);
    }
    for (long[] nd : inputs) {
      if (nd[1] == 0) {
        continue;
      }
      long got = runTag(c.files, "Mq", "go_q", nd);
      int want = refQuotLoop(nd[0], nd[1]);
      checkPositive("quotLoop go n=" + nd[0] + " d=" + nd[1], got == want,
          "got=" + got + " want=" + want);
    }
  }

  static void positiveLanes(Compiled c) throws Exception {
    // Each lane loop counts true outcomes over 50 iterations. The fused
    // case sits in value position (the middle case scrutinizes it), which
    // keeps every lane on the $jvmDirect worker: a plain word-only tail
    // loop stays on the proven $pureRec worker (see negativePureRecStays).
    long[][] pairs = {{0, 0}, {5, 5}, {5, 6}, {-1, 0}, {0, -1}, {Long.MIN_VALUE, 0},
        {Long.MAX_VALUE, Long.MIN_VALUE}, {Long.MIN_VALUE, Long.MIN_VALUE},
        {Long.MAX_VALUE, Long.MAX_VALUE}, {-5, -5}, {-5, -6}};
    for (long[] p : pairs) {
      checkPositive("lane ==# " + p[0] + "," + p[1],
          runWord(c.files, laneMod("eq"), "entry_eq", p) == (p[0] == p[1] ? 50 : 0), "eq");
      checkPositive("lane /=# " + p[0] + "," + p[1],
          runWord(c.files, laneMod("ne"), "entry_ne", p) == (p[0] != p[1] ? 50 : 0), "ne");
      checkPositive("lane <# " + p[0] + "," + p[1],
          runWord(c.files, laneMod("lt"), "entry_lt", p) == (p[0] < p[1] ? 50 : 0), "lt");
      checkPositive("lane ># " + p[0] + "," + p[1],
          runWord(c.files, laneMod("gt"), "entry_gt", p) == (p[0] > p[1] ? 50 : 0), "gt");
    }
    long[][] upairs = {{1, -1}, {-1, 1}, {-1, -1}, {0, -1}, {-2, -1},
        {Long.MIN_VALUE, Long.MAX_VALUE}, {5, 6}};
    for (long[] p : upairs) {
      long wantUlt = Long.compareUnsigned(p[0], p[1]) < 0 ? 50 : 0;
      checkPositive("lane ltWord# " + p[0] + "," + p[1],
          runWord(c.files, laneMod("ult"), "entry_ult", p, "word") == wantUlt, "ult");
      long wantUgt = Long.compareUnsigned(p[0], p[1]) > 0 ? 50 : 0;
      checkPositive("lane gtWord# " + p[0] + "," + p[1],
          runWord(c.files, laneMod("ugt"), "entry_ugt", p, "word") == wantUgt, "ugt");
    }
    for (long[] p : pairs) {
      checkPositive("lane gtInt64# " + p[0] + "," + p[1],
          runWord(c.files, laneMod("gt64"), "entry_gt64", p, "int64")
              == (p[0] > p[1] ? 50 : 0),
          "gt64");
    }
    long[][] cpairs = {{65, 66}, {66, 65}, {90, 90}, {0, 127}, {48, 57}};
    for (long[] p : cpairs) {
      checkPositive("lane ltChar# " + p[0] + "," + p[1],
          runWord(c.files, laneMod("ltChar"), "entry_ltChar", p, "word")
              == (p[0] < p[1] ? 50 : 0),
          "ltChar");
    }
    // Every lane loop reaches exactly one worker with no boolean
    // materialization: the fused value case branches directly.
    int laneWorkers = 0;
    for (String mod : LANE_MODS) {
      laneWorkers += workerMethods(classBytes(c, mod)).size();
    }
    check("REGRESSION lane workers exist", laneWorkers >= LANE_TAGS.length,
        "workers=" + laneWorkers);
    for (int i = 0; i < LANE_TAGS.length; i++) {
      check("REGRESSION lane " + LANE_TAGS[i] + " fused",
          !hasBoolMaterialization(workerMethod(classBytes(c, LANE_MODS[i]))),
          "legacy dispatch in lane worker");
    }
    boolean laneAdmits = true;
    for (int i = 0; i < LANE_TAGS.length; i++) {
      Map<String, JvmDirectWorkerLowering.Verdict> laneVerdicts =
          c.verdicts.get(LANE_MODS[i]);
      boolean found = false;
      String quoted = "\"go_" + LANE_TAGS[i] + "\"";
      for (Map.Entry<String, JvmDirectWorkerLowering.Verdict> en : laneVerdicts.entrySet()) {
        if (en.getKey().contains(quoted)) {
          found = true;
          laneAdmits &= en.getValue().jvmDirect();
        }
      }
      laneAdmits &= found;
    }
    check("REGRESSION lane comparisons admit", laneAdmits, "lanes=" + LANE_TAGS.length);
  }

  static void positiveLiveBinder(Compiled c) throws Exception {
    // Tail-position fusion with a live binder: the true arm re-boxes g,
    // so the loop computes the same trial-division booleans as Mdiv while
    // keeping the fused comparison's binder live.
    long[] inputs = {2, 3, 4, 5, 17, 25, 97, 100, 1009, 17389, 99991, 0, 1, -1, -5,
        -100, Long.MIN_VALUE, Long.MIN_VALUE + 1};
    for (long n : inputs) {
      long got = runTag(c.files, "MliveT", "entry_live", new long[] {n});
      int want = refDivLoop(n, 2);
      checkPositive("liveBinder tail cmp n=" + n, got == want, "got=" + got + " want=" + want);
    }
    long[][] direct = {{17389, 2}, {17389, 1}, {17389, 3}, {100, 7}, {97, 2},
        {-100, 2}, {Long.MIN_VALUE, 2}, {7, 2}, {8, 2}, {9, 3}};
    for (long[] nd : direct) {
      long got = runTag(c.files, "MliveT", "go_live", nd);
      int want = refDivLoop(nd[0], nd[1]);
      checkPositive("liveBinder tail direct n=" + nd[0] + " d=" + nd[1], got == want,
          "got=" + got + " want=" + want);
    }
    check("REGRESSION live binder worker exists",
        workerMethods(classBytes(c, "MliveT")).size() >= 1, "liveT");
    // The live binder materializes the boolean on the fused path.
    check("REGRESSION live binder materializes",
        hasBoolMaterialization(workerMethod(classBytes(c, "MliveT"))),
        "no materialization on the fused live path");
  }

  static void positiveValuePos(Compiled c) throws Exception {
    // Value-position fusion: the fused case feeds an outer arithmetic case.
    long[][] pairs = {{0, 0}, {7, 7}, {7, 8}, {-3, -3}, {Long.MIN_VALUE, Long.MIN_VALUE},
        {Long.MIN_VALUE, 0}, {Long.MAX_VALUE, Long.MAX_VALUE}};
    for (long[] p : pairs) {
      long got = runWord(c.files, "MvalPos", "entry_vpos", p);
      long want = p[0] == p[1] ? 50 : 0;
      checkPositive("valuePos cmp " + p[0] + "," + p[1], got == want, "got=" + got);
    }
    check("REGRESSION value position worker exists",
        workerMethods(classBytes(c, "MvalPos")).size() >= 1, "valPos");
    // Live binder in value position: true adds 101, false adds 200.
    for (long[] p : pairs) {
      long got = runWord(c.files, "MliveV", "entry_livev", p);
      long want = p[0] == p[1] ? 50 * 101 : 50 * 200;
      checkPositive("liveBinder value cmp " + p[0] + "," + p[1], got == want, "got=" + got);
    }
    check("REGRESSION live value worker exists",
        workerMethods(classBytes(c, "MliveV")).size() >= 1, "liveV");
    check("REGRESSION live value materializes",
        hasBoolMaterialization(workerMethod(classBytes(c, "MliveV"))),
        "no materialization on the fused live path");
    // Live binder over an unsigned lane: the same 101/200 split with
    // unsigned holds, pinning the UCMP materialization mapping.
    long[][] upairs = {{1, 2}, {2, 1}, {0, 0}, {-1, 0}, {0, -1}, {-1, -2}, {5, 6},
        {Long.MIN_VALUE, Long.MAX_VALUE}};
    for (long[] p : upairs) {
      long got = runWord(c.files, "MliveVUlt", "entry_livevult", p, "word");
      long want = Long.compareUnsigned(p[0], p[1]) < 0 ? 50 * 101 : 50 * 200;
      checkPositive("liveBinder value ult " + p[0] + "," + p[1], got == want, "got=" + got);
    }
    check("REGRESSION live ult value worker exists",
        workerMethods(classBytes(c, "MliveVUlt")).size() >= 1, "liveVUlt");
    check("REGRESSION live ult value materializes",
        hasBoolMaterialization(workerMethod(classBytes(c, "MliveVUlt"))),
        "no materialization on the fused unsigned live path");
  }

  static void positiveIntGuard(Compiled c) throws Exception {
    long[] inputs = {2, 3, 4, 17, 25, 100, 17389, 0, 1, -5, Long.MIN_VALUE};
    for (long n : inputs) {
      long got = runWord(c.files, "Mint", "entry_i", new long[] {n});
      int want = refDivLoop(n, 2);
      long wantWord = want == 2 ? 1 : 0;
      checkPositive("intGuard entry n=" + n, got == wantWord, "got=" + got);
    }
  }

  static void negativeThreeArm(Compiled c) throws Exception {
    // A three-arm comparison keeps the legacy dispatch and stays exact.
    MethodModel w = workerMethod(classBytes(c, "M3arm"));
    checkNegative("threeArm keeps legacy dispatch", hasBoolMaterialization(w),
        "fused a 3-arm case");
    long[] inputs = {2, 3, 4, 5, 9, 16, 17, 25, 100, 1000};
    for (long n : inputs) {
      long got = runTag(c.files, "M3arm", "entry_3arm", new long[] {n});
      int want = ref3ArmSingle(n, 2);
      checkNegative("threeArm exact n=" + n, got == want, "got=" + got);
    }
    long[][] direct = {{100, 2}, {100, 3}, {25, 2}, {26, 2}, {26, 5}, {26, 6}};
    for (long[] nd : direct) {
      long got = runTag(c.files, "M3arm", "go_3arm", nd);
      int want = ref3ArmSingle(nd[0], nd[1]);
      checkNegative("threeArm direct n=" + nd[0] + " d=" + nd[1], got == want, "got=" + got);
    }
  }

  static void negativeValueGuard(Compiled c) throws Exception {
    // A value zero arm is not a bottom: the guard dispatch stays.
    long[] inputs = {2, 3, 4, 17, 25, 100, 17389};
    for (long n : inputs) {
      long got = runTag(c.files, "Mval", "entry_v", new long[] {n});
      int want = refDivLoop(n, 2);
      checkNegative("valueGuard entry n=" + n, got == want, "got=" + got + " want=" + want);
    }
    // d=0 takes the value arm inline (False), with no abort.
    long got0 = runTag(c.files, "Mval", "go_v", new long[] {17389, 0});
    checkNegative("valueGuard d0 returns arm", got0 == 1, "got=" + got0);
  }

  static void negativeWrongKey(Compiled c) throws Exception {
    // A division on an unguarded key keeps its own zero check.
    long[] inputs = {2, 3, 4, 17, 25, 100, 17389};
    for (long n : inputs) {
      long got = runTag(c.files, "Mwrong", "entry_w", new long[] {n});
      int want = refDivLoop(n, 2);
      checkNegative("wrongKey entry n=" + n, got == want, "got=" + got + " want=" + want);
    }
  }

  static void negativePureRecStays(Compiled c) throws Exception {
    // A plain word-only tail loop is $pureRec-admitted, so precedence keeps
    // it on the proven $pureRec worker: no $jvmDirect worker is emitted,
    // and every leg still evaluates exactly.
    long[][] pairs = {{0, 0}, {5, 5}, {5, 6}, {-1, 0}, {0, -1}, {Long.MIN_VALUE, 0},
        {Long.MAX_VALUE, Long.MIN_VALUE}, {Long.MIN_VALUE, Long.MIN_VALUE},
        {Long.MAX_VALUE, Long.MAX_VALUE}, {-5, -5}, {-5, -6}};
    for (long[] p : pairs) {
      long got = runWord(c.files, "Mpure", "entry_pure", p);
      long want = p[0] == p[1] ? 50 : 0;
      checkNegative("pureRecStays exact " + p[0] + "," + p[1], got == want, "got=" + got);
    }
    byte[] bytes = classBytes(c, "Mpure");
    checkNegative("pureRecStays keeps no jvmDirect worker", workerMethods(bytes).isEmpty(),
        "unexpected $jvmDirect worker");
    checkNegative("pureRecStays keeps pureRec worker", !pureRecMethods(bytes).isEmpty(),
        "no $pureRec worker");
  }

  static void regressionLegs(Compiled c) throws Exception {
    MethodModel absorbed = workerMethod(classBytes(c, "Mdiv"));
    MethodModel valueGuard = workerMethod(classBytes(c, "Mval"));
    MethodModel wrongKey = workerMethod(classBytes(c, "Mwrong"));
    check("REGRESSION fused compare drops materialization",
        !hasBoolMaterialization(absorbed), "legacy dispatch in absorbed worker");
    check("REGRESSION guard absorbed shrinks worker",
        codeSize(absorbed) < codeSize(valueGuard)
            && codeSize(absorbed) < codeSize(wrongKey),
        "absorbed=" + codeSize(absorbed) + " valueGuard=" + codeSize(valueGuard)
            + " wrongKey=" + codeSize(wrongKey));
    Map<String, JvmDirectWorkerLowering.Verdict> intVerdicts = c.verdicts.get("Mint");
    boolean intAdmits = false;
    for (Map.Entry<String, JvmDirectWorkerLowering.Verdict> en : intVerdicts.entrySet()) {
      if (en.getKey().contains("\"go_i\"")) {
        intAdmits = en.getValue().jvmDirect();
      }
    }
    check("REGRESSION int lane guard loop admits", intAdmits, "verdicts=" + intVerdicts);
    int laneWorkers = 0;
    boolean laneAdmits = true;
    for (int i = 0; i < LANE_TAGS.length; i++) {
      laneWorkers += workerMethods(classBytes(c, LANE_MODS[i])).size();
      Map<String, JvmDirectWorkerLowering.Verdict> laneVerdicts =
          c.verdicts.get(LANE_MODS[i]);
      boolean found = false;
      String quoted = "\"go_" + LANE_TAGS[i] + "\"";
      for (Map.Entry<String, JvmDirectWorkerLowering.Verdict> en : laneVerdicts.entrySet()) {
        if (en.getKey().contains(quoted)) {
          found = true;
          laneAdmits &= en.getValue().jvmDirect();
        }
      }
      laneAdmits &= found;
    }
    check("REGRESSION lane comparison workers exist", laneWorkers >= LANE_TAGS.length,
        "laneWorkers=" + laneWorkers);
    check("REGRESSION lane comparisons admit", laneAdmits, "lanes=" + LANE_TAGS.length);
    int liveWorkers = workerMethods(classBytes(c, "MliveT")).size();
    check("REGRESSION live binder worker exists", liveWorkers >= 1,
        "liveWorkers=" + liveWorkers);
  }

  static byte[] classBytes(Compiled c, String module) {
    String prefix = "hs/u/" + module;
    for (Map.Entry<String, byte[]> en : c.files.entrySet()) {
      if (en.getKey().equals(prefix + ".class")) {
        return en.getValue();
      }
    }
    throw new IllegalStateException("no class for " + module);
  }

  /**
   * One counting loop per comparison lane, each in its own module. A
   * shared rec group spanning several loops admits but never reaches a
   * worker, so the lanes stay in singleton loop modules exactly like
   * every other leg.
   */
  static final String[] LANE_TAGS = {"eq", "ne", "lt", "gt", "ult", "ugt", "gt64", "ltChar"};
  static final String[] LANE_PRIMS =
      {"==#", "/=#", "<#", ">#", "ltWord#", "gtWord#", "gtInt64#", "ltChar#"};
  static final String[] LANE_MODS = {"MlaneEq", "MlaneNe", "MlaneLt", "MlaneGt", "MlaneUlt",
      "MlaneUgt", "MlaneGt64", "MlaneLtChar"};
  static final List<List<Rep>> LANE_REPS =
      List.of(INTS, INTS, INTS, INTS, WORDS, WORDS, INT64S, WORDS);

  static String laneMod(String tag) {
    for (int i = 0; i < LANE_TAGS.length; i++) {
      if (LANE_TAGS[i].equals(tag)) {
        return LANE_MODS[i];
      }
    }
    throw new IllegalStateException("no lane " + tag);
  }

  public static void main(String[] args) throws Exception {
    Map<String, Doc> docs = new LinkedHashMap<>();
    LoopShape guard = new LoopShape("Mdiv", "g", false, new App(DZ_MOD_ID, List.of()), true,
        "remInt#", false, false);
    docs.put("Mdiv", loopDoc("Mdiv", guard));
    LoopShape valueGuard =
        new LoopShape("Mval", "v", false, conFalse(), true, "remInt#", false, false);
    docs.put("Mval", loopDoc("Mval", valueGuard));
    LoopShape wrongKey = new LoopShape("Mwrong", "w", true, new App(DZ_MOD_ID, List.of()),
        false, "remInt#", false, false);
    docs.put("Mwrong", loopDoc("Mwrong", wrongKey));
    LoopShape quot = new LoopShape("Mq", "q", false, new App(DZ_MOD_ID, List.of()), true,
        "quotInt#", false, false);
    docs.put("Mq", loopDoc("Mq", quot));
    LoopShape intGuard = new LoopShape("Mint", "i", false, new App(DZ_MOD_ID, List.of()),
        true, "remInt#", true, false);
    docs.put("Mint", loopDoc("Mint", intGuard));
    docs.put("M3arm", threeArmDoc("M3arm"));
    for (int i = 0; i < LANE_TAGS.length; i++) {
      docs.put(LANE_MODS[i], valueLoopDoc(LANE_MODS[i], LANE_TAGS[i], false, 50,
          LANE_PRIMS[i], LANE_REPS.get(i)));
    }
    LoopShape liveTail = new LoopShape("MliveT", "live", false,
        new App(DZ_MOD_ID, List.of()), true, "remInt#", false, true);
    docs.put("MliveT", loopDoc("MliveT", liveTail));
    docs.put("MvalPos", valueLoopDoc("MvalPos", "vpos", false, 50, "==#", INTS));
    docs.put("MliveV", valueLoopDoc("MliveV", "livev", true, 50, "==#", INTS));
    docs.put("MliveVUlt", valueLoopDoc("MliveVUlt", "livevult", true, 50, "ltWord#", WORDS));
    docs.put("Mpure", countLoopDoc("Mpure", "pure", "==#", INTS, 50));
    Compiled c = compileAll(docs);

    positiveDivLoop(c);
    positiveZeroDivisor(c);
    positiveQuotLoop(c);
    positiveLanes(c);
    positiveLiveBinder(c);
    positiveValuePos(c);
    positiveIntGuard(c);
    negativeThreeArm(c);
    negativeValueGuard(c);
    negativeWrongKey(c);
    negativePureRecStays(c);
    regressionLegs(c);

    if (!FAILURES.isEmpty()) {
      throw new IllegalStateException("REGRESSION-FAIL " + FAILURES);
    }
    System.out.println("REGRESSION-OK loop-branch folds exact across lanes and edges");
  }
}
