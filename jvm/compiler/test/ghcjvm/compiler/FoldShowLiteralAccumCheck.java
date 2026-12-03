// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.compiler.Jstg.Alt;
import ghcjvm.compiler.Jstg.AltType;
import ghcjvm.compiler.Jstg.App;
import ghcjvm.compiler.Jstg.Arg;
import ghcjvm.compiler.Jstg.Bind;
import ghcjvm.compiler.Jstg.Binder;
import ghcjvm.compiler.Jstg.CaseE;
import ghcjvm.compiler.Jstg.Closure;
import ghcjvm.compiler.Jstg.ConE;
import ghcjvm.compiler.Jstg.ConRhs;
import ghcjvm.compiler.Jstg.Constructor;
import ghcjvm.compiler.Jstg.Expr;
import ghcjvm.compiler.Jstg.Ident;
import ghcjvm.compiler.Jstg.LetE;
import ghcjvm.compiler.Jstg.Lit;
import ghcjvm.compiler.Jstg.LitArg;
import ghcjvm.compiler.Jstg.LitE;
import ghcjvm.compiler.Jstg.Op;
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.compiler.Jstg.TickE;
import ghcjvm.compiler.Jstg.VarArg;
import ghcjvm.rts.Abi;
import ghcjvm.rts.BigNatOps;
import ghcjvm.rts.Con;
import ghcjvm.rts.Info;
import ghcjvm.rts.RtsSwitchPoints;
import java.math.BigInteger;
import java.util.ArrayList;
import java.util.List;
import java.util.Map;
import java.util.Set;

/**
 * P0 fold/show check: atomic-literal accumulator seeds.
 *
 * <p>See Note [Atomic-literal accumulator] in FoldShowLowering. A
 * {@code foldl'}-over-{@code show} seed is very often a source-level
 * literal (digit sums from {@code 0}, lengths): GHC passes it atomically,
 * so the site carries a {@code LitArg} accumulator, and the legacy gate
 * refused the whole site. The fused loop must thread the literal itself
 * as the initial accumulator with its lane as the accumulator rep.
 *
 * <p>Legs (INV-QUAL-007 triad at the JSTG level):
 * <ul>
 *   <li>Regression: an {@code Int} literal seed fuses with the consumer
 *   inlined (4-formal {@code go}, no {@code f} application, per-byte
 *   {@code C#} synthesis kept). The pre-change gate required a
 *   {@code VarArg} seed, so every fusion assertion here fails on the old
 *   tree.</li>
 *   <li>Positive: the bound-variable seed still fuses exactly as before;
 *   a {@code double} literal seed also fuses (the lane threads through);
 *   and the byte walk the fused loop performs is value-exact (digit sums
 *   over zero, one, negatives, 64-bit edges, and multi-limb magnitudes
 *   agree with {@link BigInteger} rendering).</li>
 *   <li>Negative: an unbound variable seed, a void-rep seed, and a
 *   non-numeric (char) literal seed all refuse the rewrite with a pinned
 *   reason instead of miscompiling; a non-show producer still refuses
 *   with the legacy reason.</li>
 * </ul>
 */
public final class FoldShowLiteralAccumCheck {
  private FoldShowLiteralAccumCheck() {}

  private static int failures = 0;

  private static void check(String name, boolean cond) {
    if (!cond) {
      failures++;
      System.out.println("FAIL " + name);
    } else {
      System.out.println("ok " + name);
    }
  }

  public static void main(String[] args) {
    RtsSwitchPoints.resetForTests();
    literalSeedInlines();
    doubleSeedFuses();
    varSeedStillFuses();
    byteWalkValueParity();
    accumulatorRefusals();
    RtsSwitchPoints.resetForTests();
    if (failures != 0) {
      System.out.println("FoldShowLiteralAccumCheck FAILURES=" + failures);
      System.exit(1);
    }
    System.out.println("FoldShowLiteralAccumCheck ok");
  }

  // ------------------------------------------------------------ regression

  /** An Int literal seed fuses with the consumer inlined. */
  private static void literalSeedInlines() {
    FoldShowLowering.drainStats();
    FoldShowLowering.drainRefusal();
    LetE group = foldShowGroupLit(intLit("0"), boxedCharConsumer());
    LetE out = FoldShowLowering.rewriteLet(group, charCtors(), Set.of());
    check("literal-seed: fuses", out != group);
    check("literal-seed: one fuse", FoldShowLowering.drainStats().fusedLoops() == 1);
    check("literal-seed: no refusal", FoldShowLowering.drainRefusal().isEmpty());
    check("literal-seed: go drops f (4 formals)", goArity(out) == 4);
    check("literal-seed: no higher-order f call", !mentionsApp(out, "f"));
    check("literal-seed: per-byte C# box is a let", mentionsConRhs(out, "C#"));
    check("literal-seed: still scans show bytes",
        mentionsPrimop(out, "integerToStringBytes#")
            && mentionsPrimop(out, "indexWord8Array#"));
    check("literal-seed: slow leg kept", mentionsApp(out, "foldl'"));
  }

  // ------------------------------------------------------------ positive

  /** A double literal seed also fuses (the lane threads through). */
  private static void doubleSeedFuses() {
    FoldShowLowering.drainStats();
    FoldShowLowering.drainRefusal();
    Lit dbl = new Lit("double", null, null, "0x0p0", null, null, null, null);
    LetE group = foldShowGroupLit(dbl, doubleConsumer());
    LetE out = FoldShowLowering.rewriteLet(group, charCtors(), Set.of());
    check("double-seed: fuses", out != group);
    check("double-seed: one fuse", FoldShowLowering.drainStats().fusedLoops() == 1);
    check("double-seed: no refusal", FoldShowLowering.drainRefusal().isEmpty());
    check("double-seed: go drops f (4 formals)", goArity(out) == 4);
  }

  /** The legacy bound-variable seed fuses exactly as before. */
  private static void varSeedStillFuses() {
    FoldShowLowering.drainStats();
    FoldShowLowering.drainRefusal();
    LetE group = foldShowGroupVar(unboxedFieldConsumer());
    LetE out = FoldShowLowering.rewriteLet(group, charCtors(), Set.of());
    check("var-seed: fuses", out != group);
    check("var-seed: one fuse", FoldShowLowering.drainStats().fusedLoops() == 1);
    check("var-seed: no refusal", FoldShowLowering.drainRefusal().isEmpty());
    check("var-seed: go drops f (4 formals)", goArity(out) == 4);
    check("var-seed: no higher-order f call", !mentionsApp(out, "f"));
    check("var-seed: C# case kept", mentionsCon(out, "C#"));
  }

  /** The byte walk the fused loop performs renders every digit exactly. */
  private static void byteWalkValueParity() {
    BigInteger[] vec = {
      BigInteger.ZERO,
      BigInteger.ONE,
      BigInteger.valueOf(-1),
      BigInteger.valueOf(42),
      BigInteger.valueOf(-42000),
      BigInteger.valueOf(Long.MAX_VALUE),
      BigInteger.valueOf(Long.MIN_VALUE),
      BigInteger.TWO.pow(256).add(BigInteger.valueOf(12345)),
      BigInteger.TWO.pow(256).negate().subtract(BigInteger.valueOf(7)),
      BigInteger.TEN.pow(40).add(BigInteger.ONE),
    };
    for (BigInteger v : vec) {
      Object con = conInteger(v);
      String rendered = v.toString();
      long want = 0;
      for (byte x : rendered.getBytes()) {
        want += x & 0xFFL;
      }
      long folded = BigNatOps.foldShowBytes(con, 0L, (acc, b) -> acc + b);
      check("literal-seed: digit-sum " + v, folded == want);
    }
  }

  // ------------------------------------------------------------ negative

  /** Bad accumulators refuse fail-closed with pinned reasons. */
  private static void accumulatorRefusals() {
    // Unbound variable seed.
    {
      FoldShowLowering.drainStats();
      FoldShowLowering.drainRefusal();
      LetE group = foldShowGroupUnboundVar();
      LetE out = FoldShowLowering.rewriteLet(group, charCtors(), Set.of());
      check("refusal: unbound seed refuses", out == group);
      check("refusal: unbound seed pins reason",
          FoldShowLowering.drainRefusal().contains("locally bound"));
    }
    // Void-rep variable seed.
    {
      FoldShowLowering.drainStats();
      FoldShowLowering.drainRefusal();
      LetE group = foldShowGroupVoidVar();
      LetE out = FoldShowLowering.rewriteLet(group, charCtors(), Set.of());
      check("refusal: void seed refuses", out == group);
      check("refusal: void seed pins reason",
          FoldShowLowering.drainRefusal().contains("locally bound"));
    }
    // Non-numeric (char) literal seed.
    {
      FoldShowLowering.drainStats();
      FoldShowLowering.drainRefusal();
      Lit ch = new Lit("char", null, "x", null, null, null, null, null);
      LetE group = foldShowGroupLit(ch, boxedCharConsumer());
      LetE out = FoldShowLowering.rewriteLet(group, charCtors(), Set.of());
      check("refusal: char seed refuses", out == group);
      check("refusal: char seed pins reason",
          FoldShowLowering.drainRefusal().contains("numeric literal seed"));
    }
    // Non-show producer still refuses with the legacy reason.
    {
      FoldShowLowering.drainStats();
      FoldShowLowering.drainRefusal();
      LetE group = foldNonShowGroup();
      LetE out = FoldShowLowering.rewriteLet(group, charCtors(), Set.of());
      check("refusal: non-show refuses", out == group);
      check("refusal: non-show pins reason",
          FoldShowLowering.drainRefusal().contains("recognized show producer"));
    }
  }

  // ------------------------------------------------------------ builders

  private static Info linkedInfo(String name, int tag, byte[] reps, String[] sems) {
    return Info.constructor(name, tag, reps, sems);
  }

  private static final Info T_IS =
      linkedInfo("IS", 1, new byte[] {Abi.REP_INT}, new String[] {"int"});
  private static final Info T_IP =
      linkedInfo("IP", 2, new byte[] {Abi.REP_REF}, new String[] {"unlifted"});
  private static final Info T_IN =
      linkedInfo("IN", 3, new byte[] {Abi.REP_REF}, new String[] {"unlifted"});

  private static Object conInteger(BigInteger v) {
    if (v.bitLength() <= 63) {
      return new Con.W1(T_IS, v.longValue());
    }
    if (v.signum() > 0) {
      return new Con.R1(T_IP, BigNatOps.fromBigInteger(v));
    }
    return new Con.R1(T_IN, BigNatOps.fromBigInteger(v.negate()));
  }

  private static Ident id(String key, String unit, String module, String name) {
    return new Ident(key, "id", unit, module, "value", name, null, 0);
  }

  private static Ident localId(String name) {
    return new Ident(name, "id", null, null, "value", name, null, 0);
  }

  private static Lit intLit(String value) {
    return new Lit("number", "int", value, null, null, null, null, null);
  }

  private static Closure thunk(Expr body) {
    return new Closure("reentrant", "none", List.of(), List.of(), body, null, false);
  }

  private static Map<String, Constructor> charCtors() {
    Ident tycon = id("Char", "ghc-internal", "GHC.Internal.Types", "Char");
    Ident ch = id("C#", "ghc-internal", "GHC.Internal.Types", "C#");
    return Map.of("char", new Constructor(ch, tycon, 1, 1, List.of(Rep.INT), "boxed"));
  }

  private static Ident foldlFun() {
    return id("foldl'", "base", "GHC.Internal.List", "foldl'");
  }

  private static Op primop(String name) {
    return new Op("primop", name, null, null, null, null, null);
  }

  /**
   * Flat ANF group fusing {@code foldl' f <lit> list} over the
   * {@code $fShowInteger_integerToString'} producer with a nil tail. No
   * accumulator binder exists: the seed arrives as a {@code LitArg}, the
   * shape GHC produces for source-level literal seeds.
   */
  private static LetE foldShowGroupLit(Lit seed, Closure consumer) {
    Ident fId = localId("f");
    Ident listId = localId("list");
    Ident nId = localId("n");
    Ident nilId = id("nil", "base", "GHC.Types", "[]");
    List<Bind> binds = new ArrayList<>();
    binds.add(new Bind(new Binder(fId, List.of(Rep.LIFTED), false), consumer));
    Ident showFun = id("$fShowInteger_integerToString'", "base", "GHC.Internal.Show",
        "$fShowInteger_integerToString'");
    binds.add(new Bind(new Binder(listId, List.of(Rep.LIFTED), false),
        thunk(new App(showFun, List.of(new VarArg(nId), new VarArg(nilId))))));
    binds.add(new Bind(new Binder(nId, List.of(Rep.LIFTED), false),
        thunk(new App(nId, List.of()))));
    App fold = new App(foldlFun(),
        List.of(new VarArg(fId), new LitArg(seed), new VarArg(listId)));
    return new LetE(false, false, binds, fold);
  }

  /** Legacy shape: the seed is a locally bound single-lane variable. */
  private static LetE foldShowGroupVar(Closure consumer) {
    Ident fId = localId("f");
    Ident zId = localId("z");
    Ident listId = localId("list");
    Ident nId = localId("n");
    Ident nilId = id("nil", "base", "GHC.Types", "[]");
    List<Bind> binds = new ArrayList<>();
    binds.add(new Bind(new Binder(fId, List.of(Rep.LIFTED), false), consumer));
    binds.add(new Bind(new Binder(zId, List.of(Rep.INT), false),
        thunk(new LitE(intLit("0")))));
    Ident showFun = id("$fShowInteger_integerToString'", "base", "GHC.Internal.Show",
        "$fShowInteger_integerToString'");
    binds.add(new Bind(new Binder(listId, List.of(Rep.LIFTED), false),
        thunk(new App(showFun, List.of(new VarArg(nId), new VarArg(nilId))))));
    binds.add(new Bind(new Binder(nId, List.of(Rep.LIFTED), false),
        thunk(new App(nId, List.of()))));
    App fold = new App(foldlFun(),
        List.of(new VarArg(fId), new VarArg(zId), new VarArg(listId)));
    return new LetE(false, false, binds, fold);
  }

  /** The seed variable is referenced but never bound. */
  private static LetE foldShowGroupUnboundVar() {
    Ident fId = localId("f");
    Ident zId = localId("zfree");
    Ident listId = localId("list");
    Ident nId = localId("n");
    Ident nilId = id("nil", "base", "GHC.Types", "[]");
    List<Bind> binds = new ArrayList<>();
    binds.add(new Bind(new Binder(fId, List.of(Rep.LIFTED), false), unboxedFieldConsumer()));
    Ident showFun = id("$fShowInteger_integerToString'", "base", "GHC.Internal.Show",
        "$fShowInteger_integerToString'");
    binds.add(new Bind(new Binder(listId, List.of(Rep.LIFTED), false),
        thunk(new App(showFun, List.of(new VarArg(nId), new VarArg(nilId))))));
    binds.add(new Bind(new Binder(nId, List.of(Rep.LIFTED), false),
        thunk(new App(nId, List.of()))));
    App fold = new App(foldlFun(),
        List.of(new VarArg(fId), new VarArg(zId), new VarArg(listId)));
    return new LetE(false, false, binds, fold);
  }

  /** The seed variable carries the zero-width lane. */
  private static LetE foldShowGroupVoidVar() {
    Ident fId = localId("f");
    Ident zId = localId("zv");
    Ident listId = localId("list");
    Ident nId = localId("n");
    Ident nilId = id("nil", "base", "GHC.Types", "[]");
    List<Bind> binds = new ArrayList<>();
    binds.add(new Bind(new Binder(fId, List.of(Rep.LIFTED), false), unboxedFieldConsumer()));
    binds.add(new Bind(new Binder(zId, List.of(Rep.VOID), false),
        thunk(new LitE(intLit("0")))));
    Ident showFun = id("$fShowInteger_integerToString'", "base", "GHC.Internal.Show",
        "$fShowInteger_integerToString'");
    binds.add(new Bind(new Binder(listId, List.of(Rep.LIFTED), false),
        thunk(new App(showFun, List.of(new VarArg(nId), new VarArg(nilId))))));
    binds.add(new Bind(new Binder(nId, List.of(Rep.LIFTED), false),
        thunk(new App(nId, List.of()))));
    App fold = new App(foldlFun(),
        List.of(new VarArg(fId), new VarArg(zId), new VarArg(listId)));
    return new LetE(false, false, binds, fold);
  }

  /** A foldl' over a non-show list (unknown producer function). */
  private static LetE foldNonShowGroup() {
    Ident fId = localId("f");
    Ident listId = localId("list");
    Ident nId = localId("n");
    List<Bind> binds = new ArrayList<>();
    binds.add(new Bind(new Binder(fId, List.of(Rep.LIFTED), false), unboxedFieldConsumer()));
    Ident otherFun = id("unknownProducer", "base", "Some.Module", "unknownProducer");
    binds.add(new Bind(new Binder(listId, List.of(Rep.LIFTED), false),
        thunk(new App(otherFun, List.of(new VarArg(nId))))));
    binds.add(new Bind(new Binder(nId, List.of(Rep.LIFTED), false),
        thunk(new App(nId, List.of()))));
    App fold = new App(foldlFun(),
        List.of(new VarArg(fId), new LitArg(intLit("0")), new VarArg(listId)));
    return new LetE(false, false, binds, fold);
  }

  /**
   * Canonical source consumer {@code \acc c -> acc + ord c - ord '0'} in ANF:
   * boxed-{@code Char} second formal, {@code ord} applied as a top-level
   * function (never a let-bound closure, so the inline gate admits it).
   */
  private static Closure boxedCharConsumer() {
    Ident accId = localId("sa");
    Ident chId = localId("sc");
    Ident ordFun = id("ord", "base", "GHC.Unicode", "ord");
    Ident caseId = localId("oc");
    Ident rId = localId("orr");
    Expr step = new CaseE(
        new OpE(primop("+#"),
            List.of(new VarArg(accId), new VarArg(caseId)), List.of(Rep.INT), null),
        new Binder(rId, List.of(Rep.INT), false),
        new AltType("prim", 0, null, Rep.INT),
        List.of(new Alt("default", null, null, List.of(),
            new App(rId, List.of()))));
    Expr body = new CaseE(new App(ordFun, List.of(new VarArg(chId))),
        new Binder(caseId, List.of(Rep.INT), false),
        new AltType("prim", 0, null, Rep.INT),
        List.of(new Alt("default", null, null, List.of(), step)));
    return new Closure("reentrant", "none", List.of(),
        List.of(new Binder(accId, List.of(Rep.INT), false),
            new Binder(chId, List.of(Rep.LIFTED), false)),
        body, List.of(Rep.INT), false);
  }

  /** Legacy W34V shape: the character formal already carries the C# field. */
  private static Closure unboxedFieldConsumer() {
    Ident accId = localId("sa");
    Ident chId = localId("sh");
    Ident rId = localId("or");
    Expr body = new CaseE(
        new OpE(primop("+#"),
            List.of(new VarArg(accId), new VarArg(chId)), List.of(Rep.INT), null),
        new Binder(rId, List.of(Rep.INT), false),
        new AltType("prim", 0, null, Rep.INT),
        List.of(new Alt("default", null, null, List.of(),
            new App(rId, List.of()))));
    return new Closure("reentrant", "none", List.of(),
        List.of(new Binder(accId, List.of(Rep.INT), false),
            new Binder(chId, List.of(Rep.INT), false)),
        body, List.of(Rep.INT), false);
  }

  /** Double-lane accumulator consumer (inlinable doubling step). */
  private static Closure doubleConsumer() {
    Ident accId = localId("da");
    Ident chId = localId("dc");
    Ident rId = localId("dr");
    Expr body = new CaseE(
        new OpE(primop("+##"),
            List.of(new VarArg(accId), new VarArg(accId)), List.of(Rep.DOUBLE), null),
        new Binder(rId, List.of(Rep.DOUBLE), false),
        new AltType("prim", 0, null, Rep.DOUBLE),
        List.of(new Alt("default", null, null, List.of(),
            new App(rId, List.of()))));
    return new Closure("reentrant", "none", List.of(),
        List.of(new Binder(accId, List.of(Rep.DOUBLE), false),
            new Binder(chId, List.of(Rep.LIFTED), false)),
        body, List.of(Rep.DOUBLE), false);
  }

  // ------------------------------------------------------------ walkers

  /**
   * Arity of the fused recursive loop: the single-closure recursive
   * {@code let} the rewrite nests inside the kept outer binds (the outer
   * group itself stays non-recursive). -1 when the shape is absent, -2 when
   * several recursive loops appear (never expected here).
   */
  private static int goArity(Expr out) {
    ArrayList<Expr> work = new ArrayList<>();
    if (out != null) {
      work.add(out);
    }
    int arity = -1;
    while (!work.isEmpty()) {
      Expr x = work.remove(work.size() - 1);
      if (x instanceof LetE l) {
        if (l.rec() && l.binds().size() == 1
            && l.binds().get(0).rhs() instanceof Closure cl) {
          if (arity != -1) {
            return -2;
          }
          arity = cl.args().size();
        }
      }
      pushChildren(work, x);
    }
    return arity;
  }

  private static void pushChildren(ArrayList<Expr> work, Expr x) {
    if (x instanceof OpE) {
      // No child expressions.
    } else if (x instanceof App) {
      // Call arguments are atomic.
    } else if (x instanceof ConE) {
      // Constructor arguments are atomic.
    } else if (x instanceof CaseE c) {
      work.add(c.scrut());
      for (Alt a : c.alts()) {
        work.add(a.rhs());
      }
    } else if (x instanceof LetE l) {
      for (Bind b : l.binds()) {
        if (b.rhs() instanceof Closure cl) {
          work.add(cl.body());
        }
      }
      work.add(l.body());
    } else if (x instanceof TickE t) {
      work.add(t.body());
    }
  }

  private static boolean mentionsApp(Expr e, String name) {
    ArrayList<Expr> work = new ArrayList<>();
    if (e != null) {
      work.add(e);
    }
    while (!work.isEmpty()) {
      Expr x = work.remove(work.size() - 1);
      if (x instanceof App a) {
        if (name.equals(a.fun().name())) {
          return true;
        }
      }
      pushChildren(work, x);
    }
    return false;
  }

  private static boolean mentionsPrimop(Expr e, String name) {
    ArrayList<Expr> work = new ArrayList<>();
    if (e != null) {
      work.add(e);
    }
    while (!work.isEmpty()) {
      Expr x = work.remove(work.size() - 1);
      if (x instanceof OpE o) {
        if (name.equals(o.op().name())) {
          return true;
        }
      }
      pushChildren(work, x);
    }
    return false;
  }

  private static boolean mentionsCon(Expr e, String name) {
    ArrayList<Expr> work = new ArrayList<>();
    if (e != null) {
      work.add(e);
    }
    while (!work.isEmpty()) {
      Expr x = work.remove(work.size() - 1);
      if (x instanceof ConE c) {
        if (name.equals(c.con().name())) {
          return true;
        }
      }
      pushChildren(work, x);
    }
    return false;
  }

  private static boolean mentionsConRhs(Expr e, String name) {
    ArrayList<Expr> work = new ArrayList<>();
    if (e != null) {
      work.add(e);
    }
    while (!work.isEmpty()) {
      Expr x = work.remove(work.size() - 1);
      if (x instanceof LetE l) {
        for (Bind b : l.binds()) {
          if (b.rhs() instanceof ConRhs c) {
            if (name.equals(c.con().name())) {
              return true;
            }
          }
        }
      }
      pushChildren(work, x);
    }
    return false;
  }
}
