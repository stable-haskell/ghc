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
 * P0 fold/show check: boxed-{@code Char} consumer inline.
 *
 * <p>See Note [Boxed-Char consumer inline] in FoldShowLowering. The canonical
 * consumer of a {@code foldl'}-over-{@code show} loop takes a boxed
 * {@code Char} (list elements are {@code Char}); the fused loop must inline
 * that shape over a per-byte {@code C#} box instead of keeping a
 * higher-order application per byte.
 *
 * <p>Legs (INV-QUAL-007 triad at the JSTG level):
 * <ul>
 *   <li>Regression: a boxed-{@code Char} consumer fuses with the consumer
 *   inlined (4-formal {@code go}, no {@code f} application, one
 *   let-bound {@code C#} box per byte). The pre-change gate refused the
 *   boxed formal, so every inline assertion here fails on the old tree.</li>
 *   <li>Positive: the unboxed-field consumer still inlines exactly as before
 *   (4-formal {@code go}, {@code C#} case kept); and the byte walk the fused
 *   loop performs is value-exact (digit sums over zero, one, negatives,
 *   64-bit edges, and multi-limb magnitudes agree with {@link BigInteger}
 *   rendering).</li>
 *   <li>Negative: consumers that apply the character formal, carry three
 *   formals, are not reentrant, or name a non-lane word rep keep the legacy
 *   higher-order call (fused, but 5-formal {@code go} with an {@code f}
 *   application); a missing {@code C#} constructor still refuses the whole
 *   rewrite with a pinned reason.</li>
 * </ul>
 */
public final class FoldShowBoxedCharInlineCheck {
  private FoldShowBoxedCharInlineCheck() {}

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
    boxedCharInlines();
    unboxedFieldStillInlines();
    byteWalkValueParity();
    inlineRefusalsFallBack();
    wholeRewriteRefusals();
    RtsSwitchPoints.resetForTests();
    if (failures != 0) {
      System.out.println("FoldShowBoxedCharInlineCheck FAILURES=" + failures);
      System.exit(1);
    }
    System.out.println("FoldShowBoxedCharInlineCheck ok");
  }

  // ------------------------------------------------------------ regression

  /** The boxed-Char consumer fuses with the body inlined over a per-byte box. */
  private static void boxedCharInlines() {
    FoldShowLowering.drainStats();
    FoldShowLowering.drainRefusal();
    LetE group = foldShowGroup(boxedCharConsumer());
    LetE out = FoldShowLowering.rewriteLet(group, charCtors(), Set.of());
    check("boxed-char: fuses", out != group);
    check("boxed-char: one fuse", FoldShowLowering.drainStats().fusedLoops() == 1);
    check("boxed-char: no refusal", FoldShowLowering.drainRefusal().isEmpty());
    check("boxed-char: go drops f (4 formals)", goArity(out) == 4);
    check("boxed-char: no higher-order f call", !mentionsApp(out, "f"));
    check("boxed-char: per-byte C# box is a let", mentionsConRhs(out, "C#"));
    check("boxed-char: still scans show bytes",
        mentionsPrimop(out, "integerToStringBytes#")
            && mentionsPrimop(out, "indexWord8Array#"));
    check("boxed-char: slow leg kept", mentionsApp(out, "foldl'"));
  }

  // ------------------------------------------------------------ positive

  /** The pre-existing unboxed-field inline keeps working exactly as before. */
  private static void unboxedFieldStillInlines() {
    FoldShowLowering.drainStats();
    FoldShowLowering.drainRefusal();
    LetE group = foldShowGroup(unboxedFieldConsumer());
    LetE out = FoldShowLowering.rewriteLet(group, charCtors(), Set.of());
    check("unboxed-field: fuses", out != group);
    check("unboxed-field: one fuse", FoldShowLowering.drainStats().fusedLoops() == 1);
    check("unboxed-field: no refusal", FoldShowLowering.drainRefusal().isEmpty());
    check("unboxed-field: go drops f (4 formals)", goArity(out) == 4);
    check("unboxed-field: no higher-order f call", !mentionsApp(out, "f"));
    check("unboxed-field: C# case kept", mentionsCon(out, "C#"));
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
      check("byte-walk: digit-sum len=" + rendered.length(), folded == want);
    }
  }

  // ------------------------------------------------------------ negative

  /**
   * Inadmissible consumers keep the fused loop but with the legacy
   * higher-order call (5-formal {@code go}, visible {@code f} application).
   */
  private static void inlineRefusalsFallBack() {
    checkInlineFallback("applies-char-formal", applyingCharConsumer());
    checkInlineFallback("three-formals", threeFormalConsumer());
    checkInlineFallback("not-reentrant", nonReentrantConsumer());
    checkInlineFallback("non-lane-char-rep", word8CharConsumer());
  }

  private static void checkInlineFallback(String name, Closure consumer) {
    FoldShowLowering.drainStats();
    FoldShowLowering.drainRefusal();
    LetE group = foldShowGroup(consumer);
    LetE out = FoldShowLowering.rewriteLet(group, charCtors(), Set.of());
    check("fallback-" + name + ": still fuses", out != group);
    check("fallback-" + name + ": one fuse",
        FoldShowLowering.drainStats().fusedLoops() == 1);
    check("fallback-" + name + ": keeps f formal (5 formals)", goArity(out) == 5);
    check("fallback-" + name + ": keeps higher-order f call", mentionsApp(out, "f"));
  }

  /** A missing C# constructor still refuses the whole rewrite fail-closed. */
  private static void wholeRewriteRefusals() {
    FoldShowLowering.drainStats();
    FoldShowLowering.drainRefusal();
    LetE group = foldShowGroup(boxedCharConsumer());
    LetE out = FoldShowLowering.rewriteLet(group, Map.of(), Set.of());
    check("refusal: missing C# refuses", out == group);
    check("refusal: missing C# records no fuse",
        FoldShowLowering.drainStats().fusedLoops() == 0);
    check("refusal: missing C# pins reason",
        !FoldShowLowering.drainRefusal().isEmpty());
  }

  // ------------------------------------------------------------ builders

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
   * Flat ANF group fusing {@code foldl' f z list} over the
   * {@code $fShowInteger_integerToString'} producer with a nil tail. The
   * accumulator is an unboxed word seed, matching the digit-sum consumer
   * shape of a {@code foldl'}-over-{@code show} kernel.
   */
  private static LetE foldShowGroup(Closure consumer) {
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

  /** Applies the character formal as a function: never inlinable. */
  private static Closure applyingCharConsumer() {
    Ident accId = localId("sa");
    Ident chId = localId("sc");
    Expr body = new App(chId, List.of(new VarArg(accId)));
    return new Closure("reentrant", "none", List.of(),
        List.of(new Binder(accId, List.of(Rep.INT), false),
            new Binder(chId, List.of(Rep.LIFTED), false)),
        body, List.of(Rep.INT), false);
  }

  /** Three formals: never inlinable. */
  private static Closure threeFormalConsumer() {
    Ident accId = localId("sa");
    Ident chId = localId("sc");
    Ident extraId = localId("sx");
    Expr body = new App(accId, List.of());
    return new Closure("reentrant", "none", List.of(),
        List.of(new Binder(accId, List.of(Rep.INT), false),
            new Binder(chId, List.of(Rep.LIFTED), false),
            new Binder(extraId, List.of(Rep.LIFTED), false)),
        body, List.of(Rep.INT), false);
  }

  /** Not reentrant: never inlinable. */
  private static Closure nonReentrantConsumer() {
    Closure boxed = boxedCharConsumer();
    return new Closure("single", boxed.ccs(), boxed.free(), boxed.args(),
        boxed.body(), boxed.typeReps(), boxed.deadEnd());
  }

  /** Character formal with a non-lane word rep: never inlinable. */
  private static Closure word8CharConsumer() {
    Ident accId = localId("sa");
    Ident chId = localId("sc");
    Ident rId = localId("or8");
    Expr body = new CaseE(
        new OpE(primop("+#"),
            List.of(new VarArg(accId), new VarArg(chId)), List.of(Rep.INT), null),
        new Binder(rId, List.of(Rep.INT), false),
        new AltType("prim", 0, null, Rep.INT),
        List.of(new Alt("default", null, null, List.of(),
            new App(rId, List.of()))));
    return new Closure("reentrant", "none", List.of(),
        List.of(new Binder(accId, List.of(Rep.INT), false),
            new Binder(chId, List.of(Rep.WORD8), false)),
        body, List.of(Rep.INT), false);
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

  // ------------------------------------------------------------ RTS values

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
}
