// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.compiler.Jstg.Alt;
import ghcjvm.compiler.Jstg.AltType;
import ghcjvm.compiler.Jstg.App;
import ghcjvm.compiler.Jstg.Bind;
import ghcjvm.compiler.Jstg.BindGroup;
import ghcjvm.compiler.Jstg.Binder;
import ghcjvm.compiler.Jstg.Closure;
import ghcjvm.compiler.Jstg.ConE;
import ghcjvm.compiler.Jstg.CaseE;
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
import ghcjvm.compiler.opt.JstgOpt;
import ghcjvm.compiler.opt.JstgVerify;
import ghcjvm.compiler.opt.KnownHofSpecializePass;
import ghcjvm.compiler.opt.OptCtx;
import ghcjvm.compiler.opt.PeepholeLicmPass;
import ghcjvm.rts.Abi;
import ghcjvm.rts.BigNatOps;
import ghcjvm.rts.ByteArray;
import ghcjvm.rts.Con;
import ghcjvm.rts.Dispatcher;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.Info;
import ghcjvm.rts.Json;
import ghcjvm.rts.Linker;
import ghcjvm.rts.Stop;
import java.math.BigInteger;
import java.nio.charset.StandardCharsets;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Set;

/**
 * Wave 34U-V2 gate: the kept {@code feat/w34u-v2-verified-sub2x} changes
 * against independent oracles (oracles live only inside this test).
 *
 * <p>Covers: (1) {@link KnownHofSpecializePass} wrapper alpha-renaming plus
 * self-recursive clone {@code rec} repair, executed end to end
 * ({@code exception-catch-unwind:cancel-O0} shape, expects {@code 2000});
 * (2) the retained {@code PeepholeLicmPass} clone cleanup (direct
 * known-constructor fold plus dead-let pruning, no case-of-case float:
 * Gate-2 showed the float regressing
 * {@code ffi-downcall-upcall:unsafe-downcall} and it was removed);
 * (3) the {@code BigNatOps} {@code 1..5}-limb signed {@code quotRem} /
 * {@code divMod} fast paths plus the sequential {@code quotRem -> divMod}
 * reuse cache, differentially against {@link BigInteger}.
 *
 * <p>Run: {@code java -cp <rts>:<compiler>:<compiler-test>
 * ghcjvm.compiler.Wave34UV2VerifiedSub2xCheck}. Prints one deterministic
 * summary line; any failure throws.
 */
public final class Wave34UV2VerifiedSub2xCheck {
  private Wave34UV2VerifiedSub2xCheck() {}

  private static int checks;
  private static int diffCases;
  private static int fused;

  private static void check(String name, boolean ok) {
    if (!ok) {
      throw new AssertionError("Wave34UV2VerifiedSub2xCheck: " + name);
    }
    checks++;
  }

  private static void diff(String name, boolean ok) {
    if (!ok) {
      throw new AssertionError("Wave34UV2VerifiedSub2xCheck: " + name);
    }
    checks++;
    diffCases++;
  }

  private static void fired(String name, boolean handled) {
    check(name + "-handled", handled);
    if (handled) {
      fused++;
    }
  }

  private static final List<Rep> LIFTED = List.of(Rep.LIFTED);
  private static final List<Rep> INTS = List.of(Rep.INT);
  private static final List<Rep> WORDS = List.of(Rep.WORD);

  private static Ident lid(String name) {
    return new Ident(name, "id", "u", null, "v", name, null, 0);
  }

  private static Ident conIdent(String unit, String module, String name) {
    return new Ident(name, "constructor", unit, module, "d", name, null, -1);
  }

  private static Binder binder(String name, List<Rep> reps) {
    return new Binder(lid(name), reps, false);
  }

  private static AltType alg() {
    return new AltType("alg", 0, null, null);
  }

  private static Lit intLit(String value) {
    return new Lit("number", "int", value, null, null, null, null, null);
  }

  private static Op primop(String name) {
    return new Op("primop", name, null, null, null, null, null);
  }

  private static AltType primInt() {
    return new AltType("prim", 0, null, Rep.INT);
  }

  private static Ident topId(String module, String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("module", module);
    m.put("name", name);
    m.put("ns", "v");
    m.put("unit", "u");
    return new Ident(Json.render(m), "binding", "u", module, "v", name, null, -1);
  }

  private static Doc docOf(String module, List<Bind> binds, boolean rec,
      Map<String, Constructor> ctors) {
    return new Doc("u", module, List.of(), List.of(new BindGroup(rec, binds)), ctors,
        Map.of(), Map.of(), new Interface("aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", Map.of()));
  }

  private static int countCases(Expr e) {
    if (e instanceof CaseE c) {
      int n = 1;
      n += countCases(c.scrut());
      for (Alt a : c.alts()) {
        n += countCases(a.rhs());
      }
      return n;
    } else if (e instanceof LetE l) {
      int n = 0;
      for (Bind b : l.binds()) {
        if (b.rhs() instanceof Closure cl) {
          n += countCases(cl.body());
        }
      }
      return n + countCases(l.body());
    } else if (e instanceof Jstg.TickE t) {
      return countCases(t.body());
    }
    return 0;
  }

  private static int countCons(Expr e) {
    if (e instanceof ConE) {
      return 1;
    } else if (e instanceof CaseE c) {
      int n = countCases(c.scrut());
      for (Alt a : c.alts()) {
        n += countCons(a.rhs());
      }
      return n;
    } else if (e instanceof LetE l) {
      int n = 0;
      for (Bind b : l.binds()) {
        if (b.rhs() instanceof Closure cl) {
          n += countCons(cl.body());
        } else if (b.rhs() instanceof Jstg.ConRhs) {
          n += 1;
        }
      }
      return n + countCons(l.body());
    } else if (e instanceof Jstg.TickE t) {
      return countCons(t.body());
    }
    return 0;
  }

  private static void collectBoundKeys(Expr e, List<String> out) {
    if (e instanceof CaseE c) {
      out.add(c.binder().id().key());
      collectBoundKeys(c.scrut(), out);
      for (Alt a : c.alts()) {
        for (Binder b : a.binders()) {
          out.add(b.id().key());
        }
        collectBoundKeys(a.rhs(), out);
      }
    } else if (e instanceof LetE l) {
      for (Bind b : l.binds()) {
        out.add(b.binder().id().key());
        if (b.rhs() instanceof Closure cl) {
          for (Binder a : cl.args()) {
            out.add(a.id().key());
          }
          collectBoundKeys(cl.body(), out);
        }
      }
      collectBoundKeys(l.body(), out);
    } else if (e instanceof Jstg.TickE t) {
      collectBoundKeys(t.body(), out);
    }
  }

  // --------------------------------- retained clone cleanup (no float)

  /**
   * The retained {@code simplifyCloneBody} rules: a direct
   * {@code case ConE(W32# v) of q { W32# r -> r }} folds to {@code v} and
   * the dead {@code let} vanishes. No case-of-case float exists anymore
   * (Gate-2: it regressed {@code unsafe-downcall} 4.60x vs 3.87x
   * same-host Temurin warm, so it was removed).
   */
  private static void cloneCleanupDirect() {
    Ident w32 = conIdent("ghc-internal", "GHC.Internal.Types", "W32#");
    Map<String, Constructor> ctors = Map.of(w32.key(),
        new Constructor(w32, null, 1, 1, WORDS, null));
    Ident v = lid("w34u2_v");
    Ident q = lid("w34u2_q");
    CaseE direct = new CaseE(
        new ConE(w32, List.of(new VarArg(v)), List.of(WORDS)),
        binder("w34u2_ob", LIFTED), alg(),
        List.of(new Alt("data", w32, null, List.of(binder("w34u2_q", WORDS)),
            new App(q, List.of()))));
    LetE body = new LetE(false, false,
        List.of(new Bind(binder("w34u2_dead", LIFTED),
            new Closure("reentrant", "none", List.of(), List.of(),
                new LitE(intLit("7")), LIFTED, false))),
        direct);
    Bind go = new Bind(new Binder(lid("w34u2_go"), LIFTED, true),
        new Closure("reentrant", "none", List.of(), List.of(binder("w34u2_v", WORDS)),
            body, WORDS, false));
    Doc doc = docOf("W34U2", List.of(go), false, ctors);
    OptCtx ctx = new OptCtx(false, 4);
    Doc out = JstgOpt.runPasses(doc, List.of(new PeepholeLicmPass()), ctx);
    JstgVerify.verify(out);
    BindGroup g = (BindGroup) out.bindings().get(0);
    Expr cleaned = ((Closure) g.binds().get(0).rhs()).body();
    check("w34u2-cleanup-zero-con", countCons(cleaned) == 0);
    check("w34u2-cleanup-zero-case", countCases(cleaned) == 0);
    check("w34u2-cleanup-fired", ctx.statsFor(PeepholeLicmPass.NAME).rewrittenSites() > 0);
    // The exact helper KnownHofSpecializePass.makeClone runs.
    try {
      java.lang.reflect.Method clean = PeepholeLicmPass.class.getDeclaredMethod(
          "simplifyCloneBody", OptCtx.class, Expr.class, List.class, Set.class);
      clean.setAccessible(true);
      Expr again = (Expr) clean.invoke(null, new OptCtx(false, 4), body,
          List.of(), new java.util.HashSet<String>());
      check("w34u2-clone-cleanup-zero-con", countCons(again) == 0);
    } catch (ReflectiveOperationException e) {
      throw new AssertionError("Wave34UV2VerifiedSub2xCheck: w34u2-clone-cleanup-reflect: " + e);
    }
  }

  // --------------------------------- HOF slot clobber (alpha-rename + rec)

  /**
   * WO-W34U follow-up ({@code exception-catch-unwind:cancel-O0}): a recursive
   * top-level HOF {@code $wgo(ww#0, ww1#0, act, void#0)} specialized at a
   * non-recursive wrapper {@code cancelRound(void#0)} whose internal
   * {@code CaseE} / {@code Alt} binders reuse the exact local keys
   * {@code wild#0} and {@code ww1#0}. Without wrapper alpha-renaming the
   * inlined binders clobber the clone's same-keyed loop locals (one
   * {@code Codegen} slot per key) and the loop returns {@code 2} after one
   * iteration instead of {@code 2000}; without the rec repair the
   * self-recursive clone stays {@code rec == false}.
   */
  private static void hofSlotClobber() throws Exception {
    Ident wgoTop = topId("Main", "$wgo");
    Ident cancelTop = topId("Main", "cancelRound");
    Ident entryTop = topId("Main", "entry");
    Ident ww = lid("ww#0");
    Ident acc = lid("ww1#0");
    Ident act = lid("act");
    Ident void_ = lid("void#0");
    Ident actw = lid("actwild#0");
    Ident s1 = lid("sat1#0");
    Ident s2 = lid("sat2#0");

    Expr cancelBody = new CaseE(new App(void_, List.of()), binder("wild#0", INTS), primInt(),
        List.of(new Alt("default", null, null, List.of(),
            new CaseE(new App(void_, List.of()), binder("ww1#0", INTS), primInt(),
                List.of(new Alt("default", null, null, List.of(),
                    new LitE(intLit("1"))))))));
    Closure cancelCl = new Closure("reentrant", "none", List.of(),
        List.of(binder("void#0", INTS)), cancelBody, INTS, false);

    Expr tst = new OpE(primop("==#"),
        List.of(new VarArg(ww), new LitArg(intLit("0"))), INTS, null);
    Expr sub = new OpE(primop("-#"),
        List.of(new VarArg(ww), new LitArg(intLit("1"))), INTS, null);
    Expr add = new OpE(primop("+#"),
        List.of(new VarArg(acc), new VarArg(actw)), INTS, null);
    Expr rec = new App(wgoTop,
        List.of(new VarArg(s1), new VarArg(s2), new VarArg(act), new VarArg(void_)));
    Expr loop = new CaseE(sub, binder("sat1#0", INTS), primInt(),
        List.of(new Alt("default", null, null, List.of(),
            new CaseE(add, binder("sat2#0", INTS), primInt(),
                List.of(new Alt("default", null, null, List.of(), rec))))));
    Expr actCase = new CaseE(new App(act, List.of(new VarArg(void_))),
        binder("actwild#0", INTS), primInt(),
        List.of(new Alt("default", null, null, List.of(), loop)));
    Expr wgoBody = new CaseE(tst, binder("wild#0", INTS), primInt(),
        List.of(new Alt("lit", null, intLit("1"), List.of(), new App(acc, List.of())),
            new Alt("default", null, null, List.of(), actCase)));
    Closure wgoCl = new Closure("reentrant", "none", List.of(),
        List.of(binder("ww#0", INTS), binder("ww1#0", INTS), binder("act", LIFTED),
            binder("void#0", INTS)),
        wgoBody, INTS, false);

    Expr entryBody = new App(wgoTop,
        List.of(new LitArg(intLit("2000")), new LitArg(intLit("0")),
            new VarArg(cancelTop), new LitArg(intLit("0"))));
    Closure entryCl = new Closure("reentrant", "none", List.of(),
        List.of(binder("dummy", LIFTED)), entryBody, INTS, false);

    List<Item> items = new ArrayList<>();
    items.add(new BindGroup(true, List.of(
        new Bind(new Binder(wgoTop, INTS, true), wgoCl))));
    items.add(new BindGroup(false, List.of(
        new Bind(new Binder(cancelTop, INTS, true), cancelCl))));
    items.add(new BindGroup(false, List.of(
        new Bind(new Binder(entryTop, LIFTED, true), entryCl))));
    Doc doc = new Doc("u", "Main", List.of(), items, Map.of(), Map.of(), Map.of(),
        new Interface("aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", Map.of()));

    OptCtx ctx = new OptCtx(true, 4);
    Doc out = JstgOpt.run(doc, "default", ctx);

    BindGroup clone = null;
    for (Item item : out.bindings()) {
      if (item instanceof BindGroup g && g.binds().size() == 1
          && g.binds().get(0).binder().id().name().contains("$hofspec")) {
        clone = g;
      }
    }
    check("w34u2-hof-clone-created", clone != null);
    check("w34u2-hof-clone-rec", clone.rec());
    Closure cloneCl = (Closure) clone.binds().get(0).rhs();
    List<String> keys = new ArrayList<>();
    for (Binder a : cloneCl.args()) {
      keys.add(a.id().key());
    }
    collectBoundKeys(cloneCl.body(), keys);
    Set<String> uniq = new java.util.HashSet<>(keys);
    check("w34u2-hof-no-dup-keys " + keys, uniq.size() == keys.size());

    Bind entryOut = null;
    for (Item item : out.bindings()) {
      if (item instanceof BindGroup g) {
        for (Bind b : g.binds()) {
          if (b.binder().id().key().equals(entryTop.key())) {
            entryOut = b;
          }
        }
      }
    }
    check("w34u2-hof-entry-uses-clone",
        entryOut != null && entryOut.rhs() instanceof Closure ec
            && ec.body() instanceof App app && app.fun().key().contains("$hofspec"));

    Admission admission = new Admission(Map.of("Main", out));
    Map<String, Admission.Verdict> verdicts = new LinkedHashMap<>();
    for (Item item : out.bindings()) {
      if (item instanceof BindGroup g) {
        for (Bind b : g.binds()) {
          Admission.Verdict v = admission.admitBind(out, b);
          verdicts.put(v.id().key(), v);
        }
      }
    }
    Codegen cg = new Codegen(admission, out, verdicts);
    byte[] bytes = cg.compile();
    Map<String, byte[]> files = new LinkedHashMap<>();
    files.put(cg.className + ".class", bytes);
    files.put(cg.className + ".link.json",
        cg.manifest(new ArrayList<>(verdicts.values())).getBytes(StandardCharsets.UTF_8));
    Info entry = new Linker(files).link("Main", "entry", 1, List.of("lifted"), List.of("int"));
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
    f.pushInfo(Stop.frame(1, 0));
    f.r[0] = new Object();
    f.next = entry;
    int st = Dispatcher.run(f);
    while (st == Abi.YIELD) {
      st = Dispatcher.run(f);
    }
    check("w34u2-hof-exec-done", st == Abi.DONE);
    check("w34u2-hof-exec-2000", f.w[0] == 2000L);
  }

  // --------------------------------- lane 3: divmod differential + reuse

  private static Fiber fiber() {
    return new Fiber(100000, 100000, false);
  }

  private static final Info INFO_IS = Info.constructor("IS", 1, new byte[] {Abi.REP_INT});
  private static final Info INFO_IP = Info.constructor("IP", 2, new byte[] {Abi.REP_REF});
  private static final Info INFO_IN = Info.constructor("IN", 3, new byte[] {Abi.REP_REF});

  private static Object conInteger(BigInteger v) {
    if (v.bitLength() <= 63) {
      return new Con.W1(INFO_IS, v.longValue());
    }
    ByteArray mag = BigNatOps.fromBigInteger(v.signum() > 0 ? v : v.negate());
    return v.signum() > 0 ? new Con.R1(INFO_IP, mag) : new Con.R1(INFO_IN, mag);
  }

  private static BigInteger integerOf(Object c) {
    Con k = BigNatOps.unwrapEvaluatedCon(c);
    if (k instanceof Con.W1 w) {
      return BigInteger.valueOf(w.w0);
    }
    Con.R1 r = (Con.R1) k;
    BigInteger mag = BigNatOps.toBigInteger((ByteArray) r.r0);
    return k.info.tag == 2 ? mag : mag.negate();
  }

  private static void checkInteger(String name, Object got, BigInteger want) {
    diff(name + "-value", integerOf(got).equals(want));
    Con k = BigNatOps.unwrapEvaluatedCon(got);
    if (want.bitLength() <= 63) {
      check(name + "-is-shape", k instanceof Con.W1);
    } else if (want.signum() > 0) {
      check(name + "-ip-shape", k instanceof Con.R1 && k.info.tag == 2);
    } else {
      check(name + "-in-shape", k instanceof Con.R1 && k.info.tag == 3);
    }
  }

  private static BigInteger[] divModFloor(BigInteger a, BigInteger b) {
    BigInteger[] qr = a.divideAndRemainder(b);
    if (qr[1].signum() != 0 && ((qr[1].signum() < 0) != (b.signum() < 0))) {
      qr[0] = qr[0].subtract(BigInteger.ONE);
      qr[1] = qr[1].add(b);
    }
    return qr;
  }

  private static void checkDivPair(String tag, BigInteger n, BigInteger d) {
    BigInteger[] trunc = n.divideAndRemainder(d);
    BigInteger[] floor = divModFloor(n, d);
    {
      Fiber f = fiber();
      fired(tag + "-quotrem", BigNatOps.integerQuotRem(f, conInteger(n), conInteger(d),
          INFO_IS, INFO_IP, INFO_IN));
      checkInteger(tag + "-quotrem-q", f.r[0], trunc[0]);
      checkInteger(tag + "-quotrem-r", f.r[1], trunc[1]);
      check(tag + "-quotrem-recon", trunc[0].multiply(d).add(trunc[1]).equals(n));
      check(tag + "-quotrem-bound",
          trunc[1].abs().compareTo(d.abs()) < 0
              && (trunc[1].signum() == 0 || trunc[1].signum() == n.signum()));
    }
    {
      Fiber f = fiber();
      fired(tag + "-divmod", BigNatOps.integerDivMod(f, conInteger(n), conInteger(d),
          INFO_IS, INFO_IP, INFO_IN));
      checkInteger(tag + "-divmod-q", f.r[0], floor[0]);
      checkInteger(tag + "-divmod-m", f.r[1], floor[1]);
      check(tag + "-divmod-recon", floor[0].multiply(d).add(floor[1]).equals(n));
      check(tag + "-divmod-bound",
          floor[1].abs().compareTo(d.abs()) < 0
              && (floor[1].signum() == 0 || floor[1].signum() == d.signum()));
    }
  }

  /**
   * Lane-3 {@code quotRem -> divMod} reuse cache: same {@code Con} pair
   * twice must hit with the floor result, an interleaved different pair
   * must miss cleanly, and a zero divisor between them stays fail-closed.
   */
  private static void quotRemReuseInterleaved() {
    BigInteger n1 = BigInteger.TWO.pow(200).add(BigInteger.valueOf(12345));
    BigInteger d1 = BigInteger.TWO.pow(129).subtract(BigInteger.ONE);
    BigInteger n2 = BigInteger.TWO.pow(65).add(BigInteger.ONE);
    BigInteger d2 = BigInteger.valueOf(7);
    Object cn1 = conInteger(n1);
    Object cd1 = conInteger(d1);
    Object cn2 = conInteger(n2);
    Object cd2 = conInteger(d2);
    BigInteger[] floor1 = divModFloor(n1, d1);
    BigInteger[] floor2 = divModFloor(n2, d2);
    Fiber f = fiber();
    fired("w34u2-reuse-qr1", BigNatOps.integerQuotRem(f, cn1, cd1, INFO_IS, INFO_IP, INFO_IN));
    checkInteger("w34u2-reuse-qr1-q", f.r[0], n1.divideAndRemainder(d1)[0]);
    {
      Fiber g = fiber();
      fired("w34u2-reuse-dm1-hit", BigNatOps.integerDivMod(g, cn1, cd1, INFO_IS, INFO_IP, INFO_IN));
      checkInteger("w34u2-reuse-dm1-q", g.r[0], floor1[0]);
      checkInteger("w34u2-reuse-dm1-m", g.r[1], floor1[1]);
    }
    {
      Fiber g = fiber();
      fired("w34u2-reuse-dm2-miss", BigNatOps.integerDivMod(g, cn2, cd2, INFO_IS, INFO_IP, INFO_IN));
      checkInteger("w34u2-reuse-dm2-q", g.r[0], floor2[0]);
      checkInteger("w34u2-reuse-dm2-m", g.r[1], floor2[1]);
    }
    {
      Fiber g = fiber();
      check("w34u2-reuse-divzero", !BigNatOps.integerDivMod(g, cn1, conInteger(BigInteger.ZERO),
          INFO_IS, INFO_IP, INFO_IN));
    }
    {
      Fiber g = fiber();
      fired("w34u2-reuse-dm1-again", BigNatOps.integerDivMod(g, cn1, cd1, INFO_IS, INFO_IP, INFO_IN));
      checkInteger("w34u2-reuse-dm1-again-q", g.r[0], floor1[0]);
      checkInteger("w34u2-reuse-dm1-again-m", g.r[1], floor1[1]);
    }
  }

  private static void divmodEdges() {
    BigInteger min = BigInteger.valueOf(Long.MIN_VALUE);
    BigInteger p63 = BigInteger.TWO.pow(63);
    BigInteger p64 = BigInteger.TWO.pow(64);
    BigInteger p128 = BigInteger.TWO.pow(128);
    BigInteger p255 = BigInteger.TWO.pow(255);
    BigInteger p256 = BigInteger.TWO.pow(256);
    checkDivPair("w34u2-edge-min-neg1", min, BigInteger.valueOf(-1));
    checkDivPair("w34u2-edge-min-1", min, BigInteger.ONE);
    checkDivPair("w34u2-edge-min-min", min, min);
    checkDivPair("w34u2-edge-p63-1", p63, BigInteger.ONE);
    checkDivPair("w34u2-edge-p63-neg1", p63, BigInteger.valueOf(-1));
    checkDivPair("w34u2-edge-p64m1-p64p1", p64.subtract(BigInteger.ONE),
        p64.add(BigInteger.ONE));
    checkDivPair("w34u2-edge-p128p1-p64m1", p128.add(BigInteger.ONE),
        p64.subtract(BigInteger.ONE));
    checkDivPair("w34u2-edge-p256m1-p128p1", p256.subtract(BigInteger.ONE),
        p128.add(BigInteger.ONE));
    checkDivPair("w34u2-edge-p255neg-p128", p255.negate().subtract(BigInteger.ONE), p128);
    checkDivPair("w34u2-edge-exact-pos", BigInteger.valueOf(6), BigInteger.valueOf(3));
    checkDivPair("w34u2-edge-exact-neg", BigInteger.valueOf(-6), BigInteger.valueOf(3));
    checkDivPair("w34u2-edge-exact-negdiv", BigInteger.valueOf(6), BigInteger.valueOf(-3));
    checkDivPair("w34u2-edge-zero-num", BigInteger.ZERO, BigInteger.valueOf(7));
    checkDivPair("w34u2-edge-p256-p128", p256, p128);
    for (String op : new String[] {"quot", "rem", "div", "mod", "quotrem", "divmod"}) {
      Fiber f = fiber();
      Object a = conInteger(BigInteger.valueOf(7));
      Object z = conInteger(BigInteger.ZERO);
      boolean handled = switch (op) {
        case "quot" -> BigNatOps.integerQuot(f, a, z, INFO_IS, INFO_IP, INFO_IN);
        case "rem" -> BigNatOps.integerRem(f, a, z, INFO_IS, INFO_IP, INFO_IN);
        case "div" -> BigNatOps.integerDiv(f, a, z, INFO_IS, INFO_IP, INFO_IN);
        case "mod" -> BigNatOps.integerMod(f, a, z, INFO_IS, INFO_IP, INFO_IN);
        case "quotrem" -> BigNatOps.integerQuotRem(f, a, z, INFO_IS, INFO_IP, INFO_IN);
        default -> BigNatOps.integerDivMod(f, a, z, INFO_IS, INFO_IP, INFO_IN);
      };
      check("w34u2-divzero-" + op, !handled);
    }
  }

  public static void main(String[] args) throws Exception {
    cloneCleanupDirect();
    hofSlotClobber();
    quotRemReuseInterleaved();
    divmodEdges();
    check("fired-positive", fused > 0);
    System.out.println("Wave34UV2VerifiedSub2xCheck: " + checks
        + " checks passed (" + diffCases + " differential, fused=" + fused + ")");
  }
}
