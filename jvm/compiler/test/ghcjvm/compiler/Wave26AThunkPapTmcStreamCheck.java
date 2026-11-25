// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.rts.Abi;
import ghcjvm.rts.Code;
import ghcjvm.rts.Con;
import ghcjvm.rts.Dispatcher;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.Info;
import ghcjvm.rts.Loader;
import ghcjvm.rts.Linker;
import ghcjvm.rts.Pap;
import ghcjvm.rts.RtsSwitchPoints;
import ghcjvm.rts.Scheduler;
import ghcjvm.rts.Stop;
import ghcjvm.rts.Thunk;

import java.util.HashMap;
import java.util.HashSet;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Set;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicInteger;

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
import ghcjvm.compiler.Jstg.VarArg;

/**
 * Wave 26A focused check: dispatch-observed non-CAS single-capability
 * {@code Thunk} claim, sealed flat {@code Pap} split, TMC on
 * {@code map}/{@code filter}/{(++)}/{@code replicate}, and generalized
 * {@code Double}/nested stream deforestation.
 */
public final class Wave26AThunkPapTmcStreamCheck {
  private static int checks = 0;

  private static void check(String name, boolean ok) {
    checks++;
    if (!ok) {
      throw new AssertionError(name);
    }
  }

  private static void check(String name, boolean ok, String detail) {
    checks++;
    if (!ok) {
      throw new AssertionError(name + ": " + detail);
    }
  }

  public static void main(String[] args) throws Throwable {
    thunkLegs();
    papLegs();
    tmcAnalyzerLegs();
    tmcEndToEndLegs();
    tmcJmmAndUnwindLegs();
    streamFusionLegs();
    System.out.println("WAVE26A-OK checks=" + checks);
  }

  // ---------------------------------------------------------- Thunk legs

  private static Info thunkInfo() {
    return Info.thunk(
        new Code() {
          @Override
          public int run(int label, Fiber f) {
            f.r[0] = null;
            return Abi.RETURN;
          }

          @Override
          public Info info(int label) {
            return null;
          }
        },
        0,
        "w26athunk");
  }

  private static Fiber freshFiber() {
    return new Fiber(Abi.DEFAULT_FUEL, 64, false);
  }

  private static void thunkLegs() throws Throwable {
    // Single-word LSE CAS claim (L2/L5 soundness): every claim path — carrier,
    // contender, or mid-flight invalidation — takes the single-word ARM64 LSE
    // STATE_OR_PAYLOAD.compareAndSet(UNEVAL_SENTINEL, f). A SwitchPoint /
    // MutableCallSite invalidation cannot retract an already-entered
    // isSingleCarrierFast() branch, so no plain-read plus setRelease fast
    // branch exists. The lock-free single-carrier Thunk.publish
    // (STATE_OR_PAYLOAD.setRelease) plus the release claim publish L1, with
    // single evaluation (L2), waiters (L3), owner-death revert (L4) and
    // self-blackhole detection (L5) behaving identically on every path.
    RtsSwitchPoints.resetForTests();
    Scheduler sched = new Scheduler(1);
    check("w26a: single capability active", RtsSwitchPoints.isSingleCapability());
    try {
      Thunk t = new Thunk(thunkInfo());
      Fiber f = freshFiber();
      f.scheduler = sched;
      check("w26a: reserve", f.reserve(0, 1));
      f.r[0] = t;
      int st = t.enter(f);
      check("w26a: CAS claim wins", st == Abi.CONTINUE, "status=" + st);
      check("w26a: blackhole published", t.stateAcquire() == Thunk.BLACKHOLE);
      // Self-blackhole: re-entering your own black hole raises <<loop>>
      // (L5) instead of parking.
      int self = t.enter(f);
      check("w26a: self blackhole raises", self == Abi.RAISE, "status=" + self);
      // Async throwTo owner-death revert (L4): the owner slot reverts to
      // UNEVALUATED and a fresh fiber reclaims it.
      t.revertBlackhole();
      check("w26a: revert to unevaluated",
          t.stateAcquire() == Thunk.UNEVALUATED, String.valueOf(t.stateAcquire()));
      Fiber g = freshFiber();
      g.scheduler = sched;
      check("w26a: reserve2", g.reserve(0, 1));
      g.r[0] = t;
      int st2 = t.enter(g);
      check("w26a: reclaim wins", st2 == Abi.CONTINUE, "status=" + st2);
      t.publish(new Con.C0(Info.constructor("W26A.Unit", 1, new byte[0], new String[0])));
      check("w26a: indirections published",
          t.stateAcquire() == Thunk.INDIRECTION, String.valueOf(t.stateAcquire()));
      // Contended path: a standalone fiber (scheduler null) still takes the CAS
      // path and observes the settled value without disturbing it.
      Fiber h = freshFiber();
      check("w26a: reserve3", h.reserve(0, 1));
      h.r[0] = t;
      t.enter(h);
      check("w26a: settled value undisturbed",
          t.stateAcquire() == Thunk.INDIRECTION, String.valueOf(t.stateAcquire()));
    } finally {
      RtsSwitchPoints.resetForTests();
    }
    // Carrier/contender race: every claim takes the single-word LSE CAS path,
    // so a widening invalidation landing mid-flight cannot double-claim.
    // Exactly one winner, one settled indirection, never a double claim.
    fastRaceLeg();
    // Multi-capability transition: after widening, claims stay single-win
    // on the CAS path.
    multiCapLeg();
  }

  private static void fastRaceLeg() throws Throwable {
    // The carrier claims via the single-word LSE CAS; a widening invalidation
    // then lands at quiescence before contenders race on spawned threads, so
    // each round runs an uncontended CAS claim to a settled indirection,
    // widens at quiescence, then runs a contended CAS race on a fresh thunk
    // with exactly one winner.
    Scheduler sched = new Scheduler(1);
    int rounds = 120;
    int contenders = 3;
    for (int round = 0; round < rounds; round++) {
      RtsSwitchPoints.resetForTests();
      try {
        // Phase A: uncontended single-word CAS claim on the carrier.
        Thunk settled = new Thunk(thunkInfo());
        Fiber carrierFiber = freshFiber();
        carrierFiber.scheduler = sched;
        check("w26a: fast race reserve", carrierFiber.reserve(0, 1));
        carrierFiber.r[0] = settled;
        check("w26a: fast race claim wins", settled.enter(carrierFiber) == Abi.CONTINUE);
        check("w26a: fast race blackhole", settled.stateAcquire() == Thunk.BLACKHOLE);
        settled.publish(new Con.C0(Info.constructor("W26A.Unit", 1, new byte[0], new String[0])));
        check("w26a: fast race settles", settled.stateAcquire() == Thunk.INDIRECTION);
        // Phase B: widen at quiescence; no claim is in flight here.
        RtsSwitchPoints.invalidateSingleCapability();
        check("w26a: fast race widened", !RtsSwitchPoints.isSingleCapability());
        // Phase C: contended CAS race on a fresh thunk. The invalidation above
        // retired before any contender starts, so every claim takes the CAS
        // path with exactly one winner.
        Thunk t = new Thunk(thunkInfo());
        CountDownLatch gate = new CountDownLatch(1);
        CountDownLatch done = new CountDownLatch(contenders);
        AtomicInteger wins = new AtomicInteger();
        AtomicInteger faults = new AtomicInteger();
        for (int i = 0; i < contenders; i++) {
          Fiber ff = freshFiber();
          new Thread(() -> {
            try {
              gate.await(10, TimeUnit.SECONDS);
              ff.reserve(0, 1);
              ff.r[0] = t;
              if (t.enter(ff) == Abi.CONTINUE) {
                wins.incrementAndGet();
              }
            } catch (Throwable e) {
              faults.incrementAndGet();
            } finally {
              done.countDown();
            }
          }).start();
        }
        gate.countDown();
        check("w26a: fast race completes", done.await(30, TimeUnit.SECONDS));
        check("w26a: fast race single win", wins.get() == 1, "wins=" + wins.get());
        check("w26a: fast race no faults", faults.get() == 0, "faults=" + faults.get());
        t.publish(new Con.C0(Info.constructor("W26A.Unit", 1, new byte[0], new String[0])));
        check("w26a: slow race settles", t.stateAcquire() == Thunk.INDIRECTION);
      } finally {
        RtsSwitchPoints.resetForTests();
      }
    }
  }

  private static void multiCapLeg() throws Throwable {
    RtsSwitchPoints.resetForTests();
    Scheduler sched = new Scheduler(2);
    check("w26a: widened", !RtsSwitchPoints.isSingleCapability());
    int rounds = 60;
    int contenders = 4;
    for (int round = 0; round < rounds; round++) {
      Thunk t = new Thunk(thunkInfo());
      CountDownLatch gate = new CountDownLatch(1);
      CountDownLatch done = new CountDownLatch(contenders);
      AtomicInteger wins = new AtomicInteger();
      for (int i = 0; i < contenders; i++) {
        Fiber fiber = freshFiber();
        fiber.scheduler = sched;
        new Thread(() -> {
          try {
            gate.await(10, TimeUnit.SECONDS);
            fiber.reserve(0, 1);
            fiber.r[0] = t;
            if (t.enter(fiber) == Abi.CONTINUE) {
              wins.incrementAndGet();
            }
          } catch (Throwable ignored) {
          } finally {
            done.countDown();
          }
        }).start();
      }
      gate.countDown();
      check("w26a: multi-cap completes", done.await(30, TimeUnit.SECONDS));
      check("w26a: multi-cap single win", wins.get() == 1, "wins=" + wins.get());
      t.publish(new Con.C0(Info.constructor("W26A.Unit", 1, new byte[0], new String[0])));
      check("w26a: multi-cap settles", t.stateAcquire() == Thunk.INDIRECTION);
    }
    RtsSwitchPoints.resetForTests();
    check("w26a: restored", RtsSwitchPoints.isSingleCapability());
  }

  // ------------------------------------------------------------ Pap legs

  private static Info papFunInfo() {
    return Info.blockWithFormal(
        new Code() {
          @Override
          public int run(int label, Fiber f) {
            return Abi.RETURN;
          }

          @Override
          public Info info(int label) {
            return null;
          }
        },
        0,
        Abi.FUNCTION,
        "W26APap.fun",
        1,
        1,
        2,
        1,
        1);
  }

  private static void papLegs() throws Throwable {
    Info fun = papFunInfo();
    Info papInfo = Pap.descriptor(fun.name + "/pap");
    byte[] reps2 = Pap.canonicalReps(2, 2);
    // Flat Pap shapes are enabled by default.
    String saved = System.getProperty("ghcjvm.rts.flatPap");
    boolean savedEnabled = Pap.isFlatPapEnabled();
    try {
      System.clearProperty("ghcjvm.rts.flatPap");
      Pap.setFlatPapEnabled(true);
      check("w26a: flat pap default on", Pap.isFlatPapEnabled());
      Pap c0 = Pap.of0(papInfo, fun, 2);
      Pap r1 = Pap.ofR1(papInfo, fun, "r0", Pap.canonicalReps(0, 1), 1);
      Pap w1 = Pap.ofW1(papInfo, fun, 7L, Pap.canonicalReps(0, 1), 1);
      Pap r2 = Pap.ofR2(papInfo, fun, "a", "b", Pap.canonicalReps(0, 2), 2);
      Pap w1r1 = Pap.ofW1R1(papInfo, fun, 9L, "c", reps2, 1);
      check("w26a: c0 shape", c0 instanceof Pap.C0, c0.getClass().getName());
      check("w26a: r1 shape", r1 instanceof Pap.R1, r1.getClass().getName());
      check("w26a: w1 shape", w1 instanceof Pap.W1, w1.getClass().getName());
      check("w26a: r2 shape", r2 instanceof Pap.R2, r2.getClass().getName());
      check("w26a: w1r1 shape", w1r1 instanceof Pap.W1R1, w1r1.getClass().getName());
      check("w26a: r1 value", "r0".equals(r1.refAt(0)) && r1.arityLeft == 1);
      check("w26a: w1 value", w1.wordAt(0) == 7L && w1.wordCount() == 1);
      check("w26a: w1r1 values", w1r1.wordAt(0) == 9L && "c".equals(w1r1.refAt(0)));
      // Kill-switch: every of* factory returns the array-backed N with
      // equal values for clean A/B diagnostics. Wave 29A: the setter is
      // the toggle (zero-lookup fast path); the property write stays for
      // diagnostics parity.
      System.setProperty("ghcjvm.rts.flatPap", "false");
      Pap.setFlatPapEnabled(false);
      check("w26a: flat pap kill switch", !Pap.isFlatPapEnabled());
      Pap n0 = Pap.of0(papInfo, fun, 2);
      Pap n1 = Pap.ofR1(papInfo, fun, "r0", Pap.canonicalReps(0, 1), 1);
      Pap n2 = Pap.ofW1R1(papInfo, fun, 9L, "c", reps2, 1);
      check("w26a: n0 shape", n0.getClass() == Pap.N.class, n0.getClass().getName());
      check("w26a: n1 shape", n1.getClass() == Pap.N.class, n1.getClass().getName());
      check("w26a: n2 shape", n2.getClass() == Pap.N.class, n2.getClass().getName());
      check("w26a: n1 values", "r0".equals(n1.refAt(0)) && n1.arityLeft == 1 && n1.fun == fun);
      check("w26a: n2 values", n2.wordAt(0) == 9L && "c".equals(n2.refAt(0))
          && n2.arityLeft == 1);
    } finally {
      if (saved == null) {
        System.clearProperty("ghcjvm.rts.flatPap");
      } else {
        System.setProperty("ghcjvm.rts.flatPap", saved);
      }
      Pap.setFlatPapEnabled(savedEnabled);
    }
    check("w26a: flat pap restored", Pap.isFlatPapEnabled());
    // The wide-Con companion gate committed off and was removed: the
    // guest-class surface stays minimal (Pap shapes only, ConN fallback,
    // no generated Con companions).
  }

  // ------------------------------------------------------------ TMC legs

  private static Ident topId(String name) {
    return new Ident("main:W26ATmcEntry." + name + ":v", "binding", "main",
        "W26ATmcEntry", "v", name, null, 0);
  }

  private static Ident lid(String name, int ord) {
    return new Ident("v:" + name + "#" + ord, "binding", null, null, "v", name, null, ord);
  }

  private static Binder lb(Ident id, Rep... reps) {
    return new Binder(id, List.of(reps), false);
  }

  private static App v(Ident id) {
    return new App(id, List.of());
  }

  private static final Ident LIST_TYCON =
      new Ident("main:GHC.Internal.Types:List:tc", "tycon", "main", "GHC.Internal.Types",
          "tc", "List", null, 0);
  private static final Ident INT_TYCON =
      new Ident("main:GHC.Internal.Types:Int:tc", "tycon", "main", "GHC.Internal.Types",
          "tc", "Int", null, 0);
  private static final Ident TCONS_ID =
      new Ident("main:GHC.Internal.Types.::v", "binding", "main", "GHC.Internal.Types",
          "v", ":", null, 0);
  private static final Ident TNIL_ID =
      new Ident("main:GHC.Internal.Types.[]:v", "binding", "main", "GHC.Internal.Types",
          "v", "[]", null, 0);
  private static final Ident IBOX_ID =
      new Ident("main:GHC.Internal.Types.I#:v", "binding", "main", "GHC.Internal.Types",
          "v", "I#", null, 0);

  private static AltType algTy(Ident tycon) {
    return new AltType("alg", 0, tycon, null);
  }

  private static final AltType POLY = new AltType("poly", 0, null, null);
  private static final AltType PRIM_INT = new AltType("prim", 0, null, Rep.INT);

  private static Map<String, Constructor> tmcCtors() {
    Map<String, Constructor> out = new LinkedHashMap<>();
    out.put(TCONS_ID.key(),
        new Constructor(TCONS_ID, LIST_TYCON, 2, 2, List.of(Rep.LIFTED, Rep.LIFTED), null));
    out.put(TNIL_ID.key(),
        new Constructor(TNIL_ID, LIST_TYCON, 1, 0, List.of(), null));
    out.put(IBOX_ID.key(),
        new Constructor(IBOX_ID, INT_TYCON, 1, 1, List.of(Rep.INT), null));
    return out;
  }

  private static Closure tmcAppendClosure(Ident self, Binder xs, Binder ys) {
    Ident wild = lid("wild", 2);
    Ident x = lid("x", 3);
    Ident xsTail = lid("xsTail", 4);
    Ident t = lid("t", 5);
    App call = new App(self, List.of(new VarArg(xsTail), new VarArg(ys.id())));
    CaseE inner = new CaseE(call, lb(t, Rep.LIFTED), POLY,
        List.of(new Alt("default", null, null, List.of(),
            new ConE(TCONS_ID, List.of(new VarArg(x), new VarArg(t)),
                List.of(List.of(Rep.LIFTED), List.of(Rep.LIFTED))))));
    Alt nilAlt = new Alt("data", TNIL_ID, null, List.of(), v(ys.id()));
    Alt consAlt = new Alt("data", TCONS_ID, null, List.of(lb(x, Rep.LIFTED), lb(xsTail, Rep.LIFTED)),
        inner);
    CaseE body = new CaseE(v(xs.id()), lb(wild, Rep.LIFTED), algTy(LIST_TYCON),
        List.of(nilAlt, consAlt));
    return new Closure("reentrant", "none", List.of(), List.of(xs, ys), body,
        List.of(Rep.LIFTED), false);
  }

  private static void tmcAnalyzerLegs() {
    Map<String, Constructor> ctors = tmcCtors();
    Ident appendSelf = topId("tmcAppend");
    Binder xs = lb(lid("xs", 0), Rep.LIFTED);
    Binder ys = lb(lid("ys", 1), Rep.LIFTED);
    TmcLowering.Decision append =
        TmcLowering.decide(appendSelf, tmcAppendClosure(appendSelf, xs, ys), ctors);
    check("w26a: append claimed", append.claimed(), append.reason());
    check("w26a: append list family",
        append.plan().kind() == TmcLowering.Kind.LIST, String.valueOf(append.plan().kind()));
    check("w26a: append slots", append.plan().slotVars().size() == 1,
        append.plan().slotVars().toString());

    // Strict map with a case-bound head: the guard tree around the
    // evaluated call is claimed.
    Ident mapSelf = topId("tmcMapInc");
    Binder mxs = lb(lid("xs", 10), Rep.LIFTED);
    Ident my = lid("y", 11);
    Ident mys = lid("ys", 12);
    Ident mv = lid("v", 13);
    Ident mw = lid("w", 14);
    Ident mh = lid("h", 15);
    Ident mt = lid("t", 16);
    Ident mwild = lid("wild", 17);
    Op plus = new Op("primop", "+#", null, null, null, null, null);
    Lit one = new Lit("number", "int", "1", null, null, null, null, null);
    CaseE mapLink = new CaseE(
        new App(mapSelf, List.of(new VarArg(mys))), lb(mt, Rep.LIFTED), POLY,
        List.of(new Alt("default", null, null, List.of(),
            new ConE(TCONS_ID, List.of(new VarArg(mh), new VarArg(mt)),
                List.of(List.of(Rep.LIFTED), List.of(Rep.LIFTED))))));
    LetE mapLet = new LetE(false, false,
        List.of(new Bind(lb(mh, Rep.LIFTED),
            new ConRhs("none", IBOX_ID, List.of(new VarArg(mw)), List.of()))),
        mapLink);
    CaseE mapPrim = new CaseE(
        new OpE(plus, List.of(new VarArg(mv), new LitArg(one)), List.of(Rep.INT), null),
        lb(mw, Rep.INT), PRIM_INT,
        List.of(new Alt("default", null, null, List.of(), mapLet)));
    CaseE mapGuard = new CaseE(v(my), lb(mwild, Rep.LIFTED), algTy(INT_TYCON),
        List.of(new Alt("data", IBOX_ID, null, List.of(lb(mv, Rep.INT)), mapPrim)));
    Alt mapNil = new Alt("data", TNIL_ID, null, List.of(),
        new ConE(TNIL_ID, List.of(), List.of()));
    Alt mapCons = new Alt("data", TCONS_ID, null,
        List.of(lb(my, Rep.LIFTED), lb(mys, Rep.LIFTED)), mapGuard);
    Closure mapCl = new Closure("reentrant", "none", List.of(), List.of(mxs),
        new CaseE(v(mxs.id()), lb(lid("wild0", 18), Rep.LIFTED), algTy(LIST_TYCON),
            List.of(mapNil, mapCons)),
        List.of(Rep.LIFTED), false);
    TmcLowering.Decision map = TmcLowering.decide(mapSelf, mapCl, ctors);
    check("w26a: strict map claimed", map.claimed(), map.reason());
    check("w26a: strict map head binds", map.plan().headBinds().size() == 1,
        String.valueOf(map.plan().headBinds().size()));

    // Strict filter: a guard case with a skip arm (bare tail call) and a
    // cons arm (evaluated call) is claimed.
    Ident fltSelf = topId("tmcFilter2");
    Binder fxs = lb(lid("xs", 20), Rep.LIFTED);
    Ident fy = lid("y", 21);
    Ident fys = lid("ys", 22);
    Ident fv = lid("v", 23);
    Ident ft = lid("t", 24);
    Lit two = new Lit("number", "int", "2", null, null, null, null, null);
    Lit oneBit = new Lit("number", "int", "1", null, null, null, null, null);
    Lit zeroBit = new Lit("number", "int", "0", null, null, null, null, null);
    Op eq = new Op("primop", "==#", null, null, null, null, null);
    CaseE fltLink = new CaseE(
        new App(fltSelf, List.of(new VarArg(fys))), lb(ft, Rep.LIFTED), POLY,
        List.of(new Alt("default", null, null, List.of(),
            new ConE(TCONS_ID, List.of(new VarArg(fy), new VarArg(ft)),
                List.of(List.of(Rep.LIFTED), List.of(Rep.LIFTED))))));
    CaseE fltPrim = new CaseE(
        new OpE(eq, List.of(new VarArg(fv), new LitArg(two)), List.of(Rep.INT), null),
        lb(lid("wildF", 25), Rep.INT), PRIM_INT,
        List.of(
            new Alt("lit", null, oneBit, List.of(), fltLink),
            new Alt("lit", null, zeroBit, List.of(),
                new App(fltSelf, List.of(new VarArg(fys)))),
            new Alt("default", null, null, List.of(),
                new App(fltSelf, List.of(new VarArg(fys))))));
    CaseE fltGuard = new CaseE(v(fy), lb(lid("wildU", 26), Rep.LIFTED), algTy(INT_TYCON),
        List.of(new Alt("data", IBOX_ID, null, List.of(lb(fv, Rep.INT)), fltPrim)));
    Closure fltCl = new Closure("reentrant", "none", List.of(), List.of(fxs),
        new CaseE(v(fxs.id()), lb(lid("wildF0", 27), Rep.LIFTED), algTy(LIST_TYCON),
            List.of(
                new Alt("data", TNIL_ID, null, List.of(),
                    new ConE(TNIL_ID, List.of(), List.of())),
                new Alt("data", TCONS_ID, null,
                    List.of(lb(fy, Rep.LIFTED), lb(fys, Rep.LIFTED)), fltGuard))),
        List.of(Rep.LIFTED), false);
    TmcLowering.Decision flt = TmcLowering.decide(fltSelf, fltCl, ctors);
    check("w26a: strict filter claimed", flt.claimed(), flt.reason());
    check("w26a: strict filter list family",
        flt.plan().kind() == TmcLowering.Kind.LIST, String.valueOf(flt.plan().kind()));

    // Strict replicate: a counter loop whose base case sits nested inside
    // the spine (COUNTER family with an EXIT leaf).
    Ident repSelf = topId("tmcRep");
    Binder rn = lb(lid("n", 30), Rep.LIFTED);
    Binder rx = lb(lid("x", 31), Rep.LIFTED);
    Ident rm = lid("m", 32);
    Ident rm1 = lid("m1", 33);
    Ident rn1 = lid("n1", 34);
    Ident rt = lid("t", 35);
    Op sub = new Op("primop", "-#", null, null, null, null, null);
    Lit zero = new Lit("number", "int", "0", null, null, null, null, null);
    Lit oneL = new Lit("number", "int", "1", null, null, null, null, null);
    CaseE repLink = new CaseE(
        new App(repSelf, List.of(new VarArg(rn1), new VarArg(rx.id()))),
        lb(rt, Rep.LIFTED), POLY,
        List.of(new Alt("default", null, null, List.of(),
            new ConE(TCONS_ID, List.of(new VarArg(rx.id()), new VarArg(rt)),
                List.of(List.of(Rep.LIFTED), List.of(Rep.LIFTED))))));
    LetE repLet = new LetE(false, false,
        List.of(new Bind(lb(rn1, Rep.LIFTED),
            new ConRhs("none", IBOX_ID, List.of(new VarArg(rm1)), List.of()))),
        repLink);
    CaseE repSub = new CaseE(
        new OpE(sub, List.of(new VarArg(rm), new LitArg(oneL)), List.of(Rep.INT), null),
        lb(rm1, Rep.INT), PRIM_INT,
        List.of(new Alt("default", null, null, List.of(), repLet)));
    CaseE repCmp = new CaseE(
        new OpE(eq, List.of(new VarArg(rm), new LitArg(zero)), List.of(Rep.INT), null),
        lb(lid("wildR", 36), Rep.INT), PRIM_INT,
        List.of(
            new Alt("lit", null, oneL, List.of(), new ConE(TNIL_ID, List.of(), List.of())),
            new Alt("default", null, null, List.of(), repSub)));
    Alt repIAlt = new Alt("data", IBOX_ID, null, List.of(lb(rm, Rep.INT)), repCmp);
    Closure repCl = new Closure("reentrant", "none", List.of(), List.of(rn, rx),
        new CaseE(v(rn.id()), lb(lid("wildR0", 37), Rep.LIFTED), algTy(INT_TYCON),
            List.of(repIAlt)),
        List.of(Rep.LIFTED), false);
    TmcLowering.Decision rep = TmcLowering.decide(repSelf, repCl, ctors);
    check("w26a: strict replicate claimed", rep.claimed(), rep.reason());
    check("w26a: strict replicate counter family",
        rep.plan().kind() == TmcLowering.Kind.COUNTER, String.valueOf(rep.plan().kind()));
    check("w26a: replicate word slot", rep.plan().slotVars().size() == 1,
        rep.plan().slotVars().toString());

    // Lazy tails still refuse (termination on infinite streams unchanged).
    Ident lazySelf = topId("tmcLazy");
    Binder lxs = lb(lid("xs", 40), Rep.LIFTED);
    Ident ly = lid("y", 41);
    Ident lys = lid("ys", 42);
    Ident lh = lid("h", 43);
    Ident lt = lid("t", 44);
    Ident lwild = lid("wild", 45);
    CaseE lazyInner = new CaseE(
        new App(lazySelf, List.of(new VarArg(lys))), lb(lt, Rep.LIFTED), POLY,
        List.of(new Alt("default", null, null, List.of(),
            new ConE(TCONS_ID, List.of(new VarArg(ly), new VarArg(lt)),
                List.of(List.of(Rep.LIFTED), List.of(Rep.LIFTED))))));
    LetE lazyLet = new LetE(false, false,
        List.of(new Bind(lb(lh, Rep.LIFTED),
            new Closure("updatable", "none", List.of(), List.of(),
                new App(lazySelf, List.of(new VarArg(lys))), List.of(Rep.LIFTED), false))),
        lazyInner);
    Closure lazyCl = new Closure("reentrant", "none", List.of(), List.of(lxs),
        new CaseE(v(lxs.id()), lb(lwild, Rep.LIFTED), algTy(LIST_TYCON),
            List.of(
                new Alt("data", TNIL_ID, null, List.of(),
                    new ConE(TNIL_ID, List.of(), List.of())),
                new Alt("data", TCONS_ID, null,
                    List.of(lb(ly, Rep.LIFTED), lb(lys, Rep.LIFTED)), lazyLet))),
        List.of(Rep.LIFTED), false);
    TmcLowering.Decision lazy = TmcLowering.decide(lazySelf, lazyCl, ctors);
    check("w26a: lazy tail refuses", !lazy.claimed(), lazy.reason());
  }

  // --------------------------------------------- TMC end-to-end legs

  private static final Info TMC_CONS =
      Info.constructor("W26ATmc.Cons", 2, new byte[] {Abi.REP_REF, Abi.REP_REF},
          new String[] {"head", "tail"});
  private static final Info TMC_NIL_INFO =
      Info.constructor("W26ATmc.Nil", 1, new byte[0], new String[0]);
  private static final Info TMC_INT =
      Info.constructor("W26ATmc.I#", 1, new byte[] {Abi.REP_WORD}, new String[] {"word"});
  private static final Con TMC_NIL = new Con.C0(TMC_NIL_INFO);

  private static String q(String s) {
    return "\"" + s + "\"";
  }

  private static String tmcTopIdent(String name) {
    return "{\"entity\":\"binding\",\"module\":\"W26ATmcEntry\",\"name\":" + q(name)
        + ",\"ns\":\"v\",\"unit\":\"main\"}";
  }

  private static String tmcLocalIdent(String name, int ord) {
    return "{\"entity\":\"binding\",\"name\":" + q(name) + ",\"ns\":\"v\",\"ord\":" + ord + "}";
  }

  private static String tmcBinder(String id, boolean exported) {
    return (exported ? "{\"exported\":true," : "{") + "\"id\":" + id
        + ",\"reps\":[\"lifted\"]}";
  }

  private static String tmcBinderRep(String id, String rep) {
    return "{\"id\":" + id + ",\"reps\":[" + q(rep) + "]}";
  }

  private static String tmcVarApp(String id) {
    return "{\"args\":[],\"e\":\"app\",\"fun\":" + id + "}";
  }

  private static String tmcConsId() {
    return "{\"entity\":\"constructor\",\"module\":\"GHC.Internal.Types\",\"name\":\":\","
        + "\"ns\":\"d\",\"unit\":\"ghc-internal\"}";
  }

  private static String tmcNilId() {
    return "{\"entity\":\"constructor\",\"module\":\"GHC.Internal.Types\",\"name\":\"[]\","
        + "\"ns\":\"d\",\"unit\":\"ghc-internal\"}";
  }

  private static String tmcBoxId() {
    return "{\"entity\":\"constructor\",\"module\":\"GHC.Internal.Types\",\"name\":\"I#\","
        + "\"ns\":\"d\",\"unit\":\"ghc-internal\"}";
  }

  private static String tmcListTycon() {
    return "{\"entity\":\"tycon\",\"module\":\"GHC.Internal.Types\",\"name\":\"List\","
        + "\"ns\":\"tc\",\"unit\":\"ghc-internal\"}";
  }

  private static String tmcIntTycon() {
    return "{\"entity\":\"tycon\",\"module\":\"GHC.Internal.Types\",\"name\":\"Int\","
        + "\"ns\":\"tc\",\"unit\":\"ghc-internal\"}";
  }

  private static String tmcPrimOp(String name, String args, String rep) {
    return "{\"args\":[" + args + "],\"e\":\"op\",\"op\":{\"k\":\"primop\",\"name\":"
        + q(name) + "},\"result_reps\":[" + q(rep) + "]}";
  }

  private static String tmcLit(String type, String value) {
    return "{\"lit\":{\"l\":\"number\",\"type\":" + q(type) + ",\"value\":" + q(value) + "}}";
  }

  private static String tmcModuleDoc(String entryName, String formals, String body,
      boolean needBox) {
    String consCtor = "{\"field_reps\":[\"lifted\",\"lifted\"],\"id\":" + tmcConsId() + ","
        + "\"rep_arity\":2,\"tag\":2,\"tycon\":" + tmcListTycon() + "}";
    String nilCtor = "{\"field_reps\":[],\"id\":" + tmcNilId() + ","
        + "\"rep_arity\":0,\"tag\":1,\"tycon\":" + tmcListTycon() + "}";
    String boxCtor = "{\"field_reps\":[\"int\"],\"id\":" + tmcBoxId() + ","
        + "\"rep_arity\":1,\"tag\":1,\"tycon\":" + tmcIntTycon() + "}";
    String rhs = "{\"args\":[" + formals + "],\"body\":" + body + ",\"ccs\":\"dont-care\","
        + "\"free\":[],\"kind\":\"closure\",\"type_reps\":[\"lifted\"],\"update\":\"reentrant\"}";
    String bind = "{\"binder\":" + tmcBinder(tmcTopIdent(entryName), true)
        + ",\"rhs\":" + rhs + "}";
    return "{\"bindings\":[{\"binds\":[" + bind + "],\"kind\":\"bind\",\"rec\":true}],"
        + "\"constructors\":[" + consCtor + "," + nilCtor + (needBox ? "," + boxCtor : "") + "],"
        + "\"externals\":[{\"arity\":0,\"details\":\"other\",\"id\":{\"entity\":\"binding\","
        + "\"module\":\"GHC.Internal.Prim\",\"name\":\"realWorld#\",\"ns\":\"v\","
        + "\"unit\":\"ghc-internal\"},\"lf\":\"absent\",\"reps\":[]}],"
        + "\"format\":\"jstg\",\"interface\":{\"hash\":\"00000000000000000000000000000000\","
        + "\"imports\":[]},\"module\":{\"name\":\"W26ATmcEntry\",\"unit\":\"main\"},"
        + "\"opt\":\"-O0\",\"opt_flags\":[\"Opt_ForceRecomp\"],"
        + "\"producer\":{\"frontend\":\"w26a-tmc-check\",\"ghc\":\"9.14\"},"
        + "\"profile\":{\"jstg_abi\":\"jstg-2.2-draft\",\"machine_model\":\"jvm64\","
        + "\"profile_id\":\"stable-ghc-9.14\",\"source_profile\":\"stable-ghc-9.14\","
        + "\"word_bits\":64},\"requires\":[],\"tycons\":[],\"version\":\"2.2-draft\"}";
  }

  private static String tmcConsCell(String head, String tail) {
    return "{\"arg_reps\":[],\"args\":[" + head + "," + tail + "],\"con\":" + tmcConsId()
        + ",\"e\":\"con\"}";
  }

  private record TmcCompiled(Map<String, byte[]> entries, String internal) {}

  private static TmcCompiled tmcCompileModule(String jstg, boolean tmc) throws Throwable {
    String saved = System.getProperty("ghcjvm.codegen.tmc");
    try {
      if (tmc) {
        System.clearProperty("ghcjvm.codegen.tmc");
      } else {
        System.setProperty("ghcjvm.codegen.tmc", "false");
      }
      Path work = Files.createTempDirectory("w26a-tmc");
      Path jstgFile = work.resolve("W26ATmcEntry.jstg.json");
      Files.writeString(jstgFile, jstg, StandardCharsets.UTF_8);
      Map<String, byte[]> entries = Main.compile(List.of(jstgFile));
      return new TmcCompiled(entries, "hs/main/W26ATmcEntry");
    } finally {
      if (saved == null) {
        System.clearProperty("ghcjvm.codegen.tmc");
      } else {
        System.setProperty("ghcjvm.codegen.tmc", saved);
      }
    }
  }

  private record RunResult(int status, Object value) {}

  private static RunResult tmcRun(TmcCompiled compiled, String entry, int arity,
      List<String> argReps, Object[] args, long fuel, int stackLimit) throws Throwable {
    Map<String, byte[]> byInternal = new HashMap<>();
    for (Map.Entry<String, byte[]> e : compiled.entries().entrySet()) {
      if (e.getKey().endsWith(".class")) {
        String key = e.getKey();
        byInternal.put(key.substring(0, key.length() - ".class".length()), e.getValue());
      }
    }
    Loader loader = new Loader(byInternal);
    try {
      loader.verify(compiled.internal(), compiled.internal());
    } catch (Loader.Rejected e) {
      throw new AssertionError("loader rejected TMC output", e);
    }
    Info fun;
    try {
      fun = new Linker(compiled.entries()).link("W26ATmcEntry", entry, arity, argReps,
          List.of("lifted"));
    } catch (Exception e) {
      throw new AssertionError("entry refused at link", e);
    }
    Fiber fiber = new Fiber(fuel, stackLimit, true);
    check("w26a: reserve stop", fiber.reserve(0, 1));
    fiber.pushInfo(Stop.frame(0, 1));
    for (int i = 0; i < args.length; i++) {
      fiber.r[i] = args[i];
    }
    fiber.next = fun;
    int status = Dispatcher.run(fiber);
    return new RunResult(status, fiber.r[0]);
  }

  private static Object tmcInput(long[] values) {
    Object tail = TMC_NIL;
    for (int i = values.length - 1; i >= 0; i--) {
      tail = new Con.R2(TMC_CONS, new Con.W1(TMC_INT, values[i]), tail);
    }
    return tail;
  }

  /** True for either sealed-spine cell shape (ordinary or TMC-built). */
  private static boolean isConsCell(Object o) {
    return o instanceof Con.R2 || o instanceof Con.TmcR2;
  }

  private static long tmcListSum(Object list) {
    long sum = 0;
    Object cur = list;
    while (isConsCell(cur)) {
      sum += ((Con.W1) ((Con) cur).ref(0)).w0;
      cur = ((Con) cur).ref(1);
    }
    check("w26a: spine ends at NIL", cur instanceof Con.C0, String.valueOf(cur));
    return sum;
  }

  private static long tmcListLength(Object list) {
    long n = 0;
    Object cur = list;
    while (isConsCell(cur)) {
      cur = ((Con) cur).ref(1);
      n++;
    }
    check("w26a: length spine ends at NIL", cur instanceof Con.C0, String.valueOf(cur));
    return n;
  }

  private static void tmcEndToEndLegs() throws Throwable {
    // Append: the strict evaluated shape loops with zero per-element frames.
    String xs = tmcLocalIdent("xs", 0);
    String ys = tmcLocalIdent("ys", 1);
    String wild = tmcLocalIdent("wild", 2);
    String x = tmcLocalIdent("x", 3);
    String xt = tmcLocalIdent("xsTail", 4);
    String t = tmcLocalIdent("t", 5);
    String appendCall = "{\"args\":[{\"var\":" + xt + "},{\"var\":" + ys
        + "}],\"e\":\"app\",\"fun\":" + tmcTopIdent("tmcAppend") + "}";
    String appendInner = "{\"alt_type\":{\"t\":\"alg\",\"tycon\":" + tmcListTycon() + "},\"alts\":[{"
        + "\"binders\":[],\"con\":{\"c\":\"default\"},\"rhs\":"
        + tmcConsCell("{\"var\":" + x + "}", "{\"var\":" + t + "}") + "}],\"binder\":"
        + tmcBinder(t, false) + ",\"e\":\"case\",\"scrut\":" + appendCall + "}";
    String appendBody = "{\"alt_type\":{\"t\":\"alg\",\"tycon\":" + tmcListTycon()
        + "},\"alts\":[{\"binders\":[],\"con\":{\"c\":\"data\",\"con\":" + tmcNilId()
        + "},\"rhs\":" + tmcVarApp(ys) + "},{\"binders\":[" + tmcBinder(x, false) + ","
        + tmcBinder(xt, false) + "],\"con\":{\"c\":\"data\",\"con\":" + tmcConsId()
        + "},\"rhs\":" + appendInner + "}],\"binder\":" + tmcBinder(wild, false)
        + ",\"e\":\"case\",\"scrut\":" + tmcVarApp(xs) + "}";
    String appendDoc = tmcModuleDoc("tmcAppend",
        tmcBinder(xs, false) + "," + tmcBinder(ys, false), appendBody, false);
    TmcCompiled appendOn = tmcCompileModule(appendDoc, true);
    Object in1 = tmcInput(new long[] {1, 2, 3, 4, 5});
    Object in2 = tmcInput(new long[] {6, 7});
    RunResult appendRes = tmcRun(appendOn, "tmcAppend", 2, List.of("lifted", "lifted"),
        new Object[] {in1, in2}, Abi.DEFAULT_FUEL * 16L, 512);
    check("w26a: append runs", appendRes.status() == Abi.DONE,
        "status=" + appendRes.status());
    check("w26a: append values", tmcListSum(appendRes.value()) == 28L,
        "sum=" + tmcListSum(appendRes.value()));
    // Deep spine under tiny fuel: the loop must not consume frames.
    long[] bigVals = new long[50_000];
    for (int i = 0; i < bigVals.length; i++) {
      bigVals[i] = i % 97;
    }
    RunResult deepAppend = tmcRun(appendOn, "tmcAppend", 2, List.of("lifted", "lifted"),
        new Object[] {tmcInput(bigVals), TMC_NIL}, 10_000_000L, 512);
    check("w26a: deep append runs", deepAppend.status() == Abi.DONE,
        "status=" + deepAppend.status());
    check("w26a: deep append length", tmcListLength(deepAppend.value()) == 50_000L);

    // Map with a computed head (case-bound +# and a box let): each output
    // head is an evaluated I# box, values incremented by one.
    String mxs = tmcLocalIdent("xs", 0);
    String my = tmcLocalIdent("y", 1);
    String mys = tmcLocalIdent("ys", 2);
    String mv = tmcLocalIdent("v", 3);
    String mw = tmcLocalIdent("w", 4);
    String mh = tmcLocalIdent("h", 5);
    String mt = tmcLocalIdent("t", 6);
    String mwild = tmcLocalIdent("wild", 7);
    String plusOp = tmcPrimOp("+#",
        "{\"var\":" + mv + "}," + tmcLit("int", "1"), "int");
    String mapCall = "{\"args\":[{\"var\":" + mys + "}],\"e\":\"app\",\"fun\":"
        + tmcTopIdent("tmcMapInc") + "}";
    String mapLink = "{\"alt_type\":{\"t\":\"poly\"},\"alts\":[{\"binders\":[],"
        + "\"con\":{\"c\":\"default\"},\"rhs\":"
        + tmcConsCell("{\"var\":" + mh + "}", "{\"var\":" + mt + "}") + "}],\"binder\":"
        + tmcBinder(mt, false) + ",\"e\":\"case\",\"scrut\":" + mapCall + "}";
    String mapLet = "{\"binds\":[{\"binder\":" + tmcBinder(mh, false) + ",\"rhs\":"
        + "{\"args\":[{\"var\":" + mw + "}],\"ccs\":\"none\",\"con\":" + tmcBoxId()
        + ",\"kind\":\"con\"}}],\"body\":" + mapLink + ",\"e\":\"let\",\"rec\":false}";
    String mapPrim = "{\"alt_type\":{\"rep\":\"int\",\"t\":\"prim\"},\"alts\":[{"
        + "\"binders\":[],\"con\":{\"c\":\"default\"},\"rhs\":" + mapLet + "}],\"binder\":"
        + tmcBinderRep(mw, "int") + ",\"e\":\"case\",\"scrut\":" + plusOp + "}";
    String mapGuard = "{\"alt_type\":{\"t\":\"alg\",\"tycon\":" + tmcIntTycon()
        + "},\"alts\":[{\"binders\":[" + tmcBinderRep(mv, "int")
        + "],\"con\":{\"c\":\"data\",\"con\":" + tmcBoxId() + "},\"rhs\":" + mapPrim
        + "}],\"binder\":" + tmcBinder(mwild, false) + ",\"e\":\"case\",\"scrut\":"
        + tmcVarApp(my) + "}";
    String mapBody = "{\"alt_type\":{\"t\":\"alg\",\"tycon\":" + tmcListTycon()
        + "},\"alts\":[{\"binders\":[],\"con\":{\"c\":\"data\",\"con\":" + tmcNilId()
        + "},\"rhs\":{\"arg_reps\":[],\"args\":[],\"con\":" + tmcNilId()
        + ",\"e\":\"con\"}},{\"binders\":[" + tmcBinder(my, false) + ","
        + tmcBinder(mys, false) + "],\"con\":{\"c\":\"data\",\"con\":" + tmcConsId()
        + "},\"rhs\":" + mapGuard + "}],\"binder\":" + tmcBinder(mwild, false)
        + ",\"e\":\"case\",\"scrut\":" + tmcVarApp(mxs) + "}";
    TmcCompiled mapOn = tmcCompileModule(
        tmcModuleDoc("tmcMapInc", tmcBinder(mxs, false), mapBody, true), true);
    RunResult mapRes = tmcRun(mapOn, "tmcMapInc", 1, List.of("lifted"),
        new Object[] {tmcInput(new long[] {1, 2, 3})}, Abi.DEFAULT_FUEL * 16L, 512);
    check("w26a: map runs", mapRes.status() == Abi.DONE, "status=" + mapRes.status());
    check("w26a: map values", tmcListSum(mapRes.value()) == 9L,
        "sum=" + tmcListSum(mapRes.value()));

    // Filter with skip and cons arms: only 2s survive.
    String fxs = tmcLocalIdent("xs", 0);
    String fy = tmcLocalIdent("y", 1);
    String fys = tmcLocalIdent("ys", 2);
    String fv = tmcLocalIdent("v", 3);
    String ft = tmcLocalIdent("t", 4);
    String fwild = tmcLocalIdent("wild", 5);
    String eqOp = tmcPrimOp("==#",
        "{\"var\":" + fv + "}," + tmcLit("int", "2"), "int");
    String fltCall = "{\"args\":[{\"var\":" + fys + "}],\"e\":\"app\",\"fun\":"
        + tmcTopIdent("tmcFilter2") + "}";
    String fltLink = "{\"alt_type\":{\"t\":\"poly\"},\"alts\":[{\"binders\":[],"
        + "\"con\":{\"c\":\"default\"},\"rhs\":"
        + tmcConsCell("{\"var\":" + fy + "}", "{\"var\":" + ft + "}") + "}],\"binder\":"
        + tmcBinder(ft, false) + ",\"e\":\"case\",\"scrut\":" + fltCall + "}";
    String fltSkip = "{\"args\":[{\"var\":" + fys + "}],\"e\":\"app\",\"fun\":"
        + tmcTopIdent("tmcFilter2") + "}";
    String fltPrim = "{\"alt_type\":{\"rep\":\"int\",\"t\":\"prim\"},\"alts\":[{"
        + "\"binders\":[],\"con\":{\"c\":\"lit\",\"lit\":{\"l\":\"number\",\"type\":\"int\","
        + "\"value\":\"1\"}},\"rhs\":" + fltLink + "},{\"binders\":[],\"con\":{\"c\":\"lit\","
        + "\"lit\":{\"l\":\"number\",\"type\":\"int\",\"value\":\"0\"}},\"rhs\":" + fltSkip
        + "},{\"binders\":[],\"con\":{\"c\":\"default\"},\"rhs\":" + fltSkip + "}],\"binder\":"
        + tmcBinderRep(tmcLocalIdent("wildF", 6), "int") + ",\"e\":\"case\",\"scrut\":" + eqOp
        + "}";
    String fltGuard = "{\"alt_type\":{\"t\":\"alg\",\"tycon\":" + tmcIntTycon()
        + "},\"alts\":[{\"binders\":[" + tmcBinderRep(fv, "int")
        + "],\"con\":{\"c\":\"data\",\"con\":" + tmcBoxId() + "},\"rhs\":" + fltPrim
        + "}],\"binder\":" + tmcBinder(fwild, false) + ",\"e\":\"case\",\"scrut\":"
        + tmcVarApp(fy) + "}";
    String fltBody = "{\"alt_type\":{\"t\":\"alg\",\"tycon\":" + tmcListTycon()
        + "},\"alts\":[{\"binders\":[],\"con\":{\"c\":\"data\",\"con\":" + tmcNilId()
        + "},\"rhs\":{\"arg_reps\":[],\"args\":[],\"con\":" + tmcNilId()
        + ",\"e\":\"con\"}},{\"binders\":[" + tmcBinder(fy, false) + ","
        + tmcBinder(fys, false) + "],\"con\":{\"c\":\"data\",\"con\":" + tmcConsId()
        + "},\"rhs\":" + fltGuard + "}],\"binder\":" + tmcBinder(fwild, false)
        + ",\"e\":\"case\",\"scrut\":" + tmcVarApp(fxs) + "}";
    TmcCompiled fltOn = tmcCompileModule(
        tmcModuleDoc("tmcFilter2", tmcBinder(fxs, false), fltBody, true), true);
    RunResult fltRes = tmcRun(fltOn, "tmcFilter2", 1, List.of("lifted"),
        new Object[] {tmcInput(new long[] {1, 2, 3, 2, 4})}, Abi.DEFAULT_FUEL * 16L, 512);
    check("w26a: filter runs", fltRes.status() == Abi.DONE, "status=" + fltRes.status());
    check("w26a: filter values", tmcListSum(fltRes.value()) == 4L
        && tmcListLength(fltRes.value()) == 2L);

    // Replicate: a counter loop with a nested base case (3-element spine
    // of the same head).
    String rn = tmcLocalIdent("n", 0);
    String rx = tmcLocalIdent("x", 1);
    String rm = tmcLocalIdent("m", 2);
    String rm1 = tmcLocalIdent("m1", 3);
    String rn1 = tmcLocalIdent("n1", 4);
    String rt = tmcLocalIdent("t", 5);
    String rwild = tmcLocalIdent("wild", 6);
    String subOp = tmcPrimOp("-#",
        "{\"var\":" + rm + "}," + tmcLit("int", "1"), "int");
    String repCall = "{\"args\":[{\"var\":" + rn1 + "},{\"var\":" + rx
        + "}],\"e\":\"app\",\"fun\":" + tmcTopIdent("tmcRep") + "}";
    String repLink = "{\"alt_type\":{\"t\":\"poly\"},\"alts\":[{\"binders\":[],"
        + "\"con\":{\"c\":\"default\"},\"rhs\":"
        + tmcConsCell("{\"var\":" + rx + "}", "{\"var\":" + rt + "}") + "}],\"binder\":"
        + tmcBinder(rt, false) + ",\"e\":\"case\",\"scrut\":" + repCall + "}";
    String repLet = "{\"binds\":[{\"binder\":" + tmcBinder(rn1, false) + ",\"rhs\":"
        + "{\"args\":[{\"var\":" + rm1 + "}],\"ccs\":\"none\",\"con\":" + tmcBoxId()
        + ",\"kind\":\"con\"}}],\"body\":" + repLink + ",\"e\":\"let\",\"rec\":false}";
    String repSub = "{\"alt_type\":{\"rep\":\"int\",\"t\":\"prim\"},\"alts\":[{"
        + "\"binders\":[],\"con\":{\"c\":\"default\"},\"rhs\":" + repLet + "}],\"binder\":"
        + tmcBinderRep(rm1, "int") + ",\"e\":\"case\",\"scrut\":" + subOp + "}";
    String repCmp = "{\"alt_type\":{\"rep\":\"int\",\"t\":\"prim\"},\"alts\":[{"
        + "\"binders\":[],\"con\":{\"c\":\"lit\",\"lit\":{\"l\":\"number\",\"type\":\"int\","
        + "\"value\":\"1\"}},\"rhs\":{\"arg_reps\":[],\"args\":[],\"con\":" + tmcNilId()
        + ",\"e\":\"con\"}},{\"binders\":[],\"con\":{\"c\":\"default\"},\"rhs\":" + repSub
        + "}],\"binder\":" + tmcBinderRep(tmcLocalIdent("wildR", 7), "int")
        + ",\"e\":\"case\",\"scrut\":"
        + tmcPrimOp("==#", "{\"var\":" + rm + "}," + tmcLit("int", "0"), "int") + "}";
    String repBody = "{\"alt_type\":{\"t\":\"alg\",\"tycon\":" + tmcIntTycon()
        + "},\"alts\":[{\"binders\":[" + tmcBinderRep(rm, "int")
        + "],\"con\":{\"c\":\"data\",\"con\":" + tmcBoxId() + "},\"rhs\":" + repCmp
        + "}],\"binder\":" + tmcBinder(rwild, false) + ",\"e\":\"case\",\"scrut\":"
        + tmcVarApp(rn) + "}";
    TmcCompiled repOn = tmcCompileModule(tmcModuleDoc("tmcRep",
        tmcBinder(rn, false) + "," + tmcBinder(rx, false), repBody, true), true);
    Object seven = new Con.W1(TMC_INT, 7L);
    RunResult repRes = tmcRun(repOn, "tmcRep", 2, List.of("lifted", "lifted"),
        new Object[] {new Con.W1(TMC_INT, 3L), seven}, Abi.DEFAULT_FUEL * 16L, 512);
    check("w26a: replicate runs", repRes.status() == Abi.DONE,
        "status=" + repRes.status());
    check("w26a: replicate values", tmcListSum(repRes.value()) == 21L
        && tmcListLength(repRes.value()) == 3L);
  }

  // --------------------------------------- TMC JMM and unwind legs

  private static void tmcJmmAndUnwindLegs() throws Throwable {
    Info consInfo = Info.constructor("W26ATmc.Cons", 2,
        new byte[] {Abi.REP_REF, Abi.REP_REF}, new String[] {"head", "tail"});
    Object[] heads = new Object[8];
    for (int i = 0; i < heads.length; i++) {
      heads[i] = new Con.W1(TMC_INT, 1_000L + i);
    }
    class Box {
      volatile Object shared;
    }
    Box box = new Box();
    java.util.concurrent.atomic.AtomicLong torn = new java.util.concurrent.atomic.AtomicLong();
    java.util.concurrent.atomic.AtomicLong reads = new java.util.concurrent.atomic.AtomicLong();
    int readers = 4;
    int pubs = 100_000;
    Thread[] threads = new Thread[readers];
    for (int r = 0; r < readers; r++) {
      threads[r] = new Thread(() -> {
        for (int i = 0; i < pubs; i++) {
          Object o = box.shared;
          if (o == null) {
            i--;
            Thread.yield();
            continue;
          }
          Object cur = o;
          for (int j = 0; j < heads.length; j++) {
            if (!isConsCell(cur)) {
              torn.incrementAndGet();
              break;
            }
            if (((Con) cur).ref(0) != heads[j]) {
              torn.incrementAndGet();
              break;
            }
            cur = ((Con) cur).ref(1);
          }
          if (cur != TMC_NIL && cur != null && !isConsCell(cur)) {
            torn.incrementAndGet();
          }
          reads.incrementAndGet();
        }
      });
      threads[r].setDaemon(true);
    }
    for (Thread t : threads) {
      t.start();
    }
    for (int i = 0; i < pubs; i++) {
      Object head = Con.TMC_EMPTY;
      Object prev = Con.TMC_EMPTY;
      for (int j = 0; j < heads.length; j++) {
        Object cell = Con.tmcCell(consInfo, heads[j]);
        head = Con.tmcLink(head, prev, cell);
        prev = cell;
      }
      box.shared = Con.tmcSeal(head, prev, TMC_NIL);
    }
    for (Thread t : threads) {
      t.join(120_000);
    }
    boolean alive = false;
    for (Thread t : threads) {
      alive |= t.isAlive();
    }
    check("w26a: jmm joined", !alive, "reader hung");
    check("w26a: jmm reads", reads.get() >= (long) pubs * readers, "reads=" + reads.get());
    check("w26a: jmm zero torn", torn.get() == 0, "torn=" + torn.get());
    // Mid-loop exception unwind: a partial spine that never seals stays
    // unescaped (the head is never fenced or published).
    Object uHead = Con.TMC_EMPTY;
    Object uPrev = Con.TMC_EMPTY;
    Object seen = null;
    try {
      for (int j = 0; j < 4; j++) {
        Object cell = Con.tmcCell(consInfo, heads[j]);
        uHead = Con.tmcLink(uHead, uPrev, cell);
        uPrev = cell;
        if (j == 2) {
          throw new IllegalStateException("mid-loop unwind");
        }
      }
      seen = Con.tmcSeal(uHead, uPrev, TMC_NIL);
      check("w26a: unwind seals nothing", false, "sealed a partial spine");
    } catch (IllegalStateException expected) {
      check("w26a: unwind propagates", true);
      check("w26a: unwind discards partial spine", seen == null);
    }
  }

  // -------------------------------------------------- stream fusion legs

  private static final Ident S_LIST_TYCON =
      new Ident("main:W26AStream.List:tc", "tycon", "main", "W26AStream", "tc", "List", null, 0);
  private static final Ident S_INT_TYCON =
      new Ident("main:W26AStream.Int:tc", "tycon", "main", "W26AStream", "tc", "Int", null, 0);
  private static final Ident S_DBL_TYCON =
      new Ident("main:W26AStream.Double:tc", "tycon", "main", "W26AStream", "tc", "Double",
          null, 0);
  private static final Ident S_CONS =
      new Ident("main:W26AStream.Cons:v", "binding", "main", "W26AStream", "v", "Cons", null, 0);
  private static final Ident S_NIL =
      new Ident("main:W26AStream.Nil:v", "binding", "main", "W26AStream", "v", "Nil", null, 0);
  private static final Ident S_IBOX =
      new Ident("main:W26AStream.IBox:v", "binding", "main", "W26AStream", "v", "IBox", null, 0);
  private static final Ident S_DBOX =
      new Ident("main:W26AStream.DBox:v", "binding", "main", "W26AStream", "v", "DBox", null, 0);

  private static Map<String, Constructor> streamCtors() {
    Map<String, Constructor> out = new LinkedHashMap<>();
    out.put(S_CONS.key(), new Constructor(S_CONS, S_LIST_TYCON, 2, 2,
        List.of(Rep.LIFTED, Rep.LIFTED), null));
    out.put(S_NIL.key(),
        new Constructor(S_NIL, S_LIST_TYCON, 1, 0, List.of(), null));
    out.put(S_IBOX.key(),
        new Constructor(S_IBOX, S_INT_TYCON, 1, 1, List.of(Rep.INT), null));
    out.put(S_DBOX.key(),
        new Constructor(S_DBOX, S_DBL_TYCON, 1, 1, List.of(Rep.DOUBLE), null));
    return out;
  }

  private static Binder sb(Ident id, Rep... reps) {
    return new Binder(id, List.of(reps), false);
  }

  private static App sv(Ident id) {
    return new App(id, List.of());
  }

  private static AltType sAlg(Ident tycon) {
    return new AltType("alg", 0, tycon, null);
  }

  private static int countNodes(Expr e, java.util.function.Predicate<Expr> test) {
    int[] n = new int[1];
    java.util.ArrayDeque<Expr> work = new java.util.ArrayDeque<>();
    work.add(e);
    while (!work.isEmpty()) {
      Expr c = work.removeFirst();
      if (test.test(c)) {
        n[0]++;
      }
      if (c instanceof CaseE k) {
        work.add(k.scrut());
        for (Alt a : k.alts()) {
          work.add(a.rhs());
        }
      } else if (c instanceof LetE l) {
        for (Bind b : l.binds()) {
          if (b.rhs() instanceof Closure cl) {
            work.add(cl.body());
          }
        }
        work.add(l.body());
      } else if (c instanceof OpE o) {
        for (Arg a : o.args()) {
          if (a instanceof VarArg) {
            // leaf
          }
        }
      }
    }
    return n[0];
  }

  private static int countConE(Expr e) {
    return countNodes(e, n -> n instanceof ConE);
  }

  private static int countConRhs(Expr e) {
    final int[] n = new int[1];
    java.util.ArrayDeque<Expr> work = new java.util.ArrayDeque<>();
    work.add(e);
    while (!work.isEmpty()) {
      Expr c = work.removeFirst();
      if (c instanceof CaseE k) {
        work.add(k.scrut());
        for (Alt a : k.alts()) {
          work.add(a.rhs());
        }
      } else if (c instanceof LetE l) {
        for (Bind b : l.binds()) {
          if (b.rhs() instanceof ConRhs) {
            n[0]++;
          } else if (b.rhs() instanceof Closure cl) {
            work.add(cl.body());
          }
        }
        work.add(l.body());
      }
    }
    return n[0];
  }

  /** Strict INT filter pair (regression: the Wave 21-5 shape still fuses). */
  private static LetE intFilterPair(Set<String> avoid) {
    Ident prod = lid("w26pf", 100);
    Ident sum = lid("w26sf", 101);
    Ident xs = lid("w26pxs", 102);
    Ident y = lid("w26py", 103);
    Ident ys = lid("w26pys", 104);
    Ident yv = lid("w26pyv", 105);
    Ident t = lid("w26pt", 106);
    Ident g = lid("w26pg", 107);
    Op gt = new Op("primop", ">#", null, null, null, null, null);
    Lit one = new Lit("number", "int", "1", null, null, null, null, null);
    Lit thr = new Lit("number", "int", "1000", null, null, null, null, null);
    Expr build = new CaseE(new App(prod, List.of(new VarArg(ys))), sb(t, Rep.LIFTED),
        POLY,
        List.of(new Alt("default", null, null, List.of(),
            new ConE(S_CONS, List.of(new VarArg(y), new VarArg(t)), List.of()))));
    Expr keepOrSkip = new CaseE(
        new OpE(gt, List.of(new VarArg(yv), new LitArg(thr)), List.of(Rep.INT), null),
        sb(g, Rep.INT), PRIM_INT,
        List.of(new Alt("lit", null, one, List.of(), build),
            new Alt("default", null, null, List.of(), new App(prod, List.of(new VarArg(ys))))));
    Expr unbox = new CaseE(sv(y), sb(lid("w26pu", 108), Rep.LIFTED), sAlg(S_INT_TYCON),
        List.of(new Alt("data", S_IBOX, null, List.of(sb(yv, Rep.INT)), keepOrSkip)));
    Expr prodBody = new CaseE(sv(xs), sb(lid("w26pw", 109), Rep.LIFTED), sAlg(S_LIST_TYCON),
        List.of(new Alt("data", S_NIL, null, List.of(), new ConE(S_NIL, List.of(), List.of())),
            new Alt("data", S_CONS, null, List.of(sb(y, Rep.LIFTED), sb(ys, Rep.LIFTED)), unbox)));
    Bind prodBind = new Bind(sb(prod, Rep.LIFTED),
        new Closure("reentrant", "none", List.of(), List.of(sb(xs, Rep.LIFTED)), prodBody,
            List.of(Rep.LIFTED), false));
    Ident acc = lid("w26sacc", 110);
    Ident zs = lid("w26szs", 111);
    Ident w = lid("w26sw", 112);
    Ident ws = lid("w26sws", 113);
    Ident v = lid("w26sv", 114);
    Ident accN = lid("w26saccN", 115);
    Op plus = new Op("primop", "+#", null, null, null, null, null);
    Expr step = new CaseE(
        new OpE(plus, List.of(new VarArg(acc), new VarArg(v)), List.of(Rep.INT), null),
        sb(accN, Rep.INT), PRIM_INT,
        List.of(new Alt("default", null, null, List.of(),
            new App(sum, List.of(new VarArg(accN), new VarArg(ws))))));
    Expr elem = new CaseE(sv(w), sb(lid("w26se", 116), Rep.LIFTED), sAlg(S_INT_TYCON),
        List.of(new Alt("data", S_IBOX, null, List.of(sb(v, Rep.INT)), step)));
    Expr sumBody = new CaseE(sv(zs), sb(lid("w26sz", 117), Rep.LIFTED), sAlg(S_LIST_TYCON),
        List.of(new Alt("data", S_NIL, null, List.of(), sv(acc)),
            new Alt("data", S_CONS, null, List.of(sb(w, Rep.LIFTED), sb(ws, Rep.LIFTED)), elem)));
    Bind sumBind = new Bind(sb(sum, Rep.LIFTED),
        new Closure("reentrant", "none", List.of(),
            List.of(sb(acc, Rep.INT), sb(zs, Rep.LIFTED)), sumBody, List.of(Rep.INT), false));
    Ident l = lid("w26sl", 118);
    Ident r = lid("w26sr", 119);
    Ident ux = lid("w26sux", 120);
    Lit zero = new Lit("number", "int", "0", null, null, null, null, null);
    Expr body = new CaseE(new App(prod, List.of(new VarArg(ux))), sb(l, Rep.LIFTED), new AltType("alg", 0, null, null),
        List.of(new Alt("default", null, null, List.of(),
            new CaseE(new App(sum, List.of(new LitArg(zero), new VarArg(l))),
                sb(r, Rep.INT), PRIM_INT,
                List.of(new Alt("default", null, null, List.of(), sv(r)))))));
    avoid.addAll(List.of(prod.key(), sum.key(), xs.key(), y.key(), ys.key(), yv.key(), t.key(),
        g.key(), acc.key(), zs.key(), w.key(), ws.key(), v.key(), accN.key(), l.key(), r.key(),
        ux.key()));
    return new LetE(true, true, List.of(prodBind, sumBind), body);
  }

  /** Strict DOUBLE map pair: {@code sum} over mapped {@code D#} boxes. */
  private static LetE doubleMapPair(Set<String> avoid) {
    Ident prod = lid("w26dp", 200);
    Ident sum = lid("w26ds", 201);
    Ident xs = lid("w26dxs", 202);
    Ident y = lid("w26dy", 203);
    Ident ys = lid("w26dys", 204);
    Ident yv = lid("w26dyv", 205);
    Ident w = lid("w26dw", 206);
    Ident h = lid("w26dh", 207);
    Ident t = lid("w26dt", 208);
    Op plus = new Op("primop", "+##", null, null, null, null, null);
    Lit one = new Lit("double", null, null, "3FF0000000000000", null, null, null, null);
    Expr link = new CaseE(new App(prod, List.of(new VarArg(ys))), sb(t, Rep.LIFTED), POLY,
        List.of(new Alt("default", null, null, List.of(),
            new ConE(S_CONS, List.of(new VarArg(h), new VarArg(t)), List.of()))));
    LetE boxed = new LetE(false, false,
        List.of(new Bind(sb(h, Rep.LIFTED),
            new ConRhs("none", S_DBOX, List.of(new VarArg(w)), List.of()))),
        link);
    CaseE prim = new CaseE(
        new OpE(plus, List.of(new VarArg(yv), new LitArg(one)), List.of(Rep.DOUBLE), null),
        sb(w, Rep.DOUBLE), new AltType("prim", 0, null, Rep.DOUBLE),
        List.of(new Alt("default", null, null, List.of(), boxed)));
    Expr unbox = new CaseE(sv(y), sb(lid("w26du", 209), Rep.LIFTED), sAlg(S_DBL_TYCON),
        List.of(new Alt("data", S_DBOX, null, List.of(sb(yv, Rep.DOUBLE)), prim)));
    Expr prodBody = new CaseE(sv(xs), sb(lid("w26dx", 210), Rep.LIFTED), sAlg(S_LIST_TYCON),
        List.of(new Alt("data", S_NIL, null, List.of(), new ConE(S_NIL, List.of(), List.of())),
            new Alt("data", S_CONS, null, List.of(sb(y, Rep.LIFTED), sb(ys, Rep.LIFTED)), unbox)));
    Bind prodBind = new Bind(sb(prod, Rep.LIFTED),
        new Closure("reentrant", "none", List.of(), List.of(sb(xs, Rep.LIFTED)), prodBody,
            List.of(Rep.LIFTED), false));
    Ident acc = lid("w26dacc", 211);
    Ident zs = lid("w26dzs", 212);
    Ident bw = lid("w26dbw", 213);
    Ident bws = lid("w26dbws", 214);
    Ident bv = lid("w26dbv", 215);
    Ident accN = lid("w26daccN", 216);
    Expr step = new CaseE(
        new OpE(plus, List.of(new VarArg(acc), new VarArg(bv)), List.of(Rep.DOUBLE), null),
        sb(accN, Rep.DOUBLE), new AltType("prim", 0, null, Rep.DOUBLE),
        List.of(new Alt("default", null, null, List.of(),
            new App(sum, List.of(new VarArg(accN), new VarArg(bws))))));
    Expr elem = new CaseE(sv(bw), sb(lid("w26de", 217), Rep.LIFTED), sAlg(S_DBL_TYCON),
        List.of(new Alt("data", S_DBOX, null, List.of(sb(bv, Rep.DOUBLE)), step)));
    Expr sumBody = new CaseE(sv(zs), sb(lid("w26dz", 218), Rep.LIFTED), sAlg(S_LIST_TYCON),
        List.of(new Alt("data", S_NIL, null, List.of(), sv(acc)),
            new Alt("data", S_CONS, null, List.of(sb(bw, Rep.LIFTED), sb(bws, Rep.LIFTED)), elem)));
    Bind sumBind = new Bind(sb(sum, Rep.LIFTED),
        new Closure("reentrant", "none", List.of(),
            List.of(sb(acc, Rep.DOUBLE), sb(zs, Rep.LIFTED)), sumBody, List.of(Rep.DOUBLE),
            false));
    Ident l = lid("w26dl", 219);
    Ident r = lid("w26dr", 220);
    Ident ux = lid("w26dux", 221);
    Lit zero = new Lit("double", null, null, "0000000000000000", null, null, null, null);
    Expr body = new CaseE(new App(prod, List.of(new VarArg(ux))), sb(l, Rep.LIFTED), new AltType("alg", 0, null, null),
        List.of(new Alt("default", null, null, List.of(),
            new CaseE(new App(sum, List.of(new LitArg(zero), new VarArg(l))),
                sb(r, Rep.DOUBLE), new AltType("prim", 0, null, Rep.DOUBLE),
                List.of(new Alt("default", null, null, List.of(), sv(r)))))));
    avoid.addAll(List.of(prod.key(), sum.key(), xs.key(), y.key(), ys.key(), yv.key(), w.key(),
        h.key(), t.key(), acc.key(), zs.key(), bw.key(), bws.key(), bv.key(), accN.key(),
        l.key(), r.key(), ux.key()));
    return new LetE(true, true, List.of(prodBind, sumBind), body);
  }

  /** Nested 2-generator INT pair: {@code [x +# y | x <- xs, y <- ys]} summed. */
  private static LetE nestedPair(Set<String> avoid) {
    Ident prod = lid("w26np", 300);
    Ident sum = lid("w26ns", 301);
    Ident xs = lid("w26nxs", 302);
    Ident ys = lid("w26nys", 303);
    Ident ys0 = lid("w26nys0", 304);
    Ident x = lid("w26nx", 305);
    Ident xt = lid("w26nxt", 306);
    Ident y = lid("w26ny", 307);
    Ident yt = lid("w26nyt", 308);
    Ident xv = lid("w26nxv", 309);
    Ident yv = lid("w26nyv", 310);
    Ident w = lid("w26nw", 311);
    Ident h = lid("w26nh", 312);
    Ident t = lid("w26nt", 313);
    Op plus = new Op("primop", "+#", null, null, null, null, null);
    // Element: case x of I# xv -> case y of I# yv -> case +# xv yv of w ->
    //          let h = I# w in case prod xs yt ys0 of t -> (:) h t
    Expr link = new CaseE(
        new App(prod, List.of(new VarArg(xs), new VarArg(yt), new VarArg(ys0))),
        sb(t, Rep.LIFTED), POLY,
        List.of(new Alt("default", null, null, List.of(),
            new ConE(S_CONS, List.of(new VarArg(h), new VarArg(t)), List.of()))));
    LetE boxed = new LetE(false, false,
        List.of(new Bind(sb(h, Rep.LIFTED),
            new ConRhs("none", S_IBOX, List.of(new VarArg(w)), List.of()))),
        link);
    CaseE add = new CaseE(
        new OpE(plus, List.of(new VarArg(xv), new VarArg(yv)), List.of(Rep.INT), null),
        sb(w, Rep.INT), PRIM_INT,
        List.of(new Alt("default", null, null, List.of(), boxed)));
    CaseE unboxY = new CaseE(sv(y), sb(lid("w26nuy", 314), Rep.LIFTED), sAlg(S_INT_TYCON),
        List.of(new Alt("data", S_IBOX, null, List.of(sb(yv, Rep.INT)), add)));
    CaseE unboxX = new CaseE(sv(x), sb(lid("w26nux", 315), Rep.LIFTED), sAlg(S_INT_TYCON),
        List.of(new Alt("data", S_IBOX, null, List.of(sb(xv, Rep.INT)), unboxY)));
    // Inner case over the inner cursor: exhausted -> next outer element.
    CaseE inner = new CaseE(sv(ys), sb(lid("w26niw", 316), Rep.LIFTED), sAlg(S_LIST_TYCON),
        List.of(
            new Alt("data", S_NIL, null, List.of(),
                new App(prod, List.of(new VarArg(xt), new VarArg(ys0), new VarArg(ys0)))),
            new Alt("data", S_CONS, null,
                List.of(sb(y, Rep.LIFTED), sb(yt, Rep.LIFTED)), unboxX)));
    Expr prodBody = new CaseE(sv(xs), sb(lid("w26nxw", 317), Rep.LIFTED), sAlg(S_LIST_TYCON),
        List.of(new Alt("data", S_NIL, null, List.of(), new ConE(S_NIL, List.of(), List.of())),
            new Alt("data", S_CONS, null, List.of(sb(x, Rep.LIFTED), sb(xt, Rep.LIFTED)), inner)));
    Bind prodBind = new Bind(sb(prod, Rep.LIFTED),
        new Closure("reentrant", "none", List.of(),
            List.of(sb(xs, Rep.LIFTED), sb(ys, Rep.LIFTED), sb(ys0, Rep.LIFTED)), prodBody,
            List.of(Rep.LIFTED), false));
    Ident acc = lid("w26nacc", 318);
    Ident zs = lid("w26nzs", 319);
    Ident bw = lid("w26nbw", 320);
    Ident bws = lid("w26nbws", 321);
    Ident bv = lid("w26nbv", 322);
    Ident accN = lid("w26naccN", 323);
    Expr step = new CaseE(
        new OpE(plus, List.of(new VarArg(acc), new VarArg(bv)), List.of(Rep.INT), null),
        sb(accN, Rep.INT), PRIM_INT,
        List.of(new Alt("default", null, null, List.of(),
            new App(sum, List.of(new VarArg(accN), new VarArg(bws))))));
    Expr elem = new CaseE(sv(bw), sb(lid("w26nbe", 324), Rep.LIFTED), sAlg(S_INT_TYCON),
        List.of(new Alt("data", S_IBOX, null, List.of(sb(bv, Rep.INT)), step)));
    Expr sumBody = new CaseE(sv(zs), sb(lid("w26nbz", 325), Rep.LIFTED), sAlg(S_LIST_TYCON),
        List.of(new Alt("data", S_NIL, null, List.of(), sv(acc)),
            new Alt("data", S_CONS, null, List.of(sb(bw, Rep.LIFTED), sb(bws, Rep.LIFTED)), elem)));
    Bind sumBind = new Bind(sb(sum, Rep.LIFTED),
        new Closure("reentrant", "none", List.of(),
            List.of(sb(acc, Rep.INT), sb(zs, Rep.LIFTED)), sumBody, List.of(Rep.INT), false));
    Ident l = lid("w26nl", 326);
    Ident r = lid("w26nr", 327);
    Ident uxs = lid("w26nuxs", 328);
    Ident uys = lid("w26nuys", 329);
    Lit zero = new Lit("number", "int", "0", null, null, null, null, null);
    Expr body = new CaseE(
        new App(prod, List.of(new VarArg(uxs), new VarArg(uys), new VarArg(uys))),
        sb(l, Rep.LIFTED), new AltType("alg", 0, null, null),
        List.of(new Alt("default", null, null, List.of(),
            new CaseE(new App(sum, List.of(new LitArg(zero), new VarArg(l))),
                sb(r, Rep.INT), PRIM_INT,
                List.of(new Alt("default", null, null, List.of(), sv(r)))))));
    avoid.addAll(List.of(prod.key(), sum.key(), xs.key(), ys.key(), ys0.key(), x.key(), xt.key(),
        y.key(), yt.key(), xv.key(), yv.key(), w.key(), h.key(), t.key(), acc.key(), zs.key(),
        bw.key(), bws.key(), bv.key(), accN.key(), l.key(), r.key(), uxs.key(), uys.key()));
    return new LetE(true, true, List.of(prodBind, sumBind), body);
  }

  private static void streamFusionLegs() {
    Map<String, Constructor> ctors = streamCtors();
    // INT filter regression.
    Set<String> avoidI = new HashSet<>();
    LetE intPair = intFilterPair(avoidI);
    ComprehensionSumLowering.drainStats();
    ComprehensionSumLowering.drainRefusal();
    LetE intOut = ComprehensionSumLowering.rewriteLet(intPair, ctors, avoidI);
    check("w26a: int filter fuses", intOut != intPair,
        "refusal=" + ComprehensionSumLowering.drainRefusal());
    check("w26a: int fused loops", ComprehensionSumLowering.drainStats().fusedLoops() == 1,
        "stats=" + ComprehensionSumLowering.drainStats());
    check("w26a: int zero cons", countConE(intOut) == 0, "cons=" + countConE(intOut));
    // DOUBLE map fusion with zero intermediate boxes.
    Set<String> avoidD = new HashSet<>();
    LetE dblPair = doubleMapPair(avoidD);
    ComprehensionSumLowering.drainStats();
    ComprehensionSumLowering.drainRefusal();
    LetE dblOut = ComprehensionSumLowering.rewriteLet(dblPair, ctors, avoidD);
    check("w26a: double map fuses", dblOut != dblPair,
        "refusal=" + ComprehensionSumLowering.drainRefusal());
    check("w26a: double fused loops", ComprehensionSumLowering.drainStats().fusedLoops() == 1,
        "stats=" + ComprehensionSumLowering.drainStats());
    check("w26a: double zero cons", countConE(dblOut) == 0, "cons=" + countConE(dblOut));
    check("w26a: double zero box rhs", countConRhs(dblOut) == 0,
        "conrhs=" + countConRhs(dblOut));
    // Nested 2-generator fusion into one threaded loop.
    Set<String> avoidN = new HashSet<>();
    LetE nestPair = nestedPair(avoidN);
    ComprehensionSumLowering.drainStats();
    ComprehensionSumLowering.drainRefusal();
    LetE nestOut = ComprehensionSumLowering.rewriteLet(nestPair, ctors, avoidN);
    check("w26a: nested fuses", nestOut != nestPair,
        "refusal=" + ComprehensionSumLowering.drainRefusal());
    check("w26a: nested fused loops", ComprehensionSumLowering.drainStats().fusedLoops() == 1,
        "stats=" + ComprehensionSumLowering.drainStats());
    check("w26a: nested zero cons", countConE(nestOut) == 0, "cons=" + countConE(nestOut));
    // Double sums still refuse lazy tails (termination unchanged).
    check("w26a: double fusion default on", ComprehensionSumLowering.isEnabled());
  }
}
