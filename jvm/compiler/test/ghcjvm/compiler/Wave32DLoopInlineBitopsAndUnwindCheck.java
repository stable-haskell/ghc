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
import ghcjvm.compiler.Jstg.TickE;
import ghcjvm.compiler.Jstg.VarArg;
import ghcjvm.rts.Abi;
import ghcjvm.rts.ApStack;
import ghcjvm.rts.Apply;
import ghcjvm.rts.Capability;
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
import ghcjvm.rts.MaskFrame;
import ghcjvm.rts.Pap;
import ghcjvm.rts.RtsExceptions;
import ghcjvm.rts.Scheduler;
import ghcjvm.rts.Stop;
import ghcjvm.rts.Thunk;
import ghcjvm.rts.ThunkUpdate;
import java.lang.classfile.ClassFile;
import java.lang.classfile.ClassModel;
import java.lang.classfile.CodeElement;
import java.lang.classfile.MethodModel;
import java.lang.classfile.instruction.InvokeInstruction;
import java.nio.charset.StandardCharsets;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Set;

/**
 * Wave 32D check: live-stack {@code leaveBoundedTail}, self-loop
 * continuation inlining, {@code WordBitCallSiteIntrinsic} plus
 * evaluated-thunk unwrapping, zero-bounce sync {@code Compiled.unwind},
 * and zero-alloc {@code AsyncUnwind}.
 *
 * <p>Run in both modes: {@code java ... ghcjvm.compiler.Wave32DLoopInlineBitopsAndUnwindCheck}
 * with default flags and with {@code -Dghcjvm.fastRuntime=true
 * -Dghcjvm.allowUserFfi=true}.
 */
public final class Wave32DLoopInlineBitopsAndUnwindCheck {
  private Wave32DLoopInlineBitopsAndUnwindCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();

  /** Callable from a harness; returns failure count. */
  public static int run() {
    FAILURES.clear();
    leaveBoundedTailRts();
    loopInlinePredicates();
    thunkUnwrapRts();
    loopInlineEmission();
    wordBitEmission();
    coldIntegerChainEmission();
    coldSwapChainEmission();
    catchSyncUnwindRts();
    catchSyncInlineDepthRts();
    asyncUnwindRts();
    return FAILURES.size();
  }

  public static void main(String[] args) throws Exception {
    int n = run();
    if (n != 0) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
    System.out.println("wave32d-loop-inline-bitops-and-unwind-cases ok");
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

  private static Fiber freshFiber() {
    return new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
  }

  private static Fiber scheduledFiber() {
    Scheduler s = new Scheduler(1);
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
    f.scheduler = s;
    f.capId = 0;
    return f;
  }

  private static int pump(Fiber f) {
    int status = Dispatcher.run(f);
    while (status == Abi.YIELD) {
      status = Dispatcher.run(f);
    }
    return status;
  }

  // ------------------------------------------------- Pillar 1: leaveBoundedTail

  private static void leaveBoundedTailRts() {
    try {
      // Standalone fiber (no capability): every direct tail call bounces,
      // and the release is a safe no-op.
      Fiber lone = freshFiber();
      check("w32d: standalone bounces", !lone.tryEnterBoundedTail(), "must bounce");
      lone.leaveBoundedTail();
      check("w32d: standalone release is a no-op", true, "");
      // Scheduler-backed fiber: exactly TAIL_BUDGET grants, then bounce
      // (the Wave22A invariant: raw calls with no release stick at 0).
      Fiber f = scheduledFiber();
      Capability cap = f.scheduler.caps.get(0);
      int grants = 0;
      while (f.tryEnterBoundedTail()) {
        grants++;
        if (grants > Capability.TAIL_BUDGET + 8) {
          break;
        }
      }
      check("w32d: budget grants exactly TAIL_BUDGET", grants == Capability.TAIL_BUDGET,
          "grants=" + grants);
      check("w32d: raw budget sticks at zero", cap.tailBudget == 0,
          "budget=" + cap.tailBudget);
      // The Java callee frames returned: refund every grant, fuel untouched.
      long fuelBefore = f.fuel;
      for (int i = 0; i < grants; i++) {
        f.leaveBoundedTail();
      }
      check("w32d: release refunds the budget", cap.tailBudget == Capability.TAIL_BUDGET,
          "budget=" + cap.tailBudget);
      check("w32d: release preserves fuel", f.fuel == fuelBefore,
          "fuel=" + f.fuel + " before=" + fuelBefore);
      // A 1,000-iteration loop of non-tail helpers making tail calls keeps
      // the budget replenished while fuel still drains on schedule.
      cap.tailBudget = Capability.TAIL_BUDGET;
      f.fuel = 1_000_000L;
      for (int i = 0; i < 1000; i++) {
        if (!f.tryEnterBoundedTail()) {
          check("w32d: helper loop keeps granting", false, "iter=" + i);
          return;
        }
        f.leaveBoundedTail();
      }
      check("w32d: helper loop keeps budget full", cap.tailBudget == Capability.TAIL_BUDGET,
          "budget=" + cap.tailBudget);
      check("w32d: helper loop drains fuel", f.fuel == 1_000_000L - 1000L,
          "fuel=" + f.fuel);
      // Never over-refund (covers grant-free leaf links sharing emission).
      f.leaveBoundedTail();
      check("w32d: release caps at TAIL_BUDGET", cap.tailBudget == Capability.TAIL_BUDGET,
          "budget=" + cap.tailBudget);
      // Disabled mode (default runtime; fastRuntime folds the startup constant):
      // the release is a no-op, grants still debit.
      if (!Boolean.getBoolean("ghcjvm.fastRuntime")) {
        String saved = savedProp("ghcjvm.rts.releaseBoundedTail");
        System.setProperty("ghcjvm.rts.releaseBoundedTail", "false");
        Fiber.refreshReleaseBoundedTailFlag();
        try {
          cap.tailBudget = Capability.TAIL_BUDGET;
          f.fuel = 1_000_000L;
          for (int i = 0; i < 3; i++) {
            if (!f.tryEnterBoundedTail()) {
              check("w32d: disabled mode still grants", false, "iter=" + i);
              return;
            }
          }
          for (int i = 0; i < 3; i++) {
            f.leaveBoundedTail();
          }
          check("w32d: disabled release is a no-op",
              cap.tailBudget == Capability.TAIL_BUDGET - 3,
              "budget=" + cap.tailBudget);
        } finally {
          restoreProp("ghcjvm.rts.releaseBoundedTail", saved);
          Fiber.refreshReleaseBoundedTailFlag();
        }
        // Re-enabled: the same grants refund again.
        for (int i = 0; i < 3; i++) {
          f.leaveBoundedTail();
        }
        check("w32d: re-enabled release refunds", cap.tailBudget == Capability.TAIL_BUDGET,
            "budget=" + cap.tailBudget);
      }
      // Deep mutual tail recursion still bounces cleanly at TAIL_BUDGET
      // with zero StackOverflowError after the budget drains.
      Fiber g = scheduledFiber();
      Capability gc = g.scheduler.caps.get(0);
      int steps = 0;
      while (g.tryEnterBoundedTail()) {
        steps++;
        if (steps > Capability.TAIL_BUDGET + 8) {
          break;
        }
      }
      check("w32d: mutual tail bounces at budget", steps == Capability.TAIL_BUDGET,
          "steps=" + steps);
      check("w32d: bounced link refuses", !g.tryEnterBoundedTail(), "must bounce");
      g.leaveBoundedTail();
      check("w32d: bounce recovers one unit", gc.tailBudget == 1,
          "budget=" + gc.tailBudget);
      // Fuel exhaustion still bounces even with budget left.
      gc.tailBudget = Capability.TAIL_BUDGET;
      g.fuel = 1;
      check("w32d: last fuel unit grants", g.tryEnterBoundedTail() && g.fuel == 0,
          "fuel=" + g.fuel);
      check("w32d: zero fuel bounces", !g.tryEnterBoundedTail(), "must bounce");
    } catch (Throwable t) {
      check("w32d: leaveBoundedTail", false, String.valueOf(t));
    }
  }

  // ------------------------------------------ Pillar 1+2: inline predicates

  private static void loopInlinePredicates() {
    try {
      // Loop keys are canonical Ident keys, exactly as Codegen compares
      // m.loopFunction.key() with App fun keys.
      Ident goself = gid("u", "M", "go");
      Set<String> loop = Set.of(goself.key());
      // Terminal tail call: allowed.
      check("w32d: terminal tail ok",
          !ImmediateContAndTailLowering.hasSelfNonTailApp(
              new App(goself, List.of(new VarArg(lid("n")))), true, loop),
          "terminal tail must pass");
      // Same call in non-tail position: refused.
      check("w32d: non-tail self refused",
          ImmediateContAndTailLowering.hasSelfNonTailApp(
              new App(goself, List.of(new VarArg(lid("n")))), false, loop),
          "non-tail self must refuse");
      // Self call as a scrutinee: refused.
      check("w32d: scrutinee self refused",
          ImmediateContAndTailLowering.hasSelfNonTailApp(
              new CaseE(new App(goself, List.of(new VarArg(lid("n")))),
                  localBinder(lid("t"), INTS),
                  new AltType("prim", 0, null, Rep.INT),
                  List.of(new Alt("default", null, null, List.of(),
                      new LitE(new Lit("number", "int", "0", null, null, null, null, null))))),
              true, loop),
          "scrutinee self must refuse");
      // Self call inside a let-bound closure body (non-tail): refused.
      Ident self = goself;
      check("w32d: let-closure self refused",
          ImmediateContAndTailLowering.hasSelfNonTailApp(
              new LetE(false, false,
                  List.of(new Bind(new Binder(lid("k"), List.of(Rep.LIFTED), false),
                      new Closure("updatable", "none", List.of(), List.of(),
                          new App(self, List.of(new VarArg(lid("n")))), null, false))),
                  new App(self, List.of(new VarArg(lid("m"))))),
              true, loop),
          "let-closure self must refuse");
      // Unrelated functions never refuse, even in non-tail position.
      check("w32d: other fun ok",
          !ImmediateContAndTailLowering.hasSelfNonTailApp(
              new App(gid("u", "M", "other"), List.of(new VarArg(lid("n")))), false, loop),
          "other fun must pass");
      check("w32d: empty keys ok",
          !ImmediateContAndTailLowering.hasSelfNonTailApp(
              new App(self, List.of(new VarArg(lid("n")))), false, Set.of()),
          "empty keys must pass");
      // TickE passes through.
      check("w32d: tick passthrough",
          ImmediateContAndTailLowering.hasSelfNonTailApp(
              new TickE("t", new App(self, List.of(new VarArg(lid("n"))))), false, loop),
          "ticked non-tail self must refuse");
      // The unknown-return shape: single-ref, single alternative, up to 12
      // nodes (the shape both the direct gate and the loop gate build on).
      CaseE singleRef = new CaseE(new App(lid("v"), List.of()),
          localBinder(lid("r"), LIFTED), new AltType("alg", 1, null, Rep.LIFTED),
          List.of(new Alt("data", conIdent("u", "M", "C"), null,
              List.of(localBinder(lid("x"), LIFTED)),
              new App(lid("x"), List.of()))));
      check("w32d: single-ref eligible",
          ImmediateContAndTailLowering.unknownReturnInlineEligible(singleRef, true,
              List.of(Rep.LIFTED)),
          "single-ref shape must pass");
      CaseE multi = new CaseE(new App(lid("v"), List.of()),
          localBinder(lid("r"), LIFTED), new AltType("alg", 2, null, Rep.LIFTED),
          List.of(
              new Alt("data", conIdent("u", "M", "A"), null, List.of(),
                  new App(lid("x"), List.of())),
              new Alt("data", conIdent("u", "M", "B"), null, List.of(),
                  new App(lid("x"), List.of()))));
      check("w32d: multi-alt refused",
          !ImmediateContAndTailLowering.unknownReturnInlineEligible(multi, true,
              List.of(Rep.LIFTED)),
          "multi-alt must refuse");
      check("w32d: loopReturnInline defaults on",
          ImmediateContAndTailLowering.loopReturnInline(), "must default true");
      String savedLoop = savedProp(ImmediateContAndTailLowering.LOOP_RETURN_INLINE_PROPERTY);
      System.setProperty(ImmediateContAndTailLowering.LOOP_RETURN_INLINE_PROPERTY, "false");
      try {
        check("w32d: loopReturnInline kill switch",
            !ImmediateContAndTailLowering.loopReturnInline(), "must honor false");
      } finally {
        restoreProp(ImmediateContAndTailLowering.LOOP_RETURN_INLINE_PROPERTY, savedLoop);
      }
      // Word-bit operator tables cover all twelve ops plus rejects.
      check("w32d: same-box table",
          WordBitCallSiteIntrinsic.sameBoxOp("byteSwap64") == WordBitCallSiteIntrinsic.BSWAP64
              && WordBitCallSiteIntrinsic.sameBoxOp("bitReverse64")
                  == WordBitCallSiteIntrinsic.BREV64
              && WordBitCallSiteIntrinsic.sameBoxOp("byteSwap") == WordBitCallSiteIntrinsic.BSWAP
              && WordBitCallSiteIntrinsic.sameBoxOp("bitReverse") == WordBitCallSiteIntrinsic.BREV
              && WordBitCallSiteIntrinsic.sameBoxOp("byteSwap32")
                  == WordBitCallSiteIntrinsic.BSWAP32
              && WordBitCallSiteIntrinsic.sameBoxOp("byteSwap16")
                  == WordBitCallSiteIntrinsic.BSWAP16
              && WordBitCallSiteIntrinsic.sameBoxOp("nope") < 0,
          "same-box table mismatch");
      check("w32d: int table",
          WordBitCallSiteIntrinsic.intOp("$fBitsWord64_$cpopCount")
                  == WordBitCallSiteIntrinsic.POPCOUNT64
              && WordBitCallSiteIntrinsic.intOp("$fFiniteBitsWord64_$ccountLeadingZeros")
                  == WordBitCallSiteIntrinsic.CLZ64
              && WordBitCallSiteIntrinsic.intOp("$fFiniteBitsWord64_$ccountTrailingZeros")
                  == WordBitCallSiteIntrinsic.CTZ64
              && WordBitCallSiteIntrinsic.intOp("$fBitsWord_$cpopCount")
                  == WordBitCallSiteIntrinsic.POPCOUNT
              && WordBitCallSiteIntrinsic.intOp("$fFiniteBitsWord_$ccountLeadingZeros")
                  == WordBitCallSiteIntrinsic.CLZ
              && WordBitCallSiteIntrinsic.intOp("$fFiniteBitsWord_$ccountTrailingZeros")
                  == WordBitCallSiteIntrinsic.CTZ
              && WordBitCallSiteIntrinsic.intOp("byteSwap64") < 0,
          "int table mismatch");
      check("w32d: known word fun",
          WordBitCallSiteIntrinsic.isKnownWordFun(wordFun("byteSwap64"))
              && !WordBitCallSiteIntrinsic.isKnownWordFun(gid("u", "M", "byteSwap64"))
              && !WordBitCallSiteIntrinsic
                  .isKnownWordFun(gid("ghc-internal", "GHC.Internal.Bits", "byteSwap64")),
          "module gate mismatch");
      // The word-bit call-site intrinsics are always on (the
      // ghcjvm.codegen.wordBitIntrinsics kill switch committed to default
      // and was removed); the operator tables above pin the contract.
    } catch (Throwable t) {
      check("w32d: loop inline predicates", false, String.valueOf(t));
    }
  }

  // ---------------------------------------------- Pillar 2: Thunk unwrapping

  private static final class UnitCode extends Code {
    final Info entry = Info.thunk(this, 0, "w32d-unit");

    @Override
    public int run(int label, Fiber f) {
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return entry;
    }
  }

  private static final class RaiseCode extends Code {
    final Info entry = Info.thunk(this, 0, "w32d-raise");
    final Object payload = new Object();

    @Override
    public int run(int label, Fiber f) {
      return f.raiseUser(payload);
    }

    @Override
    public Info info(int label) {
      return entry;
    }
  }

  private static Info w32dBoxInfo() {
    return Info.constructor("W32DBox", 1, new byte[] {Abi.REP_INT});
  }

  private static Con w32dBox(long v) {
    return Con.make(w32dBoxInfo(), new long[] {v}, new Object[0]);
  }

  private static void thunkUnwrapRts() {
    try {
      Con direct = w32dBox(7L);
      check("w32d: unwrap direct Con", Thunk.unwrapIfCon(direct) == direct, "must be identity");
      check("w32d: direct is WHNF Con", Thunk.isWhnfCon(direct), "must be true");
      // Evaluated thunk unwraps to its Con.
      Thunk ev = new Thunk(new UnitCode().entry);
      ev.publish(direct);
      check("w32d: unwrap evaluated thunk", Thunk.unwrapIfCon(ev) == direct,
          String.valueOf(Thunk.unwrapIfCon(ev)));
      check("w32d: evaluated thunk is WHNF Con", Thunk.isWhnfCon(ev), "must be true");
      // Chained evaluated thunks resolve (bounded walk).
      Thunk mid = new Thunk(new UnitCode().entry);
      mid.publish(ev);
      check("w32d: unwrap chained thunk", Thunk.unwrapIfCon(mid) == direct, "must resolve");
      // Five-deep publish chain: publish deep-unwraps, so every level
      // flattens to the Con (chains cannot accumulate through publish;
      // the 4-step bound in unwrapIfCon is pure fail-closed safety).
      Thunk t5 = new Thunk(new UnitCode().entry);
      t5.publish(direct);
      Thunk t4 = new Thunk(new UnitCode().entry);
      t4.publish(t5);
      Thunk t3 = new Thunk(new UnitCode().entry);
      t3.publish(t4);
      Thunk t2 = new Thunk(new UnitCode().entry);
      t2.publish(t3);
      Thunk t1 = new Thunk(new UnitCode().entry);
      t1.publish(t2);
      check("w32d: deep chain flattens to Con", Thunk.unwrapIfCon(t1) == direct,
          String.valueOf(Thunk.unwrapIfCon(t1)));
      // Unevaluated thunk: never forced, returns itself.
      Thunk unev = Thunk.of0(new UnitCode().entry);
      check("w32d: unwrap unevaluated returns self", Thunk.unwrapIfCon(unev) == unev,
          "must not force");
      check("w32d: unevaluated is not WHNF", !Thunk.isWhnfCon(unev), "must be false");
      // Raising thunk: never forced (no exception escapes the probe).
      RaiseCode raiseCode = new RaiseCode();
      Thunk raising = Thunk.of0(raiseCode.entry);
      Object probed;
      try {
        probed = Thunk.unwrapIfCon(raising);
      } catch (Throwable t) {
        probed = t;
      }
      check("w32d: raising thunk never forced", probed == raising,
          String.valueOf(probed));
      check("w32d: raising thunk not WHNF", !Thunk.isWhnfCon(raising), "must be false");
      // Non-thunk, non-Con rides through.
      Object plain = new Object();
      check("w32d: plain object rides through", Thunk.unwrapIfCon(plain) == plain,
          "must be identity");
      check("w32d: plain object not WHNF", !Thunk.isWhnfCon(plain), "must be false");
      check("w32d: null not WHNF", !Thunk.isWhnfCon(null), "must be false");
    } catch (Throwable t) {
      check("w32d: thunk unwrap", false, String.valueOf(t));
    }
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

  private static Doc docOf(String module, List<Bind> binds, boolean rec) {
    return new Doc("u", module, List.of(), List.of(new BindGroup(rec, binds)), Map.of(),
        Map.of(), Map.of(), new Interface("aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", Map.of()));
  }

  private static Doc docOfUnit(String unit, String module, List<BindGroup> groups,
      Map<String, Constructor> ctors, Map<String, External> externals) {
    return new Doc(unit, module, List.of(), new ArrayList<Item>(groups), ctors,
        Map.of(), externals,
        new Interface("aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", Map.of()));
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

  private static void checkLoader(Compiled c, String what) {
    try {
      Loader.check(c.cg().className, c.cg().className, c.bytes());
      check("w32d: " + what + " passes Loader.check", true, "");
    } catch (Loader.Rejected rej) {
      check("w32d: " + what + " passes Loader.check", false, String.valueOf(rej));
    }
  }

  /** True when any method invokes {@code ownerSlash.name}. */
  private static boolean anyMethodInvokes(byte[] bytes, String ownerSlash, String name) {
    ClassModel cm = ClassFile.of().parse(bytes);
    for (MethodModel m : cm.methods()) {
      if (m.code().isEmpty()) {
        continue;
      }
      for (CodeElement el : m.code().get().elementList()) {
        if (el instanceof InvokeInstruction inv
            && inv.method().owner().asInternalName().equals(ownerSlash)
            && inv.method().name().stringValue().equals(name)) {
          return true;
        }
      }
    }
    return false;
  }

  /**
   * True when a {@code b<N>$direct} method invokes a same-class
   * {@code b<M>} return block (a {@code bReturn} method exit).
   */
  private static boolean directMethodsInvokeReturnBlock(byte[] bytes, String internalClass) {
    ClassModel cm = ClassFile.of().parse(bytes);
    for (MethodModel m : cm.methods()) {
      if (!m.methodName().stringValue().matches("b[0-9]+\\$direct")) {
        continue;
      }
      if (m.code().isEmpty()) {
        continue;
      }
      for (CodeElement el : m.code().get().elementList()) {
        if (el instanceof InvokeInstruction inv
            && inv.method().owner().asInternalName().equals(internalClass)
            && inv.method().name().stringValue().matches("b[0-9]+")) {
          return true;
        }
      }
    }
    return false;
  }

  /**
   * True when a {@code b<N>$direct} method invokes a same-class
   * {@code b<M>$pure} worker (the Wave 34AE frameless lane: the loop's
   * direct method serves admitted wrappers without leaving the method).
   */
  private static boolean directMethodsInvokePureWorker(byte[] bytes, String internalClass) {
    ClassModel cm = ClassFile.of().parse(bytes);
    for (MethodModel m : cm.methods()) {
      if (!m.methodName().stringValue().matches("b[0-9]+\\$direct")) {
        continue;
      }
      if (m.code().isEmpty()) {
        continue;
      }
      for (CodeElement el : m.code().get().elementList()) {
        if (el instanceof InvokeInstruction inv
            && inv.method().owner().asInternalName().equals(internalClass)
            && inv.method().name().stringValue().matches("b[0-9]+\\$pure")) {
          return true;
        }
      }
    }
    return false;
  }

  /**
   * True when a {@code b<N>$pure} worker invokes {@code ownerSlash.name}
   * (pins the inlined word-bit formulas inside the frameless workers).
   */
  private static boolean pureWorkerInvokes(byte[] bytes, String ownerSlash, String name) {
    ClassModel cm = ClassFile.of().parse(bytes);
    for (MethodModel m : cm.methods()) {
      if (!m.methodName().stringValue().matches("b[0-9]+\\$pure")) {
        continue;
      }
      if (m.code().isEmpty()) {
        continue;
      }
      for (CodeElement el : m.code().get().elementList()) {
        if (el instanceof InvokeInstruction inv
            && inv.method().owner().asInternalName().equals(ownerSlash)
            && inv.method().name().stringValue().equals(name)) {
          return true;
        }
      }
    }
    return false;
  }

  private static Info linkSingle(Compiled c, String module, String entry, int arity,
      List<String> argReps, List<String> resultReps) throws Exception {
    Map<String, byte[]> files = new LinkedHashMap<>();
    files.put(c.cg().className + ".class", c.bytes());
    files.put(c.cg().className + ".link.json",
        c.cg().manifest(c.order()).getBytes(StandardCharsets.UTF_8));
    return new Linker(files).link(module, entry, arity, argReps, resultReps);
  }

  private static long runWordEntry(Info entry, long arg) throws Exception {
    Fiber f = freshFiber();
    if (!f.reserve(4, 8)) {
      throw new IllegalStateException("reserve: " + f.faultMessage());
    }
    f.pushInfo(Stop.frame(1, 0));
    f.w[0] = arg;
    f.next = entry;
    int status = pump(f);
    if (status != Abi.DONE) {
      throw new IllegalStateException(
          "expected DONE, got " + status + " fault=" + f.faultMessage());
    }
    return f.w[0];
  }

  // --------------------------------------- Pillar 1: loop inline emission

  private static Expr primDec(Ident n, Ident m, Expr cont) {
    return new CaseE(
        new OpE(primop("-#"), List.of(new VarArg(n), new LitArg(intLit("1"))), INTS, null),
        localBinder(m, INTS),
        new AltType("prim", 0, null, Rep.INT),
        List.of(new Alt("default", null, null, List.of(), cont)));
  }

  private static CaseE caseIntOf(Expr scrut, String binder, Expr rhs) {
    return new CaseE(scrut, localBinder(lid(binder), INTS),
        new AltType("prim", 0, null, Rep.INT),
        List.of(new Alt("default", null, null, List.of(), rhs)));
  }

  /**
   * The {@code word-bitops:wrapper} shape: a self-tail-recursive loop whose
   * body makes four sequential single-reference sibling calls (popCount,
   * clz, ctz, byteSwap wrappers over saturated external word-bit call
   * sites) before the backedge. Wave 34AE admits each wrapper as a guarded
   * {@code $pure} leaf worker, so the caller prefers the frameless
   * {@code pureLeafCall} lane and the word-bit formulas fire inside each
   * {@code b<N>$pure} (guarded by {@code unwrapIfCon}); the
   * {@code LOOP_RETURN_INLINE} toggle wires into the
   * {@code $direct}/unknown-return epilogues those calls never reach, so
   * both toggle arms share the committed path. The loop still runs inside
   * its {@code $direct} method under the bounded-tail discipline with zero
   * {@code bReturn} exits, and stays byte-exact over the edge inputs.
   */
  private static final String LOOP_POP = "$fBitsWord64_$cpopCount";
  private static final String LOOP_CLZ = "$fFiniteBitsWord64_$ccountLeadingZeros";
  private static final String LOOP_CTZ = "$fFiniteBitsWord64_$ccountTrailingZeros";
  private static final String LOOP_SWAP = "byteSwap64";

  private static Bind wrapBind(String wrapName, String opName, Ident formal) {
    return fun(gid("u", "W32D", wrapName), List.of(localBinder(formal, LIFTED)), LIFTED,
        new App(wordFun(opName), List.of(new VarArg(formal))));
  }

  private static CaseE caseLiftedOf(Expr scrut, String binder, Expr rhs) {
    return new CaseE(scrut, localBinder(lid(binder), LIFTED),
        new AltType("alg", 1, null, Rep.LIFTED),
        List.of(new Alt("default", null, null, List.of(), rhs)));
  }

  private static Doc loopDoc() {
    Ident go = gid("u", "W32D", "go");
    Ident acc = lid("w32d-acc");
    Ident n = lid("w32d-n");
    Ident m = lid("w32d-m");
    Expr nest = caseLiftedOf(new App(gid("u", "W32D", "wrapPop"), List.of(new VarArg(acc))), "p",
        caseLiftedOf(new App(gid("u", "W32D", "wrapClz"), List.of(new VarArg(lid("p")))), "c",
            caseLiftedOf(
                new App(gid("u", "W32D", "wrapCtz"), List.of(new VarArg(lid("c")))), "t",
                caseLiftedOf(
                    new App(gid("u", "W32D", "wrapSwap"), List.of(new VarArg(lid("t")))),
                    "s",
                    primDec(n, m,
                        new App(go, List.of(new VarArg(lid("s")), new VarArg(m))))))));
    Expr goBody = new CaseE(
        new OpE(primop("<=#"), List.of(new VarArg(n), new LitArg(intLit("0"))), INTS, null),
        localBinder(lid("w32d-t0"), INTS),
        new AltType("prim", 0, null, Rep.INT),
        List.of(
            new Alt("lit", null, intLit("1"), List.of(), new App(acc, List.of())),
            new Alt("default", null, null, List.of(), nest)));
    Ident fPop = lid("w32d-fa");
    Ident fClz = lid("w32d-fb");
    Ident fCtz = lid("w32d-fc");
    Ident fSwap = lid("w32d-fd");
    List<Bind> binds = new ArrayList<>();
    binds.add(fun(gid("u", "W32D", "mkW"), List.of(localBinder(mkWFormal(), INTS)), LIFTED,
        new ConE(wordW64Constructor().id(), List.of(new VarArg(mkWFormal())), List.of(INTS))));
    binds.add(wrapBind("wrapPop", LOOP_POP, fPop));
    binds.add(wrapBind("wrapClz", LOOP_CLZ, fClz));
    binds.add(wrapBind("wrapCtz", LOOP_CTZ, fCtz));
    binds.add(wrapBind("wrapSwap", LOOP_SWAP, fSwap));
    binds.add(fun(go, List.of(localBinder(acc, LIFTED), localBinder(n, INTS)), LIFTED, goBody));
    Map<String, Constructor> ctors = new LinkedHashMap<>();
    ctors.put(wordW64Constructor().id().key(), wordW64Constructor());
    ctors.put(wordIBoxConstructor().id().key(), wordIBoxConstructor());
    Map<String, External> externals = new LinkedHashMap<>();
    for (String op : List.of(LOOP_POP, LOOP_CLZ, LOOP_CTZ, LOOP_SWAP)) {
      externals.put(wordFun(op).key(), wordExternal(op));
    }
    return docOfUnit("u", "W32D", List.of(new BindGroup(true, binds)), ctors, externals);
  }

  private static Ident mkWFormal() {
    return lid("w32d-w");
  }

  private static long loopStep(long a) {
    long p = Long.bitCount(a);
    long l = Long.numberOfLeadingZeros(p);
    long t = Long.numberOfTrailingZeros(l);
    return Long.reverseBytes(t);
  }

  private static long loopExpected(long v, int n) {
    long a = v;
    for (int i = 0; i < n; i++) {
      a = loopStep(a);
    }
    return a;
  }

  private static Fiber runGo(Info entry, Object acc, long n) throws Exception {
    Fiber f = freshFiber();
    if (!f.reserve(4, 8)) {
      throw new IllegalStateException("reserve: " + f.faultMessage());
    }
    f.pushInfo(Stop.frame(0, 1));
    f.r[0] = acc;
    f.w[0] = n;
    f.next = entry;
    int status = pump(f);
    if (status != Abi.DONE) {
      throw new IllegalStateException(
          "expected DONE, got " + status + " fault=" + f.faultMessage());
    }
    return f;
  }

  private static Doc takDocW() {
    Ident tak = gid("u", "W32D", "tak");
    Ident x = lid("x");
    Ident y = lid("y");
    Ident z = lid("z");
    Ident t = lid("t");
    Ident x1 = lid("x1");
    Ident y1 = lid("y1");
    Ident z1 = lid("z1");
    Ident a = lid("a");
    Ident b = lid("b");
    Ident c = lid("c");
    Expr outer = new App(tak, List.of(new VarArg(a), new VarArg(b), new VarArg(c)));
    Expr caseC = new CaseE(new App(tak, List.of(new VarArg(z1), new VarArg(x), new VarArg(y))),
        localBinder(c, INTS),
        new AltType("prim", 0, null, Rep.INT),
        List.of(new Alt("default", null, null, List.of(), outer)));
    Expr caseB = new CaseE(new App(tak, List.of(new VarArg(y1), new VarArg(z), new VarArg(x))),
        localBinder(b, INTS),
        new AltType("prim", 0, null, Rep.INT),
        List.of(new Alt("default", null, null, List.of(), caseC)));
    Expr caseA = new CaseE(new App(tak, List.of(new VarArg(x1), new VarArg(y), new VarArg(z))),
        localBinder(a, INTS),
        new AltType("prim", 0, null, Rep.INT),
        List.of(new Alt("default", null, null, List.of(), caseB)));
    Expr decZ = primDec(z, z1, caseA);
    Expr decY = primDec(y, y1, decZ);
    Expr decX = primDec(x, x1, decY);
    Expr body = new CaseE(
        new OpE(primop("<=#"), List.of(new VarArg(x), new VarArg(y)), INTS, null),
        localBinder(t, INTS),
        new AltType("prim", 0, null, Rep.INT),
        List.of(
            new Alt("lit", null, intLit("1"), List.of(), new App(y, List.of())),
            new Alt("default", null, null, List.of(), decX)));
    return docOf("W32D",
        List.of(fun(tak,
            List.of(localBinder(x, INTS), localBinder(y, INTS), localBinder(z, INTS)),
            INTS, body)),
        true);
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

  private interface ThrowingRunnable {
    void run() throws Exception;
  }

  private static void loopInlineEmission() {
    try {
      withBootstrapForce(() -> {
        List<String> names = List.of(LOOP_POP, LOOP_CLZ, LOOP_CTZ, LOOP_SWAP);
        Doc stubs = wordModuleB(names);
        Map<String, Doc> extra = Map.of(stubs.module(), stubs);
        Compiled stubC = compileDoc(stubs, Map.of(loopDoc().module(), loopDoc()));
        checkLoader(stubC, "loop stub module");
        String scc = savedProp("ghcjvm.sccSupermethod");
        System.setProperty("ghcjvm.sccSupermethod", "false");
        Compiled on;
        Compiled off;
        try {
          on = compileDoc(loopDoc(), extra);
          checkLoader(on, "loop module");
          final Compiled[] offBox = new Compiled[1];
          withProp(ImmediateContAndTailLowering.LOOP_RETURN_INLINE_PROPERTY, "false", () -> {
            offBox[0] = compileDoc(loopDoc(), extra);
          });
          off = offBox[0];
          checkLoader(off, "loop module, loop-inline off");
        } finally {
          restoreProp("ghcjvm.sccSupermethod", scc);
        }
        // Wave 34AE owns this shape: the wrappers are guarded $pure leaf
        // workers (one lifted formal over a saturated word-bit call), so the
        // caller prefers the frameless pureLeafCall lane in both arms. The
        // LOOP_RETURN_INLINE toggle wires into the $direct/unknown-return
        // epilogues, which this fixture's $pure-routed calls never reach,
        // so both arms share the committed $pure path byte-identically (the
        // same inert-toggle layering the tak pin below documents).
        check("w32d: loop keeps $pure path with toggle off",
            java.util.Arrays.equals(on.bytes(), off.bytes()),
            "$pure lane must own both arms");
        check("w32d: loop stays inside $direct (no bReturn exit)",
            !directMethodsInvokeReturnBlock(on.bytes(), on.cg().className),
            "loop must not invoke a return block");
        // The shared bounded-tail release emission is pinned on the shared
        // shape (both arms keep the canonical suspend/resume discipline).
        check("w32d: loop releases bounded tails",
            anyMethodInvokes(off.bytes(), "ghcjvm/rts/Fiber", "leaveBoundedTail"),
            "loop module must release tail budget");
        // The loop's $direct method serves the wrappers as frameless $pure
        // workers, each guarding with unwrapIfCon and inlining its word-bit
        // formula (the 34AE successor of the shadow-leaf/intrinsic shape).
        check("w32d: loop serves wrappers via $pure workers",
            directMethodsInvokePureWorker(on.bytes(), on.cg().className),
            "loop $direct must invoke $pure workers");
        check("w32d: $pure workers inline popCount",
            pureWorkerInvokes(on.bytes(), "java/lang/Long", "bitCount"),
            "popCount formula must fire in a $pure worker");
        check("w32d: $pure workers inline clz",
            pureWorkerInvokes(on.bytes(), "java/lang/Long", "numberOfLeadingZeros"),
            "clz formula must fire in a $pure worker");
        check("w32d: $pure workers inline ctz",
            pureWorkerInvokes(on.bytes(), "java/lang/Long", "numberOfTrailingZeros"),
            "ctz formula must fire in a $pure worker");
        check("w32d: $pure workers inline byteSwap",
            pureWorkerInvokes(on.bytes(), "java/lang/Long", "reverseBytes"),
            "byteSwap formula must fire in a $pure worker");
        Map<String, byte[]> files = new LinkedHashMap<>();
        files.putAll(filesOf(on.cg().className, on.bytes(), on.cg(), on.order()));
        files.putAll(filesOf(stubC.cg().className, stubC.bytes(), stubC.cg(), stubC.order()));
        Info[] pair = new Linker(files).linkUnion("W32D", "mkW", 1,
            List.of("int"), List.of("lifted"), "W32D", "go", 2,
            List.of("lifted", "int"), List.of("lifted"));
        Info mkWInfo = pair[0];
        Info goEntry = pair[1];
        long[] edges = {0L, 1L, -1L, Long.MIN_VALUE, Long.MAX_VALUE, 0x0123456789ABCDEFL};
        int[] counts = {0, 1, 3};
        for (long v : edges) {
          Object box = runLiftedWord(mkWInfo, v).r[0];
          for (int n : counts) {
            Fiber got = runGo(goEntry, box, n);
            long expected = loopExpected(v, n);
            check("w32d: loop(" + v + "," + n + ") exact",
                got.r[0] instanceof Con.W1 cw && cw.w0 == expected,
                "got=" + got.r[0] + " expected=" + expected);
          }
        }
        // tak with the default SCC pipeline (the shape w22c pins): non-tail
        // self-recursion never loop-inlines (bytes identical), stays
        // Loader-clean and exact.
        Compiled takOn = compileSingle(takDocW());
        checkLoader(takOn, "tak module");
        final Compiled[] takOffBox = new Compiled[1];
        withProp(ImmediateContAndTailLowering.LOOP_RETURN_INLINE_PROPERTY, "false", () -> {
          takOffBox[0] = compileSingle(takDocW());
        });
        check("w32d: tak never loop-inlines",
            java.util.Arrays.equals(takOn.bytes(), takOffBox[0].bytes()),
            "tak must keep the legacy path");
        Info takEntry = linkSingle(takOn, "W32D", "tak", 3,
            List.of("int", "int", "int"), List.of("int"));
        // Reference values verified against an independent Python oracle.
        long[][] takCases = {{18, 12, 6, 18}, {0, 5, 3, 5}, {1, 0, 0, 0}, {2, 1, 0, 2}};
        for (long[] kase : takCases) {
          Fiber tf = freshFiber();
          if (!tf.reserve(8, 64)) {
            throw new IllegalStateException("reserve: " + tf.faultMessage());
          }
          tf.pushInfo(Stop.frame(1, 0));
          tf.w[0] = kase[0];
          tf.w[1] = kase[1];
          tf.w[2] = kase[2];
          tf.next = takEntry;
          int tstatus = pump(tf);
          check("w32d: tak runs exact", tstatus == Abi.DONE && tf.w[0] == kase[3],
              "tak(" + kase[0] + "," + kase[1] + "," + kase[2] + ")=" + tf.w[0]
                  + " status=" + tstatus + " fault=" + tf.faultMessage());
        }
      });
    } catch (Throwable t) {
      check("w32d: loop inline emission", false, String.valueOf(t));
    }
  }

  // --------------------------------------- Pillar 2: word-bit call sites

  private static Ident wordFun(String name) {
    return gid("ghc-internal", "GHC.Internal.Word", name);
  }

  private static External wordExternal(String name) {
    return new External(wordFun(name), 1, "function", "", LIFTED, false);
  }

  private static Constructor wordW64Constructor() {
    return new Constructor(conIdent("ghc-internal", "GHC.Internal.Word", "W64#"),
        null, 1, 1, List.of(Rep.INT), null);
  }

  private static Constructor wordIBoxConstructor() {
    return new Constructor(conIdent("ghc-internal", "GHC.Internal.Types", "I#"),
        null, 1, 1, List.of(Rep.INT), null);
  }

  private static Constructor wordSentinelConstructor() {
    return new Constructor(conIdent("w32d-stub", "W32DB", "Sentinel"),
        null, 1, 1, List.of(Rep.INT), null);
  }

  private static final long WORD_SENTINEL = 57005L;

  private static Doc wordModuleB(List<String> opNames) {
    Constructor sentinel = wordSentinelConstructor();
    Constructor w64 = wordW64Constructor();
    Map<String, Constructor> ctors = new LinkedHashMap<>();
    ctors.put(sentinel.id().key(), sentinel);
    // The caller's box builder constructs W64 values; cross-module
    // agreement requires the owner to declare them too.
    ctors.put(w64.id().key(), w64);
    List<Bind> binds = new ArrayList<>();
    Ident a = lid("w32dB-a");
    for (String name : opNames) {
      ConE slow = new ConE(sentinel.id(),
          List.of(new LitArg(new Lit("number", "int", Long.toString(WORD_SENTINEL),
              null, null, null, null, null))),
          List.of(INTS));
      binds.add(fun(wordFun(name), List.of(localBinder(a, LIFTED)), LIFTED, slow));
    }
    return docOfUnit("ghc-internal", "GHC.Internal.Word",
        List.of(new BindGroup(false, binds)), ctors, Map.of());
  }

  private record WordOp(String name, boolean intResult, java.util.function.LongUnaryOperator ref) {}

  private static List<WordOp> wordOps() {
    return List.of(
        new WordOp("byteSwap64", false, Long::reverseBytes),
        new WordOp("bitReverse64", false, Long::reverse),
        new WordOp("byteSwap", false, Long::reverseBytes),
        new WordOp("bitReverse", false, Long::reverse),
        new WordOp("byteSwap32", false,
            w -> Integer.toUnsignedLong(Integer.reverseBytes((int) w))),
        new WordOp("byteSwap16", false,
            w -> Short.toUnsignedLong(Short.reverseBytes((short) w))),
        new WordOp("$fBitsWord64_$cpopCount", true, w -> (long) Long.bitCount(w)),
        new WordOp("$fFiniteBitsWord64_$ccountLeadingZeros", true,
            w -> (long) Long.numberOfLeadingZeros(w)),
        new WordOp("$fFiniteBitsWord64_$ccountTrailingZeros", true,
            w -> (long) Long.numberOfTrailingZeros(w)),
        new WordOp("$fBitsWord_$cpopCount", true, w -> (long) Long.bitCount(w)),
        new WordOp("$fFiniteBitsWord_$ccountLeadingZeros", true,
            w -> (long) Long.numberOfLeadingZeros(w)),
        new WordOp("$fFiniteBitsWord_$ccountTrailingZeros", true,
            w -> (long) Long.numberOfTrailingZeros(w)));
  }

  private static Map<String, byte[]> filesOf(String className, byte[] bytes, Codegen cg,
      List<Admission.Verdict> order) throws Exception {
    Map<String, byte[]> files = new LinkedHashMap<>();
    files.put(className + ".class", bytes);
    files.put(className + ".link.json",
        cg.manifest(order).getBytes(StandardCharsets.UTF_8));
    return files;
  }

  private static Fiber runLiftedWord(Info entry, long word) throws Exception {
    Fiber f = freshFiber();
    if (!f.reserve(4, 8)) {
      throw new IllegalStateException("reserve: " + f.faultMessage());
    }
    f.pushInfo(Stop.frame(0, 1));
    f.w[0] = word;
    f.next = entry;
    int status = pump(f);
    if (status != Abi.DONE) {
      throw new IllegalStateException(
          "expected DONE, got " + status + " fault=" + f.faultMessage());
    }
    return f;
  }

  private static Fiber runLiftedRef(Info entry, Object ref) throws Exception {
    Fiber f = freshFiber();
    if (!f.reserve(4, 8)) {
      throw new IllegalStateException("reserve: " + f.faultMessage());
    }
    f.pushInfo(Stop.frame(0, 1));
    f.r[0] = ref;
    f.next = entry;
    int status = pump(f);
    if (status != Abi.DONE) {
      throw new IllegalStateException(
          "expected DONE, got " + status + " fault=" + f.faultMessage());
    }
    return f;
  }

  private static void withBootstrapForce(ThrowingRunnable body) throws Exception {
    withProp("ghcjvm.codegen.importBootstrapForce", "true", body);
  }

  private static void wordBitEmission() {
    try {
      withBootstrapForce(() -> {
        List<WordOp> ops = wordOps();
        List<String> names = new ArrayList<>();
        for (WordOp op : ops) {
          names.add(op.name());
        }
        // Caller module: box builder plus one case-wrapped call site per op
        // (non-tail, so the call-site intrinsic engages).
        Constructor w64 = wordW64Constructor();
        Constructor ibox = wordIBoxConstructor();
        Map<String, Constructor> ctorsA = new LinkedHashMap<>();
        ctorsA.put(w64.id().key(), w64);
        ctorsA.put(ibox.id().key(), ibox);
        Ident w = lid("w32d-w");
        Ident a = lid("w32d-a");
        Ident r = lid("w32d-r");
        Bind mkW = fun(gid("u", "W32D", "mkW"), List.of(localBinder(w, INTS)), LIFTED,
            new ConE(w64.id(), List.of(new VarArg(w)), List.of(INTS)));
        List<Bind> bindsA = new ArrayList<>();
        bindsA.add(mkW);
        Map<String, External> externals = new LinkedHashMap<>();
        for (WordOp op : ops) {
          Ident goId = gid("u", "W32D", "go_" + op.name().replace('$', '_'));
          CaseE call = new CaseE(new App(wordFun(op.name()), List.of(new VarArg(a))),
              localBinder(r, LIFTED), new AltType("alg", 1, null, Rep.LIFTED),
              List.of(new Alt("default", null, null, List.of(), new App(r, List.of()))));
          bindsA.add(fun(goId, List.of(localBinder(a, LIFTED)), LIFTED, call));
          externals.put(wordFun(op.name()).key(), wordExternal(op.name()));
        }
        Doc docA = docOfUnit("u", "W32D", List.of(new BindGroup(false, bindsA)),
            ctorsA, externals);
        Doc docB = wordModuleB(names);
        Compiled c = compileDoc(docA, Map.of(docB.module(), docB));
        checkLoader(c, "word-bits caller module");
        Compiled cb = compileDoc(docB, Map.of(docA.module(), docA));
        checkLoader(cb, "word-bits stub module");
        check("w32d: word-bit fast path emits unwrap",
            anyMethodInvokes(c.bytes(), "ghcjvm/rts/Thunk", "unwrapIfCon"),
            "caller must unwrap args");
        Map<String, byte[]> files = new LinkedHashMap<>();
        files.putAll(filesOf(c.cg().className, c.bytes(), c.cg(), c.order()));
        files.putAll(filesOf(cb.cg().className, cb.bytes(), cb.cg(), cb.order()));
        long[] edges =
            {0L, 1L, -1L, Long.MIN_VALUE, Long.MAX_VALUE, 0x0123456789ABCDEFL,
                0x80000000L, 0x8000L};
        int probes = 0;
        for (WordOp op : ops) {
          String goName = "go_" + op.name().replace('$', '_');
          Info[] pair = new Linker(files).linkUnion("W32D", "mkW", 1,
              List.of("int"), List.of("lifted"), "W32D", goName, 1,
              List.of("lifted"), List.of("lifted"));
          Info mkWInfo = pair[0];
          Info goInfo = pair[1];
          for (long v : edges) {
            long expected = op.ref().applyAsLong(v);
            Fiber boxed = runLiftedWord(mkWInfo, v);
            Object box = boxed.r[0];
            check("w32d: " + op.name() + " box is W1(" + v + ")",
                box instanceof Con.W1, String.valueOf(box));
            // Direct Con: fast path.
            Fiber direct = runLiftedRef(goInfo, box);
            Object got = direct.r[0];
            check("w32d: " + op.name() + "(" + v + ") direct exact",
                got instanceof Con.W1 cw && cw.w0 == expected,
                "got=" + got + " expected=" + expected);
            probes++;
            // Evaluated thunk: unwraps to the same fast path.
            Thunk ev = new Thunk(new UnitCode().entry);
            ev.publish(box);
            Fiber evaled = runLiftedRef(goInfo, ev);
            Object gotEv = evaled.r[0];
            check("w32d: " + op.name() + "(" + v + ") evaluated-thunk exact",
                gotEv instanceof Con.W1 cw && cw.w0 == expected,
                "got=" + gotEv + " expected=" + expected);
            probes++;
          }
          // Non-box argument: slow path into the stub sentinel.
          Fiber slow = runLiftedRef(goInfo, new Object());
          Object gotSlow = slow.r[0];
          check("w32d: " + op.name() + " slow path sentinel",
              gotSlow instanceof Con.W1 cw && cw.w0 == WORD_SENTINEL,
              "got=" + gotSlow);
          probes++;
          // Raising thunk argument: never forced, slow path sentinel.
          Thunk raising = Thunk.of0(new RaiseCode().entry);
          Fiber slowRaise = runLiftedRef(goInfo, raising);
          Object gotRaise = slowRaise.r[0];
          check("w32d: " + op.name() + " raising thunk never forced",
              gotRaise instanceof Con.W1 cw && cw.w0 == WORD_SENTINEL,
              "got=" + gotRaise);
          probes++;
        }
        check("w32d: word-bit probes ran", probes == ops.size() * (edges.length * 2 + 2),
            "probes=" + probes);
        // I#-less document: int-returning ops decline gracefully to the
        // stub (same-box ops would still fast-path; popCount proves it).
        Map<String, Constructor> ctorsNoI = new LinkedHashMap<>();
        ctorsNoI.put(w64.id().key(), w64);
        List<Bind> bindsNoI = new ArrayList<>();
        bindsNoI.add(mkW);
        WordOp pop = ops.get(6);
        Ident goPop = gid("u", "W32D", "go_" + pop.name().replace('$', '_'));
        Map<String, External> extNoI = new LinkedHashMap<>();
        extNoI.put(wordFun(pop.name()).key(), wordExternal(pop.name()));
        bindsNoI.add(fun(goPop, List.of(localBinder(a, LIFTED)), LIFTED,
            new CaseE(new App(wordFun(pop.name()), List.of(new VarArg(a))),
                localBinder(r, LIFTED), new AltType("alg", 1, null, Rep.LIFTED),
                List.of(new Alt("default", null, null, List.of(), new App(r, List.of()))))));
        Doc docNoI = docOfUnit("u", "W32D", List.of(new BindGroup(false, bindsNoI)),
            ctorsNoI, extNoI);
        Compiled cNoI = compileDoc(docNoI, Map.of(docB.module(), docB));
        checkLoader(cNoI, "word-bits I#-less module");
        Map<String, byte[]> filesNoI = new LinkedHashMap<>();
        filesNoI.putAll(filesOf(cNoI.cg().className, cNoI.bytes(), cNoI.cg(), cNoI.order()));
        filesNoI.putAll(filesOf(cb.cg().className, cb.bytes(), cb.cg(), cb.order()));
        Info[] pairNoI = new Linker(filesNoI).linkUnion("W32D", "mkW", 1,
            List.of("int"), List.of("lifted"), "W32D",
            "go_" + pop.name().replace('$', '_'), 1,
            List.of("lifted"), List.of("lifted"));
        Fiber boxedNoI = runLiftedWord(pairNoI[0], 7L);
        Fiber slowNoI = runLiftedRef(pairNoI[1], boxedNoI.r[0]);
        check("w32d: I#-less popCount takes slow path",
            slowNoI.r[0] instanceof Con.W1 cw && cw.w0 == WORD_SENTINEL,
            "got=" + slowNoI.r[0]);
      });
    } catch (Throwable t) {
      check("w32d: word-bit emission", false, String.valueOf(t));
    }
  }

  // ----------------- Wave 32D follow-up: cold-block explosion guard
  //
  // On 20-deep chained Integer expressions (pidigits/symalg/veritas),
  // every fork-duplicating non-tail call-site fast path used to inline
  // `deliver(k)` while ALSO registering a `b<return>` whose deferred body
  // re-lowered the same continuation: T(n) = T(n-1)+...+T(n-4) blocks and
  // class emission died past the 65,535 constant-pool limit. The chained
  // modules below reproduce that shape (24 chained non-tail call sites);
  // they must compile compact, pass Loader.check, and evaluate exact.

  private static final int COLD_CHAIN_DEPTH = 24;
  private static final int COLD_SIBLINGS = 8;

  private static Ident integerFun(String name) {
    return gid("ghc-internal", "GHC.Internal.Bignum.Integer", name);
  }

  private static Constructor integerISConstructor() {
    return new Constructor(conIdent("ghc-internal", "GHC.Internal.Bignum.Integer", "IS"),
        null, 1, 1, List.of(Rep.INT), null);
  }

  private static External integerExternal(String name, int arity) {
    List<Rep> args = new ArrayList<>();
    for (int i = 0; i < arity; i++) {
      args.add(Rep.LIFTED);
    }
    return new External(integerFun(name), arity, "function", "", args, false);
  }

  /**
   * Integer test module B: a real (wrapping) addition. Levels whose
   * continuation exceeds the fork gate take the normal call path here, so
   * the stub must be exact (it is, for every sum that fits in 64 bits —
   * all sums in the test do). Unbox both {@code IS} payloads, add with
   * {@code +#}, rebox.
   */
  private static Doc integerModuleB() {
    Constructor is = integerISConstructor();
    Map<String, Constructor> ctors = new LinkedHashMap<>();
    ctors.put(is.id().key(), is);
    Ident a = lid("w32dB-a");
    Ident b = lid("w32dB-b");
    Ident xa = lid("w32dB-xa");
    Ident xb = lid("w32dB-xb");
    Ident xr = lid("w32dB-xr");
    ConE rebox = new ConE(is.id(), List.of(new VarArg(xr)), List.of(INTS));
    Expr addPrim = new CaseE(
        new OpE(primop("+#"), List.of(new VarArg(xa), new VarArg(xb)), INTS, null),
        localBinder(xr, INTS),
        new AltType("prim", 0, null, Rep.INT),
        List.of(new Alt("default", null, null, List.of(), rebox)));
    Expr unboxB = new CaseE(new App(b, List.of()), localBinder(lid("w32dB-db"), LIFTED),
        new AltType("alg", 1, null, Rep.LIFTED),
        List.of(new Alt("data", is.id(), null, List.of(localBinder(xb, INTS)), addPrim)));
    Expr unboxA = new CaseE(new App(a, List.of()), localBinder(lid("w32dB-da"), LIFTED),
        new AltType("alg", 1, null, Rep.LIFTED),
        List.of(new Alt("data", is.id(), null, List.of(localBinder(xa, INTS)), unboxB)));
    List<Bind> binds = List.of(fun(integerFun("integerAdd"),
        List.of(localBinder(a, LIFTED), localBinder(b, LIFTED)), LIFTED, unboxA));
    return docOfUnit("ghc-internal", "GHC.Internal.Bignum.Integer",
        List.of(new BindGroup(false, binds)), ctors, Map.of());
  }

  /**
   * {@code goFb(x) = x + 1 + ... + 24} as 24 chained non-tail
   * {@code integerAdd} call sites: each level scrutinizes its sum and the
   * continuation holds the rest of the chain. Each addend {@code ci} is
   * materialized by its own saturated call to the same-module {@code mkIS}
   * box builder over an unboxed literal (a call argument is a variable,
   * never a constructor), so the nest holds 48 non-tail call sites in
   * total.
   */
  private static Doc coldIntegerChainDoc() {
    Constructor is = integerISConstructor();
    Map<String, Constructor> ctors = new LinkedHashMap<>();
    ctors.put(is.id().key(), is);
    Ident x = lid("w32d-fb-x");
    Ident w = lid("w32d-fb-w");
    Ident mkISId = gid("u", "W32D", "mkIS");
    Bind mkIS = fun(mkISId, List.of(localBinder(w, INTS)), LIFTED,
        new ConE(is.id(), List.of(new VarArg(w)), List.of(INTS)));
    Expr e = new App(lid("w32d-fb-t" + COLD_CHAIN_DEPTH), List.of());
    for (int i = COLD_CHAIN_DEPTH; i >= 1; i--) {
      Ident prev = (i == 1) ? x : lid("w32d-fb-t" + (i - 1));
      Expr addScrut = new App(integerFun("integerAdd"),
          List.of(new VarArg(prev), new VarArg(lid("w32d-fb-c" + i))));
      Expr addCase = new CaseE(addScrut, localBinder(lid("w32d-fb-t" + i), LIFTED),
          new AltType("alg", 1, null, Rep.LIFTED),
          List.of(new Alt("default", null, null, List.of(), e)));
      Expr fromScrut = new App(mkISId, List.of(new LitArg(intLit(String.valueOf(i)))));
      e = new CaseE(fromScrut, localBinder(lid("w32d-fb-c" + i), LIFTED),
          new AltType("alg", 1, null, Rep.LIFTED),
          List.of(new Alt("default", null, null, List.of(), addCase)));
    }
    Bind go = fun(gid("u", "W32D", "goFb"), List.of(localBinder(x, LIFTED)), LIFTED, e);
    List<Bind> binds = new ArrayList<>();
    binds.add(mkIS);
    binds.add(go);
    Map<String, External> externals = new LinkedHashMap<>();
    externals.put(integerFun("integerAdd").key(), integerExternal("integerAdd", 2));
    return docOfUnit("u", "W32D", List.of(new BindGroup(false, binds)), ctors, externals);
  }

  /** Compact emission: well under the 65,535 constant-pool limit and 100 KB. */
  private static void checkCompact(Compiled c, String what) {
    try {
      int cp = ClassFile.of().parse(c.bytes()).constantPool().size();
      int size = c.bytes().length;
      check("w32d: " + what + " compact (" + size + "B, " + cp + " CP)",
          size < 100 * 1024 && cp < 30000, "size=" + size + " cp=" + cp);
    } catch (Throwable t) {
      check("w32d: " + what + " compact", false, String.valueOf(t));
    }
  }

  private static void coldIntegerChainEmission() {
    try {
      withBootstrapForce(() -> {
        Doc docA = coldIntegerChainDoc();
        Doc docB = integerModuleB();
        Compiled c = compileDoc(docA, Map.of(docB.module(), docB));
        checkLoader(c, "cold integer-chain module");
        checkCompact(c, "cold integer-chain module");
        Compiled cb = compileDoc(docB, Map.of(docA.module(), docA));
        checkLoader(cb, "cold integer-chain stub module");
        Map<String, byte[]> files = new LinkedHashMap<>();
        files.putAll(filesOf(c.cg().className, c.bytes(), c.cg(), c.order()));
        files.putAll(filesOf(cb.cg().className, cb.bytes(), cb.cg(), cb.order()));
        long expectedBase = 0;
        for (int i = 1; i <= COLD_CHAIN_DEPTH; i++) {
          expectedBase += i;
        }
        for (long xv : new long[] {0L, 5L, -7L, 123456789L}) {
          Info[] pair = new Linker(files).linkUnion("W32D", "mkIS", 1,
              List.of("int"), List.of("lifted"), "W32D", "goFb", 1,
              List.of("lifted"), List.of("lifted"));
          Fiber boxed = runLiftedWord(pair[0], xv);
          Object box = boxed.r[0];
          check("w32d: cold chain arg is IS(" + xv + ")",
              box instanceof Con.W1, String.valueOf(box));
          Fiber direct = runLiftedRef(pair[1], box);
          long expected = xv + expectedBase;
          check("w32d: cold chain(" + xv + ") exact",
              direct.r[0] instanceof Con.W1 cw && cw.w0 == expected,
              "got=" + direct.r[0] + " expected=" + expected);
          // Evaluated-thunk argument unwraps onto the same fast path.
          Thunk ev = new Thunk(new UnitCode().entry);
          ev.publish(box);
          Fiber evaled = runLiftedRef(pair[1], ev);
          check("w32d: cold chain(" + xv + ") thunk-wrapped exact",
              evaled.r[0] instanceof Con.W1 cw && cw.w0 == expected,
              "got=" + evaled.r[0] + " expected=" + expected);
        }
      });
    } catch (Throwable t) {
      check("w32d: cold integer chain", false, String.valueOf(t));
    }
  }

  private static final String COLD_SWAP = "byteSwap64";

  /**
   * Swap test module B: test-only identity fallback. The 24-chain applies
   * {@code byteSwap64} an even number of times (and the 8-sibling loop an
   * even number per iteration), so slow-path levels — which take the
   * normal call path here under the fork gate — still compose to the exact
   * identity. The fast path itself is pinned shape-wise by
   * {@link #wordBitEmission}; this module only checks compact emission of
   * the deep chain, not which levels take the fast path.
   */
  private static Doc coldSwapModuleB() {
    Constructor w64 = wordW64Constructor();
    Constructor ibox = wordIBoxConstructor();
    Map<String, Constructor> ctors = new LinkedHashMap<>();
    ctors.put(w64.id().key(), w64);
    ctors.put(ibox.id().key(), ibox);
    Ident w = lid("w32dB-sw-w");
    List<Bind> binds = List.of(fun(wordFun(COLD_SWAP),
        List.of(localBinder(w, LIFTED)), LIFTED, new App(w, List.of())));
    return docOfUnit("ghc-internal", "GHC.Internal.Word",
        List.of(new BindGroup(false, binds)), ctors, Map.of());
  }

  /**
   * 24 chained non-tail {@code byteSwap64} call sites (an involution, so
   * the chain is the identity) plus a self-tail-recursive loop with
   * {@value #COLD_SIBLINGS} sequential sibling swaps per iteration (past
   * the loop-inline layer cap, so the cold fallback path carries it).
   */
  private static Doc coldSwapDoc() {
    Constructor w64 = wordW64Constructor();
    Constructor ibox = wordIBoxConstructor();
    Map<String, Constructor> ctors = new LinkedHashMap<>();
    ctors.put(w64.id().key(), w64);
    ctors.put(ibox.id().key(), ibox);
    Ident x = lid("w32d-sw-x");
    Ident w = lid("w32d-sw-w");
    Bind mkW = fun(gid("u", "W32D", "mkW"), List.of(localBinder(w, INTS)), LIFTED,
        new ConE(w64.id(), List.of(new VarArg(w)), List.of(INTS)));
    Expr e = new App(lid("w32d-sw-s" + COLD_CHAIN_DEPTH), List.of());
    for (int i = COLD_CHAIN_DEPTH; i >= 1; i--) {
      Ident prev = (i == 1) ? x : lid("w32d-sw-s" + (i - 1));
      e = caseLiftedOf(new App(wordFun(COLD_SWAP), List.of(new VarArg(prev))),
          "w32d-sw-s" + i, e);
    }
    Bind goSwap = fun(gid("u", "W32D", "goSwap"), List.of(localBinder(x, LIFTED)), LIFTED, e);
    Ident acc = lid("w32d-sw-acc");
    Ident n = lid("w32d-sw-n");
    Ident m = lid("w32d-sw-m");
    Expr step = primDec(n, m, new App(gid("u", "W32D", "loop8"),
        List.of(new VarArg(lid("w32d-sw-q" + COLD_SIBLINGS)), new VarArg(m))));
    for (int i = COLD_SIBLINGS; i >= 1; i--) {
      Ident prev = (i == 1) ? acc : lid("w32d-sw-q" + (i - 1));
      step = caseLiftedOf(new App(wordFun(COLD_SWAP), List.of(new VarArg(prev))),
          "w32d-sw-q" + i, step);
    }
    Expr loopBody = new CaseE(
        new OpE(primop("<=#"), List.of(new VarArg(n), new LitArg(intLit("0"))), INTS, null),
        localBinder(lid("w32d-sw-t0"), INTS),
        new AltType("prim", 0, null, Rep.INT),
        List.of(
            new Alt("lit", null, intLit("1"), List.of(), new App(acc, List.of())),
            new Alt("default", null, null, List.of(), step)));
    Bind loop8 = fun(gid("u", "W32D", "loop8"),
        List.of(localBinder(acc, LIFTED), localBinder(n, INTS)), LIFTED, loopBody);
    List<Bind> binds = new ArrayList<>();
    binds.add(mkW);
    binds.add(goSwap);
    binds.add(loop8);
    Map<String, External> externals = new LinkedHashMap<>();
    externals.put(wordFun(COLD_SWAP).key(), wordExternal(COLD_SWAP));
    return docOfUnit("u", "W32D", List.of(new BindGroup(true, binds)), ctors, externals);
  }

  private static void coldSwapChainEmission() {
    try {
      withBootstrapForce(() -> {
        Doc docA = coldSwapDoc();
        Doc docB = coldSwapModuleB();
        Compiled c = compileDoc(docA, Map.of(docB.module(), docB));
        checkLoader(c, "cold swap-chain module");
        checkCompact(c, "cold swap-chain module");
        Compiled cb = compileDoc(docB, Map.of(docA.module(), docA));
        checkLoader(cb, "cold swap-chain stub module");
        Map<String, byte[]> files = new LinkedHashMap<>();
        files.putAll(filesOf(c.cg().className, c.bytes(), c.cg(), c.order()));
        files.putAll(filesOf(cb.cg().className, cb.bytes(), cb.cg(), cb.order()));
        long[] edges = {0L, 1L, -1L, Long.MIN_VALUE, Long.MAX_VALUE, 0x0123456789ABCDEFL};
        int[] counts = {0, 1, 3};
        for (long v : edges) {
          Info[] swapPair = new Linker(files).linkUnion("W32D", "mkW", 1,
              List.of("int"), List.of("lifted"), "W32D", "goSwap", 1,
              List.of("lifted"), List.of("lifted"));
          Fiber boxed = runLiftedWord(swapPair[0], v);
          Fiber got = runLiftedRef(swapPair[1], boxed.r[0]);
          check("w32d: cold swap24(" + v + ") exact",
              got.r[0] instanceof Con.W1 cw && cw.w0 == v, "got=" + got.r[0]);
          Info[] loopPair = new Linker(files).linkUnion("W32D", "mkW", 1,
              List.of("int"), List.of("lifted"), "W32D", "loop8", 2,
              List.of("lifted", "int"), List.of("lifted"));
          Fiber lboxed = runLiftedWord(loopPair[0], v);
          for (int k : counts) {
            Fiber lgot = runGo(loopPair[1], lboxed.r[0], k);
            check("w32d: cold loop8(" + v + "," + k + ") exact",
                lgot.r[0] instanceof Con.W1 cw && cw.w0 == v, "got=" + lgot.r[0]);
          }
        }
      });
    } catch (Throwable t) {
      check("w32d: cold swap chain", false, String.valueOf(t));
    }
  }

  // -------------------------------------- Pillar 3: sync catch unwinding

  private static final class OutcomeHandler extends Code {
    final Info entry;
    final long result;
    int calls;
    int entryMask = -1;
    Object seen;

    OutcomeHandler(long result) {
      this.result = result;
      this.entry =
          Info.blockWithFormal(this, 0, Abi.FUNCTION, "w32d-outcome", 0, 1, 2, 0, 0);
    }

    @Override
    public int run(int label, Fiber f) {
      calls++;
      entryMask = f.mask;
      seen = f.r[0];
      f.r[0] = w32dBox(result);
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return entry;
    }
  }

  private static final class ReraiseHandler extends Code {
    final Info entry =
        Info.blockWithFormal(this, 0, Abi.FUNCTION, "w32d-reraise", 0, 1, 2, 0, 0);
    final Object payload;
    int calls;

    ReraiseHandler(Object payload) {
      this.payload = payload;
    }

    @Override
    public int run(int label, Fiber f) {
      calls++;
      return f.raiseUser(payload);
    }

    @Override
    public Info info(int label) {
      return entry;
    }
  }

  private static final class RaiseBlock extends Code {
    final Info entry = Info.block(this, 0, Abi.FUNCTION, "w32d-raise", 0, 0, 0, 0);
    final HsException ex;

    RaiseBlock(HsException ex) {
      this.ex = ex;
    }

    @Override
    public int run(int label, Fiber f) {
      return f.raise(ex);
    }

    @Override
    public Info info(int label) {
      return entry;
    }
  }

  /**
   * Standard-shape trampoline that counts executions. In fast mode the new
   * sync path bypasses it (any call is a fault); in default mode it
   * emulates the legacy handoff (delivers the shared outcome).
   */
  private static final class CountTrampoline extends Code {
    final Info entry = Info.block(this, 0, Abi.FUNCTION, "<catch-handler>", 0, 2, 0, 0);
    final Object outcome;
    int calls;

    CountTrampoline(Object outcome) {
      this.outcome = outcome;
    }

    @Override
    public int run(int label, Fiber f) {
      calls++;
      if (isFast()) {
        return f.fault("w32d: trampoline must be bypassed in fast mode");
      }
      if (!(f.r[0] instanceof Con.W1)) {
        return f.fault("w32d: legacy trampoline got no payload");
      }
      f.r[1] = null;
      f.r[0] = outcome;
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return entry;
    }
  }

  /**
   * Legacy-emulating trampoline for the deep chain: applies the handler
   * closure through the real protocol when (and only when) the legacy path
   * runs it.
   */
  private static final class BypassTrampoline extends Code {
    final Info entry = Info.block(this, 0, Abi.FUNCTION, "<catch-handler>", 0, 2, 0, 0);
    int calls;

    @Override
    public int run(int label, Fiber f) {
      calls++;
      return Apply.applyRefVoid(f, f.r[1], f.r[0]);
    }

    @Override
    public Info info(int label) {
      return entry;
    }
  }

  private static void catchSyncUnwindRts() {
    try {
      boolean fast = isFast();
      // Single compiled catch: bypass in fast mode, legacy trampoline
      // otherwise; identical observable result either way.
      {
        Object payload = w32dBox(11L);
        Object outcome = w32dBox(4242L);
        OutcomeHandler handler = new OutcomeHandler(4242L);
        CountTrampoline tramp = new CountTrampoline(outcome);
        Pap closure = Pap.ofFunction(handler.entry);
        Fiber f = freshFiber();
        f.pushInfo(Stop.frame(0, 1));
        if (!CatchFrame.pushCompiled(f, tramp.entry, closure, Abi.UNMASKED)) {
          throw new IllegalStateException("push: " + f.faultMessage());
        }
        f.mask = Abi.UNMASKED;
        f.next = new RaiseBlock(new HsException(HsException.USER, payload)).entry;
        int status = pump(f);
        check("w32d: single catch completes", status == Abi.DONE,
            "status=" + status + " fault=" + f.faultMessage());
        check("w32d: single catch delivers outcome",
            f.r[0] instanceof Con.W1 cw && cw.w0 == 4242L, String.valueOf(f.r[0]));
        check("w32d: single catch restores mask", f.mask == Abi.UNMASKED, "mask=" + f.mask);
        check("w32d: single catch empties stack",
            f.stackDepthWords() == 0 && f.stackDepthRefs() == 0,
            "w=" + f.stackDepthWords() + " r=" + f.stackDepthRefs());
        // In fast mode the direct-apply path runs the handler; in default
        // mode the legacy trampoline emulation delivers the outcome itself.
        check("w32d: single catch handler ran once",
            fast ? handler.calls == 1 : handler.calls == 0,
            "calls=" + handler.calls);
        check("w32d: single catch handler saw payload",
            fast ? handler.seen == payload : handler.seen == null,
            String.valueOf(handler.seen));
        check("w32d: single catch handler entered masked",
            fast ? handler.entryMask == Abi.MASKED_INTERRUPTIBLE : handler.entryMask == -1,
            "mask=" + handler.entryMask);
        check("w32d: trampoline " + (fast ? "bypassed" : "ran"),
            fast ? tramp.calls == 0 : tramp.calls == 1,
            "calls=" + tramp.calls);
      }
      // Sixteen-deep bracket-style re-throwing chain plus an outer direct
      // catch: the dispatcher RAISE loop drives every level.
      {
        Object payload = w32dBox(13L);
        Object outcome = w32dBox(777L);
        OutcomeHandler outer = new OutcomeHandler(777L);
        BypassTrampoline tramp = new BypassTrampoline();
        ReraiseHandler reraise = new ReraiseHandler(payload);
        Pap reraisePap = Pap.ofFunction(reraise.entry);
        Fiber f = freshFiber();
        f.pushInfo(Stop.frame(0, 1));
        if (!CatchFrame.push(f, outer.entry, Abi.UNMASKED)) {
          throw new IllegalStateException("outer push: " + f.faultMessage());
        }
        for (int i = 0; i < 16; i++) {
          if (!CatchFrame.pushCompiled(f, tramp.entry, reraisePap, Abi.UNMASKED)) {
            throw new IllegalStateException("push " + i + ": " + f.faultMessage());
          }
        }
        f.mask = Abi.UNMASKED;
        f.next = new RaiseBlock(new HsException(HsException.USER, payload)).entry;
        int status = pump(f);
        check("w32d: deep chain completes", status == Abi.DONE,
            "status=" + status + " fault=" + f.faultMessage());
        check("w32d: deep chain delivers outer outcome",
            f.r[0] instanceof Con.W1 cw && cw.w0 == 777L, String.valueOf(f.r[0]));
        check("w32d: deep chain restores mask", f.mask == Abi.UNMASKED, "mask=" + f.mask);
        check("w32d: deep chain empties stack",
            f.stackDepthWords() == 0 && f.stackDepthRefs() == 0,
            "w=" + f.stackDepthWords() + " r=" + f.stackDepthRefs());
        check("w32d: deep chain re-raised 16x", reraise.calls == 16,
            "calls=" + reraise.calls);
        check("w32d: deep chain outer ran once", outer.calls == 1, "calls=" + outer.calls);
        check("w32d: deep trampolines " + (fast ? "bypassed" : "ran 16x"),
            fast ? tramp.calls == 0 : tramp.calls == 16,
            "calls=" + tramp.calls);
      }
      // STM_RETRY propagates past the compiled catch with the saved mask.
      {
        Object closure = new Object();
        CountTrampoline tramp = new CountTrampoline(w32dBox(0L));
        Fiber f = freshFiber();
        f.pushInfo(Stop.frame(0, 0));
        int saved = Abi.MASKED_UNINTERRUPTIBLE;
        if (!CatchFrame.pushCompiled(f, tramp.entry, closure, saved)) {
          throw new IllegalStateException("retry push: " + f.faultMessage());
        }
        f.mask = Abi.MASKED_UNINTERRUPTIBLE;
        f.raised = new HsException(HsException.STM_RETRY, null);
        int st = CatchFrame.compiledFrame().code.unwind(f);
        check("w32d: retry keeps raising", st == Abi.RAISE, "status=" + st);
        check("w32d: retry restores saved mask", f.mask == saved, "mask=" + f.mask);
        check("w32d: retry skips trampoline", tramp.calls == 0, "calls=" + tramp.calls);
      }
      // STACK_OVERFLOW keeps the legacy fault-clearing path in both modes
      // (scoped allowUserFfi exercises the clearing gate deterministically).
      {
        String savedFfi = savedProp("ghcjvm.allowUserFfi");
        System.setProperty("ghcjvm.allowUserFfi", "true");
        try {
          Object closure = new Object();
          CountTrampoline tramp = new CountTrampoline(w32dBox(9L));
          Fiber f = freshFiber();
          f.pushInfo(Stop.frame(0, 0));
          f.mask = Abi.UNMASKED;
          f.fault("w32d-pending");
          if (!CatchFrame.pushCompiled(f, tramp.entry, closure, Abi.UNMASKED)) {
            throw new IllegalStateException("overflow push: " + f.faultMessage());
          }
          f.raised = new HsException(HsException.STACK_OVERFLOW, RtsExceptions.stackOverflow());
          int st = CatchFrame.compiledFrame().code.unwind(f);
          check("w32d: overflow installs handler", st == Abi.CONTINUE, "status=" + st);
          check("w32d: overflow clears fault", f.faultMessage() == null,
              String.valueOf(f.faultMessage()));
          check("w32d: overflow keeps legacy trampoline", tramp.calls == 0,
              "direct unwind never runs the trampoline");
          check("w32d: overflow delivers closure", f.r[1] == closure,
              String.valueOf(f.r[1]));
        } finally {
          restoreProp("ghcjvm.allowUserFfi", savedFfi);
        }
      }
    } catch (Throwable t) {
      check("w32d: sync catch unwind", false, String.valueOf(t));
    }
  }

  // --------------------------------- Pillar 3: deeper inline sync unwind

  private static void catchSyncInlineDepthRts() {
    try {
      boolean fast = isFast();
      // Fused pop-catch geometry with 12 MaskFrame restores above it:
      // the widened (<= 64) scan admits what the old (<= 8) cap declined.
      Object payload = w32dBox(21L);
      Fiber f = freshFiber();
      if (!f.reserve(128, 256)) {
        throw new IllegalStateException("reserve: " + f.faultMessage());
      }
      f.pushInfo(Stop.frame(0, 1));
      Info popCatch = Info.block(new Code() {
        final Info self = Info.block(this, 0, Abi.RETURN_POINT, "w32d-pop", 0, 1, 0, 0);

        @Override
        public int run(int label, Fiber ff) {
          return ff.fault("w32d: pop ran during unwind probe");
        }

        @Override
        public Info info(int label) {
          return self;
        }
      }, 0, Abi.RETURN_POINT, "w32d-pop", 0, 1, 0, 0);
      Object closure = new Object();
      Info tramp = Info.block(new Code() {
        final Info self = Info.block(this, 0, Abi.FUNCTION, "<catch-handler>", 0, 2, 0, 0);

        @Override
        public int run(int label, Fiber ff) {
          return ff.fault("w32d: tramp ran during unwind probe");
        }

        @Override
        public Info info(int label) {
          return self;
        }
      }, 0, Abi.FUNCTION, "<catch-handler>", 0, 2, 0, 0);
      if (!CatchFrame.pushCompiledWithPop(f, tramp, closure, Abi.UNMASKED, popCatch)) {
        throw new IllegalStateException("fused push: " + f.faultMessage());
      }
      int expectedDepth = f.stackDepthRefs();
      for (int i = 0; i < 12; i++) {
        f.pushW(Abi.UNMASKED);
        f.pushInfo(MaskFrame.frame());
      }
      f.mask = Abi.UNMASKED;
      f.fuel = 1_000_000L;
      f.raised = new HsException(HsException.USER, payload);
      int depthBefore = f.stackDepthRefs();
      int outcome = CatchFrame.tryUnwindSyncRaiseInline(f, popCatch, expectedDepth);
      if (fast) {
        check("w32d: 12-deep inline unwind admits", outcome != Integer.MIN_VALUE,
            "declined");
        check("w32d: 12-deep delivers payload", f.r[0] == payload,
            String.valueOf(f.r[0]));
        check("w32d: 12-deep maps mask", f.mask == Abi.MASKED_INTERRUPTIBLE,
            "mask=" + f.mask);
        check("w32d: 12-deep raised cleared",
            f.raised == null && !f.deliveringAsync, "still raised");
      } else {
        check("w32d: inline unwind needs fast mode", outcome == Integer.MIN_VALUE,
            "must decline, got=" + outcome);
        check("w32d: decline leaves stack",
            f.stackDepthRefs() == depthBefore, "depth=" + f.stackDepthRefs());
      }
      // Seventy above-frames still decline in fast mode, with zero
      // mutation (fail-closed far past the 64 cap).
      if (fast) {
        Fiber g = freshFiber();
        if (!g.reserve(128, 256)) {
          throw new IllegalStateException("reserve: " + g.faultMessage());
        }
        g.pushInfo(Stop.frame(0, 1));
        if (!CatchFrame.pushCompiledWithPop(g, tramp, closure, Abi.UNMASKED, popCatch)) {
          throw new IllegalStateException("fused push: " + g.faultMessage());
        }
        int expectedG = g.stackDepthRefs();
        for (int i = 0; i < 70; i++) {
          g.pushW(Abi.UNMASKED);
          g.pushInfo(MaskFrame.frame());
        }
        g.mask = Abi.UNMASKED;
        g.fuel = 1_000_000L;
        g.raised = new HsException(HsException.USER, payload);
        int depthG = g.stackDepthRefs();
        int outG = CatchFrame.tryUnwindSyncRaiseInline(g, popCatch, expectedG);
        check("w32d: 70-deep declines", outG == Integer.MIN_VALUE, "got=" + outG);
        check("w32d: 70-deep leaves stack", g.stackDepthRefs() == depthG,
            "depth=" + g.stackDepthRefs());
      }
    } catch (Throwable t) {
      check("w32d: sync inline depth", false, String.valueOf(t));
    }
  }

  // -------------------------------------------- Pillar 4: async unwinding

  private static boolean needsCapture(Fiber f) throws Exception {
    var m = Class.forName("ghcjvm.rts.AsyncUnwind")
        .getDeclaredMethod("needsApStackCapture", Fiber.class);
    m.setAccessible(true);
    return (boolean) m.invoke(null, f);
  }

  private static final class NopCode extends Code {
    final Info entry;

    NopCode(String name) {
      this.entry = Info.block(this, 0, Abi.RETURN_POINT, name, 0, 0, 0, 0);
    }

    @Override
    public int run(int label, Fiber f) {
      return Abi.CONTINUE;
    }

    @Override
    public Info info(int label) {
      return entry;
    }
  }

  private static void asyncUnwindRts() {
    try {
      Object payload = w32dBox(31L);
      // No ThunkUpdate above the catch: zero-capture path, same delivery.
      {
        OutcomeHandler handler = new OutcomeHandler(3131L);
        Fiber f = freshFiber();
        f.pushInfo(Stop.frame(0, 1));
        if (!CatchFrame.push(f, handler.entry, Abi.UNMASKED)) {
          throw new IllegalStateException("push: " + f.faultMessage());
        }
        f.pushW(Abi.UNMASKED);
        f.pushInfo(MaskFrame.frame());
        f.pushInfo(new NopCode("w32d-nop").entry);
        f.mask = Abi.MASKED_UNINTERRUPTIBLE;
        check("w32d: no-update needs no capture", !needsCapture(f), "must be false");
        f.raised = new HsException(HsException.USER, payload);
        f.deliveringAsync = true;
        int st = ghcjvm.rts.AsyncUnwind.run(f);
        check("w32d: no-update installs handler", st == Abi.CONTINUE, "status=" + st);
        check("w32d: no-update next is handler", f.next == handler.entry,
            String.valueOf(f.next));
        check("w32d: no-update maps mask", f.mask == Abi.MASKED_INTERRUPTIBLE,
            "mask=" + f.mask);
        check("w32d: no-update handler saw payload", f.r[0] == payload,
            String.valueOf(f.r[0]));
      }
      // ThunkUpdate above the catch: capturing path preserves the ApStack.
      {
        OutcomeHandler handler = new OutcomeHandler(3232L);
        Thunk target = new Thunk(new UnitCode().entry);
        Fiber f = freshFiber();
        f.pushInfo(Stop.frame(0, 1));
        if (!CatchFrame.push(f, handler.entry, Abi.UNMASKED)) {
          throw new IllegalStateException("push: " + f.faultMessage());
        }
        f.pushR(target);
        f.pushInfo(ThunkUpdate.frame());
        f.pushInfo(new NopCode("w32d-nop2").entry);
        f.mask = Abi.MASKED_UNINTERRUPTIBLE;
        check("w32d: update needs capture", needsCapture(f), "must be true");
        f.raised = new HsException(HsException.USER, payload);
        f.deliveringAsync = true;
        int st = ghcjvm.rts.AsyncUnwind.run(f);
        check("w32d: update installs handler", st == Abi.CONTINUE, "status=" + st);
        check("w32d: update publishes ApStack",
            target.stateAcquire() == Thunk.INDIRECTION
                && target.payload() instanceof ApStack,
            "state=" + target.stateAcquire() + " payload=" + target.payload());
      }
      // Bottom of stack with no catch: death notice, no capture.
      {
        Fiber f = freshFiber();
        f.pushInfo(new NopCode("w32d-bottom").entry);
        f.mask = Abi.MASKED_UNINTERRUPTIBLE;
        check("w32d: bottom needs no capture", !needsCapture(f), "must be false");
        f.raised = new HsException(HsException.USER, payload);
        f.deliveringAsync = true;
        int st = ghcjvm.rts.AsyncUnwind.run(f);
        check("w32d: bottom unwinds past frames", st != Abi.CONTINUE,
            "status=" + st);
        check("w32d: bottom clears delivery", !f.deliveringAsync, "still delivering");
      }
    } catch (Throwable t) {
      check("w32d: async unwind", false, String.valueOf(t));
    }
  }
}
