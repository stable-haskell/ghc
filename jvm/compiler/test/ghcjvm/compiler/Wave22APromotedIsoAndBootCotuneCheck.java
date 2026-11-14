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
import ghcjvm.compiler.Jstg.Constructor;
import ghcjvm.compiler.Jstg.Expr;
import ghcjvm.compiler.Jstg.Ident;
import ghcjvm.compiler.Jstg.LetE;
import ghcjvm.compiler.Jstg.Lit;
import ghcjvm.compiler.Jstg.LitE;
import ghcjvm.compiler.Jstg.Op;
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.compiler.Jstg.TickE;
import ghcjvm.compiler.Jstg.VarArg;
import ghcjvm.rts.Abi;
import ghcjvm.rts.AotWarmupMain;
import ghcjvm.rts.Capability;
import ghcjvm.rts.Code;
import ghcjvm.rts.Con;
import ghcjvm.rts.Dispatcher;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.Info;
import ghcjvm.rts.MessageBlackHoleWake;
import ghcjvm.rts.Scheduler;
import ghcjvm.rts.Stop;
import ghcjvm.rts.Thunk;
import java.io.ByteArrayOutputStream;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.Optional;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicReference;

/**
 * Wave 22A promotion check: the three already-proven standalone ISO A/B
 * winners (enabled by default, {@code -D} kill switches intact), the
 * Leyden {@code BigNatOps} warmup turn, and the boot-archive {@code
 * --frontend-cotune} recording.
 *
 * <ul>
 *   <li>{@code boundedDirectTail} ({@code -Dghcjvm.codegen.boundedDirectTail},
 *       default true, {@code tailBudget} 24): compiler/runtime budget
 *       agreement, grant exhaustion (bounce), standalone-fiber refusal,
 *       and inbox-pending (async) refusal.</li>
 *   <li>{@code singleEntryThunk} ({@code -Dghcjvm.codegen.singleEntryThunk},
 *       default true): eligibility matrix over synthetic JSTG plus the
 *       RTS {@code SingleEntry} contract (no update frame, no claim, no
 *       memoization, single-acquire environment load).</li>
 *   <li>{@code selectorThunk} ({@code -Dghcjvm.codegen.selectorThunk} /
 *       {@code -Dghcjvm.rts.selectorThunk}, default true): detection
 *       matrix (including {@code W1R3}/{@code W1R4} field projection),
 *       eager shortening, parent release ({@code WeakCheck} structural
 *       analogue), {@code ShortenedField} WHNF preservation, and a
 *       concurrent enter/shorten race ({@code LitmusCheck} L1-L6
 *       analogue: no fault, single-value convergence).</li>
 *   <li>{@code BigNatOps} warmup: {@link AotWarmupMain#trainBigNatOps}
 *       executes the multi-thousand-iteration arithmetic/mod/show turn.</li>
 *   <li>{@code refresh_boot_archive.py}: {@code --reexport-docs} /
 *       {@code --frontend-cotune} surface in {@code --help}, the flag
 *       contract ({@code -O1 -fdicts-strict -fspec-constr
 *       -flate-dmd-anal}), manifest profile recording, and loud refusal
 *       without a pinned frontend.</li>
 * </ul>
 *
 * <p>Run: {@code java -cp <classes> ghcjvm.compiler.Wave22APromotedIsoAndBootCotuneCheck}.
 */
public final class Wave22APromotedIsoAndBootCotuneCheck {
  private Wave22APromotedIsoAndBootCotuneCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (!ok) {
      FAILURES.add(name);
    }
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

  public static void main(String[] args) throws Exception {
    toggleDefaults();
    singleEntryMatrix();
    selectorMatrix();
    tailBudgetRts();
    singleEntryRts();
    selectorRts();
    selectorW1R3();
    selectorEndToEnd();
    selectorShortenedEndToEnd();
    selectorLitmus();
    bigNatWarmup();
    refreshScript();
    if (!FAILURES.isEmpty()) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
    System.out.println("wave22a-promoted-iso-and-boot-cotune-cases ok");
  }

  // ------------------------------------------------------------ JSTG fixtures

  private static Ident lid(String key) {
    return new Ident(key, "e", "u", null, "l", key, null, -1);
  }

  private static Binder refBinder(String key) {
    return new Binder(lid(key), List.of(Rep.LIFTED), false);
  }

  private static Binder wordBinder(String key) {
    return new Binder(lid(key), List.of(Rep.INT), false);
  }

  private static Closure thunkClosure(String update, Expr body) {
    return new Closure(update, "", List.of(), List.of(), body, null, false);
  }

  private static LetE nonRecLet(Bind bind, Expr body) {
    return new LetE(false, false, List.of(bind), body);
  }

  private static CaseE forcingUse(String binderKey) {
    // case <binder> of { _ -> Lit }: single forcing scrutinee position.
    Alt alt = new Alt("data", lid("Con"), null, List.of(),
        new LitE(new Lit("number", "Int", "1", null, null, null, null, null)));
    return new CaseE(new App(lid(binderKey), List.of()), null,
        new AltType("alg", 1, null, Rep.LIFTED), List.of(alt));
  }

  private static void withTogglesOn(Runnable body) {
    String se = savedProp("ghcjvm.codegen.singleEntryThunk");
    String stc = savedProp("ghcjvm.codegen.selectorThunk");
    String str_ = savedProp("ghcjvm.rts.selectorThunk");
    try {
      System.setProperty("ghcjvm.codegen.singleEntryThunk", "true");
      System.setProperty("ghcjvm.codegen.selectorThunk", "true");
      System.setProperty("ghcjvm.rts.selectorThunk", "true");
      body.run();
    } finally {
      restoreProp("ghcjvm.codegen.singleEntryThunk", se);
      restoreProp("ghcjvm.codegen.selectorThunk", stc);
      restoreProp("ghcjvm.rts.selectorThunk", str_);
    }
  }

  // ------------------------------------------------------------ single-entry matrix

  private static void singleEntryMatrix() {
    withTogglesOn(() -> {
      Bind ok = new Bind(refBinder("x"),
          thunkClosure("single-entry", new LitE(new Lit("number", "Int", "2", null, null, null, null, null))));
      check("w22a-se-eligible", SingleEntryThunkLowering.isEligible(nonRecLet(ok, forcingUse("x")), ok),
          "canonical single-use must be eligible");
      Bind dead = new Bind(refBinder("d"),
          thunkClosure("single-entry", new LitE(new Lit("number", "Int", "3", null, null, null, null, null))));
      check("w22a-se-dead-eligible",
          SingleEntryThunkLowering.isEligible(
              new LetE(false, false, List.of(dead),
                  new LitE(new Lit("number", "Int", "0", null, null, null, null, null))),
              dead),
          "dead binding must be eligible");
      Bind updatable = new Bind(refBinder("u"),
          thunkClosure("updatable", new LitE(new Lit("number", "Int", "4", null, null, null, null, null))));
      check("w22a-se-updatable-refused",
          !SingleEntryThunkLowering.isEligible(nonRecLet(updatable, forcingUse("u")), updatable),
          "updatable must stay updatable");
      Bind rec = new Bind(refBinder("r"),
          thunkClosure("single-entry", new LitE(new Lit("number", "Int", "5", null, null, null, null, null))));
      check("w22a-se-recursive-refused",
          !SingleEntryThunkLowering.isEligible(new LetE(false, true, List.of(rec), forcingUse("r")), rec),
          "recursive group must refuse");
      // Two uses along one path.
      Bind two = new Bind(refBinder("t"),
          thunkClosure("single-entry", new LitE(new Lit("number", "Int", "6", null, null, null, null, null))));
      Expr twoUses = new LetE(false, false, List.of(),
          new CaseE(new App(lid("t"), List.of()), null, new AltType("alg", 1, null, Rep.LIFTED),
              List.of(new Alt("data", lid("C"), null, List.of(), new App(lid("t"), List.of())))));
      check("w22a-se-two-uses-refused",
          !SingleEntryThunkLowering.isEligible(new LetE(false, false, List.of(two), twoUses), two),
          "two uses must refuse");
      // Use captured into a constructor argument.
      Bind inCon = new Bind(refBinder("c"),
          thunkClosure("single-entry", new LitE(new Lit("number", "Int", "7", null, null, null, null, null))));
      Expr conUse = new ConE(lid("MkPair"), List.of(new VarArg(lid("c"))),
          List.of(List.of(Rep.LIFTED)));
      check("w22a-se-con-escape-refused",
          !SingleEntryThunkLowering.isEligible(new LetE(false, false, List.of(inCon), conUse), inCon),
          "constructor capture must refuse");
      // Use captured into a sibling (nested-closure) body.
      Bind nested = new Bind(refBinder("n"),
          thunkClosure("single-entry", new LitE(new Lit("number", "Int", "8", null, null, null, null, null))));
      Bind sib = new Bind(refBinder("s"),
          new Closure("reentrant", "", List.of(), List.of(refBinder("a")), new App(lid("n"), List.of()),
              null, false));
      check("w22a-se-sibling-capture-refused",
          !SingleEntryThunkLowering.isEligible(
              new LetE(false, false, List.of(nested, sib), forcingUse("s")), nested),
          "sibling capture must refuse");
      // Multi-shot continuation in scope vetoes.
      Bind ctrl = new Bind(refBinder("k"),
          thunkClosure("single-entry", new LitE(new Lit("number", "Int", "9", null, null, null, null, null))));
      Expr ctrlUse = new LetE(false, false, List.of(),
          new OpE(new Op("primop", "control0#", null, null, null, null, null),
              List.of(), List.of(), null));
      check("w22a-se-control0-refused",
          !SingleEntryThunkLowering.isEligible(new LetE(false, false, List.of(ctrl), ctrlUse), ctrl),
          "control0# scope must refuse");
    });
  }

  // ------------------------------------------------------------ selector matrix

  private static Map<String, Constructor> pairCtors() {
    Ident con = lid("Pair");
    Map<String, Constructor> m = new HashMap<>();
    m.put("Pair", new Constructor(con, null, 1, 2, List.of(Rep.LIFTED, Rep.LIFTED), ""));
    return m;
  }

  private static Bind selectorBind(String target, String projected, List<Binder> binders) {
    Expr rhs = new App(lid(projected), List.of());
    Alt alt = new Alt("data", lid("Pair"), null, binders, rhs);
    CaseE body = new CaseE(new App(lid(target), List.of()), null,
        new AltType("alg", 1, null, Rep.LIFTED), List.of(alt));
    return new Bind(refBinder("sel"), new Closure("updatable", "", List.of(), List.of(), body, null, false));
  }

  private static void selectorMatrix() {
    withTogglesOn(() -> {
      Bind ok = selectorBind("p", "y", List.of(refBinder("x"), refBinder("y")));
      Optional<SelectorThunkLowering.Spec> spec = SelectorThunkLowering.match(ok, pairCtors());
      check("w22a-sel-match",
          spec.isPresent() && spec.get().targetKey().equals("p") && spec.get().fieldRefIndex() == 1,
          "canonical selector must match with ref index 1, got " + spec);
      Bind single = new Bind(refBinder("sel2"),
          thunkClosure("single-entry", new App(lid("p"), List.of())));
      check("w22a-sel-single-entry-refused",
          SelectorThunkLowering.match(single, pairCtors()).isEmpty(),
          "single-entry closures belong to the other lowering");
      // Word-lane projection refuses (reference lanes only).
      Bind wordProj = selectorBind("p", "w", List.of(refBinder("x"), wordBinder("w")));
      Map<String, Constructor> wordCtors = new HashMap<>();
      wordCtors.put("Pair", new Constructor(lid("Pair"), null, 1, 2,
          List.of(Rep.LIFTED, Rep.INT), ""));
      check("w22a-sel-word-lane-refused",
          SelectorThunkLowering.match(wordProj, wordCtors).isEmpty(),
          "word-lane projection must refuse");
      // Two alternatives refuse.
      Alt a1 = new Alt("data", lid("Pair"), null, List.of(refBinder("x"), refBinder("y")),
          new App(lid("y"), List.of()));
      Alt a2 = new Alt("data", lid("Pair"), null, List.of(refBinder("x"), refBinder("y")),
          new App(lid("x"), List.of()));
      Expr twoAlts = new CaseE(new App(lid("p"), List.of()), null,
          new AltType("alg", 1, null, Rep.LIFTED), List.of(a1, a2));
      Bind two = new Bind(refBinder("sel3"),
          new Closure("updatable", "", List.of(), List.of(), twoAlts, null, false));
      check("w22a-sel-two-alts-refused",
          SelectorThunkLowering.match(two, pairCtors()).isEmpty(), "two alts must refuse");
      // Extra free variable refuses.
      Bind extra = selectorBind("p", "y", List.of(refBinder("x"), refBinder("y")));
      Closure extraCl = (Closure) extra.rhs();
      Expr extraBody = new ConE(lid("Mk"), List.of(new VarArg(lid("q"))),
          List.of(List.of(Rep.LIFTED)));
      Bind extraBind = new Bind(extra.binder(),
          new Closure("updatable", "", List.of(), List.of(),
              new CaseE(new App(lid("p"), List.of()), null,
                  new AltType("alg", 1, null, Rep.LIFTED),
                  List.of(new Alt("data", lid("Pair"), null,
                      List.of(refBinder("x"), refBinder("y")), extraBody))),
              null, false));
      check("w22a-sel-extra-free-refused",
          SelectorThunkLowering.match(extraBind, pairCtors()).isEmpty(),
          "extra free variable must refuse: " + extraCl.update());
      // W1R3-style numbering: word lane skipped, second ref projects as 1.
      Bind w1r3 = selectorBind("t", "r1",
          List.of(wordBinder("w"), refBinder("r0"), refBinder("r1"), refBinder("r2")));
      Map<String, Constructor> w1r3Ctors = new HashMap<>();
      w1r3Ctors.put("Pair", new Constructor(lid("Pair"), null, 5, 4,
          List.of(Rep.INT, Rep.LIFTED, Rep.LIFTED, Rep.LIFTED), ""));
      Optional<SelectorThunkLowering.Spec> wspec = SelectorThunkLowering.match(w1r3, w1r3Ctors);
      check("w22a-sel-w1r3-numbering",
          wspec.isPresent() && wspec.get().fieldRefIndex() == 1,
          "W1R3-style field must number ref-only as 1, got " + wspec);
    });
  }

  // ------------------------------------------------------------ toggles

  private static void toggleDefaults() {
    String bdt = savedProp("ghcjvm.codegen.boundedDirectTail");
    String tb = savedProp("ghcjvm.codegen.tailBudget");
    String se = savedProp("ghcjvm.codegen.singleEntryThunk");
    String stc = savedProp("ghcjvm.codegen.selectorThunk");
    String str_ = savedProp("ghcjvm.rts.selectorThunk");
    try {
      System.clearProperty("ghcjvm.codegen.boundedDirectTail");
      System.clearProperty("ghcjvm.codegen.tailBudget");
      System.clearProperty("ghcjvm.codegen.singleEntryThunk");
      System.clearProperty("ghcjvm.codegen.selectorThunk");
      System.clearProperty("ghcjvm.rts.selectorThunk");
      check("w22a-default-boundedDirectTail", ImmediateContAndTailLowering.boundedDirectTail(), "must default true");
      check("w22a-default-tailBudget", ImmediateContAndTailLowering.tailBudget() == 24,
          "got " + ImmediateContAndTailLowering.tailBudget());
      check("w22a-default-singleEntry", SingleEntryThunkLowering.enabled()
          && Thunk.isSingleEntryEnabled(), "must default true");
      check("w22a-default-selector", SelectorThunkLowering.enabled()
          && Thunk.isSelectorShorteningEnabled(), "must default true");
      check("w22a-budget-constants",
          ImmediateContAndTailLowering.TAIL_BUDGET_DEFAULT == 24
              && ImmediateContAndTailLowering.TAIL_BUDGET_MIN == 16
              && ImmediateContAndTailLowering.TAIL_BUDGET_MAX == 32
              && Capability.TAIL_BUDGET >= 16 && Capability.TAIL_BUDGET <= 32,
          "budget constants out of range");
      check("w22a-budget-agreement",
          Capability.TAIL_BUDGET == ImmediateContAndTailLowering.tailBudget(),
          "cap=" + Capability.TAIL_BUDGET + " compiler=" + ImmediateContAndTailLowering.tailBudget());
      System.setProperty("ghcjvm.codegen.tailBudget", "999");
      check("w22a-budget-clamp-high", ImmediateContAndTailLowering.tailBudget() == 32, "unclamped");
      System.setProperty("ghcjvm.codegen.tailBudget", "1");
      check("w22a-budget-clamp-low", ImmediateContAndTailLowering.tailBudget() == 16, "unclamped");
      System.setProperty("ghcjvm.codegen.tailBudget", "bogus");
      check("w22a-budget-unparsable", ImmediateContAndTailLowering.tailBudget() == 24, "must fall back");
      System.setProperty("ghcjvm.codegen.boundedDirectTail", "false");
      check("w22a-kill-boundedDirectTail", !ImmediateContAndTailLowering.boundedDirectTail(), "kill switch dead");
      System.setProperty("ghcjvm.codegen.singleEntryThunk", "false");
      check("w22a-kill-singleEntry", !SingleEntryThunkLowering.enabled()
          && !Thunk.isSingleEntryEnabled(), "kill switch dead");
      System.clearProperty("ghcjvm.codegen.singleEntryThunk");
      System.setProperty("ghcjvm.codegen.selectorThunk", "false");
      check("w22a-kill-selector-codegen", !SelectorThunkLowering.enabled()
          && !Thunk.isSelectorShorteningEnabled(), "codegen kill switch dead");
      System.clearProperty("ghcjvm.codegen.selectorThunk");
      System.setProperty("ghcjvm.rts.selectorThunk", "false");
      check("w22a-kill-selector-rts", !SelectorThunkLowering.enabled()
          && !Thunk.isSelectorShorteningEnabled(), "rts kill switch dead");
    } finally {
      restoreProp("ghcjvm.codegen.boundedDirectTail", bdt);
      restoreProp("ghcjvm.codegen.tailBudget", tb);
      restoreProp("ghcjvm.codegen.singleEntryThunk", se);
      restoreProp("ghcjvm.codegen.selectorThunk", stc);
      restoreProp("ghcjvm.rts.selectorThunk", str_);
    }
  }

  // ------------------------------------------------------------ tail-budget RTS

  private static Fiber scheduledFiber() {
    Scheduler s = new Scheduler(1);
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
    f.scheduler = s;
    f.capId = 0;
    return f;
  }

  private static void tailBudgetRts() {
    // Standalone fiber (no capability): every direct tail call bounces.
    Fiber lone = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
    check("w22a-tail-standalone-bounces", !lone.tryEnterBoundedTail(),
        "standalone fiber must bounce");
    // Scheduler-backed fiber: exactly TAIL_BUDGET grants, then bounce.
    Fiber f = scheduledFiber();
    Capability cap = f.scheduler.caps.get(0);
    int grants = 0;
    while (f.tryEnterBoundedTail()) {
      grants++;
      if (grants > Capability.TAIL_BUDGET + 8) {
        break;
      }
    }
    check("w22a-tail-budget-bounce", grants == Capability.TAIL_BUDGET,
        "expected " + Capability.TAIL_BUDGET + " grants, got " + grants);
    check("w22a-tail-budget-rearm", cap.tailBudget == 0, "budget must be exhausted, got " + cap.tailBudget);
    cap.tailBudget = Capability.TAIL_BUDGET;
    check("w22a-tail-budget-regrant", f.tryEnterBoundedTail(), "re-armed budget must grant");
    // Fuel exhaustion bounces even with budget left: one unit of fuel
    // grants once, then the next link bounces.
    f.fuel = 1;
    cap.tailBudget = Capability.TAIL_BUDGET;
    boolean oneGrant = f.tryEnterBoundedTail();
    check("w22a-tail-fuel-grant", oneGrant && f.fuel == 0, "fuel must be consumed");
    check("w22a-tail-fuel-zero-bounces", !f.tryEnterBoundedTail(), "zero fuel must bounce");
    // Async safety: a pending owner inbox refuses the grant (delivery
    // stays dispatcher-owned) instead of chaining past the post.
    Fiber g = scheduledFiber();
    Capability gc = g.scheduler.caps.get(0);
    gc.tailBudget = Capability.TAIL_BUDGET;
    g.scheduler.postToOwner(g, new MessageBlackHoleWake(g, new Object()));
    check("w22a-tail-async-bounces", !g.tryEnterBoundedTail(), "pending inbox must bounce");
    gc.drainInbox();
  }

  // ------------------------------------------------------------ single-entry RTS

  private static final class ConstBody extends Code {
    private final Object value;
    private final Info self;

    ConstBody(Object value, String name) {
      this.value = value;
      this.self = Info.thunk(this, 0, name);
    }

    Info entry() {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      f.r[0] = value;
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  private static void singleEntryRts() {
    withTogglesOn(() -> {
      Con payload = Con.of0(7);
      ConstBody body = new ConstBody(payload, "w22a-se-body");
      Thunk se = Thunk.singleEntryOf0(body.entry());
      check("w22a-se-shape", se instanceof Thunk.SingleEntry, "factory must return SingleEntry");
      Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
      long pushedBefore = f.framesPushed;
      f.r[0] = se;
      int st = se.enter(f);
      check("w22a-se-enter-continues", st == Abi.CONTINUE && f.next == body.entry(),
          "enter must jump straight to the body, got " + st);
      check("w22a-se-no-update-frame", f.framesPushed == pushedBefore,
          "enter must push no update frame");
      check("w22a-se-no-claim", se.stateAcquire() == Thunk.UNEVALUATED,
          "enter must install no blackhole, state=" + se.stateAcquire());
      // Environment loads through the single acquire: ref env rides r[0].
      ConstBody envBody = new ConstBody(payload, "w22a-se-env");
      Thunk seRef = Thunk.singleEntryOfRef1(envBody.entry(), payload);
      Fiber f2 = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
      f2.r[0] = seRef;
      check("w22a-se-env-enter", seRef.enter(f2) == Abi.CONTINUE && f2.r[0] == payload,
          "captured ref must load into r[0]");
      // No memoization: publish is env-release only, the cell stays UNEVALUATED.
      seRef.publish(payload);
      check("w22a-se-no-memo", seRef.stateAcquire() == Thunk.UNEVALUATED
          && seRef.payload() == null, "single-entry must never publish an indirection");
    });
  }

  // ------------------------------------------------------------ selector RTS

  private static Info pairInfo() {
    return Info.constructor("Pair", 1, new byte[] {Abi.REP_REF, Abi.REP_REF});
  }

  private static void selectorRts() {
    withTogglesOn(() -> {
      Con elem = Con.of0(42);
      Con pair = Con.make(pairInfo(), new long[0], new Object[] {Con.of0(1), elem});
      Info selInfo = Info.thunk(new ConstBody(elem, "w22a-sel-body"), 0, "w22a-sel");
      Thunk sel = Thunk.selector(selInfo, pair, 1);
      check("w22a-sel-shape", sel instanceof Thunk.Selector, "factory must return Selector");
      check("w22a-sel-eager", sel.stateAcquire() == Thunk.INDIRECTION,
          "evaluated target must publish at allocation, state=" + sel.stateAcquire());
      check("w22a-sel-field", sel.payload() == elem, "published payload must be the field");
      Thunk.Selector s = (Thunk.Selector) sel;
      check("w22a-sel-target-released", s.target() == null, "parent must be released after publish");
      check("w22a-sel-refs-release", s.refs().length == 0, "trace must not retain the parent");
      check("w22a-sel-peek", s.peekField() == elem, "peek must report the field");
      // Killed switch: the factory degrades to a plain updatable thunk.
      String saved = savedProp("ghcjvm.rts.selectorThunk");
      try {
        System.setProperty("ghcjvm.rts.selectorThunk", "false");
        System.setProperty("ghcjvm.codegen.selectorThunk", "false");
        Thunk legacy = Thunk.selector(selInfo, pair, 1);
        check("w22a-sel-killed-legacy", !(legacy instanceof Thunk.Selector)
            && legacy.stateAcquire() == Thunk.UNEVALUATED, "killed factory must stay lazy");
      } finally {
        restoreProp("ghcjvm.rts.selectorThunk", saved);
        System.setProperty("ghcjvm.codegen.selectorThunk", "true");
      }
      // Unevaluated target: no forcing, no frames, target retained.
      ConstBody lazyBody = new ConstBody(pair, "w22a-sel-lazy-target");
      Thunk target = Thunk.ofRef1(Info.thunk(lazyBody, 0, "w22a-sel-lazy-info"), Con.of0(0));
      Thunk lazy = Thunk.selector(selInfo, target, 1);
      check("w22a-sel-lazy-unevaluated", lazy.stateAcquire() == Thunk.UNEVALUATED,
          "unevaluated target must not publish");
      check("w22a-sel-lazy-target-live",
          lazy instanceof Thunk.Selector s2 && s2.target() == target,
          "unevaluated target must stay live");
      check("w22a-sel-lazy-peek-null",
          lazy instanceof Thunk.Selector s3 && s3.peekField() == null,
          "peek of lazy target must be null");
    });
  }

  private static void selectorW1R3() {
    withTogglesOn(() -> {
      Info w1r3Info = Info.constructor("W1R3t", 5,
          new byte[] {Abi.REP_INT, Abi.REP_REF, Abi.REP_REF, Abi.REP_REF});
      Con f0 = Con.of0(11);
      Con f1 = Con.of0(22);
      Con f2 = Con.of0(33);
      Con w1r3 = Con.make(w1r3Info, new long[] {9L}, new Object[] {f0, f1, f2});
      check("w22a-sel-w1r3-shape", w1r3.refCount() == 3, "W1R3 must carry 3 refs");
      Thunk sel = Thunk.selector(
          Info.thunk(new ConstBody(f2, "w22a-sel-w1r3-body"), 0, "w22a-sel-w1r3"), w1r3, 2);
      check("w22a-sel-w1r3-project",
          sel.stateAcquire() == Thunk.INDIRECTION && sel.payload() == f2,
          "W1R3 field 2 must project eagerly");
      Thunk mid = Thunk.selector(
          Info.thunk(new ConstBody(f0, "w22a-sel-w1r3-mid"), 0, "w22a-sel-w1r3-mid"), w1r3, 0);
      check("w22a-sel-w1r3-first",
          mid.stateAcquire() == Thunk.INDIRECTION && mid.payload() == f0,
          "W1R3 field 0 must project eagerly");
    });
  }

  private static final class EnterThunk extends Code {
    private final Thunk thunk;
    private final Info self;

    EnterThunk(Thunk thunk) {
      this.thunk = thunk;
      this.self = Info.block(this, 0, Abi.FUNCTION, "w22a-enter", 0, 0, 0, 0);
    }

    Info entry() {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      f.r[0] = thunk;
      return Abi.ENTER;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  private static void selectorEndToEnd() {
    withTogglesOn(() -> {
      Con elem = Con.of0(99);
      Con pair = Con.make(pairInfo(), new long[0], new Object[] {Con.of0(1), elem});
      ConstBody targetBody = new ConstBody(pair, "w22a-sel-e2e-target");
      Thunk target = Thunk.of(targetBody.entry(), new long[0], new Object[] {Con.of0(0)});
      Thunk sel = Thunk.selector(
          Info.thunk(new ConstBody(elem, "w22a-sel-e2e-body"), 0, "w22a-sel-e2e"), target, 1);
      check("w22a-sel-e2e-lazy", sel.stateAcquire() == Thunk.UNEVALUATED,
          "unevaluated target must stay lazy");
      Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
      f.pushInfo(Stop.frame(1, 0));
      EnterThunk boot = new EnterThunk(sel);
      f.next = boot.entry();
      int status = Dispatcher.run(f);
      check("w22a-sel-e2e-done", status == Abi.DONE, "dispatcher must finish DONE, got " + status);
      check("w22a-sel-e2e-field", f.r[0] == elem, "dispatcher must deliver the projected field");
      check("w22a-sel-e2e-published", sel.stateAcquire() == Thunk.INDIRECTION
          && sel.payload() == elem, "selector must publish the field");
      check("w22a-sel-e2e-parent-released",
          sel instanceof Thunk.Selector s && s.target() == null,
          "parent tuple must be released after evaluation");
    });
  }

  private static void selectorShortenedEndToEnd() {
    withTogglesOn(() -> {
      // Projected field is itself lazy: the selector shortens to a
      // ShortenedField (parent released, WHNF preserved) and the forward
      // frame drives the field to completion without ever publishing a
      // raw thunk.
      Con elem = Con.of0(77);
      ConstBody fieldBody = new ConstBody(elem, "w22a-sel-short-field");
      Thunk fieldThunk = Thunk.ofRef1(Info.thunk(fieldBody, 0, "w22a-sel-short-finfo"), Con.of0(0));
      Con pair = Con.make(pairInfo(), new long[0], new Object[] {Con.of0(2), fieldThunk});
      Thunk sel = Thunk.selector(
          Info.thunk(new ConstBody(elem, "w22a-sel-short-body"), 0, "w22a-sel-short"), pair, 1);
      check("w22a-sel-short-wraps",
          sel instanceof Thunk.Selector s && s.target() == fieldThunk
              && s.stateAcquire() == Thunk.UNEVALUATED,
          "lazy field must shorten (parent released, still unevaluated)");
      Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
      f.pushInfo(Stop.frame(1, 0));
      EnterThunk boot = new EnterThunk(sel);
      f.next = boot.entry();
      int status = Dispatcher.run(f);
      check("w22a-sel-short-done", status == Abi.DONE, "dispatcher must finish DONE, got " + status);
      check("w22a-sel-short-value", f.r[0] == elem, "forward frame must deliver the field value");
      check("w22a-sel-short-published", sel.stateAcquire() == Thunk.INDIRECTION
          && sel.payload() == elem, "selector must publish the settled field");
    });
  }

  private static void selectorLitmus() {
    withTogglesOn(() -> {
      Con elem = Con.of0(5);
      Con pair = Con.make(pairInfo(), new long[0], new Object[] {Con.of0(6), elem});
      Info selInfo = Info.thunk(new ConstBody(elem, "w22a-sel-lit-body"), 0, "w22a-sel-lit");
      int threads = 8;
      int rounds = 200;
      try {
        for (int round = 0; round < 3; round++) {
          ConstBody targetBody = new ConstBody(pair, "w22a-sel-lit-target-" + round);
          Thunk target = Thunk.of(targetBody.entry(), new long[0], new Object[] {Con.of0(0)});
          Thunk sel = Thunk.selector(selInfo, target, 1);
          CountDownLatch start = new CountDownLatch(1);
          CountDownLatch done = new CountDownLatch(threads);
          AtomicReference<String> fault = new AtomicReference<>();
          for (int t = 0; t < threads; t++) {
            final int slot = t;
            Thread th = new Thread(() -> {
              try {
                start.await(10, TimeUnit.SECONDS);
                for (int i = 0; i < rounds; i++) {
                  if ((slot & 1) == 0) {
                    if (sel instanceof Thunk.Selector s) {
                      s.tryShorten();
                    }
                  } else {
                    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
                    f.r[0] = sel;
                    try {
                      sel.enter(f);
                    } catch (RuntimeException ex) {
                      fault.compareAndSet(null, ex.toString());
                    }
                  }
                }
              } catch (InterruptedException ie) {
                Thread.currentThread().interrupt();
              } finally {
                done.countDown();
              }
            });
            th.setDaemon(true);
            th.start();
          }
          start.countDown();
          boolean finished = done.await(120, TimeUnit.SECONDS);
          check("w22a-sel-lit-" + round + "-finished", finished, "race must terminate");
          check("w22a-sel-lit-" + round + "-no-fault", fault.get() == null,
              "race must not fault: " + fault.get());
          Object settled = sel.stateAcquire() == Thunk.INDIRECTION ? sel.payload() : null;
          check("w22a-sel-lit-" + round + "-converges",
              settled == elem || sel.stateAcquire() == Thunk.UNEVALUATED,
              "must converge on the field or stay lazy, state=" + sel.stateAcquire());
        }
      } catch (InterruptedException ie) {
        Thread.currentThread().interrupt();
        check("w22a-sel-lit-interrupted", false, "interrupted");
      }
    });
  }

  private static void bigNatWarmup() {
    int rc = AotWarmupMain.trainBigNatOps(3000);
    check("w22a-bignat-warmup", rc == 1, "warmup turn must return 1");
    boolean refused = false;
    try {
      AotWarmupMain.trainBigNatOps(0);
    } catch (IllegalArgumentException expected) {
      refused = true;
    }
    check("w22a-bignat-warmup-refuses", refused, "non-positive rounds must refuse");
  }

  // ------------------------------------------------------------ refresh script

  private static String python() {
    String[] cands = {"python3", "python"};
    for (String c : cands) {
      try {
        Process p = new ProcessBuilder(c, "--version").start();
        if (p.waitFor() == 0) {
          return c;
        }
      } catch (Exception ignored) {
      }
    }
    return null;
  }

  private static String runPython(List<String> argv, Path workdir) throws Exception {
    ProcessBuilder pb = new ProcessBuilder(argv);
    pb.directory(workdir.toFile());
    pb.redirectErrorStream(true);
    Process p = pb.start();
    ByteArrayOutputStream out = new ByteArrayOutputStream();
    p.getInputStream().transferTo(out);
    int rc = p.waitFor();
    if (rc != 0) {
      throw new IllegalStateException("rc=" + rc + ": " + out.toString(StandardCharsets.UTF_8));
    }
    return out.toString(StandardCharsets.UTF_8);
  }

  private static void refreshScript() {
    String py = python();
    check("w22a-script-python", py != null, "need python3 for script probes");
    if (py == null) {
      return;
    }
    Path root = Path.of("").toAbsolutePath();
    try {
      String help = runPython(List.of(py, "scripts/refresh_boot_archive.py", "--help"), root);
      check("w22a-script-reexport-flag", help.contains("--reexport-docs"),
          "--help must surface --reexport-docs");
      check("w22a-script-cotune-flag", help.contains("--frontend-cotune"),
          "--help must surface --frontend-cotune");
    } catch (Exception ex) {
      check("w22a-script-help", false, ex.toString());
    }
    String probe = String.join("\n",
        "import importlib.util, json, sys, tempfile, pathlib",
        "spec = importlib.util.spec_from_file_location(",
        "    'rba', 'scripts/refresh_boot_archive.py')",
        "m = importlib.util.module_from_spec(spec); spec.loader.exec_module(m)",
        "assert m.frontend_flags(False) == ['-O1'], m.frontend_flags(False)",
        "assert m.frontend_flags(True) == ['-O1', '-fdicts-strict', '-fspec-constr',",
        "    '-flate-dmd-anal'], m.frontend_flags(True)",
        "assert list(m.FRONTEND_FLAGS) == ['-O1', '-fdicts-strict', '-fspec-constr',",
        "    '-flate-dmd-anal']",
        "assert m.profile_entries({'a': '1'}, None) == [('a', '1')]",
        "assert m.profile_entries({'a': '1'}, ['-O1', '-Fx']) == [",
        "    ('a', '1'), ('frontend_flags', '-O1 -Fx')]",
        "assert m.profile_entries({'a': '1', 'frontend_flags': 'old'}, ['-O1']) == [",
        "    ('a', '1'), ('frontend_flags', '-O1')]",
        "tmp = pathlib.Path(tempfile.mkdtemp())",
        "lib = tmp / 'libraries' / 'base' / 'GHC'",
        "lib.mkdir(parents=True)",
        "src = lib / 'Test.hs'",
        "src.write_text('module GHC.Test where')",
        "doc = tmp / 'GHC.Test.jstg.json'",
        "doc.write_text('{}')",
        "got, srcdir = m.resolve_doc_source(tmp, doc)",
        "assert got == src and srcdir == tmp / 'libraries' / 'base', (got, srcdir)",
        "try:",
        "    m.resolve_ghc_exe('/nonexistent-ghc-xyz')",
        "    raise SystemExit('expected refusal')",
        "except SystemExit as e:",
        "    assert 'not executable' in str(e), str(e)",
        "saved = __import__('os').environ.pop('PINNED_GHC', None)",
        "try:",
        "    m.resolve_ghc_exe(None)",
        "    raise SystemExit('expected refusal')",
        "except SystemExit as e:",
        "    assert 'PINNED_GHC' in str(e), str(e)",
        "finally:",
        "    __import__('os').environ['PINNED_GHC'] = saved or ''",
        "print('w22a-script-probe ok')");
    try {
      String out = runPython(List.of(py, "-c", probe), root);
      check("w22a-script-probe", out.contains("w22a-script-probe ok"), "probe output: " + out);
    } catch (Exception ex) {
      check("w22a-script-probe", false, ex.toString());
    }
    // Loud refusal without a pinned frontend (missing .build inputs also
    // refuse; either way the operator gets an actionable message).
    try {
      Path tmp = Files.createTempDirectory("w22a-rba-");
      ProcessBuilder pb = new ProcessBuilder(
          py, "scripts/refresh_boot_archive.py", "--root", tmp.toString(),
          "--reexport-docs", "--frontend-cotune");
      pb.directory(root.toFile());
      pb.redirectErrorStream(true);
      Process p = pb.start();
      ByteArrayOutputStream out = new ByteArrayOutputStream();
      p.getInputStream().transferTo(out);
      int rc = p.waitFor();
      String text = out.toString(StandardCharsets.UTF_8);
      check("w22a-script-reexport-refuses", rc != 0 && text.contains("refresh_boot_archive:"),
          "must refuse loudly without inputs, rc=" + rc + " out=" + text);
    } catch (Exception ex) {
      check("w22a-script-reexport-refuses", false, ex.toString());
    }
  }
}
