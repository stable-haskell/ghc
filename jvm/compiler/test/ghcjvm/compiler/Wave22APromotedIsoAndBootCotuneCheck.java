// SPDX-License-Identifier: Apache-2.0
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
import ghcjvm.compiler.Jstg.TickE;
import ghcjvm.compiler.Jstg.VarArg;
import java.lang.classfile.ClassFile;
import java.lang.classfile.ClassModel;
import java.lang.classfile.CodeElement;
import java.lang.classfile.MethodModel;
import java.lang.classfile.instruction.InvokeInstruction;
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
import ghcjvm.rts.Json;
import ghcjvm.rts.Linker;
import ghcjvm.rts.Loader;
import java.io.ByteArrayOutputStream;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Optional;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicReference;

/**
 * Wave 22A promotion check, extended by Wave 22C Part 2 (forensic-audit
 * cleanup and {@code ISO-02b} salvage): the ISO A/B winners, committed on
 * (Wave 22A/22C graduates, no kill switches), the Leyden {@code
 * BigNatOps} warmup turn, and the boot-archive {@code --frontend-cotune}
 * recording.
 *
 * <ul>
 *   <li>{@code boundedDirectTail} (committed on, {@code tailBudget} 24):
 *       compiler/runtime budget agreement, grant exhaustion (bounce),
 *       standalone-fiber refusal, and inbox-pending (async) refusal; Wave
 *       22C refinements: self-tail exclusion, grant-free leaf-tail links,
 *       and a shared outlined slow-lane spill ({@code ISO-02a}).</li>
 *   <li>{@code immediateReturnCont} (committed on): tiny
 *       single-alternative scalar/unbox continuations inline after an
 *       immediate {@code RETURN}; recursive multi-call shapes keep the
 *       exact legacy path with zero bytecode blowup ({@code ISO-02b}).
 *       </li>
 *   <li>{@code singleEntryThunk} ({@code -Dghcjvm.codegen.singleEntryThunk},
 *       default true): eligibility matrix over synthetic JSTG (now with
 *       at-most-once-per-path diamonds, word-capturing and wide shapes,
 *       and the narrowed {@code control0#}/{@code prompt#} veto) plus the
 *       RTS {@code SingleEntry} contract (no update frame, no claim, no
 *       memoization, single-acquire environment load, env dropped on
 *       enter) ({@code ISO-03a}).</li>
 *   <li>{@code selectorThunk} ({@code -Dghcjvm.codegen.selectorThunk} /
 *       {@code -Dghcjvm.rts.selectorThunk}, default true): detection
 *       matrix (including {@code W1R3}/{@code W1R4} field projection),
 *       in-place shortening on settled WHNF only, parent release ({@code
 *       WeakCheck} structural analogue), lazy fields driven under a
 *       normal update frame with no wrapper, no emitted selector bodies,
 *       and a concurrent enter/shorten race ({@code LitmusCheck} L1-L6
 *       analogue: no fault, single-value convergence) ({@code ISO-03b}).
 *       </li>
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
    immediateReturnGate();
    immediateReturnBytecode();
    boundedTailBytecode();
    singleEntryWidening();
    singleEntryRts();
    selectorRts();
    selectorW1R3();
    selectorEndToEnd();
    selectorShortenedEndToEnd();
    selectorDeletionProbes();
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
      // Use captured into a nested LetE ConRhs cell (NoFib hartel/ansi/prolog/mate repro).
      Bind cellBind = new Bind(refBinder("cell"),
          new ConRhs("current", lid("MkPair"), List.of(new VarArg(lid("c"))), List.of()));
      Expr nestedConRhsUse = new LetE(false, false, List.of(cellBind),
          new App(lid("cell"), List.of()));
      check("w22a-se-nested-conrhs-escape-refused",
          !SingleEntryThunkLowering.isEligible(
              new LetE(false, false, List.of(inCon), nestedConRhsUse), inCon),
          "nested ConRhs capture must refuse");
      check("w22a-se-sibling-conrhs-escape-refused",
          !SingleEntryThunkLowering.isEligible(
              new LetE(false, false, List.of(inCon, cellBind), forcingUse("cell")), inCon),
          "sibling ConRhs capture must refuse");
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
      // Wave 22C (ISO-03a): diamond with one forcing use per mutually
      // exclusive arm is at-most-once per control-flow path: eligible.
      Bind dia = new Bind(refBinder("q"),
          thunkClosure("single-entry", new LitE(new Lit("number", "Int", "10", null, null, null, null, null))));
      Alt diaA = new Alt("data", lid("A"), null, List.of(), forcingUse("q"));
      Alt diaB = new Alt("data", lid("B"), null, List.of(), forcingUse("q"));
      Expr diaBody = new CaseE(new App(lid("c"), List.of()), null,
          new AltType("alg", 1, null, Rep.LIFTED), List.of(diaA, diaB));
      check("w22c-se-diamond-eligible",
          SingleEntryThunkLowering.isEligible(new LetE(false, false, List.of(dia), diaBody), dia),
          "one forcing use per exclusive arm must be eligible");
      // Same diamond, but one arm captures instead of forcing: refuse.
      Alt capB = new Alt("data", lid("B"), null, List.of(),
          new ConE(lid("Mk"), List.of(new VarArg(lid("q"))), List.of(List.of(Rep.LIFTED))));
      Expr capBody = new CaseE(new App(lid("c"), List.of()), null,
          new AltType("alg", 1, null, Rep.LIFTED), List.of(diaA, capB));
      check("w22c-se-diamond-capture-refused",
          !SingleEntryThunkLowering.isEligible(new LetE(false, false, List.of(dia), capBody), dia),
          "capturing arm must refuse");
      // Wave 22C (ISO-03a): cloneArray# allocates but never captures a
      // continuation, so it must NOT veto; prompt# captures and must.
      Bind clone = new Bind(refBinder("kc"),
          thunkClosure("single-entry", new LitE(new Lit("number", "Int", "11", null, null, null, null, null))));
      Expr cloneUse = new LetE(false, false, List.of(),
          new OpE(new Op("primop", "cloneArray#", null, null, null, null, null),
              List.of(), List.of(), null));
      check("w22c-se-cloneArray-admitted",
          SingleEntryThunkLowering.isEligible(new LetE(false, false, List.of(clone), cloneUse), clone),
          "cloneArray# must not veto");
      Bind prompt = new Bind(refBinder("kp"),
          thunkClosure("single-entry", new LitE(new Lit("number", "Int", "12", null, null, null, null, null))));
      Expr promptUse = new LetE(false, false, List.of(),
          new OpE(new Op("primop", "prompt#", null, null, null, null, null),
              List.of(), List.of(), null));
      check("w22c-se-prompt-refused",
          !SingleEntryThunkLowering.isEligible(new LetE(false, false, List.of(prompt), promptUse), prompt),
          "prompt# must veto");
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
    String tb = savedProp("ghcjvm.codegen.tailBudget");
    String se = savedProp("ghcjvm.codegen.singleEntryThunk");
    String stc = savedProp("ghcjvm.codegen.selectorThunk");
    String str_ = savedProp("ghcjvm.rts.selectorThunk");
    try {
      System.clearProperty("ghcjvm.codegen.tailBudget");
      System.clearProperty("ghcjvm.codegen.singleEntryThunk");
      System.clearProperty("ghcjvm.codegen.selectorThunk");
      System.clearProperty("ghcjvm.rts.selectorThunk");
      check("w22a-committed-immediateReturnCont", ImmediateContAndTailLowering.immediateReturnCont(),
          "must be true");
      check("w22a-committed-boundedDirectTail", ImmediateContAndTailLowering.boundedDirectTail(), "must be true");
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
      // Wave 22C (ISO-03a): entering drops the captured environment
      // before the body runs (INV-HEAP-002); the registers keep the values.
      check("w22c-se-env-cleared", seRef.refCount() == 0 && seRef.refs().length == 0
          && f2.r[0] == payload, "enter must drop captured refs before the body runs");
      // No memoization: publish is env-release only, the cell stays UNEVALUATED.
      seRef.publish(payload);
      check("w22a-se-no-memo", seRef.stateAcquire() == Thunk.UNEVALUATED
          && seRef.payload() == null, "single-entry must never publish an indirection");
      // Wave 22C (ISO-03a): the general factory serves word-capturing and
      // wide shapes; enter loads both lanes then drops the environment.
      Thunk seWide = Thunk.singleEntry(envBody.entry(), new long[] {7L}, new Object[] {payload});
      check("w22c-se-wide-shape", seWide instanceof Thunk.SingleEntry,
          "general factory must return SingleEntry");
      Fiber f3 = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
      f3.r[0] = seWide;
      check("w22c-se-wide-enter", seWide.enter(f3) == Abi.CONTINUE
          && f3.w[0] == 7L && f3.r[0] == payload,
          "captured word+ref must load into registers");
      check("w22c-se-wide-cleared", seWide.refCount() == 0 && seWide.refs().length == 0
          && seWide.words().length == 0, "wide enter must drop the whole environment");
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
      // Wave 22C (ISO-03b): a projected field that is itself lazy keeps
      // the parent (no wrapper, no raw-thunk publish); entering drives the
      // field under the normal update frame and publishes the settled
      // value, releasing the parent then (INV-HEAP-002).
      Con elem = Con.of0(77);
      ConstBody fieldBody = new ConstBody(elem, "w22a-sel-short-field");
      Thunk fieldThunk = Thunk.ofRef1(Info.thunk(fieldBody, 0, "w22a-sel-short-finfo"), Con.of0(0));
      Con pair = Con.make(pairInfo(), new long[0], new Object[] {Con.of0(2), fieldThunk});
      Thunk sel = Thunk.selector(
          Info.thunk(new ConstBody(elem, "w22a-sel-short-body"), 0, "w22a-sel-short"), pair, 1);
      check("w22a-sel-short-keeps-parent",
          sel instanceof Thunk.Selector s && s.target() == pair
              && s.stateAcquire() == Thunk.UNEVALUATED,
          "lazy field must keep the parent (still unevaluated)");
      check("w22a-sel-short-peek-null",
          sel instanceof Thunk.Selector s2 && s2.peekField() == null,
          "peek of a lazy field must be null");
      Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
      f.pushInfo(Stop.frame(1, 0));
      EnterThunk boot = new EnterThunk(sel);
      f.next = boot.entry();
      int status = Dispatcher.run(f);
      check("w22a-sel-short-done", status == Abi.DONE, "dispatcher must finish DONE, got " + status);
      check("w22a-sel-short-value", f.r[0] == elem, "update frame must deliver the field value");
      check("w22a-sel-short-published", sel.stateAcquire() == Thunk.INDIRECTION
          && sel.payload() == elem, "selector must publish the settled field");
      check("w22a-sel-short-parent-released",
          sel instanceof Thunk.Selector s3 && s3.target() == null
              && s3.refs().length == 0,
          "parent tuple must be released at publish");
    });
  }

  /**
   * Wave 22C (ISO-03b): the heap wrapper, the two-phase forward frame, and
   * the per-object trace hook are gone (probes fail loudly when the
   * deletion regresses).
   */
  private static void selectorDeletionProbes() {
    withTogglesOn(() -> {
      boolean noWrapper;
      try {
        Class.forName("ghcjvm.rts.Thunk$ShortenedField");
        noWrapper = false;
      } catch (ClassNotFoundException expected) {
        noWrapper = true;
      }
      check("w22c-sel-no-shortened-field", noWrapper, "ShortenedField must be deleted");
      boolean noForward;
      try {
        Thunk.SelectorFrame.class.getMethod("forwardFrame");
        noForward = false;
      } catch (NoSuchMethodException expected) {
        noForward = true;
      }
      check("w22c-sel-no-forward-frame", noForward, "FORWARD_FRAME must be deleted");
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
                    // Wave 22C (ISO-03b): settled-only in-place shortening;
                    // last writer wins on the same field value (L6).
                    if (sel instanceof Thunk.Selector s) {
                      s.tryShorten();
                    }
                  } else {
                    // Enter paths racing the shorten above (frame push for
                    // a lazy target, update push for a lazy field, or the
                    // published indirection). Entering never claims or
                    // parks (the selector itself takes no blackhole), so
                    // no thread can block here; any fault is a real race.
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

  // ------------------------------------------------------------ bytecode harness
  // (Wave 22C ISO-02a/02b/03a/03b: synthetic-module bytecode assertions;
  // idioms mirror the ISO-02 experiment's proven scanners.)

  private static Ident gid(String unit, String module, String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("module", module);
    m.put("name", name);
    m.put("ns", "v");
    m.put("unit", unit);
    return new Ident(Json.render(m), "binding", unit, module, "v", name, null, -1);
  }

  private static Binder topBinder(Ident id, List<Rep> reps) {
    return new Binder(id, reps, true);
  }

  private static Binder localBinder(Ident id, List<Rep> reps) {
    return new Binder(id, reps, false);
  }

  private static Lit intLit(String value) {
    return new Lit("number", "int", value, null, null, null, null, null);
  }

  private static Op primop(String name) {
    return new Op("primop", name, null, null, null, null, null);
  }

  private static final List<Rep> INTS = List.of(Rep.INT);
  private static final List<Rep> LIFTEDS = List.of(Rep.LIFTED);

  private static Bind fun(Ident id, List<Binder> formals, List<Rep> typeReps, Expr body) {
    return new Bind(topBinder(id, typeReps),
        new Closure("reentrant", "none", List.of(), formals, body, typeReps, false));
  }

  private static Doc docOf(String module, List<Bind> binds, boolean rec, Map<String, Constructor> ctors) {
    return new Doc("u", module, List.of(), List.of(new BindGroup(rec, binds)), ctors,
        Map.of(), Map.of(), new Interface("aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", Map.of()));
  }

  private static Doc docOf(String module, List<Bind> binds, boolean rec) {
    return docOf(module, binds, rec, Map.of());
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
            throw new IllegalStateException("refused " + b.binder().id() + ": " + v.refusal());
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
      check("w22c: " + what + " passes Loader.check", true, "");
    } catch (Loader.Rejected rej) {
      check("w22c: " + what + " passes Loader.check", false, String.valueOf(rej));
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

  /** Per-method call-shape summary for the $direct bodies. */
  private record Invokes(boolean directEntry, boolean plainB, boolean popFrame,
      boolean tryEnterBoundedTail, boolean singleEntryFactory, boolean selectorFactory) {}

  private static Invokes scanMethod(ClassModel cm, MethodModel m, String internalClass) {
    boolean directEntry = false;
    boolean plainB = false;
    boolean popFrame = false;
    boolean boundedTail = false;
    boolean singleEntryFactory = false;
    boolean selectorFactory = false;
    if (m.code().isEmpty()) {
      return new Invokes(false, false, false, false, false, false);
    }
    for (CodeElement el : m.code().get().elementList()) {
      if (el instanceof InvokeInstruction inv) {
        String owner = inv.method().owner().asInternalName();
        String name = inv.method().name().stringValue();
        if (owner.equals(internalClass) && name.contains("$direct")
            && m.methodName().stringValue().matches("b[0-9]+\\$direct")) {
          directEntry = true;
        }
        if (owner.equals(internalClass) && name.matches("b[0-9]+")) {
          plainB = true;
        }
        if (owner.equals("ghcjvm/rts/Thunk") && name.equals("singleEntry")) {
          singleEntryFactory = true;
        }
        if (owner.equals("ghcjvm/rts/Thunk") && name.equals("selector")) {
          selectorFactory = true;
        }
        if (owner.equals("ghcjvm/rts/Fiber") && name.equals("popFrame")) {
          popFrame = true;
        }
        if (owner.equals("ghcjvm/rts/Fiber") && name.equals("tryEnterBoundedTail")) {
          boundedTail = true;
        }
      }
    }
    return new Invokes(directEntry, plainB, popFrame, boundedTail, singleEntryFactory,
        selectorFactory);
  }

  /** Whether any {@code b<N>$direct} body in the class matches the predicate. */
  private static boolean anyDirectBodyHas(byte[] bytes, String internalClass,
      java.util.function.Predicate<Invokes> p) throws Exception {
    ClassModel cm = ClassFile.of().parse(bytes);
    for (MethodModel m : cm.methods()) {
      if (!m.methodName().stringValue().matches("b[0-9]+\\$direct")) {
        continue;
      }
      if (p.test(scanMethod(cm, m, internalClass))) {
        return true;
      }
    }
    return false;
  }

  /** Whether any method in the class is named with the given prefix. */
  private static boolean anyMethodNamedPrefix(byte[] bytes, String prefix) throws Exception {
    for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
      if (m.methodName().stringValue().startsWith(prefix)) {
        return true;
      }
    }
    return false;
  }

  /** How many methods invoke {@code owner.name}. */
  private static int countInvokes(byte[] bytes, String owner, String name) throws Exception {
    int n = 0;
    for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
      if (m.code().isEmpty()) {
        continue;
      }
      for (CodeElement el : m.code().get().elementList()) {
        if (el instanceof InvokeInstruction inv
            && inv.method().owner().asInternalName().equals(owner)
            && inv.method().name().stringValue().equals(name)) {
          n++;
        }
      }
    }
    return n;
  }

  /** Whether any method in the class invokes {@code owner.name}. */
  private static boolean anyMethodInvokes(byte[] bytes, String owner, String name) throws Exception {
    ClassModel cm = ClassFile.of().parse(bytes);
    for (MethodModel m : cm.methods()) {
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

  private static int countMethods(byte[] bytes) throws Exception {
    return ClassFile.of().parse(bytes).methods().size();
  }

  // ------------------------------------------------------------ ISO-02b gate

  private static CaseE singleAltCase(Expr rhs) {
    return new CaseE(new App(lid("k"), List.of()), null,
        new AltType("alg", 1, null, Rep.LIFTED),
        List.of(new Alt("default", null, null, List.of(), rhs)));
  }

  private static void immediateReturnGate() {
    withTogglesOn(() -> {
      check("w22c-irc-max-nodes", ImmediateContAndTailLowering.IMMEDIATE_RETURN_MAX_NODES == 8,
          "gate budget must be 8");
      // Canonical tiny scalar continuation: single alternative, word
      // result, small tree.
      Expr smallRhs = new OpE(primop("+#"),
          List.of(new VarArg(lid("r")), new LitArg(intLit("1"))), INTS, null);
      check("w22c-irc-admits-small-scalar",
          ImmediateContAndTailLowering.immediateReturnEligible(singleAltCase(smallRhs), true, INTS),
          "tiny single-alt scalar continuation must be eligible");
      // Multi-alternative refuses.
      CaseE twoAlts = new CaseE(new App(lid("k"), List.of()), null,
          new AltType("alg", 1, null, Rep.LIFTED),
          List.of(new Alt("a", null, null, List.of(), smallRhs),
              new Alt("b", null, null, List.of(), smallRhs)));
      check("w22c-irc-refuses-multi-alt",
          !ImmediateContAndTailLowering.immediateReturnEligible(twoAlts, true, INTS),
          "multi-alternative continuation must refuse");
      // Lifted result refuses (not scalar/unbox).
      check("w22c-irc-refuses-ref-result",
          !ImmediateContAndTailLowering.immediateReturnEligible(singleAltCase(smallRhs), true, LIFTEDS),
          "lifted result must refuse");
      // Non-tail outer refuses (the gate only measures the case tree).
      check("w22c-irc-refuses-non-tail-outer",
          !ImmediateContAndTailLowering.immediateReturnEligible(singleAltCase(smallRhs), false, INTS),
          "non-tail outer must refuse");
      // Oversized tree refuses: case+scrut+alt+con+5 fields is 9 nodes.
      List<Arg> many = new ArrayList<>();
      List<List<Rep>> manyReps = new ArrayList<>();
      for (int i = 0; i < 5; i++) {
        many.add(new VarArg(lid("f" + i)));
        manyReps.add(INTS);
      }
      Expr bigRhs = new ConE(lid("Mk"), many, manyReps);
      check("w22c-irc-refuses-big-tree",
          !ImmediateContAndTailLowering.immediateReturnEligible(singleAltCase(bigRhs), true, INTS),
          "9-node continuation must refuse");
      // Boundary: case+scrut+alt+con+4 fields is exactly 8 nodes.
      List<Arg> six = new ArrayList<>();
      List<List<Rep>> sixReps = new ArrayList<>();
      for (int i = 0; i < 4; i++) {
        six.add(new VarArg(lid("f" + i)));
        sixReps.add(INTS);
      }
      Expr okRhs = new ConE(lid("Mk"), six, sixReps);
      check("w22c-irc-admits-boundary",
          ImmediateContAndTailLowering.immediateReturnEligible(
              new CaseE(new App(lid("k"), List.of()), null,
                  new AltType("alg", 1, null, Rep.LIFTED),
                  List.of(new Alt("default", null, null, List.of(), okRhs))),
              true, INTS),
          "8-node continuation must be eligible");
    });
  }

  // ------------------------------------------------------------ ISO-02b bytecode

  private static Expr primDec(Ident n, Ident m, Expr cont) {
    return new CaseE(
        new OpE(primop("-#"), List.of(new VarArg(n), new LitArg(intLit("1"))), INTS, null),
        localBinder(m, INTS),
        new AltType("prim", 0, null, Rep.INT),
        List.of(new Alt("default", null, null, List.of(), cont)));
  }

  /**
   * {@code tak} (mirrors the ISO-02 experiment's fixture): three nested
   * non-tail calls with multi-node continuations. The strict gate must
   * refuse every site (zero {@code popFrame}, no size growth).
   */
  private static Doc takDoc() {
    Ident tak = gid("u", "NonTail", "tak");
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
    return docOf("NonTail",
        List.of(fun(tak,
            List.of(localBinder(x, INTS), localBinder(y, INTS), localBinder(z, INTS)),
            INTS, body)),
        true);
  }

  /**
   * Tiny scalar loop: {@code main(n, y) = case idw(n) of { r -> r +# y }}
   * with {@code idw} case-shaped (non-pure, so the caller routes through
   * {@code directCall}). The continuation is a single-alternative scalar
   * case of 7 nodes, so the gate admits and the {@code $direct} fast path
   * pops the frame inline.
   */
  private static Doc scalarLoopDoc() {
    Ident main = gid("u", "M", "main");
    Ident idw = gid("u", "M", "idw");
    Ident oneMore = gid("u", "M", "oneMore");
    Ident n = lid("n");
    Ident y = lid("y");
    Ident r = lid("r");
    Ident x = lid("x");
    Ident q = lid("q");
    Ident z = lid("z");
    Expr oneMoreBody = new CaseE(
        new OpE(primop("+#"), List.of(new VarArg(z), new LitArg(intLit("1"))), INTS, null),
        localBinder(q, INTS),
        new AltType("prim", 0, null, Rep.INT),
        List.of(new Alt("default", null, null, List.of(), new App(q, List.of()))));
    Expr idwBody = new CaseE(
        new App(oneMore, List.of(new VarArg(x))),
        localBinder(q, INTS),
        new AltType("prim", 0, null, Rep.INT),
        List.of(new Alt("default", null, null, List.of(), new App(q, List.of()))));
    Expr mainBody = new CaseE(
        new App(idw, List.of(new VarArg(n))),
        localBinder(r, INTS),
        new AltType("prim", 0, null, Rep.INT),
        List.of(new Alt("default", null, null, List.of(),
            new OpE(primop("+#"), List.of(new VarArg(r), new VarArg(y)), INTS, null))));
    return docOf("M",
        List.of(
            fun(main, List.of(localBinder(n, INTS), localBinder(y, INTS)), INTS, mainBody),
            fun(idw, List.of(localBinder(x, INTS)), INTS, idwBody),
            fun(oneMore, List.of(localBinder(z, INTS)), INTS, oneMoreBody)),
        true);
  }

  private static void immediateReturnBytecode() {
    withTogglesOn(() -> {
      try {
        Compiled tak = compileSingle(takDoc());
        checkLoader(tak, "tak");
        String internal = tak.cg().className;
        check("w22c-irc-tak-has-direct",
            anyDirectBodyHas(tak.bytes(), internal, i -> true),
            "tak must have $direct bodies (else the pins below are vacuous)");
        check("w22c-irc-tak-no-popframe",
            !anyDirectBodyHas(tak.bytes(), internal, i -> i.popFrame()),
            "tak must keep the legacy path (zero blowup)");
        // W24 $jvmDirect speculation (production default) wraps each nested
        // non-tail call in a guard plus a $jvmDirect twin: the $direct body
        // legitimately exceeds the pre-speculation FreqInlineSize budget.
        // Pin the evolved shape structurally (one guard per nested site, the
        // twin present) and prove it runs exactly (tak(18,12,6) == 18,
        // reference-interpreter oracle); the absolute legacy bound moves to
        // the speculation-off compile below, where the gate must add zero
        // bytes.
        check("w22c-irc-tak-jvmdirect-twin",
            anyMethodNamedPrefix(tak.bytes(), "b0$jvmDirect"),
            "speculation twin must exist");
        int guards = countInvokes(tak.bytes(), "ghcjvm/rts/JvmDirectSupport", "shouldEnter");
        check("w22c-irc-tak-speculation-guards", guards >= 3,
            "one speculation guard per nested call site, got " + guards);
        try {
          Info takEntry = linkSingle(tak, "NonTail", "tak", 3,
              List.of("int", "int", "int"), List.of("int"));
          Scheduler sched = new Scheduler(1);
          Fiber f = sched.newFiber(0);
          if (!f.reserve(3, 1)) {
            throw new IllegalStateException("reserve failed: " + f.faultMessage());
          }
          f.pushInfo(Stop.frame(1, 0));
          f.w[0] = 18L;
          f.w[1] = 12L;
          f.w[2] = 6L;
          f.next = takEntry;
          int status = Dispatcher.run(f);
          while (status == Abi.YIELD) {
            status = Dispatcher.run(f);
          }
          check("w22c-irc-tak-runs",
              status == Abi.DONE && f.w[0] == 18L,
              "tak(18,12,6) must be 18, got status=" + status + " w0=" + f.w[0]
                  + " fault=" + f.faultMessage());
        } catch (Throwable t) {
          check("w22c-irc-tak-runs", false, String.valueOf(t));
        }
      } catch (Throwable t) {
        check("w22c-irc-tak-compiles", false, String.valueOf(t));
      }
      // Legacy shape, speculation off: the immediate-return gate must add
      // zero bytes, so the $direct stays under FreqInlineSize exactly as
      // before the W24 speculation. The flag reads dynamically per call in
      // plain test JVMs; fail loudly if a frozen fast runtime keeps it on.
      String jvmDirectSaved = savedProp("ghcjvm.codegen.jvmDirect");
      try {
        System.setProperty("ghcjvm.codegen.jvmDirect", "false");
        check("w22c-irc-tak-speculation-off",
            !ghcjvm.rts.JvmDirectSupport.enabled(), "flag did not take effect");
        Compiled legacy = compileSingle(takDoc());
        checkLoader(legacy, "tak-legacy");
        boolean sizesOk = true;
        StringBuilder sizes = new StringBuilder();
        for (MethodModel m : ClassFile.of().parse(legacy.bytes()).methods()) {
          String name = m.methodName().stringValue();
          if (name.matches("b[0-9]+\\$direct")) {
            int len = HotMethodOutliner.codeBytes(legacy.bytes(), name);
            sizes.append(name).append('=').append(len).append(' ');
            if (len > 325) {
              sizesOk = false;
            }
          }
        }
        check("w22c-irc-tak-legacy-size-pin", sizesOk, "FreqInlineSize <= 325B: " + sizes);
      } catch (Throwable t) {
        check("w22c-irc-tak-legacy-compiles", false, String.valueOf(t));
      } finally {
        restoreProp("ghcjvm.codegen.jvmDirect", jvmDirectSaved);
      }
      try {
        Compiled loop = compileSingle(scalarLoopDoc());
        checkLoader(loop, "scalar-loop");
        check("w22c-irc-loop-inlines",
            anyDirectBodyHas(loop.bytes(), loop.cg().className, i -> i.popFrame()),
            "tiny scalar continuation must inline (popFrame in $direct)");
        Info loopEntry = linkSingle(loop, "M", "main", 2, List.of("int", "int"), List.of("int"));
        Scheduler sched = new Scheduler(1);
        Fiber f = sched.newFiber(0);
        if (!f.reserve(2, 1)) {
          throw new IllegalStateException("reserve failed: " + f.faultMessage());
        }
        f.pushInfo(Stop.frame(1, 0));
        f.w[0] = 10L;
        f.w[1] = 100L;
        f.next = loopEntry;
        int status = Dispatcher.run(f);
        while (status == Abi.YIELD) {
          status = Dispatcher.run(f);
        }
        // main(10,100) = idw(10)+100 = (10+1)+100 = 111.
        check("w22c-irc-loop-runs",
            status == Abi.DONE && f.w[0] == 111L,
            "inlined continuation must compute main(10,100)=111, got status=" + status
                + " w0=" + f.w[0] + " fault=" + f.faultMessage());
      } catch (Throwable t) {
        check("w22c-irc-loop-compiles", false, String.valueOf(t));
      }
    });
  }

  // ------------------------------------------------------------ ISO-02a bytecode

  /**
   * Self-tail call inside a return block (not loop-lowered: the child
   * method has no {@code loopFunction}). The bounded path must exclude it
   * ({@code caller == callee}), so no {@code tryEnterBoundedTail} grants
   * and the dedicated legacy bounce runs it to completion.
   */
  private static Doc selfTailDoc() {
    Ident f = gid("u", "M", "f");
    Ident h = gid("u", "M", "h");
    Ident n = lid("n");
    Ident x = lid("x");
    Expr hBody = new CaseE(
        new OpE(primop("+#"), List.of(new VarArg(x), new LitArg(intLit("1"))), INTS, null),
        localBinder(x, INTS),
        new AltType("prim", 0, null, Rep.INT),
        List.of(new Alt("default", null, null, List.of(), new App(x, List.of()))));
    Expr selfCall = new CaseE(
        new App(h, List.of(new VarArg(n))),
        localBinder(lid("t1"), INTS),
        new AltType("prim", 0, null, Rep.INT),
        List.of(new Alt("default", null, null, List.of(),
            primDec(n, lid("m"), new App(f, List.of(new VarArg(lid("m"))))))));
    Expr fBody = new CaseE(
        new OpE(primop("<=#"), List.of(new VarArg(n), new LitArg(intLit("0"))), INTS, null),
        localBinder(lid("t0"), INTS),
        new AltType("prim", 0, null, Rep.INT),
        List.of(
            new Alt("lit", null, intLit("1"), List.of(), new LitE(intLit("0"))),
            new Alt("default", null, null, List.of(), selfCall)));
    return docOf("M",
        List.of(
            fun(f, List.of(localBinder(n, INTS)), INTS, fBody),
            fun(h, List.of(localBinder(x, INTS)), INTS, hBody)),
        true);
  }

  /**
   * Leaf-tail link: {@code f(n) = g(n)} with a call-free {@code g}. The
   * link needs no grant (no {@code tryEnterBoundedTail}) and still invokes
   * the callee's {@code $direct} entry directly.
   */
  private static Doc leafLinkDoc() {
    Ident f = gid("u", "M", "f");
    Ident g = gid("u", "M", "g");
    Ident n = lid("n");
    Ident x = lid("x");
    // Call-free body (a bare primop, no App anywhere): g provably makes no
    // further tail calls, so links to it skip the grant.
    Expr gBody = new OpE(primop("+#"), List.of(new VarArg(x), new LitArg(intLit("1"))), INTS,
        null);
    return docOf("M",
        List.of(
            fun(f, List.of(localBinder(n, INTS)), INTS,
                new App(g, List.of(new VarArg(n)))),
            fun(g, List.of(localBinder(x, INTS)), INTS, gBody)),
        true);
  }

  /**
   * Mutual non-leaf tail chain: {@code f} bounces to {@code g} and back,
   * exercising the budgeted fast lane and the re-armed slow lane (over 100
   * links with a 24 budget) to a terminating base case.
   */
  private static Doc mutualDoc() {
    Ident f = gid("u", "M", "f");
    Ident g = gid("u", "M", "g");
    Ident n = lid("n");
    Ident t = lid("t");
    Ident m = lid("m");
    Expr fBody = new CaseE(
        new OpE(primop("<=#"), List.of(new VarArg(n), new LitArg(intLit("0"))), INTS, null),
        localBinder(t, INTS),
        new AltType("prim", 0, null, Rep.INT),
        List.of(
            new Alt("lit", null, intLit("1"), List.of(), new LitE(intLit("0"))),
            new Alt("default", null, null, List.of(),
                primDec(n, m, new App(g, List.of(new VarArg(m)))))));
    Expr gBody = new App(f, List.of(new VarArg(n)));
    return docOf("M",
        List.of(
            fun(f, List.of(localBinder(n, INTS)), INTS, fBody),
            fun(g, List.of(localBinder(n, INTS)), INTS, gBody)),
        true);
  }

  private static int runIntEntry(Info entry, long arg) throws Exception {
    Scheduler sched = new Scheduler(1);
    Fiber f = sched.newFiber(0);
    if (!f.reserve(1, 1)) {
      throw new IllegalStateException("reserve failed: " + f.faultMessage());
    }
    f.pushInfo(Stop.frame(1, 0));
    f.w[0] = arg;
    f.next = entry;
    int status = Dispatcher.run(f);
    while (status == Abi.YIELD) {
      status = Dispatcher.run(f);
    }
    if (status != Abi.DONE) {
      throw new IllegalStateException("status=" + status + " " + f.faultMessage());
    }
    long got = f.w[0];
    if (got > Integer.MAX_VALUE || got < Integer.MIN_VALUE) {
      throw new IllegalStateException("result out of range: " + got);
    }
    return (int) got;
  }

  private static void boundedTailBytecode() {
    withTogglesOn(() -> {
      try {
        Compiled self = compileSingle(selfTailDoc());
        checkLoader(self, "self-tail");
        check("w22c-tail-self-excluded",
            !anyDirectBodyHas(self.bytes(), self.cg().className,
                i -> i.tryEnterBoundedTail())
                && !anyMethodInvokes(self.bytes(), "ghcjvm/rts/Fiber", "tryEnterBoundedTail"),
            "self-tail call must not consume tail budget");
        Info selfEntry = linkSingle(self, "M", "f", 1, List.of("int"), List.of("int"));
        check("w22c-tail-self-runs", runIntEntry(selfEntry, 200) == 0,
            "excluded self-tail chain must run to completion");
      } catch (Throwable t) {
        check("w22c-tail-self-compiles", false, String.valueOf(t));
      }
      try {
        Compiled leaf = compileSingle(leafLinkDoc());
        checkLoader(leaf, "leaf-link");
        check("w22c-tail-leaf-grant-free",
            anyDirectBodyHas(leaf.bytes(), leaf.cg().className,
                i -> i.directEntry() && !i.tryEnterBoundedTail()),
            "leaf-tail link must invoke $direct with no budget check");
        check("w22c-tail-leaf-no-slow-grant",
            !anyMethodInvokes(leaf.bytes(), "ghcjvm/rts/Fiber", "tryEnterBoundedTail"),
            "leaf module must not check tail budget anywhere");
        Info leafEntry = linkSingle(leaf, "M", "f", 1, List.of("int"), List.of("int"));
        check("w22c-tail-leaf-runs", runIntEntry(leafEntry, 41) == 42,
            "grant-free leaf link must run");
      } catch (Throwable t) {
        check("w22c-tail-leaf-compiles", false, String.valueOf(t));
      }
      // SCC supermethods bypass the tail budget by design (W17-3 pinned:
      // cross-member calls route through sccTransition with zero Java
      // nesting), and this {f,g} pair would form a plan. This section
      // exercises the budgeted path instead, so it compiles with the
      // feature's own kill switch off; Wave17SccSupermethodCheck covers
      // the SCC shape.
      String scc = savedProp("ghcjvm.sccSupermethod");
      System.setProperty("ghcjvm.sccSupermethod", "false");
      try {
        Compiled mutual = compileSingle(mutualDoc());
        checkLoader(mutual, "mutual-tail");
        String internal = mutual.cg().className;
        check("w22c-tail-mutual-budgeted",
            anyDirectBodyHas(mutual.bytes(), internal, i -> i.tryEnterBoundedTail()),
            "non-leaf links must keep the budget check");
        check("w22c-tail-mutual-outlined",
            anyMethodNamedPrefix(mutual.bytes(), "slowBounce$")
                || anyDirectBodyHas(mutual.bytes(), internal,
                    i -> i.directEntry() && i.tryEnterBoundedTail()),
            "slow lane must exist (outlined helper or inline spill)");
        Info mutualEntry = linkSingle(mutual, "M", "f", 1, List.of("int"), List.of("int"));
        check("w22c-tail-mutual-runs", runIntEntry(mutualEntry, 100) == 0,
            "budgeted mutual chain must terminate through slow lanes");
      } catch (Throwable t) {
        check("w22c-tail-mutual-compiles", false, String.valueOf(t));
      } finally {
        restoreProp("ghcjvm.sccSupermethod", scc);
      }
    });
  }

  // ------------------------------------------------------------ ISO-03a widening

  /**
   * Three single-entry lets: word-capturing, 3-ref, and 1-ref (fast-path
   * control). Each closure body is a call over free variables (never
   * total, so the thunk survives), each let uses its binder once in a
   * forcing scrutinee.
   */
  private static Doc wideningDoc() {
    Ident w = lid("w");
    Ident a = lid("a");
    Ident b = lid("b");
    Ident c = lid("c");
    // One saturated callee per probe shape; each returns a lifted argument.
    Bind hW = fun(gid("u", "M", "hW"),
        List.of(localBinder(w, INTS), localBinder(a, LIFTEDS), localBinder(b, LIFTEDS),
            localBinder(c, LIFTEDS)),
        LIFTEDS, new App(a, List.of()));
    Bind h3 = fun(gid("u", "M", "h3"),
        List.of(localBinder(a, LIFTEDS), localBinder(b, LIFTEDS), localBinder(c, LIFTEDS)),
        LIFTEDS, new App(a, List.of()));
    Bind h1 = fun(gid("u", "M", "h1"), List.of(localBinder(a, LIFTEDS)), LIFTEDS,
        new App(a, List.of()));
    // Word-capturing probe: free [w, a, b, c] routes the general factory.
    Bind wordProbe = fun(gid("u", "M", "wordTop"),
        List.of(localBinder(w, INTS), localBinder(a, LIFTEDS), localBinder(b, LIFTEDS),
            localBinder(c, LIFTEDS)),
        LIFTEDS,
        new LetE(false, false,
            List.of(new Bind(new Binder(lid("xw"), LIFTEDS, false),
                new Closure("single-entry", "", List.of(w, a, b, c), List.of(),
                    new App(gid("u", "M", "hW"), List.of(new VarArg(w), new VarArg(a),
                        new VarArg(b), new VarArg(c))),
                    null, false))),
            new CaseE(new App(lid("xw"), List.of()), localBinder(lid("xwB"), LIFTEDS),
                new AltType("alg", 1, null, Rep.LIFTED),
                List.of(new Alt("default", null, null, List.of(), new App(a, List.of()))))));
    // 3-ref probe: refs.size() == 3 routes the general factory.
    Bind wideProbe = fun(gid("u", "M", "wide"),
        List.of(localBinder(a, LIFTEDS), localBinder(b, LIFTEDS), localBinder(c, LIFTEDS)),
        LIFTEDS,
        new LetE(false, false,
            List.of(new Bind(new Binder(lid("x3"), LIFTEDS, false),
                new Closure("single-entry", "", List.of(a, b, c), List.of(),
                    new App(gid("u", "M", "h3"),
                        List.of(new VarArg(a), new VarArg(b), new VarArg(c))),
                    null, false))),
            new CaseE(new App(lid("x3"), List.of()), localBinder(lid("x3B"), LIFTEDS),
                new AltType("alg", 1, null, Rep.LIFTED),
                List.of(new Alt("default", null, null, List.of(), new App(a, List.of()))))));
    // 1-ref probe: keeps the thin singleEntryOfRef1 fast path.
    Bind ref1Probe = fun(gid("u", "M", "ref1"),
        List.of(localBinder(a, LIFTEDS)),
        LIFTEDS,
        new LetE(false, false,
            List.of(new Bind(new Binder(lid("x1"), LIFTEDS, false),
                new Closure("single-entry", "", List.of(a), List.of(),
                    new App(gid("u", "M", "h1"), List.of(new VarArg(a))), null, false))),
            new CaseE(new App(lid("x1"), List.of()), localBinder(lid("x1B"), LIFTEDS),
                new AltType("alg", 1, null, Rep.LIFTED),
                List.of(new Alt("default", null, null, List.of(), new App(a, List.of()))))));
    return docOf("M", List.of(wordProbe, wideProbe, ref1Probe, hW, h3, h1), true);
  }

  private static void singleEntryWidening() {
    withTogglesOn(() -> {
      try {
        Compiled c = compileSingle(wideningDoc());
        checkLoader(c, "single-entry-widening");
        check("w22c-se-word-general-factory",
            countInvokes(c.bytes(), "ghcjvm/rts/Thunk", "singleEntry") == 1
                && anyMethodInvokes(c.bytes(), "ghcjvm/rts/Thunk", "singleEntryOfRef3"),
            "(1,3) shape must route through Thunk.singleEntry while (0,3) routes through singleEntryOfRef3");
        check("w22c-se-ref1-fast-path",
            anyMethodInvokes(c.bytes(), "ghcjvm/rts/Thunk", "singleEntryOfRef1"),
            "1-ref shape must keep the thin singleEntryOfRef1 fast path");
      } catch (Throwable t) {
        check("w22c-se-widening-compiles", false, String.valueOf(t));
      }
    });
  }

  // ------------------------------------------------------------ ISO-03b bodyless

  /**
   * Selector-shaped module: {@code getY(p) = let s = case p of Pair x y ->
   * y in case s of { _ -> s }}. The double use keeps the binding a real
   * heap thunk past the optimists while the single-constructor shape
   * matches the selector lowering.
   */
  private static Doc selectorDoc() {
    Ident getY = gid("u", "M", "getY");
    Ident p = lid("p");
    Bind s = new Bind(refBinder("s"),
        new Closure("updatable", "", List.of(), List.of(),
            new CaseE(new App(lid("p"), List.of()), null,
                new AltType("alg", 1, null, Rep.LIFTED),
                List.of(new Alt("data", lid("Pair"),
                    null, List.of(refBinder("x"), refBinder("y")),
                    new App(lid("y"), List.of())))),
            null, false));
    Expr use = new CaseE(new App(lid("s"), List.of()), null,
        new AltType("alg", 1, null, Rep.LIFTED),
        List.of(new Alt("default", null, null, List.of(), new App(lid("s"), List.of()))));
    Expr body = new LetE(false, false, List.of(s), use);
    return docOf("M",
        List.of(new Bind(topBinder(getY, LIFTEDS),
            new Closure("reentrant", "", List.of(), List.of(localBinder(p, LIFTEDS)), body,
                LIFTEDS, false))),
        true);
  }

  private static void selectorBodylessEmission() {
    withTogglesOn(() -> {
      try {
        Compiled on = compileSingle(selectorDoc());
        checkLoader(on, "selector-bodyless");
        check("w22c-sel-allocates-selector",
            anyMethodInvokes(on.bytes(), "ghcjvm/rts/Thunk", "selector"),
            "selector path must fire (Thunk.selector allocated)");
        int onCount = countMethods(on.bytes());
        String saved = savedProp("ghcjvm.codegen.selectorThunk");
        System.setProperty("ghcjvm.codegen.selectorThunk", "false");
        Compiled off;
        try {
          off = compileSingle(selectorDoc());
        } finally {
          restoreProp("ghcjvm.codegen.selectorThunk", saved);
        }
        int offCount = countMethods(off.bytes());
        check("w22c-sel-no-body-method", offCount == onCount + 1,
            "selector block must emit no b<N> method (on=" + onCount + " off=" + offCount + ")");
        // The bodyless class still loads, links, and runs: project field 1.
        Info entry = linkSingle(on, "M", "getY", 1, List.of("lifted"), List.of("lifted"));
        Scheduler sched = new Scheduler(1);
        Fiber f = sched.newFiber(0);
        Con elem = Con.of0(4242);
        Con pair = Con.make(pairInfo(), new long[0], new Object[] {Con.of0(1), elem});
        if (!f.reserve(4, 8)) {
          check("w22c-sel-bodyless-runs", false, "reserve failed");
          return;
        }
        f.pushInfo(Stop.frame(0, 1));
        f.r[0] = pair;
        f.next = entry;
        int status = Dispatcher.run(f);
        while (status == Abi.YIELD) {
          status = Dispatcher.run(f);
        }
        check("w22c-sel-bodyless-runs", status == Abi.DONE && f.r[0] == elem,
            "status=" + status + " fault=" + f.faultMessage());
      } catch (Throwable t) {
        check("w22c-sel-bodyless-compiles", false, String.valueOf(t));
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
