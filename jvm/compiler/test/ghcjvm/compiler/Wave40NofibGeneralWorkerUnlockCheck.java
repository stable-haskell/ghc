// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.compiler.Jstg.Alt;
import ghcjvm.compiler.Jstg.AltType;
import ghcjvm.compiler.Jstg.App;
import ghcjvm.compiler.Jstg.Bind;
import ghcjvm.compiler.Jstg.Binder;
import ghcjvm.compiler.Jstg.CaseE;
import ghcjvm.compiler.Jstg.Closure;
import ghcjvm.compiler.Jstg.ConE;
import ghcjvm.compiler.Jstg.Expr;
import ghcjvm.compiler.Jstg.Ident;
import ghcjvm.compiler.Jstg.Lit;
import ghcjvm.compiler.Jstg.LitArg;
import ghcjvm.compiler.Jstg.LitE;
import ghcjvm.compiler.Jstg.Op;
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.compiler.Jstg.VarArg;
import ghcjvm.rts.Json;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.HashSet;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Set;

/**
 * WO-NOFIB-JVMDIRECT-UNLOCK: general worker admission + refusal-histogram
 * check over synthetic STG/JSTG shapes (no benchmark-specific content).
 *
 * <p>Covers the positive admission contract ({@code $pure} leaf, {@code
 * $pureRec} word recursion, {@code $jvmDirect} lifted-result recursion),
 * the negative fail-closed guards (unknown call targets refuse in both
 * families; unevaluated lifted scrutinees refuse {@code $pure} but not
 * {@code $jvmDirect} purity), the cross-family precedence ({@code $pureRec}
 * members are excluded from {@code $jvmDirect}), the opt-in histogram dump
 * (exact per-closure outcome lines, every refusal carrying a structural
 * layer), and admission invariance under the histogram toggle.
 */
public final class Wave40NofibGeneralWorkerUnlockCheck {
  private static final List<String> FAILURES = new ArrayList<>();

  private static final String M = "W40";

  private static Ident gid(String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("module", M);
    m.put("name", name);
    m.put("ns", "v");
    m.put("unit", "u");
    return new Ident(Json.render(m), "binding", "u", M, "v", name, null, -1);
  }

  private static Ident lid(String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("name", name);
    m.put("ns", "v");
    m.put("unit", "u");
    return new Ident(Json.render(m), "binding", "u", null, "v", name, null, 0);
  }

  private static Ident conIdent(String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "constructor");
    m.put("module", M);
    m.put("name", name);
    m.put("ns", "d");
    m.put("unit", "u");
    return new Ident(Json.render(m), "constructor", "u", M, "d", name, null, -1);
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

  private static final List<Rep> INT = List.of(Rep.INT);
  private static final List<Rep> LIFTED = List.of(Rep.LIFTED);

  private static Bind fun(Ident id, List<Binder> formals, List<Rep> typeReps, Expr body) {
    return new Bind(topBinder(id, typeReps),
        new Closure("reentrant", "none", List.of(), formals, body, typeReps, false));
  }

  private static AltType primInt() {
    return new AltType("prim", 0, null, Rep.INT);
  }

  private static AltType algLifted() {
    return new AltType("alg", 0, null, Rep.LIFTED);
  }

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (!ok) {
      FAILURES.add(name);
    }
  }

  public static void main(String[] args) throws Exception {
    Ident add1 = gid("add1");
    Ident count = gid("count");
    Ident goBox = gid("goBox");
    Ident usesUnknown = gid("usesUnknown");
    Ident caseUneval = gid("caseUneval");
    Ident mkBox = conIdent("MkBox");
    Ident unknownFun = gid("unknownFun");

    Ident x = lid("x");
    Ident n = lid("n");
    Ident t = lid("t");
    Ident dm1 = lid("dm1");
    Ident c = lid("c");
    Ident b = lid("b");

    List<Bind> binds = new ArrayList<>();
    // add1 x = x +# 1 : pure leaf.
    binds.add(fun(add1, List.of(localBinder(x, INT)), INT,
        new OpE(primop("+#"), List.of(new VarArg(x), new LitArg(intLit("1"))), INT, null)));
    // count n = case (==# n 0) of { 1 -> 0; _ -> count (n -# 1) } : word recursion.
    Expr countDec = new CaseE(
        new OpE(primop("-#"), List.of(new VarArg(n), new LitArg(intLit("1"))), INT, null),
        localBinder(dm1, INT), primInt(), List.of(new Alt("default", null, null, List.of(),
            new App(count, List.of(new VarArg(dm1))))));
    binds.add(fun(count, List.of(localBinder(n, INT)), INT,
        new CaseE(
            new OpE(primop("==#"), List.of(new VarArg(n), new LitArg(intLit("0"))), INT, null),
            localBinder(c, INT), primInt(), List.of(
                new Alt("lit", null, intLit("1"), List.of(), new LitE(intLit("0"))),
                new Alt("default", null, null, List.of(), countDec)))));
    // goBox n = case (==# n 0) of { 1 -> MkBox 0#; _ -> goBox (n -# 1) } : lifted recursion.
    Expr boxDec = new CaseE(
        new OpE(primop("-#"), List.of(new VarArg(n), new LitArg(intLit("1"))), INT, null),
        localBinder(dm1, INT), primInt(), List.of(new Alt("default", null, null, List.of(),
            new App(goBox, List.of(new VarArg(dm1))))));
    binds.add(fun(goBox, List.of(localBinder(n, INT)), LIFTED,
        new CaseE(
            new OpE(primop("==#"), List.of(new VarArg(n), new LitArg(intLit("0"))), INT, null),
            localBinder(c, INT), primInt(), List.of(
                new Alt("lit", null, intLit("1"), List.of(),
                    new ConE(mkBox, List.of(new LitArg(intLit("0"))),
                        List.of(List.of(Rep.INT)))),
                new Alt("default", null, null, List.of(), boxDec)))));
    // usesUnknown x = unknownFun x : foreign target refuses both families.
    binds.add(fun(usesUnknown, List.of(localBinder(x, INT)), INT,
        new App(unknownFun, List.of(new VarArg(x)))));
    // caseUneval t = case t of { MkBox v -> v } : unevaluated lifted scrutinee.
    binds.add(fun(caseUneval, List.of(localBinder(t, LIFTED)), INT,
        new CaseE(new App(t, List.of()), localBinder(b, LIFTED), algLifted(), List.of(
            new Alt("data", mkBox, null, List.of(localBinder(x, INT)),
                new App(x, List.of()))))));

    Map<String, Closure> topFns = new LinkedHashMap<>();
    Map<String, Closure> allRhs = new LinkedHashMap<>();
    for (Bind bd : binds) {
      if (bd.rhs() instanceof Closure cl) {
        allRhs.put(bd.binder().id().key(), cl);
        topFns.put(bd.binder().id().key(), cl);
      }
    }
    // External drivers stand in for the THUNK/CAF callers production threads
    // through the caller map (external-caller gates need a caller outside
    // each SCC, exactly like a driver or a CAF forcing the loop).
    Map<String, Closure> callers = new LinkedHashMap<>(allRhs);
    Closure drvCount = new Closure("reentrant", "none", List.of(), List.of(),
        new App(count, List.of(new LitArg(intLit("5")))), LIFTED, false);
    Closure drvBox = new Closure("reentrant", "none", List.of(), List.of(),
        new App(goBox, List.of(new LitArg(intLit("5")))), LIFTED, false);
    callers.put(gid("drvCount").key(), drvCount);
    callers.put(gid("drvBox").key(), drvBox);

    java.util.function.Function<String, List<Rep>> conFields =
        key -> key.equals(mkBox.key()) ? List.of(Rep.INT) : null;

    // Baseline verdicts with the histogram disabled.
    Map<String, PureWorkerLowering.Verdict> pureOff =
        PureWorkerLowering.analyze(topFns, callers, conFields, k -> false, Set.of());
    Set<String> pureCalledOff = PureWorkerLowering.calledKeys(allRhs, topFns);
    JvmDirectWorkerLowering.Analysis jdOff = JvmDirectWorkerLowering.analyze(topFns, callers,
        conFields, k -> false, k -> false,
        k -> pureOff.getOrDefault(k, PureWorkerLowering.Verdict.NONE).pureRec(),
        pureOff, pureCalledOff, Map.of());

    check("pure/add1-leaf", pureOff.get(add1.key()).leaf()
        && pureOff.get(add1.key()).pureSig(), "add1 should be a pure-sig leaf");
    check("pure/count-pureRec", pureOff.get(count.key()).pureRec(), "count should be $pureRec");
    check("pure/goBox-refResult",
        !pureOff.get(goBox.key()).pureRec() && pureOff.get(goBox.key()).pureStack()
            && !pureOff.get(goBox.key()).leaf(),
        "goBox should be pure but not a leaf/$pureRec member");
    check("pure/usesUnknown-impure", !pureOff.get(usesUnknown.key()).pureStack(),
        "unknown call should clear pureStack");
    check("pure/caseUneval-impure", !pureOff.get(caseUneval.key()).pureStack(),
        "unevaluated lifted scrutinee should clear pureStack");
    check("jvmdirect/goBox-admitted", jdOff.verdicts().get(goBox.key()).jvmDirect(),
        "goBox should be $jvmDirect");
    check("jvmdirect/count-excluded", !jdOff.verdicts().get(count.key()).jvmDirect(),
        "count should stay on its $pureRec worker");
    check("jvmdirect/add1-internal", !jdOff.verdicts().get(add1.key()).jvmDirect(),
        "non-recursive add1 should not take a $jvmDirect worker");

    // Histogram run: exact per-closure outcome lines.
    Path hist = Files.createTempFile("w40-refusal", ".tsv");
    Files.deleteIfExists(hist);
    System.setProperty(RefusalHistogram.PROPERTY, hist.toString());
    Map<String, PureWorkerLowering.Verdict> pureOn;
    JvmDirectWorkerLowering.Analysis jdOn;
    try {
      pureOn = PureWorkerLowering.analyze(topFns, callers, conFields, k -> false, Set.of(),
          M);
      Set<String> pureCalledOn = PureWorkerLowering.calledKeys(allRhs, topFns);
      jdOn = JvmDirectWorkerLowering.analyze(topFns, callers, conFields, k -> false, k -> false,
          k -> pureOn.getOrDefault(k, PureWorkerLowering.Verdict.NONE).pureRec(),
          pureOn, pureCalledOn, Map.of(), M);
    } finally {
      System.clearProperty(RefusalHistogram.PROPERTY);
    }
    check("hist/verdicts-stable", pureOn.equals(pureOff) && jdOn.verdicts().equals(jdOff.verdicts()),
        "histogram toggle must not perturb verdicts");

    Set<String> lines = new HashSet<>(Files.readAllLines(hist));
    Set<String> expected = new HashSet<>();
    for (Bind bd : binds) {
      String k = bd.binder().id().key();
      expected.add("pure\t" + M + "\t" + k + "\t" + pureExpect(bd.binder().id()));
      expected.add("jvmDirect\t" + M + "\t" + k + "\t" + jdExpect(bd.binder().id()));
    }
    check("hist/exact-lines", lines.equals(expected),
        "mismatch:\n got=" + lines + "\n want=" + expected);
    boolean unlabeled = lines.stream().anyMatch(l -> {
      String[] parts = l.split("\t", -1);
      if (parts.length != 4) {
        return true;
      }
      String outcome = parts[3];
      if (outcome.equals("REFUSED:UNADMITTED") || outcome.equals("REFUSED:UNKNOWN")
          || outcome.equals("REFUSED:MULTI")) {
        return true;
      }
      return !outcome.matches("ADMITTED[^ ]*|REFUSED:[A-Z_]+(:.+)?");
    });
    check("hist/all-labeled", !unlabeled, "every refusal must carry a structural layer");

    // Histogram disabled again: no file is created.
    Path hist2 = Files.createTempFile("w40-refusal-off", ".tsv");
    Files.deleteIfExists(hist2);
    PureWorkerLowering.analyze(topFns, callers, conFields, k -> false, Set.of(), M);
    check("hist/off-no-file", !Files.exists(hist2), "disabled histogram must not write");

    if (!FAILURES.isEmpty()) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
    System.out.println("Wave40NofibGeneralWorkerUnlockCheck: all green");
  }

  private static String pureExpect(Ident id) {
    return switch (id.name()) {
      case "add1" -> "ADMITTED:$pure";
      case "count" -> "ADMITTED:$pureRec";
      case "goBox" -> "REFUSED:PURE_REC_REF_RESULT";
      case "usesUnknown" -> "REFUSED:IMPURE:APP_UNKNOWN_TARGET";
      case "caseUneval" -> "REFUSED:IMPURE:CASE_UNEVAL";
      default -> throw new IllegalArgumentException(id.name());
    };
  }

  private static String jdExpect(Ident id) {
    return switch (id.name()) {
      case "add1" -> "REFUSED:NO_ADMITTED_CALLER";
      case "count" -> "REFUSED:EXCLUDED_PURE_REC";
      case "goBox" -> "ADMITTED";
      case "usesUnknown" -> "REFUSED:IMPURE:APP_UNKNOWN_TARGET";
      case "caseUneval" -> "REFUSED:NO_ADMITTED_CALLER";
      default -> throw new IllegalArgumentException(id.name());
    };
  }
}
