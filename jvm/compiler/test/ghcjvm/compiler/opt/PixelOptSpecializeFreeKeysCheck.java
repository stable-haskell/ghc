// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler.opt;

import ghcjvm.compiler.Jstg.Alt;
import ghcjvm.compiler.Jstg.AltType;
import ghcjvm.compiler.Jstg.App;
import ghcjvm.compiler.Jstg.Bind;
import ghcjvm.compiler.Jstg.Binder;
import ghcjvm.compiler.Jstg.CaseE;
import ghcjvm.compiler.Jstg.Closure;
import ghcjvm.compiler.Jstg.Expr;
import ghcjvm.compiler.Jstg.Ident;
import ghcjvm.compiler.Jstg.LetE;
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.compiler.Jstg.TickE;
import ghcjvm.compiler.Jstg.VarArg;
import ghcjvm.rts.Json;
import java.util.ArrayList;
import java.util.HashSet;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Set;

/**
 * Lane {@code pixel-opt-specialize-drain} white-box differential for Note
 * [Single-pass free keys] in {@link PeepholeLicmPass}: {@code freeKeys}
 * matches {@code occursFree} on every key of a shadowing-torture
 * expression. Lives in {@code ghcjvm.compiler.opt} because both helpers
 * are package-private by design (no public surface is widened for tests).
 */
public final class PixelOptSpecializeFreeKeysCheck {
  private PixelOptSpecializeFreeKeysCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();

  /** Callable from a harness; returns failure count. */
  public static int run() {
    FAILURES.clear();
    differential();
    return FAILURES.size();
  }

  public static void main(String[] args) throws Exception {
    int n = run();
    if (n != 0) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
    System.out.println("pixel-opt-specialize-freekeys-cases ok");
  }

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (!ok) {
      FAILURES.add(name);
    }
  }

  private static Ident topId(String unit, String module, String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("module", module);
    m.put("name", name);
    m.put("ns", "v");
    m.put("unit", unit);
    return new Ident(Json.render(m), "binding", unit, module, "v", name, null, -1);
  }

  private static Ident lid(String name, int ord) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("name", name);
    m.put("ns", "v");
    m.put("ord", ord);
    return new Ident(Json.render(m), "binding", null, null, "v", name, null, ord);
  }

  private static void differential() {
    try {
      Ident kTop = topId("u", "M", "kTop");
      Ident kFree = topId("u", "M", "kFree");
      Ident kShadow = lid("kShadow", 51);
      Ident kArg = lid("kArg", 52);
      Ident kCase = lid("kCase", 53);
      Ident kAlt = lid("kAlt", 54);
      Ident kLet = lid("kLet", 55);
      Ident kUse = lid("kUse", 56);
      // case kTop of kCase { _ -> let kLet = \kArg -> kFree kArg kShadow
      //   in case kShadow of kAlt { _ -> kLet kUse } }
      // exercises app-fun/args, case binder + scrutinee, alt binders, let
      // group + formals + recorded free lists, and tick transparency.
      List<Rep> lifted = List.of(Rep.LIFTED);
      Expr inner = new CaseE(new App(kShadow, List.of()),
          new Binder(kAlt, lifted, false), new AltType("poly", 0, null, null),
          List.of(new Alt("default", null, null, List.of(),
              new App(kLet, List.of(new VarArg(kUse))))));
      Closure letCl = new Closure("reentrant", "none", List.of(kFree, kShadow),
          List.of(new Binder(kArg, lifted, false)),
          new App(kFree, List.of(new VarArg(kArg), new VarArg(kShadow))), lifted, false);
      Expr body = new CaseE(new App(kTop, List.of()),
          new Binder(kCase, lifted, false), new AltType("poly", 0, null, null),
          List.of(new Alt("default", null, null, List.of(),
              new TickE("prof", new LetE(false, false,
                  List.of(new Bind(new Binder(kLet, lifted, false), letCl)), inner)))));
      Set<String> universe = new HashSet<>();
      universe.add(kTop.key());
      universe.add(kFree.key());
      universe.add(kShadow.key());
      universe.add(kArg.key());
      universe.add(kCase.key());
      universe.add(kAlt.key());
      universe.add(kLet.key());
      universe.add(kUse.key());
      universe.add(topId("u", "M", "absent").key());
      Set<String> free = PeepholeLicmPass.freeKeys(body);
      List<String> mismatches = new ArrayList<>();
      for (String key : universe) {
        boolean expected = PeepholeLicmPass.occursFree(body, key, Set.of());
        if (free.contains(key) != expected) {
          mismatches.add(key);
        }
      }
      check("eff: freeKeys matches occursFree", mismatches.isEmpty(),
          "mismatches=" + mismatches);
      check("eff: shadowed keys excluded, free keys kept",
          !free.contains(kArg.key()) && !free.contains(kCase.key())
              && !free.contains(kAlt.key()) && !free.contains(kLet.key())
              && free.contains(kTop.key()) && free.contains(kFree.key())
              && free.contains(kShadow.key()) && free.contains(kUse.key()),
          "free=" + free);
    } catch (Throwable e) {
      check("eff: freeKeys matches occursFree", false, String.valueOf(e));
    }
  }
}
