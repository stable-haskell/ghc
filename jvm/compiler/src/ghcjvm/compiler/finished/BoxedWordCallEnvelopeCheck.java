// SPDX-License-Identifier: Apache-2.0
// Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
package ghcjvm.compiler.finished;

import ghcjvm.rts.Json;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.List;
import java.util.Map;

/**
 * Focused carrier checks for the imported word-call profile: one
 * THUNK0 entry plus one W1 word-result resume through the generic
 * word apply. The positive runs the actual captured Main and helper
 * envelopes through the production {@link
 * ModuleEnvelopeMain#buildEntries(byte[])} path — no fabricated
 * passing shape. Every mutant operates on a deep copy of the actual
 * captured Main envelope and must refuse through the same production
 * path; the asserted messages pin the discriminating gate, not just
 * any refusal.
 *
 * <p>Run from the worktree root (no JVM executes in the authoring
 * sandbox; Root compiles and runs):
 * {@code javac --release 25 -Xlint:all -Werror -cp $RTS_CLASSES -d /tmp/bwcec
 * jvm/compiler/src/ghcjvm/compiler/finished/FinishedModuleReplay.java
 * jvm/compiler/src/ghcjvm/compiler/finished/ModuleCodeWriter.java
 * jvm/compiler/src/ghcjvm/compiler/finished/ModuleEnvelopeMain.java
 * jvm/compiler/src/ghcjvm/compiler/finished/BoxedWordCallEnvelopeCheck.java}
 * then {@code java -cp $RTS_CLASSES:/tmp/bwcec
 * ghcjvm.compiler.finished.BoxedWordCallEnvelopeCheck MAIN.json HELPER.json}.
 */
public final class BoxedWordCallEnvelopeCheck {
  private BoxedWordCallEnvelopeCheck() {}

  private static int checks;
  private static int failures;

  private static void check(String name, boolean ok) {
    checks++;
    if (!ok) {
      failures++;
    }
    System.out.println((ok ? "PASS " : "FAIL ") + name);
  }

  /** A tree edit throwing {@link Json.Refused} on malformed setup. */
  private interface Edit {
    void apply(Map<String, Object> root) throws Json.Refused;
  }

  private static void refuses(String name, Map<String, Object> tree, Edit edit, String gate) {
    checks++;
    try {
      edit.apply(tree);
    } catch (Json.Refused setup) {
      System.out.println("FAIL " + name + " (mutant setup failed: " + setup.getMessage() + ")");
      failures++;
      return;
    }
    byte[] bytes = Json.render(tree).getBytes(StandardCharsets.UTF_8);
    try {
      ModuleEnvelopeMain.buildEntries(bytes);
    } catch (FinishedModuleReplay.FinishedRefused expected) {
      if (gate == null || expected.getMessage().contains(gate)) {
        System.out.println("PASS " + name);
        return;
      }
      System.out.println(
          "FAIL " + name + " (wrong gate: " + expected.getMessage() + ")");
      failures++;
      return;
    } catch (RuntimeException unexpected) {
      System.out.println("FAIL " + name + " (unexpected refusal type: " + unexpected + ")");
      failures++;
      return;
    }
    System.out.println("FAIL " + name + " (mutant accepted)");
    failures++;
  }

  private static Map<String, Object> method(List<Object> methods, int position) throws Json.Refused {
    return Json.obj(methods.get(position), "methods[" + position + "]");
  }

  private static Map<String, Object> info(Map<String, Object> method) throws Json.Refused {
    List<Object> infos = Json.arr(Json.get(method, "infos", "infos"), "infos");
    if (infos.size() != 1) {
      throw new Json.Refused("method carries no single info");
    }
    return Json.obj(infos.get(0), "infos[0]");
  }

  private static List<Object> code(Map<String, Object> method) throws Json.Refused {
    return Json.arr(Json.get(method, "code", "code"), "code");
  }

  private static Map<String, Object> op(List<Object> code, int index) throws Json.Refused {
    return Json.obj(code.get(index), "code[" + index + "]");
  }

  private static boolean isApplyWord(Map<String, Object> op) throws Json.Refused {
    return Json.str(Json.get(op, "op", "op"), "op").equals("invokestatic")
        && Json.str(Json.get(op, "owner", "owner"), "owner").equals("ghcjvm.rts.Apply")
        && Json.str(Json.get(op, "name", "name"), "name").equals("applyWord")
        && Json.str(Json.get(op, "descriptor", "descriptor"), "descriptor")
            .equals("(Lghcjvm/rts/Fiber;Ljava/lang/Object;J)I");
  }

  /**
   * Locates the boxed-word-call group structurally: adjacent methods
   * sharing one binding identity whose infos are THUNK0 and
   * RETURN_POINT arity 1 with one incoming word, and whose entry
   * transfers through the generic word apply. Returns the entry and
   * resume method positions. No binding name is ever selected.
   */
  private static int[] group(List<Object> methods) throws Json.Refused {
    for (int n = 0; n + 1 < methods.size(); n++) {
      Map<String, Object> entry = method(methods, n);
      Map<String, Object> resume = method(methods, n + 1);
      if (!Json.get(entry, "binding", "binding").equals(Json.get(resume, "binding", "binding"))) {
        continue;
      }
      Map<String, Object> entryInfo = info(entry);
      Map<String, Object> resumeInfo = info(resume);
      if (!Json.str(Json.get(entryInfo, "kind", "kind"), "kind").equals("thunk")
          || Json.num(Json.get(entryInfo, "formal_arity", "formal"), "formal") != 0
          || Json.num(Json.get(entryInfo, "incoming_w", "w"), "w") != 0
          || Json.num(Json.get(entryInfo, "incoming_r", "r"), "r") != 0
          || !Json.str(Json.get(resumeInfo, "kind", "kind"), "kind").equals("return-point")
          || Json.num(Json.get(resumeInfo, "formal_arity", "formal"), "formal") != 1
          || Json.num(Json.get(resumeInfo, "incoming_w", "w"), "w") != 1
          || Json.num(Json.get(resumeInfo, "incoming_r", "r"), "r") != 0) {
        continue;
      }
      boolean apply = false;
      for (Object o : code(entry)) {
        if (isApplyWord(Json.obj(o, "op"))) {
          apply = true;
        }
      }
      if (apply) {
        return new int[] {n, n + 1};
      }
    }
    throw new Json.Refused("no boxed-word-call group in methods");
  }

  public static void main(String[] args) throws Exception {
    if (args.length != 2) {
      System.err.println(
          "usage: ghcjvm.compiler.finished.BoxedWordCallEnvelopeCheck MAIN.json HELPER.json");
      System.exit(2);
      return;
    }
    byte[] mainBytes = Files.readAllBytes(Path.of(args[0]));
    byte[] helperBytes = Files.readAllBytes(Path.of(args[1]));
    try {
      ModuleEnvelopeMain.buildEntries(mainBytes);
      check("production buildEntries accepts the captured Main envelope", true);
    } catch (FinishedModuleReplay.FinishedRefused e) {
      System.out.println("  build refused: " + e.getMessage());
      check("production buildEntries accepts the captured Main envelope", false);
    }
    try {
      ModuleEnvelopeMain.buildEntries(helperBytes);
      check("production buildEntries accepts the captured helper envelope", true);
    } catch (FinishedModuleReplay.FinishedRefused e) {
      System.out.println("  build refused: " + e.getMessage());
      check("production buildEntries accepts the captured helper envelope", false);
    }

    Map<String, Object> root = Json.obj(Json.parse(mainBytes), "envelope");
    List<Object> methods = Json.arr(Json.get(root, "methods", "methods"), "methods");
    int[] pair;
    try {
      pair = group(methods);
      Map<String, Object> entry = method(methods, pair[0]);
      Map<String, Object> resume = method(methods, pair[1]);
      check("captured Main carries one boxed-word-call group "
          + Json.str(Json.get(entry, "name", "name"), "name") + "+"
          + Json.str(Json.get(resume, "name", "name"), "name"), true);
    } catch (Json.Refused e) {
      check("captured Main carries one boxed-word-call group", false);
      System.out.println("  group search failed: " + e.getMessage());
      throw new AssertionError(failures + " of " + checks + " boxed-word-call checks failed");
    }

    // A FUNCTION entry never reaches any method lane: the manifest
    // binding row still declares the source THUNK, so manifest/info
    // agreement refuses first. W1 lane-leavers fall into the loose
    // word-case fallback, which refuses the two-method shape.
    refuses("entry kind function refuses", fresh(root), (tree) -> {
      int[] g = group(methodsOf(tree));
      Json.obj(Json.arr(Json.get(method(methodsOf(tree), g[0]), "infos", "infos"), "infos").get(0),
          "info").put("kind", "function");
    }, "kind disagrees with the decoded info kind");
    refuses("resume incoming_w zero refuses", fresh(root), (tree) -> {
      int[] g = group(methodsOf(tree));
      Json.obj(Json.arr(Json.get(method(methodsOf(tree), g[1]), "infos", "infos"), "infos").get(0),
          "info").put("incoming_w", 0);
    }, "boxed-word case entry geometry disagrees");
    refuses("resume formal zero refuses", fresh(root), (tree) -> {
      int[] g = group(methodsOf(tree));
      Json.obj(Json.arr(Json.get(method(methodsOf(tree), g[1]), "infos", "infos"), "infos").get(0),
          "info").put("formal_arity", 0);
    }, "boxed-word case entry geometry disagrees");
    refuses("resume saved_w one refuses", fresh(root), (tree) -> {
      int[] g = group(methodsOf(tree));
      Json.obj(Json.arr(Json.get(method(methodsOf(tree), g[1]), "infos", "infos"), "infos").get(0),
          "info").put("saved_w", 1);
    }, "boxed-word case entry geometry disagrees");
    refuses("entry reserve refs two refuses", fresh(root), (tree) -> {
      List<Object> code = code(method(methodsOf(tree), group(methodsOf(tree))[0]));
      for (int i = 0; i < code.size(); i++) {
        Map<String, Object> o = op(code, i);
        if (Json.str(Json.get(o, "op", "op"), "op").equals("invokevirtual")
            && Json.str(Json.get(o, "name", "name"), "name").equals("reserve")) {
          op(code, i - 1).put("value", 2);
          return;
        }
      }
      throw new Json.Refused("no reserve call in entry");
    }, "boxed-word-call entry");
    // Retarget to the method's own existing label: decode still
    // resolves it, so only the untouched-branch gate can refuse.
    refuses("entry failure branch target refuses", fresh(root), (tree) -> {
      List<Object> code = code(method(methodsOf(tree), group(methodsOf(tree))[0]));
      for (int i = 0; i < code.size(); i++) {
        Map<String, Object> o = op(code, i);
        if (Json.str(Json.get(o, "op", "op"), "op").equals("ifne")) {
          o.put("target", Json.str(Json.get(method(methodsOf(tree),
              group(methodsOf(tree))[0]), "name", "name"), "name"));
          return;
        }
      }
      throw new Json.Refused("no branch in entry");
    }, "boxed-word-call reserve failure branch is not untouched");
    refuses("resume missing pop refuses", fresh(root), (tree) -> {
      List<Object> code = code(method(methodsOf(tree), group(methodsOf(tree))[1]));
      for (int i = 0; i < code.size(); i++) {
        Map<String, Object> o = op(code, i);
        if (Json.str(Json.get(o, "op", "op"), "op").equals("invokevirtual")
            && Json.str(Json.get(o, "name", "name"), "name").equals("popR")) {
          code.remove(i);
          return;
        }
      }
      throw new Json.Refused("no popR in resume");
    }, "boxed-word-call resume");
    refuses("resume missing word read refuses", fresh(root), (tree) -> {
      List<Object> code = code(method(methodsOf(tree), group(methodsOf(tree))[1]));
      for (int i = 0; i < code.size(); i++) {
        if (Json.str(Json.get(op(code, i), "op", "op"), "op").equals("laload")) {
          code.remove(i);
          return;
        }
      }
      throw new Json.Refused("no word read in resume");
    }, "boxed-word-call resume does not read, box, charge, root and return");
    refuses("resume wrong charge refuses", fresh(root), (tree) -> {
      List<Object> code = code(method(methodsOf(tree), group(methodsOf(tree))[1]));
      for (int i = 0; i < code.size(); i++) {
        Map<String, Object> o = op(code, i);
        if (Json.str(Json.get(o, "op", "op"), "op").equals("ldc_long")
            && Json.num(Json.get(o, "value", "value"), "value") == 16) {
          o.put("value", 8);
          return;
        }
      }
      throw new Json.Refused("no charge in resume");
    }, "boxed-word-call resume does not read, box, charge, root and return");
    // Charging before the allocation keeps every operation count
    // intact, so only the exact after-init ordering gate can refuse.
    refuses("charge before allocation refuses", fresh(root), (tree) -> {
      List<Object> code = code(method(methodsOf(tree), group(methodsOf(tree))[1]));
      int box = -1;
      int charge = -1;
      for (int i = 0; i < code.size(); i++) {
        Map<String, Object> o = op(code, i);
        if (Json.str(Json.get(o, "op", "op"), "op").equals("new")) {
          box = i;
        }
        if (Json.str(Json.get(o, "op", "op"), "op").equals("invokestatic")
            && Json.str(Json.get(o, "name", "name"), "name").equals("chargeAfterSuccess")) {
          charge = i;
        }
      }
      if (box < 0 || charge < 0 || charge - 2 < box) {
        throw new Json.Refused("no box/charge window in resume");
      }
      List<Object> triple = new ArrayList<>(code.subList(charge - 2, charge + 1));
      code.subList(charge - 2, charge + 1).clear();
      code.addAll(box, triple);
    }, "boxed-word-call resume does not read, box, charge, root and return");
    refuses("resume missing charge refuses", fresh(root), (tree) -> {
      List<Object> code = code(method(methodsOf(tree), group(methodsOf(tree))[1]));
      for (int i = 0; i < code.size(); i++) {
        Map<String, Object> o = op(code, i);
        if (Json.str(Json.get(o, "op", "op"), "op").equals("invokestatic")
            && Json.str(Json.get(o, "name", "name"), "name").equals("chargeAfterSuccess")) {
          code.remove(i);
          return;
        }
      }
      throw new Json.Refused("no charge call in resume");
    }, "boxed-word-call resume does not read, box, charge, root and return");
    refuses("resume missing root refuses", fresh(root), (tree) -> {
      List<Object> code = code(method(methodsOf(tree), group(methodsOf(tree))[1]));
      for (int i = 0; i < code.size(); i++) {
        if (Json.str(Json.get(op(code, i), "op", "op"), "op").equals("aastore")) {
          code.remove(i);
          return;
        }
      }
      throw new Json.Refused("no root store in resume");
    }, "boxed-word-call resume does not read, box, charge, root and return");
    refuses("entry wrong edge refuses", fresh(root), (tree) -> {
      List<Object> code = code(method(methodsOf(tree), group(methodsOf(tree))[0]));
      for (int i = 0; i + 1 < code.size(); i++) {
        Map<String, Object> o = op(code, i);
        if (Json.str(Json.get(o, "op", "op"), "op").equals("getfield")
            && Json.str(Json.get(o, "name", "name"), "name").equals("infos")
            && Json.str(Json.get(op(code, i + 2), "op", "op"), "op").equals("aaload")) {
          op(code, i + 1).put("value", 2);
          return;
        }
      }
      throw new Json.Refused("no infos edge in entry");
    }, "boxed-word-call edges are not one entry-to-resume edge");
    refuses("extra resume refuses", fresh(root), (tree) -> {
      List<Object> all = methodsOf(tree);
      int[] g = group(all);
      Map<String, Object> resume = method(all, g[1]);
      Map<String, Object> copy = Json.obj(
          mutable(Json.parse(Json.render(resume).getBytes(StandardCharsets.UTF_8))), "resume");
      copy.put("name", "b9");
      Json.obj(Json.arr(Json.get(copy, "infos", "infos"), "infos").get(0), "info").put("index", 9);
      all.add(g[1] + 1, copy);
    }, null);
    refuses("apply descriptor refuses", fresh(root), (tree) -> {
      List<Object> code = code(method(methodsOf(tree), group(methodsOf(tree))[0]));
      for (int i = 0; i < code.size(); i++) {
        Map<String, Object> o = op(code, i);
        if (isApplyWord(o)) {
          o.put("descriptor", "(Lghcjvm/rts/Fiber;Ljava/lang/Object;I)I");
          return;
        }
      }
      throw new Json.Refused("no apply in entry");
    }, null);
    refuses("statics index refuses", fresh(root), (tree) -> {
      List<Object> code = code(method(methodsOf(tree), group(methodsOf(tree))[0]));
      for (int i = 0; i + 1 < code.size(); i++) {
        Map<String, Object> o = op(code, i);
        if (Json.str(Json.get(o, "op", "op"), "op").equals("getfield")
            && Json.str(Json.get(o, "name", "name"), "name").equals("statics")
            && Json.str(Json.get(op(code, i + 2), "op", "op"), "op").equals("aaload")) {
          op(code, i + 1).put("value", 99);
          return;
        }
      }
      throw new Json.Refused("no statics load in entry");
    }, null);
    refuses("cons index refuses", fresh(root), (tree) -> {
      List<Object> code = code(method(methodsOf(tree), group(methodsOf(tree))[1]));
      for (int i = 0; i + 1 < code.size(); i++) {
        Map<String, Object> o = op(code, i);
        if (Json.str(Json.get(o, "op", "op"), "op").equals("getfield")
            && Json.str(Json.get(o, "name", "name"), "name").equals("cons")
            && Json.str(Json.get(op(code, i + 2), "op", "op"), "op").equals("aaload")) {
          op(code, i + 1).put("value", 99);
          return;
        }
      }
      throw new Json.Refused("no cons load in resume");
    }, null);
    refuses("resume tail refuses", fresh(root), (tree) -> {
      List<Object> code = code(method(methodsOf(tree), group(methodsOf(tree))[1]));
      op(code, code.size() - 2).put("value", 2);
    }, "boxed-word-call resume does not read, box, charge, root and return");
    refuses("resume max locals refuses", fresh(root), (tree) -> {
      method(methodsOf(tree), group(methodsOf(tree))[1]).put("max_locals", 4);
    }, "boxed-word-call entry/resume placement disagrees");
    refuses("entry second transfer refuses", fresh(root), (tree) -> {
      List<Object> code = code(method(methodsOf(tree), group(methodsOf(tree))[0]));
      Map<String, Object> lit = new java.util.LinkedHashMap<>(Map.of("op", "ldc_long", "value", 5));
      Map<String, Object> call = new java.util.LinkedHashMap<>(Map.of("op", "invokestatic",
          "owner", "ghcjvm.rts.Apply", "name", "applyWord",
          "descriptor", "(Lghcjvm/rts/Fiber;Ljava/lang/Object;J)I"));
      code.add(code.size() - 1, lit);
      code.add(code.size() - 1, call);
    }, "boxed-word-call entry does not reserve, publish");
    refuses("foreign frame owner refuses", fresh(root), (tree) -> {
      List<Object> all = methodsOf(tree);
      int[] g = group(all);
      Map<String, Object> entry = method(all, g[0]);
      Map<String, Object> other = method(all, all.size() - 1);
      String owner = Json.str(Json.get(entry, "owner", "owner"), "owner");
      List<Object> edge = new java.util.ArrayList<>(List.of(
          new java.util.LinkedHashMap<>(Map.of("op", "aload", "slot", 1)),
          new java.util.LinkedHashMap<>(Map.of("op", "aload", "slot", 0)),
          new java.util.LinkedHashMap<>(Map.of("op", "getfield", "owner", owner,
              "name", "infos", "descriptor", "[Lghcjvm/rts/Info;")),
          new java.util.LinkedHashMap<>(Map.of("op", "ldc_int", "value",
              Json.num(Json.get(info(entry), "index", "index"), "index") + 1)),
          new java.util.LinkedHashMap<>(Map.of("op", "aaload")),
          new java.util.LinkedHashMap<>(Map.of("op", "invokevirtual", "owner", "ghcjvm.rts.Fiber",
              "name", "pushInfo", "descriptor", "(Lghcjvm/rts/Info;)V"))));
      List<Object> otherCode = code(other);
      otherCode.addAll(otherCode.size() - 1, edge);
    }, "boxed-word-call resume has a foreign frame owner");

    System.out.println(
        "BoxedWordCallEnvelopeCheck: " + (checks - failures) + " of " + checks
            + " boxed-word-call checks passed");
    if (failures != 0) {
      throw new AssertionError(failures + " of " + checks + " boxed-word-call checks failed");
    }
  }

  private static List<Object> methodsOf(Map<String, Object> tree) throws Json.Refused {
    return Json.arr(Json.get(tree, "methods", "methods"), "methods");
  }

  /** Parsed trees are unmodifiable; mutants need a mutable deep copy. */
  private static Object mutable(Object v) {
    if (v instanceof Map<?, ?> m) {
      Map<String, Object> out = new java.util.LinkedHashMap<>();
      for (Map.Entry<?, ?> e : m.entrySet()) {
        out.put((String) e.getKey(), mutable(e.getValue()));
      }
      return out;
    }
    if (v instanceof List<?> xs) {
      List<Object> out = new java.util.ArrayList<>();
      for (Object x : xs) {
        out.add(mutable(x));
      }
      return out;
    }
    return v;
  }

  private static Map<String, Object> fresh(Map<String, Object> root) throws Json.Refused {
    return Json.obj(
        mutable(Json.parse(Json.render(root).getBytes(StandardCharsets.UTF_8))), "envelope");
  }
}
