// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.rts.Abi;
import ghcjvm.rts.Dispatcher;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.Info;
import ghcjvm.rts.Json;
import ghcjvm.rts.Linker;
import ghcjvm.rts.Stop;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.List;
import java.util.Map;

/**
 * Narrow rubbish-literal row (Goal 0028): a single word-lane {@code
 * rubbish} literal lowers to the lane zero. Rubbish is dead by
 * construction (pinned GHC plants it only where the value is never
 * inspected); the observed Hello shapes are int32/int args to
 * saturated worker calls (e.g. {@code threadWaitRead1}). Lifted,
 * unlifted, and any other rubbish shape stay refused through the
 * unchanged feature gate.
 *
 * <p>The JSTG documents below are HAND-SHAPED fixtures (producer
 * labelled accordingly): never FE output, never compiled Haskell.
 * This check asserts the admitted shape executes with the zero
 * value and an empty explicit stack, and that non-word rubbish
 * still refuses.
 */
public final class RubbishLitCheck {
  private RubbishLitCheck() {}
  private static int checks;

  public static void main(String[] args) throws Exception {
    Path work = Files.createTempDirectory("rubbish-lit-");
    Info entry = entry(compile(work, document("RBok", List.of("int32"))), "RBok");
    execute("word rubbish", entry);
    refused("lifted rubbish still refuses", work, "RBlifted", List.of("lifted"));
    refused("unlifted rubbish still refuses", work, "RBunlifted", List.of("unlifted"));
    refused("double-rep rubbish still refuses", work, "RBdouble", List.of("int32", "int32"));
    System.out.println("RubbishLitCheck: " + checks + " checks passed");
  }

  private static Map<String, Object> id(String module, String name) {
    return module == null ? Map.of("entity", "binding", "ns", "v", "name", name, "ord", 0)
        : Map.of("entity", "binding", "unit", "main", "module", module, "ns", "v", "name", name);
  }

  private static Map<String, Object> binder(String name, List<String> reps) {
    return Map.of("id", id(null, name), "reps", reps);
  }

  private static Map<String, Object> document(String module, List<String> rubbishReps) {
    Object body = Map.of("e", "lit", "lit", Map.of("l", "rubbish", "reps", rubbishReps));
    Map<String, Object> rhs = new java.util.LinkedHashMap<>(Map.of("kind", "closure", "update", "reentrant",
        "ccs", "dont-care", "free", List.of(), "args", List.of(binder("u", List.of("lifted"))), "body", body,
        "type_reps", List.of("int")));
    List<Object> bindings = List.of(Map.of("kind", "bind", "rec", false, "binds",
        List.of(Map.of("binder", Map.of("id", id(module, "entry"), "reps", List.of("lifted"), "exported", true),
            "rhs", rhs))));
    return Map.ofEntries(Map.entry("format", "jstg"), Map.entry("version", "2.0-draft"),
        Map.entry("module", Map.of("unit", "main", "name", module)),
        Map.entry("producer", Map.of("ghc", "hand-shaped-fixture", "frontend", "rubbish-lit-check")),
        Map.entry("profile", Map.of("profile_id", "stable-ghc-9.14", "source_profile", "stable-ghc-9.14",
            "jstg_abi", "jstg-2.0-draft", "machine_model", "jvm64", "word_bits", 64)),
        Map.entry("interface", Map.of("hash", "bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb", "imports", List.of())),
        Map.entry("opt", "-O0"), Map.entry("opt_flags", List.of()), Map.entry("requires", List.of("rubbish")),
        Map.entry("bindings", bindings), Map.entry("constructors", List.of()), Map.entry("tycons", List.of()),
        Map.entry("externals", List.of()));
  }

  private static Map<String, byte[]> compile(Path work, Map<String, Object> doc) throws Exception {
    Path path = work.resolve(((String) Json.obj(doc.get("module"), "module").get("name")) + ".json");
    Files.writeString(path, Json.render(doc), StandardCharsets.UTF_8);
    return Main.compile(List.of(path));
  }

  private static Info entry(Map<String, byte[]> files, String module) throws Exception {
    return new Linker(files).link(module, "entry", 1, List.of("lifted"), List.of("int"));
  }

  private static void execute(String name, Info entry) {
    Fiber f = new Fiber(1000, 32, true);
    f.pushInfo(Stop.frame(1, 0));
    f.r[0] = new Object();
    f.next = entry;
    int status = Dispatcher.run(f);
    check(name + " returns zero status=" + status + " fault=" + f.faultMessage(),
        status == Abi.DONE && f.w[0] == 0L);
    check(name + " empties explicit stack", f.stackDepthRefs() == 0 && f.stackDepthWords() == 0);
  }

  private static void refused(String name, Path work, String module, List<String> rubbishReps) throws Exception {
    Map<String, byte[]> files;
    try {
      files = compile(work, document(module, rubbishReps));
    } catch (Admission.Inconsistent | Codegen.Failure | Json.Refused e) {
      check(name + " (" + e.getClass().getSimpleName() + ")", true);
      return;
    }
    boolean found = false;
    for (var file : files.entrySet()) {
      if (!file.getKey().endsWith(".link.json")) {
        continue;
      }
      Map<String, Object> manifest = Json.obj(Json.parse(file.getValue()), "manifest");
      for (Object raw : Json.arr(manifest.get("bindings"), "bindings")) {
        Map<String, Object> item = Json.obj(raw, "binding");
        if (Json.obj(item.get("id"), "id").get("name").equals("entry")) {
          found |= item.get("kind").equals("refused");
        }
      }
    }
    check(name + " remains refused", found);
  }

  private static void check(String name, boolean condition) {
    if (!condition) {
      throw new AssertionError(name);
    }
    checks++;
    System.out.println("PASS " + name);
  }
}
